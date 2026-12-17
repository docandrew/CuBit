------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Auth_TOTP;
with Bridge_HTTP;
with Bridge_Policy;
with Bridge_Topology;
with Bridge_Workloads;
with CCL.Host_Values;
with CCL.Interfaces.Config;
with CCL_Config_IO;
with CCL_Native_Bindings;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Hardware_Random;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with Domain_Control_ABI;
with Domain_Identities;
with Remote_Capture;
with Remote_Consent;
with Remote_Files;
with Remote_Generations;
with Remote_Host;
with Remote_Jobs;
with Remote_Log;
with Remote_TLS;
with Startup;

package body Bridge_Server is
   package BH  renames Bridge_HTTP;
   package BP  renames Bridge_Policy;
   package BT  renames Bridge_Topology;
   package BW  renames Bridge_Workloads;
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   package FS  renames CuBit.Filesystems;
   package ML  renames CuBit.Memory_Loans;
   package W   renames Remote_Wire;

   use type Auth_TOTP.Byte_Array;
   use type BH.Method_Kind;
   use type BH.Route_Kind;
   use type BP.Visibility_Mode;
   use type Remote_Consent.Scope_Mask;
   use type W.Capture_Result;
   use type W.Job_State;
   use type W.Status;

   Asset_Root : constant String := "@system/Assets/cubit-bridge/";

   --  Enrolled browser sessions (WebCrypto P-256 fingerprint approved via
   --  Desktop Consent Card, bound to a 256-bit random Bearer token over TLS 1.3).
   Max_Enrolled : constant := 8;
   type Enrolled_Session is record
      Used   : Boolean := False;
      Token  : String (1 .. 64) := [others => '0'];
      Name   : String (1 .. 64) := [others => ' '];
      NLen   : Natural range 0 .. 64 := 0;
      FP     : Auth_TOTP.SHA256_Digest_Bytes := [others => 0];
      FP_Hex : String (1 .. 16) := [others => '0'];
   end record;
   Enrolled : array (1 .. Max_Enrolled) of Enrolled_Session;
   Next_Enrolled : Positive := 1;
   Last_Enroll_Attempt_Ms : Unsigned_64 := 0;
   Enroll_Min_Interval_Ms : constant := 1_000;

   --  Track recently started build jobs so GET /api/jobs lists them cleanly.
   Max_Tracked_Jobs : constant := 8;
   type Tracked_Job is record
      Used      : Boolean := False;
      Id        : Unsigned_32 := 0;
      Component : String (1 .. 128) := [others => ' '];
      Comp_Len  : Natural range 0 .. 128 := 0;
   end record;
   Tracked_Jobs : array (1 .. Max_Tracked_Jobs) of Tracked_Job;
   Next_Job_Slot : Positive := 1;

   --  Package-level scratch buffers (single-threaded daemon, zero huge stack frames).
   Header_Buf : String (1 .. 8_192) := [others => ' '];
   Body_Buf   : String (1 .. BH.Max_Body_Bytes) := [others => ' '];
   JSON_Buf   : String (1 .. BT.Max_JSON_Bytes) := [others => ' '];
   Wire_Buf   : W.Byte_Array (1 .. W.Maximum_Response_Body) := [others => 0];
   Cfg_Keys   : CCL.Host_Values.Text;
   Cfg_Val    : CCL.Host_Values.Text;

   --  Config-driven principal registry loaded from `bridge.principal.*` in
   --  config.svc (with safe built-in defaults if config.svc is unavailable).
   Max_Principals  : constant := 16;
   Principal_Rules : array (1 .. Max_Principals) of BP.Principal_Rule;
   Principal_Count : Natural range 0 .. Max_Principals := 0;
   Rules_Loaded    : Boolean := False;

   FS_Loan      : ML.Buffer := ML.Empty_Buffer;
   FS_Loan_Init : Boolean := False;

   procedure Ensure_FS_Loan is
      OK : Boolean;
   begin
      if not FS_Loan_Init then
         ML.Create_Mapped (4, FS_Loan, OK);
         FS_Loan_Init := OK;
      end if;
   end Ensure_FS_Loan;

   function Deadline (Delta_Ms : Unsigned_64) return Remote_TLS.Monotonic_Ms is
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Now_Ms > Unsigned_64'Last - Delta_Ms then
         return Remote_TLS.Monotonic_Ms (Unsigned_64'Last);
      end if;
      return Remote_TLS.Monotonic_Ms (Now_Ms + Delta_Ms);
   end Deadline;

   function Hex_Char (N : Unsigned_8) return Character is
      H : constant String (1 .. 16) := "0123456789abcdef";
   begin
      return H (Natural (N and 16#0F#) + 1);
   end Hex_Char;

   function Trim_Img (V : Natural) return String is
      S : constant String := Natural'Image (V);
   begin
      return (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   function Trim_U64 (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_U64;

   function Job_State_Name (S : W.Job_State) return String is
     (case S is
         when W.Running         => "running",
         when W.Exited          => "exited",
         when W.Cancelled       => "cancelled",
         when W.Failed_To_Start => "failed_to_start",
         when W.Unknown_Job     => "unknown");

   function Status_Name (S : W.Status) return String is
     (case S is
         when W.OK                  => "ok",
         when W.Malformed           => "malformed",
         when W.Unauthorized        => "unauthorized",
         when W.Not_Granted         => "not_granted",
         when W.Not_Found           => "not_found",
         when W.Too_Large           => "too_large",
         when W.Conflict            => "conflict",
         when W.Busy                => "busy",
         when W.Failed              => "failed",
         when W.Integrity_Mismatch  => "integrity_mismatch",
         when W.Unavailable         => "unavailable",
         when W.Unsupported_Version => "unsupported_version",
         when W.Locked              => "locked",
         when W.Capacity            => "capacity");

   function Constant_Time_Equal (A, B : String) return Boolean is
      Diff : Unsigned_8 := 0;
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         Diff := Diff or (Unsigned_8 (Character'Pos (A (A'First + I)))
                          xor Unsigned_8 (Character'Pos (B (B'First + I))));
      end loop;
      return Diff = 0;
   end Constant_Time_Equal;

   procedure Parse_Hex_U64 (S : String; Val : out Unsigned_64; OK : out Boolean) is
      First : Integer := S'First;
      Acc   : Unsigned_64 := 0;
   begin
      Val := 0;
      OK := False;
      if S'Length >= 2 and then S (First) = '0' and then S (First + 1) in 'x' | 'X' then
         First := First + 2;
      end if;
      if First > S'Last or else S'Last - First + 1 > 16 then
         return;
      end if;
      for I in First .. S'Last loop
         declare
            C : constant Character := S (I);
            D : Unsigned_64;
         begin
            if C in '0' .. '9' then
               D := Unsigned_64 (Character'Pos (C) - Character'Pos ('0'));
            elsif C in 'a' .. 'f' then
               D := Unsigned_64 (Character'Pos (C) - Character'Pos ('a') + 10);
            elsif C in 'A' .. 'F' then
               D := Unsigned_64 (Character'Pos (C) - Character'Pos ('A') + 10);
            else
               return;
            end if;
            Acc := Shift_Left (Acc, 4) or D;
         end;
      end loop;
      Val := Acc;
      OK := True;
   end Parse_Hex_U64;

   procedure Parse_Dec_U64 (S : String; Val : out Unsigned_64; OK : out Boolean) is
      Acc : Unsigned_64 := 0;
   begin
      Val := 0;
      OK := False;
      if S'Length = 0 or else S'Length > 18 then
         return;
      end if;
      for C of S loop
         if C not in '0' .. '9' then
            return;
         end if;
         Acc := Acc * 10 + Unsigned_64 (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      Val := Acc;
      OK := True;
   end Parse_Dec_U64;

   procedure Parse_Hex_FP (S : String; FP : out Auth_TOTP.SHA256_Digest_Bytes; OK : out Boolean) is
      function Nib (C : Character; Valid : out Boolean) return Unsigned_8 is
      begin
         Valid := True;
         if C in '0' .. '9' then
            return Unsigned_8 (Character'Pos (C) - Character'Pos ('0'));
         elsif C in 'a' .. 'f' then
            return Unsigned_8 (Character'Pos (C) - Character'Pos ('a') + 10);
         elsif C in 'A' .. 'F' then
            return Unsigned_8 (Character'Pos (C) - Character'Pos ('A') + 10);
         else
            Valid := False;
            return 0;
         end if;
      end Nib;
      V1, V2 : Boolean;
      Hi, Lo : Unsigned_8;
   begin
      FP := [others => 0];
      OK := False;
      if S'Length /= 64 then
         return;
      end if;
      for I in 1 .. 32 loop
         Hi := Nib (S (S'First + (I - 1) * 2), V1);
         Lo := Nib (S (S'First + (I - 1) * 2 + 1), V2);
         if not V1 or else not V2 then
            return;
         end if;
         FP (I) := Shift_Left (Hi, 4) or Lo;
      end loop;
      OK := True;
   end Parse_Hex_FP;

   --  Minimal flat JSON string field extractor (e.g. "name":"value").
   procedure Extract_JSON_Field
     (Body_Str : String;
      Key      : String;
      Out_Buf  : out String;
      Out_Len  : out Natural;
      Found    : out Boolean)
   is
      Pattern : constant String := """" & Key & """";
      Pos     : Integer := Body_Str'First;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      Found := False;
      while Pos + Pattern'Length - 1 <= Body_Str'Last loop
         if Body_Str (Pos .. Pos + Pattern'Length - 1) = Pattern then
            declare
               P : Integer := Pos + Pattern'Length;
            begin
               while P <= Body_Str'Last and then Body_Str (P) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
                  P := P + 1;
               end loop;
               if P <= Body_Str'Last and then Body_Str (P) = ':' then
                  P := P + 1;
                  while P <= Body_Str'Last and then Body_Str (P) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
                     P := P + 1;
                  end loop;
                  if P <= Body_Str'Last and then Body_Str (P) = '"' then
                     P := P + 1;
                     while P <= Body_Str'Last loop
                        if Body_Str (P) = '\' and then P < Body_Str'Last then
                           P := P + 1;
                           declare
                              Esc : constant Character :=
                                (case Body_Str (P) is
                                    when 'n'    => ASCII.LF,
                                    when 'r'    => ASCII.CR,
                                    when 't'    => ASCII.HT,
                                    when others => Body_Str (P));
                           begin
                              if Out_Len < Out_Buf'Length then
                                 Out_Len := Out_Len + 1;
                                 Out_Buf (Out_Buf'First + Out_Len - 1) := Esc;
                              end if;
                           end;
                        elsif Body_Str (P) = '"' then
                           Found := True;
                           return;
                        else
                           if Out_Len < Out_Buf'Length then
                              Out_Len := Out_Len + 1;
                              Out_Buf (Out_Buf'First + Out_Len - 1) := Body_Str (P);
                           end if;
                        end if;
                        P := P + 1;
                     end loop;
                     return;
                  end if;
               end if;
            end;
         end if;
         Pos := Pos + 1;
      end loop;
   end Extract_JSON_Field;

   function Extract_JSON_Bool
     (Body_Str : String;
      Key      : String;
      Default  : Boolean := False) return Boolean
   is
      Pattern : constant String := """" & Key & """";
      Pos     : Integer := Body_Str'First;
   begin
      while Pos + Pattern'Length - 1 <= Body_Str'Last loop
         if Body_Str (Pos .. Pos + Pattern'Length - 1) = Pattern then
            declare
               P : Integer := Pos + Pattern'Length;
            begin
               while P <= Body_Str'Last and then Body_Str (P) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
                  P := P + 1;
               end loop;
               if P <= Body_Str'Last and then Body_Str (P) = ':' then
                  P := P + 1;
                  while P <= Body_Str'Last and then Body_Str (P) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF | '"' loop
                     P := P + 1;
                  end loop;
                  if P + 3 <= Body_Str'Last and then Body_Str (P .. P + 3) = "true" then
                     return True;
                  elsif P + 4 <= Body_Str'Last and then Body_Str (P .. P + 4) = "false" then
                     return False;
                  end if;
               end if;
            end;
         end if;
         Pos := Pos + 1;
      end loop;
      return Default;
   end Extract_JSON_Bool;

   function Extract_JSON_U64
     (Body_Str : String;
      Key      : String;
      Default  : Unsigned_64 := 0) return Unsigned_64
   is
      Pattern : constant String := """" & Key & """";
      Pos     : Integer := Body_Str'First;
   begin
      while Pos + Pattern'Length - 1 <= Body_Str'Last loop
         if Body_Str (Pos .. Pos + Pattern'Length - 1) = Pattern then
            declare
               P     : Integer := Pos + Pattern'Length;
               Start : Integer;
               Val   : Unsigned_64 := 0;
               OK    : Boolean := False;
            begin
               while P <= Body_Str'Last and then Body_Str (P) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
                  P := P + 1;
               end loop;
               if P <= Body_Str'Last and then Body_Str (P) = ':' then
                  P := P + 1;
                  while P <= Body_Str'Last and then Body_Str (P) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF | '"' loop
                     P := P + 1;
                  end loop;
                  Start := P;
                  while P <= Body_Str'Last and then Body_Str (P) in '0' .. '9' loop
                     P := P + 1;
                  end loop;
                  if P > Start then
                     Parse_Dec_U64 (Body_Str (Start .. P - 1), Val, OK);
                     if OK then
                        return Val;
                     end if;
                  end if;
               end if;
            end;
         end if;
         Pos := Pos + 1;
      end loop;
      return Default;
   end Extract_JSON_U64;

   function Parse_Color_RGB (S : String) return Unsigned_32 is
      First : constant Integer :=
        (if S'Length > 0 and then S (S'First) = '#' then S'First + 1 else S'First);
      V  : Unsigned_64 := 0;
      OK : Boolean := False;
   begin
      if First <= S'Last and then S'Last - First + 1 = 6 then
         Parse_Hex_U64 (S (First .. S'Last), V, OK);
         if OK then
            return Unsigned_32 (V and 16#FF_FFFF#);
         end if;
      end if;
      return 16#10B981#;
   end Parse_Color_RGB;

   procedure Send_HTTP_Response
     (Status_Line  : String;
      Content_Type : String;
      Body_Data    : String;
      Keep_Alive   : Boolean;
      Success      : out Boolean)
   is
      CRLF : constant String := ASCII.CR & ASCII.LF;
      Hdr  : constant String :=
        "HTTP/1.1 " & Status_Line & CRLF &
        "Content-Type: " & Content_Type & CRLF &
        "Content-Length: " & Trim_Img (Body_Data'Length) & CRLF &
        "X-Content-Type-Options: nosniff" & CRLF &
        "Cache-Control: no-store" & CRLF &
        "Connection: " & (if Keep_Alive then "keep-alive" else "close") & CRLF & CRLF;
   begin
      Remote_TLS.Write_All (Hdr, Deadline (15_000), Success);
      if Success and then Body_Data'Length > 0 then
         Remote_TLS.Write_All (Body_Data, Deadline (30_000), Success);
      end if;
   end Send_HTTP_Response;

   procedure Send_JSON_Error
     (Status_Line : String;
      Msg_Text    : String;
      Keep_Alive  : Boolean;
      Success     : out Boolean)
   is
      Buf : String (1 .. 512) := [others => ' '];
      Len : Natural := 0;
   begin
      BT.Append_Text (Buf, Len, "{""ok"":false,""error"":");
      BT.Append_JSON_String (Buf, Len, Msg_Text);
      BT.Append_Text (Buf, Len, "}");
      Send_HTTP_Response (Status_Line, "application/json; charset=utf-8", Buf (1 .. Len), Keep_Alive, Success);
   end Send_JSON_Error;

   procedure Serve_Static_Asset
     (Route      : BH.Static_Route;
      Keep_Alive : Boolean;
      Success    : out Boolean)
   is
      FS_Ep   : constant CuBit.Handles.Endpoint := CCL_Native_Bindings.Filesystem;
      Path    : constant String := Asset_Root & BH.Static_Filename (Route);
      Msg     : Message;
      Tag     : MessageTag;
      Handle  : FS.File_Handle := 0;
      Size    : Unsigned_64 := 0;
      Offset  : Unsigned_64 := 0;
      CRLF    : constant String := ASCII.CR & ASCII.LF;
   begin
      Success := False;
      Ensure_FS_Loan;
      if not FS_Loan_Init or else not CuBit.Handles.Valid (FS_Ep) then
         Send_JSON_Error ("503 Service Unavailable", "filesystem unavailable", Keep_Alive, Success);
         return;
      end if;
      declare
         Dst : String (1 .. Path'Length) with Import, Address => FS_Loan.Base;
      begin
         Dst := Path;
      end;
      Msg := FS.Open_Request (Path'Length);
      Tag := ML.Call_Lending (FS_Ep, Msg, FS_Loan, Writable => False, Deadline => Deadline_After (2_000));
      if Tag = NULL_TAG or else Tag.label /= FS.REPLY_OK then
         Send_JSON_Error ("404 Not Found", "bridge UI asset missing: " & BH.Static_Filename (Route),
                          Keep_Alive, Success);
         return;
      end if;
      Handle := FS.File_Handle (Msg.words (0));
      Msg := FS.Seek_Request (Handle, 0, FS.From_End);
      Tag := capCall (FS_Ep, Msg, Deadline_After (2_000));
      if Tag = NULL_TAG or else Tag.label /= FS.REPLY_OK then
         declare
            Cl : Message := FS.Close_Request (Handle);
            Ig : MessageTag;
            pragma Unreferenced (Ig);
         begin
            Ig := capCall (FS_Ep, Cl, Deadline_After (1_000));
         end;
         Send_JSON_Error ("500 Internal Server Error", "stat asset failed", Keep_Alive, Success);
         return;
      end if;
      Size := Msg.words (0);

      declare
         Hdr : constant String :=
           "HTTP/1.1 200 OK" & CRLF &
           "Content-Type: " & BH.Static_Content_Type (Route) & CRLF &
           "Content-Length: " & Trim_U64 (Size) & CRLF &
           "X-Content-Type-Options: nosniff" & CRLF &
           "Content-Security-Policy: default-src 'self'; img-src 'self' data: blob:; style-src 'self' 'unsafe-inline'; script-src 'self'; connect-src 'self'" & CRLF &
           "Cache-Control: no-cache" & CRLF &
           "Connection: " & (if Keep_Alive then "keep-alive" else "close") & CRLF & CRLF;
      begin
         Remote_TLS.Write_All (Hdr, Deadline (15_000), Success);
      end;

      while Success and then Offset < Size loop
         declare
            Want : constant Unsigned_64 := Unsigned_64'Min (16_384, Size - Offset);
         begin
            Msg := FS.Read_At_Request (Handle, Want, Offset);
            Tag := ML.Call_Lending (FS_Ep, Msg, FS_Loan, Writable => True, Deadline => Deadline_After (3_000));
            if Tag = NULL_TAG or else Tag.label /= FS.REPLY_OK or else Msg.words (0) = 0 then
               Success := False;
               exit;
            end if;
            declare
               Got : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), Want));
               Buf : String (1 .. Got) with Import, Address => FS_Loan.Base;
            begin
               Remote_TLS.Write_All (Buf, Deadline (30_000), Success);
               Offset := Offset + Unsigned_64 (Got);
            end;
         end;
      end loop;

      declare
         Cl : Message := FS.Close_Request (Handle);
         Ig : MessageTag;
         pragma Unreferenced (Ig);
      begin
         Ig := capCall (FS_Ep, Cl, Deadline_After (1_000));
      end;
   end Serve_Static_Asset;

   function Requested_Scopes_For (Grants : W.Grant_Set) return Remote_Consent.Scope_Mask is
      M : Remote_Consent.Scope_Mask := Remote_Consent.Scope_None;
   begin
      if Grants (W.Files) or else Grants (W.Builds) then
         M := M or Remote_Consent.Scope_Build_Test;
      end if;
      if Grants (W.Builds) then
         M := M or Remote_Consent.Scope_Upgrade_Apps;
      end if;
      if Grants (W.Capture) then
         M := M or Remote_Consent.Scope_Capture_Screen;
      end if;
      return M;
   end Requested_Scopes_For;

   procedure Add_Principal_Rule (Raw : String) is
      First : Integer := Raw'First;
      Last  : Integer := Raw'Last;
      Rule  : BP.Principal_Rule;
      Valid : Boolean := False;
   begin
      if Principal_Count = Max_Principals then
         return;
      end if;
      while First <= Last and then Raw (First) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         First := First + 1;
      end loop;
      while Last >= First and then Raw (Last) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         Last := Last - 1;
      end loop;
      if Last - First + 1 >= 2 and then Raw (First) = '"' and then Raw (Last) = '"' then
         First := First + 1;
         Last := Last - 1;
      end if;
      if First > Last then
         return;
      end if;
      BP.Parse_Principal_Rule (Raw (First .. Last), Rule, Valid);
      if Valid then
         Principal_Count := Principal_Count + 1;
         Principal_Rules (Principal_Count) := Rule;
      end if;
   end Add_Principal_Rule;

   procedure Ensure_Principal_Rules is
      OK     : Boolean := False;
      Val_OK : Boolean := False;
   begin
      if Rules_Loaded then
         return;
      end if;
      Rules_Loaded := True;
      Principal_Count := 0;

      if CCL_Config_IO.Available then
         CCL_Config_IO.Query (CCL.Interfaces.Config.Keys, "bridge.principal.", Cfg_Keys, OK);
         if OK and then Cfg_Keys.Length > 0 then
            declare
               S   : constant String := Cfg_Keys.Data (1 .. Cfg_Keys.Length);
               Pos : Integer := S'First;
            begin
               while Pos <= S'Last and then Principal_Count < Max_Principals loop
                  while Pos <= S'Last and then S (Pos) in ' ' | ',' | ASCII.HT | ASCII.CR | ASCII.LF loop
                     Pos := Pos + 1;
                  end loop;
                  exit when Pos > S'Last;
                  declare
                     Start : constant Integer := Pos;
                  begin
                     while Pos <= S'Last and then S (Pos) not in ' ' | ',' | ASCII.HT | ASCII.CR | ASCII.LF loop
                        Pos := Pos + 1;
                     end loop;
                     CCL_Config_IO.Query
                       (CCL.Interfaces.Config.Get, S (Start .. Pos - 1), Cfg_Val, Val_OK);
                     if Val_OK and then Cfg_Val.Length > 0 then
                        Add_Principal_Rule (Cfg_Val.Data (1 .. Cfg_Val.Length));
                     end if;
                  end;
               end loop;
            end;
         end if;
      end if;

      --  Safe built-in defaults if config.svc is unavailable or unpopulated.
      if Principal_Count = 0 then
         Add_Principal_Rule ("cn=owner.local visibility=host headless=true caps=all");
         Add_Principal_Rule ("cn=*.ops.cubit.local visibility=host headless=true caps=observe,mutate");
         Add_Principal_Rule ("cn=auditor.local visibility=host headless=true caps=observe");
         Add_Principal_Rule ("cn=*.audit.cubit.local visibility=host headless=true caps=observe");
      end if;

      Remote_Log.Note
        ("bridge.policy: loaded " & Trim_Img (Principal_Count) & " principal rule(s)");
   end Ensure_Principal_Rules;

   procedure Match_Principal_Rule
     (CN    : String;
      Rule  : out BP.Principal_Rule;
      Found : out Boolean)
   is
   begin
      Ensure_Principal_Rules;
      Rule := (others => <>);
      Found := False;
      for I in 1 .. Principal_Count loop
         if Principal_Rules (I).Used
           and then BP.Match_CN
             (Principal_Rules (I).Pattern (1 .. Principal_Rules (I).Pattern_Len), CN)
         then
            Rule := Principal_Rules (I);
            Found := True;
            return;
         end if;
      end loop;
   end Match_Principal_Rule;

   function Rule_Scope_Mask (R : BP.Principal_Rule) return Remote_Consent.Scope_Mask is
      M : Remote_Consent.Scope_Mask := Remote_Consent.Scope_None;
   begin
      if R.Allow_Files or else R.Allow_Builds then
         M := M or Remote_Consent.Scope_Build_Test;
      end if;
      if R.Allow_Mutate then
         M := M or Remote_Consent.Scope_Upgrade_Apps;
      end if;
      if R.Allow_Capture then
         M := M or Remote_Consent.Scope_Capture_Screen;
      end if;
      return M;
   end Rule_Scope_Mask;

   procedure Apply_Rule_Grants
     (G : in out W.Grant_Set;
      R : BP.Principal_Rule)
   is
   begin
      if not R.Allow_Observe then
         G (W.Diagnose) := False;
      end if;
      if not R.Allow_Files then
         G (W.Files) := False;
      end if;
      if not R.Allow_Builds then
         G (W.Builds) := False;
      end if;
      if not R.Allow_Capture then
         G (W.Capture) := False;
      end if;
   end Apply_Rule_Grants;

   procedure Verify_HTTP_Auth
     (Req             : BH.Parsed_Request;
      Grants          : W.Grant_Set;
      Authed          : out Boolean;
      Peer_Name       : out String;
      Peer_Name_Len   : out Natural;
      Peer_FP_Hex     : out String;
      Auth_Kind       : out String;
      Auth_Kind_Len   : out Natural;
      Approved_Scopes : out Remote_Consent.Scope_Mask;
      Active_Grants   : out W.Grant_Set;
      Visibility      : out BP.Visibility_Mode;
      Agent_Domain    : out DI.Domain_Identity)
   is
      Req_Scopes : constant Remote_Consent.Scope_Mask := Requested_Scopes_For (Grants);
      Rule       : BP.Principal_Rule;
      Has_Rule   : Boolean := False;
      OK         : Boolean := False;
   begin
      Authed := False;
      Peer_Name := [others => ' '];
      Peer_Name_Len := 0;
      Peer_FP_Hex := [others => '0'];
      Auth_Kind := [others => ' '];
      Auth_Kind_Len := 0;
      Approved_Scopes := Remote_Consent.Scope_None;
      Active_Grants := [others => False];
      Visibility := BP.Vis_Zone_Scoped;
      Agent_Domain := DI.No_Domain;

      if Remote_TLS.Peer_Authenticated then
         declare
            PName : constant String := Remote_TLS.Peer_Name;
            PFP   : constant String := Remote_TLS.Peer_Fingerprint_Short_Hex;
         begin
            --  Revoked peer fingerprints fail closed immediately.
            if BT.Is_FP_Revoked (PFP) then
               BT.Record_Activity
                 (Actor => PName, Auth_Kind => "mtls", Domain_Word => 0,
                  Action => "auth.revoked", Target => PFP, Outcome => "denied");
               return;
            end if;

            Match_Principal_Rule (PName, Rule, Has_Rule);

            if Has_Rule and then Rule.Allow_Headless
              and then (not Startup.Desktop.Present or else not Rule.Allow_Mutate)
            then
               --  Config-approved headless principal: read-only auditors
               --  (Allow_Mutate = False) authenticate directly via mTLS even
               --  when Desktop is online; mutating Owner/Ops certs authenticate
               --  headless whenever desktop.svc is unavailable.
               Approved_Scopes := Req_Scopes and Rule_Scope_Mask (Rule);
               Active_Grants := Remote_Consent.Intersect_Grants (Grants, Approved_Scopes);
               Apply_Rule_Grants (Active_Grants, Rule);
               Visibility := Rule.Visibility;
               Agent_Domain := DI.No_Domain;
               OK := True;
            elsif Startup.Desktop.Present then
               Remote_Consent.Authorize_Peer
                 (PName, Remote_TLS.Peer_Fingerprint, Req_Scopes,
                  Wait_Ms         => 60_000,
                  Approved_Scopes => Approved_Scopes,
                  Agent_Domain    => Agent_Domain,
                  Authorized      => OK);
               if OK then
                  if Has_Rule then
                     Approved_Scopes := Approved_Scopes and Rule_Scope_Mask (Rule);
                     Active_Grants := Remote_Consent.Intersect_Grants (Grants, Approved_Scopes);
                     Apply_Rule_Grants (Active_Grants, Rule);
                     Visibility := Rule.Visibility;
                  else
                     Active_Grants := Remote_Consent.Intersect_Grants (Grants, Approved_Scopes);
                     Visibility := (if Remote_Consent.Upgrades_Allowed (Approved_Scopes)
                                    then BP.Vis_Host_All
                                    else BP.Vis_Zone_Scoped);
                  end if;
               end if;
            end if;

            if OK then
               Authed := True;
               Peer_Name_Len := Natural'Min (PName'Length, Peer_Name'Length);
               Peer_Name (Peer_Name'First .. Peer_Name'First + Peer_Name_Len - 1) :=
                 PName (PName'First .. PName'First + Peer_Name_Len - 1);
               Peer_FP_Hex := PFP;
               Auth_Kind (Auth_Kind'First .. Auth_Kind'First + 3) := "mtls";
               Auth_Kind_Len := 4;
            end if;
         end;
         return;
      end if;

      if Req.Auth_Token_Len = 64 then
         declare
            Tok : constant String := Req.Auth_Token (1 .. 64);
         begin
            for I in Enrolled'Range loop
               if Enrolled (I).Used and then Constant_Time_Equal (Enrolled (I).Token, Tok) then
                  if BT.Is_FP_Revoked (Enrolled (I).FP_Hex) then
                     Enrolled (I).Used := False;
                     BT.Record_Activity
                       (Actor => Enrolled (I).Name (1 .. Enrolled (I).NLen),
                        Auth_Kind => "enrolled", Domain_Word => 0,
                        Action => "auth.revoked", Target => Enrolled (I).FP_Hex,
                        Outcome => "denied");
                     return;
                  end if;
                  Remote_Consent.Authorize_Peer
                    (Enrolled (I).Name (1 .. Enrolled (I).NLen), Enrolled (I).FP, Req_Scopes,
                     Wait_Ms         => 2_000,
                     Approved_Scopes => Approved_Scopes,
                     Agent_Domain    => Agent_Domain,
                     Authorized      => OK);
                  if OK then
                     Match_Principal_Rule (Enrolled (I).Name (1 .. Enrolled (I).NLen), Rule, Has_Rule);
                     if Has_Rule then
                        Approved_Scopes := Approved_Scopes and Rule_Scope_Mask (Rule);
                        Active_Grants := Remote_Consent.Intersect_Grants (Grants, Approved_Scopes);
                        Apply_Rule_Grants (Active_Grants, Rule);
                        Visibility := Rule.Visibility;
                     else
                        Active_Grants := Remote_Consent.Intersect_Grants (Grants, Approved_Scopes);
                        Visibility := (if Remote_Consent.Upgrades_Allowed (Approved_Scopes)
                                       then BP.Vis_Host_All
                                       else BP.Vis_Zone_Scoped);
                     end if;
                     Authed := True;
                     Peer_Name_Len := Natural'Min (Enrolled (I).NLen, Peer_Name'Length);
                     Peer_Name (Peer_Name'First .. Peer_Name'First + Peer_Name_Len - 1) :=
                       Enrolled (I).Name (1 .. Peer_Name_Len);
                     Peer_FP_Hex := Enrolled (I).FP_Hex;
                     Auth_Kind (Auth_Kind'First .. Auth_Kind'First + 7) := "enrolled";
                     Auth_Kind_Len := 8;
                  end if;
                  return;
               end if;
            end loop;
         end;
      end if;
   end Verify_HTTP_Auth;

   procedure Read_HTTP_Request
     (First_Four : String;
      Have_First : Boolean;
      Req        : out BH.Parsed_Request;
      Body_Len   : out Natural;
      Got_Req    : out Boolean)
   is
      H_Len   : Natural := 0;
      End_Pos : Natural := 0;
      Chunk   : String (1 .. 1024);
      N       : Natural := 0;
      OK      : Boolean := False;
   begin
      Req := (others => <>);
      Body_Len := 0;
      Got_Req := False;

      if Have_First then
         Header_Buf (1 .. 4) := First_Four;
         H_Len := 4;
      end if;

      while End_Pos = 0 and then H_Len < Header_Buf'Length loop
         Remote_TLS.Read_Some (Chunk (1 .. Natural'Min (Chunk'Length, Header_Buf'Length - H_Len)),
                               N, Deadline (if Have_First or else H_Len > 0 then 10_000 else 250), OK);
         if not OK or else N = 0 then
            return;
         end if;
         Header_Buf (H_Len + 1 .. H_Len + N) := Chunk (1 .. N);
         H_Len := H_Len + N;
         if H_Len >= 4 then
            for I in 1 .. H_Len - 3 loop
               if Header_Buf (I) = ASCII.CR and then Header_Buf (I + 1) = ASCII.LF
                 and then Header_Buf (I + 2) = ASCII.CR and then Header_Buf (I + 3) = ASCII.LF
               then
                  End_Pos := I + 3;
                  exit;
               end if;
            end loop;
         end if;
      end loop;

      if End_Pos = 0 then
         return;
      end if;

      BH.Parse_Header_Block (Header_Buf (1 .. End_Pos), Req);
      if not Req.Valid then
         Got_Req := True; --  malformed header -> caller responds 400
         return;
      end if;

      --  Copy any already-read body bytes past CRLFCRLF, then read remainder.
      declare
         Extra : constant Natural := H_Len - End_Pos;
         Take  : constant Natural := Natural'Min (Extra, Req.Content_Length);
      begin
         if Take > 0 then
            Body_Buf (1 .. Take) := Header_Buf (End_Pos + 1 .. End_Pos + Take);
            Body_Len := Take;
         end if;
      end;
      if Body_Len < Req.Content_Length then
         Remote_TLS.Read_Exact
           (Body_Buf (Body_Len + 1 .. Req.Content_Length), Deadline (20_000), OK);
         if not OK then
            return;
         end if;
         Body_Len := Req.Content_Length;
      end if;
      Got_Req := True;
   end Read_HTTP_Request;

   procedure Send_Eval_JSON
     (Eval_OK    : Boolean;
      Changed    : Boolean;
      Elapsed_Ms : Unsigned_64;
      Keep_Alive : Boolean;
      Success    : out Boolean)
   is
      Len   : Natural := 0;
      Total : constant Natural := Remote_Host.Result_Length;
      Take  : constant Natural := Natural'Min (Total, 48_000);
      DCnt  : constant Natural := Remote_Host.Last_Dep_Count;
   begin
      BT.Append_Text (JSON_Buf, Len, "{""ok"":");
      BT.Append_Text (JSON_Buf, Len, (if Eval_OK then "true" else "false"));
      BT.Append_Text (JSON_Buf, Len, ",""changed"":");
      BT.Append_Text (JSON_Buf, Len, (if Changed then "true" else "false"));
      BT.Append_Text (JSON_Buf, Len, ",""cell_id"":");
      BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Remote_Host.Last_Cell_ID));
      BT.Append_Text (JSON_Buf, Len, ",""watch"":");
      BT.Append_JSON_String (JSON_Buf, Len, Remote_Host.Last_Watch_Kind);
      BT.Append_Text (JSON_Buf, Len, ",""effectful"":");
      BT.Append_Text (JSON_Buf, Len, (if Remote_Host.Last_Effectful then "true" else "false"));
      BT.Append_Text (JSON_Buf, Len, ",""deps"":[");
      for I in 1 .. DCnt loop
         if I > 1 then
            BT.Append_Text (JSON_Buf, Len, ",");
         end if;
         BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Remote_Host.Last_Dep (I)));
      end loop;
      BT.Append_Text (JSON_Buf, Len, "],""elapsed_ms"":");
      BT.Append_U64 (JSON_Buf, Len, Elapsed_Ms);
      BT.Append_Text (JSON_Buf, Len, ",""total_bytes"":");
      BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Total));
      BT.Append_Text (JSON_Buf, Len, ",""result"":");
      BT.Append_JSON_String (JSON_Buf, Len, Remote_Host.Result_Part (0, Take));
      BT.Append_Text (JSON_Buf, Len, "}");
      Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                          JSON_Buf (1 .. Len), Keep_Alive, Success);
   end Send_Eval_JSON;

   procedure Handle_Eval_And_Send
     (Source     : String;
      Keep_Alive : Boolean;
      Success    : out Boolean)
   is
      T0      : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Eval_OK : Boolean := False;
      T1      : Unsigned_64;
   begin
      Remote_Host.Evaluate (Source, Eval_OK);
      T1 := CuBit.Monotonic.Milliseconds;
      Send_Eval_JSON (Eval_OK, True, (if T1 >= T0 then T1 - T0 else 0), Keep_Alive, Success);
   end Handle_Eval_And_Send;

   procedure Serve_HTTP_Connection
     (First_Four : String;
      Grants     : W.Grant_Set)
   is
      Have_First : Boolean := True;
      Req        : BH.Parsed_Request;
      Body_Len   : Natural := 0;
      Got_Req    : Boolean := False;
      Send_OK    : Boolean := True;
      Requests   : Natural := 0;
   begin
      while Requests < 128 loop
         Requests := Requests + 1;
         Read_HTTP_Request (First_Four, Have_First, Req, Body_Len, Got_Req);
         Have_First := False;
         exit when not Got_Req;

         if not Req.Valid then
            Send_JSON_Error ("400 Bad Request", "malformed HTTP request", False, Send_OK);
            return;
         end if;

         --  Fast path for public read-only static Bridge UI assets!
         if BH.Is_Static_Route (Req.Route) then
            if BH.Route_Admitted (Req.Method, Req.Route, Authenticated => False) then
               Serve_Static_Asset (Req.Route, Req.Keep_Alive, Send_OK);
            else
               Send_JSON_Error ("405 Method Not Allowed", "GET required for static assets",
                                Req.Keep_Alive, Send_OK);
            end if;
            exit when not Send_OK or else not Req.Keep_Alive;
            goto Next_Request;
         end if;

         declare
            Authed          : Boolean := False;
            Peer_Name       : String (1 .. 64) := [others => ' '];
            Peer_Name_Len   : Natural := 0;
            Peer_FP_Hex     : String (1 .. 16) := [others => '0'];
            Auth_Kind       : String (1 .. 16) := [others => ' '];
            Auth_Kind_Len   : Natural := 0;
            Approved_Scopes : Remote_Consent.Scope_Mask := Remote_Consent.Scope_None;
            Agent_Domain    : DI.Domain_Identity := DI.No_Domain;
            Active_Grants   : W.Grant_Set := [others => False];
            Visibility      : BP.Visibility_Mode := BP.Vis_Zone_Scoped;
            Len             : Natural := 0;
         begin
            Verify_HTTP_Auth
              (Req, Grants, Authed, Peer_Name, Peer_Name_Len, Peer_FP_Hex,
               Auth_Kind, Auth_Kind_Len, Approved_Scopes, Active_Grants,
               Visibility, Agent_Domain);

            if Req.Route = BH.Route_Auth_Status and then Req.Method = BH.Method_Get then
               BT.Append_Text (JSON_Buf, Len, "{""authenticated"":");
               BT.Append_Text (JSON_Buf, Len, (if Authed then "true" else "false"));
               BT.Append_Text (JSON_Buf, Len, ",""tls"":""TLS 1.3"",""desktop_online"":");
               BT.Append_Text (JSON_Buf, Len, (if Startup.Desktop.Present then "true" else "false"));
               BT.Append_Text (JSON_Buf, Len, ",""peer"":");
               BT.Append_JSON_String (JSON_Buf, Len, Peer_Name (1 .. Peer_Name_Len));
               BT.Append_Text (JSON_Buf, Len, ",""fp"":");
               BT.Append_JSON_String (JSON_Buf, Len, (if Authed then Peer_FP_Hex else ""));
               BT.Append_Text (JSON_Buf, Len, ",""auth"":");
               BT.Append_JSON_String (JSON_Buf, Len, Auth_Kind (1 .. Auth_Kind_Len));
               BT.Append_Text (JSON_Buf, Len, ",""scopes"":");
               BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Approved_Scopes));
               BT.Append_Text (JSON_Buf, Len, ",""capture_available"":");
               BT.Append_Text (JSON_Buf, Len, (if Remote_Capture.Available then "true" else "false"));
               BT.Append_Text (JSON_Buf, Len, "}");
               Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                   JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
               exit when not Send_OK or else not Req.Keep_Alive;
               goto Next_Request;
            end if;

            if Req.Route = BH.Route_Auth_Enroll and then Req.Method = BH.Method_Post then
               declare
                  Name_Buf : String (1 .. 64) := [others => ' '];
                  Name_Len : Natural := 0;
                  Name_OK  : Boolean := False;
                  FP_Buf   : String (1 .. 64) := [others => ' '];
                  FP_Len   : Natural := 0;
                  FP_Found : Boolean := False;
                  FP_Bytes : Auth_TOTP.SHA256_Digest_Bytes;
                  FP_Valid : Boolean := False;
                  Consent  : Boolean := False;
                  Rnd      : CuBit.Hardware_Random.Byte_Array (1 .. 32);
                  Rnd_OK   : Boolean := False;
                  Now_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                  Peer_Id_OK : Boolean := False;
               begin
                  Extract_JSON_Field (Body_Buf (1 .. Body_Len), "name", Name_Buf, Name_Len, Name_OK);
                  Extract_JSON_Field (Body_Buf (1 .. Body_Len), "fp", FP_Buf, FP_Len, FP_Found);
                  if Name_OK and then Name_Len > 0 and then FP_Found and then FP_Len = 64 then
                     Parse_Hex_FP (FP_Buf, FP_Bytes, FP_Valid);
                  end if;
                  --  Proof-of-possession: enrollment is accepted only from an
                  --  authenticated TLS 1.3 client certificate whose verified
                  --  fingerprint and subject name match the request.
                  if Remote_TLS.Peer_Authenticated then
                     declare
                        Peer_Name_S : constant String := Remote_TLS.Peer_Name;
                     begin
                        Peer_Id_OK := FP_Valid
                          and then FP_Bytes = Remote_TLS.Peer_Fingerprint
                          and then Name_Len = Peer_Name_S'Length
                          and then Name_Buf (1 .. Name_Len) = Peer_Name_S;
                     end;
                  end if;
                  if not Peer_Id_OK then
                     Send_JSON_Error ("403 Forbidden",
                                      "enroll requires an authenticated TLS client certificate matching name and fp",
                                      Req.Keep_Alive, Send_OK);
                  elsif Last_Enroll_Attempt_Ms /= 0
                    and then Now_Ms >= Last_Enroll_Attempt_Ms
                    and then Now_Ms - Last_Enroll_Attempt_Ms < Enroll_Min_Interval_Ms
                  then
                     Send_JSON_Error ("429 Too Many Requests", "enrollment attempts are rate limited",
                                      Req.Keep_Alive, Send_OK);
                  elsif BT.Is_FP_Revoked (FP_Buf (1 .. 16)) then
                     BT.Record_Activity
                       (Actor => Name_Buf (1 .. Name_Len), Auth_Kind => "enroll",
                        Domain_Word => 0, Action => "auth.revoked",
                        Target => FP_Buf (1 .. 16), Outcome => "denied");
                     Send_JSON_Error ("403 Forbidden", "Peer fingerprint has been revoked",
                                      Req.Keep_Alive, Send_OK);
                  else
                     Last_Enroll_Attempt_Ms := Now_Ms;
                     Remote_Consent.Authorize_Peer
                       (Name_Buf (1 .. Name_Len), FP_Bytes, Requested_Scopes_For (Grants),
                        Wait_Ms         => 60_000,
                        Approved_Scopes => Approved_Scopes,
                        Agent_Domain    => Agent_Domain,
                        Authorized      => Consent);
                     if not Consent then
                        BT.Record_Activity
                          (Actor => Name_Buf (1 .. Name_Len), Auth_Kind => "enroll",
                           Domain_Word => 0, Action => "consent.enroll",
                           Target => "desktop.consent", Outcome => "denied");
                        Send_JSON_Error ("403 Forbidden", "Desktop Consent Card denied or timed out",
                                         Req.Keep_Alive, Send_OK);
                     else
                        CuBit.Hardware_Random.Fill (Rnd, Rnd_OK);
                        if not Rnd_OK then
                           Send_JSON_Error ("503 Service Unavailable", "hardware entropy unavailable",
                                            Req.Keep_Alive, Send_OK);
                        else
                           declare
                              Slot : constant Positive := Next_Enrolled;
                           begin
                              Next_Enrolled := (if Next_Enrolled = Max_Enrolled then 1 else Next_Enrolled + 1);
                              Enrolled (Slot) := (others => <>);
                              Enrolled (Slot).Used := True;
                              Enrolled (Slot).NLen := Name_Len;
                              Enrolled (Slot).Name (1 .. Name_Len) := Name_Buf (1 .. Name_Len);
                              Enrolled (Slot).FP := FP_Bytes;
                              Enrolled (Slot).FP_Hex := FP_Buf (1 .. 16);
                              for K in 1 .. 32 loop
                                 Enrolled (Slot).Token (2 * K - 1) := Hex_Char (Shift_Right (Rnd (K), 4));
                                 Enrolled (Slot).Token (2 * K)     := Hex_Char (Rnd (K));
                              end loop;
                              Remote_Log.Note ("bridge: enrolled browser peer=" & Name_Buf (1 .. Name_Len) &
                                               " fp=" & FP_Buf (1 .. 16));
                              BT.Touch_Session
                                (Peer_Name       => Name_Buf (1 .. Name_Len),
                                 Peer_FP_Hex     => FP_Buf (1 .. 16),
                                 Auth_Kind       => "enrolled",
                                 Agent_Domain    => Agent_Domain,
                                 Approved_Scopes => Approved_Scopes);
                              BT.Record_Activity
                                (Actor       => Name_Buf (1 .. Name_Len),
                                 Auth_Kind   => "enrolled",
                                 Domain_Word => (if DI."=" (Agent_Domain, DI.No_Domain) then 0 else DI.To_Word (Agent_Domain)),
                                 Action      => "consent.enroll",
                                 Target      => "bridge.session",
                                 Outcome     => "ok");
                              BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""token"":");
                              BT.Append_JSON_String (JSON_Buf, Len, Enrolled (Slot).Token);
                              BT.Append_Text (JSON_Buf, Len, ",""peer"":");
                              BT.Append_JSON_String (JSON_Buf, Len, Name_Buf (1 .. Name_Len));
                              BT.Append_Text (JSON_Buf, Len, ",""fp"":");
                              BT.Append_JSON_String (JSON_Buf, Len, FP_Buf (1 .. 16));
                              BT.Append_Text (JSON_Buf, Len, ",""scopes"":");
                              BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Approved_Scopes));
                              BT.Append_Text (JSON_Buf, Len, "}");
                              Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                  JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                           end;
                        end if;
                     end if;
                  end if;
               end;
               exit when not Send_OK or else not Req.Keep_Alive;
               goto Next_Request;
            end if;

            --  SPARK-proved fail-closed admission gate for all operational APIs!
            if not BH.Route_Admitted (Req.Method, Req.Route, Authed) then
               if not Authed and then not BH.Is_Public_Route (Req.Route) then
                  BT.Record_Activity
                    (Actor       => "unauthenticated",
                     Auth_Kind   => "none",
                     Domain_Word => 0,
                     Action      => "auth.refused",
                     Target      => Req.Path (1 .. Req.Path_Len),
                     Outcome     => "denied");
                  Send_JSON_Error ("401 Unauthorized",
                                   "TLS 1.3 mTLS client certificate or Consent-Card enrollment required",
                                   Req.Keep_Alive, Send_OK);
               elsif Req.Route = BH.Route_Not_Found then
                  Send_JSON_Error ("404 Not Found", "unknown Bridge route", Req.Keep_Alive, Send_OK);
               else
                  Send_JSON_Error ("405 Method Not Allowed", "method not permitted for route",
                                   Req.Keep_Alive, Send_OK);
               end if;
               exit when not Send_OK or else not Req.Keep_Alive;
               goto Next_Request;
            end if;

            Remote_Host.Set_Session_Grants
              (Allow_Files   => Active_Grants (W.Files),
               Allow_Capture => Active_Grants (W.Capture));

            declare
               Actor_S : constant String := Peer_Name (1 .. Peer_Name_Len);
               Auth_S  : constant String := Auth_Kind (1 .. Auth_Kind_Len);
               Dom_W   : constant Unsigned_64 :=
                 (if DI."=" (Agent_Domain, DI.No_Domain) then 0 else DI.To_Word (Agent_Domain));
            begin
               BT.Touch_Session
                 (Peer_Name       => Actor_S,
                  Peer_FP_Hex     => Peer_FP_Hex,
                  Auth_Kind       => Auth_S,
                  Agent_Domain    => Agent_Domain,
                  Approved_Scopes => Approved_Scopes);
               case Req.Route is
                  when BH.Route_API_Eval         =>
                     BT.Record_Activity (Actor_S, Auth_S, Dom_W, "ccl.probe", "session", "ok");
                  when BH.Route_API_Logs         =>
                     BT.Record_Activity (Actor_S, Auth_S, Dom_W, "logs.query", Req.Query (1 .. Req.Query_Len), "ok");
                  when BH.Route_API_Metrics      =>
                     BT.Record_Activity (Actor_S, Auth_S, Dom_W, "metrics.query", Req.Query (1 .. Req.Query_Len), "ok");
                  when BH.Route_API_Gen_Activate =>
                     BT.Record_Activity (Actor_S, Auth_S, Dom_W, "snapshot.activate", "system",
                                         (if Remote_Consent.Upgrades_Allowed (Approved_Scopes) then "ok" else "denied"));
                  when BH.Route_API_Gen_Rollback =>
                     BT.Record_Activity (Actor_S, Auth_S, Dom_W, "snapshot.rollback", "system",
                                         (if Remote_Consent.Upgrades_Allowed (Approved_Scopes) then "ok" else "denied"));
                  when BH.Route_API_Jobs         =>
                     if Req.Method = BH.Method_Post then
                        BT.Record_Activity (Actor_S, Auth_S, Dom_W, "build.start", "ccl-build",
                                            (if Active_Grants (W.Builds) then "ok" else "denied"));
                     end if;
                  when BH.Route_API_Files        =>
                     if Req.Method in BH.Method_Put | BH.Method_Delete then
                        BT.Record_Activity (Actor_S, Auth_S, Dom_W,
                                            (if Req.Method = BH.Method_Put then "file.write" else "file.delete"),
                                            Req.Query (1 .. Req.Query_Len),
                                            (if Active_Grants (W.Files) then "ok" else "denied"));
                     end if;
                  when BH.Route_API_Screen       =>
                     BT.Record_Activity (Actor_S, Auth_S, Dom_W, "screen.capture", "desktop",
                                         (if Active_Grants (W.Capture) then "ok" else "denied"));
                  when BH.Route_API_Zone_Freeze | BH.Route_API_Zone_Unfreeze |
                       BH.Route_API_Zone_Revoke | BH.Route_API_Zone_Spawn =>
                     BT.Record_Activity
                       (Actor_S, Auth_S, Dom_W,
                        (case Req.Route is
                            when BH.Route_API_Zone_Freeze   => "zone.freeze",
                            when BH.Route_API_Zone_Unfreeze => "zone.resume",
                            when BH.Route_API_Zone_Revoke   => "zone.revoke",
                            when others                     => "zone.spawn"),
                        "procmgr",
                        (if Remote_Consent.Upgrades_Allowed (Approved_Scopes) then "ok" else "denied"));
                  when BH.Route_API_Session_Revoke =>
                     BT.Record_Activity
                       (Actor_S, Auth_S, Dom_W, "session.revoke", "bridge.sessions",
                        (if Remote_Consent.Upgrades_Allowed (Approved_Scopes) then "ok" else "denied"));
                  when BH.Route_API_Workloads =>
                     if Req.Method in BH.Method_Post | BH.Method_Delete then
                        BT.Record_Activity
                          (Actor_S, Auth_S, Dom_W,
                           (if Req.Method = BH.Method_Post then "workload.launch" else "workload.stop"),
                           "procmgr",
                           (if Remote_Consent.Upgrades_Allowed (Approved_Scopes) then "ok" else "denied"));
                     end if;
                  when BH.Route_API_Blueprint =>
                     if Req.Method in BH.Method_Put | BH.Method_Delete then
                        BT.Record_Activity
                          (Actor_S, Auth_S, Dom_W,
                           (if Req.Method = BH.Method_Put then "blueprint.persist" else "blueprint.delete"),
                           "config.svc",
                           (if Remote_Consent.Upgrades_Allowed (Approved_Scopes) then "ok" else "denied"));
                     end if;
                  when others =>
                     null;
               end case;
            end;

            case Req.Route is
               when BH.Route_API_Topology =>
                  BT.Build_Topology_JSON
                    (Peer_Name       => Peer_Name (1 .. Peer_Name_Len),
                     Peer_FP_Hex     => Peer_FP_Hex,
                     Agent_Domain    => Agent_Domain,
                     Approved_Scopes => Approved_Scopes,
                     Active_Grants   => Active_Grants,
                     Visibility      => Visibility,
                     Auth_Kind       => Auth_Kind (1 .. Auth_Kind_Len),
                     Buf             => JSON_Buf,
                     Len             => Len);
                  Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                      JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);

               when BH.Route_API_Eval =>
                  if not Active_Grants (W.Diagnose) then
                     Send_JSON_Error ("403 Forbidden", "Observe/diagnose scope not granted",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Cell_Buf : String (1 .. 16) := [others => ' '];
                        Cell_Len : Natural := 0;
                        Cell_OK  : Boolean := False;
                        Cell_Val : Unsigned_64 := 0;
                        CV_OK    : Boolean := False;
                        Src_Buf  : String (1 .. W.Maximum_Source_Bytes) := [others => ' '];
                        Src_Len  : Natural := 0;
                        Found    : Boolean := False;
                     begin
                        Extract_JSON_Field (Body_Buf (1 .. Body_Len), "cell", Cell_Buf, Cell_Len, Cell_OK);
                        if Cell_OK and then Cell_Len > 0 then
                           Parse_Dec_U64 (Cell_Buf (1 .. Cell_Len), Cell_Val, CV_OK);
                        end if;
                        if CV_OK and then Cell_Val >= 1 and then Cell_Val <= 100_000 then
                           declare
                              T0       : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                              Eval_OK  : Boolean := False;
                              Changed  : Boolean := False;
                              T1       : Unsigned_64;
                           begin
                              Remote_Host.Reevaluate_Cell (Positive (Cell_Val), Eval_OK, Changed);
                              T1 := CuBit.Monotonic.Milliseconds;
                              Send_Eval_JSON (Eval_OK, Changed, (if T1 >= T0 then T1 - T0 else 0),
                                              Req.Keep_Alive, Send_OK);
                           end;
                        else
                           Extract_JSON_Field (Body_Buf (1 .. Body_Len), "source", Src_Buf, Src_Len, Found);
                           if not Found then
                              --  Also accept raw CCL body for convenience.
                              Src_Len := Natural'Min (Body_Len, Src_Buf'Length);
                              if Src_Len > 0 then
                                 Src_Buf (1 .. Src_Len) := Body_Buf (1 .. Src_Len);
                              end if;
                           end if;
                           if Src_Len = 0 then
                              Send_JSON_Error ("400 Bad Request", "empty CCL expression", Req.Keep_Alive, Send_OK);
                           else
                              Handle_Eval_And_Send (Src_Buf (1 .. Src_Len), Req.Keep_Alive, Send_OK);
                           end if;
                        end if;
                     end;
                  end if;

               when BH.Route_API_Logs =>
                  if not Active_Grants (W.Diagnose) then
                     Send_JSON_Error ("403 Forbidden", "Observe/diagnose scope not granted",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Svc_Buf  : String (1 .. 64) := [others => ' '];
                        Svc_Len  : Natural := 0;
                        Svc_OK   : Boolean := False;
                        From_Buf : String (1 .. 24) := [others => ' '];
                        From_Len : Natural := 0;
                        From_OK  : Boolean := False;
                        To_Buf   : String (1 .. 24) := [others => ' '];
                        To_Len   : Natural := 0;
                        To_OK    : Boolean := False;
                        F_Val, T_Val : Unsigned_64 := 0;
                        FV_OK, TV_OK : Boolean := False;
                     begin
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "service", Svc_Buf, Svc_Len, Svc_OK);
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "from", From_Buf, From_Len, From_OK);
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "to", To_Buf, To_Len, To_OK);
                        if not Svc_OK then
                           Svc_Buf (1 .. 7) := "procmgr";
                           Svc_Len := 7;
                        end if;
                        if From_OK and then To_OK then
                           Parse_Dec_U64 (From_Buf (1 .. From_Len), F_Val, FV_OK);
                           Parse_Dec_U64 (To_Buf (1 .. To_Len), T_Val, TV_OK);
                        end if;
                        if FV_OK and then TV_OK then
                           Handle_Eval_And_Send
                             ("(logs.between (LogWindow service => """ & Svc_Buf (1 .. Svc_Len) & """ from => " &
                              Trim_U64 (F_Val) & " to => " & Trim_U64 (T_Val) & "))",
                              Req.Keep_Alive, Send_OK);
                        else
                           Handle_Eval_And_Send
                             ("(logs.recent """ & Svc_Buf (1 .. Svc_Len) & """)",
                              Req.Keep_Alive, Send_OK);
                        end if;
                     end;
                  end if;

               when BH.Route_API_Metrics =>
                  if not Active_Grants (W.Diagnose) then
                     Send_JSON_Error ("403 Forbidden", "Observe/diagnose scope not granted",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Ser_Buf  : String (1 .. 128) := [others => ' '];
                        Ser_Len  : Natural := 0;
                        Ser_OK   : Boolean := False;
                        Last_Buf : String (1 .. 16) := [others => ' '];
                        Last_Len : Natural := 0;
                        Last_OK  : Boolean := False;
                        Last_S   : Unsigned_64 := 60;
                        LV_OK    : Boolean := False;
                     begin
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "series", Ser_Buf, Ser_Len, Ser_OK);
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "last", Last_Buf, Last_Len, Last_OK);
                        if Last_OK then
                           Parse_Dec_U64 (Last_Buf (1 .. Last_Len), Last_S, LV_OK);
                           if not LV_OK or else Last_S = 0 or else Last_S > 3_600 then
                              Last_S := 60;
                           end if;
                        end if;
                        if not Ser_OK then
                           Handle_Eval_And_Send
                             ("(metrics.series (Metric_Selector name => """" source => """"))",
                              Req.Keep_Alive, Send_OK);
                        else
                           declare
                              Span_Us : constant Unsigned_64 := Last_S * 1_000_000;
                              Step_Us : constant Unsigned_64 := Unsigned_64'Max (1_000_000, Span_Us / 60);
                           begin
                              Handle_Eval_And_Send
                                ("(metrics.range (Metric_Range series => """ & Ser_Buf (1 .. Ser_Len) &
                                 """ source => """" from => -" & Trim_U64 (Span_Us) &
                                 " to => 0 step => " & Trim_U64 (Step_Us) & "))",
                                 Req.Keep_Alive, Send_OK);
                           end;
                        end if;
                     end;
                  end if;

               when BH.Route_API_Generations =>
                  declare
                     GLen : Natural := 0;
                     St   : W.Status;
                  begin
                     Remote_Generations.List (Wire_Buf, GLen, St);
                     if St /= W.OK then
                        Send_JSON_Error ("500 Internal Server Error", "generations list unavailable",
                                         Req.Keep_Alive, Send_OK);
                     else
                        declare
                           Txt : String (1 .. GLen);
                        begin
                           for I in 1 .. GLen loop
                              Txt (I) := Character'Val (Wire_Buf (I));
                           end loop;
                           BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""records"":");
                           BT.Append_JSON_String (JSON_Buf, Len, Txt);
                           BT.Append_Text (JSON_Buf, Len, "}");
                           Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                               JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                        end;
                     end if;
                  end;

               when BH.Route_API_Gen_Activate | BH.Route_API_Gen_Rollback =>
                  if not (Grants (W.Builds) and then Remote_Consent.Upgrades_Allowed (Approved_Scopes)) then
                     Send_JSON_Error ("403 Forbidden", "Upgrade apps/services scope not approved on Consent Card",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Done : Remote_Generations.Report;
                        St   : W.Status;
                     begin
                        if Req.Route = BH.Route_API_Gen_Rollback then
                           Remote_Generations.Rollback (5_000, 15_000, Done, St);
                        else
                           declare
                              Prod_Buf : String (1 .. W.Maximum_Name_Bytes) := [others => ' '];
                              Prod_Len : Natural := 0;
                              Prod_OK  : Boolean := False;
                              Svc_Buf  : String (1 .. W.Maximum_Service_Name_Bytes) := [others => ' '];
                              Svc_Len  : Natural := 0;
                              Svc_OK   : Boolean := False;
                           begin
                              Extract_JSON_Field (Body_Buf (1 .. Body_Len), "product", Prod_Buf, Prod_Len, Prod_OK);
                              Extract_JSON_Field (Body_Buf (1 .. Body_Len), "service", Svc_Buf, Svc_Len, Svc_OK);
                              if not Prod_OK or else Prod_Len = 0 or else not Svc_OK or else Svc_Len = 0 then
                                 Send_JSON_Error ("400 Bad Request", "activate requires product and service",
                                                  Req.Keep_Alive, Send_OK);
                                 exit when not Send_OK or else not Req.Keep_Alive;
                                 goto Next_Request;
                              end if;
                              Remote_Generations.Activate
                                (Prod_Buf (1 .. Prod_Len), Svc_Buf (1 .. Svc_Len), 5_000, 15_000, Done, St);
                           end;
                        end if;
                        BT.Append_Text (JSON_Buf, Len, "{""ok"":");
                        BT.Append_Text (JSON_Buf, Len, (if St = W.OK then "true" else "false"));
                        BT.Append_Text (JSON_Buf, Len, ",""summary"":");
                        BT.Append_JSON_String (JSON_Buf, Len, Remote_Generations.Image (Done));
                        BT.Append_Text (JSON_Buf, Len, ",""current"":");
                        BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Done.Current));
                        BT.Append_Text (JSON_Buf, Len, "}");
                        Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                            JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                     end;
                  end if;

               when BH.Route_API_Jobs =>
                  if Req.Method = BH.Method_Get then
                     Remote_Jobs.Pump;
                     BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""running"":");
                     BT.Append_Text (JSON_Buf, Len, (if Remote_Jobs.Running then "true" else "false"));
                     BT.Append_Text (JSON_Buf, Len, ",""jobs"":[");
                     declare
                        First_J : Boolean := True;
                     begin
                        for I in Tracked_Jobs'Range loop
                           if Tracked_Jobs (I).Used and then Tracked_Jobs (I).Id > 0 then
                              declare
                                 JState : W.Job_State;
                                 Code   : Unsigned_32;
                                 Tot, Kept : Unsigned_64;
                                 OLen   : Natural;
                              begin
                                 Remote_Jobs.Poll (W.Job_Id (Tracked_Jobs (I).Id), 0, JState, Code, Tot, Kept, Wire_Buf, OLen);
                                 if not First_J then
                                    BT.Append_Text (JSON_Buf, Len, ",");
                                 end if;
                                 First_J := False;
                                 BT.Append_Text (JSON_Buf, Len, "{""id"":");
                                 BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Tracked_Jobs (I).Id));
                                 BT.Append_Text (JSON_Buf, Len, ",""component"":");
                                 BT.Append_JSON_String (JSON_Buf, Len, Tracked_Jobs (I).Component (1 .. Tracked_Jobs (I).Comp_Len));
                                 BT.Append_Text (JSON_Buf, Len, ",""state"":");
                                 BT.Append_JSON_String (JSON_Buf, Len, Job_State_Name (JState));
                                 BT.Append_Text (JSON_Buf, Len, ",""exit_code"":");
                                 BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Code));
                                 BT.Append_Text (JSON_Buf, Len, ",""total_bytes"":");
                                 BT.Append_U64 (JSON_Buf, Len, Tot);
                                 BT.Append_Text (JSON_Buf, Len, ",""output"":");
                                 declare
                                    Take : constant Natural := Natural'Min (OLen, 4_096);
                                    Out_S : String (1 .. Take);
                                 begin
                                    for K in 1 .. Take loop
                                       Out_S (K) := Character'Val (Wire_Buf (K));
                                    end loop;
                                    BT.Append_JSON_String (JSON_Buf, Len, Out_S);
                                 end;
                                 BT.Append_Text (JSON_Buf, Len, "}");
                              end;
                           end if;
                        end loop;
                     end;
                     BT.Append_Text (JSON_Buf, Len, "]}");
                     Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                         JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                  else
                     if not Active_Grants (W.Builds) then
                        Send_JSON_Error ("403 Forbidden", "Build & test scope not granted", Req.Keep_Alive, Send_OK);
                     else
                        declare
                           Comp_Buf : String (1 .. 128) := [others => ' '];
                           Comp_Len : Natural := 0;
                           Comp_OK  : Boolean := False;
                           JId      : Unsigned_32 := 0;
                           St       : W.Status;
                        begin
                           Extract_JSON_Field (Body_Buf (1 .. Body_Len), "component", Comp_Buf, Comp_Len, Comp_OK);
                           if not Comp_OK or else Comp_Len = 0 then
                              Send_JSON_Error ("400 Bad Request", "component required", Req.Keep_Alive, Send_OK);
                           else
                              Remote_Jobs.Start (Comp_Buf (1 .. Comp_Len), JId, St);
                              if St = W.OK and then JId > 0 then
                                 declare
                                    Slot : constant Positive := Next_Job_Slot;
                                 begin
                                    Next_Job_Slot := (if Next_Job_Slot = Max_Tracked_Jobs then 1 else Next_Job_Slot + 1);
                                    Tracked_Jobs (Slot).Used := True;
                                    Tracked_Jobs (Slot).Id := JId;
                                    Tracked_Jobs (Slot).Comp_Len := Comp_Len;
                                    Tracked_Jobs (Slot).Component (1 .. Comp_Len) := Comp_Buf (1 .. Comp_Len);
                                 end;
                                 BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""id"":");
                                 BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (JId));
                                 BT.Append_Text (JSON_Buf, Len, "}");
                                 Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                     JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                              else
                                 Send_JSON_Error ("409 Conflict", "job start refused: " & Status_Name (St),
                                                  Req.Keep_Alive, Send_OK);
                              end if;
                           end if;
                        end;
                     end if;
                  end if;

               when BH.Route_API_Job_Cancel =>
                  if not Active_Grants (W.Builds) then
                     Send_JSON_Error ("403 Forbidden", "Build & test scope not granted",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Id_Buf : String (1 .. 16) := [others => ' '];
                        Id_Len : Natural := 0;
                        Id_OK  : Boolean := False;
                        JVal   : Unsigned_64 := 0;
                        V_OK   : Boolean := False;
                        JState : W.Job_State;
                     begin
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "id", Id_Buf, Id_Len, Id_OK);
                        if Id_OK then
                           Parse_Dec_U64 (Id_Buf (1 .. Id_Len), JVal, V_OK);
                        end if;
                        if not V_OK or else JVal = 0 or else JVal > Unsigned_64 (Unsigned_32'Last) then
                           Send_JSON_Error ("400 Bad Request", "valid job id required", Req.Keep_Alive, Send_OK);
                        else
                           Remote_Jobs.Cancel (W.Job_Id (JVal), JState);
                           BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""state"":");
                           BT.Append_JSON_String (JSON_Buf, Len, Job_State_Name (JState));
                           BT.Append_Text (JSON_Buf, Len, "}");
                           Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                               JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                        end if;
                     end;
                  end if;

               when BH.Route_API_Files =>
                  if not Active_Grants (W.Files) then
                     Send_JSON_Error ("403 Forbidden", "Workspace file scope not granted", Req.Keep_Alive, Send_OK);
                  else
                     declare
                        P_Buf : String (1 .. W.Maximum_Name_Bytes) := [others => ' '];
                        P_Len : Natural := 0;
                        P_OK  : Boolean := False;
                        Mode_Buf : String (1 .. 16) := [others => ' '];
                        Mode_Len : Natural := 0;
                        Mode_OK  : Boolean := False;
                        St    : W.Status;
                        FLen  : Natural := 0;
                     begin
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "path", P_Buf, P_Len, P_OK);
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "mode", Mode_Buf, Mode_Len, Mode_OK);
                        declare
                           Path_S : constant String := (if P_OK then P_Buf (1 .. P_Len) else "");
                        begin
                           if Req.Method = BH.Method_Get then
                              if Mode_OK and then Mode_Buf (1 .. Mode_Len) = "stat" and then Path_S'Length > 0 then
                                 declare
                                    FSize : Unsigned_64 := 0;
                                    FDig  : W.Digest := [others => 0];
                                    DHex  : String (1 .. 64);
                                 begin
                                    Remote_Files.Stat (W.Workspace, Path_S, FSize, FDig, St);
                                    if St /= W.OK then
                                       Send_JSON_Error ("404 Not Found", "stat failed: " & Status_Name (St),
                                                        Req.Keep_Alive, Send_OK);
                                    else
                                       for K in 1 .. 32 loop
                                          DHex (2 * K - 1) := Hex_Char (Shift_Right (FDig (K), 4));
                                          DHex (2 * K)     := Hex_Char (FDig (K));
                                       end loop;
                                       BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""size"":");
                                       BT.Append_U64 (JSON_Buf, Len, FSize);
                                       BT.Append_Text (JSON_Buf, Len, ",""sha256"":""");
                                       BT.Append_Text (JSON_Buf, Len, DHex);
                                       BT.Append_Text (JSON_Buf, Len, """}");
                                       Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                           JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                                    end if;
                                 end;
                              elsif Mode_OK and then Mode_Buf (1 .. Mode_Len) = "read" and then Path_S'Length > 0 then
                                 --  Stream arbitrarily large files (>32 KiB) chunk by chunk with X-SHA256!
                                 declare
                                    FSize     : Unsigned_64 := 0;
                                    FDig      : W.Digest := [others => 0];
                                    DHex      : String (1 .. 64);
                                    Off_Buf   : String (1 .. 24) := [others => ' '];
                                    Off_Len   : Natural := 0;
                                    Off_Found : Boolean := False;
                                    Off_OK    : Boolean := False;
                                    Start_Off : Unsigned_64 := 0;
                                    CRLF      : constant String := ASCII.CR & ASCII.LF;
                                 begin
                                    BH.Query_Param (Req.Query (1 .. Req.Query_Len), "offset", Off_Buf, Off_Len, Off_Found);
                                    if Off_Found then
                                       Parse_Dec_U64 (Off_Buf (1 .. Off_Len), Start_Off, Off_OK);
                                       if not Off_OK then
                                          Start_Off := 0;
                                       end if;
                                    end if;
                                    Remote_Files.Stat (W.Workspace, Path_S, FSize, FDig, St);
                                    if St /= W.OK then
                                       Send_JSON_Error ("404 Not Found", "file read failed: " & Status_Name (St),
                                                        Req.Keep_Alive, Send_OK);
                                    else
                                       if Start_Off > FSize then
                                          Start_Off := FSize;
                                       end if;
                                       for K in 1 .. 32 loop
                                          DHex (2 * K - 1) := Hex_Char (Shift_Right (FDig (K), 4));
                                          DHex (2 * K)     := Hex_Char (FDig (K));
                                       end loop;
                                       declare
                                          Rem_Len : constant Unsigned_64 := FSize - Start_Off;
                                          Hdr     : constant String :=
                                            "HTTP/1.1 200 OK" & CRLF &
                                            "Content-Type: application/octet-stream" & CRLF &
                                            "Content-Length: " & Trim_U64 (Rem_Len) & CRLF &
                                            "X-SHA256: " & DHex & CRLF &
                                            "X-Content-Type-Options: nosniff" & CRLF &
                                            "Cache-Control: no-store" & CRLF &
                                            "Connection: " & (if Req.Keep_Alive then "keep-alive" else "close") & CRLF & CRLF;
                                          Cur_Off : Unsigned_64 := Start_Off;
                                       begin
                                          Remote_TLS.Write_All (Hdr, Deadline (15_000), Send_OK);
                                          while Send_OK and then Cur_Off < FSize loop
                                             Remote_Files.Get
                                               (W.Workspace, Path_S, W.File_Offset (Cur_Off), Wire_Buf, FLen, St);
                                             exit when St /= W.OK or else FLen = 0;
                                             declare
                                                Chunk_S : String (1 .. FLen);
                                             begin
                                                for K in 1 .. FLen loop
                                                   Chunk_S (K) := Character'Val (Wire_Buf (K));
                                                end loop;
                                                Remote_TLS.Write_All (Chunk_S, Deadline (30_000), Send_OK);
                                             end;
                                             Cur_Off := Cur_Off + Unsigned_64 (FLen);
                                          end loop;
                                       end;
                                    end if;
                                 end;
                              else
                                 Remote_Files.List (W.Workspace, Path_S, Wire_Buf, FLen, St);
                                 if St /= W.OK then
                                    Send_JSON_Error ("404 Not Found", "list failed: " & Status_Name (St),
                                                     Req.Keep_Alive, Send_OK);
                                 else
                                    declare
                                       Txt : String (1 .. FLen);
                                    begin
                                       for K in 1 .. FLen loop
                                          Txt (K) := Character'Val (Wire_Buf (K));
                                       end loop;
                                       BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""path"":");
                                       BT.Append_JSON_String (JSON_Buf, Len, Path_S);
                                       BT.Append_Text (JSON_Buf, Len, ",""entries"":");
                                       BT.Append_JSON_String (JSON_Buf, Len, Txt);
                                       BT.Append_Text (JSON_Buf, Len, "}");
                                       Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                           JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                                    end;
                                 end if;
                              end if;
                           elsif Req.Method = BH.Method_Put then
                              if Path_S'Length = 0 or else Body_Len > W.Maximum_Chunk_Bytes then
                                 Send_JSON_Error ("400 Bad Request", "path required and chunk <= 32 KiB",
                                                  Req.Keep_Alive, Send_OK);
                              else
                                 --  Supports both single-shot PUT (<=32 KiB) and multi-chunk SHA-256
                                 --  verified uploads (?offset=N&commit=0|1&size=TOTAL&sha256=<64hex>).
                                 declare
                                    Off_Buf  : String (1 .. 24) := [others => ' '];
                                    Off_Len  : Natural := 0;
                                    Off_Fnd  : Boolean := False;
                                    Com_Buf  : String (1 .. 8) := [others => ' '];
                                    Com_Len  : Natural := 0;
                                    Com_Fnd  : Boolean := False;
                                    Sz_Buf   : String (1 .. 24) := [others => ' '];
                                    Sz_Len   : Natural := 0;
                                    Sz_Fnd   : Boolean := False;
                                    Sha_Buf  : String (1 .. 64) := [others => ' '];
                                    Sha_Len  : Natural := 0;
                                    Sha_Fnd  : Boolean := False;
                                    Off_Val  : Unsigned_64 := 0;
                                    Sz_Val   : Unsigned_64 := 0;
                                    Parse_OK : Boolean := False;
                                    Do_Comm  : Boolean := True;
                                    Dig      : Auth_TOTP.SHA256_Digest_Bytes := [others => 0];
                                    W_Dig    : W.Digest := [others => 0];
                                    Sha_OK   : Boolean := False;
                                 begin
                                    BH.Query_Param (Req.Query (1 .. Req.Query_Len), "offset", Off_Buf, Off_Len, Off_Fnd);
                                    BH.Query_Param (Req.Query (1 .. Req.Query_Len), "commit", Com_Buf, Com_Len, Com_Fnd);
                                    BH.Query_Param (Req.Query (1 .. Req.Query_Len), "size", Sz_Buf, Sz_Len, Sz_Fnd);
                                    BH.Query_Param (Req.Query (1 .. Req.Query_Len), "sha256", Sha_Buf, Sha_Len, Sha_Fnd);
                                    if Off_Fnd then
                                       Parse_Dec_U64 (Off_Buf (1 .. Off_Len), Off_Val, Parse_OK);
                                       if not Parse_OK then
                                          Off_Val := 0;
                                       end if;
                                    end if;
                                    if Com_Fnd then
                                       Do_Comm := (Com_Buf (1 .. Com_Len) = "1" or else Com_Buf (1 .. Com_Len) = "true");
                                    end if;
                                    if Sz_Fnd then
                                       Parse_Dec_U64 (Sz_Buf (1 .. Sz_Len), Sz_Val, Parse_OK);
                                       if not Parse_OK then
                                          Sz_Val := Off_Val + Unsigned_64 (Body_Len);
                                       end if;
                                    else
                                       Sz_Val := Off_Val + Unsigned_64 (Body_Len);
                                    end if;

                                    St := W.OK;
                                    if Body_Len > 0 then
                                       declare
                                          Data_B : W.Byte_Array (1 .. Body_Len);
                                       begin
                                          for K in 1 .. Body_Len loop
                                             Data_B (K) := Character'Pos (Body_Buf (K));
                                          end loop;
                                          Remote_Files.Put (W.Workspace, Path_S, W.File_Offset (Off_Val), Data_B, St);
                                       end;
                                    end if;

                                    if St = W.OK and then Do_Comm then
                                       if Sha_Fnd and then Sha_Len = 64 then
                                          Parse_Hex_FP (Sha_Buf, Dig, Sha_OK);
                                       elsif not Off_Fnd and then not Sz_Fnd then
                                          declare
                                             Raw_B : Auth_TOTP.Byte_Array (1 .. Body_Len);
                                          begin
                                             for K in 1 .. Body_Len loop
                                                Raw_B (K) := Character'Pos (Body_Buf (K));
                                             end loop;
                                             Auth_TOTP.SHA256_Digest (Raw_B, Dig);
                                             Sha_OK := True;
                                          end;
                                       end if;
                                       if not Sha_OK then
                                          Send_JSON_Error ("400 Bad Request", "commit requires valid 64-hex sha256",
                                                           Req.Keep_Alive, Send_OK);
                                          exit when not Send_OK or else not Req.Keep_Alive;
                                          goto Next_Request;
                                       end if;
                                       for K in 1 .. 32 loop
                                          W_Dig (K) := Dig (K);
                                       end loop;
                                       Remote_Files.Commit (W.Workspace, Path_S, W.File_Offset (Sz_Val), W_Dig, St);
                                    end if;

                                    if St = W.OK then
                                       BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""offset"":");
                                       BT.Append_U64 (JSON_Buf, Len, Off_Val);
                                       BT.Append_Text (JSON_Buf, Len, ",""written"":");
                                       BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (Body_Len));
                                       BT.Append_Text (JSON_Buf, Len, ",""committed"":");
                                       BT.Append_Text (JSON_Buf, Len, (if Do_Comm then "true" else "false"));
                                       BT.Append_Text (JSON_Buf, Len, "}");
                                       Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                           JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                                    elsif St = W.Integrity_Mismatch then
                                       Send_JSON_Error ("409 Conflict", "SHA-256 integrity mismatch on commit",
                                                        Req.Keep_Alive, Send_OK);
                                    else
                                       Send_JSON_Error ("500 Internal Server Error", "write failed: " & Status_Name (St),
                                                        Req.Keep_Alive, Send_OK);
                                    end if;
                                 end;
                              end if;
                           else
                              if Path_S'Length = 0 then
                                 Send_JSON_Error ("400 Bad Request", "path required", Req.Keep_Alive, Send_OK);
                              else
                                 Remote_Files.Remove (W.Workspace, Path_S, St);
                                 if St = W.OK then
                                    Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                        "{""ok"":true}", Req.Keep_Alive, Send_OK);
                                 else
                                    Send_JSON_Error ("404 Not Found", "remove failed: " & Status_Name (St),
                                                     Req.Keep_Alive, Send_OK);
                                 end if;
                              end if;
                           end if;
                        end;
                     end;
                  end if;

               when BH.Route_API_Screen =>
                  if not Active_Grants (W.Capture) then
                     Send_JSON_Error ("403 Forbidden", "Screen capture scope not enabled on Consent Card",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Cap_Res : W.Capture_Result;
                        CW, CH  : Natural := 0;
                        Pix     : System.Address := System.Null_Address;
                        PSize   : Unsigned_64 := 0;
                        PDig    : W.Digest;
                        St      : W.Status;
                        Cap_Nm  : constant String := "bridge-live.png";
                        CRLF    : constant String := ASCII.CR & ASCII.LF;
                     begin
                        Remote_Capture.Take (0, (0, 0, 0, 0), Cap_Res, CW, CH, Pix);
                        Remote_Capture.Note ("bridge screen", Cap_Res);
                        if Cap_Res /= W.Captured or else CW = 0 or else CH = 0 then
                           Send_JSON_Error ("403 Forbidden", Remote_Capture.Reason (Cap_Res),
                                            Req.Keep_Alive, Send_OK);
                        else
                           Remote_Capture.Save_PNG (Cap_Nm, CW, CH, Pix, PSize, PDig, St);
                           if St /= W.OK or else PSize = 0 then
                              Send_JSON_Error ("500 Internal Server Error", "PNG encode failed",
                                               Req.Keep_Alive, Send_OK);
                           else
                              declare
                                 Hdr : constant String :=
                                   "HTTP/1.1 200 OK" & CRLF &
                                   "Content-Type: image/png" & CRLF &
                                   "Content-Length: " & Trim_U64 (PSize) & CRLF &
                                   "Cache-Control: no-store" & CRLF &
                                   "Connection: " & (if Req.Keep_Alive then "keep-alive" else "close") & CRLF & CRLF;
                                 Off : Unsigned_64 := 0;
                                 Got : Natural := 0;
                              begin
                                 Remote_TLS.Write_All (Hdr, Deadline (15_000), Send_OK);
                                 while Send_OK and then Off < PSize loop
                                    Remote_Files.Get (W.Captures, Cap_Nm, W.File_Offset (Off), Wire_Buf, Got, St);
                                    exit when St /= W.OK or else Got = 0;
                                    declare
                                       Chunk_S : String (1 .. Got);
                                    begin
                                       for K in 1 .. Got loop
                                          Chunk_S (K) := Character'Val (Wire_Buf (K));
                                       end loop;
                                       Remote_TLS.Write_All (Chunk_S, Deadline (30_000), Send_OK);
                                    end;
                                    Off := Off + Unsigned_64 (Got);
                                 end loop;
                              end;
                           end if;
                        end if;
                     end;
                  end if;

               when BH.Route_API_Zone_Freeze | BH.Route_API_Zone_Unfreeze | BH.Route_API_Zone_Revoke =>
                  if not Remote_Consent.Upgrades_Allowed (Approved_Scopes) then
                     Send_JSON_Error ("403 Forbidden", "Zone lifecycle control requires elevated approval",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        D_Buf : String (1 .. 24) := [others => ' '];
                        D_Len : Natural := 0;
                        D_OK  : Boolean := False;
                        D_W   : Unsigned_64 := 0;
                        H_OK  : Boolean := False;
                        Z_OK  : Boolean := False;
                        Op    : constant Unsigned_32 :=
                          (case Req.Route is
                              when BH.Route_API_Zone_Freeze   => DCA.Op_Domain_Freeze,
                              when BH.Route_API_Zone_Unfreeze => DCA.Op_Domain_Unfreeze,
                              when others                     => DCA.Op_Domain_Revoke);
                     begin
                        Extract_JSON_Field (Body_Buf (1 .. Body_Len), "domain", D_Buf, D_Len, D_OK);
                        if not D_OK then
                           BH.Query_Param (Req.Query (1 .. Req.Query_Len), "domain", D_Buf, D_Len, D_OK);
                        end if;
                        if D_OK then
                           Parse_Hex_U64 (D_Buf (1 .. D_Len), D_W, H_OK);
                        end if;
                        if not H_OK then
                           Send_JSON_Error ("400 Bad Request", "valid hex domain id required",
                                            Req.Keep_Alive, Send_OK);
                        else
                           if Req.Route = BH.Route_API_Zone_Revoke then
                              BW.Stop_Zone_Workloads (D_W);
                           end if;
                           BT.Control_Zone (Op, D_W, Z_OK);
                           if Z_OK then
                              if Req.Route = BH.Route_API_Zone_Revoke then
                                 declare
                                    Lbl_B : String (1 .. 24) := [others => ' '];
                                    Lbl_L : Natural := 0;
                                    Lbl_F : Boolean := False;
                                    Rem_O : Boolean := False;
                                 begin
                                    Extract_JSON_Field (Body_Buf (1 .. Body_Len), "label", Lbl_B, Lbl_L, Lbl_F);
                                    if not Lbl_F then
                                       BH.Query_Param (Req.Query (1 .. Req.Query_Len), "label", Lbl_B, Lbl_L, Lbl_F);
                                    end if;
                                    if Lbl_F and then Lbl_L > 0 then
                                       BW.Remove_Zone_Blueprint (Lbl_B (1 .. Lbl_L), Rem_O);
                                       if Rem_O then
                                          null;
                                       end if;
                                    end if;
                                 end;
                              end if;
                              Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                  "{""ok"":true}", Req.Keep_Alive, Send_OK);
                           else
                              Send_JSON_Error ("403 Forbidden", "procmgr refused Zone control operation",
                                               Req.Keep_Alive, Send_OK);
                           end if;
                        end if;
                     end;
                  end if;

               when BH.Route_API_Zone_Spawn =>
                  if not Remote_Consent.Upgrades_Allowed (Approved_Scopes) then
                     Send_JSON_Error ("403 Forbidden", "Spawning Zones requires elevated approval",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Body_S  : constant String := Body_Buf (1 .. Body_Len);
                        L_Buf   : String (1 .. 24) := [others => ' '];
                        L_Len   : Natural := 0;
                        L_OK    : Boolean := False;
                        P_Buf   : String (1 .. 24) := [others => ' '];
                        P_Len   : Natural := 0;
                        P_OK    : Boolean := False;
                        C_Buf   : String (1 .. 16) := [others => ' '];
                        C_Len   : Natural := 0;
                        C_OK    : Boolean := False;
                        N_Buf   : String (1 .. 16) := [others => ' '];
                        N_Len   : Natural := 0;
                        N_OK    : Boolean := False;
                        S_Buf   : String (1 .. 88) := [others => ' '];
                        S_Len   : Natural := 0;
                        S_OK    : Boolean := False;
                        WL_Buf  : String (1 .. 64) := [others => ' '];
                        WL_Len  : Natural := 0;
                        WL_Fnd  : Boolean := False;
                        Pol_Buf : String (1 .. 16) := [others => ' '];
                        Pol_Len : Natural := 0;
                        Pol_Fnd : Boolean := False;
                        Par_W   : Unsigned_64 := 0;
                        H_OK    : Boolean := False;
                        Net_M   : Natural := 0;
                        P1_U64  : constant Unsigned_64 := Extract_JSON_U64 (Body_S, "port_first", 0);
                        P2_U64  : constant Unsigned_64 := Extract_JSON_U64 (Body_S, "port_last", P1_U64);
                        P1      : constant Unsigned_16 := Unsigned_16 (Unsigned_64'Min (P1_U64, 65_535));
                        P2      : constant Unsigned_16 := Unsigned_16 (Unsigned_64'Min (P2_U64, 65_535));
                        Do_Pers : constant Boolean := Extract_JSON_Bool (Body_S, "persist", True);
                        Shld    : constant Boolean := Extract_JSON_Bool (Body_S, "shielded", False);
                        Hdls    : constant Boolean := Extract_JSON_Bool (Body_S, "headless", False);
                        Ephm    : constant Boolean := Extract_JSON_Bool (Body_S, "ephemeral", False);
                        AlWr    : constant Boolean := Extract_JSON_Bool (Body_S, "allow_write", True);
                        RqHW    : constant Boolean := Extract_JSON_Bool (Body_S, "require_hw", False);
                        New_Id  : Unsigned_64 := 0;
                        Sp_OK   : Boolean := False;
                        Saved_B : Boolean := False;
                        WL_Id   : Unsigned_32 := 0;
                        WL_Pid  : Unsigned_64 := 0;
                        WL_OK   : Boolean := False;
                     begin
                        Extract_JSON_Field (Body_S, "label", L_Buf, L_Len, L_OK);
                        Extract_JSON_Field (Body_S, "parent", P_Buf, P_Len, P_OK);
                        Extract_JSON_Field (Body_S, "color", C_Buf, C_Len, C_OK);
                        Extract_JSON_Field (Body_S, "network", N_Buf, N_Len, N_OK);
                        Extract_JSON_Field (Body_S, "sub_path", S_Buf, S_Len, S_OK);
                        Extract_JSON_Field (Body_S, "workload", WL_Buf, WL_Len, WL_Fnd);
                        Extract_JSON_Field (Body_S, "restart", Pol_Buf, Pol_Len, Pol_Fnd);
                        if P_OK then
                           Parse_Hex_U64 (P_Buf (1 .. P_Len), Par_W, H_OK);
                           if not H_OK then
                              Par_W := 0;
                           end if;
                        end if;
                        if N_OK then
                           if N_Buf (1 .. N_Len) = "full" or else N_Buf (1 .. N_Len) = "lan" then
                              Net_M := 2;
                           elsif N_Buf (1 .. N_Len) = "web" or else N_Buf (1 .. N_Len) = "public" then
                              Net_M := 1;
                           else
                              Net_M := 0;
                           end if;
                        end if;
                        if not L_OK or else L_Len = 0 then
                           Send_JSON_Error ("400 Bad Request", "zone label required",
                                            Req.Keep_Alive, Send_OK);
                        else
                           BT.Spawn_Zone
                             (Parent_Word => Par_W,
                              Label       => L_Buf (1 .. L_Len),
                              Color_RGB   => (if C_OK then Parse_Color_RGB (C_Buf (1 .. C_Len)) else 16#10B981#),
                              Net_Mode    => Net_M,
                              Shielded    => Shld,
                              Headless    => Hdls,
                              Ephemeral   => Ephm,
                              Allow_Write => AlWr,
                              Require_HW  => RqHW,
                              Port_First  => P1,
                              Port_Last   => P2,
                              Sub_Path    => (if S_OK then S_Buf (1 .. S_Len) else ""),
                              New_Domain  => New_Id,
                              OK          => Sp_OK);
                           if Sp_OK then
                              declare
                                 Pol : constant BW.Restart_Policy :=
                                   (if Pol_Fnd then BW.Parse_Restart_Policy (Pol_Buf (1 .. Pol_Len))
                                    else BW.Restart_On_Failure);
                                 WL_S : constant String := (if WL_Fnd then WL_Buf (1 .. WL_Len) else "");
                              begin
                                 if Do_Pers then
                                    BW.Persist_Zone_Blueprint
                                      (Label       => L_Buf (1 .. L_Len),
                                       Color_Hex   => (if C_OK then C_Buf (1 .. C_Len) else "#10b981"),
                                       Net_Mode    => (if N_OK then N_Buf (1 .. N_Len) else "none"),
                                       Shielded    => Shld,
                                       Headless    => Hdls,
                                       Ephemeral   => Ephm,
                                       Allow_Write => AlWr,
                                       Require_HW  => RqHW,
                                       Port_First  => P1,
                                       Port_Last   => P2,
                                       Workload    => WL_S,
                                       Policy      => Pol,
                                       Saved       => Saved_B);
                                 end if;
                                 if WL_S'Length > 0 then
                                    BW.Launch_Workload
                                      (Domain_Word => New_Id,
                                       Zone_Label  => L_Buf (1 .. L_Len),
                                       Program     => WL_S,
                                       Policy      => Pol,
                                       Workload_Id => WL_Id,
                                       Pid_Word    => WL_Pid,
                                       OK          => WL_OK);
                                 end if;
                              end;
                              BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""domain"":""");
                              BT.Append_Hex64 (JSON_Buf, Len, New_Id);
                              BT.Append_Text (JSON_Buf, Len, """,""persisted"":");
                              BT.Append_Text (JSON_Buf, Len, (if Saved_B then "true" else "false"));
                              BT.Append_Text (JSON_Buf, Len, ",""workload_ok"":");
                              BT.Append_Text (JSON_Buf, Len, (if WL_OK then "true" else "false"));
                              BT.Append_Text (JSON_Buf, Len, ",""workload_id"":");
                              BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (WL_Id));
                              BT.Append_Text (JSON_Buf, Len, ",""workload_pid"":""");
                              BT.Append_Hex64 (JSON_Buf, Len, WL_Pid);
                              BT.Append_Text (JSON_Buf, Len, """}");
                              Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                  JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                           else
                              Send_JSON_Error ("403 Forbidden", "procmgr refused Zone spawn (policy / subdomain budget)",
                                               Req.Keep_Alive, Send_OK);
                           end if;
                        end if;
                     end;
                  end if;

               when BH.Route_API_Session_Revoke =>
                  if not Remote_Consent.Upgrades_Allowed (Approved_Scopes) then
                     Send_JSON_Error ("403 Forbidden", "Revoking sessions requires elevated approval",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Raw_FP   : String (1 .. 64) := [others => ' '];
                        Raw_Len  : Natural := 0;
                        Raw_OK   : Boolean := False;
                        Clean_FP : String (1 .. 16) := [others => '0'];
                        Clean_N  : Natural := 0;
                        Bound_D  : Unsigned_64 := 0;
                        Found_S  : Boolean := False;
                        Dom_Rev  : Boolean := False;
                     begin
                        Extract_JSON_Field (Body_Buf (1 .. Body_Len), "fp", Raw_FP, Raw_Len, Raw_OK);
                        if not Raw_OK then
                           BH.Query_Param (Req.Query (1 .. Req.Query_Len), "fp", Raw_FP, Raw_Len, Raw_OK);
                        end if;
                        if Raw_OK then
                           for I in 1 .. Raw_Len loop
                              declare
                                 C : Character := Raw_FP (I);
                              begin
                                 if C in 'A' .. 'F' then
                                    C := Character'Val (Character'Pos (C) + 32);
                                 end if;
                                 if C in '0' .. '9' | 'a' .. 'f' and then Clean_N < 16 then
                                    Clean_N := Clean_N + 1;
                                    Clean_FP (Clean_N) := C;
                                 end if;
                              end;
                           end loop;
                        end if;
                        if Clean_N < 8 then
                           Send_JSON_Error ("400 Bad Request", "valid session fingerprint required",
                                            Req.Keep_Alive, Send_OK);
                        else
                           BT.Revoke_Session (Clean_FP (1 .. Clean_N), Bound_D, Found_S);
                           for I in Enrolled'Range loop
                              if Enrolled (I).Used
                                and then Enrolled (I).FP_Hex (1 .. Clean_N) = Clean_FP (1 .. Clean_N)
                              then
                                 Enrolled (I).Used := False;
                              end if;
                           end loop;
                           if Bound_D /= 0 then
                              BT.Control_Zone (DCA.Op_Domain_Revoke, Bound_D, Dom_Rev);
                           end if;
                           Remote_Log.Note
                             ("bridge.audit: revoked session fp=" & Clean_FP (1 .. Clean_N));
                           BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""revoked"":true,""found"":");
                           BT.Append_Text (JSON_Buf, Len, (if Found_S then "true" else "false"));
                           BT.Append_Text (JSON_Buf, Len, ",""domain_revoked"":");
                           BT.Append_Text (JSON_Buf, Len, (if Dom_Rev then "true" else "false"));
                           BT.Append_Text (JSON_Buf, Len, "}");
                           Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                               JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                        end if;
                     end;
                  end if;

               when BH.Route_API_Workloads =>
                  if Req.Method = BH.Method_Get then
                     if not Active_Grants (W.Diagnose) then
                        Send_JSON_Error ("403 Forbidden", "Observe/diagnose scope not granted",
                                         Req.Keep_Alive, Send_OK);
                     else
                        declare
                           VDom : constant Unsigned_64 :=
                             (if DI."=" (Agent_Domain, DI.No_Domain) then 0 else DI.To_Word (Agent_Domain));
                        begin
                           BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""workloads"":[");
                           BW.Append_Workloads_JSON (JSON_Buf, Len, Visibility, VDom);
                           BT.Append_Text (JSON_Buf, Len, "]}");
                           Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                               JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                        end;
                     end if;
                  elsif not Remote_Consent.Upgrades_Allowed (Approved_Scopes) then
                     Send_JSON_Error ("403 Forbidden", "Workload supervision requires elevated approval",
                                      Req.Keep_Alive, Send_OK);
                  elsif Req.Method = BH.Method_Post then
                     declare
                        Body_S  : constant String := Body_Buf (1 .. Body_Len);
                        D_Buf   : String (1 .. 24) := [others => ' '];
                        D_Len   : Natural := 0;
                        D_OK    : Boolean := False;
                        Z_Buf   : String (1 .. 24) := [others => ' '];
                        Z_Len   : Natural := 0;
                        Z_OK    : Boolean := False;
                        P_Buf   : String (1 .. 64) := [others => ' '];
                        P_Len   : Natural := 0;
                        P_OK    : Boolean := False;
                        R_Buf   : String (1 .. 16) := [others => ' '];
                        R_Len   : Natural := 0;
                        R_OK    : Boolean := False;
                        D_W     : Unsigned_64 := 0;
                        H_OK    : Boolean := False;
                        WL_Id   : Unsigned_32 := 0;
                        WL_Pid  : Unsigned_64 := 0;
                        L_OK    : Boolean := False;
                     begin
                        Extract_JSON_Field (Body_S, "domain", D_Buf, D_Len, D_OK);
                        Extract_JSON_Field (Body_S, "zone", Z_Buf, Z_Len, Z_OK);
                        Extract_JSON_Field (Body_S, "program", P_Buf, P_Len, P_OK);
                        Extract_JSON_Field (Body_S, "restart", R_Buf, R_Len, R_OK);
                        if D_OK then
                           Parse_Hex_U64 (D_Buf (1 .. D_Len), D_W, H_OK);
                        end if;
                        if not H_OK or else not P_OK or else P_Len = 0 then
                           Send_JSON_Error ("400 Bad Request", "valid hex domain and program required",
                                            Req.Keep_Alive, Send_OK);
                        else
                           BW.Launch_Workload
                             (Domain_Word => D_W,
                              Zone_Label  => (if Z_OK then Z_Buf (1 .. Z_Len) else "Zone"),
                              Program     => P_Buf (1 .. P_Len),
                              Policy      => (if R_OK then BW.Parse_Restart_Policy (R_Buf (1 .. R_Len))
                                              else BW.Restart_On_Failure),
                              Workload_Id => WL_Id,
                              Pid_Word    => WL_Pid,
                              OK          => L_OK);
                           if L_OK then
                              BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""id"":");
                              BT.Append_U64 (JSON_Buf, Len, Unsigned_64 (WL_Id));
                              BT.Append_Text (JSON_Buf, Len, ",""pid"":""");
                              BT.Append_Hex64 (JSON_Buf, Len, WL_Pid);
                              BT.Append_Text (JSON_Buf, Len, """}");
                              Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                                  JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                           else
                              Send_JSON_Error ("403 Forbidden", "procmgr refused workload launch in target Zone",
                                               Req.Keep_Alive, Send_OK);
                           end if;
                        end if;
                     end;
                  else
                     --  DELETE /api/workloads?id=<N>
                     declare
                        Id_Buf : String (1 .. 16) := [others => ' '];
                        Id_Len : Natural := 0;
                        Id_OK  : Boolean := False;
                        V      : Unsigned_64 := 0;
                        V_OK   : Boolean := False;
                        Found  : Boolean := False;
                     begin
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "id", Id_Buf, Id_Len, Id_OK);
                        if not Id_OK then
                           Extract_JSON_Field (Body_Buf (1 .. Body_Len), "id", Id_Buf, Id_Len, Id_OK);
                        end if;
                        if Id_OK then
                           Parse_Dec_U64 (Id_Buf (1 .. Id_Len), V, V_OK);
                        end if;
                        if not V_OK or else V = 0 or else V > Unsigned_64 (Unsigned_32'Last) then
                           Send_JSON_Error ("400 Bad Request", "valid workload id required",
                                            Req.Keep_Alive, Send_OK);
                        else
                           BW.Stop_Workload (Unsigned_32 (V), Found);
                           BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""stopped"":");
                           BT.Append_Text (JSON_Buf, Len, (if Found then "true" else "false"));
                           BT.Append_Text (JSON_Buf, Len, "}");
                           Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                               JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                        end if;
                     end;
                  end if;

               when BH.Route_API_Blueprint =>
                  if Req.Method = BH.Method_Get then
                     if not Active_Grants (W.Diagnose) then
                        Send_JSON_Error ("403 Forbidden", "Observe/diagnose scope not granted",
                                         Req.Keep_Alive, Send_OK);
                     else
                        BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""entries"":[");
                        BW.Append_Persisted_JSON (JSON_Buf, Len);
                        BT.Append_Text (JSON_Buf, Len, "]}");
                        Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                            JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                     end if;
                  elsif not Remote_Consent.Upgrades_Allowed (Approved_Scopes) then
                     Send_JSON_Error ("403 Forbidden", "Persisting Blueprints requires elevated approval",
                                      Req.Keep_Alive, Send_OK);
                  elsif Req.Method = BH.Method_Put then
                     declare
                        Body_S  : constant String := Body_Buf (1 .. Body_Len);
                        L_Buf   : String (1 .. 24) := [others => ' '];
                        L_Len   : Natural := 0;
                        L_OK    : Boolean := False;
                        C_Buf   : String (1 .. 16) := [others => ' '];
                        C_Len   : Natural := 0;
                        C_OK    : Boolean := False;
                        N_Buf   : String (1 .. 16) := [others => ' '];
                        N_Len   : Natural := 0;
                        N_OK    : Boolean := False;
                        WL_Buf  : String (1 .. 64) := [others => ' '];
                        WL_Len  : Natural := 0;
                        WL_OK   : Boolean := False;
                        Pol_Buf : String (1 .. 16) := [others => ' '];
                        Pol_Len : Natural := 0;
                        Pol_OK  : Boolean := False;
                        P1_U64  : constant Unsigned_64 := Extract_JSON_U64 (Body_S, "port_first", 0);
                        P2_U64  : constant Unsigned_64 := Extract_JSON_U64 (Body_S, "port_last", P1_U64);
                        Saved   : Boolean := False;
                     begin
                        Extract_JSON_Field (Body_S, "label", L_Buf, L_Len, L_OK);
                        Extract_JSON_Field (Body_S, "color", C_Buf, C_Len, C_OK);
                        Extract_JSON_Field (Body_S, "network", N_Buf, N_Len, N_OK);
                        Extract_JSON_Field (Body_S, "workload", WL_Buf, WL_Len, WL_OK);
                        Extract_JSON_Field (Body_S, "restart", Pol_Buf, Pol_Len, Pol_OK);
                        if not L_OK or else L_Len = 0 then
                           Send_JSON_Error ("400 Bad Request", "label required", Req.Keep_Alive, Send_OK);
                        else
                           BW.Persist_Zone_Blueprint
                             (Label       => L_Buf (1 .. L_Len),
                              Color_Hex   => (if C_OK then C_Buf (1 .. C_Len) else "#10b981"),
                              Net_Mode    => (if N_OK then N_Buf (1 .. N_Len) else "none"),
                              Shielded    => Extract_JSON_Bool (Body_S, "shielded", False),
                              Headless    => Extract_JSON_Bool (Body_S, "headless", False),
                              Ephemeral   => Extract_JSON_Bool (Body_S, "ephemeral", False),
                              Allow_Write => Extract_JSON_Bool (Body_S, "allow_write", True),
                              Require_HW  => Extract_JSON_Bool (Body_S, "require_hw", False),
                              Port_First  => Unsigned_16 (Unsigned_64'Min (P1_U64, 65_535)),
                              Port_Last   => Unsigned_16 (Unsigned_64'Min (P2_U64, 65_535)),
                              Workload    => (if WL_OK then WL_Buf (1 .. WL_Len) else ""),
                              Policy      => (if Pol_OK then BW.Parse_Restart_Policy (Pol_Buf (1 .. Pol_Len))
                                              else BW.Restart_On_Failure),
                              Saved       => Saved);
                           BT.Append_Text (JSON_Buf, Len, "{""ok"":");
                           BT.Append_Text (JSON_Buf, Len, (if Saved then "true" else "false"));
                           BT.Append_Text (JSON_Buf, Len, "}");
                           Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                               JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                        end if;
                     end;
                  else
                     --  DELETE /api/blueprint?label=<name>
                     declare
                        L_Buf : String (1 .. 24) := [others => ' '];
                        L_Len : Natural := 0;
                        L_OK  : Boolean := False;
                        Rem_O : Boolean := False;
                     begin
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "label", L_Buf, L_Len, L_OK);
                        if not L_OK then
                           Extract_JSON_Field (Body_Buf (1 .. Body_Len), "label", L_Buf, L_Len, L_OK);
                        end if;
                        if not L_OK or else L_Len = 0 then
                           Send_JSON_Error ("400 Bad Request", "label required", Req.Keep_Alive, Send_OK);
                        else
                           BW.Remove_Zone_Blueprint (L_Buf (1 .. L_Len), Rem_O);
                           BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""removed"":");
                           BT.Append_Text (JSON_Buf, Len, (if Rem_O then "true" else "false"));
                           BT.Append_Text (JSON_Buf, Len, "}");
                           Send_HTTP_Response ("200 OK", "application/json; charset=utf-8",
                                               JSON_Buf (1 .. Len), Req.Keep_Alive, Send_OK);
                        end if;
                     end;
                  end if;

               when BH.Route_API_Stream =>
                  --  Standards-compliant Server-Sent Events (text/event-stream)
                  --  stream for live topology, logs, or build jobs (BRIDGE-002 M3).
                  if not Active_Grants (W.Diagnose) then
                     Send_JSON_Error ("403 Forbidden", "Observe/diagnose scope not granted",
                                      Req.Keep_Alive, Send_OK);
                  else
                     declare
                        Top_Buf : String (1 .. 16) := [others => ' '];
                        Top_Len : Natural := 0;
                        Top_OK  : Boolean := False;
                        Svc_Buf : String (1 .. 64) := [others => ' '];
                        Svc_Len : Natural := 0;
                        Svc_OK  : Boolean := False;
                        Cnt_Buf : String (1 .. 8) := [others => ' '];
                        Cnt_Len : Natural := 0;
                        Cnt_OK  : Boolean := False;
                        Cnt_Val : Unsigned_64 := 1;
                        P_OK    : Boolean := False;
                        Frames  : Positive := 1;
                        CRLF    : constant String := ASCII.CR & ASCII.LF;
                        LF      : constant Character := ASCII.LF;
                        Hdr     : constant String :=
                          "HTTP/1.1 200 OK" & CRLF &
                          "Content-Type: text/event-stream; charset=utf-8" & CRLF &
                          "Cache-Control: no-store" & CRLF &
                          "X-Accel-Buffering: no" & CRLF &
                          "Connection: close" & CRLF & CRLF &
                          "retry: 2000" & LF;
                     begin
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "topic", Top_Buf, Top_Len, Top_OK);
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "service", Svc_Buf, Svc_Len, Svc_OK);
                        BH.Query_Param (Req.Query (1 .. Req.Query_Len), "count", Cnt_Buf, Cnt_Len, Cnt_OK);
                        if Cnt_OK then
                           Parse_Dec_U64 (Cnt_Buf (1 .. Cnt_Len), Cnt_Val, P_OK);
                           if P_OK and then Cnt_Val >= 1 and then Cnt_Val <= 5 then
                              Frames := Positive (Cnt_Val);
                           end if;
                        end if;
                        declare
                           Topic : constant String :=
                             (if Top_OK then Top_Buf (1 .. Top_Len) else "topology");
                        begin
                           Remote_TLS.Write_All (Hdr, Deadline (15_000), Send_OK);
                           for Seq in 1 .. Frames loop
                              exit when not Send_OK;
                              Len := 0;
                              if Topic = "logs" then
                                 declare
                                    Svc   : constant String := (if Svc_OK then Svc_Buf (1 .. Svc_Len) else "procmgr");
                                    Ev_OK : Boolean := False;
                                    Take  : Natural;
                                 begin
                                    Remote_Host.Evaluate ("(logs.recent """ & Svc & """)", Ev_OK);
                                    Take := Natural'Min (Remote_Host.Result_Length, 24_000);
                                    BT.Append_Text (JSON_Buf, Len, "{""ok"":");
                                    BT.Append_Text (JSON_Buf, Len, (if Ev_OK then "true" else "false"));
                                    BT.Append_Text (JSON_Buf, Len, ",""service"":");
                                    BT.Append_JSON_String (JSON_Buf, Len, Svc);
                                    BT.Append_Text (JSON_Buf, Len, ",""result"":");
                                    BT.Append_JSON_String (JSON_Buf, Len, Remote_Host.Result_Part (0, Take));
                                    BT.Append_Text (JSON_Buf, Len, "}");
                                 end;
                              elsif Topic = "jobs" then
                                 Remote_Jobs.Pump;
                                 BT.Append_Text (JSON_Buf, Len, "{""ok"":true,""running"":");
                                 BT.Append_Text (JSON_Buf, Len, (if Remote_Jobs.Running then "true" else "false"));
                                 BT.Append_Text (JSON_Buf, Len, "}");
                              else
                                 BT.Build_Topology_JSON
                                   (Peer_Name       => Peer_Name (1 .. Peer_Name_Len),
                                    Peer_FP_Hex     => Peer_FP_Hex,
                                    Agent_Domain    => Agent_Domain,
                                    Approved_Scopes => Approved_Scopes,
                                    Active_Grants   => Active_Grants,
                                    Visibility      => Visibility,
                                    Auth_Kind       => Auth_Kind (1 .. Auth_Kind_Len),
                                    Buf             => JSON_Buf,
                                    Len             => Len);
                              end if;
                              declare
                                 Pre  : constant String :=
                                   "id: " & Trim_U64 (Unsigned_64 (Seq)) & LF &
                                   "event: " & Topic & LF &
                                   "data: ";
                                 Post : constant String := LF & LF;
                              begin
                                 Remote_TLS.Write_All (Pre, Deadline (15_000), Send_OK);
                                 if Send_OK and then Len > 0 then
                                    Remote_TLS.Write_All (JSON_Buf (1 .. Len), Deadline (20_000), Send_OK);
                                 end if;
                                 if Send_OK then
                                    Remote_TLS.Write_All (Post, Deadline (10_000), Send_OK);
                                 end if;
                              end;
                           end loop;
                           Send_OK := False;
                        end;
                     end;
                  end if;

               when others =>
                  Send_JSON_Error ("404 Not Found", "unhandled route", Req.Keep_Alive, Send_OK);
            end case;
            exit when not Send_OK or else not Req.Keep_Alive;
         end;

         <<Next_Request>>
      end loop;
   end Serve_HTTP_Connection;

end Bridge_Server;
