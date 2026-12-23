------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-level app-developer client for first-class CuBit Login Helpers
--  (SEC-029.7).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Deadlines;
with CuBit.Handles.IPC;
with CuBit.Interface_Activation;
with CuBit.Interface_Client;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Secure_Zero;
with CuBit.TLS_Protocol;

package body CuBit.Login_Helper_Client is
   package HIPC renames CuBit.Handles.IPC;
   package IA   renames CuBit.Interface_Activation;
   package TP   renames CuBit.TLS_Protocol;

   use type H.Endpoint;
   use type IA.Activation_Status;
   use type LHP.Connection_ID;
   use type LHP.Login_Protocol;

   function Decode_Outcome (Raw : Unsigned_64) return LHP.Login_Outcome;
   procedure Close_Endpoint (EP : in out H.Endpoint);
   procedure Authenticate_HTTP
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Proto         : LHP.Login_Protocol;
      Secret_Name   : String;
      Username      : String;
      Header_Name   : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String;
      Outcome       : out LHP.Login_Outcome);

   function Decode_Outcome (Raw : Unsigned_64) return LHP.Login_Outcome is
   begin
      case Raw is
         when 0 => return LHP.Authenticated;
         when 1 => return LHP.Auth_Rejected;
         when 2 => return LHP.Protocol_Error;
         when 3 => return LHP.Secret_Denied;
         when 4 => return LHP.Loan_Invalid;
         when 5 => return LHP.Peer_Mismatch;
         when 6 => return LHP.Timed_Out;
         when 7 => return LHP.Helper_Unavailable;
         when others => return LHP.Protocol_Error;
      end case;
   end Decode_Outcome;

   procedure Close_Endpoint (EP : in out H.Endpoint) is
      Ign : HIPC.Close_Result;
      pragma Unreferenced (Ign);
   begin
      if EP /= H.No_Endpoint then
         Ign := HIPC.Close (EP);
         EP  := H.No_Endpoint;
      end if;
   end Close_Endpoint;

   procedure Authenticate
     (Procmgr_EP  : H.Endpoint;
      TLS_EP      : H.Endpoint;
      Connection  : LHP.Connection_ID;
      Proto       : LHP.Login_Protocol;
      Secret_Name : String;
      Username    : String;
      IMAP_Tag    : String := "";
      Outcome     : out LHP.Login_Outcome)
   is
      Helper_EP  : H.Endpoint := H.No_Endpoint;
      Helper_PID : Unsigned_64 := 0;
      Bind_St    : IA.Activation_Status := IA.Status_Not_Available;
      Lend_Msg   : Message := NULL_MESSAGE;
      Lend_Tag   : MessageTag;
      Loan_Tok   : Unsigned_64 := 0;
      Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK    : Boolean := False;
      Auth_Msg   : Message := NULL_MESSAGE;
      Auth_Tag   : MessageTag;
      DL         : Unsigned_64;
   begin
      Outcome := LHP.Helper_Unavailable;

      if Procmgr_EP = H.No_Endpoint or else TLS_EP = H.No_Endpoint
        or else Connection = LHP.No_Connection
      then
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      if Secret_Name'Length not in 1 .. LHP.Maximum_Secret_Name_Bytes
        or else Username'Length not in 1 .. LHP.Maximum_Username_Bytes
        or else Proto not in LHP.IMAP_Login | LHP.SMTP_Auth_Plain
        or else (Proto = LHP.IMAP_Login and then IMAP_Tag'Length not in 1 .. LHP.Maximum_IMAP_Tag_Bytes)
        or else (Proto = LHP.SMTP_Auth_Plain and then IMAP_Tag'Length /= 0)
      then
         Outcome := LHP.Protocol_Error;
         return;
      end if;

      CuBit.Interface_Client.Bind
        (Procmgr_EP   => Procmgr_EP,
         Contract     => LHP.Contract_For_Protocol (Proto),
         Timeout_Ms   => 5_000,
         Provider_EP  => Helper_EP,
         Provider_PID => Helper_PID,
         Status       => Bind_St);
      if Bind_St /= IA.Status_OK or else Helper_EP = H.No_Endpoint or else Helper_PID = 0 then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      DL := CuBit.Deadlines.Kernel_Word
        (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + LHP.Loan_Timeout_Ms + 2_000));

      Lend_Msg.tag :=
        (label => TP.Lend_Connection_To_Login_Helper_Operation, length => 4,
         protocol => 0, ipc => <>, reserved => 0);
      Lend_Msg.words := [Unsigned_64 (Connection), Helper_PID, 0, 0];
      Lend_Tag := capCall (TLS_EP, Lend_Msg, DL);
      if Ending_Of (Lend_Tag) /= Call_Answered or else Lend_Tag.label /= TP.Reply_OK
        or else Lend_Msg.words (0) = 0
      then
         Close_Endpoint (Helper_EP);
         Outcome := (if Ending_Of (Lend_Tag) = Call_Timed_Out then LHP.Timed_Out else LHP.Loan_Invalid);
         return;
      end if;
      Loan_Tok := Lend_Msg.words (0);

      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      declare
         Buf : array (0 .. 4_095) of Unsigned_8 with Import, Address => Loan.Base;
      begin
         Buf := [others => 0];
         Buf (LHP.Auth_Off_Name_Len) := Unsigned_8 (Secret_Name'Length);
         Buf (LHP.Auth_Off_User_Len) := Unsigned_8 (Username'Length);
         Buf (LHP.Auth_Off_Tag_Len)  := Unsigned_8 (IMAP_Tag'Length);
         for I in 0 .. Secret_Name'Length - 1 loop
            Buf (LHP.Auth_Off_Name + I) :=
              Unsigned_8 (Character'Pos (Secret_Name (Secret_Name'First + I)));
         end loop;
         for I in 0 .. Username'Length - 1 loop
            Buf (LHP.Auth_Off_Username + I) :=
              Unsigned_8 (Character'Pos (Username (Username'First + I)));
         end loop;
         for I in 0 .. IMAP_Tag'Length - 1 loop
            Buf (LHP.Auth_Off_IMAP_Tag + I) :=
              Unsigned_8 (Character'Pos (IMAP_Tag (IMAP_Tag'First + I)));
         end loop;
      end;

      Auth_Msg.tag :=
        (label => LHP.Authenticate_Operation, length => 4,
         protocol => 0, ipc => <>, reserved => 0);
      Auth_Msg.words :=
        [Unsigned_64 (Connection), Loan_Tok,
         Unsigned_64 (LHP.Login_Protocol'Enum_Rep (Proto)),
         Unsigned_64 (LHP.Auth_Request_Bytes)];
      Auth_Tag := CuBit.Memory_Loans.Call_Lending
        (Helper_EP, Auth_Msg, Loan, Writable => False, Deadline => DL);

      CuBit.Secure_Zero.Wipe_Span (Loan.Base, 4_096);
      CuBit.Memory_Loans.Close (Loan);
      Close_Endpoint (Helper_EP);

      if Ending_Of (Auth_Tag) = Call_Timed_Out then
         Outcome := LHP.Timed_Out;
      elsif Ending_Of (Auth_Tag) /= Call_Answered then
         Outcome := LHP.Helper_Unavailable;
      elsif Auth_Tag.label = LHP.Reply_OK then
         Outcome := LHP.Authenticated;
      else
         Outcome := Decode_Outcome (Auth_Msg.words (0));
      end if;
   end Authenticate;

   procedure Authenticate_IMAP
     (Procmgr_EP  : H.Endpoint;
      TLS_EP      : H.Endpoint;
      Connection  : LHP.Connection_ID;
      Secret_Name : String;
      Username    : String;
      IMAP_Tag    : String := "A001";
      Outcome     : out LHP.Login_Outcome)
   is
   begin
      Authenticate
        (Procmgr_EP  => Procmgr_EP,
         TLS_EP      => TLS_EP,
         Connection  => Connection,
         Proto       => LHP.IMAP_Login,
         Secret_Name => Secret_Name,
         Username    => Username,
         IMAP_Tag    => IMAP_Tag,
         Outcome     => Outcome);
   end Authenticate_IMAP;

   procedure Authenticate_HTTP
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Proto         : LHP.Login_Protocol;
      Secret_Name   : String;
      Username      : String;
      Header_Name   : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String;
      Outcome       : out LHP.Login_Outcome)
   is
      Helper_EP  : H.Endpoint := H.No_Endpoint;
      Helper_PID : Unsigned_64 := 0;
      Bind_St    : IA.Activation_Status := IA.Status_Not_Available;
      Lend_Msg   : Message := NULL_MESSAGE;
      Lend_Tag   : MessageTag;
      Loan_Tok   : Unsigned_64 := 0;
      Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK    : Boolean := False;
      Auth_Msg   : Message := NULL_MESSAGE;
      Auth_Tag   : MessageTag;
      DL         : Unsigned_64;
   begin
      Outcome := LHP.Helper_Unavailable;

      if Procmgr_EP = H.No_Endpoint or else TLS_EP = H.No_Endpoint
        or else Connection = LHP.No_Connection
      then
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      if Secret_Name'Length not in 1 .. LHP.Maximum_Secret_Name_Bytes
        or else Path'Length not in 1 .. LHP.Maximum_HTTP_Path_Bytes
        or else Extra_Headers'Length > LHP.Maximum_HTTP_Extra_Bytes
        or else (Proto = LHP.HTTP_Basic
                 and then (Username'Length not in 1 .. LHP.Maximum_Username_Bytes
                           or else Header_Name'Length /= 0))
        or else (Proto = LHP.HTTP_API_Key
                 and then (Header_Name'Length not in 1 .. LHP.Maximum_HTTP_Header_Name_Bytes
                           or else Username'Length /= 0))
        or else (Proto = LHP.HTTP_Bearer
                 and then (Username'Length /= 0 or else Header_Name'Length /= 0))
      then
         Outcome := LHP.Protocol_Error;
         return;
      end if;

      CuBit.Interface_Client.Bind
        (Procmgr_EP   => Procmgr_EP,
         Contract     => LHP.Contract_HTTP_Auth,
         Timeout_Ms   => 5_000,
         Provider_EP  => Helper_EP,
         Provider_PID => Helper_PID,
         Status       => Bind_St);
      if Bind_St /= IA.Status_OK or else Helper_EP = H.No_Endpoint or else Helper_PID = 0 then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      DL := CuBit.Deadlines.Kernel_Word
        (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + LHP.Loan_Timeout_Ms + 2_000));

      Lend_Msg.tag :=
        (label => TP.Lend_Connection_To_Login_Helper_Operation, length => 4,
         protocol => 0, ipc => <>, reserved => 0);
      Lend_Msg.words := [Unsigned_64 (Connection), Helper_PID, 0, 0];
      Lend_Tag := capCall (TLS_EP, Lend_Msg, DL);
      if Ending_Of (Lend_Tag) /= Call_Answered or else Lend_Tag.label /= TP.Reply_OK
        or else Lend_Msg.words (0) = 0
      then
         Close_Endpoint (Helper_EP);
         Outcome := (if Ending_Of (Lend_Tag) = Call_Timed_Out then LHP.Timed_Out else LHP.Loan_Invalid);
         return;
      end if;
      Loan_Tok := Lend_Msg.words (0);

      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      declare
         Buf : array (0 .. 4_095) of Unsigned_8 with Import, Address => Loan.Base;
      begin
         Buf := [others => 0];
         Buf (LHP.HTTP_Off_Name_Len)     := Unsigned_8 (Secret_Name'Length);
         Buf (LHP.HTTP_Off_Method)       := Unsigned_8 (LHP.HTTP_Method'Enum_Rep (Method));
         Buf (LHP.HTTP_Off_User_Len)     := Unsigned_8 (Username'Length);
         Buf (LHP.HTTP_Off_Hdr_Name_Len) := Unsigned_8 (Header_Name'Length);
         Buf (LHP.HTTP_Off_Path_Len)     := Unsigned_8 (Path'Length mod 256);
         Buf (LHP.HTTP_Off_Path_Len + 1) := Unsigned_8 (Path'Length / 256);
         Buf (LHP.HTTP_Off_Extra_Len)    := Unsigned_8 (Extra_Headers'Length mod 256);
         Buf (LHP.HTTP_Off_Extra_Len + 1) := Unsigned_8 (Extra_Headers'Length / 256);
         for I in 0 .. Secret_Name'Length - 1 loop
            Buf (LHP.HTTP_Off_Name + I) :=
              Unsigned_8 (Character'Pos (Secret_Name (Secret_Name'First + I)));
         end loop;
         for I in 0 .. Username'Length - 1 loop
            Buf (LHP.HTTP_Off_Username + I) :=
              Unsigned_8 (Character'Pos (Username (Username'First + I)));
         end loop;
         for I in 0 .. Header_Name'Length - 1 loop
            Buf (LHP.HTTP_Off_Header_Name + I) :=
              Unsigned_8 (Character'Pos (Header_Name (Header_Name'First + I)));
         end loop;
         for I in 0 .. Path'Length - 1 loop
            Buf (LHP.HTTP_Off_Path + I) :=
              Unsigned_8 (Character'Pos (Path (Path'First + I)));
         end loop;
         for I in 0 .. Extra_Headers'Length - 1 loop
            Buf (LHP.HTTP_Off_Extra + I) :=
              Unsigned_8 (Character'Pos (Extra_Headers (Extra_Headers'First + I)));
         end loop;
      end;

      Auth_Msg.tag :=
        (label => LHP.Authenticate_Operation, length => 4,
         protocol => 0, ipc => <>, reserved => 0);
      Auth_Msg.words :=
        [Unsigned_64 (Connection), Loan_Tok,
         Unsigned_64 (LHP.Login_Protocol'Enum_Rep (Proto)),
         Unsigned_64 (LHP.HTTP_Auth_Request_Bytes)];
      Auth_Tag := CuBit.Memory_Loans.Call_Lending
        (Helper_EP, Auth_Msg, Loan, Writable => False, Deadline => DL);

      CuBit.Secure_Zero.Wipe_Span (Loan.Base, 4_096);
      CuBit.Memory_Loans.Close (Loan);
      Close_Endpoint (Helper_EP);

      if Ending_Of (Auth_Tag) = Call_Timed_Out then
         Outcome := LHP.Timed_Out;
      elsif Ending_Of (Auth_Tag) /= Call_Answered then
         Outcome := LHP.Helper_Unavailable;
      elsif Auth_Tag.label = LHP.Reply_OK then
         Outcome := LHP.Authenticated;
      else
         Outcome := Decode_Outcome (Auth_Msg.words (0));
      end if;
   end Authenticate_HTTP;

   procedure Authenticate_HTTP_Bearer
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Secret_Name   : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String := "";
      Outcome       : out LHP.Login_Outcome)
   is
   begin
      Authenticate_HTTP
        (Procmgr_EP    => Procmgr_EP,
         TLS_EP        => TLS_EP,
         Connection    => Connection,
         Proto         => LHP.HTTP_Bearer,
         Secret_Name   => Secret_Name,
         Username      => "",
         Header_Name   => "",
         Method        => Method,
         Path          => Path,
         Extra_Headers => Extra_Headers,
         Outcome       => Outcome);
   end Authenticate_HTTP_Bearer;

   procedure Authenticate_HTTP_Basic
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Secret_Name   : String;
      Username      : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String := "";
      Outcome       : out LHP.Login_Outcome)
   is
   begin
      Authenticate_HTTP
        (Procmgr_EP    => Procmgr_EP,
         TLS_EP        => TLS_EP,
         Connection    => Connection,
         Proto         => LHP.HTTP_Basic,
         Secret_Name   => Secret_Name,
         Username      => Username,
         Header_Name   => "",
         Method        => Method,
         Path          => Path,
         Extra_Headers => Extra_Headers,
         Outcome       => Outcome);
   end Authenticate_HTTP_Basic;

   procedure Authenticate_HTTP_API_Key
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Secret_Name   : String;
      Header_Name   : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String := "";
      Outcome       : out LHP.Login_Outcome)
   is
   begin
      Authenticate_HTTP
        (Procmgr_EP    => Procmgr_EP,
         TLS_EP        => TLS_EP,
         Connection    => Connection,
         Proto         => LHP.HTTP_API_Key,
         Secret_Name   => Secret_Name,
         Username      => "",
         Header_Name   => Header_Name,
         Method        => Method,
         Path          => Path,
         Extra_Headers => Extra_Headers,
         Outcome       => Outcome);
   end Authenticate_HTTP_API_Key;

   procedure Authenticate_SMTP_Plain
     (Procmgr_EP  : H.Endpoint;
      TLS_EP      : H.Endpoint;
      Connection  : LHP.Connection_ID;
      Secret_Name : String;
      Username    : String;
      Outcome     : out LHP.Login_Outcome)
   is
   begin
      Authenticate
        (Procmgr_EP  => Procmgr_EP,
         TLS_EP      => TLS_EP,
         Connection  => Connection,
         Proto       => LHP.SMTP_Auth_Plain,
         Secret_Name => Secret_Name,
         Username    => Username,
         IMAP_Tag    => "",
         Outcome     => Outcome);
   end Authenticate_SMTP_Plain;

   procedure SSH_Get_Public_Key
     (Procmgr_EP  : H.Endpoint;
      Secret_Name : String;
      Public_Key  : out SSH_Public_Key_Bytes;
      Outcome     : out LHP.Login_Outcome)
   is
      Helper_EP  : H.Endpoint := H.No_Endpoint;
      Helper_PID : Unsigned_64 := 0;
      Bind_St    : IA.Activation_Status := IA.Status_Not_Available;
      Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK    : Boolean := False;
      Req        : Message := NULL_MESSAGE;
      Tag        : MessageTag;
      DL         : Unsigned_64;
   begin
      Public_Key := [others => 0];
      Outcome    := LHP.Helper_Unavailable;

      if Procmgr_EP = H.No_Endpoint then
         return;
      end if;
      if Secret_Name'Length not in 1 .. LHP.Maximum_Secret_Name_Bytes then
         Outcome := LHP.Protocol_Error;
         return;
      end if;

      CuBit.Interface_Client.Bind
        (Procmgr_EP   => Procmgr_EP,
         Contract     => LHP.Contract_SSH_Sign,
         Timeout_Ms   => 5_000,
         Provider_EP  => Helper_EP,
         Provider_PID => Helper_PID,
         Status       => Bind_St);
      if Bind_St /= IA.Status_OK or else Helper_EP = H.No_Endpoint or else Helper_PID = 0 then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      declare
         Buf : array (0 .. 4_095) of Unsigned_8 with Import, Address => Loan.Base;
      begin
         Buf := [others => 0];
         for I in 0 .. Secret_Name'Length - 1 loop
            Buf (LHP.SSH_Off_Secret_Name + I) :=
              Unsigned_8 (Character'Pos (Secret_Name (Secret_Name'First + I)));
         end loop;
      end;

      DL := CuBit.Deadlines.Kernel_Word
        (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + LHP.Loan_Timeout_Ms));
      Req.tag :=
        (label => LHP.SSH_Get_Public_Key_Operation, length => 4,
         protocol => 0, ipc => <>, reserved => 0);
      Req.words := [Unsigned_64 (Secret_Name'Length), 0, 0, 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Helper_EP, Req, Loan, Writable => True, Deadline => DL);

      if Ending_Of (Tag) = Call_Timed_Out then
         Outcome := LHP.Timed_Out;
      elsif Ending_Of (Tag) /= Call_Answered then
         Outcome := LHP.Helper_Unavailable;
      elsif Tag.label = LHP.Reply_OK then
         declare
            Buf : constant array (0 .. LHP.SSH_Public_Key_Bytes - 1) of Unsigned_8
              with Import, Address => Loan.Base;
         begin
            for I in Public_Key'Range loop
               Public_Key (I) := Buf (I);
            end loop;
         end;
         Outcome := LHP.Authenticated;
      else
         Outcome := Decode_Outcome (Req.words (0));
      end if;

      CuBit.Secure_Zero.Wipe_Span (Loan.Base, 4_096);
      CuBit.Memory_Loans.Close (Loan);
      Close_Endpoint (Helper_EP);
   end SSH_Get_Public_Key;

   procedure SSH_Sign_Userauth
     (Procmgr_EP  : H.Endpoint;
      Secret_Name : String;
      To_Sign     : SSH_Byte_Array;
      Signature   : out SSH_Signature_Bytes;
      Outcome     : out LHP.Login_Outcome)
   is
      Helper_EP  : H.Endpoint := H.No_Endpoint;
      Helper_PID : Unsigned_64 := 0;
      Bind_St    : IA.Activation_Status := IA.Status_Not_Available;
      Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK    : Boolean := False;
      Req        : Message := NULL_MESSAGE;
      Tag        : MessageTag;
      DL         : Unsigned_64;
   begin
      Signature := [others => 0];
      Outcome   := LHP.Helper_Unavailable;

      if Procmgr_EP = H.No_Endpoint then
         return;
      end if;
      if Secret_Name'Length not in 1 .. LHP.Maximum_Secret_Name_Bytes
        or else To_Sign'Length not in 1 .. LHP.SSH_Max_To_Sign_Bytes
      then
         Outcome := LHP.Protocol_Error;
         return;
      end if;

      CuBit.Interface_Client.Bind
        (Procmgr_EP   => Procmgr_EP,
         Contract     => LHP.Contract_SSH_Sign,
         Timeout_Ms   => 5_000,
         Provider_EP  => Helper_EP,
         Provider_PID => Helper_PID,
         Status       => Bind_St);
      if Bind_St /= IA.Status_OK or else Helper_EP = H.No_Endpoint or else Helper_PID = 0 then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         Close_Endpoint (Helper_EP);
         Outcome := LHP.Helper_Unavailable;
         return;
      end if;

      declare
         Buf : array (0 .. 4_095) of Unsigned_8 with Import, Address => Loan.Base;
      begin
         Buf := [others => 0];
         for I in 0 .. Secret_Name'Length - 1 loop
            Buf (LHP.SSH_Off_Secret_Name + I) :=
              Unsigned_8 (Character'Pos (Secret_Name (Secret_Name'First + I)));
         end loop;
         for I in 0 .. To_Sign'Length - 1 loop
            Buf (LHP.SSH_Off_To_Sign + I) := To_Sign (To_Sign'First + I);
         end loop;
      end;

      DL := CuBit.Deadlines.Kernel_Word
        (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + LHP.Loan_Timeout_Ms));
      Req.tag :=
        (label => LHP.SSH_Sign_Userauth_Operation, length => 4,
         protocol => 0, ipc => <>, reserved => 0);
      Req.words := [Unsigned_64 (Secret_Name'Length), Unsigned_64 (To_Sign'Length), 0, 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Helper_EP, Req, Loan, Writable => True, Deadline => DL);

      if Ending_Of (Tag) = Call_Timed_Out then
         Outcome := LHP.Timed_Out;
      elsif Ending_Of (Tag) /= Call_Answered then
         Outcome := LHP.Helper_Unavailable;
      elsif Tag.label = LHP.Reply_OK then
         declare
            Buf : constant array (0 .. LHP.SSH_Signature_Bytes - 1) of Unsigned_8
              with Import, Address => Loan.Base;
         begin
            for I in Signature'Range loop
               Signature (I) := Buf (I);
            end loop;
         end;
         Outcome := LHP.Authenticated;
      else
         Outcome := Decode_Outcome (Req.words (0));
      end if;

      CuBit.Secure_Zero.Wipe_Span (Loan.Base, 4_096);
      CuBit.Memory_Loans.Close (Loan);
      Close_Endpoint (Helper_EP);
   end SSH_Sign_Userauth;

end CuBit.Login_Helper_Client;
