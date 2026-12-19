------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with Desktop_Logs;

package body Desktop_Capture with SPARK_Mode => Off is
   package MO renames CuBit.Handles.Memory_Objects;
   package P renames Desktop_Capture_Policy;
   use type System.Address;
   use type P.Decision, P.Session, DC.Status;

   LF : constant Character := Character'Val (10);

   function memcpy (Dest, Src : System.Address; Len : Storage_Count) return System.Address
     with Import, Convention => C, External_Name => "memcpy";

   Policy : P.State := P.Initial;
   Peer_Text : String (1 .. DC.Peer_Text_Bytes) := [others => ' '];
   Peer_Last : DC.Peer_Length := 0;
   --  Captures answered since Desktop started (the reply's serial).
   Serial : Unsigned_64 := 0;
   Remote_Connected : Boolean := False;
   Show_Window_Requested : Boolean := False;

   function Handles (Label : Unsigned_32) return Boolean is
     (Label = DC.Announce_Label or else Label = DC.Capture_Label);

   function Session return P.Session is (Policy.Holder);
   function Peer return String is (Peer_Text (1 .. Peer_Last));
   function Allowed return Boolean is (Policy.Allowed);
   function Marked return Boolean is (Policy.Marked);
   function Mark_End return Unsigned_64 is (Policy.Mark_End);
   function Remote_Available return Boolean is
     (Remote_Connected or else Policy.Holder /= P.No_Session);

   procedure Request_Show_Window is
   begin
      Show_Window_Requested := True;
      Desktop_Logs.Write ("desktop: remote access window requested" & LF);
   end Request_Show_Window;

   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Value'Image;
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Process_Text (From : CuBit.Messages.Process_ID) return String is
     ("process " & Decimal (CuBit.Messages.To_Word (From)));

   function Answer (Result : DC.Status; W0, W1, W2 : Unsigned_64 := 0) return CuBit.Messages.Message is
     (tag => (label => DC.Status'Enum_Rep (Result), length => 3, protocol => 0, ipc => <>, reserved => 0),
      authorityTag => 0, words => [0 => W0, 1 => W1, 2 => W2, 3 => 0], senderDomain => <>);

   procedure Set_Allowed (On : Boolean; Now : Unsigned_64) is
      Ignore : P.Decision;
      Was : constant Boolean := Policy.Allowed;
   begin
      P.Step (Policy, (Kind => P.Set_Allowed, Now => Now, Allowed => On), Ignore);
      if Policy.Allowed /= Was then
         Desktop_Logs.Write ("desktop: screen capture " &
           (if Policy.Allowed then "allowed" else "not allowed") &
           " for the remote session (by the person at the device)" & LF);
      end if;
   end Set_Allowed;

   procedure Tick (Now : Unsigned_64; Changed : out Boolean) is
      Ignore : P.Decision;
      Was : constant Boolean := Policy.Marked;
   begin
      P.Step (Policy, (Kind => P.Tick, Now => Now), Ignore);
      Changed := Was and then not Policy.Marked;
   end Tick;

   ---------------------------------------------------------------------------
   --  Announce
   ---------------------------------------------------------------------------
   procedure Announce
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message; Now : Unsigned_64;
      Reply : out CuBit.Messages.Message; Changed : out Boolean)
   is
      Holder : P.Session;
      Text : String (1 .. DC.Peer_Text_Bytes) := [others => ' '];
      Last : DC.Peer_Length := 0;
      Ignore : P.Decision;
      New_Pairing : Boolean;
   begin
      Changed := False;
      if Request.tag.length /= DC.Request_Words then
         Reply := Answer (DC.Invalid_Request);
         return;
      end if;
      --  words (0) = 3: lightweight poll from ccl-remote asking whether the
      --  person clicked Apps -> Development -> Remote Access to open/reopen
      --  the pairing code window.
      if Request.words (0) = 3 then
         declare
            Wanted : constant Unsigned_64 := (if Show_Window_Requested then 1 else 0);
         begin
            Remote_Connected := True;
            Show_Window_Requested := False;
            Reply := Answer (DC.Captured, W0 => Wanted);
            return;
         end;
      end if;
      if Request.words (0) > 2 then
         Reply := Answer (DC.Invalid_Request);
         return;
      end if;
      Holder := (case Request.words (0) is
                    when 0 => P.No_Session, when 1 => P.Listening, when others => P.Paired);
      Remote_Connected := Holder /= P.No_Session;
      --  The peer's address: printable bytes up to the first NUL.
      Scan :
      for Word in 1 .. 3 loop
         for B in 0 .. 7 loop
            declare
               Byte : constant Unsigned_64 := Shift_Right (Request.words (Word), B * 8) and 16#FF#;
            begin
               exit Scan when Byte = 0;
               if Byte not in Character'Pos (' ') .. Character'Pos ('~') then
                  Reply := Answer (DC.Invalid_Request);
                  return;
               end if;
               Last := Last + 1;
               Text (Last) := Character'Val (Byte);
            end;
         end loop;
      end loop Scan;
      New_Pairing := Holder = P.Paired and then
        (Policy.Holder /= P.Paired or else Text (1 .. Last) /= Peer_Text (1 .. Peer_Last));
      Changed := Holder /= Policy.Holder or else Text (1 .. Last) /= Peer_Text (1 .. Peer_Last);
      P.Step (Policy, (Kind => P.Announce, Now => Now, Holder => Holder, New_Pairing => New_Pairing), Ignore);
      Peer_Text := Text;
      Peer_Last := (if Holder = P.Paired then Last else 0);
      if Changed then
         Desktop_Logs.Write ("desktop: remote session (" & Process_Text (From) & ") " &
           (case Holder is
               when P.No_Session => "ended",
               when P.Listening => "listening, not paired",
               when P.Paired => "paired with " & Peer) &
           "; screen capture " & (if Policy.Allowed then "allowed" else "off") & LF);
      end if;
      Reply := Answer (DC.Captured, (if Policy.Allowed then 1 else 0));
   end Announce;

   ---------------------------------------------------------------------------
   --  Capture
   ---------------------------------------------------------------------------
   procedure Copy_Area_Redacted
     (From   : CuBit.Messages.Process_ID;
      Frame  : Desktop_Capture.Frame;
      Where  : DC.Area;
      Bytes  : Unsigned_64;
      Masks  : Mask_List;
      OK     : out Boolean)
   is
      Buf_Mem      : MO.Memory := MO.No_Memory;
      Mapped       : System.Address := System.Null_Address;
      Mapped_Bytes : Unsigned_64 := 0;
      Acquired     : Boolean := False;
   begin
      OK := False;
      CuBit.Memory_Loans.Map_Offered
        (From => From, Min_Bytes => Bytes, Writable => True,
         Mem => Buf_Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired or else Mapped = System.Null_Address then
         return;
      end if;
      declare
         Row_Width : constant Natural := Where.Width;
         Row_Bytes : constant Storage_Count := Storage_Count (Row_Width) * DC.Bytes_Per_Pixel;
         Mask_Fill : constant Unsigned_32 := 16#FF1E_252B#;
         --  SEC-027.4: Redact each scanline in a private compositor buffer BEFORE
         --  copying into the client's shared memory loan so a concurrent reader
         --  on another CPU can never race-observe raw Shielded/Lock/Prompt pixels.
         Row_Buf   : array (0 .. Row_Width - 1) of Unsigned_32 := [others => Mask_Fill];
         Ignore    : System.Address;
      begin
         for Row in 0 .. Where.Height - 1 loop
            declare
               PY : constant Natural := Where.Y + Row;
            begin
               if Masks.Full_Redact then
                  Row_Buf := [others => Mask_Fill];
               else
                  Ignore := memcpy
                    (Row_Buf'Address,
                     Frame.Address +
                       Storage_Offset (PY * Frame.Pitch) +
                       Storage_Offset (Where.X) * DC.Bytes_Per_Pixel,
                     Row_Bytes);
                  if Masks.Count > 0 then
                     for M_Idx in 1 .. Masks.Count loop
                        declare
                           MR : Mask_Rect renames Masks.Items (M_Idx);
                        begin
                           if PY >= MR.Y and then PY < MR.Y + MR.H then
                              declare
                                 X0 : constant Natural := Natural'Max (MR.X, Where.X);
                                 X1 : constant Natural :=
                                   Natural'Min (MR.X + MR.W, Where.X + Row_Width);
                              begin
                                 if X0 < X1 then
                                    for PX in X0 .. X1 - 1 loop
                                       Row_Buf (PX - Where.X) := Mask_Fill;
                                    end loop;
                                 end if;
                              end;
                           end if;
                        end;
                     end loop;
                  end if;
               end if;
               Ignore := memcpy
                 (Mapped + Storage_Offset (Row) * Row_Bytes,
                  Row_Buf'Address,
                  Row_Bytes);
            end;
         end loop;
         Row_Buf := [others => 0];
      end;
      CuBit.Memory_Loans.Close_Mapped (Buf_Mem);
      OK := True;
   end Copy_Area_Redacted;

   procedure Capture
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Frames : Frame_Array; Now : Unsigned_64;
      Reply : out CuBit.Messages.Message; Changed : out Boolean;
      Masks : Mask_List)
   is
      Decision : P.Decision;
      Output : Output_Number;
      Wanted : DC.Area;
      Where : DC.Resolution;
      Bytes : Unsigned_64;
      Copied : Boolean := False;

      procedure Refuse (Why : DC.Status) is
      begin
         Desktop_Logs.Write ("desktop: screen capture refused for " & Process_Text (From) & ": " &
           DC.Reason (Why) & LF);
         Reply := Answer (Why);
      end Refuse;
   begin
      Changed := False;
      if Request.tag.length /= DC.Request_Words or else Request.words (0) /= 0 then
         Refuse (DC.Invalid_Request);
         return;
      end if;
      if Request.words (2) > Unsigned_64 (Output_Number'Last) then
         Refuse (DC.Bad_Output);
         return;
      end if;
      Output := Output_Number (Request.words (2));
      Wanted := DC.Decode_Area (Request.words (3));
      if not Frames (Output).Present or else Frames (Output).Address = System.Null_Address then
         Refuse ((if Frames (Output).Width = 0 then DC.Bad_Output else DC.No_Frame));
         return;
      end if;
      Where := DC.Resolve (Wanted, Frames (Output).Width, Frames (Output).Height);
      if not Where.Fits then
         Refuse (DC.Bad_Area);
         return;
      end if;
      Bytes := DC.Bytes_Of (Where.Chosen);
      if Request.words (1) < Bytes then
         --  Not a capture (the policy is not asked): the holder learns the
         --  size it needs and asks again with a buffer that holds it.
         Reply := Answer (DC.Buffer_Too_Small, DC.Encode_Size (Where.Chosen.Width, Where.Chosen.Height), Bytes);
         return;
      end if;
      --  The policy last: a malformed request never counts as a capture.
      P.Step (Policy, (Kind => P.Request, Now => Now), Decision);
      case Decision is
         when P.Refuse_No_Session => Refuse (DC.No_Session); return;
         when P.Refuse_Off => Refuse (DC.Capture_Off); return;
         when P.Refuse_Rate => Refuse (DC.Rate_Limited); return;
         when P.None | P.Capture => null;
      end case;
      Copy_Area_Redacted (From, Frames (Output), Where.Chosen, Bytes, Masks, Copied);
      if not Copied then
         Refuse (DC.Buffer_Refused);
         Changed := True;   --  the policy counted it (the mark shows an attempt that took effect)
         return;
      end if;
      Serial := Serial + 1;
      Changed := True;
      Desktop_Logs.Write ("desktop: screen captured for " & Process_Text (From) & ": output" &
        Output'Image & " " & Decimal (Unsigned_64 (Where.Chosen.Width)) & "x" &
        Decimal (Unsigned_64 (Where.Chosen.Height)) &
        (if DC.Is_Whole (Wanted) then "" else " at " & Decimal (Unsigned_64 (Where.Chosen.X)) & "," &
                                                  Decimal (Unsigned_64 (Where.Chosen.Y))) &
        " (capture" & Serial'Image & ")" & LF);
      Reply := Answer (DC.Captured, DC.Encode_Size (Where.Chosen.Width, Where.Chosen.Height), Bytes, Serial);
   end Capture;

   procedure Handle_Local
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Frames : Frame_Array; Area_Override : DC.Area; Use_Override : Boolean;
      Reply : out CuBit.Messages.Message; Masks : Mask_List := No_Masks)
   is
      Output : Output_Number;
      Wanted : DC.Area;
      Where  : DC.Resolution;
      Bytes  : Unsigned_64;
      Copied : Boolean := False;
   begin
      if Request.tag.label /= DC.Capture_Label or else Request.tag.length /= DC.Request_Words then
         Reply := Answer (DC.Invalid_Request);
         return;
      end if;
      if Request.words (2) > Unsigned_64 (Output_Number'Last) then
         Reply := Answer (DC.Bad_Output);
         return;
      end if;
      Output := Output_Number (Request.words (2));
      Wanted := (if Use_Override then Area_Override else DC.Decode_Area (Request.words (3)));
      if not Frames (Output).Present or else Frames (Output).Address = System.Null_Address then
         Reply := Answer ((if Frames (Output).Width = 0 then DC.Bad_Output else DC.No_Frame));
         return;
      end if;
      Where := DC.Resolve (Wanted, Frames (Output).Width, Frames (Output).Height);
      if not Where.Fits then
         Reply := Answer (DC.Bad_Area);
         return;
      end if;
      Bytes := DC.Bytes_Of (Where.Chosen);
      if Request.words (1) < Bytes then
         Reply := Answer (DC.Buffer_Too_Small, DC.Encode_Size (Where.Chosen.Width, Where.Chosen.Height), Bytes);
         return;
      end if;
      Copy_Area_Redacted (From, Frames (Output), Where.Chosen, Bytes, Masks, Copied);
      if not Copied then
         Reply := Answer (DC.Buffer_Refused);
         return;
      end if;
      Serial := Serial + 1;
      Desktop_Logs.Write ("desktop: local screenshot captured for " & Process_Text (From) & ": output" &
        Output'Image & " " & Decimal (Unsigned_64 (Where.Chosen.Width)) & "x" &
        Decimal (Unsigned_64 (Where.Chosen.Height)) &
        (if DC.Is_Whole (Wanted) then "" else " at " & Decimal (Unsigned_64 (Where.Chosen.X)) & "," &
                                                  Decimal (Unsigned_64 (Where.Chosen.Y))) &
        " (capture" & Serial'Image & ")" & LF);
      Reply := Answer (DC.Captured, DC.Encode_Size (Where.Chosen.Width, Where.Chosen.Height), Bytes, Serial);
   end Handle_Local;

   procedure Handle
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Frames : Frame_Array; Now : Unsigned_64;
      Reply : out CuBit.Messages.Message; Changed : out Boolean;
      Masks : Mask_List := No_Masks)
   is
   begin
      Changed := False;
      --  The badge first: a plain desktop endpoint learns nothing more.
      if Request.authorityTag /= DC.Authority_Tag then
         Desktop_Logs.Write ("desktop: display-capture request refused for " & Process_Text (From) &
           ": " & DC.Reason (DC.Not_Authorized) & LF);
         Reply := Answer (DC.Not_Authorized);
         return;
      end if;
      if Request.tag.label = DC.Announce_Label then
         Announce (From, Request, Now, Reply, Changed);
      else
         Capture (From, Request, Frames, Now, Reply, Changed, Masks);
      end if;
   end Handle;
end Desktop_Capture;
