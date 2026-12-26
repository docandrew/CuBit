------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  snapshots.svc: System Snapshots Coordinator (Slice 2B).
--
--  @description
--  Persistent coordinator owning @system/storehouse/profiles/system/ and
--  @system/storehouse/executables/. Enforces split observer/control badges
--  stamped by procmgr (CuBit.Snapshot_Protocol), rejects arbitrary caller
--  file paths (content-addressed digests or relative component builds only),
--  and runs an autonomous Try-It auto-revert watchdog so a broken desktop,
--  display, or network update automatically reverts when unconfirmed.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Broker_Domains;
with CuBit.Foundation;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Memory_Loans;
with CuBit.Snapshot_Protocol;
with Startup;
with System_Snapshots;
with System_Snapshots.Diff;
with System_Snapshots.Store;

procedure Main is
   package SP renames CuBit.Snapshot_Protocol;
   package SS renames System_Snapshots;
   package SSD renames System_Snapshots.Diff;
   package Store renames System_Snapshots.Store;
   package Snapshot_Domains is new CuBit.Broker_Domains
     (Ceiling        => Boolean,
      Empty_Ceiling  => False,
      Max_Partitions => 8);
   use type Store.Store_Status;
   use type Store.Switch_Outcome;

   LF : constant Character := ASCII.LF;

   --  Try-It auto-revert watchdog state (survives broken desktop/wifi/display).
   Try_Active      : Boolean := False;
   Try_Revert_To   : SS.Snapshot_Number := SS.Image_Snapshot;
   Try_Deadline_Ms : Unsigned_64 := 0;

   Client_Now : Process_ID := No_Process;

   procedure Send_Current
     (Label : Unsigned_32; Length : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignore : Unsigned_64;
   begin
      Ignore := reply
        (Client_Now,
         (tag => (label => Label, length => Length, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0, words => [W0, W1, W2, W3], senderDomain => <>));
   end Send_Current;

   procedure Refuse (Why : SP.Refusal) is
   begin
      Send_Current (SP.Reply_Error, 1, Unsigned_64 (SP.Refusal'Enum_Rep (Why)));
   end Refuse;

   function Try_Remaining_Seconds return Unsigned_64 is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if not Try_Active or else Now >= Try_Deadline_Ms then
         return 0;
      end if;
      return (Try_Deadline_Ms - Now + 999) / 1_000;
   end Try_Remaining_Seconds;

   --  Heap-allocated scratch text buffer (avoids large stack frames).
   type Text_Buf_Access is access String (1 .. SP.Buffer_Bytes);
   Scratch : constant Text_Buf_Access := new String (1 .. SP.Buffer_Bytes);

   function Write_To_Client_Loan
     (From : Process_ID; Text : String; Written : out Unsigned_64) return Boolean
   is
      Addr : System.Address;
      Mapped : Unsigned_64;
      Loan : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK : Boolean;
      Count : Natural;
   begin
      Written := 0;
      CuBit.Memory_Loans.Map_Offered
        (From, SP.Buffer_Bytes, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK then
         return False;
      end if;
      Count := Natural'Min (Text'Length, Natural (Unsigned_64'Min (Mapped, SP.Buffer_Bytes)));
      if Count > 0 then
         declare
            Dst : String (1 .. Count) with Import, Address => Addr;
         begin
            Dst := Text (Text'First .. Text'First + Count - 1);
         end;
      end if;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Written := Unsigned_64 (Count);
      return True;
   end Write_To_Client_Loan;

   function Safe_Rel_Path (Path : String) return Boolean is
   begin
      if Path'Length = 0 or else Path'Length > 192 then
         return False;
      end if;
      if Path (Path'First) = '/' or else Path (Path'First) = '@' then
         return False;
      end if;
      for I in Path'Range loop
         if Path (I) not in 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '/' | '.' | '-' | '_' then
            return False;
         end if;
         if I < Path'Last and then Path (I) = '.' and then Path (I + 1) = '.' then
            return False;
         end if;
      end loop;
      return True;
   end Safe_Rel_Path;

   procedure Arm_Try_Watchdog (Revert_To : SS.Snapshot_Number; Seconds : Unsigned_64) is
   begin
      if Seconds > 0 then
         Try_Active := True;
         Try_Revert_To := Revert_To;
         Try_Deadline_Ms := CuBit.Monotonic.Milliseconds + Seconds * 1_000;
         CuBit.Log.Warning
           ("snapshots: Try-It watchdog armed (" & Unsigned_64'Image (Seconds) &
            "s); will auto-revert to #" & SS.Snapshot_Number'Image (Revert_To) &
            " unless confirmed");
      else
         Try_Active := False;
      end if;
   end Arm_Try_Watchdog;

   procedure Check_Try_Watchdog is
      Report : Store.Action_Report;
   begin
      if not Try_Active then
         return;
      end if;
      if CuBit.Monotonic.Milliseconds < Try_Deadline_Ms then
         return;
      end if;
      CuBit.Log.Warning
        ("snapshots: Try-It deadline expired unconfirmed — auto-reverting to #" &
         SS.Snapshot_Number'Image (Try_Revert_To));
      Try_Active := False;
      Store.Switch_To_Snapshot
        (Target_Number => Try_Revert_To, Grace_Ms => 2_000, Health_Ms => 5_000, Report => Report);
      if Report.Outcome = Store.Activated then
         CuBit.Log.Info ("snapshots: Try-It auto-revert succeeded: " & Store.Report_Message (Report));
      else
         CuBit.Log.Warning ("snapshots: Try-It auto-revert outcome " &
                            Store.Switch_Outcome'Image (Report.Outcome) & ": " &
                            Store.Report_Message (Report));
      end if;
   end Check_Try_Watchdog;

   procedure Handle_Status is
      Cur, Lat : SS.Snapshot_Number;
      St : Store.Store_Status;
   begin
      Store.Numbers (Cur, Lat, St);
      if St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      Send_Current
        (SP.Reply_OK, 4,
         Unsigned_64 (Cur),
         Unsigned_64 (Lat),
         (if Try_Active then 1 else 0),
         Try_Remaining_Seconds);
   end Handle_Status;

   procedure Handle_List (From : Process_ID) is
      Cur, Lat : SS.Snapshot_Number;
      St, Read_St : Store.Store_Status;
      Snap : SS.Snapshot_Value;
      Pos : Natural := 0;
      Written : Unsigned_64;

      procedure Append (S : String) is
      begin
         if Pos + S'Length <= Scratch'Length then
            Scratch (Pos + 1 .. Pos + S'Length) := S;
            Pos := Pos + S'Length;
         end if;
      end Append;
   begin
      Store.Numbers (Cur, Lat, St);
      if St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      --  List newest first down to factory image #0.
      for N in reverse SS.Snapshot_Number range SS.Image_Snapshot .. Lat loop
         Store.Read_Snapshot (N, Snap, Read_St);
         if Read_St = Store.OK then
            Append (SSD.Summary_Line (Snap, Is_Current => N = Cur) & LF);
         end if;
      end loop;
      if not Write_To_Client_Loan (From, Scratch (1 .. Pos), Written) then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Send_Current (SP.Reply_OK, 2, Written, Unsigned_64 (Cur));
   end Handle_List;

   procedure Handle_Show (From : Process_ID; Request : Message) is
      N : constant Unsigned_64 := Request.words (0);
      Snap : SS.Snapshot_Value;
      St : Store.Store_Status;
      Written : Unsigned_64;
   begin
      if N > Unsigned_64 (SS.Snapshot_Number'Last) then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.Read_Snapshot (SS.Snapshot_Number (N), Snap, St);
      if St = Store.Not_Found then
         Refuse (SP.Not_Found);
         return;
      elsif St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      declare
         Text : constant String := SS.Record_Text (Snap);
      begin
         if not Write_To_Client_Loan (From, Text, Written) then
            Refuse (SP.Malformed_Request);
            return;
         end if;
         Send_Current (SP.Reply_OK, 1, Written);
      end;
   end Handle_Show;

   procedure Handle_Diff (From : Process_ID; Request : Message) is
      A : constant Unsigned_64 := Request.words (0);
      B : constant Unsigned_64 := Request.words (1);
      D : SSD.Snapshot_Diff;
      St : Store.Store_Status;
      Written : Unsigned_64;
   begin
      if A > Unsigned_64 (SS.Snapshot_Number'Last)
        or else B > Unsigned_64 (SS.Snapshot_Number'Last)
      then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.Compare_Snapshots (SS.Snapshot_Number (A), SS.Snapshot_Number (B), D, St);
      if St = Store.Not_Found then
         Refuse (SP.Not_Found);
         return;
      elsif St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      declare
         Text : constant String := SSD.Format_Diff (D);
      begin
         if not Write_To_Client_Loan (From, Text, Written) then
            Refuse (SP.Malformed_Request);
            return;
         end if;
         Send_Current (SP.Reply_OK, 1, Written);
      end;
   end Handle_Diff;

   procedure Handle_Export (From : Process_ID; Request : Message) is
      N : constant Unsigned_64 := Request.words (0);
      Len : Natural := 0;
      St : Store.Store_Status;
      Written : Unsigned_64;
   begin
      if N > Unsigned_64 (SS.Snapshot_Number'Last) then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.Export_Declarative_Snapshot (SS.Snapshot_Number (N), "", Scratch.all, Len, St);
      if St = Store.Not_Found then
         Refuse (SP.Not_Found);
         return;
      elsif St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      if not Write_To_Client_Loan (From, Scratch (1 .. Len), Written) then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Send_Current (SP.Reply_OK, 1, Written);
   end Handle_Export;

   procedure Reply_Action (From : Process_ID; Report : Store.Action_Report) is
      Msg_Text : constant String := Store.Report_Message (Report);
      Written  : Unsigned_64 := 0;
      OK       : Boolean;
      pragma Warnings (Off, Written);
      pragma Warnings (Off, OK);
   begin
      OK := Write_To_Client_Loan (From, Msg_Text, Written);
      Send_Current
        (SP.Reply_OK, 4,
         Unsigned_64 (Store.Switch_Outcome'Pos (Report.Outcome)),
         Unsigned_64 (Report.Detail),
         Unsigned_64 (Report.Current),
         Report.Running_PID);
   end Reply_Action;

   procedure Handle_Record (From : Process_ID; Request : Message) is
      Label_Len : constant Unsigned_64 := Request.words (0);
      Addr : System.Address;
      Mapped : Unsigned_64;
      Loan : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK : Boolean;
      Label : String (1 .. SS.Maximum_Label_Bytes) := [others => ' '];
      Len : Natural := 0;
      Report : Store.Action_Report;
   begin
      if Label_Len > SS.Maximum_Label_Bytes then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      if Label_Len > 0 then
         CuBit.Memory_Loans.Map_Offered
           (From, Label_Len, Writable => False, Mem => Loan, Base => Addr,
            Mapped_Bytes => Mapped, OK => OK);
         if not OK then
            Refuse (SP.Malformed_Request);
            return;
         end if;
         Len := Natural (Label_Len);
         declare
            Src : constant String (1 .. Len) with Import, Address => Addr;
         begin
            Label (1 .. Len) := Src;
         end;
         CuBit.Memory_Loans.Close_Mapped (Loan);
      end if;
      Store.Record_Snapshot (Label => Label (1 .. Len), Report => Report);
      if Report.Status /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      CuBit.Log.Info ("snapshots: recorded #" & SS.Snapshot_Number'Image (Report.Current) &
                      " '" & Label (1 .. Len) & "'");
      Send_Current (SP.Reply_OK, 1, Unsigned_64 (Report.Current));
   end Handle_Record;

   procedure Handle_Switch (From : Process_ID; Request : Message) is
      Target : constant Unsigned_64 := Request.words (0);
      Try_S  : constant Unsigned_64 := Request.words (1);
      Old_Cur, Lat : SS.Snapshot_Number;
      St : Store.Store_Status;
      Report : Store.Action_Report;
   begin
      if Target > Unsigned_64 (SS.Snapshot_Number'Last)
        or else not SP.Valid_Try_Seconds (Try_S)
      then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.Numbers (Old_Cur, Lat, St);
      if St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      Store.Switch_To_Snapshot
        (Target_Number => SS.Snapshot_Number (Target),
         Grace_Ms => 2_000, Health_Ms => 5_000, Report => Report);
      if Report.Status = Store.OK
        and then (Report.Outcome = Store.Activated
                  or else (Report.Outcome = Store.Unchanged and then Report.Current /= Old_Cur))
      then
         Arm_Try_Watchdog (Old_Cur, Try_S);
      end if;
      Reply_Action (From, Report);
   end Handle_Switch;

   procedure Handle_Rollback (From : Process_ID; Request : Message) is
      Try_S : constant Unsigned_64 := Request.words (0);
      Old_Cur, Lat : SS.Snapshot_Number;
      St : Store.Store_Status;
      Report : Store.Action_Report;
   begin
      if not SP.Valid_Try_Seconds (Try_S) then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.Numbers (Old_Cur, Lat, St);
      if St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      Store.Rollback (Grace_Ms => 2_000, Health_Ms => 5_000, Report => Report);
      if Report.Status = Store.OK
        and then (Report.Outcome = Store.Activated
                  or else (Report.Outcome = Store.Unchanged and then Report.Current /= Old_Cur))
      then
         Arm_Try_Watchdog (Old_Cur, Try_S);
      end if;
      Reply_Action (From, Report);
   end Handle_Rollback;

   procedure Handle_Revert_Service (From : Process_ID; Request : Message) is
      Svc_Len : constant Unsigned_64 := Request.words (0);
      Target  : constant Unsigned_64 := Request.words (1);
      Try_S   : constant Unsigned_64 := Request.words (2);
      Addr    : System.Address;
      Mapped  : Unsigned_64;
      Loan    : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK      : Boolean;
      Svc     : String (1 .. SS.Maximum_Service_Name_Bytes) := [others => ' '];
      Old_Cur, Lat : SS.Snapshot_Number;
      St : Store.Store_Status;
      Report : Store.Action_Report;
   begin
      if Svc_Len not in 1 .. SS.Maximum_Service_Name_Bytes
        or else Target > Unsigned_64 (SS.Snapshot_Number'Last)
        or else not SP.Valid_Try_Seconds (Try_S)
      then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, SP.Buffer_Bytes, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK or else Mapped < Svc_Len then
         if OK then CuBit.Memory_Loans.Close_Mapped (Loan); end if;
         Refuse (SP.Malformed_Request);
         return;
      end if;
      declare
         Src : constant String (1 .. Natural (Svc_Len)) with Import, Address => Addr;
      begin
         Svc (1 .. Natural (Svc_Len)) := Src;
      end;
      Store.Numbers (Old_Cur, Lat, St);
      if St /= Store.OK then
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Refuse (SP.Store_Error);
         return;
      end if;
      Store.Revert_Service
        (Service => Svc (1 .. Natural (Svc_Len)),
         Target_Number => SS.Snapshot_Number (Target),
         Grace_Ms => 2_000, Health_Ms => 5_000, Report => Report);
      if Report.Outcome = Store.Activated then
         Arm_Try_Watchdog (Old_Cur, Try_S);
      end if;
      declare
         Msg : constant String := Store.Report_Message (Report);
         Cap : constant Natural := Natural'Min (Natural (Mapped), Msg'Length);
      begin
         if Cap > 0 then
            declare
               Dst : String (1 .. Cap) with Import, Address => Addr;
            begin
               Dst := Msg (Msg'First .. Msg'First + Cap - 1);
            end;
         end if;
         if Cap < Natural (Mapped) then
            declare
               Z : Character with Import, Address => Addr + Storage_Offset (Cap);
            begin
               Z := ASCII.NUL;
            end;
         end if;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Send_Current
        (SP.Reply_OK, 3,
         Unsigned_64 (Store.Switch_Outcome'Enum_Rep (Report.Outcome)),
         Unsigned_64 (Report.Detail),
         Unsigned_64 (Report.Current));
   end Handle_Revert_Service;

   procedure Handle_Toggle_Star (Request : Message) is
      N : constant Unsigned_64 := Request.words (0);
      Starred : Boolean;
      St : Store.Store_Status;
   begin
      if N > Unsigned_64 (SS.Snapshot_Number'Last) then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.Toggle_Starred (SS.Snapshot_Number (N), Starred, St);
      if St = Store.Not_Found then
         Refuse (SP.Not_Found);
         return;
      elsif St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      Send_Current (SP.Reply_OK, 1, (if Starred then 1 else 0));
   end Handle_Toggle_Star;

   procedure Handle_Confirm_Try is
      Cur, Lat : SS.Snapshot_Number;
      St : Store.Store_Status;
   begin
      if not Try_Active then
         Refuse (SP.No_Try_Active);
         return;
      end if;
      Try_Active := False;
      Store.Numbers (Cur, Lat, St);
      CuBit.Log.Info ("snapshots: Try-It snapshot #" & SS.Snapshot_Number'Image (Cur) &
                      " confirmed permanent");
      Send_Current (SP.Reply_OK, 1, Unsigned_64 (Cur));
   end Handle_Confirm_Try;

   procedure Handle_Activate_Digest (From : Process_ID; Request : Message) is
      Svc_Len   : constant Unsigned_64 := Request.words (0);
      Try_S     : constant Unsigned_64 := Request.words (1);
      Label_Len : constant Unsigned_64 := Request.words (2);
      Need      : constant Unsigned_64 := Svc_Len + SS.Hex_Length + Label_Len;
      Addr      : System.Address;
      Mapped    : Unsigned_64;
      Loan      : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK        : Boolean;
      Svc       : String (1 .. SS.Maximum_Service_Name_Bytes) := [others => ' '];
      Hex_Str   : String (1 .. SS.Hex_Length) := [others => '0'];
      Label     : String (1 .. SS.Maximum_Label_Bytes) := [others => ' '];
      Dig       : SS.Digest;
      Valid_Dig : Boolean;
      Old_Cur, Lat : SS.Snapshot_Number;
      St        : Store.Store_Status;
      Report    : Store.Action_Report;
   begin
      if Svc_Len not in 1 .. SS.Maximum_Service_Name_Bytes
        or else Label_Len > SS.Maximum_Label_Bytes
        or else not SP.Valid_Try_Seconds (Try_S)
      then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, SP.Buffer_Bytes, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK or else Mapped < Need then
         if OK then CuBit.Memory_Loans.Close_Mapped (Loan); end if;
         Refuse (SP.Malformed_Request);
         return;
      end if;
      declare
         Src : constant String (1 .. Natural (Need)) with Import, Address => Addr;
         S_End : constant Natural := Natural (Svc_Len);
         D_End : constant Natural := S_End + SS.Hex_Length;
      begin
         Svc (1 .. S_End) := Src (1 .. S_End);
         Hex_Str := Src (S_End + 1 .. D_End);
         if Label_Len > 0 then
            Label (1 .. Natural (Label_Len)) := Src (D_End + 1 .. Natural (Need));
         end if;
      end;

      SS.From_Hex (Hex_Str, Dig, Valid_Dig);
      if not Valid_Dig then
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Refuse (SP.Invalid_Path);
         return;
      end if;
      Store.Numbers (Old_Cur, Lat, St);
      if St /= Store.OK then
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Refuse (SP.Store_Error);
         return;
      end if;
      Store.Activate_By_Digest
        (Service => Svc (1 .. Natural (Svc_Len)),
         Program_Digest => Dig,
         Grace_Ms => 2_000, Health_Ms => 5_000,
         Origin => SS.Local_Build,
         Label => Label (1 .. Natural (Label_Len)),
         Report => Report);
      if Report.Outcome = Store.Activated then
         Arm_Try_Watchdog (Old_Cur, Try_S);
      end if;
      declare
         Msg : constant String := Store.Report_Message (Report);
         Cap : constant Natural := Natural'Min (Natural (Mapped), Msg'Length);
      begin
         if Cap > 0 then
            declare
               Dst : String (1 .. Cap) with Import, Address => Addr;
            begin
               Dst := Msg (Msg'First .. Msg'First + Cap - 1);
            end;
         end if;
         if Cap < Natural (Mapped) then
            declare
               Z : Character with Import, Address => Addr + Storage_Offset (Cap);
            begin
               Z := ASCII.NUL;
            end;
         end if;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Send_Current
        (SP.Reply_OK, 3,
         Unsigned_64 (Store.Switch_Outcome'Enum_Rep (Report.Outcome)),
         Unsigned_64 (Report.Detail),
         Unsigned_64 (Report.Current));
   end Handle_Activate_Digest;

   procedure Handle_Build_Component (From : Process_ID; Request : Message) is
      Path_Len : constant Unsigned_64 := Request.words (0);
      Addr     : System.Address;
      Mapped   : Unsigned_64;
      Loan     : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK       : Boolean;
      Rel_Path : String (1 .. 192) := [others => ' '];
      Exit_Code : Integer := -1;
      Sum_Len  : Natural := 0;
      St       : Store.Store_Status;
      Written  : Unsigned_64 := 0;
   begin
      if Path_Len not in 1 .. 192 then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, SP.Buffer_Bytes, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK or else Mapped < Path_Len then
         if OK then CuBit.Memory_Loans.Close_Mapped (Loan); end if;
         Refuse (SP.Malformed_Request);
         return;
      end if;
      declare
         Src : constant String (1 .. Natural (Path_Len)) with Import, Address => Addr;
      begin
         Rel_Path (1 .. Natural (Path_Len)) := Src;
      end;

      if not Safe_Rel_Path (Rel_Path (1 .. Natural (Path_Len))) then
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Refuse (SP.Invalid_Path);
         return;
      end if;
      Store.Build_Component
        (Component_Rel_Path => Rel_Path (1 .. Natural (Path_Len)),
         Exit_Code => Exit_Code,
         Summary => Scratch.all,
         Summary_Length => Sum_Len,
         Status => St);
      if St /= Store.OK then
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Refuse (SP.Store_Error);
         return;
      end if;
      declare
         Cap : constant Natural := Natural'Min (Natural (Mapped), Sum_Len);
      begin
         if Cap > 0 then
            declare
               Dst : String (1 .. Cap) with Import, Address => Addr;
            begin
               Dst := Scratch (1 .. Cap);
            end;
         end if;
         Written := Unsigned_64 (Cap);
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Send_Current (SP.Reply_OK, 2, Unsigned_64 (Exit_Code mod 256), Written);
   end Handle_Build_Component;

   procedure Handle_Start_Build (From : Process_ID; Request : Message) is
      Path_Len : constant Unsigned_64 := Request.words (0);
      Addr     : System.Address;
      Mapped   : Unsigned_64;
      Loan     : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK       : Boolean;
      Rel_Path : String (1 .. 192) := [others => ' '];
      Build_ID : Unsigned_64 := 0;
      St       : Store.Store_Status;
   begin
      if Path_Len not in 1 .. 192 then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, SP.Buffer_Bytes, Writable => False, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK or else Mapped < Path_Len then
         if OK then CuBit.Memory_Loans.Close_Mapped (Loan); end if;
         Refuse (SP.Malformed_Request);
         return;
      end if;
      declare
         Src : constant String (1 .. Natural (Path_Len)) with Import, Address => Addr;
      begin
         Rel_Path (1 .. Natural (Path_Len)) := Src;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);

      if not Safe_Rel_Path (Rel_Path (1 .. Natural (Path_Len))) then
         Refuse (SP.Invalid_Path);
         return;
      end if;
      Store.Start_Build_Component
        (Component_Rel_Path => Rel_Path (1 .. Natural (Path_Len)),
         Build_ID => Build_ID,
         Status => St);
      if St /= Store.OK then
         Refuse ((if St = Store.Not_Granted then SP.Busy else SP.Store_Error));
         return;
      end if;
      Send_Current (SP.Reply_OK, 1, Build_ID);
   end Handle_Start_Build;

   procedure Handle_Poll_Build (From : Process_ID; Request : Message) is
      Build_ID  : constant Unsigned_64 := Request.words (0);
      Addr      : System.Address;
      Mapped    : Unsigned_64;
      Loan      : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK        : Boolean;
      B_State   : Store.Async_Build_State := Store.Async_Unknown;
      Exit_Code : Integer := -1;
      Chunk_Len : Natural := 0;
      Wire_S    : Unsigned_64;
   begin
      CuBit.Memory_Loans.Map_Offered
        (From, SP.Buffer_Bytes, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK or else Mapped = 0 then
         if OK then CuBit.Memory_Loans.Close_Mapped (Loan); end if;
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.Poll_Build_Component
        (Build_ID => Build_ID, State => B_State, Exit_Code => Exit_Code,
         Chunk => Scratch.all, Chunk_Length => Chunk_Len);
      declare
         Cap : constant Natural := Natural'Min (Natural (Mapped), Chunk_Len);
      begin
         if Cap > 0 then
            declare
               Dst : String (1 .. Cap) with Import, Address => Addr;
            begin
               Dst := Scratch (1 .. Cap);
            end;
         end if;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Wire_S :=
           (case B_State is
               when Store.Async_Running  => SP.Build_Running,
               when Store.Async_Finished => SP.Build_Finished,
               when Store.Async_Failed   => SP.Build_Failed,
               when Store.Async_Unknown  => SP.Build_Unknown);
         Send_Current
           (SP.Reply_OK, 3, Wire_S,
            (if Exit_Code >= 0 then Unsigned_64 (Exit_Code mod 256) else 255),
            Unsigned_64 (Cap));
      end;
   end Handle_Poll_Build;

   procedure Handle_GC (Request : Message) is
      Keep_Recent : constant Unsigned_64 := Request.words (0);
      Removed, Kept : Natural := 0;
      St : Store.Store_Status;
   begin
      if Keep_Recent > 1_000 then
         Refuse (SP.Malformed_Request);
         return;
      end if;
      Store.GC_Storehouse (Natural (Keep_Recent), Removed, Kept, St);
      if St /= Store.OK then
         Refuse (SP.Store_Error);
         return;
      end if;
      CuBit.Log.Info ("snapshots: GC pruned" & Natural'Image (Removed) &
                      " snapshot(s), kept" & Natural'Image (Kept));
      Send_Current (SP.Reply_OK, 2, Unsigned_64 (Removed), Unsigned_64 (Kept));
   end Handle_GC;

   procedure Handle_Run_Digest (From : Process_ID; Request : Message) is
      pragma Unreferenced (Request);
      Addr     : System.Address;
      Mapped   : Unsigned_64;
      Loan     : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      OK       : Boolean;
      Hex_Str  : String (1 .. SS.Hex_Length) := [others => '0'];
      Dig      : SS.Digest;
      Valid_D  : Boolean;
      Exit_C   : Integer := -1;
      Sum_Len  : Natural := 0;
      St       : Store.Store_Status;
      Written  : Unsigned_64;
   begin
      CuBit.Memory_Loans.Map_Offered
        (From, SP.Buffer_Bytes, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK or else Mapped < Unsigned_64 (SS.Hex_Length) then
         if OK then CuBit.Memory_Loans.Close_Mapped (Loan); end if;
         Refuse (SP.Malformed_Request);
         return;
      end if;
      declare
         Src : constant String (1 .. SS.Hex_Length) with Import, Address => Addr;
      begin
         Hex_Str := Src;
      end;
      SS.From_Hex (Hex_Str, Dig, Valid_D);
      if not Valid_D then
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Refuse (SP.Invalid_Path);
         return;
      end if;
      Store.Run_By_Digest (Dig, Exit_C, Scratch.all, Sum_Len, St);
      declare
         Cap : constant Natural := Natural'Min (Natural (Mapped), Sum_Len);
      begin
         if Cap > 0 then
            declare
               Dst : String (1 .. Cap) with Import, Address => Addr;
            begin
               Dst := Scratch (1 .. Cap);
            end;
         end if;
         Written := Unsigned_64 (Cap);
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      if St /= Store.OK then
         Send_Current (SP.Reply_OK, 2, 255, Written);
      else
         Send_Current (SP.Reply_OK, 2, Unsigned_64 (Exit_C mod 256), Written);
      end if;
   end Handle_Run_Digest;

   procedure Serve (From : Process_ID; Request : Message) is
      Op    : constant Unsigned_32 := Request.tag.label;
      Badge : constant Unsigned_64 := Request.authorityTag;
   begin
      --  SEC-027.7 (H10): System Snapshots are strictly a System_Domain
      --  machine-owner resource; restricted/uninitialized domains are refused.
      if not Snapshot_Domains.Is_System_Domain (Request.senderDomain) then
         CuBit.Log.Warning ("snapshots: op" & Unsigned_32'Image (Op) &
                            " refused for non-System domain");
         Refuse (SP.Not_Granted);
         return;
      end if;
      if SP.Is_Observer_Op (Op) then
         if Badge /= SP.Observer_Tag and then Badge /= SP.Control_Tag then
            Refuse (SP.Not_Granted);
            return;
         end if;
         case Op is
            when SP.Status_Operation => Handle_Status;
            when SP.List_Operation   => Handle_List (From);
            when SP.Show_Operation   => Handle_Show (From, Request);
            when SP.Diff_Operation   => Handle_Diff (From, Request);
            when SP.Export_Operation => Handle_Export (From, Request);
            when others              => Refuse (SP.Malformed_Request);
         end case;
      elsif SP.Is_Control_Op (Op) then
         --  Require procmgr's unforgeable Control_Tag (minted strictly for
         --  System startup, desktop.svc, ccl-console.app, and ccl-remote.app;
         --  never granted to browsers, agents, or untrusted apps).
         if Badge /= SP.Control_Tag then
            CuBit.Log.Warning ("snapshots: control op" & Unsigned_32'Image (Op) &
                               " refused (missing Control_Tag)");
            Refuse (SP.Not_Granted);
            return;
         end if;
         case Op is
            when SP.Record_Operation          => Handle_Record (From, Request);
            when SP.Switch_Operation          => Handle_Switch (From, Request);
            when SP.Rollback_Operation        => Handle_Rollback (From, Request);
            when SP.Revert_Service_Operation  => Handle_Revert_Service (From, Request);
            when SP.Toggle_Star_Operation     => Handle_Toggle_Star (Request);
            when SP.Confirm_Try_Operation     => Handle_Confirm_Try;
            when SP.Activate_Digest_Operation => Handle_Activate_Digest (From, Request);
            when SP.Build_Component_Operation => Handle_Build_Component (From, Request);
            when SP.GC_Storehouse_Operation   => Handle_GC (Request);
            when SP.Run_Digest_Operation      => Handle_Run_Digest (From, Request);
            when SP.Start_Build_Operation     => Handle_Start_Build (From, Request);
            when SP.Poll_Build_Operation      => Handle_Poll_Build (From, Request);
            when others                       => Refuse (SP.Malformed_Request);
         end case;
      else
         Refuse (SP.Malformed_Request);
      end if;
   end Serve;

   procedure Init_Snapshots (OK : out Boolean) is
      Clock_EP : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      PM_EP    : CuBit.Handles.Services.Process_Manager.Optional_Endpoint;
   begin
      if Startup.Clock.Present then
         Clock_EP := Startup.Clock.Value;
      end if;
      PM_EP := CuBit.Handles.Services.Process_Manager.Optional_Named ("process-manager");
      Store.Initialize (Startup.Filesystem, PM_EP, Clock_EP);
      CuBit.Log.Info ("snapshots: ready (role 55 observer / role 56 control; SIGN-001 enforced by procmgr)");
      OK := True;
   end Init_Snapshots;

   procedure Dispatch_Snapshots
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Check_Try_Watchdog;
      Client_Now := From;
      Serve (From, Request);
   end Dispatch_Snapshots;

   procedure Tick_Snapshots
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      Check_Try_Watchdog;
   end Tick_Snapshots;

   function Snapshots_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      pragma Unreferenced (Now);
   begin
      if Try_Active then
         return CuBit.Foundation.Milliseconds (Try_Deadline_Ms);
      end if;
      return CuBit.Foundation.Runtime.Wait_Forever_Ms;
   end Snapshots_Deadline;

   package Snapshots_Service is new CuBit.Foundation.Service
     (Service_Role        => CuBit.Foundation.Role_ID (SP.Service_Role),
      Max_Carried_Handles => 4,
      Init                => Init_Snapshots,
      Handle_Request      => Dispatch_Snapshots,
      Tick                => Tick_Snapshots,
      Next_Deadline       => Snapshots_Deadline,
      Quiesce             => CuBit.Foundation.Stateless_Exit);
begin
   Snapshots_Service.Run (Startup.Registration);
end Main;
