------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Native CuBit bridge for bluetooth.* (CCL.Interfaces.Bluetooth) over IPC
--  to bluetooth.svc (CuBit.Bluetooth_Protocol).
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Protocol;
with CuBit.Bluetooth_Types;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CCL_Native_Bindings;

package body CCL_Bluetooth is
   package IB renames CCL.Interfaces.Bluetooth;
   package BP renames CuBit.Bluetooth_Protocol;
   package BT renames CuBit.Bluetooth_Types;
   use type CuBit.Messages.Call_Ending;
   use type BT.BLE_Device_Category;
   use type BT.BD_Addr_Index;

   Loan_Page  : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Loan_Ready : Boolean := False;

   procedure Ensure_Loan is
      OK : Boolean;
   begin
      if not Loan_Ready then
         CuBit.Memory_Loans.Create_Mapped (1, Loan_Page, OK);
         Loan_Ready := OK and then CuBit.Memory_Loans.Ready (Loan_Page);
      end if;
   end Ensure_Loan;

   function Available return Boolean is
     (CuBit.Handles.Valid (CCL_Native_Bindings.Bluetooth));

   function Format_Addr (Addr : BT.BD_Addr) return IB.Address_String is
      Hex : constant String := "0123456789ABCDEF";
      S   : IB.Address_String := "00:00:00:00:00:00";
      Pos : Positive := 1;
   begin
      for I in reverse BT.BD_Addr_Index loop
         declare
            B : constant Natural := Natural (Addr (I));
         begin
            S (Pos)     := Hex (B / 16 + 1);
            S (Pos + 1) := Hex (B mod 16 + 1);
            if I > 0 then
               S (Pos + 2) := ':';
               Pos := Pos + 3;
            end if;
         end;
      end loop;
      return S;
   end Format_Addr;

   function Map_Kind
     (CoD   : BT.Class_Of_Device;
      Flags : Unsigned_16;
      Cat   : BT.BLE_Device_Category) return IB.Device_Kind
   is
      Major : constant Unsigned_32 := Shift_Right (Unsigned_32 (CoD), 8) and 16#1F#;
      Minor : constant Unsigned_32 := Shift_Right (Unsigned_32 (CoD), 2) and 16#3F#;
   begin
      if (Flags and BP.Device_Flag_Sensor) /= 0 or else Cat = BT.BLE_Cat_Sensor then
         return IB.Kind_Sensor;
      elsif (Flags and BP.Device_Flag_Tracker) /= 0 or else Cat = BT.BLE_Cat_Tracker then
         return IB.Kind_Tracker;
      elsif (Flags and BP.Device_Flag_Watch) /= 0 or else Cat = BT.BLE_Cat_Watch then
         return IB.Kind_Watch;
      elsif Cat = BT.BLE_Cat_Keyboard then
         return IB.Kind_Keyboard;
      elsif Cat = BT.BLE_Cat_Mouse then
         return IB.Kind_Mouse;
      elsif Cat = BT.BLE_Cat_Gamepad then
         return IB.Kind_Gamepad;
      elsif Cat = BT.BLE_Cat_Audio or else (Flags and BP.Device_Flag_A2DP_Sink) /= 0
        or else Major = 4
      then
         return IB.Kind_Audio;
      elsif Major = 5 then
         if (Minor and 16#20#) /= 0 then
            return IB.Kind_Mouse;
         elsif (Minor and 16#10#) /= 0 then
            return IB.Kind_Keyboard;
         else
            return IB.Kind_Gamepad;
         end if;
      else
         return IB.Kind_Unknown;
      end if;
   end Map_Kind;

   procedure Read_Raw_Name
     (Name_Len : Natural;
      Out_Name : out IB.Name_String;
      Out_Len  : out IB.Name_Length)
   is
      N : constant IB.Name_Length := Natural'Min (Name_Len, IB.Name_Length'Last);
   begin
      Out_Name := [others => ' '];
      Out_Len := 0;
      if not Loan_Ready or else N = 0 then
         return;
      end if;
      declare
         Raw : array (0 .. 63) of Unsigned_8 with Import, Address => Loan_Page.Base;
      begin
         Out_Len := N;
         for I in 1 .. Out_Len loop
            declare
               B : constant Unsigned_8 := Raw (I - 1);
            begin
               if B in 32 .. 126 then
                  Out_Name (I) := Character'Val (Natural (B));
               else
                  Out_Name (I) := '?';
               end if;
            end;
         end loop;
      end;
   end Read_Raw_Name;

   procedure Query_Mfg
     (Addr_Packed : Unsigned_64;
      Has_Mfg     : out Boolean;
      Company     : out Natural;
      Length      : out IB.Byte_Length;
      Bytes       : out IB.Byte_Array)
   is
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : CuBit.Messages.MessageTag;
   begin
      Has_Mfg := False;
      Company := 0;
      Length := 0;
      Bytes := [others => 0];
      Msg.tag := (label => BP.Op_Get_Mfg_Data, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Addr_Packed;
      Tag := CuBit.Messages.capCall
        (CCL_Native_Bindings.Bluetooth, Msg, CuBit.Messages.Deadline_After (200));
      if CuBit.Messages.Ending_Of (Tag) /= CuBit.Messages.Call_Answered
        or else Tag.label /= BP.Reply_OK
      then
         return;
      end if;
      Has_Mfg := BP.Has_Mfg_Of (Msg.words (0));
      if not Has_Mfg then
         return;
      end if;
      Company := Natural (BP.Mfg_Company_Of (Msg.words (0)));
      Length := Natural'Min (Natural (BP.Mfg_Length_Of (Msg.words (0))), IB.MAX_BEACON_BYTES);
      for I in 1 .. Length loop
         declare
            W_Idx : constant Natural := 1 + (I - 1) / 8;
            Off   : constant Natural := (I - 1) mod 8;
         begin
            Bytes (I) := Unsigned_8 (BP.Mfg_Octet_Of (Msg.words (W_Idx), Off));
         end;
      end loop;
   end Query_Mfg;

   procedure Query_Status
     (Discovered : out Natural;
      Success    : out Boolean;
      Why        : out CuBit.Failures.Failure)
   is
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : CuBit.Messages.MessageTag;
   begin
      Discovered := 0;
      Success := False;
      Why := (others => <>);
      if not Available then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted,
            "bluetooth: this program has no endpoint to bluetooth.svc");
         return;
      end if;
      Msg.tag := (label => BP.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Messages.capCall
        (CCL_Native_Bindings.Bluetooth, Msg, CuBit.Messages.Deadline_After (300));
      if CuBit.Messages.Ending_Of (Tag) /= CuBit.Messages.Call_Answered
        or else Tag.label /= BP.Reply_OK
      then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Unavailable, "bluetooth: bluetooth.svc did not answer Op_Status");
         return;
      end if;
      Discovered := Natural'Min (BP.Discovered_Count_Of (Msg.words (0)), BP.Max_Discovered_Devices);
      Success := True;
   end Query_Status;

   procedure Read_Devices
     (Devices : out IB.Device_Array;
      Count   : out IB.Device_Count;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Discovered : Natural;
   begin
      Devices := [others => (others => <>)];
      Count := 0;
      Ensure_Loan;
      Query_Status (Discovered, Success, Why);
      if not Success then return; end if;

      for Idx in 1 .. Discovered loop
         exit when Count = IB.MAXIMUM_DEVICES;
         declare
            Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
            Tag : CuBit.Messages.MessageTag;
         begin
            Msg.tag := (label => BP.Op_Get_Device, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Unsigned_64 (Idx);
            if Loan_Ready then
               Tag := CuBit.Memory_Loans.Call_Lending
                 (CCL_Native_Bindings.Bluetooth, Msg, Loan_Page, Writable => True,
                  Deadline => CuBit.Messages.Deadline_After (200));
               CuBit.Memory_Loans.Revoke_Peers (Loan_Page);
            else
               Tag := CuBit.Messages.capCall
                 (CCL_Native_Bindings.Bluetooth, Msg, CuBit.Messages.Deadline_After (200));
            end if;
            if CuBit.Messages.Ending_Of (Tag) = CuBit.Messages.Call_Answered
              and then Tag.label = BP.Reply_OK
            then
               declare
                  Addr_W  : constant Unsigned_64 := Msg.words (0);
                  Meta_W  : constant Unsigned_64 := Msg.words (1);
                  Prof_W  : constant Unsigned_64 := Msg.words (2);
                  RSSI_U8 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta_W, 8) and 16#FF#);
                  RSSI_I  : constant Integer :=
                    (if RSSI_U8 >= 128 then Integer (RSSI_U8) - 256 else Integer (RSSI_U8));
                  CoD     : constant BT.Class_Of_Device :=
                    BT.Class_Of_Device (Shift_Right (Meta_W, 16) and 16#FF_FFFF#);
                  Flags   : constant Unsigned_16 := Unsigned_16 (Shift_Right (Meta_W, 40) and 16#FFFF#);
                  Name_L  : constant Natural := Natural (Shift_Right (Prof_W, 24) and 16#FF#);
                  Batt    : constant BT.Optional_Battery := BP.Battery_Of (Prof_W);
                  Cat     : constant BT.BLE_Device_Category := BP.BLE_Category_Of (Prof_W);
                  Has_Mfg : Boolean;
                  Comp    : Natural;
                  MLen    : IB.Byte_Length;
                  MBytes  : IB.Byte_Array;
                  Info    : IB.Device_Info;
               begin
                  Info.Address := Format_Addr (BP.Unpack_BD_Addr (Addr_W));
                  Read_Raw_Name (Name_L, Info.Name, Info.Name_Len);
                  Info.Kind := Map_Kind (CoD, Flags, Cat);
                  Info.RSSI_dBm := RSSI_I;
                  Info.Battery_Pct := (if Batt.Known then Natural (Batt.Percent) else -1);
                  Info.Paired := (Flags and BP.Device_Flag_Paired) /= 0;
                  Info.Connected := (Flags and BP.Device_Flag_Connected) /= 0;
                  Query_Mfg (Addr_W, Has_Mfg, Comp, MLen, MBytes);
                  if Has_Mfg then
                     Info.Company_ID := Comp;
                     Info.Mfg_Len := MLen;
                  end if;
                  Count := Count + 1;
                  Devices (Count) := Info;
               end;
            end if;
         end;
      end loop;
   end Read_Devices;

   procedure Read_Beacons
     (Filter_Company : Boolean;
      Company_ID     : Natural;
      Beacons        : out IB.Beacon_Array;
      Count          : out IB.Beacon_Count;
      Success        : out Boolean;
      Why            : out CuBit.Failures.Failure)
   is
      Discovered : Natural;
   begin
      Beacons := [others => (others => <>)];
      Count := 0;
      Ensure_Loan;
      Query_Status (Discovered, Success, Why);
      if not Success then return; end if;

      for Idx in 1 .. Discovered loop
         exit when Count = IB.MAXIMUM_BEACONS;
         declare
            Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
            Tag : CuBit.Messages.MessageTag;
         begin
            Msg.tag := (label => BP.Op_Get_Device, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Unsigned_64 (Idx);
            if Loan_Ready then
               Tag := CuBit.Memory_Loans.Call_Lending
                 (CCL_Native_Bindings.Bluetooth, Msg, Loan_Page, Writable => True,
                  Deadline => CuBit.Messages.Deadline_After (200));
               CuBit.Memory_Loans.Revoke_Peers (Loan_Page);
            else
               Tag := CuBit.Messages.capCall
                 (CCL_Native_Bindings.Bluetooth, Msg, CuBit.Messages.Deadline_After (200));
            end if;
            if CuBit.Messages.Ending_Of (Tag) = CuBit.Messages.Call_Answered
              and then Tag.label = BP.Reply_OK
            then
               declare
                  Addr_W  : constant Unsigned_64 := Msg.words (0);
                  Meta_W  : constant Unsigned_64 := Msg.words (1);
                  Prof_W  : constant Unsigned_64 := Msg.words (2);
                  RSSI_U8 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta_W, 8) and 16#FF#);
                  RSSI_I  : constant Integer :=
                    (if RSSI_U8 >= 128 then Integer (RSSI_U8) - 256 else Integer (RSSI_U8));
                  Name_L  : constant Natural := Natural (Shift_Right (Prof_W, 24) and 16#FF#);
                  Has_Mfg : Boolean;
                  Comp    : Natural;
                  MLen    : IB.Byte_Length;
                  MBytes  : IB.Byte_Array;
               begin
                  Query_Mfg (Addr_W, Has_Mfg, Comp, MLen, MBytes);
                  if Has_Mfg and then (not Filter_Company or else Comp = Company_ID) then
                     declare
                        B : IB.Beacon_Info;
                     begin
                        B.Address := Format_Addr (BP.Unpack_BD_Addr (Addr_W));
                        Read_Raw_Name (Name_L, B.Name, B.Name_Len);
                        B.RSSI_dBm := RSSI_I;
                        B.Company_ID := Comp;
                        B.Length := MLen;
                        B.Bytes := MBytes;
                        Count := Count + 1;
                        Beacons (Count) := B;
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Read_Beacons;

   procedure Start_Scan
     (Success : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : CuBit.Messages.MessageTag;
   begin
      Success := False;
      Why := (others => <>);
      if not Available then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted,
            "bluetooth: this program has no endpoint to bluetooth.svc");
         return;
      end if;
      Msg.tag := (label => BP.Op_Start_Scan, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := BP.Scan_Mode_Dual;
      Tag := CuBit.Messages.capCall
        (CCL_Native_Bindings.Bluetooth, Msg, CuBit.Messages.Deadline_After (300));
      Success := CuBit.Messages.Ending_Of (Tag) = CuBit.Messages.Call_Answered
        and then Tag.label = BP.Reply_OK;
      if not Success then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Unavailable, "bluetooth: scan request was refused or timed out");
      end if;
   end Start_Scan;
end CCL_Bluetooth;
