------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Bluetooth_Protocol;
with CuBit.Bluetooth_Types;
with CuBit.Handles;
with CuBit.Introductions;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with Desktop_Endpoints;

package body Desktop_Bluetooth_Battery is
   package BP renames CuBit.Bluetooth_Protocol;
   package BT renames CuBit.Bluetooth_Types;
   use type Unsigned_16, BT.BLE_Device_Category;

   Poll_Interval_Ms : constant Unsigned_64 := 2_500;
   IPC_Timeout_Ms   : constant Unsigned_64 := 40;

   BT_Ep        : CuBit.Handles.Endpoint := Desktop_Endpoints.Bluetooth_Service;
   Intro_Armed  : Boolean := False;
   Introduced   : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint with Volatile;
   Arrived_Late : Boolean := False with Atomic;

   Loan_Buf     : CuBit.Memory_Loans.Buffer;
   Loan_Tried   : Boolean := False;
   Loan_Ready   : Boolean := False;

   Due_Ms          : Unsigned_64 := 0;
   Summary_Buf     : String (1 .. 96) := [others => ' '];
   Summary_Len     : Natural range 0 .. 96 := 0;
   Sink_List       : Audio_Sink_Array := [others => <>];
   Sink_Count      : Audio_Sink_Count := 0;
   Active_Sink_Buf : String (1 .. 32) := [others => ' '];
   Active_Sink_Len : Natural range 0 .. 32 := 0;

   Periph_List     : Peripheral_Array := [others => <>];
   Periph_Count    : Peripheral_Count := 0;
   Low_Known       : Boolean := False;
   Low_Pct         : Natural range 0 .. 100 := 100;
   Badge_Buf       : String (1 .. 8) := [others => ' '];
   Badge_Len       : Natural range 0 .. 8 := 0;
   Tip_Buf         : String (1 .. 224) := [others => ' '];
   Tip_Len         : Natural range 0 .. 224 := 0;

   procedure On_BT_Arrived (Value : CuBit.Handles.Endpoint) is
   begin
      Introduced := Value;
      Arrived_Late := True;
   end On_BT_Arrived;

   function Nat_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Nat_Img;

   function Kind_Role_Label (K : Peripheral_Kind; Streaming : Boolean) return String is
     (case K is
        when Kind_Audio_Output   => (if Streaming then "Active" else "Connected"),
        when Kind_Input_Mouse    => "Mouse",
        when Kind_Input_Keyboard => "Keyboard",
        when Kind_Input_Other    => "Input");

   procedure Append_To
     (Buf : in out String;
      Len : in out Natural;
      S   : String)
   is
   begin
      for Ch of S loop
         if Len < Buf'Last then
            Len := Len + 1;
            Buf (Len) := Ch;
         end if;
      end loop;
   end Append_To;

   procedure Poll (Now_Ms : Unsigned_64; Changed : out Boolean) is
      Msg         : Message := NULL_MESSAGE;
      Tag         : MessageTag;
      Next_B      : String (1 .. 96) := [others => ' '];
      Next_L      : Natural := 0;
      Added       : Natural := 0;
      Next_Sinks  : Audio_Sink_Array := [others => <>];
      Next_SCnt   : Audio_Sink_Count := 0;
      Active_Addr : Unsigned_64 := 0;
      Active_Name : String (1 .. 32) := [others => ' '];
      Active_Len  : Natural range 0 .. 32 := 0;

      Next_Periphs : Peripheral_Array := [others => <>];
      Next_PCnt    : Peripheral_Count := 0;
      Next_Low_K   : Boolean := False;
      Next_Low_P   : Natural range 0 .. 100 := 100;
      Next_Badge   : String (1 .. 8) := [others => ' '];
      Next_BLen    : Natural := 0;
      Next_Tip     : String (1 .. 224) := [others => ' '];
      Next_TLen    : Natural := 0;

      procedure Note_Battery (Pct : Natural) is
         Clamped : constant Natural := Natural'Min (100, Pct);
      begin
         if not Next_Low_K or else Clamped < Next_Low_P then
            Next_Low_K := True;
            Next_Low_P := Clamped;
         end if;
      end Note_Battery;
   begin
      Changed := False;

      if Arrived_Late then
         Arrived_Late := False;
         BT_Ep := Introduced;
         Due_Ms := 0;
      end if;

      if not CuBit.Handles.Valid (BT_Ep) then
         if not Intro_Armed then
            declare
               Waits : Boolean := False;
               pragma Unreferenced (Waits);
            begin
               Intro_Armed := True;
               CuBit.Introductions.In_Background ("bluetooth", On_BT_Arrived'Access, Waits);
            end;
         end if;
         return;
      end if;

      if Now_Ms = Unsigned_64'Last or else Now_Ms < Due_Ms then
         return;
      end if;
      Due_Ms :=
        (if Now_Ms < Unsigned_64'Last - Poll_Interval_Ms
         then Now_Ms + Poll_Interval_Ms
         else Unsigned_64'Last - 1);

      if not Loan_Tried then
         Loan_Tried := True;
         CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Loan_Ready);
      end if;
      if not Loan_Ready then
         return;
      end if;

      --  Read current active A2DP sink address so the Deskbar audio switcher
      --  knows which specific Bluetooth audio device is streaming.
      Msg := NULL_MESSAGE;
      Msg.tag := (label => BP.Op_Audio_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (BT_Ep, Msg, Deadline_After (IPC_Timeout_Ms));
      if Ending_Of (Tag) = Call_Answered and then Tag.label = BP.Reply_OK
        and then Msg.words (0) /= 0
      then
         Active_Addr := Msg.words (3);
      end if;

      Msg := NULL_MESSAGE;
      Msg.tag := (label => BP.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (BT_Ep, Msg, Deadline_After (IPC_Timeout_Ms));
      if Ending_Of (Tag) /= Call_Answered then
         --  bluetooth.svc may have restarted / live-swapped; ask procmgr for
         --  the current live endpoint so device names & battery recover seamlessly.
         declare
            Ref : constant CuBit.Introductions.Result :=
              CuBit.Introductions.Refresh_Bluetooth (Timeout_Ms => 150);
            use type CuBit.Introductions.Outcome;
         begin
            if Ref.Kind = CuBit.Introductions.Introduced then
               BT_Ep := Ref.Value;
               Due_Ms := 0;
               Msg := NULL_MESSAGE;
               Msg.tag := (label => BP.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
               Tag := capCall (BT_Ep, Msg, Deadline_After (IPC_Timeout_Ms));
            end if;
         end;
      end if;
      if Ending_Of (Tag) = Call_Answered and then Tag.label = BP.Reply_OK then
         declare
            Count : constant Natural :=
              Natural'Min (BP.Discovered_Count_Of (Msg.words (0)), BP.Max_Discovered_Devices);
         begin
            --  Pass 1: Connected devices (audio sinks + wireless HID + batteries);
            --  Pass 2: Paired offline devices with recent battery.
            for Pass in 1 .. 2 loop
               for Idx in 1 .. Count loop
                  Msg := NULL_MESSAGE;
                  Msg.tag := (label => BP.Op_Get_Device, length => 1,
                              protocol => 0, ipc => <>, reserved => 0);
                  Msg.words (0) := Unsigned_64 (Idx);
                  Tag := CuBit.Memory_Loans.Call_Lending
                    (BT_Ep, Msg, Loan_Buf, Writable => True,
                     Deadline => Deadline_After (IPC_Timeout_Ms));
                  CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);
                  exit when Ending_Of (Tag) /= Call_Answered or else Tag.label /= BP.Reply_OK;

                  declare
                     Addr_W  : constant Unsigned_64 := Msg.words (0);
                     CoD_Raw : constant Unsigned_32 :=
                       Unsigned_32 (Shift_Right (Msg.words (1), 16) and 16#FF_FFFF#);
                     Major_C : constant Unsigned_32 := Shift_Right (CoD_Raw, 8) and 16#1F#;
                     Minor_C : constant Unsigned_32 := Shift_Right (CoD_Raw, 2) and 16#3F#;
                     Dev_F   : constant Unsigned_16 :=
                       Unsigned_16 (Shift_Right (Msg.words (1), 40) and 16#FFFF#);
                     Is_Conn : constant Boolean := (Dev_F and BP.Device_Flag_Connected) /= 0;
                     Is_Pair : constant Boolean := (Dev_F and BP.Device_Flag_Paired) /= 0;
                     BLE_Cat : constant BT.BLE_Device_Category := BP.BLE_Category_Of (Msg.words (2));
                     Is_A2DP : constant Boolean :=
                       (Dev_F and BP.Device_Flag_A2DP_Sink) /= 0
                       or else Major_C = 4
                       or else BLE_Cat = BT.BLE_Cat_Audio
                       or else (Active_Addr /= 0 and then Addr_W = Active_Addr);
                     Is_HID  : constant Boolean :=
                       (Dev_F and BP.Device_Flag_HID) /= 0
                       or else Major_C = 5
                       or else BLE_Cat in BT.BLE_Cat_Mouse | BT.BLE_Cat_Keyboard | BT.BLE_Cat_Gamepad;
                     Batt    : BT.Optional_Battery := BP.Battery_Of (Msg.words (2));
                     LB, RB, CB : BT.Optional_Battery := BT.No_Battery;
                     N_Len   : constant Natural :=
                       Natural'Min (Natural (Shift_Right (Msg.words (2), 24) and 16#FF#), 32);
                     Raw     : array (0 .. 63) of Unsigned_8 with Import, Address => Loan_Buf.Base;
                     Name    : String (1 .. 32) := [others => ' '];
                     Has_Split : Boolean := False;
                  begin
                     for K in 1 .. N_Len loop
                        Name (K) := Character'Val (Raw (K - 1));
                     end loop;

                     --  Always query telemetry for connected peripherals and any
                     --  battery-reporting peer so AirPods L/R/Case never go missing.
                     if (Pass = 1 and then Is_Conn)
                       or else (Pass = 2 and then not Is_Conn and then Is_Pair and then Batt.Known)
                     then
                        declare
                           TMsg : Message := NULL_MESSAGE;
                           TTag : MessageTag;
                        begin
                           TMsg.tag := (label => BP.Op_Get_Telemetry, length => 1,
                                        protocol => 0, ipc => <>, reserved => 0);
                           TMsg.words (0) := Addr_W;
                           TTag := capCall (BT_Ep, TMsg, Deadline_After (IPC_Timeout_Ms));
                           if Ending_Of (TTag) = Call_Answered and then TTag.label = BP.Reply_OK then
                              declare
                                 PB : constant BT.Optional_Battery :=
                                   BP.Battery_From_Wire (Unsigned_8 (TMsg.words (0) and 16#FF#));
                              begin
                                 LB := BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TMsg.words (0), 8) and 16#FF#));
                                 RB := BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TMsg.words (0), 16) and 16#FF#));
                                 CB := BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TMsg.words (0), 24) and 16#FF#));
                                 Has_Split := LB.Known or else RB.Known or else CB.Known;
                                 if not Batt.Known and then PB.Known then
                                    Batt := PB;
                                 end if;
                                 if not Batt.Known and then Has_Split then
                                    declare
                                       Min_P : Natural := 100;
                                    begin
                                       if LB.Known and then Natural (LB.Percent) < Min_P then
                                          Min_P := Natural (LB.Percent);
                                       end if;
                                       if RB.Known and then Natural (RB.Percent) < Min_P then
                                          Min_P := Natural (RB.Percent);
                                       end if;
                                       if not LB.Known and then not RB.Known and then CB.Known then
                                          Min_P := Natural (CB.Percent);
                                       end if;
                                       Batt := (Known => True, Percent => BT.Battery_Level (Min_P));
                                    end;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;

                     if Pass = 1 and then Is_Conn and then Is_A2DP
                       and then Next_SCnt < Max_Audio_Sinks
                     then
                        Next_SCnt := Next_SCnt + 1;
                        declare
                           Item : Audio_Sink_Entry renames Next_Sinks (Next_SCnt);
                           Is_Act : constant Boolean :=
                             Active_Addr /= 0 and then Addr_W = Active_Addr;
                        begin
                           Item.Addr_Packed := Addr_W;
                           Item.Streaming := Is_Act;
                           if N_Len > 0 then
                              Item.Name (1 .. N_Len) := Name (1 .. N_Len);
                              Item.Name_Len := N_Len;
                           else
                              Item.Name (1 .. 15) := "Bluetooth Audio";
                              Item.Name_Len := 15;
                           end if;
                           if Is_Act then
                              Active_Name (1 .. Item.Name_Len) := Item.Name (1 .. Item.Name_Len);
                              Active_Len := Item.Name_Len;
                           end if;
                        end;
                     end if;

                     if Pass = 1 and then Is_Conn and then (Is_A2DP or else Is_HID)
                       and then Next_PCnt < Max_Peripherals
                     then
                        Next_PCnt := Next_PCnt + 1;
                        declare
                           Item : Peripheral_Entry renames Next_Periphs (Next_PCnt);
                           DLen : Natural := 0;
                           Is_Act : constant Boolean :=
                             Active_Addr /= 0 and then Addr_W = Active_Addr;
                        begin
                           Item.Addr_Packed := Addr_W;
                           Item.Streaming := Is_Act;
                           if Is_A2DP then
                              Item.Kind := Kind_Audio_Output;
                           elsif BLE_Cat = BT.BLE_Cat_Mouse
                             or else (Major_C = 5 and then (Minor_C and 16#20#) /= 0)
                           then
                              Item.Kind := Kind_Input_Mouse;
                           elsif BLE_Cat = BT.BLE_Cat_Keyboard
                             or else (Major_C = 5 and then (Minor_C and 16#10#) /= 0)
                           then
                              Item.Kind := Kind_Input_Keyboard;
                           else
                              Item.Kind := Kind_Input_Other;
                           end if;

                           if N_Len > 0 then
                              Item.Name (1 .. N_Len) := Name (1 .. N_Len);
                              Item.Name_Len := N_Len;
                           else
                              declare
                                 Fallback : constant String :=
                                   (case Item.Kind is
                                      when Kind_Audio_Output   => "Bluetooth Audio",
                                      when Kind_Input_Mouse    => "Bluetooth Mouse",
                                      when Kind_Input_Keyboard => "Bluetooth Keyboard",
                                      when Kind_Input_Other    => "Bluetooth Input");
                              begin
                                 Item.Name (1 .. Fallback'Length) := Fallback;
                                 Item.Name_Len := Fallback'Length;
                              end;
                           end if;

                           Item.Battery_Known := Batt.Known;
                           if Batt.Known then
                              Item.Battery_Pct := Natural (Batt.Percent);
                           end if;
                           Item.Left_Known := LB.Known;
                           if LB.Known then
                              Item.Left_Pct := Natural (LB.Percent);
                              Note_Battery (Item.Left_Pct);
                           end if;
                           Item.Right_Known := RB.Known;
                           if RB.Known then
                              Item.Right_Pct := Natural (RB.Percent);
                              Note_Battery (Item.Right_Pct);
                           end if;
                           Item.Case_Known := CB.Known;
                           if CB.Known then
                              Item.Case_Pct := Natural (CB.Percent);
                              if not LB.Known and then not RB.Known then
                                 Note_Battery (Item.Case_Pct);
                              end if;
                           end if;
                           if not LB.Known and then not RB.Known and then Batt.Known then
                              Note_Battery (Item.Battery_Pct);
                           end if;

                           Append_To (Item.Detail, DLen, Kind_Role_Label (Item.Kind, Is_Act));
                           if Has_Split then
                              Append_To (Item.Detail, DLen, " - ");
                              declare
                                 Need_Sp : Boolean := False;
                              begin
                                 if LB.Known then
                                    Append_To (Item.Detail, DLen, "L:" & Nat_Img (Natural (LB.Percent)) & "%");
                                    Need_Sp := True;
                                 end if;
                                 if RB.Known then
                                    if Need_Sp then Append_To (Item.Detail, DLen, " "); end if;
                                    Append_To (Item.Detail, DLen, "R:" & Nat_Img (Natural (RB.Percent)) & "%");
                                    Need_Sp := True;
                                 end if;
                                 if CB.Known then
                                    if Need_Sp then Append_To (Item.Detail, DLen, " "); end if;
                                    Append_To (Item.Detail, DLen, "C:" & Nat_Img (Natural (CB.Percent)) & "%");
                                 end if;
                              end;
                           elsif Batt.Known then
                              Append_To (Item.Detail, DLen, " - " & Nat_Img (Natural (Batt.Percent)) & "%");
                           else
                              Append_To (Item.Detail, DLen, " - Connected");
                           end if;
                           Item.Detail_Len := DLen;
                        end;
                     end if;

                     if Added < 3 and then Batt.Known
                       and then ((Pass = 1 and then Is_Conn)
                                 or else (Pass = 2 and then not Is_Conn and then Is_Pair))
                     then
                        if Added > 0 then
                           Append_To (Next_B, Next_L, "  |  ");
                        end if;
                        if N_Len > 0 then
                           declare
                              Short_N : constant Natural := Natural'Min (N_Len, 20);
                           begin
                              Append_To (Next_B, Next_L, Name (1 .. Short_N) & " ");
                           end;
                        else
                           Append_To (Next_B, Next_L, "BT ");
                        end if;
                        if Has_Split then
                           declare
                              Need_Sp : Boolean := False;
                           begin
                              if LB.Known then
                                 Append_To (Next_B, Next_L, "L:" & Nat_Img (Natural (LB.Percent)) & "%");
                                 Need_Sp := True;
                              end if;
                              if RB.Known then
                                 if Need_Sp then Append_To (Next_B, Next_L, " "); end if;
                                 Append_To (Next_B, Next_L, "R:" & Nat_Img (Natural (RB.Percent)) & "%");
                                 Need_Sp := True;
                              end if;
                              if CB.Known then
                                 if Need_Sp then Append_To (Next_B, Next_L, " "); end if;
                                 Append_To (Next_B, Next_L, "C:" & Nat_Img (Natural (CB.Percent)) & "%");
                              end if;
                           end;
                        else
                           Append_To (Next_B, Next_L, Nat_Img (Natural (Batt.Percent)) & "%");
                        end if;
                        Added := Added + 1;
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end if;

      --  Build compact Taskbar badge & rich multi-device hover tooltip.
      if Next_PCnt > 0 then
         if Next_Low_K then
            Append_To (Next_Badge, Next_BLen, Nat_Img (Next_Low_P) & "%");
         end if;
         for I in 1 .. Next_PCnt loop
            declare
               P : Peripheral_Entry renames Next_Periphs (I);
            begin
               if I > 1 then
                  Append_To (Next_Tip, Next_TLen, "  |  ");
               end if;
               Append_To (Next_Tip, Next_TLen, P.Name (1 .. P.Name_Len));
               Append_To (Next_Tip, Next_TLen, " (" & P.Detail (1 .. P.Detail_Len) & ")");
            end;
         end loop;
      end if;

      if Next_L /= Summary_Len or else Next_B (1 .. Next_L) /= Summary_Buf (1 .. Summary_Len) then
         Summary_Buf := Next_B;
         Summary_Len := Next_L;
         Changed := True;
      end if;

      if Next_BLen /= Badge_Len or else Next_Badge (1 .. Next_BLen) /= Badge_Buf (1 .. Badge_Len)
        or else Next_TLen /= Tip_Len or else Next_Tip (1 .. Next_TLen) /= Tip_Buf (1 .. Tip_Len)
        or else Next_Low_K /= Low_Known or else Next_Low_P /= Low_Pct
        or else Next_PCnt /= Periph_Count
      then
         Changed := True;
      else
         for I in 1 .. Next_PCnt loop
            if Next_Periphs (I).Addr_Packed /= Periph_List (I).Addr_Packed
              or else Next_Periphs (I).Kind /= Periph_List (I).Kind
              or else Next_Periphs (I).Detail_Len /= Periph_List (I).Detail_Len
              or else Next_Periphs (I).Detail (1 .. Next_Periphs (I).Detail_Len)
                      /= Periph_List (I).Detail (1 .. Periph_List (I).Detail_Len)
            then
               Changed := True;
               exit;
            end if;
         end loop;
      end if;
      Periph_List := Next_Periphs;
      Periph_Count := Next_PCnt;
      Low_Known := Next_Low_K;
      Low_Pct := Next_Low_P;
      Badge_Buf := Next_Badge;
      Badge_Len := Next_BLen;
      Tip_Buf := Next_Tip;
      Tip_Len := Next_TLen;

      if Next_SCnt /= Sink_Count
        or else Active_Len /= Active_Sink_Len
        or else Active_Name (1 .. Active_Len) /= Active_Sink_Buf (1 .. Active_Sink_Len)
      then
         Changed := True;
      else
         for I in 1 .. Next_SCnt loop
            if Next_Sinks (I).Addr_Packed /= Sink_List (I).Addr_Packed
              or else Next_Sinks (I).Streaming /= Sink_List (I).Streaming
              or else Next_Sinks (I).Name_Len /= Sink_List (I).Name_Len
              or else Next_Sinks (I).Name (1 .. Next_Sinks (I).Name_Len)
                      /= Sink_List (I).Name (1 .. Sink_List (I).Name_Len)
            then
               Changed := True;
               exit;
            end if;
         end loop;
      end if;
      Sink_List := Next_Sinks;
      Sink_Count := Next_SCnt;
      Active_Sink_Buf := Active_Name;
      Active_Sink_Len := Active_Len;
   end Poll;

   function Has_Any return Boolean is (Summary_Len > 0);
   function Row_Text return String is (Summary_Buf (1 .. Summary_Len));

   function Audio_Sink_Total return Audio_Sink_Count is (Sink_Count);
   function Audio_Sinks return Audio_Sink_Array is (Sink_List);
   function Active_Audio_Sink_Name return String is
     (Active_Sink_Buf (1 .. Active_Sink_Len));

   procedure Select_Audio_Sink (Addr_Packed : Unsigned_64) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if not CuBit.Handles.Valid (BT_Ep) or else Addr_Packed = 0 then
         return;
      end if;
      Msg.tag := (label => BP.Op_Select_Audio_Sink, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Addr_Packed;
      Tag := capCall (BT_Ep, Msg, Deadline_After (200));
      Due_Ms := 0;
   end Select_Audio_Sink;

   function Connected_Total return Peripheral_Count is (Periph_Count);
   function Connected_Devices return Peripheral_Array is (Periph_List);
   function Has_Connected_Peripherals return Boolean is (Periph_Count > 0);

   function Primary_Kind return Peripheral_Kind is
   begin
      for I in 1 .. Periph_Count loop
         if Periph_List (I).Kind = Kind_Audio_Output then
            return Kind_Audio_Output;
         end if;
      end loop;
      if Periph_Count > 0 then
         return Periph_List (1).Kind;
      end if;
      return Kind_Audio_Output;
   end Primary_Kind;

   function Lowest_Battery_Known return Boolean is (Low_Known);
   function Lowest_Battery_Pct return Natural is (Low_Pct);
   function Tray_Badge_Text return String is (Badge_Buf (1 .. Badge_Len));
   function Tray_Tooltip return String is (Tip_Buf (1 .. Tip_Len));

end Desktop_Bluetooth_Battery;
