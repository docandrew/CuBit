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
   use type Unsigned_16;

   Poll_Interval_Ms : constant Unsigned_64 := 3_000;
   IPC_Timeout_Ms   : constant Unsigned_64 := 40;

   BT_Ep        : CuBit.Handles.Endpoint := Desktop_Endpoints.Bluetooth_Service;
   Intro_Armed  : Boolean := False;
   Introduced   : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint with Volatile;
   Arrived_Late : Boolean := False with Atomic;

   Loan_Buf     : CuBit.Memory_Loans.Buffer;
   Loan_Tried   : Boolean := False;
   Loan_Ready   : Boolean := False;

   Due_Ms       : Unsigned_64 := 0;
   Summary_Buf  : String (1 .. 96) := [others => ' '];
   Summary_Len  : Natural range 0 .. 96 := 0;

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

   procedure Poll (Now_Ms : Unsigned_64; Changed : out Boolean) is
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      Next_B  : String (1 .. 96) := [others => ' '];
      Next_L  : Natural range 0 .. 96 := 0;
      Added   : Natural := 0;

      procedure Append (S : String) is
      begin
         for Ch of S loop
            if Next_L < Next_B'Last then
               Next_L := Next_L + 1;
               Next_B (Next_L) := Ch;
            end if;
         end loop;
      end Append;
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

      Msg.tag := (label => BP.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (BT_Ep, Msg, Deadline_After (IPC_Timeout_Ms));
      if Ending_Of (Tag) = Call_Answered and then Tag.label = BP.Reply_OK then
         declare
            Count : constant Natural :=
              Natural'Min (BP.Discovered_Count_Of (Msg.words (0)), BP.Max_Discovered_Devices);
         begin
            --  Pass 1: Connected devices with battery; Pass 2: Paired/beacon devices with battery.
            for Pass in 1 .. 2 loop
               for Idx in 1 .. Count loop
                  exit when Added >= 3;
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
                     Dev_F   : constant Unsigned_16 :=
                       Unsigned_16 (Shift_Right (Msg.words (1), 40) and 16#FFFF#);
                     Is_Conn : constant Boolean := (Dev_F and BP.Device_Flag_Connected) /= 0;
                     Is_Pair : constant Boolean := (Dev_F and BP.Device_Flag_Paired) /= 0;
                     Batt    : constant BT.Optional_Battery := BP.Battery_Of (Msg.words (2));
                     N_Len   : constant Natural :=
                       Natural'Min (Natural (Shift_Right (Msg.words (2), 24) and 16#FF#), 20);
                     Raw     : array (0 .. 63) of Unsigned_8 with Import, Address => Loan_Buf.Base;
                     Name    : String (1 .. 20) := [others => ' '];
                  begin
                     if Batt.Known and then ((Pass = 1 and then Is_Conn)
                                             or else (Pass = 2 and then not Is_Conn and then Is_Pair))
                     then
                        for K in 1 .. N_Len loop
                           Name (K) := Character'Val (Raw (K - 1));
                        end loop;
                        if Added > 0 then
                           Append ("  |  ");
                        end if;
                        if N_Len > 0 then
                           Append (Name (1 .. N_Len) & " ");
                        else
                           Append ("BT ");
                        end if;
                        --  Query per-earbud & case battery (AirPods / Beats) if present.
                        declare
                           TMsg : Message := NULL_MESSAGE;
                           TTag : MessageTag;
                           Has_Split : Boolean := False;
                        begin
                           TMsg.tag := (label => BP.Op_Get_Telemetry, length => 1,
                                        protocol => 0, ipc => <>, reserved => 0);
                           TMsg.words (0) := Msg.words (0);
                           TTag := capCall (BT_Ep, TMsg, Deadline_After (IPC_Timeout_Ms));
                           if Ending_Of (TTag) = Call_Answered and then TTag.label = BP.Reply_OK then
                              declare
                                 LB : constant BT.Optional_Battery :=
                                   BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TMsg.words (0), 8) and 16#FF#));
                                 RB : constant BT.Optional_Battery :=
                                   BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TMsg.words (0), 16) and 16#FF#));
                                 CB : constant BT.Optional_Battery :=
                                   BP.Battery_From_Wire (Unsigned_8 (Shift_Right (TMsg.words (0), 24) and 16#FF#));
                                 Need_Sp : Boolean := False;
                              begin
                                 if LB.Known or else RB.Known or else CB.Known then
                                    Has_Split := True;
                                    if LB.Known then
                                       Append ("L:" & Nat_Img (Natural (LB.Percent)) & "%");
                                       Need_Sp := True;
                                    end if;
                                    if RB.Known then
                                       if Need_Sp then Append (" "); end if;
                                       Append ("R:" & Nat_Img (Natural (RB.Percent)) & "%");
                                       Need_Sp := True;
                                    end if;
                                    if CB.Known then
                                       if Need_Sp then Append (" "); end if;
                                       Append ("C:" & Nat_Img (Natural (CB.Percent)) & "%");
                                    end if;
                                 end if;
                              end;
                           end if;
                           if not Has_Split then
                              Append (Nat_Img (Natural (Batt.Percent)) & "%");
                           end if;
                        end;
                        Added := Added + 1;
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end if;

      if Next_L /= Summary_Len or else Next_B (1 .. Next_L) /= Summary_Buf (1 .. Summary_Len) then
         Summary_Buf := Next_B;
         Summary_Len := Next_L;
         Changed := True;
      end if;
   end Poll;

   function Has_Any return Boolean is (Summary_Len > 0);
   function Row_Text return String is (Summary_Buf (1 .. Summary_Len));

end Desktop_Bluetooth_Battery;
