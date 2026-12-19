------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.IPC;
with CuBit.Interface_Declarations;
with CuBit.Kernel_ABI;
with CuBit.Memory_Loans;
with CuBit.Messages;

package body CuBit.Interface_Client is
   package HIPC renames CuBit.Handles.IPC;
   package ID   renames CuBit.Interface_Declarations;
   package ABI  renames CuBit.Kernel_ABI;
   use CuBit.Messages;

   function Decode_Status (Word : Unsigned_64) return IA.Activation_Status;

   function Decode_Status (Word : Unsigned_64) return IA.Activation_Status is
   begin
      if Word <= IA.Activation_Status'Enum_Rep (IA.Activation_Status'Last) then
         return IA.Activation_Status'Val (Word);
      end if;
      return IA.Status_Not_Available;
   end Decode_Status;

   procedure Bind
     (Procmgr_EP   : H.Endpoint;
      Contract     : String;
      Timeout_Ms   : Unsigned_64 := 3_500;
      Provider_EP  : out H.Endpoint;
      Provider_PID : out Unsigned_64;
      Status       : out IA.Activation_Status)
   is
      Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      OK   : Boolean := False;
      Msg  : Message := NULL_MESSAGE;
   begin
      Provider_EP := H.No_Endpoint;
      Provider_PID := 0;
      Status := IA.Status_Not_Available;
      if not H.Valid (Procmgr_EP)
        or else Contract'Length = 0
        or else Contract'Length > ID.Maximum_Name_Bytes
      then
         Status := IA.Status_Malformed_Request;
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (1, Loan, OK);
      if not OK then
         Status := IA.Status_Not_Available;
         return;
      end if;

      declare
         Dst : array (1 .. Contract'Length) of Unsigned_8 with Import, Address => Loan.Base;
      begin
         for I in 1 .. Contract'Length loop
            Dst (I) := Unsigned_8 (Character'Pos (Contract (Contract'First + I - 1)));
         end loop;
      end;

      Msg.tag := (label => IA.OP_INTERFACE_BIND, length => 2,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Unsigned_64 (Contract'Length);
      Msg.words (1) := IA.Bind_Flag_Wait_Ready;

      declare
         Sent     : constant HIPC.Sent_Handles (1 .. 1) :=
           [1 => CuBit.Memory_Loans.Lend (Loan, Writable => False)];
         Call_Res : constant HIPC.Call_Result := HIPC.Call_With
           (Procmgr_EP, Msg, Deadline_After (Timeout_Ms), Sent, Capacity => 1);
      begin
         CuBit.Memory_Loans.Close (Loan);
         if Call_Res.Tag.label = ABI.Reply_OK and then Call_Res.Received.Count >= 1 then
            declare
               Acc : constant HIPC.Accepted_Endpoint :=
                 HIPC.Accept_Endpoint (HIPC.Carried_At (Call_Res.Received, 1));
               Ign : HIPC.Close_Result;
               pragma Unreferenced (Ign);
            begin
               if Acc.OK then
                  Provider_EP := Acc.Value;
                  Provider_PID := Msg.words (0);
                  Status := IA.Status_OK;
               else
                  Ign := HIPC.Close (HIPC.Carried_At (Call_Res.Received, 1));
                  Status := IA.Status_Not_Available;
               end if;
            end;
         else
            if Call_Res.Received.Count >= 1 then
               declare
                  Ign : constant HIPC.Close_Result :=
                    HIPC.Close (HIPC.Carried_At (Call_Res.Received, 1));
                  pragma Unreferenced (Ign);
               begin
                  null;
               end;
            end if;
            if Call_Res.Tag.label = REPLY_TIMEOUT then
               Status := IA.Status_Timed_Out;
            elsif Call_Res.Tag.label = ABI.Reply_Error and then Call_Res.Tag.length >= 1 then
               Status := Decode_Status (Msg.words (0));
            else
               Status := IA.Status_Not_Available;
            end if;
         end if;
      end;
   end Bind;

   procedure Notify_Ready
     (Procmgr_EP    : H.Endpoint;
      As_GUI        : Boolean := False;
      Strip_Network : out Boolean;
      OK            : out Boolean)
   is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      Strip_Network := False;
      OK := False;
      if not H.Valid (Procmgr_EP) then
         return;
      end if;
      Msg.tag := (label => IA.OP_INTERFACE_READY, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := (if As_GUI then 1 else 0);
      Tag := capCall (Procmgr_EP, Msg, Deadline_After (1_500));
      if Tag.label = ABI.Reply_OK then
         OK := True;
         Strip_Network := (Tag.length >= 2 and then Msg.words (1) /= 0);
      end if;
   end Notify_Ready;

   procedure Notify_Demote_GUI
     (Procmgr_EP   : H.Endpoint;
      Should_Drain : out Boolean;
      Idle_Seconds : out Unsigned_64;
      OK           : out Boolean)
   is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      Should_Drain := True;
      Idle_Seconds := 0;
      OK := False;
      if not H.Valid (Procmgr_EP) then
         return;
      end if;
      Msg.tag := (label => IA.OP_INTERFACE_DEMOTE_GUI, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (Procmgr_EP, Msg, Deadline_After (1_500));
      if Tag.label = ABI.Reply_OK then
         OK := True;
         Should_Drain := (Tag.length >= 1 and then Msg.words (0) /= 0);
         Idle_Seconds := (if Tag.length >= 2 then Msg.words (1) else 0);
      end if;
   end Notify_Demote_GUI;

   procedure Fetch_Weather_Forecast
     (Weather_EP : H.Endpoint;
      Output     : out String;
      Length     : out Natural;
      Is_Live    : out Boolean;
      OK         : out Boolean;
      Timeout_Ms : Unsigned_64 := 1_500)
   is
      Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK : Boolean := False;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
   begin
      Output := [others => ' '];
      Length := 0;
      Is_Live := False;
      OK := False;
      if not H.Valid (Weather_EP) or else Output'Length = 0 then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, L_OK);
      if not L_OK then
         return;
      end if;
      Msg.tag := (label => IA.OP_WEATHER_GET_FORECAST, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Weather_EP, Msg, Loan, Writable => True, Deadline => Deadline_After (Timeout_Ms));
      if Tag.label = ABI.Reply_OK and then Tag.length >= 1 then
         declare
            N : constant Natural := Natural (Unsigned_64'Min
              (Unsigned_64'Min (Msg.words (0), 4096), Unsigned_64 (Output'Length)));
            Src : constant array (1 .. 4096) of Unsigned_8 with Import, Address => Loan.Base;
         begin
            for I in 1 .. N loop
               Output (Output'First + I - 1) := Character'Val (Src (I));
            end loop;
            Length := N;
            Is_Live := (Tag.length >= 2 and then Msg.words (1) /= 0);
            OK := N > 0;
         end;
      end if;
      CuBit.Memory_Loans.Close (Loan);
   end Fetch_Weather_Forecast;

end CuBit.Interface_Client;
