------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with Startup;

package body RTW89_Wifi_Link is
   package NL renames CuBit.Net_Link;
   package WS renames CuBit.Wifi_Scan;
   package Ring renames CuBit.Wifi_Driver.Rings;
   package HIPC renames CuBit.Handles.IPC;
   package N renames CuBit.Handles.Notifications;
   use type System.Address;

   REPLY_OK : constant Unsigned_32 := 16#F000#;
   --  wifi.svc answers Attach at once: a missed deadline means it is gone.
   Attach_Deadline_MS : constant Unsigned_64 := 2_000;

   Service    : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Wifi_Waker : N.Waker := N.No_Waker;
   Handle     : Unsigned_64 := 0;
   Grant_Base : System.Address := System.Null_Address;
   Scan_Generation : NL.Generation := NL.Never_Reported;
   Receiving_Out : Ring.Producer := Ring.New_Producer;    --  our frames to wifi.svc
   Sending_In    : Ring.Consumer := Ring.New_Consumer;    --  wifi.svc's frames to us
   Counted : Statistics;

   function Is_Attached return Boolean is (Grant_Base /= System.Null_Address);

   procedure Fence is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end Fence;

   procedure Compiler_Barrier is
   begin
      System.Machine_Code.Asm ("", Clobber => "memory", Volatile => True);
   end Compiler_Barrier;

   function Word_At (Offset : Natural) return System.Address is (Grant_Base + Storage_Offset (Offset));

   procedure Store (Offset : Natural; Value : Unsigned_32) is
      Cell : Unsigned_32 with Volatile, Import, Address => Word_At (Offset);
   begin
      Cell := Value;
   end Store;

   function Load (Offset : Natural) return Unsigned_32 is
      Cell : Unsigned_32 with Volatile, Import, Address => Word_At (Offset);
   begin
      return Cell;
   end Load;

   procedure Ring_Doorbell is
      Ignore : Unsigned_64;
   begin
      if N.Valid (Wifi_Waker) then
         Ignore := N.Wake (Wifi_Waker);
      end if;
   end Ring_Doorbell;

   procedure Attach (Address : NL.Hardware_Address; Status : out Attach_Status) is
      Call : Message :=
        (tag => (label => D.Label (D.Attach), length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [NL.Address_Word (Address), 0, 0, 0], senderDomain => <>);
      Answer : MessageTag;
      Own_Waker : N.Waker := N.No_Waker;
      Waker_Out : N.ABI.Outcome;
      Result    : HIPC.Call_Result;
      Ignore_Close : Boolean;
      use type N.ABI.Outcome;
      Wifi_Mem : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Mem_Carried : HIPC.Carried;
      Has_Mem : Boolean := False;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      OK : Boolean;
   begin
      if not Startup.Wifi.Present then
         Status := No_Wifi_Service;
         return;
      end if;
      Service := Startup.Wifi.Value;
      Waker_Out := N.Mint_Thread_Waker (Badge => 4, Grant => False, Result => Own_Waker);
      if Waker_Out = N.ABI.Ok then
         Result := HIPC.Call_With
           (Service, Call, Deadline_After (Attach_Deadline_MS),
            [1 => HIPC.Moved (Own_Waker)], Capacity => 2);
         if not Result.Sent_Taken then
            Ignore_Close := N.Close (Own_Waker);
         end if;
      else
         Result := HIPC.Call_With
           (Service, Call, Deadline_After (Attach_Deadline_MS),
            HIPC.Sent_Handles'(1 .. 0 => <>), Capacity => 2);
      end if;
      Answer := (if Result.Answered then Result.Tag else NULL_TAG);
      if Answer.label /= REPLY_OK or else Call.words (0) not in D.Handle then
         for K in 1 .. Result.Received.Count loop
            declare
               Ignored : constant HIPC.Close_Result :=
                 HIPC.Close (HIPC.Carried_At (Result.Received, K));
               pragma Unreferenced (Ignored);
            begin
               null;
            end;
         end loop;
         Status := Refused;
         return;
      end if;
      for K in 1 .. Result.Received.Count loop
         declare
            Carried : constant HIPC.Carried := HIPC.Carried_At (Result.Received, K);
            Taken : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (Carried);
         begin
            if Taken.OK and then not N.Valid (Wifi_Waker) then
               Wifi_Waker := Taken.Value;
            elsif not Has_Mem then
               Mem_Carried := Carried;
               Has_Mem := True;
            else
               declare
                  Ignored : constant HIPC.Close_Result := HIPC.Close (Carried);
                  pragma Unreferenced (Ignored);
               begin
                  null;
               end;
            end if;
         end;
      end loop;
      if not Has_Mem then
         Status := Grant_Refused;
         return;
      end if;
      Handle := Call.words (0);
      CuBit.Memory_Loans.Map_Carried
        (Mem_Carried, D.Grant_Bytes, Writable => True,
         Mem => Wifi_Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => OK);
      if not OK then
         Status := Grant_Refused;
         return;
      end if;
      pragma Unreferenced (Wifi_Mem);
      Grant_Base := Mapped;
      Status := Attached;
   end Attach;

   procedure Publish (Result : WS.Scan_Result) is
      Block : WS.Block;
   begin
      if not Is_Attached then
         return;
      end if;
      Scan_Generation := NL.Begin_Write (Scan_Generation);
      Store (D.Scan_At + WS.Generation_Word * WS.Word_Bytes, Scan_Generation);
      Compiler_Barrier;
      Block := WS.Encode (Result, Scan_Generation);
      for W in WS.Generation_Word + 1 .. WS.Block_Words - 1 loop
         Store (D.Scan_At + W * WS.Word_Bytes, Block (W));
      end loop;
      Compiler_Barrier;
      Scan_Generation := NL.End_Write (Scan_Generation);
      Store (D.Scan_At + WS.Generation_Word * WS.Word_Bytes, Scan_Generation);
   end Publish;

   procedure Deliver (Kind : D.Frame_Kind; Frame : Frame_Bytes) is
      OK : Boolean;
   begin
      if not Is_Attached or else Frame'Length not in 1 .. D.Maximum_Frame then
         Counted.Dropped := Counted.Dropped + 1;
         return;
      end if;
      Ring.Accept_Consumed (Receiving_Out, Ring.Index (Load (D.Receive_Header_At + D.Consumed_At)), OK);
      if not OK or else Ring.Space (Receiving_Out) = 0 then
         Counted.Dropped := Counted.Dropped + 1;
         return;
      end if;
      declare
         Slot_At : constant Natural := D.Receive_Slots_At + Ring.Next_Slot (Receiving_Out) * D.Slot_Bytes;
         Cells : Frame_Bytes (0 .. D.Slot_Bytes - 1) with Import, Volatile, Address => Word_At (Slot_At);
      begin
         for I in 0 .. Frame'Length - 1 loop
            Cells (D.Frame_At + I) := Frame (Frame'First + I);
         end loop;
         Store (Slot_At + D.Length_At, Unsigned_32 (Frame'Length));
         Store (Slot_At + D.Kind_At, Unsigned_32 (D.Frame_Kind'Enum_Rep (Kind)));
      end;
      Ring.Commit (Receiving_Out);
      Fence;
      Store (D.Receive_Header_At + D.Produced_At, Unsigned_32 (Receiving_Out.Produced));
      Counted.Delivered := Counted.Delivered + 1;
      Ring_Doorbell;
   end Deliver;

   procedure Next_Frame (Kind : out D.Frame_Kind; Frame : out Frame_Buffer; Length : out Natural;
                         Found : out Boolean) is
      OK : Boolean;
   begin
      Kind := D.Management;
      Frame := [others => 0];
      Length := 0;
      Found := False;
      if not Is_Attached then
         return;
      end if;
      Fence;
      Ring.Accept_Produced (Sending_In, Ring.Index (Load (D.Transmit_Header_At + D.Produced_At)), OK);
      if not OK then
         return;
      end if;
      while Sending_In.Available > 0 and then not Found loop
         declare
            Slot_At : constant Natural := D.Transmit_Slots_At + Ring.Head_Slot (Sending_In) * D.Slot_Bytes;
            Size : constant Unsigned_32 := Load (Slot_At + D.Length_At);
            Kind_Word : constant Unsigned_32 := Load (Slot_At + D.Kind_At);
            Cells : Frame_Bytes (0 .. D.Slot_Bytes - 1) with Import, Volatile, Address => Word_At (Slot_At);
         begin
            if D.Fits (Size)
              and then (Kind_Word = D.Frame_Kind'Enum_Rep (D.Management)
                        or else Kind_Word = D.Frame_Kind'Enum_Rep (D.EAPOL))
            then
               Kind := (if Kind_Word = D.Frame_Kind'Enum_Rep (D.Management) then D.Management else D.EAPOL);
               Length := Natural (Size);
               for I in 0 .. Length - 1 loop
                  Frame (I) := Cells (D.Frame_At + I);
               end loop;
               Found := True;
               Counted.Taken := Counted.Taken + 1;
            else
               Counted.Refused_Frames := Counted.Refused_Frames + 1;
            end if;
         end;
         Ring.Release (Sending_In);
      end loop;
      Store (D.Transmit_Header_At + D.Consumed_At, Unsigned_32 (Sending_In.Consumed));
   end Next_Frame;

   function Next_Command return Pending_Command is
      M : Message :=
        (tag => (label => D.Label (D.Command_Wait), length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [Handle, 0, 0, 0], senderDomain => <>);
      Answer : MessageTag;
   begin
      if not Is_Attached then
         return (others => <>);
      end if;
      Answer := capCall (Service, M, Deadline_After (Attach_Deadline_MS));
      if D.Is_Command (Answer.label) then
         return (Present => True, Label => Answer.label, Words => M.words);
      end if;
      return (others => <>);
   end Next_Command;

   procedure Done (Label : Unsigned_32; Result : D.Outcome) is
      M : Message :=
        (tag => (label => D.Label (D.Command_Done), length => 3, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [Handle, Unsigned_64 (Label), Unsigned_64 (D.Outcome'Enum_Rep (Result)), 0], senderDomain => <>);
      Ignore : MessageTag;
   begin
      if not Is_Attached then
         return;
      end if;
      Ignore := capCall (Service, M, Deadline_After (Attach_Deadline_MS));
   end Done;

   function Counts return Statistics is (Counted);

end RTW89_Wifi_Link;
