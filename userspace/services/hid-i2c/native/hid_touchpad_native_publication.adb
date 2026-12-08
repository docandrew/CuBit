pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Handles.IPC;
with CuBit.Input;
with CuBit.Input_Rings;
with Pointer_Pending;
package body HID_Touchpad_Native_Publication is
   package M renames CuBit.Messages;
   package IR renames CuBit.Input_Rings;
   use type CuBit.Process_IDs.Process_ID;
   use type CuBit.Channels.Introduction_Result, CuBit.Channels.Open_Result;

   Desktop_Ep : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Channel    : CuBit.Channels.Channel;
   Ring       : IR.Channels.Producer;
   Ring_Open  : Boolean := False;
   Last_Peer  : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process;

   function Address_Of (Base : Unsigned_64) return System.Address is
     (System.Storage_Elements.To_Address (System.Storage_Elements.Integer_Address (Base)));

   procedure Reset_Ring is
      Ignore : CuBit.Handles.IPC.Close_Result;
   begin
      if Ring_Open then
         IR.Channels.Detach_Producer (Ring);
         CuBit.Channels.Close (Channel);
         Ring_Open := False;
      end if;
      if CuBit.Handles.Valid (Desktop_Ep) then
         Ignore := CuBit.Handles.IPC.Close (Desktop_Ep);
         Desktop_Ep := CuBit.Handles.No_Endpoint;
      end if;
   end Reset_Ring;

   function Ensure_Ring (Target : CuBit.Process_IDs.Process_ID) return Boolean is
      Introduced : CuBit.Channels.Introduction_Result;
      Opened     : CuBit.Channels.Open_Result;
      Refusal    : CuBit.Channel_Protocol.Open_Refusal;
   begin
      if Target /= Last_Peer then
         Reset_Ring;
         Last_Peer := Target;
      end if;
      if Ring_Open then
         return True;
      end if;
      if not CuBit.Handles.Valid (Manager) then
         return False;
      end if;
      CuBit.Channels.Introduce
        (Manager, IR.Contract, Desktop_Ep, Introduced, Refusal,
         Deadline => M.Deadline_After (2_000));
      if Introduced /= CuBit.Channels.Introduced then
         return False;
      end if;
      CuBit.Channels.Open
        (Desktop_Ep, IR.Contract, CuBit.Channels.Producing, Channel, Opened, Refusal,
         Deadline => M.Deadline_After (2_000));
      if Opened /= CuBit.Channels.Opened then
         Reset_Ring;
         return False;
      end if;
      IR.Channels.Attach_Producer (Ring, Address_Of (Channel.Own_Base), Address_Of (Channel.Peer_Base));
      Ring_Open := True;
      return True;
   end Ensure_Ring;

   function Consumer return CuBit.Process_IDs.Process_ID is
     (M.Registered_Driver (M.DRIVER_MOUSE));

   function Try_Publish (Target : CuBit.Process_IDs.Process_ID; Message : M.Message) return Boolean is
      Touchpad_Flag : constant Unsigned_64 :=
        Shift_Left (Unsigned_64 (Pointer_Pending.Flag_Touchpad), Pointer_Pending.Flags_Shift);
      Words  : constant CuBit.Input.Report_Words :=
        (Sequence => Message.words (0), Header => Message.words (1),
         Payload  => Message.words (2) or Touchpad_Flag, Snapshot => Message.words (3));
      Pushed, Need_Ring : Boolean := False;
      Ignore : CuBit.Channels.Signal_Result;
   begin
      if not Ensure_Ring (Target) then
         return False;
      end if;
      IR.Channels.Push (Ring, Words, Pushed, Need_Ring);
      if Need_Ring then
         CuBit.Channels.Signal (Channel, Sync => False, Result => Ignore, Urgent => True);
      end if;
      return Pushed;
   end Try_Publish;
end HID_Touchpad_Native_Publication;
