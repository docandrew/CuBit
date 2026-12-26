pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles.IPC;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.Waits;
with Notification_ABI;

package body Capability_Test_Helper is
   package IPC renames CuBit.Handles.IPC;
   package NA renames Notification_ABI;

   Pending_Target : CuBit.Handles.Endpoint;
   Pending_Msg    : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
   Done           : Boolean := True with Atomic;
   Delivered      : Boolean := False with Atomic;

   procedure Sender (Arg : Unsigned_64) is
      pragma Unreferenced (Arg);
      Result : IPC.Send_Outcome;
   begin
      Result := IPC.Send_One_Way
        (Pending_Target, Pending_Msg, Deadline => IPC.Indefinitely);
      Delivered := IPC."=" (Result, IPC.Taken);
      Done := True;
   end Sender;

   function Start_Send
     (Target : CuBit.Handles.Endpoint;
      Msg    : CuBit.Messages.Message) return Boolean
   is
      Started : Boolean;
      Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 2_000;
   begin
      Pending_Target := Target;
      Pending_Msg := Msg;
      Delivered := False;
      Done := False;
      Started := False;
      for Attempt in 1 .. 20 loop
         CuBit.Threads.Start (Sender'Access, 0, Started);
         exit when Started;
         declare
            Ignore : Unsigned_64 := CuBit.Waits.Sleep_For (2);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;
      if not Started then
         Done := True;
         return False;
      end if;
      return CuBit.Waits.Wait_Activity (CuBit.Waits.Milliseconds (Deadline)) = NA.Activity_Work;
   end Start_Send;

   function Finish_Send return Boolean is
      Ignore : Unsigned_64;
   begin
      while not Done loop
         Ignore := CuBit.Waits.Sleep_For (1);
      end loop;
      return Delivered;
   end Finish_Send;
end Capability_Test_Helper;
