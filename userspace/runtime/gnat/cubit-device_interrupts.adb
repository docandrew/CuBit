------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Device and legacy interrupts - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Notification_ABI;
with CuBit.Handles.Control;
with CuBit.Handles.IPC;

package body CuBit.Device_Interrupts is

   package N renames CuBit.Handles.Notifications;
   use type CuBit.Handles.ABI.Kind;
   use type Notification_ABI.Outcome;

   function Block_Of (Item : CuBit.Handles.Interrupt) return Interrupt_Block is
      D : constant CuBit.Handles.IPC.Description := CuBit.Handles.IPC.Describe (Item);
   begin
      if not D.Current or else D.Kind /= CuBit.Handles.ABI.Interrupt
        or else D.Object not in First_Vector .. Last_Vector
        or else D.Parameter not in 1 .. Max_Block_Vectors
        or else D.Parameter - 1 > Last_Vector - D.Object
      then
         return (others => <>);
      end if;
      return (Valid => True,
              Head  => Device_Vector (D.Object),
              Count => Block_Size (D.Parameter));
   end Block_Of;

   function Is_Open (R : Receiver) return Boolean is (N.Valid (R.Wait));

   function Attach
     (R      : Receiver;
      Item   : CuBit.Handles.Interrupt;
      Offset : Natural := 0;
      Badge  : Unsigned_64 := 1) return Boolean
   is
      W      : N.Waker;
      OK     : Boolean;
      Ignore : Boolean;
   begin
      if not N.Valid (R.Wait) or else Badge = 0 or else Badge > Notification_ABI.Badge_Last then
         return False;
      end if;
      if N.Mint_Waker (R.Wait, Badge, Grant => False, Result => W) /= Notification_ABI.Ok then
         return False;
      end if;
      OK := N.Bind_Interrupt (Item, Offset, W);
      Ignore := N.Close (W);
      return OK;
   end Attach;

   function Open
     (Item           : CuBit.Handles.Interrupt;
      Count          : Positive := 1;
      Bind_To_Thread : Boolean := True) return Receiver
   is
      R      : Receiver := No_Receiver;
      Ignore : Boolean;
   begin
      if Count > 63 then
         return No_Receiver;
      end if;
      if N.Create (N.Own_Process, R.Wait) /= Notification_ABI.Ok then
         return No_Receiver;
      end if;
      if Bind_To_Thread then
         if N.Bind_Leaf_To_Thread (R.Wait, N.IRQ_Root_Badge) /= Notification_ABI.Ok then
            Ignore := N.Close (R.Wait);
            return No_Receiver;
         end if;
      end if;
      for I in 0 .. Count - 1 loop
         if not Attach (R, Item, Offset => I, Badge => Shift_Left (Unsigned_64'(1), I)) then
            Ignore := N.Close (R.Wait);
            return No_Receiver;
         end if;
      end loop;
      return R;
   end Open;

   procedure Close (R : in out Receiver) is
      Ignore : Boolean;
   begin
      if N.Valid (R.Wait) then
         Ignore := N.Close (R.Wait);
         R := No_Receiver;
      end if;
   end Close;

   function Poll (R : Receiver) return Unsigned_64 is
      Bits : Unsigned_64;
   begin
      if not N.Valid (R.Wait) then
         return 0;
      end if;
      Bits := N.Wait (R.Wait, N.Now);
      return (if Bits <= Notification_ABI.Badge_Last then Bits else 0);
   end Poll;

   function Wait (R : Receiver; Deadline : Unsigned_64) return Unsigned_64 is
      Bits : Unsigned_64;
   begin
      if not N.Valid (R.Wait) then
         return 0;
      end if;
      Bits := N.Wait (R.Wait, Deadline);
      return (if Bits <= Notification_ABI.Badge_Last then Bits else 0);
   end Wait;

   function Allocate
     (Owner : Process_ID; Control : CuBit.Handles.Process; Count : Block_Size;
      CPU : Natural; Authority : CuBit.Handles.Interrupt) return Allocation
   is
      Block : constant CuBit.Handles.Control.Vector_Block :=
        CuBit.Handles.Control.Allocate_Vectors
          (Owner, Control, Unsigned_64 (Count), Unsigned_64 (CPU), Authority);
   begin
      if not Block.Allocated then
         return (Why => Block.Why, others => <>);
      elsif not Valid_Allocation (Block.Allocation) then
         return (others => <>);
      end if;
      return (Valid        => True,
              Head         => Head_Of (Block.Allocation),
              Count        => Count_Of (Block.Allocation),
              Destination  => Destination_Of (Block.Allocation),
              Owner_Handle => Block.Owner,
              Why          => CuBit.Handles.ABI.Invalid_Argument);
   end Allocate;

   function Release
     (Head : Device_Vector; Authority : CuBit.Handles.Interrupt) return Boolean is
     (CuBit.Handles.Control.Release_Vectors (Unsigned_64 (Head), Authority));

   function Read
     (Vector : Device_Vector; Field : Read_Field; Authority : CuBit.Handles.Interrupt)
      return Unsigned_64 is
     (CuBit.Handles.Control.Read_Vector
        (Unsigned_64 (Vector), Unsigned_64 (Read_Field'Enum_Rep (Field)), Authority));

   function Bind_MSI_Device
     (Head : Device_Vector; Count : Block_Size; Requester_ID : Unsigned_16;
      CPU : Natural; Authority : CuBit.Handles.Interrupt) return MSI_Binding
   is
      Res : constant CuBit.Handles.Control.MSI_Device_Binding :=
        CuBit.Handles.Control.Bind_MSI_Device
          (Unsigned_64 (Head), Unsigned_64 (Count), Requester_ID,
           Unsigned_64 (CPU), Authority);
   begin
      return (Bound        => Res.Bound,
              Needs_Custom => Res.Needs_Custom,
              Doorbell     => Res.Doorbell,
              Event_Base   => Res.Event_Base);
   end Bind_MSI_Device;

end CuBit.Device_Interrupts;
