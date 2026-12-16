------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Device and legacy interrupts for drivers and devmgr
--  (IPC revision 2, E2; docs/msi-interrupts.md).
--
--  @description
--  A driver binds each interrupt vector or legacy line in its CAP_IRQ handle
--  to a badged notification (CuBit.Handles.Notifications) via Receiver.
--  When an interrupt fires, the kernel signals that notification directly
--  from interrupt context (no mailbox doorbell). Poll takes and clears
--  pending badge bits; Wait sleeps directly on the notification until any
--  bound interrupt fires or a deadline passes.
--
--  devmgr alone holds the vector authority and uses Allocate, Release and
--  Read.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Device_Vector_ABI; use Device_Vector_ABI;

with CuBit.Handles;
with CuBit.Handles.Notifications;
with CuBit.Process_IDs;

package CuBit.Device_Interrupts is

   subtype Process_ID is CuBit.Process_IDs.Process_ID;
   subtype Vector_Index is Natural range 0 .. Max_Block_Vectors - 1;

   type Interrupt_Block is record
      Valid : Boolean := False;
      Head  : Device_Vector := Device_Vector'First;
      Count : Block_Size := 1;
   end record;

   --  The block a driver's interrupt handle names (its startup "device"
   --  or similar entry); Valid False if it names no vector block.
   function Block_Of (Item : CuBit.Handles.Interrupt) return Interrupt_Block;

   ---------------------------------------------------------------------------
   --  Notification-backed interrupt receiver (legacy lines & MSI/MSI-X)
   ---------------------------------------------------------------------------
   type Receiver is private;
   No_Receiver : constant Receiver;

   function Is_Open (R : Receiver) return Boolean;

   --  Create a notification, optionally bind it to the calling thread (so
   --  signals wake Receive / Wait_For_Activity / ReplyRecv), and bind vector
   --  offsets 0 .. Count - 1 of Item with badges 2**0 .. 2**(Count - 1).
   function Open
     (Item           : CuBit.Handles.Interrupt;
      Count          : Positive := 1;
      Bind_To_Thread : Boolean := True) return Receiver;

   --  Bind an additional CAP_IRQ handle (or offset) to an existing Receiver
   --  with a chosen badge (1 .. Notification_ABI.Badge_Last).
   function Attach
     (R      : Receiver;
      Item   : CuBit.Handles.Interrupt;
      Offset : Natural := 0;
      Badge  : Unsigned_64 := 1) return Boolean;

   --  Close the receiver's notification (any bound IRQ becomes a safe no-op).
   procedure Close (R : in out Receiver);

   --  Non-blocking poll: takes and clears pending interrupt badge bits (0 if
   --  none fired).
   function Poll (R : Receiver) return Unsigned_64;

   --  Wait until any bound interrupt fires or Deadline (absolute monotonic
   --  microseconds) passes. Returns the pending badge bits, or 0 on timeout.
   function Wait (R : Receiver; Deadline : Unsigned_64) return Unsigned_64;

   --  Whether vector Index fired in a Bits word returned by Poll or Wait.
   function Fired_Bit (Bits : Unsigned_64; Index : Vector_Index := 0) return Boolean is
     ((Bits and Shift_Left (Unsigned_64'(1), Index)) /= 0);

   ---------------------------------------------------------------------------
   --  devmgr: the vector authority (its boot root, a CuBit.Handles.Interrupt)
   ---------------------------------------------------------------------------
   type Allocation is record
      Valid       : Boolean := False;
      Head        : Device_Vector := Device_Vector'First;
      Count       : Block_Size := 1;
      Destination : Destination_ID := 0;
      --  The allocated CAP_IRQ handle in devmgr's table (moved to the owner in
      --  its bootstrap meeting); Why when not Valid.
      Owner_Handle : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
      Why          : CuBit.Handles.Refusal := CuBit.Handles.ABI.Invalid_Argument;
   end record;

   --  Bind Count vectors to Owner, delivered to CPU, and place the read-only
   --  CAP_IRQ in the caller's table to move into Owner at bootstrap.
   function Allocate
     (Owner : Process_ID; Control : CuBit.Handles.Process; Count : Block_Size;
      CPU : Natural; Authority : CuBit.Handles.Interrupt) return Allocation;

   --  Free a block after masking it at the device.
   function Release
     (Head : Device_Vector; Authority : CuBit.Handles.Interrupt) return Boolean;

   --  A vector's interrupt count, owner identity or binding; all ones when
   --  refused.
   function Read
     (Vector : Device_Vector; Field : Read_Field; Authority : CuBit.Handles.Interrupt)
      return Unsigned_64;

   type MSI_Binding is record
      Bound        : Boolean := False;
      Needs_Custom : Boolean := False;
      Doorbell     : Unsigned_64 := 0;
      Event_Base   : Unsigned_32 := 0;
   end record;

   function Bind_MSI_Device
     (Head : Device_Vector; Count : Block_Size; Requester_ID : Unsigned_16;
      CPU : Natural; Authority : CuBit.Handles.Interrupt) return MSI_Binding;

private
   type Receiver is record
      Wait : CuBit.Handles.Notifications.Waitable :=
        CuBit.Handles.Notifications.No_Waitable;
   end record;
   No_Receiver : constant Receiver := (Wait => CuBit.Handles.Notifications.No_Waitable);
end CuBit.Device_Interrupts;
