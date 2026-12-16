-------------------------------------------------------------------------------
--  CuBitOS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Interrupt capability Calls (IPC revision 2, E2): binding a badged
--  notification Wake capability to a legacy interrupt line or a message-
--  signaled device vector, and acknowledging a level-triggered legacy line.
--
--  @description
--  A driver calls its CAP_IRQ handle (with RIGHT_READ) using these labels:
--   * Bind_Notification_Label (16#1201#):
--       words(0) = vector offset within the CAP_IRQ block (0 for a legacy
--                  line or single-vector MSI, 0 .. count - 1 for MSI-X)
--       words(1) = CAP_NOTIFICATION_OBJECT Wake handle (RIGHT_WRITE) to
--                  signal when that vector fires, or Capability_ABI.No_Handle
--                  (0) to unbind.
--     If an interrupt fired for this owner before binding, the kernel signals
--     the bound notification immediately so early interrupts are never lost.
--   * Acknowledge_Label (16#1202#):
--       Legacy line (param = 1) owner acknowledgement. Reply words(0) is
--       Outcome, words(1) is the line's saturating delivery count.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Interrupt_Binding_ABI with
   SPARK_Mode => On,
   Pure
is
   Bind_Notification_Label : constant := 16#1201#;
   Acknowledge_Label       : constant := 16#1202#;
   --  IRQ line & device vector management Calls on CAP_IRQ (S4b.1; replaces
   --  ENABLE_IRQ 75 and ALLOCATE/RELEASE/READ_DEVICE_VECTOR 130-132):
   Route_Line_Label        : constant := 16#1203#;
   Allocate_Vectors_Label  : constant := 16#1204#;
   Release_Vectors_Label   : constant := 16#1205#;
   Read_Vector_Label       : constant := 16#1206#;
   Bind_MSI_Device_Label   : constant := 16#1207#;

   type Outcome is
     (Ok,
      Not_Allowed,
      Bad_Offset,
      Bad_Notification,
      Not_Owner,
      Refused);
   for Outcome use
     (Ok               => 0,
      Not_Allowed      => 1,
      Bad_Offset       => 2,
      Bad_Notification => 3,
      Not_Owner        => 4,
      Refused          => 5);

   function Outcome_Word (O : Outcome) return Unsigned_64 is
     (Unsigned_64 (Outcome'Enum_Rep (O)));

   function Is_Outcome_Word (W : Unsigned_64) return Boolean is
     (W <= Outcome_Word (Outcome'Last));

   function To_Outcome (W : Unsigned_64) return Outcome is
     (case W is
        when 0 => Ok,
        when 1 => Not_Allowed,
        when 2 => Bad_Offset,
        when 3 => Bad_Notification,
        when 4 => Not_Owner,
        when others => Refused);
end Interrupt_Binding_ABI;
