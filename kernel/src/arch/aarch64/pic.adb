------------------------------------------------------------------------------
--  CuBitOS — AArch64 Legacy 8259A PIC Stub (no 8259A hardware on ARM64)
------------------------------------------------------------------------------
pragma Ada_2022;

package body pic with
   Refined_State => (IRQMaskState => irqMask),
   SPARK_Mode    => On
is
   irqMask : Unsigned_16 := 16#FFFF#;

   function getIRQMask return Unsigned_16 with
      SPARK_Mode      => On,
      Refined_Global  => (Input => irqMask),
      Refined_Depends => (getIRQMask'Result => irqMask),
      Refined_Post    => (getIRQMask'Result = irqMask)
   is
   begin
      return irqMask;
   end getIRQMask;

   procedure setIRQMask (mask : Unsigned_16) with
      SPARK_Mode => Off
   is
   begin
      irqMask := mask;
   end setIRQMask;

   procedure initIRQ with
      SPARK_Mode => Off
   is
   begin
      irqMask := 16#FFFB#;
   end initIRQ;

   procedure setupPIC with
      SPARK_Mode => On
   is
   begin
      initIRQ;
      initialized := True;
   end setupPIC;

   procedure finishIRQ (irqnum : in x86Interrupt) with
      SPARK_Mode => Off
   is
      pragma Unreferenced (irqnum);
   begin
      null;
   end finishIRQ;

   procedure disable with
      SPARK_Mode => Off
   is
   begin
      irqMask := 16#FFFF#;
   end disable;

   procedure enableIRQ (int : in x86Interrupt) with
      SPARK_Mode => On
   is
      mask : constant Unsigned_16 :=
        irqMask and (not Shift_Left (1, (int - 32)));
   begin
      setIRQMask (mask);
   end enableIRQ;

   procedure disableIRQ (int : in x86Interrupt) with
      SPARK_Mode => On
   is
      mask : constant Unsigned_16 :=
        irqMask or Shift_Left (1, (int - 32));
   begin
      setIRQMask (mask);
   end disableIRQ;

end pic;
