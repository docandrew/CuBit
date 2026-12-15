------------------------------------------------------------------------------
--  CuBitOS — AArch64 I/O APIC Adapter (backed by GICv3 Distributor SPIs)
------------------------------------------------------------------------------
pragma Ada_2022;
with GICv3;

package body ioapic with
   SPARK_Mode => On
is

   procedure setupIOAPIC (expectedID : in Unsigned_32) with
      SPARK_Mode => Off
   is
      pragma Unreferenced (expectedID);
   begin
      null;
   end setupIOAPIC;

   procedure enableIRQ
     (irq            : in InterruptNumbers.x86Interrupt;
      cpu            : in Unsigned_32;
      levelTriggered : in Boolean := False;
      activeLow      : in Boolean := False;
      masked         : in Boolean := False)
   with
      SPARK_Mode => Off
   is
      pragma Unreferenced (activeLow);
      IntID : constant Unsigned_32 := Unsigned_32 (irq);
   begin
      if masked then
         GICv3.Set_IRQ_Affinity (IntID, Natural (cpu));
         GICv3.Disable_IRQ (IntID);
      else
         GICv3.Enable_IRQ
           (IntID           => IntID,
            Target_CPU      => Natural (cpu),
            Level_Triggered => levelTriggered);
      end if;
   end enableIRQ;

   procedure setMasked
     (irq    : in InterruptNumbers.x86Interrupt;
      masked : in Boolean)
   with
      SPARK_Mode => Off
   is
      IntID : constant Unsigned_32 := Unsigned_32 (irq);
   begin
      if masked then
         GICv3.Disable_IRQ (IntID);
      else
         GICv3.Enable_IRQ (IntID);
      end if;
   end setMasked;

   function redirectionEntries return Natural with
      SPARK_Mode => Off
   is
   begin
      return GICv3.Max_SPIs;
   end redirectionEntries;

end ioapic;
