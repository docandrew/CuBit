------------------------------------------------------------------------------
--  CuBitOS — AArch64 Inter-Processor Interrupt (IPI) via GICv3 SGIs
------------------------------------------------------------------------------
pragma Ada_2022;
with CPU_Topology;
with CPU_Topology.Boot;
with GICv3;

package body IPI with
   SPARK_Mode => Off
is

   procedure init (lapicBase : in System.Address) is
      pragma Unreferenced (lapicBase);
   begin
      null;
   end init;

   procedure sendReschedule (targetCPU : in Natural) is
   begin
      if targetCPU >= CPU_Topology.Count (CPU_Topology.Boot.CPUs) then
         raise Program_Error with "IPI target is not a discovered CPU";
      end if;
      GICv3.Send_SGI (targetCPU, GICv3.SGI_Reschedule);
   end sendReschedule;

   procedure broadcastReschedule is
   begin
      if CPU_Topology.Count (CPU_Topology.Boot.CPUs) <= 1 then
         return;
      end if;
      GICv3.Broadcast_SGI (GICv3.SGI_Reschedule);
   end broadcastReschedule;

end IPI;
