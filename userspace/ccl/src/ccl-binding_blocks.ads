------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Runtime binding numbers: one 16#1_0000#-wide block per interface a host
--  grants, so no two interfaces can share a number (CCL.Catalog.Install
--  also refuses a number another operation holds). wifi.scan once took
--  Install's block and native config-values took Log's; both silently
--  routed one interface's calls to the other.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CCL.Binding_Blocks with Pure, SPARK_Mode is

   type Block is
     (Host_Clock, Config, Log, Images, Console, Files, Processes, Programs,
      Lexicon, Calc, Install, Wifi, Config_Values, Llm, Secrets, Agent, Display, Bible,
      Machine, Metrics, Debug, Power, Net, Archive, Git, Graphics, Snapshots, Authority,
      IPC_Dynamic, Trust, Bluetooth, Deskbar);
   --  20 is reserved for the ACPI Power block. Machine is machine.*
   --  (power.svc's power-off and halt, PWR-003). Metrics is metrics.*
   --  (metrics.svc's series store, MET-002). Debug is debug.* (the debugger
   --  engine, DBG-001). Power is power.* (power.svc's power sources,
   --  PWR-004). Net is net.*, Archive archive.* and Git git.* (SELF-003).
   --  Graphics is graphics.* (devmgr's renderer report, GPU-014).
   --  Snapshots is snapshots.* (snapshots.svc generations & storehouse).
   --  The representation is the block's number; the compiler refuses two
   --  blocks with one number.
   for Block use
     (Host_Clock => 1, Config => 4, Log => 5, Images => 6, Console => 7,
      Files => 8, Processes => 9, Programs => 10, Lexicon => 11, Calc => 12,
      Install => 13, Wifi => 14, Config_Values => 15, Llm => 16, Secrets => 17,
      Agent => 18, Display => 19, Bible => 21, Machine => 22, Metrics => 23, Debug => 24,
      Power => 25, Net => 26, Archive => 27, Git => 28, Graphics => 29, Snapshots => 30,
      Authority => 31, IPC_Dynamic => 32, Trust => 33, Bluetooth => 34, Deskbar => 35);

   BLOCK_WIDTH : constant := 16#1_0000#;

   --  The block's lowest number (Programs numbers from here).
   function Base (Item : Block) return Unsigned_32 is
     (Unsigned_32 (Block'Enum_Rep (Item)) * BLOCK_WIDTH);

   --  The first operation's number in an interface numbered from 1.
   function First (Item : Block) return Unsigned_32 is (Base (Item) + 1);
end CCL.Binding_Blocks;
