------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Readiness_Publication;
with System_Publications;

package body CuBit.System_Facts is

   package Pages renames System_Publications;
   package RP renames Readiness_Publication;

   --  The reader's types and constants are the shared layout's.
   pragma Compile_Time_Error
     (SP.Maximum_Threads /= RP.Maximum_Threads or else
      SP.Thread_Slot'Pos (SP.Main_Thread_Slot) /= RP.Thread_Slot'Pos (RP.Main_Thread_Slot) or else
      SP.Published_Value'Enum_Rep (SP.Wall_Clock_Offset) /=
        Pages.Published_Value'Enum_Rep (Pages.Wall_Clock_Offset) or else
      SP.Published_Value'Enum_Rep (SP.Boot_Display_Native) /=
        Pages.Published_Value'Enum_Rep (Pages.Boot_Display_Native),
      "the system facts reader differs from System_Publications");

   Facts : Pages.Facts_Page
   with Import, Volatile, Address => System'To_Address (Pages.Facts_Address);
   Registry : Pages.Registry_Page
   with Import, Volatile, Address => System'To_Address (Pages.Registry_Address);
   Wall : Pages.Wall_Clock_Page
   with Import, Volatile, Address => System'To_Address (Pages.Wall_Clock_Address);
   Own : RP.Readiness_Page
   with Import, Volatile, Address => System'To_Address (RP.Page_Address);
   type Thread_Lines is array (SP.Thread_Slot) of RP.Thread_Line
   with Component_Size => RP.Slot_Bytes * 8;
   Lines : Thread_Lines
   with Import, Volatile, Address => System'To_Address (RP.Thread_Counts_Address);

   --  The calling thread's slot (Enter_Thread); the main thread's until
   --  then, which is the main thread's own.
   Own_Slot : SP.Thread_Slot := SP.Main_Thread_Slot with Thread_Local_Storage;

   function Facts_Published return Boolean is
     (Facts.Version = Pages.Layout_Version);

   function Processor_Count return Unsigned_64 is
     (if Facts_Published then Facts.Processor_Count else 0);

   function Arch_ELF_Machine return Unsigned_64 is
     (if Facts_Published then Facts.Arch_ELF_Machine else Pages.Arch_Unknown);

   function Architecture return SP.Architecture_Kind is
      Machine : constant Unsigned_64 := Arch_ELF_Machine;
   begin
      if Machine = Pages.Arch_X86_64 then
         return SP.X86_64;
      elsif Machine = Pages.Arch_AArch64 then
         return SP.AArch64;
      else
         return SP.Unknown;
      end if;
   end Architecture;

   function Memory_Bytes return Unsigned_64 is
     (if Facts_Published then Facts.Memory_Bytes else 0);

   function Framebuffer return SP.Framebuffer_Geometry is
     (if Facts_Published
      then (Width          => Facts.Framebuffer.Width,
            Height         => Facts.Framebuffer.Height,
            Pitch          => Facts.Framebuffer.Pitch,
            Bits_Per_Pixel => Facts.Framebuffer.Bits_Per_Pixel)
      else (others => 0));

   function Boot_Display_Native return Boolean is
     (Facts_Published and then Facts.Boot_Display_Native = 1);

   function Clock return SP.Clock_Diagnostic is
     (if Facts_Published
      then (Status       => Facts.Clock.Status,
            HPET_ID      => Facts.Clock.HPET_ID,
            Period_Fs    => Facts.Clock.Period_Fs,
            Timer_Offset => Facts.Clock.Timer_Offset,
            Timer_Before => Facts.Clock.Timer_Before,
            Timer_After  => Facts.Clock.Timer_After)
      else (others => 0));

   function Registered (Role : Unsigned_64) return Unsigned_64 is
     (if Role in Pages.Service_Role and then Registry.Version = Pages.Layout_Version
      then Registry.Identities (Role) else Pages.No_Identity);

   function Device_Memory_Denials return Unsigned_64 is
     (if Facts_Published then Facts.Device_Memory_Denials else 0);

   function Process_Kills return Unsigned_64 is
     (if Facts_Published then Facts.Process_Kills else 0);

   function Scanout_Overwrites return Unsigned_64 is
     (if Facts_Published then Facts.Scanout_Overwrites else 0);

   function User_Wait_Cycles return Unsigned_64 is
     (if Facts_Published then Facts.User_Wait_Cycles else 0);

   function Wall_Clock_Offset return Unsigned_64 is
     (if Wall.Version = Pages.Layout_Version then Wall.Offset_Ms else 0);

   function Free_Memory_Bytes return Unsigned_64 is
     (if Facts_Published then Facts.Free_Memory_Bytes else 0);

   function Own_Published return Boolean is
     (Own.Version = RP.Layout_Version);

   function Owned_Bytes return Unsigned_64 is
     (if Own_Published then Own.Owned_Bytes else 0);
   function Shared_Image_Bytes return Unsigned_64 is
     (if Own_Published then Own.Shared_Image_Bytes else 0);

   function Event_Drops return Unsigned_64 is
     (if Own_Published then Unsigned_64 (Own.Event_Drops) else 0);

   function Thread_System_Calls (Slot : SP.Thread_Slot) return Unsigned_64 is
     (if Own_Published then Lines (Slot).System_Calls else 0);

   function Thread_System_Calls return Unsigned_64 is
     (Thread_System_Calls (Own_Slot));

   procedure Enter_Thread (Slot : SP.Thread_Slot) is
   begin
      Own_Slot := Slot;
   end Enter_Thread;

   function Kernel_Version_Packed return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.Version_Packed else 0);

   function Kernel_ABI_Packed return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.ABI_Packed else 0);

   function Kernel_Swap_Generation return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.Swap_Generation else 0);

   function Kernel_Phys_Base return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.Phys_Base else 0);

   function Kernel_Package_ID_Word (Index : Natural) return Unsigned_64 is
     (if not Facts_Published then 0
      elsif Index = 0 then Facts.Kernel.Package_ID_0
      elsif Index = 1 then Facts.Kernel.Package_ID_1
      elsif Index = 2 then Facts.Kernel.Package_ID_2
      else 0);

   function Kernel_Commit_Word (Index : Natural) return Unsigned_64 is
     (if not Facts_Published then 0
      elsif Index = 0 then Facts.Kernel.Commit_0
      elsif Index = 1 then Facts.Kernel.Commit_1
      else 0);

   function Kernel_Source_Hash_Word (Index : Natural) return Unsigned_64 is
     (if not Facts_Published then 0
      elsif Index = 0 then Facts.Kernel.Source_Hash_0
      elsif Index = 1 then Facts.Kernel.Source_Hash_1
      elsif Index = 2 then Facts.Kernel.Source_Hash_2
      elsif Index = 3 then Facts.Kernel.Source_Hash_3
      else 0);

   function Kernel_Boot_Security_Flags return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.Boot_Security_Flags else 0);

   function IOMMU_Active return Boolean is
     ((Kernel_Boot_Security_Flags and 16#80#) /= 0);

   function Kernel_Trust_Anchor_Key_ID return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.Trust_Anchor_Key_ID else 0);

   function Kernel_TPM_PCR11_Updates return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.TPM_PCR11_Updates else 0);

   function Kernel_TPM_PCR11_Word (Index : Natural) return Unsigned_64 is
     (if not Facts_Published then 0
      elsif Index = 0 then Facts.Kernel.TPM_PCR11_0
      elsif Index = 1 then Facts.Kernel.TPM_PCR11_1
      elsif Index = 2 then Facts.Kernel.TPM_PCR11_2
      elsif Index = 3 then Facts.Kernel.TPM_PCR11_3
      else 0);

   function Kernel_Active_Min_SVN return Unsigned_64 is
     (if Facts_Published then Facts.Kernel.Active_Min_SVN else 0);

end CuBit.System_Facts;
