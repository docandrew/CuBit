-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- The kernel log ring mapped into the log service (kernel_log_mapping.ads).
-------------------------------------------------------------------------------
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with BuddyAllocator;
with Kernel_Log;
with Kernel_Log_Publication;
with Util;

package body Kernel_Log_Mapping with
    SPARK_Mode => Off
is
    package KLP renames Kernel_Log_Publication;

    Header_Frame_Phys  : Virtmem.PhysAddress := 0;
    Records_Base_Phys  : Virtmem.PhysAddress := 0;

    Records_Order : constant BuddyAllocator.Order :=
      BuddyAllocator.getOrder (Storage_Count (KLP.Record_Pages * KLP.Page_Bytes));

    procedure Setup is
        Header_Phys  : Virtmem.PhysAddress := 0;
        Records_Virt : System.Address := System.Null_Address;
        Ignore       : System.Address;
        pragma Unreferenced (Ignore);
    begin
        BuddyAllocator.allocFrame (Header_Phys);
        BuddyAllocator.alloc (Records_Order, Records_Virt);
        if Header_Phys = 0 or else Records_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
            raise Program_Error with "Kernel_Log_Mapping: failed to allocate ring frames";
        end if;
        Ignore := Util.memset (Virtmem.P2Va (Header_Phys), 0, KLP.Page_Bytes);
        Ignore := Util.memset (Records_Virt, 0, KLP.Record_Pages * KLP.Page_Bytes);
        Header_Frame_Phys := Header_Phys;
        Records_Base_Phys := Virtmem.V2P (Records_Virt);
        Kernel_Log.Install_Storage
          (Header_Address_In  => Virtmem.P2Va (Header_Frame_Phys),
           Records_Address_In => Records_Virt,
           Copy_Early         => True);
    end Setup;

    procedure Adopt (Header_Phys, Records_Phys : Virtmem.PhysAddress) is
    begin
        Header_Frame_Phys := Header_Phys;
        Records_Base_Phys := Records_Phys;
        Kernel_Log.Install_Storage
          (Header_Address_In  => Virtmem.P2Va (Header_Frame_Phys),
           Records_Address_In => Virtmem.P2Va (Records_Base_Phys),
           Copy_Early         => False);
    end Adopt;

    function Header_Physical return Virtmem.PhysAddress is (Header_Frame_Phys);
    function Records_Physical return Virtmem.PhysAddress is (Records_Base_Phys);

    procedure Map_Into (Reader : Process.ProcessID; Mapped : out Boolean) is
        procedure mapPage is new Virtmem.mapPage (BuddyAllocator.allocFrame);
    begin
        if Header_Frame_Phys = 0 or else Records_Base_Phys = 0 then
            Mapped := False;
            return;
        end if;
        Mapped := True;
        Process.lockAddressSpace (Reader);
        for Page in Integer_Address range 0 .. KLP.Area_Pages - 1 loop
            declare
                Frame : constant Virtmem.PhysAddress :=
                  (if Page = 0 then Header_Frame_Phys
                   else Records_Base_Phys + (Page - 1) * KLP.Page_Bytes);
                Where : constant Virtmem.VirtAddress := KLP.Page_Address + Page * KLP.Page_Bytes;
                Done : Boolean;
            begin
                -- Registered again: the page is already there.
                if Virtmem.tableWalk (Where, Process.addrtab (Reader)) /= Frame then
                    mapPage (Frame, Where, Virtmem.PG_USERDATARO,
                             Process.addrtab (Reader), Done);
                    if not Done then
                        Mapped := False;
                        exit;
                    end if;
                end if;
            end;
        end loop;
        Process.unlockAddressSpace (Reader);
    end Map_Into;
end Kernel_Log_Mapping;
