------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Transport-only IPC protocol between guest-tools.svc and virtio-serial.drv.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Virtio_Serial_Protocol with Pure, SPARK_Mode => On is

   Op_Open_Port   : constant Unsigned_32 := 16#0430#;
   Op_Close_Port  : constant Unsigned_32 := 16#0431#;
   Op_Write_Port  : constant Unsigned_32 := 16#0432#;
   Op_Read_Port   : constant Unsigned_32 := 16#0433#;
   Op_Port_Status : constant Unsigned_32 := 16#0434#;

   --  devmgr discovery opcode: guest-tools.svc (System domain, badged with
   --  Devmgr_Guest_Tools_Tag) asks devmgr for virtio-serial.drv's endpoint.
   Op_Devmgr_Get_Virtio_Serial : constant Unsigned_32 := 16#043F#;
   Devmgr_Guest_Tools_Tag      : constant Unsigned_64 := 16#444D_4754_5352_0001#;
   Err_Unauthorized            : constant Unsigned_64 := 1;

   Reply_OK        : constant Unsigned_32 := 16#F000#;
   Reply_Err       : constant Unsigned_32 := 16#F001#;
   Reply_Not_Found : constant Unsigned_32 := 16#F00B#;
   Reply_IO_Error  : constant Unsigned_32 := 16#F006#;

   Max_Ports          : constant := 4;
   Max_Port_Name      : constant := 64;
   Max_Transfer_Bytes : constant := 16_384;
   Loan_Pages         : constant := 4;       --  16 KiB per IPC buffer

   type Port_ID is new Unsigned_32 range 0 .. Max_Ports - 1;

   --  Well-known VirtIO serial port names.
   VDAgent_Port_Name : constant String := "com.redhat.spice.0";
   QGA_Port_Name     : constant String := "org.qemu.guest_agent.0";

end CuBit.Virtio_Serial_Protocol;
