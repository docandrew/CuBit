------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Typed IPC wire contract between procmgr.svc, on-demand component providers,
--  desktop.svc, tasks.app, settings.app, and client apps for interface-bound
--  on-demand activation and Headless <-> GUI promotion (COMP-001.2 / COMP-001.3).
--
--  @description
--  Opcode block 16#0130# .. 16#0139# (unused by any existing procmgr or app
--  protocol):
--    * OP_INTERFACE_READY        (16#0130#): provider -> procmgr readiness
--    * OP_INTERFACE_QUERY        (16#0131#): tasks/settings/tests -> procmgr
--    * OP_INTERFACE_PROMOTE_GUI  (16#0132#): desktop -> procmgr warm promotion
--    * OP_INTERFACE_DEMOTE_GUI   (16#0133#): provider -> procmgr window closed
--    * OP_INTERFACE_FORCE_REAP   (16#0134#): admin/tasks -> procmgr reap slot
--    * OP_INTERFACE_SET_DEFAULT  (16#0135#): admin/settings -> procmgr default
--    * OP_INTERFACE_BIND         (16#0136#): client -> procmgr on-demand bind
--    * OP_INTERFACE_SCAN_CATALOG (16#0137#): refresh/scan ELF interface catalog
--    * OP_ATTACH_UI              (16#0138#): desktop -> headless provider
--    * OP_DETACH_UI              (16#0139#): desktop -> provider UI detach
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Interface_Activation with Pure, SPARK_Mode is

   --  procmgr interface activation opcodes.
   OP_INTERFACE_READY        : constant Unsigned_32 := 16#0130#;
   OP_INTERFACE_QUERY        : constant Unsigned_32 := 16#0131#;
   OP_INTERFACE_PROMOTE_GUI  : constant Unsigned_32 := 16#0132#;
   OP_INTERFACE_DEMOTE_GUI   : constant Unsigned_32 := 16#0133#;
   OP_INTERFACE_FORCE_REAP   : constant Unsigned_32 := 16#0134#;
   OP_INTERFACE_SET_DEFAULT  : constant Unsigned_32 := 16#0135#;
   OP_INTERFACE_BIND         : constant Unsigned_32 := 16#0136#;
   OP_INTERFACE_SCAN_CATALOG : constant Unsigned_32 := 16#0137#;

   --  Provider mailbox opcodes for Headless <-> GUI promotion (COMP-001.3).
   OP_ATTACH_UI              : constant Unsigned_32 := 16#0138#;
   OP_DETACH_UI              : constant Unsigned_32 := 16#0139#;

   --  Read_Only_Feed weather forecast RPC (0 caller input params -> 0-bit exfil).
   Weather_Forecast_Contract : constant String := "com.cubit-os.weather.forecast@1";
   OP_WEATHER_GET_FORECAST   : constant Unsigned_32 := 16#0240#;

   --  OP_INTERFACE_QUERY sub-kinds (words (0)).
   Query_Pool_Summary    : constant Unsigned_64 := 0;
   Query_Slot_Detail     : constant Unsigned_64 := 1;
   Query_Catalog_Summary : constant Unsigned_64 := 2;

   --  OP_INTERFACE_BIND flags (words (1)).
   Bind_Flag_Wait_Ready  : constant Unsigned_64 := 1;

   --  Typed activation status codes (returned in words (0) on REPLY_ERR, or
   --  status words on REPLY_OK).
   type Activation_Status is
     (Status_OK,
      Status_Not_Available,
      Status_Ambiguous_Provider,
      Status_Denied_Offline_Zone,
      Status_Denied_Authority_Amplification,
      Status_Refused_Depth_Limit,
      Status_Refused_Domain_Cap,
      Status_Refused_RAM_Budget,
      Status_Refused_Max_Clients,
      Status_Refused_Slot_Full,
      Status_Spawn_Failed,
      Status_Timed_Out,
      Status_Provider_Exited,
      Status_Retry_Evicting,
      Status_Malformed_Request,
      Status_Not_Found,
      Status_Denied);

   for Activation_Status use
     (Status_OK                             => 0,
      Status_Not_Available                  => 1,
      Status_Ambiguous_Provider             => 2,
      Status_Denied_Offline_Zone            => 3,
      Status_Denied_Authority_Amplification => 4,
      Status_Refused_Depth_Limit            => 5,
      Status_Refused_Domain_Cap             => 6,
      Status_Refused_RAM_Budget             => 7,
      Status_Refused_Max_Clients            => 8,
      Status_Refused_Slot_Full              => 9,
      Status_Spawn_Failed                   => 10,
      Status_Timed_Out                      => 11,
      Status_Provider_Exited                => 12,
      Status_Retry_Evicting                 => 13,
      Status_Malformed_Request              => 14,
      Status_Not_Found                      => 15,
      Status_Denied                         => 16);

   --  Pack/unpack slot metadata into a single 64-bit IPC word for
   --  Query_Slot_Detail replies (tasks.app / observer tests):
   --    bits  0..7 : State (0..5)
   --    bits  8..15: Activation kind (0..2)
   --    bits 16..23: Purity class (0..3)
   --    bits 24..31: Num_Clients (0..64)
   --    bits 32..47: RAM_Ceiling_MB (0..4096)
   --    bits 48..55: Max_Clients (0..64)
   --    bits 56..63: Flags (bit 0 = Strip_Network)
   function Pack_Slot_Meta
     (State_Code     : Unsigned_8;
      Activation_Val : Unsigned_8;
      Purity_Val     : Unsigned_8;
      Num_Clients    : Unsigned_8;
      RAM_Ceiling_MB : Unsigned_16;
      Max_Clients    : Unsigned_8;
      Strip_Network  : Boolean) return Unsigned_64
   is
     (Unsigned_64 (State_Code)
      or Shift_Left (Unsigned_64 (Activation_Val), 8)
      or Shift_Left (Unsigned_64 (Purity_Val), 16)
      or Shift_Left (Unsigned_64 (Num_Clients), 24)
      or Shift_Left (Unsigned_64 (RAM_Ceiling_MB), 32)
      or Shift_Left (Unsigned_64 (Max_Clients), 48)
      or Shift_Left (Unsigned_64 (if Strip_Network then 1 else 0), 56));

   function Unpack_Slot_State (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Word and 16#FF#));

   function Unpack_Slot_Activation (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 8) and 16#FF#));

   function Unpack_Slot_Purity (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 16) and 16#FF#));

   function Unpack_Slot_Clients (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 24) and 16#FF#));

   function Unpack_Slot_RAM_MB (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Shift_Right (Word, 32) and 16#FFFF#));

   function Unpack_Slot_Max_Clients (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 48) and 16#FF#));

   function Unpack_Slot_Strip_Network (Word : Unsigned_64) return Boolean is
     ((Shift_Right (Word, 56) and 1) /= 0);

end CuBit.Interface_Activation;
