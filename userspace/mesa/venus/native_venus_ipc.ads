------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Elaboration-free Ada IPC client for Mesa Venus (vn_renderer_cubit.c)
--  talking to virtio-gpu.drv over CuBit capability IPC (0x0A40 .. 0x0A48).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Native_GPU_Calls;

package Native_Venus_IPC is

   function Get_Capset
     (Endpoint          : Native_GPU_Calls.C_Endpoint;
      Out_Buf           : System.Address;
      Max_Bytes         : Unsigned_32;
      Out_Size          : access Unsigned_32;
      Out_Max_Version   : access Unsigned_32;
      Out_Max_Timelines : access Unsigned_32) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_get_capset";

   function Ctx_Init
     (Endpoint          : Native_GPU_Calls.C_Endpoint;
      Capset_Id         : Unsigned_32;
      Out_Ctx_Id        : access Unsigned_32;
      Out_Max_Timelines : access Unsigned_32) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_ctx_init";

   function Open_Submit_Buf
     (Endpoint       : Native_GPU_Calls.C_Endpoint;
      Out_Ptr        : access Unsigned_64;
      Out_Bytes      : access Unsigned_64;
      Out_Mem_Handle : access Unsigned_64) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_open_submit_buf";

   function Close_Submit_Buf
     (Mem_Handle : Unsigned_64;
      Ptr        : Unsigned_64) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_close_submit_buf";

   function Create_Blob
     (Endpoint         : Native_GPU_Calls.C_Endpoint;
      Blob_Mem         : Unsigned_32;
      Blob_Flags       : Unsigned_32;
      Size             : Unsigned_64;
      Blob_Id          : Unsigned_64;
      Out_Res_Id       : access Unsigned_32;
      Out_Aligned_Size : access Unsigned_64) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_create_blob";

   function Map_Blob
     (Endpoint     : Native_GPU_Calls.C_Endpoint;
      Res_Id       : Unsigned_32;
      Aligned_Size : Unsigned_64;
      Out_Ptr      : access Unsigned_64;
      Out_Map_Info : access Unsigned_32) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_map_blob";

   function Destroy_Resource
     (Endpoint : Native_GPU_Calls.C_Endpoint;
      Res_Id   : Unsigned_32) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_destroy_resource";

   function Submit_3D
     (Endpoint      : Native_GPU_Calls.C_Endpoint;
      Cs_Size       : Unsigned_64;
      Ring_Idx      : Unsigned_32;
      Want_Fence    : Unsigned_32;
      Out_Fence     : access Unsigned_64;
      Out_Completed : access Unsigned_32) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_submit_3d";

   function Wait_Fence
     (Endpoint     : Native_GPU_Calls.C_Endpoint;
      Ring_Idx     : Unsigned_32;
      Fence_Id     : Unsigned_64;
      Timeout_Ms   : Unsigned_64;
      Out_Signaled : access Unsigned_32) return Unsigned_32
   with Export, Convention => C, External_Name => "cubit_venus_wait_fence";

end Native_Venus_IPC;
