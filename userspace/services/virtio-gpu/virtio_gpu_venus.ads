------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  VirtIO-GPU Venus render-session controller, hostmem page allocator,
--  resource ledger, and VirtIO-GPU 3D/blob protocol constants for
--  virtio-gpu.drv.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Virtio_GPU_Venus is

   --  VirtIO-GPU feature bits (feature page 0).
   VIRTIO_GPU_F_VIRGL         : constant Unsigned_32 := 16#0001#;
   VIRTIO_GPU_F_EDID          : constant Unsigned_32 := 16#0002#;
   VIRTIO_GPU_F_RESOURCE_UUID : constant Unsigned_32 := 16#0004#;
   VIRTIO_GPU_F_RESOURCE_BLOB : constant Unsigned_32 := 16#0008#;
   VIRTIO_GPU_F_CONTEXT_INIT  : constant Unsigned_32 := 16#0010#;

   --  VirtIO-GPU ctrl header flags.
   VIRTIO_GPU_FLAG_FENCE         : constant Unsigned_32 := 1;
   VIRTIO_GPU_FLAG_INFO_RING_IDX : constant Unsigned_32 := 2;

   --  VirtIO-GPU 3D / blob control commands.
   CMD_RESOURCE_UNREF          : constant Unsigned_32 := 16#0102#;
   CMD_GET_CAPSET_INFO         : constant Unsigned_32 := 16#0108#;
   CMD_GET_CAPSET              : constant Unsigned_32 := 16#0109#;
   CMD_RESOURCE_CREATE_BLOB    : constant Unsigned_32 := 16#010C#;
   CMD_CTX_CREATE              : constant Unsigned_32 := 16#0200#;
   CMD_CTX_DESTROY             : constant Unsigned_32 := 16#0201#;
   CMD_CTX_ATTACH_RESOURCE     : constant Unsigned_32 := 16#0202#;
   CMD_CTX_DETACH_RESOURCE     : constant Unsigned_32 := 16#0203#;
   CMD_SUBMIT_3D               : constant Unsigned_32 := 16#0207#;
   CMD_RESOURCE_MAP_BLOB       : constant Unsigned_32 := 16#0208#;
   CMD_RESOURCE_UNMAP_BLOB     : constant Unsigned_32 := 16#0209#;

   --  VirtIO-GPU 3D / blob response codes.
   RESP_OK_NODATA       : constant Unsigned_32 := 16#1100#;
   RESP_OK_CAPSET_INFO  : constant Unsigned_32 := 16#1102#;
   RESP_OK_CAPSET       : constant Unsigned_32 := 16#1103#;
   RESP_OK_MAP_INFO     : constant Unsigned_32 := 16#1106#;

   --  VirtIO-GPU capset / blob constants.
   CAPSET_VENUS               : constant Unsigned_32 := 4;
   BLOB_MEM_GUEST             : constant Unsigned_32 := 1;
   BLOB_MEM_HOST3D            : constant Unsigned_32 := 2;
   BLOB_FLAG_USE_MAPPABLE     : constant Unsigned_32 := 1;
   BLOB_FLAG_USE_SHAREABLE    : constant Unsigned_32 := 2;
   BLOB_FLAG_USE_CROSS_DEVICE : constant Unsigned_32 := 4;

   --  devmgr render-control & Venus DMA query labels.
   Op_Device_Query       : constant Unsigned_32 := 16#0A20#;
   Op_Render_Control     : constant Unsigned_32 := 16#0A21#;
   Watch_Control_Label   : constant Unsigned_32 := 16#0A25#;
   Take_Control_Label    : constant Unsigned_32 := 16#0A26#;
   Answer_Control_Label  : constant Unsigned_32 := 16#0A27#;
   Op_Close_Own_Session  : constant Unsigned_32 := 16#0A2C#;
   Op_Poll_Retirement    : constant Unsigned_32 := 16#0A2D#;
   Op_Memory_Budget      : constant Unsigned_32 := 16#0A2E#;
   Op_Session_Status     : constant Unsigned_32 := 16#0A2F#;
   Op_Session_Accounting : constant Unsigned_32 := 16#0A30#;
   Op_Exclusive_Lease    : constant Unsigned_32 := 16#0A38#;

   --  Exclusive GPU Shielding lease sub-operations (0x0A38).
   Lease_Subop_Query   : constant Unsigned_64 := 0;
   Lease_Subop_Acquire : constant Unsigned_64 := 1;
   Lease_Subop_Release : constant Unsigned_64 := 2;

   type Exclusive_Lease_Token is new Unsigned_64;
   No_Lease_Token : constant Exclusive_Lease_Token := 0;

   --  CuBit Venus transport IPC opcodes (0x0A40 .. 0x0A48).
   Op_Venus_Get_Capset       : constant Unsigned_32 := 16#0A40#;
   Op_Venus_Ctx_Init         : constant Unsigned_32 := 16#0A41#;
   Op_Venus_Create_Blob      : constant Unsigned_32 := 16#0A42#;
   Op_Venus_Map_Blob         : constant Unsigned_32 := 16#0A43#;
   Op_Venus_Destroy_Resource : constant Unsigned_32 := 16#0A44#;
   Op_Venus_Open_Submit_Buf  : constant Unsigned_32 := 16#0A46#;
   Op_Venus_Submit_3D        : constant Unsigned_32 := 16#0A47#;
   Op_Venus_Wait_Fence       : constant Unsigned_32 := 16#0A48#;

   Devmgr_Venus_DMA_Query_Label : constant Unsigned_32 := 16#0B81#;

   --  devmgr render session tag range.
   Tag_Base : constant Unsigned_64 := 16#4750_1000#;
   Tag_Last : constant Unsigned_64 := 16#4750_1FFF#;

   Status_OK          : constant Unsigned_64 := 0;
   Status_Denied      : constant Unsigned_64 := 1;
   Status_Bad_Request : constant Unsigned_64 := 2;
   Status_Unavailable : constant Unsigned_64 := 3;
   Status_Bad_State   : constant Unsigned_64 := 4;
   Status_Busy        : constant Unsigned_64 := 5;

   Ctrl_Reserve  : constant Unsigned_64 := 0;
   Ctrl_Activate : constant Unsigned_64 := 1;
   Ctrl_Abort    : constant Unsigned_64 := 2;

   Page_Bytes         : constant Unsigned_64 := 4_096;
   Max_Sessions       : constant := 8;
   Max_Resources      : constant := 256;
   Max_Timelines      : constant := 64;
   Submit_Buf_Bytes   : constant Unsigned_64 := 65_536;
   Max_Hostmem_Pages  : constant := 65_536;  --  256 MiB
   Max_Capset_Bytes   : constant := 512;

   subtype Session_Slot  is Positive range 1 .. Max_Sessions;
   subtype Resource_Slot is Positive range 1 .. Max_Resources;
   subtype Timeline_Idx  is Natural  range 0 .. Max_Timelines - 1;

   type Words is array (0 .. 3) of Unsigned_64;
   type Capset_Buffer is array (0 .. Max_Capset_Bytes - 1) of Unsigned_8;
   type Fence_Table is array (Timeline_Idx) of Unsigned_64;

   type Session_Phase is (Slot_Free, Slot_Reserved, Slot_Active, Slot_Retired);

   type Session_Record is record
      Phase          : Session_Phase := Slot_Free;
      Identity       : Unsigned_64 := 0;
      Tag            : Unsigned_64 := 0;
      Ctx_Id         : Unsigned_32 := 0;
      Ctx_Created    : Boolean := False;
      Charged_Bytes  : Unsigned_64 := 0;
      Completed      : Fence_Table := [others => 0];
   end record;

   type Resource_Record is record
      In_Use         : Boolean := False;
      Res_Id         : Unsigned_32 := 0;
      Owner_Session  : Natural := 0;
      Ctx_Id         : Unsigned_32 := 0;
      Blob_Flags     : Unsigned_32 := 0;
      Aligned_Bytes  : Unsigned_64 := 0;
      Hostmem_Mapped : Boolean := False;
      Hostmem_Page   : Natural := 0;
      Hostmem_Pages  : Natural := 0;
      Map_Info       : Unsigned_32 := 0;
   end record;

   type Page_Bitmap is array (0 .. Max_Hostmem_Pages / 8 - 1) of Unsigned_8;

   type Session_Array  is array (Session_Slot) of Session_Record;
   type Resource_Array is array (Resource_Slot) of Resource_Record;

   type State is record
      Ready              : Boolean := False;
      Hostmem_Phys       : Unsigned_64 := 0;
      Hostmem_Bytes      : Unsigned_64 := 0;
      Hostmem_Page_Limit : Natural := 0;
      Hostmem_Used_Pages : Natural := 0;
      Hostmem_Bits       : Page_Bitmap := [others => 0];
      Capset_Max_Version : Unsigned_32 := 0;
      Capset_Size        : Unsigned_32 := 0;
      Capset_Data        : Capset_Buffer := [others => 0];
      Next_Tag           : Unsigned_64 := Tag_Base + 1;
      Next_Res_Id        : Unsigned_32 := 1_000;
      Next_Ctx_Id        : Unsigned_32 := 1;
      Exclusive_Owner    : Natural := 0;
      Exclusive_Token    : Exclusive_Lease_Token := No_Lease_Token;
      Sessions           : Session_Array;
      Resources          : Resource_Array;
   end record;

   procedure Init
     (S             : out State;
      Hostmem_Phys  : Unsigned_64;
      Hostmem_Bytes : Unsigned_64);

   function Find_Active_Session (S : State; Tag : Unsigned_64) return Natural;
   function Find_Any_Session    (S : State; Tag : Unsigned_64) return Natural;

   --  Handle devmgr Reserve / Activate / Abort control request.
   --  When Abort closes a live session, Aborted_Session receives its slot (>0)
   --  so the caller can tear down VirtIO resources and context.
   procedure Handle_Control
     (S               : in out State;
      Request         : Words;
      Response        : out Words;
      Aborted_Session : out Natural);

   function Handle_Device_Query
     (S           : State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words;

   --  Hostmem contiguous page allocator.
   procedure Alloc_Hostmem
     (S          : in out State;
      Pages      : Natural;
      OK         : out Boolean;
      First_Page : out Natural);

   procedure Free_Hostmem
     (S          : in out State;
      First_Page : Natural;
      Pages      : Natural);

   --  Resource table helpers.
   procedure Alloc_Resource
     (S             : in out State;
      Session       : Session_Slot;
      Ctx_Id        : Unsigned_32;
      Blob_Flags    : Unsigned_32;
      Aligned_Bytes : Unsigned_64;
      OK            : out Boolean;
      Slot          : out Natural;
      Res_Id        : out Unsigned_32);

   function Find_Resource
     (S       : State;
      Session : Session_Slot;
      Res_Id  : Unsigned_32) return Natural;

   --  Exclusive GPU shielding helpers (0x0A38).
   procedure Release_Exclusive_If_Owner
     (S       : in out State;
      Session : Session_Slot);

   function Other_Active_Sessions
     (S       : State;
      Session : Session_Slot) return Natural;

   procedure Grant_Exclusive_Lease
     (S       : in out State;
      Session : Session_Slot;
      Token   : out Exclusive_Lease_Token);

end Virtio_GPU_Venus;
