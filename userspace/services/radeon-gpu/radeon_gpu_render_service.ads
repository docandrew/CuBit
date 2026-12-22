------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK 3D render-session controller, Buffer Object (BO) ledger,
--  48-bit GPUVM binding tracker, VRAM BO heap allocator, and CuBit 0x0A20..0x0A30
--  protocol responder for radeon-gpu.drv (Phase 3/4: RADEON-001.6, RADEON-001.7).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_Flip_Queue;

package Radeon_GPU_Render_Service with SPARK_Mode, Pure is
   package FQ renames Radeon_GPU_Flip_Queue;

   ---------------------------------------------------------------------------
   --  CuBit vendor-neutral render IPC labels (matches native_gpu_* & devmgr)
   ---------------------------------------------------------------------------
   Op_Device_Query       : constant Unsigned_32 := 16#0A20#;
   Op_Render_Control     : constant Unsigned_32 := 16#0A21#;
   Op_Buffer_Request     : constant Unsigned_32 := 16#0A22#;
   Op_Buffer_Map         : constant Unsigned_32 := 16#0A23#;
   Op_Bind_Offline       : constant Unsigned_32 := 16#0A24#;
   Op_Prepare_Context    : constant Unsigned_32 := 16#0A25#;
   Op_Register_Context   : constant Unsigned_32 := 16#0A26#;
   Op_Sync_Submit        : constant Unsigned_32 := 16#0A27#;
   Op_Bind_Live_Update   : constant Unsigned_32 := 16#0A28#;
   Op_Close_Own_Session  : constant Unsigned_32 := 16#0A2C#;
   Op_Poll_Retirement    : constant Unsigned_32 := 16#0A2D#;
   Op_Memory_Budget      : constant Unsigned_32 := 16#0A2E#;
   Op_Session_Status     : constant Unsigned_32 := 16#0A2F#;
   Op_Session_Accounting : constant Unsigned_32 := 16#0A30#;
   --  0x0A31 is CuBit.GPU_Queues.OP_GPU_WAKE and 0x0A32 is OP_GPU_BOOST;
   --  keep Op_Import_Scanout disjoint at 0x0A33 and cross-session zero-copy
   --  Vulkan client surface sharing at 0x0A34..0x0A36.
   Op_Import_Scanout     : constant Unsigned_32 := 16#0A33#;
   Op_Export_Surface     : constant Unsigned_32 := 16#0A34#;
   Op_Import_Surface     : constant Unsigned_32 := 16#0A35#;
   Op_Release_Export     : constant Unsigned_32 := 16#0A36#;
   Op_Exclusive_Lease    : constant Unsigned_32 := 16#0A38#;

   --  Exclusive GPU Shielding lease sub-operations (0x0A38).
   Lease_Subop_Query   : constant Unsigned_64 := 0;
   Lease_Subop_Acquire : constant Unsigned_64 := 1;
   Lease_Subop_Release : constant Unsigned_64 := 2;

   --  devmgr inverted-pull render control labels (matching Intel_GPU_Render_Control).
   Watch_Control_Label   : constant Unsigned_32 := 16#0A25#;
   Take_Control_Label    : constant Unsigned_32 := 16#0A26#;
   Answer_Control_Label  : constant Unsigned_32 := 16#0A27#;

   --  Session tag range stamped by devmgr onto badged render endpoints.
   Tag_Base : constant Unsigned_64 := 16#4750_1000#;
   Tag_Last : constant Unsigned_64 := 16#4750_1FFF#;

   --  Protocol status codes.
   Status_OK                 : constant Unsigned_64 := 0;
   Status_Denied             : constant Unsigned_64 := 1;
   Status_Bad_Request        : constant Unsigned_64 := 2;
   Status_Unavailable        : constant Unsigned_64 := 3;
   Status_Bad_State          : constant Unsigned_64 := 4;
   Status_Retirement_Pending : constant Unsigned_64 := 4;
   Status_Update_Capacity    : constant Unsigned_64 := 5;

   --  Render control operations (Op_Render_Control word 3).
   Ctrl_Reserve  : constant Unsigned_64 := 0;
   Ctrl_Activate : constant Unsigned_64 := 1;
   Ctrl_Abort    : constant Unsigned_64 := 2;

   --  Limits.
   Max_Sessions         : constant := 8;
   Max_BOs              : constant := 2_048;
   Max_Bindings         : constant := 4_096;
   Max_Maps             : constant := 2_048;
   Max_Exports          : constant := 64;
   Page_Bytes           : constant Unsigned_64 := 4_096;
   Max_BO_Bytes         : constant Unsigned_64 := 64 * 1_024 * 1_024;  -- 64 MiB (supports 4K swapchain BOs)
   Session_Memory_Limit : constant Unsigned_64 := 512 * 1_024 * 1_024; -- 512 MiB/session (fits 4K Vulkan compositor)
   Total_Memory_Budget  : constant Unsigned_64 := 512 * 1_024 * 1_024; -- 512 MiB coherent sysmem arena
   VA_48_Limit          : constant Unsigned_64 := 2 ** 48;

   --  Fallback VRAM BO heap: 95 MiB split into 1,520 x 64 KiB chunks.
   VRAM_Chunk_Bytes : constant Unsigned_64 := 65_536;
   VRAM_Chunk_Count : constant := 1_504;
   subtype VRAM_Chunk_Index is Natural range 0 .. VRAM_Chunk_Count - 1;

   subtype Session_Slot is Positive range 1 .. Max_Sessions;
   subtype BO_Slot      is Positive range 1 .. Max_BOs;
   subtype Bind_Slot    is Positive range 1 .. Max_Bindings;
   subtype Map_Slot     is Positive range 1 .. Max_Maps;
   subtype Export_Slot  is Positive range 1 .. Max_Exports;

   Surface_Tiling_Linear      : constant Unsigned_8 := 0;
   Surface_Tiling_64KB_R_X    : constant Unsigned_8 := 1;
   Surface_Tiling_64KB_R_X_DCC : constant Unsigned_8 := 2;

   type Words is array (0 .. 3) of Unsigned_64;

   type Session_Phase is (Slot_Free, Slot_Reserved, Slot_Active, Slot_Retired);

   type Session_Record is record
      Phase              : Session_Phase := Slot_Free;
      Identity           : Unsigned_64   := 0; -- captured generation32/PID32
      Tag                : Unsigned_64   := 0;
      Charged_Bytes      : Unsigned_64   := 0;
      VM_Generation      : Unsigned_32   := 0;
      Context_Prepared   : Boolean       := False;
      Context_Registered : Boolean       := False;
      PT_Root_Page       : Natural       := 0;
      Has_PT_Root        : Boolean       := False;
      Active_Jobs        : Natural       := 0;
      Live_Maps          : Natural       := 0;
   end record;

   type BO_Record is record
      In_Use          : Boolean     := False;
      Handle          : Unsigned_32 := 0;
      Owner_Tag       : Unsigned_64 := 0;
      Bytes           : Unsigned_64 := 0;
      VRAM_Allocated  : Boolean     := False;
      VRAM_First      : Natural range 0 .. VRAM_Chunk_Count := 0;
      VRAM_Chunks     : Natural range 0 .. VRAM_Chunk_Count := 0;
      VRAM_Offset     : Unsigned_64 := 0; -- byte offset inside BAR0 VRAM
      Scanout_Slot    : Natural range 0 .. 3 := 0; -- 1..3 when backed by DCN VRAM flip slot 0..2
      Exported_Slot   : Natural range 0 .. Max_Exports := 0; -- 1..Max_Exports when exported
      Imported_Slot   : Natural range 0 .. Max_Exports := 0; -- 1..Max_Exports when imported alias
      Map_Count       : Natural     := 0;
   end record;

   --  Cross-session zero-copy Vulkan client surface export entry.
   --  Authenticated by an unforgeable 128-bit capability token (Token_Lo/Hi);
   --  backing pages stay pinned until Exporter_Alive = False and Active_Imports = 0.
   type Export_Record is record
      In_Use          : Boolean     := False;
      Export_ID       : Unsigned_32 := 0;
      Owner_Tag       : Unsigned_64 := 0;
      Source_BO_Handle : Unsigned_32 := 0;
      Token_Lo        : Unsigned_64 := 0;
      Token_Hi        : Unsigned_64 := 0;
      Bytes           : Unsigned_64 := 0;
      Width           : Unsigned_16 := 0;
      Height          : Unsigned_16 := 0;
      Pitch_Bytes     : Unsigned_32 := 0;
      Format_Code     : Unsigned_16 := 0;
      Tiling          : Unsigned_8  := Surface_Tiling_Linear;
      Signal_Fence    : Unsigned_64 := 0;
      VRAM_Backed     : Boolean     := False;
      VRAM_First      : Natural range 0 .. VRAM_Chunk_Count := 0;
      VRAM_Chunks     : Natural range 0 .. VRAM_Chunk_Count := 0;
      VRAM_Offset     : Unsigned_64 := 0;
      Sysmem_Start    : Natural     := 0;
      Sysmem_Pages    : Natural     := 0;
      Active_Imports  : Natural     := 0;
      Exporter_Alive  : Boolean     := False;
   end record;

   type Binding_Record is record
      In_Use    : Boolean     := False;
      Owner_Tag : Unsigned_64 := 0;
      BO_Handle : Unsigned_32 := 0;
      GPU_VA    : Unsigned_64 := 0;
      BO_Offset : Unsigned_64 := 0;
      Bytes     : Unsigned_64 := 0;
   end record;

   type Map_Record is record
      In_Use    : Boolean     := False;
      Token     : Unsigned_32 := 0;
      Owner_Tag : Unsigned_64 := 0;
      BO_Handle : Unsigned_32 := 0;
      Writable  : Boolean     := False;
   end record;

   type Session_Table   is array (Session_Slot) of Session_Record;
   type BO_Table        is array (BO_Slot) of BO_Record;
   type Binding_Table   is array (Bind_Slot) of Binding_Record;
   type Map_Table       is array (Map_Slot) of Map_Record;
   type Export_Table    is array (Export_Slot) of Export_Record;
   type VRAM_Chunk_Used is array (VRAM_Chunk_Index) of Boolean;

   type Device_Info is record
      Vendor_ID   : Unsigned_16 := 16#1002#;
      Device_ID   : Unsigned_16 := 16#13C0#;
      Revision    : Unsigned_8  := 16#C9#;
      SE_SA_Mask  : Unsigned_64 := 16#0001_0001#; -- 1 SE, 1 SA
      CU_Mask     : Unsigned_64 := 16#0000_0003#; -- 2 active CUs (128 SPs)
      Timestamp_Hz : Unsigned_64 := 100_000_000;  -- 100 MHz AMD GPU ref clock
      Ready       : Boolean     := False;
   end record;

   type Service_State is record
      Info              : Device_Info;
      Sessions          : Session_Table   := [others => <>];
      BOs               : BO_Table        := [others => <>];
      Bindings          : Binding_Table   := [others => <>];
      Maps              : Map_Table       := [others => <>];
      Exports           : Export_Table    := [others => <>];
      VRAM_Used         : VRAM_Chunk_Used := [others => False];
      Next_Tag          : Unsigned_64     := Tag_Base + 1;
      Next_BO_Handle    : Unsigned_32     := 1;
      Next_Map_Token    : Unsigned_32     := 1;
      Next_Export_ID    : Unsigned_32     := 1;
      Total_Charged     : Unsigned_64     := 0;
      BO_Count          : Natural range 0 .. Max_BOs := 0;
      Active_Sessions   : Natural range 0 .. Max_Sessions := 0;
   end record;

   procedure Init
     (S         : out Service_State;
      Device_ID : Unsigned_16;
      Revision  : Unsigned_8;
      Ready     : Boolean)
     with Post => S.Info.Vendor_ID = 16#1002# and then S.Info.Device_ID = Device_ID;

   --  Look up active session slot for a kernel-stamped endpoint tag (0 = none).
   function Find_Active_Session (S : Service_State; Tag : Unsigned_64) return Natural
     with Post => Find_Active_Session'Result in 0 .. Max_Sessions
                  and then (if Find_Active_Session'Result /= 0 then
                              S.Sessions (Find_Active_Session'Result).Phase = Slot_Active
                              and then S.Sessions (Find_Active_Session'Result).Tag = Tag);

   --  Handle devmgr Reserve / Activate / Abort control command (Op_Render_Control).
   procedure Handle_Control
     (S        : in out Service_State;
      Request  : Words;
      Response : out Words)
     with Post => Response (1) = 1 and then Response (3) = 0;

   --  Handle read-only 0x0A20 Device Query on an authorized session.
   function Handle_Device_Query
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words
     with Post => Handle_Device_Query'Result (1) = 1;

   --  Handle 0x0A2E Memory Budget v2 snapshot.
   function Handle_Budget
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words;

   --  Handle 0x0A30 per-session memory accounting.
   function Handle_Accounting
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words;

   --  Handle 0x0A2F Session Status & 0x0A2D Poll Retirement & 0x0A2C Close Own.
   function Handle_Session_Status
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words;

   function Handle_Poll_Retirement
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words;

   procedure Handle_Close_Own
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words;
      Response    : out Words);

   --  BO creation & close (0x0A22). Allocates a contiguous VRAM heap slice when
   --  Use_Sysmem is False (fallback); skips BAR0 VRAM when backed by coherent
   --  zero-copy sysmem slabs.
   procedure Create_BO
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Bytes       : Unsigned_64;
      Slot_Idx    : out Natural;
      Handle      : out Unsigned_32;
      Status      : out Unsigned_64;
      Use_Sysmem  : Boolean := False)
     with Post => Slot_Idx in 0 .. Max_BOs
                  and then (if Status = Status_OK then
                              Slot_Idx in BO_Slot and then Handle /= 0
                              and then S.BOs (Slot_Idx).In_Use);

   --  Import a pre-reserved DCN VRAM scanout flip slot (0..2) into an
   --  authorized compositor render session for zero-copy Vulkan scanout
   --  (0x0A33). Uses no VRAM heap chunks and does not charge the sysmem budget.
   procedure Create_Scanout_BO
     (S             : in out Service_State;
      Session_Tag   : Unsigned_64;
      Scanout_Index : FQ.Buffer_Index;
      Bytes         : Unsigned_64;
      Slot_Idx      : out Natural;
      Handle        : out Unsigned_32;
      Status        : out Unsigned_64)
     with Post => Slot_Idx in 0 .. Max_BOs
                  and then (if Status = Status_OK then
                              Slot_Idx in BO_Slot and then Handle /= 0
                              and then S.BOs (Slot_Idx).In_Use
                              and then S.BOs (Slot_Idx).VRAM_Allocated
                              and then S.BOs (Slot_Idx).Scanout_Slot = Natural (Scanout_Index) + 1);

   procedure Close_BO
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Handle      : Unsigned_32;
      Slot_Idx    : out Natural;
      Status      : out Unsigned_64)
     with Post => Slot_Idx in 0 .. Max_BOs;

   --  CPU Map registration & retirement (0x0A23).
   procedure Register_Map
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Handle      : Unsigned_32;
      Offset      : Unsigned_64;
      Bytes       : Unsigned_64;
      Writable    : Boolean;
      BO_Idx      : out Natural;
      Map_Token   : out Unsigned_32;
      Status      : out Unsigned_64)
     with Post => BO_Idx in 0 .. Max_BOs;

   procedure Retire_Map
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Map_Token   : Unsigned_32;
      Status      : out Unsigned_64);

   --  GPUVM 48-bit VA bind/unbind (both offline 0x0A24 and live update 0x0A28).
   procedure Bind_Or_Unbind_VA
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Handle      : Unsigned_32;
      GPU_VA      : Unsigned_64;
      BO_Offset   : Unsigned_64;
      Bytes       : Unsigned_64;
      Remove      : Boolean;
      Live_Update : Boolean;
      Prev_Gen    : Unsigned_32;
      New_Gen     : out Unsigned_32;
      BO_Idx      : out Natural;
      Status      : out Unsigned_64)
     with Post => BO_Idx in 0 .. Max_BOs;

   --  Context Prepare (0x0A25) & Register (0x0A26).
   procedure Transition_Context
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Register    : Boolean;
      Status      : out Unsigned_64);

   --  Resolve a submitted batch GPU VA inside an active session back to its BO slot
   --  and byte offset within the BO (0 if not bound / out of bounds).
   procedure Lookup_Bound_Batch
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      GPU_VA      : Unsigned_64;
      Bytes       : Unsigned_64;
      BO_Idx      : out Natural;
      Offset_In_BO : out Unsigned_64)
     with Post => BO_Idx in 0 .. Max_BOs;

   ---------------------------------------------------------------------------
   --  Cross-Session Zero-Copy Vulkan Client Surface Export / Import (0x0A34..0x0A36)
   ---------------------------------------------------------------------------
   function Pack_Surface_Geometry
     (Width, Height : Unsigned_16;
      Pitch_Bytes   : Unsigned_32) return Unsigned_64 is
     (Unsigned_64 (Width)
      or Shift_Left (Unsigned_64 (Height), 16)
      or Shift_Left (Unsigned_64 (Pitch_Bytes), 32));

   function Pack_Surface_Meta
     (Format_Code : Unsigned_16;
      Tiling      : Unsigned_8;
      Reserved    : Unsigned_8 := 0) return Unsigned_64 is
     (Unsigned_64 (Format_Code)
      or Shift_Left (Unsigned_64 (Tiling), 16)
      or Shift_Left (Unsigned_64 (Reserved), 24));

   --  Export an owned BO from an active client render session for zero-copy
   --  GPU sampling by desktop.svc. Caller supplies a freshly minted 128-bit
   --  unforgeable token (Token_Lo, Token_Hi) and the BO's backing coordinates.
   procedure Export_Surface
     (S            : in out Service_State;
      Session_Tag  : Unsigned_64;
      BO_Handle    : Unsigned_32;
      Width        : Unsigned_16;
      Height       : Unsigned_16;
      Pitch_Bytes  : Unsigned_32;
      Format_Code  : Unsigned_16;
      Tiling       : Unsigned_8;
      Signal_Fence : Unsigned_64;
      Token_Lo     : Unsigned_64;
      Token_Hi     : Unsigned_64;
      Sysmem_Start : Natural;
      Sysmem_Pages : Natural;
      Exp_Slot     : out Natural;
      Export_ID    : out Unsigned_32;
      Status       : out Unsigned_64)
     with Post => Exp_Slot in 0 .. Max_Exports
                  and then (if Status = Status_OK then
                              Exp_Slot in Export_Slot and then Export_ID /= 0
                              and then S.Exports (Exp_Slot).In_Use
                              and then S.Exports (Exp_Slot).Exporter_Alive);

   --  Import an exported client surface into an authorized compositor session
   --  after verifying the 128-bit capability token (Token_Lo, Token_Hi).
   --  Creates a read-only aliased BO referencing the same backing pages with
   --  zero extra allocation and increments Active_Imports on the export entry.
   procedure Import_Surface
     (S            : in out Service_State;
      Session_Tag  : Unsigned_64;
      Export_ID    : Unsigned_32;
      Token_Lo     : Unsigned_64;
      Token_Hi     : Unsigned_64;
      BO_Idx       : out Natural;
      Exp_Slot     : out Natural;
      Handle       : out Unsigned_32;
      Bytes        : out Unsigned_64;
      Status       : out Unsigned_64)
     with Post => BO_Idx in 0 .. Max_BOs
                  and then Exp_Slot in 0 .. Max_Exports
                  and then (if Status = Status_OK then
                              BO_Idx in BO_Slot and then Exp_Slot in Export_Slot
                              and then Handle /= 0 and then S.BOs (BO_Idx).In_Use
                              and then S.BOs (BO_Idx).Imported_Slot = Exp_Slot
                              and then S.Exports (Exp_Slot).Active_Imports >= 1);

   --  Explicitly revoke an export token so no new importers may attach.
   --  Existing imported aliases remain valid until closed.
   procedure Release_Export
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Export_ID   : Unsigned_32;
      Status      : out Unsigned_64);

   --  Ref-counted backing reclamation result returned by Close_BO_Refcounted.
   type Reclaim_Info is record
      Free_Backing      : Boolean := False;
      Free_Sysmem_Start : Natural := 0;
      Free_Sysmem_Pages : Natural := 0;
   end record;

   --  Close a BO while preserving shared export backing pages until both the
   --  exporter and all imported aliases have closed.
   procedure Close_BO_Refcounted
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Handle      : Unsigned_32;
      Slot_Idx    : out Natural;
      Reclaim     : out Reclaim_Info;
      Status      : out Unsigned_64)
     with Post => Slot_Idx in 0 .. Max_BOs;
end Radeon_GPU_Render_Service;
