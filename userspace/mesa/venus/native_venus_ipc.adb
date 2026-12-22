------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Native_Venus_IPC (elaboration-free).
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.IPC;
with CuBit.Handles.Devices;
with CuBit.Handles.Memory_Objects;
with CuBit.Waits;
with Memory_Object_ABI;

package body Native_Venus_IPC is

   package HIPC renames CuBit.Handles.IPC;
   package DEV  renames CuBit.Handles.Devices;
   package MO   renames CuBit.Handles.Memory_Objects;
   package MA   renames Memory_Object_ABI;
   use type MA.Outcome;

   Op_Venus_Get_Capset       : constant Unsigned_32 := 16#0A40#;
   Op_Venus_Ctx_Init         : constant Unsigned_32 := 16#0A41#;
   Op_Venus_Create_Blob      : constant Unsigned_32 := 16#0A42#;
   Op_Venus_Map_Blob         : constant Unsigned_32 := 16#0A43#;
   Op_Venus_Destroy_Resource : constant Unsigned_32 := 16#0A44#;
   Op_Venus_Open_Submit_Buf  : constant Unsigned_32 := 16#0A46#;
   Op_Venus_Submit_3D        : constant Unsigned_32 := 16#0A47#;
   Op_Venus_Wait_Fence       : constant Unsigned_32 := 16#0A48#;

   --  Dedicated client VA aperture for mapped VirtIO-GPU hostmem blobs.
   --  Clear of Owned_Memory_Layout [16 TiB, 64 TiB), Grant_Windows [64 TiB..],
   --  and Memory_Object_Windows [72 TiB..].
   VENUS_HOSTMEM_VA_BASE : constant Unsigned_64 := 16#0000_6100_0000_0000#;
   PAGE_BYTES            : constant Unsigned_64 := 4_096;
   MAX_MAP_PAGES_CALL    : constant Unsigned_64 := 1_024;

   function Get_Capset
     (Endpoint          : Native_GPU_Calls.C_Endpoint;
      Out_Buf           : System.Address;
      Max_Bytes         : Unsigned_32;
      Out_Size          : access Unsigned_32;
      Out_Max_Version   : access Unsigned_32;
      Out_Max_Timelines : access Unsigned_32) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Get_Capset, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg      : Message := NULL_MESSAGE;
      Ret      : MessageTag;
      Size_U32 : Unsigned_32;
      Chunks   : Unsigned_32;
   begin
      if Out_Size /= null then Out_Size.all := 0; end if;
      if Out_Max_Version /= null then Out_Max_Version.all := 0; end if;
      if Out_Max_Timelines /= null then Out_Max_Timelines.all := 0; end if;
      if not Native_GPU_Calls.Present (Endpoint)
        or else Out_Size = null or else Out_Max_Version = null or else Out_Max_Timelines = null
      then
         return 4;
      end if;

      Msg.tag := Expected;
      Msg.words := [1, 16#FFFF#, 0, 0];
      Ret := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Ret /= Expected or else Msg.words (0) /= 0 then
         return 5;
      end if;

      Size_U32 := Unsigned_32 (Unsigned_64'Min (Msg.words (1), Unsigned_64 (Max_Bytes)));
      Out_Size.all := Size_U32;
      Out_Max_Version.all := Unsigned_32 (Msg.words (2) and 16#FFFF_FFFF#);
      Out_Max_Timelines.all := Unsigned_32 (Msg.words (3) and 16#FFFF_FFFF#);

      if Size_U32 = 0 or else System."=" (Out_Buf, System.Null_Address) then
         return 0;
      end if;

      Chunks := (Size_U32 + 23) / 24;
      for C in 0 .. Chunks - 1 loop
         Msg := NULL_MESSAGE;
         Msg.tag := Expected;
         Msg.words := [1, Unsigned_64 (C), 0, 0];
         Ret := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
         if Ret /= Expected or else Msg.words (0) /= 0 then
            return 5;
         end if;
         for W in 1 .. 3 loop
            declare
               Val : constant Unsigned_64 := Msg.words (W);
               Base_Off : constant Unsigned_32 := C * 24 + Unsigned_32 (W - 1) * 8;
            begin
               for B in 0 .. 7 loop
                  if Base_Off + Unsigned_32 (B) < Size_U32 then
                     declare
                        Dst : Unsigned_8 with Import,
                          Address => Out_Buf + Storage_Offset (Base_Off + Unsigned_32 (B));
                     begin
                        Dst := Unsigned_8 (Shift_Right (Val, B * 8) and 16#FF#);
                     end;
                  end if;
               end loop;
            end;
         end loop;
      end loop;
      return 0;
   end Get_Capset;

   function Ctx_Init
     (Endpoint          : Native_GPU_Calls.C_Endpoint;
      Capset_Id         : Unsigned_32;
      Out_Ctx_Id        : access Unsigned_32;
      Out_Max_Timelines : access Unsigned_32) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Ctx_Init, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Ret : MessageTag;
   begin
      if Out_Ctx_Id /= null then Out_Ctx_Id.all := 0; end if;
      if Out_Max_Timelines /= null then Out_Max_Timelines.all := 0; end if;
      if not Native_GPU_Calls.Present (Endpoint)
        or else Out_Ctx_Id = null or else Out_Max_Timelines = null
      then
         return 4;
      end if;
      Msg.tag := Expected;
      Msg.words := [1, Unsigned_64 (Capset_Id), 0, 0];
      Ret := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Ret /= Expected or else Msg.words (0) /= 0 then
         return 5;
      end if;
      Out_Ctx_Id.all := Unsigned_32 (Msg.words (1) and 16#FFFF_FFFF#);
      Out_Max_Timelines.all := Unsigned_32 (Msg.words (2) and 16#FFFF_FFFF#);
      return 0;
   end Ctx_Init;

   function Open_Submit_Buf
     (Endpoint       : Native_GPU_Calls.C_Endpoint;
      Out_Ptr        : access Unsigned_64;
      Out_Bytes      : access Unsigned_64;
      Out_Mem_Handle : access Unsigned_64) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Open_Submit_Buf, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      No_Sent : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
      Res : HIPC.Call_Result;
      Acc : HIPC.Accepted_Memory;
      Map_Addr : System.Address := System.Null_Address;
      Ignore_Close : Boolean;
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_Close, Ignore_C);
   begin
      if Out_Ptr /= null then Out_Ptr.all := 0; end if;
      if Out_Bytes /= null then Out_Bytes.all := 0; end if;
      if Out_Mem_Handle /= null then Out_Mem_Handle.all := 0; end if;
      if not Native_GPU_Calls.Present (Endpoint)
        or else Out_Ptr = null or else Out_Bytes = null or else Out_Mem_Handle = null
      then
         return 4;
      end if;
      Msg.tag := Expected;
      Msg.words := [1, 0, 0, 0];
      Res := HIPC.Call_With
        (Native_GPU_Calls.Target_Of (Endpoint), Msg, Native_GPU_Calls.Call_Deadline, No_Sent, 1);
      if Res.Tag.label /= Expected.label or else Res.Tag.length /= Expected.length
        or else Msg.words (0) /= 0 or else Res.Received.Count /= 1
      then
         for I in 1 .. Res.Received.Count loop
            Ignore_C := HIPC.Close (HIPC.Carried_At (Res.Received, I));
         end loop;
         return 5;
      end if;
      Acc := HIPC.Accept_Memory (HIPC.Carried_At (Res.Received, 1));
      if not Acc.OK then
         Ignore_C := HIPC.Close (HIPC.Carried_At (Res.Received, 1));
         return 5;
      end if;
      if MO.Map (Acc.Value, Writable => True, Address => Map_Addr) /= MA.Done then
         Ignore_Close := MO.Close (Acc.Value);
         return 5;
      end if;
      Out_Ptr.all := Unsigned_64 (To_Integer (Map_Addr));
      Out_Bytes.all := Msg.words (1);
      Out_Mem_Handle.all := MO.Word_Of (Acc.Value);
      return 0;
   end Open_Submit_Buf;

   function Close_Submit_Buf
     (Mem_Handle : Unsigned_64;
      Ptr        : Unsigned_64) return Unsigned_32
   is
      pragma Unreferenced (Ptr);
      Mem : constant MO.Memory := MO.From_Word (Mem_Handle);
      Ignore_U : MA.Outcome;
      Ignore_C : Boolean;
      pragma Unreferenced (Ignore_U, Ignore_C);
   begin
      if MO.Valid (Mem) then
         Ignore_U := MO.Unmap (Mem);
         Ignore_C := MO.Close (Mem);
      end if;
      return 0;
   end Close_Submit_Buf;

   function Create_Blob
     (Endpoint         : Native_GPU_Calls.C_Endpoint;
      Blob_Mem         : Unsigned_32;
      Blob_Flags       : Unsigned_32;
      Size             : Unsigned_64;
      Blob_Id          : Unsigned_64;
      Out_Res_Id       : access Unsigned_32;
      Out_Aligned_Size : access Unsigned_64) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Create_Blob, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Ret : MessageTag;
   begin
      if Out_Res_Id /= null then Out_Res_Id.all := 0; end if;
      if Out_Aligned_Size /= null then Out_Aligned_Size.all := 0; end if;
      if not Native_GPU_Calls.Present (Endpoint)
        or else Out_Res_Id = null or else Out_Aligned_Size = null
      then
         return 4;
      end if;
      Msg.tag := Expected;
      Msg.words :=
        [1,
         Unsigned_64 (Blob_Mem) or Shift_Left (Unsigned_64 (Blob_Flags), 32),
         Size,
         Blob_Id];
      Ret := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Ret /= Expected or else Msg.words (0) /= 0 then
         return 5;
      end if;
      Out_Res_Id.all := Unsigned_32 (Msg.words (1) and 16#FFFF_FFFF#);
      Out_Aligned_Size.all := Msg.words (2);
      return 0;
   end Create_Blob;

   function Map_Blob
     (Endpoint     : Native_GPU_Calls.C_Endpoint;
      Res_Id       : Unsigned_32;
      Aligned_Size : Unsigned_64;
      Out_Ptr      : access Unsigned_64;
      Out_Map_Info : access Unsigned_32) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Map_Blob, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      No_Sent : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
      Res : HIPC.Call_Result;
      Acc : HIPC.Accepted_Device_Memory;
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_C);
      Host_Phys : Unsigned_64;
      Host_Off  : Unsigned_64;
      Map_Info  : Unsigned_32;
      Total_Pages : Unsigned_64;
      Mapped_Pages : Unsigned_64 := 0;
      Map_OK : Boolean := True;
   begin
      if Out_Ptr /= null then Out_Ptr.all := 0; end if;
      if Out_Map_Info /= null then Out_Map_Info.all := 0; end if;
      if not Native_GPU_Calls.Present (Endpoint)
        or else Out_Ptr = null or else Out_Map_Info = null
        or else Aligned_Size = 0 or else Aligned_Size mod PAGE_BYTES /= 0
      then
         return 4;
      end if;

      Msg.tag := Expected;
      Msg.words := [1, Unsigned_64 (Res_Id), 0, 0];
      Res := HIPC.Call_With
        (Native_GPU_Calls.Target_Of (Endpoint), Msg, Native_GPU_Calls.Call_Deadline, No_Sent, 1);
      if Res.Tag.label /= Expected.label or else Res.Tag.length /= Expected.length
        or else Msg.words (0) /= 0 or else Res.Received.Count /= 1
      then
         for I in 1 .. Res.Received.Count loop
            Ignore_C := HIPC.Close (HIPC.Carried_At (Res.Received, I));
         end loop;
         return 5;
      end if;

      Acc := HIPC.Accept_Device_Memory (HIPC.Carried_At (Res.Received, 1));
      if not Acc.OK then
         Ignore_C := HIPC.Close (HIPC.Carried_At (Res.Received, 1));
         return 5;
      end if;

      Host_Phys := Msg.words (1);
      Host_Off  := Msg.words (2);
      Map_Info  := Unsigned_32 (Msg.words (3) and 16#FFFF_FFFF#);
      Total_Pages := Aligned_Size / PAGE_BYTES;

      while Mapped_Pages < Total_Pages loop
         declare
            Chunk : constant Unsigned_64 :=
              Unsigned_64'Min (Total_Pages - Mapped_Pages, MAX_MAP_PAGES_CALL);
            Byte_Off : constant Unsigned_64 := Mapped_Pages * PAGE_BYTES;
         begin
            if not DEV.Map_Device
                 (Acc.Value,
                  Physical        => Host_Phys + Byte_Off,
                  Virtual         => VENUS_HOSTMEM_VA_BASE + Host_Off + Byte_Off,
                  Pages           => Chunk,
                  Read_Only       => False,
                  Write_Combining => True)
            then
               Map_OK := False;
               exit;
            end if;
            Mapped_Pages := Mapped_Pages + Chunk;
         end;
      end loop;

      Ignore_C := HIPC.Close (Acc.Value);
      if not Map_OK then
         return 5;
      end if;

      Out_Ptr.all := VENUS_HOSTMEM_VA_BASE + Host_Off;
      Out_Map_Info.all := Map_Info;
      return 0;
   end Map_Blob;

   function Destroy_Resource
     (Endpoint : Native_GPU_Calls.C_Endpoint;
      Res_Id   : Unsigned_32) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Destroy_Resource, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Ret : MessageTag;
   begin
      if not Native_GPU_Calls.Present (Endpoint) then
         return 4;
      end if;
      Msg.tag := Expected;
      Msg.words := [1, Unsigned_64 (Res_Id), 0, 0];
      Ret := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Ret /= Expected or else Msg.words (0) /= 0 then
         return 5;
      end if;
      return 0;
   end Destroy_Resource;

   function Submit_3D
     (Endpoint      : Native_GPU_Calls.C_Endpoint;
      Cs_Size       : Unsigned_64;
      Ring_Idx      : Unsigned_32;
      Want_Fence    : Unsigned_32;
      Out_Fence     : access Unsigned_64;
      Out_Completed : access Unsigned_32) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Submit_3D, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Ret : MessageTag;
   begin
      if Out_Fence /= null then Out_Fence.all := 0; end if;
      if Out_Completed /= null then Out_Completed.all := 0; end if;
      if not Native_GPU_Calls.Present (Endpoint)
        or else Out_Fence = null or else Out_Completed = null
      then
         return 4;
      end if;
      Msg.tag := Expected;
      Msg.words := [1, Cs_Size, Unsigned_64 (Ring_Idx), Unsigned_64 (Want_Fence)];
      --  Wait cleanly if another session holds a shielded Exclusive GPU Lease (Status_Busy = 5).
      for Attempt in 1 .. 5_000 loop
         Msg := NULL_MESSAGE;
         Msg.tag := Expected;
         Msg.words := [1, Cs_Size, Unsigned_64 (Ring_Idx), Unsigned_64 (Want_Fence)];
         Ret := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
         if Ret /= Expected then
            return 5;
         end if;
         exit when Msg.words (0) /= 5;
         declare
            Ignore_S : constant Unsigned_64 := CuBit.Waits.Sleep_For (2);
            pragma Unreferenced (Ignore_S);
         begin
            null;
         end;
      end loop;
      if Msg.words (0) /= 0 then
         return 5;
      end if;
      Out_Fence.all := Msg.words (1);
      Out_Completed.all := Unsigned_32 (Msg.words (2) and 16#FFFF_FFFF#);
      return 0;
   end Submit_3D;

   function Wait_Fence
     (Endpoint     : Native_GPU_Calls.C_Endpoint;
      Ring_Idx     : Unsigned_32;
      Fence_Id     : Unsigned_64;
      Timeout_Ms   : Unsigned_64;
      Out_Signaled : access Unsigned_32) return Unsigned_32
   is
      Expected : constant MessageTag :=
        (label => Op_Venus_Wait_Fence, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Ret : MessageTag;
   begin
      if Out_Signaled /= null then Out_Signaled.all := 0; end if;
      if not Native_GPU_Calls.Present (Endpoint) or else Out_Signaled = null then
         return 4;
      end if;
      Msg.tag := Expected;
      Msg.words := [1, Unsigned_64 (Ring_Idx), Fence_Id, Timeout_Ms];
      Ret := Native_GPU_Calls.Call (Native_GPU_Calls.Target_Of (Endpoint), Msg);
      if Ret /= Expected or else Msg.words (0) /= 0 then
         return 5;
      end if;
      Out_Signaled.all := Unsigned_32 (Msg.words (1) and 16#FFFF_FFFF#);
      return 0;
   end Wait_Fence;

end Native_Venus_IPC;
