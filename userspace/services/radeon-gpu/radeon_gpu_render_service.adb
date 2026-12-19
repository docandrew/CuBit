------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK implementation of radeon-gpu.drv's 3D render-session controller,
--  BO/VRAM heap manager, GPUVM binding ledger, and 0x0A20..0x0A30 handlers.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_Render_Service with SPARK_Mode is
   procedure Init
     (S         : out Service_State;
      Device_ID : Unsigned_16;
      Revision  : Unsigned_8;
      Ready     : Boolean)
   is
   begin
      S.Info :=
        (Vendor_ID    => 16#1002#,
         Device_ID    => Device_ID,
         Revision     => Revision,
         SE_SA_Mask   => 16#0001_0001#,
         CU_Mask      => 16#0000_0003#,
         Timestamp_Hz => 100_000_000,
         Ready        => Ready);
      for I in Session_Slot loop
         S.Sessions (I) := (others => <>);
      end loop;
      for I in BO_Slot loop
         S.BOs (I) := (others => <>);
      end loop;
      for I in Bind_Slot loop
         S.Bindings (I) := (others => <>);
      end loop;
      for I in Map_Slot loop
         S.Maps (I) := (others => <>);
      end loop;
      for I in Export_Slot loop
         S.Exports (I) := (others => <>);
      end loop;
      for I in VRAM_Chunk_Index loop
         S.VRAM_Used (I) := False;
      end loop;
      S.Next_Tag        := Tag_Base + 1;
      S.Next_BO_Handle  := 1;
      S.Next_Map_Token  := 1;
      S.Next_Export_ID  := 1;
      S.Total_Charged   := 0;
      S.BO_Count        := 0;
      S.Active_Sessions := 0;
   end Init;

   function Find_Active_Session (S : Service_State; Tag : Unsigned_64) return Natural is
   begin
      if Tag < Tag_Base or else Tag > Tag_Last then
         return 0;
      end if;
      for I in Session_Slot loop
         if S.Sessions (I).Phase = Slot_Active and then S.Sessions (I).Tag = Tag then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Active_Session;

   function Find_Any_Session (S : Service_State; Tag : Unsigned_64) return Natural is
   begin
      if Tag < Tag_Base or else Tag > Tag_Last then
         return 0;
      end if;
      for I in Session_Slot loop
         if S.Sessions (I).Phase /= Slot_Free and then S.Sessions (I).Tag = Tag then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Any_Session;

   procedure Free_VRAM_Range
     (S     : in out Service_State;
      First : Natural;
      Count : Natural)
   is
   begin
      if Count = 0 or else First >= VRAM_Chunk_Count then
         return;
      end if;
      declare
         Last_Idx : constant Natural := Natural'Min (VRAM_Chunk_Count - 1, First + Count - 1);
      begin
         for I in First .. Last_Idx loop
            S.VRAM_Used (I) := False;
         end loop;
      end;
   end Free_VRAM_Range;

   procedure Alloc_VRAM_Range
     (Bitmap : in out VRAM_Chunk_Used;
      Bytes  : Unsigned_64;
      OK     : out Boolean;
      First  : out Natural;
      Count  : out Natural)
     with Post => First <= VRAM_Chunk_Count and then Count <= VRAM_Chunk_Count
   is
      Needed_U64 : constant Unsigned_64 := (Bytes + VRAM_Chunk_Bytes - 1) / VRAM_Chunk_Bytes;
      Needed     : Natural;
      Run_Start  : Natural := 0;
      Run_Len    : Natural := 0;
   begin
      OK    := False;
      First := 0;
      Count := 0;
      if Needed_U64 = 0 or else Needed_U64 > Unsigned_64 (VRAM_Chunk_Count) then
         return;
      end if;
      Needed := Natural (Needed_U64);
      for I in VRAM_Chunk_Index loop
         pragma Loop_Invariant (Run_Len <= I and then Run_Start <= I);
         if not Bitmap (I) then
            if Run_Len = 0 then
               Run_Start := I;
            end if;
            Run_Len := Run_Len + 1;
            if Run_Len = Needed then
               for K in Run_Start .. I loop
                  Bitmap (K) := True;
               end loop;
               OK    := True;
               First := Run_Start;
               Count := Needed;
               return;
            end if;
         else
            Run_Len := 0;
         end if;
      end loop;
   end Alloc_VRAM_Range;

   procedure Purge_Session_Resources (S : in out Service_State; Tag : Unsigned_64) is
   begin
      for I in Bind_Slot loop
         if S.Bindings (I).In_Use and then S.Bindings (I).Owner_Tag = Tag then
            S.Bindings (I) := (others => <>);
         end if;
      end loop;
      for I in Map_Slot loop
         if S.Maps (I).In_Use and then S.Maps (I).Owner_Tag = Tag then
            S.Maps (I) := (others => <>);
         end if;
      end loop;
      for I in BO_Slot loop
         if S.BOs (I).In_Use and then S.BOs (I).Owner_Tag = Tag then
            declare
               Exp_S : constant Natural := S.BOs (I).Exported_Slot;
               Imp_S : constant Natural := S.BOs (I).Imported_Slot;
               Keep_VRAM : Boolean := False;
            begin
               if Exp_S in Export_Slot and then S.Exports (Exp_S).In_Use then
                  S.Exports (Exp_S).Exporter_Alive := False;
                  if S.Exports (Exp_S).Active_Imports > 0 then
                     Keep_VRAM := True;
                  else
                     S.Exports (Exp_S) := (others => <>);
                  end if;
               elsif Imp_S in Export_Slot and then S.Exports (Imp_S).In_Use then
                  if S.Exports (Imp_S).Active_Imports > 0 then
                     S.Exports (Imp_S).Active_Imports := S.Exports (Imp_S).Active_Imports - 1;
                  end if;
                  if not S.Exports (Imp_S).Exporter_Alive
                    and then S.Exports (Imp_S).Active_Imports = 0
                  then
                     if S.Exports (Imp_S).VRAM_Backed then
                        Free_VRAM_Range
                          (S, S.Exports (Imp_S).VRAM_First, S.Exports (Imp_S).VRAM_Chunks);
                     end if;
                     S.Exports (Imp_S) := (others => <>);
                  end if;
                  Keep_VRAM := True;
               end if;
               if not Keep_VRAM and then S.BOs (I).VRAM_Allocated
                 and then S.BOs (I).Scanout_Slot = 0
               then
                  Free_VRAM_Range (S, S.BOs (I).VRAM_First, S.BOs (I).VRAM_Chunks);
               end if;
               if S.BOs (I).Scanout_Slot = 0 and then Imp_S = 0 then
                  if S.Total_Charged >= S.BOs (I).Bytes then
                     S.Total_Charged := S.Total_Charged - S.BOs (I).Bytes;
                  else
                     S.Total_Charged := 0;
                  end if;
               end if;
               if S.BO_Count > 0 then
                  S.BO_Count := S.BO_Count - 1;
               end if;
               S.BOs (I) := (others => <>);
            end;
         end if;
      end loop;
   end Purge_Session_Resources;

   procedure Handle_Control
     (S        : in out Service_State;
      Request  : Words;
      Response : out Words)
   is
      Ver  : constant Unsigned_64 := Request (0);
      Id   : constant Unsigned_64 := Request (1);
      Tag  : constant Unsigned_64 := Request (2);
      Op   : constant Unsigned_64 := Request (3);
   begin
      Response := [Status_Bad_Request, 1, 0, 0];
      if Ver /= 1 then
         return;
      end if;

      if Op = Ctrl_Reserve then
         if Tag /= 0 or else Id = 0 then
            return;
         end if;
         if not S.Info.Ready then
            Response := [Status_Unavailable, 1, 0, 0];
            return;
         end if;
         --  Reclaim any retired slot if no free slot exists.
         declare
            Slot : Natural := 0;
         begin
            for I in Session_Slot loop
               if S.Sessions (I).Phase = Slot_Free then
                  Slot := I;
                  exit;
               end if;
            end loop;
            if Slot = 0 then
               for I in Session_Slot loop
                  if S.Sessions (I).Phase = Slot_Retired then
                     Slot := I;
                     exit;
                  end if;
               end loop;
            end if;
            if Slot = 0 then
               Response := [Status_Unavailable, 1, 0, 0];
               return;
            end if;
            declare
               Assigned_Tag : constant Unsigned_64 := S.Next_Tag;
            begin
               if S.Next_Tag < Tag_Last then
                  S.Next_Tag := S.Next_Tag + 1;
               else
                  S.Next_Tag := Tag_Base + 1;
               end if;
               S.Sessions (Slot) :=
                 (Phase    => Slot_Reserved,
                  Identity => Id,
                  Tag      => Assigned_Tag,
                  others   => <>);
               Response := [Status_OK, 1, Assigned_Tag, 0];
            end;
         end;

      elsif Op = Ctrl_Activate then
         if not S.Info.Ready then
            Response := [Status_Unavailable, 1, 0, 0];
            return;
         end if;
         declare
            Idx : constant Natural := Find_Any_Session (S, Tag);
         begin
            if Idx = 0 or else S.Sessions (Idx).Phase /= Slot_Reserved
              or else S.Sessions (Idx).Identity /= Id
            then
               Response := [Status_Bad_State, 1, 0, 0];
               return;
            end if;
            S.Sessions (Idx).Phase := Slot_Active;
            if S.Active_Sessions < Max_Sessions then
               S.Active_Sessions := S.Active_Sessions + 1;
            end if;
            Response := [Status_OK, 1, Tag, 0];
         end;

      elsif Op = Ctrl_Abort then
         declare
            Idx : constant Natural := Find_Any_Session (S, Tag);
         begin
            if Idx /= 0 then
               if S.Sessions (Idx).Phase = Slot_Active and then S.Active_Sessions > 0 then
                  S.Active_Sessions := S.Active_Sessions - 1;
               end if;
               Purge_Session_Resources (S, Tag);
               S.Sessions (Idx).Phase         := Slot_Retired;
               S.Sessions (Idx).Charged_Bytes := 0;
               S.Sessions (Idx).Live_Maps     := 0;
            end if;
            Response := [Status_OK, 1, Tag, 0];
         end;
      end if;
   end Handle_Control;

   function Handle_Device_Query
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words
   is
      Idx : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      if Idx = 0 then
         return [Status_Denied, 1, 0, 0];
      end if;
      if Request (0) /= 1 or else Request (2) /= 0 or else Request (3) /= 0 then
         return [Status_Bad_Request, 1, 0, 0];
      end if;
      case Request (1) is
         when 0 =>
            --  Identity: vendor16 | device16<<16 | revision8<<32, features=1 (RADV 3D+compute).
            declare
               Id_Word : constant Unsigned_64 :=
                 Unsigned_64 (S.Info.Vendor_ID)
                 or Shift_Left (Unsigned_64 (S.Info.Device_ID), 16)
                 or Shift_Left (Unsigned_64 (S.Info.Revision), 32);
            begin
               return [Status_OK, 1, Id_Word, 1];
            end;
         when 1 =>
            --  Topology: SE/SA mask + CU mask.
            return [Status_OK, 1, S.Info.SE_SA_Mask, S.Info.CU_Mask];
         when 2 =>
            --  Timestamp frequency in Hz (100 MHz).
            return [Status_OK, 1, S.Info.Timestamp_Hz, 0];
         when 3 =>
            --  Memory contract: 2 = Owned_WB_Coherent (required by Mesa_Service).
            if not S.Info.Ready then
               return [Status_Unavailable, 1, 0, 0];
            end if;
            return [Status_OK, 1, 2, 0];
         when 4 =>
            --  Virtual Memory contract: 48-bit private per-session GPUVM.
            if not S.Info.Ready then
               return [Status_Unavailable, 1, 0, 0];
            end if;
            return [Status_OK, 1, 48, 1];
         when others =>
            return [Status_Bad_Request, 1, 0, 0];
      end case;
   end Handle_Device_Query;

   function Handle_Budget
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words
   is
      Idx : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      if Idx = 0 then
         return [Status_Denied, 0, 0, 0];
      end if;
      if Request (0) /= 2 or else Request (1) /= 0 or else Request (2) /= 0 or else Request (3) /= 0 then
         return [Status_Bad_Request, 0, 0, 0];
      end if;
      return [Status_OK, Total_Memory_Budget, S.Total_Charged,
              Unsigned_64 (Max_BOs - S.BO_Count)];
   end Handle_Budget;

   function Handle_Accounting
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words
   is
      Idx : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      if Idx = 0 then
         return [Status_Denied, 1, 0, 0];
      end if;
      if Request (0) /= 1 or else Request (1) /= 0 or else Request (2) /= 0 or else Request (3) /= 0 then
         return [Status_Bad_Request, 1, 0, 0];
      end if;
      return [Status_OK, 1, Session_Memory_Limit, S.Sessions (Idx).Charged_Bytes];
   end Handle_Accounting;

   function Handle_Session_Status
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words
   is
      Idx : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      if Idx = 0 then
         return [Status_Denied, 1, 0, 0];
      end if;
      if Request (0) /= 1 or else Request (1) /= 0 or else Request (2) /= 0 or else Request (3) /= 0 then
         return [Status_Bad_Request, 1, 0, 0];
      end if;
      if not S.Info.Ready then
         return [Status_Unavailable, 1, 0, 0];
      end if;
      return [Status_OK, 1, 0, 0];
   end Handle_Session_Status;

   function Handle_Poll_Retirement
     (S           : Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words) return Words
   is
      Idx : constant Natural := Find_Any_Session (S, Session_Tag);
   begin
      if Idx = 0 then
         return [Status_Denied, 1, 0, 0];
      end if;
      if Request (0) /= 1 or else Request (1) /= 0 or else Request (2) /= 0 or else Request (3) /= 0 then
         return [Status_Bad_Request, 1, 0, 0];
      end if;
      if S.Sessions (Idx).Phase = Slot_Retired and then S.Sessions (Idx).Active_Jobs = 0 then
         return [Status_OK, 1, 0, 0];
      end if;
      return [Status_Retirement_Pending, 1, 0, 0];
   end Handle_Poll_Retirement;

   procedure Handle_Close_Own
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Request     : Words;
      Response    : out Words)
   is
      Idx : constant Natural := Find_Any_Session (S, Session_Tag);
   begin
      Response := [Status_Denied, 1, 0, 0];
      if Idx = 0 then
         return;
      end if;
      if Request (0) /= 1 or else Request (1) /= 0 or else Request (2) /= 0 or else Request (3) /= 0 then
         Response := [Status_Bad_Request, 1, 0, 0];
         return;
      end if;
      if S.Sessions (Idx).Phase = Slot_Active then
         if S.Active_Sessions > 0 then
            S.Active_Sessions := S.Active_Sessions - 1;
         end if;
         Purge_Session_Resources (S, Session_Tag);
         S.Sessions (Idx).Phase         := Slot_Retired;
         S.Sessions (Idx).Charged_Bytes := 0;
         S.Sessions (Idx).Live_Maps     := 0;
         Response := [Status_OK, 1, Session_Tag, 0];
      elsif S.Sessions (Idx).Phase = Slot_Retired then
         Response := [Status_OK, 1, Session_Tag, 0];
      end if;
   end Handle_Close_Own;

   procedure Create_BO
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Bytes       : Unsigned_64;
      Slot_Idx    : out Natural;
      Handle      : out Unsigned_32;
      Status      : out Unsigned_64;
      Use_Sysmem  : Boolean := False)
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
      Free : Natural := 0;
      VRAM_OK    : Boolean := False;
      VRAM_First : Natural := 0;
      VRAM_Cnt   : Natural := 0;
   begin
      Slot_Idx := 0;
      Handle   := 0;
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if not S.Info.Ready then
         Status := Status_Unavailable;
         return;
      end if;
      if Bytes = 0 or else Bytes mod Page_Bytes /= 0 or else Bytes > Max_BO_Bytes then
         Status := Status_Bad_Request;
         return;
      end if;
      if S.Sessions (Sess).Charged_Bytes > Session_Memory_Limit - Bytes
        or else S.Total_Charged > Total_Memory_Budget - Bytes
        or else S.BO_Count = Max_BOs
      then
         Status := Status_Unavailable;
         return;
      end if;
      for I in BO_Slot loop
         if not S.BOs (I).In_Use then
            Free := I;
            exit;
         end if;
      end loop;
      if Free = 0 then
         Status := Status_Unavailable;
         return;
      end if;

      if not Use_Sysmem then
         Alloc_VRAM_Range (S.VRAM_Used, Bytes, VRAM_OK, VRAM_First, VRAM_Cnt);
      end if;

      if S.Next_BO_Handle = 0 then
         S.Next_BO_Handle := 1;
      end if;
      Handle := S.Next_BO_Handle;
      if S.Next_BO_Handle < Unsigned_32'Last then
         S.Next_BO_Handle := S.Next_BO_Handle + 1;
      else
         S.Next_BO_Handle := 1;
      end if;

      S.BOs (Free) :=
        (In_Use         => True,
         Handle         => Handle,
         Owner_Tag      => Session_Tag,
         Bytes          => Bytes,
         VRAM_Allocated => VRAM_OK,
         VRAM_First     => VRAM_First,
         VRAM_Chunks    => VRAM_Cnt,
         VRAM_Offset    =>
           (if VRAM_OK
            then FQ.BO_Heap_VRAM_Offset + Unsigned_64 (VRAM_First) * VRAM_Chunk_Bytes
            else 0),
         Scanout_Slot   => 0,
         Exported_Slot  => 0,
         Imported_Slot  => 0,
         Map_Count      => 0);
      S.Sessions (Sess).Charged_Bytes := S.Sessions (Sess).Charged_Bytes + Bytes;
      S.Total_Charged                 := S.Total_Charged + Bytes;
      S.BO_Count                      := S.BO_Count + 1;
      Slot_Idx := Free;
      Status   := Status_OK;
   end Create_BO;

   procedure Create_Scanout_BO
     (S             : in out Service_State;
      Session_Tag   : Unsigned_64;
      Scanout_Index : FQ.Buffer_Index;
      Bytes         : Unsigned_64;
      Slot_Idx      : out Natural;
      Handle        : out Unsigned_32;
      Status        : out Unsigned_64)
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
      Free : Natural := 0;
   begin
      Slot_Idx := 0;
      Handle   := 0;
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if not S.Info.Ready then
         Status := Status_Unavailable;
         return;
      end if;
      if Bytes = 0 or else Bytes mod Page_Bytes /= 0
        or else Bytes > FQ.Slot_Stride_Bytes + FQ.Slot_DCC_Stride_Bytes
        or else Bytes > Max_BO_Bytes
      then
         Status := Status_Bad_Request;
         return;
      end if;
      if S.BO_Count = Max_BOs then
         Status := Status_Unavailable;
         return;
      end if;
      for I in BO_Slot loop
         if not S.BOs (I).In_Use then
            Free := I;
            exit;
         end if;
      end loop;
      if Free = 0 then
         Status := Status_Unavailable;
         return;
      end if;
      if S.Next_BO_Handle = 0 then
         S.Next_BO_Handle := 1;
      end if;
      Handle := S.Next_BO_Handle;
      if S.Next_BO_Handle < Unsigned_32'Last then
         S.Next_BO_Handle := S.Next_BO_Handle + 1;
      else
         S.Next_BO_Handle := 1;
      end if;

      S.BOs (Free) :=
        (In_Use         => True,
         Handle         => Handle,
         Owner_Tag      => Session_Tag,
         Bytes          => Bytes,
         VRAM_Allocated => True,
         VRAM_First     => 0,
         VRAM_Chunks    => 0,
         VRAM_Offset    => FQ.Slot_VRAM_Offset (Scanout_Index),
         Scanout_Slot   => Natural (Scanout_Index) + 1,
         Exported_Slot  => 0,
         Imported_Slot  => 0,
         Map_Count      => 0);
      S.BO_Count := S.BO_Count + 1;
      Slot_Idx   := Free;
      Status     := Status_OK;
   end Create_Scanout_BO;

   procedure Close_BO_Refcounted
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Handle      : Unsigned_32;
      Slot_Idx    : out Natural;
      Reclaim     : out Reclaim_Info;
      Status      : out Unsigned_64)
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      Slot_Idx := 0;
      Reclaim  := (others => <>);
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if Handle = 0 then
         Status := Status_Bad_Request;
         return;
      end if;
      for I in BO_Slot loop
         if S.BOs (I).In_Use and then S.BOs (I).Owner_Tag = Session_Tag
           and then S.BOs (I).Handle = Handle
         then
            --  Remove any remaining GPU VA bindings & map records for this BO.
            for B in Bind_Slot loop
               if S.Bindings (B).In_Use and then S.Bindings (B).Owner_Tag = Session_Tag
                 and then S.Bindings (B).BO_Handle = Handle
               then
                  S.Bindings (B) := (others => <>);
               end if;
            end loop;
            for M in Map_Slot loop
               if S.Maps (M).In_Use and then S.Maps (M).Owner_Tag = Session_Tag
                 and then S.Maps (M).BO_Handle = Handle
               then
                  S.Maps (M) := (others => <>);
                  if S.Sessions (Sess).Live_Maps > 0 then
                     S.Sessions (Sess).Live_Maps := S.Sessions (Sess).Live_Maps - 1;
                  end if;
               end if;
            end loop;

            declare
               Exp_S : constant Natural := S.BOs (I).Exported_Slot;
               Imp_S : constant Natural := S.BOs (I).Imported_Slot;
            begin
               if Exp_S in Export_Slot and then S.Exports (Exp_S).In_Use then
                  S.Exports (Exp_S).Exporter_Alive := False;
                  if S.Exports (Exp_S).Active_Imports = 0 then
                     if S.BOs (I).VRAM_Allocated and then S.BOs (I).Scanout_Slot = 0 then
                        Free_VRAM_Range (S, S.BOs (I).VRAM_First, S.BOs (I).VRAM_Chunks);
                     end if;
                     Reclaim :=
                       (Free_Backing      => S.BOs (I).Scanout_Slot = 0,
                        Free_Sysmem_Start => S.Exports (Exp_S).Sysmem_Start,
                        Free_Sysmem_Pages => S.Exports (Exp_S).Sysmem_Pages);
                     S.Exports (Exp_S) := (others => <>);
                  else
                     --  Importers still hold active references; defer backing free.
                     Reclaim.Free_Backing := False;
                  end if;
               elsif Imp_S in Export_Slot and then S.Exports (Imp_S).In_Use then
                  if S.Exports (Imp_S).Active_Imports > 0 then
                     S.Exports (Imp_S).Active_Imports := S.Exports (Imp_S).Active_Imports - 1;
                  end if;
                  if not S.Exports (Imp_S).Exporter_Alive
                    and then S.Exports (Imp_S).Active_Imports = 0
                  then
                     if S.Exports (Imp_S).VRAM_Backed then
                        Free_VRAM_Range
                          (S, S.Exports (Imp_S).VRAM_First, S.Exports (Imp_S).VRAM_Chunks);
                     end if;
                     Reclaim :=
                       (Free_Backing      => True,
                        Free_Sysmem_Start => S.Exports (Imp_S).Sysmem_Start,
                        Free_Sysmem_Pages => S.Exports (Imp_S).Sysmem_Pages);
                     S.Exports (Imp_S) := (others => <>);
                  else
                     Reclaim.Free_Backing := False;
                  end if;
               else
                  if S.BOs (I).VRAM_Allocated and then S.BOs (I).Scanout_Slot = 0 then
                     Free_VRAM_Range (S, S.BOs (I).VRAM_First, S.BOs (I).VRAM_Chunks);
                  end if;
                  Reclaim.Free_Backing := S.BOs (I).Scanout_Slot = 0;
               end if;

               if S.BOs (I).Scanout_Slot = 0 and then Imp_S = 0 then
                  if S.Sessions (Sess).Charged_Bytes >= S.BOs (I).Bytes then
                     S.Sessions (Sess).Charged_Bytes := S.Sessions (Sess).Charged_Bytes - S.BOs (I).Bytes;
                  else
                     S.Sessions (Sess).Charged_Bytes := 0;
                  end if;
                  if S.Total_Charged >= S.BOs (I).Bytes then
                     S.Total_Charged := S.Total_Charged - S.BOs (I).Bytes;
                  else
                     S.Total_Charged := 0;
                  end if;
               end if;
            end;
            if S.BO_Count > 0 then
               S.BO_Count := S.BO_Count - 1;
            end if;
            S.BOs (I) := (others => <>);
            Slot_Idx := I;
            Status   := Status_OK;
            return;
         end if;
      end loop;
      Status := Status_Bad_Request;
   end Close_BO_Refcounted;

   procedure Close_BO
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Handle      : Unsigned_32;
      Slot_Idx    : out Natural;
      Status      : out Unsigned_64)
   is
      Ignored_Reclaim : Reclaim_Info;
   begin
      Close_BO_Refcounted (S, Session_Tag, Handle, Slot_Idx, Ignored_Reclaim, Status);
   end Close_BO;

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
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
      M_Free : Natural := 0;
   begin
      BO_Idx    := 0;
      Map_Token := 0;
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if Handle = 0 or else Bytes = 0 or else Bytes mod Page_Bytes /= 0
        or else Offset mod Page_Bytes /= 0 or else Bytes > Max_BO_Bytes
        or else Offset > Max_BO_Bytes - Bytes
      then
         Status := Status_Bad_Request;
         return;
      end if;
      for I in BO_Slot loop
         if S.BOs (I).In_Use and then S.BOs (I).Owner_Tag = Session_Tag
           and then S.BOs (I).Handle = Handle
         then
            if S.BOs (I).Scanout_Slot /= 0
              or else (S.BOs (I).Imported_Slot /= 0 and then Writable)
            then
               Status := Status_Denied;
               return;
            end if;
            if Offset + Bytes > S.BOs (I).Bytes then
               Status := Status_Bad_Request;
               return;
            end if;
            for M in Map_Slot loop
               if not S.Maps (M).In_Use then
                  M_Free := M;
                  exit;
               end if;
            end loop;
            if M_Free = 0 then
               Status := Status_Unavailable;
               return;
            end if;
            Map_Token := S.Next_Map_Token;
            if S.Next_Map_Token < Unsigned_32'Last then
               S.Next_Map_Token := S.Next_Map_Token + 1;
            else
               S.Next_Map_Token := 1;
            end if;
            S.Maps (M_Free) :=
              (In_Use    => True,
               Token     => Map_Token,
               Owner_Tag => Session_Tag,
               BO_Handle => Handle,
               Writable  => Writable);
            if S.BOs (I).Map_Count < Natural'Last then
               S.BOs (I).Map_Count := S.BOs (I).Map_Count + 1;
            end if;
            if S.Sessions (Sess).Live_Maps < Natural'Last then
               S.Sessions (Sess).Live_Maps := S.Sessions (Sess).Live_Maps + 1;
            end if;
            BO_Idx := I;
            Status := Status_OK;
            return;
         end if;
      end loop;
      Status := Status_Bad_Request;
   end Register_Map;

   procedure Retire_Map
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Map_Token   : Unsigned_32;
      Status      : out Unsigned_64)
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if Map_Token = 0 then
         Status := Status_Bad_Request;
         return;
      end if;
      for M in Map_Slot loop
         if S.Maps (M).In_Use and then S.Maps (M).Owner_Tag = Session_Tag
           and then S.Maps (M).Token = Map_Token
         then
            declare
               H : constant Unsigned_32 := S.Maps (M).BO_Handle;
            begin
               S.Maps (M) := (others => <>);
               if S.Sessions (Sess).Live_Maps > 0 then
                  S.Sessions (Sess).Live_Maps := S.Sessions (Sess).Live_Maps - 1;
               end if;
               for I in BO_Slot loop
                  if S.BOs (I).In_Use and then S.BOs (I).Owner_Tag = Session_Tag
                    and then S.BOs (I).Handle = H and then S.BOs (I).Map_Count > 0
                  then
                     S.BOs (I).Map_Count := S.BOs (I).Map_Count - 1;
                     exit;
                  end if;
               end loop;
            end;
            Status := Status_OK;
            return;
         end if;
      end loop;
      Status := Status_Bad_Request;
   end Retire_Map;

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
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
      Found_BO : Natural := 0;
   begin
      New_Gen := 0;
      BO_Idx  := 0;
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if Handle = 0 or else GPU_VA = 0 or else GPU_VA >= VA_48_Limit
        or else GPU_VA mod Page_Bytes /= 0 or else Bytes = 0
        or else Bytes mod Page_Bytes /= 0 or else Bytes > Max_BO_Bytes
        or else BO_Offset mod Page_Bytes /= 0 or else BO_Offset > Max_BO_Bytes - Bytes
        or else Bytes > VA_48_Limit - GPU_VA
      then
         Status := Status_Bad_Request;
         return;
      end if;
      if Live_Update then
         if Prev_Gen /= S.Sessions (Sess).VM_Generation
           or else S.Sessions (Sess).VM_Generation = Unsigned_32'Last
         then
            Status := Status_Bad_Request;
            return;
         end if;
      end if;
      for I in BO_Slot loop
         if S.BOs (I).In_Use and then S.BOs (I).Owner_Tag = Session_Tag
           and then S.BOs (I).Handle = Handle
         then
            Found_BO := I;
            exit;
         end if;
      end loop;
      if Found_BO = 0 or else BO_Offset + Bytes > S.BOs (Found_BO).Bytes then
         Status := Status_Bad_Request;
         return;
      end if;

      if Remove then
         for B in Bind_Slot loop
            if S.Bindings (B).In_Use and then S.Bindings (B).Owner_Tag = Session_Tag
              and then S.Bindings (B).BO_Handle = Handle
              and then S.Bindings (B).GPU_VA = GPU_VA
              and then S.Bindings (B).Bytes = Bytes
            then
               S.Bindings (B) := (others => <>);
               if Live_Update then
                  S.Sessions (Sess).VM_Generation := S.Sessions (Sess).VM_Generation + 1;
                  New_Gen := S.Sessions (Sess).VM_Generation;
               end if;
               BO_Idx := Found_BO;
               Status := Status_OK;
               return;
            end if;
         end loop;
         Status := Status_Bad_Request;
         return;
      end if;

      --  Check for overlapping GPU VA binding in this session.
      declare
         End_VA : constant Unsigned_64 := GPU_VA + Bytes;
         Free_B : Natural range 0 .. Max_Bindings := 0;
      begin
         for B in Bind_Slot loop
            if S.Bindings (B).In_Use and then S.Bindings (B).Owner_Tag = Session_Tag then
               declare
                  B_Start : constant Unsigned_64 := S.Bindings (B).GPU_VA;
                  B_End   : constant Unsigned_64 := B_Start + S.Bindings (B).Bytes;
               begin
                  if GPU_VA < B_End and then B_Start < End_VA then
                     Status := Status_Bad_Request;
                     return;
                  end if;
               end;
            elsif not S.Bindings (B).In_Use and then Free_B = 0 then
               Free_B := B;
            end if;
         end loop;
         if Free_B = 0 then
            Status := (if Live_Update then Status_Update_Capacity else Status_Unavailable);
            return;
         end if;
         S.Bindings (Free_B) :=
           (In_Use    => True,
            Owner_Tag => Session_Tag,
            BO_Handle => Handle,
            GPU_VA    => GPU_VA,
            BO_Offset => BO_Offset,
            Bytes     => Bytes);
         if Live_Update then
            S.Sessions (Sess).VM_Generation := S.Sessions (Sess).VM_Generation + 1;
            New_Gen := S.Sessions (Sess).VM_Generation;
         end if;
         BO_Idx := Found_BO;
         Status := Status_OK;
      end;
   end Bind_Or_Unbind_VA;

   procedure Transition_Context
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Register    : Boolean;
      Status      : out Unsigned_64)
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if not S.Info.Ready then
         Status := Status_Unavailable;
         return;
      end if;
      if not Register then
         S.Sessions (Sess).Context_Prepared := True;
         Status := Status_OK;
      else
         if not S.Sessions (Sess).Context_Prepared then
            Status := Status_Bad_Request;
            return;
         end if;
         S.Sessions (Sess).Context_Registered := True;
         Status := Status_OK;
      end if;
   end Transition_Context;

   procedure Lookup_Bound_Batch
     (S            : Service_State;
      Session_Tag  : Unsigned_64;
      GPU_VA       : Unsigned_64;
      Bytes        : Unsigned_64;
      BO_Idx       : out Natural;
      Offset_In_BO : out Unsigned_64)
   is
   begin
      BO_Idx       := 0;
      Offset_In_BO := 0;
      if Bytes = 0 or else GPU_VA >= VA_48_Limit or else Bytes > VA_48_Limit - GPU_VA then
         return;
      end if;
      for B in Bind_Slot loop
         if S.Bindings (B).In_Use and then S.Bindings (B).Owner_Tag = Session_Tag then
            declare
               B_Start : constant Unsigned_64 := S.Bindings (B).GPU_VA;
               B_End   : constant Unsigned_64 := B_Start + S.Bindings (B).Bytes;
            begin
               if GPU_VA >= B_Start and then GPU_VA + Bytes <= B_End then
                  for I in BO_Slot loop
                     if S.BOs (I).In_Use and then S.BOs (I).Owner_Tag = Session_Tag
                       and then S.BOs (I).Handle = S.Bindings (B).BO_Handle
                     then
                        BO_Idx       := I;
                        Offset_In_BO := S.Bindings (B).BO_Offset + (GPU_VA - B_Start);
                        return;
                     end if;
                  end loop;
               end if;
            end;
         end if;
      end loop;
   end Lookup_Bound_Batch;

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
   is
      Sess   : constant Natural := Find_Active_Session (S, Session_Tag);
      Src_BO : Natural := 0;
      Free_E : Natural := 0;
   begin
      Exp_Slot  := 0;
      Export_ID := 0;
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if not S.Info.Ready then
         Status := Status_Unavailable;
         return;
      end if;
      if BO_Handle = 0 or else Width = 0 or else Height = 0
        or else Pitch_Bytes = 0 or else Tiling > Surface_Tiling_64KB_R_X_DCC
        or else (Token_Lo = 0 and then Token_Hi = 0)
      then
         Status := Status_Bad_Request;
         return;
      end if;

      for I in BO_Slot loop
         if S.BOs (I).In_Use and then S.BOs (I).Owner_Tag = Session_Tag
           and then S.BOs (I).Handle = BO_Handle
         then
            Src_BO := I;
            exit;
         end if;
      end loop;
      if Src_BO = 0 then
         Status := Status_Bad_Request;
         return;
      end if;
      --  Cannot re-export a scanout slot or an imported alias BO.
      if S.BOs (Src_BO).Scanout_Slot /= 0 or else S.BOs (Src_BO).Imported_Slot /= 0 then
         Status := Status_Denied;
         return;
      end if;

      --  If this BO is already exported, refresh its metadata & fence in-place.
      if S.BOs (Src_BO).Exported_Slot in Export_Slot then
         declare
            E : constant Export_Slot := S.BOs (Src_BO).Exported_Slot;
         begin
            if S.Exports (E).In_Use and then S.Exports (E).Owner_Tag = Session_Tag
              and then S.Exports (E).Source_BO_Handle = BO_Handle
              and then S.Exports (E).Export_ID /= 0
            then
               S.Exports (E).Width          := Width;
               S.Exports (E).Height         := Height;
               S.Exports (E).Pitch_Bytes    := Pitch_Bytes;
               S.Exports (E).Format_Code    := Format_Code;
               S.Exports (E).Tiling         := Tiling;
               S.Exports (E).Signal_Fence   := Signal_Fence;
               S.Exports (E).Exporter_Alive := True;
               Exp_Slot  := E;
               Export_ID := S.Exports (E).Export_ID;
               Status    := Status_OK;
               return;
            end if;
         end;
      end if;

      for E in Export_Slot loop
         if not S.Exports (E).In_Use then
            Free_E := E;
            exit;
         end if;
      end loop;
      if Free_E = 0 then
         Status := Status_Unavailable;
         return;
      end if;

      if S.Next_Export_ID = 0 then
         S.Next_Export_ID := 1;
      end if;
      Export_ID := S.Next_Export_ID;
      if S.Next_Export_ID < Unsigned_32'Last then
         S.Next_Export_ID := S.Next_Export_ID + 1;
      else
         S.Next_Export_ID := 1;
      end if;

      S.Exports (Free_E) :=
        (In_Use           => True,
         Export_ID        => Export_ID,
         Owner_Tag        => Session_Tag,
         Source_BO_Handle => BO_Handle,
         Token_Lo         => Token_Lo,
         Token_Hi         => Token_Hi,
         Bytes            => S.BOs (Src_BO).Bytes,
         Width            => Width,
         Height           => Height,
         Pitch_Bytes      => Pitch_Bytes,
         Format_Code      => Format_Code,
         Tiling           => Tiling,
         Signal_Fence     => Signal_Fence,
         VRAM_Backed      => S.BOs (Src_BO).VRAM_Allocated,
         VRAM_First       => S.BOs (Src_BO).VRAM_First,
         VRAM_Chunks      => S.BOs (Src_BO).VRAM_Chunks,
         VRAM_Offset      => S.BOs (Src_BO).VRAM_Offset,
         Sysmem_Start     => Sysmem_Start,
         Sysmem_Pages     => Sysmem_Pages,
         Active_Imports   => 0,
         Exporter_Alive   => True);
      S.BOs (Src_BO).Exported_Slot := Free_E;
      Exp_Slot := Free_E;
      Status   := Status_OK;
   end Export_Surface;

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
   is
      Sess   : constant Natural := Find_Active_Session (S, Session_Tag);
      Found  : Natural := 0;
      Free_B : Natural := 0;
   begin
      BO_Idx   := 0;
      Exp_Slot := 0;
      Handle   := 0;
      Bytes    := 0;
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if not S.Info.Ready then
         Status := Status_Unavailable;
         return;
      end if;
      if Export_ID = 0 or else (Token_Lo = 0 and then Token_Hi = 0) then
         Status := Status_Bad_Request;
         return;
      end if;

      for E in Export_Slot loop
         if S.Exports (E).In_Use and then S.Exports (E).Export_ID = Export_ID then
            Found := E;
            exit;
         end if;
      end loop;
      if Found = 0
        or else not S.Exports (Found).Exporter_Alive
        or else S.Exports (Found).Token_Lo /= Token_Lo
        or else S.Exports (Found).Token_Hi /= Token_Hi
      then
         Status := Status_Denied;
         return;
      end if;
      if S.BO_Count = Max_BOs or else S.Exports (Found).Active_Imports = Natural'Last then
         Status := Status_Unavailable;
         return;
      end if;
      for I in BO_Slot loop
         if not S.BOs (I).In_Use then
            Free_B := I;
            exit;
         end if;
      end loop;
      if Free_B = 0 then
         Status := Status_Unavailable;
         return;
      end if;

      if S.Next_BO_Handle = 0 then
         S.Next_BO_Handle := 1;
      end if;
      Handle := S.Next_BO_Handle;
      if S.Next_BO_Handle < Unsigned_32'Last then
         S.Next_BO_Handle := S.Next_BO_Handle + 1;
      else
         S.Next_BO_Handle := 1;
      end if;

      S.BOs (Free_B) :=
        (In_Use         => True,
         Handle         => Handle,
         Owner_Tag      => Session_Tag,
         Bytes          => S.Exports (Found).Bytes,
         VRAM_Allocated => S.Exports (Found).VRAM_Backed,
         VRAM_First     => 0,
         VRAM_Chunks    => 0,
         VRAM_Offset    => S.Exports (Found).VRAM_Offset,
         Scanout_Slot   => 0,
         Exported_Slot  => 0,
         Imported_Slot  => Found,
         Map_Count      => 0);
      S.BO_Count := S.BO_Count + 1;
      S.Exports (Found).Active_Imports := S.Exports (Found).Active_Imports + 1;
      BO_Idx   := Free_B;
      Exp_Slot := Found;
      Bytes    := S.Exports (Found).Bytes;
      Status   := Status_OK;
   end Import_Surface;

   procedure Release_Export
     (S           : in out Service_State;
      Session_Tag : Unsigned_64;
      Export_ID   : Unsigned_32;
      Status      : out Unsigned_64)
   is
      Sess : constant Natural := Find_Active_Session (S, Session_Tag);
   begin
      if Sess = 0 then
         Status := Status_Denied;
         return;
      end if;
      if Export_ID = 0 then
         Status := Status_Bad_Request;
         return;
      end if;
      for E in Export_Slot loop
         if S.Exports (E).In_Use
           and then S.Exports (E).Export_ID = Export_ID
           and then S.Exports (E).Owner_Tag = Session_Tag
         then
            --  Zero the 128-bit capability token so no future Import_Surface
            --  call can attach, while keeping Exporter_Alive intact until the
            --  exporter closes its BO.
            S.Exports (E).Token_Lo := 0;
            S.Exports (E).Token_Hi := 0;
            Status := Status_OK;
            return;
         end if;
      end loop;
      Status := Status_Bad_Request;
   end Release_Export;
end Radeon_GPU_Render_Service;
