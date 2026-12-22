------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of VirtIO-GPU Venus render-session controller, hostmem
--  allocator, and resource ledger.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Virtio_GPU_Venus is

   function Bit_Set (Bits : Page_Bitmap; Page : Natural) return Boolean is
      Byte_Idx : constant Natural := Page / 8;
      Bit_Mask : constant Unsigned_8 := Shift_Left (Unsigned_8'(1), Page mod 8);
   begin
      return (Bits (Byte_Idx) and Bit_Mask) /= 0;
   end Bit_Set;

   procedure Set_Bit (Bits : in out Page_Bitmap; Page : Natural; Used : Boolean) is
      Byte_Idx : constant Natural := Page / 8;
      Bit_Mask : constant Unsigned_8 := Shift_Left (Unsigned_8'(1), Page mod 8);
   begin
      if Used then
         Bits (Byte_Idx) := Bits (Byte_Idx) or Bit_Mask;
      else
         Bits (Byte_Idx) := Bits (Byte_Idx) and not Bit_Mask;
      end if;
   end Set_Bit;

   procedure Init
     (S             : out State;
      Hostmem_Phys  : Unsigned_64;
      Hostmem_Bytes : Unsigned_64)
   is
      Pages_U64 : constant Unsigned_64 := Hostmem_Bytes / Page_Bytes;
   begin
      S.Ready := False;
      S.Hostmem_Phys := Hostmem_Phys;
      S.Hostmem_Bytes := Hostmem_Bytes;
      S.Hostmem_Page_Limit :=
        Natural (Unsigned_64'Min (Pages_U64, Unsigned_64 (Max_Hostmem_Pages)));
      S.Hostmem_Used_Pages := 0;
      for I in S.Hostmem_Bits'Range loop
         S.Hostmem_Bits (I) := 0;
      end loop;
      S.Capset_Max_Version := 0;
      S.Capset_Size := 0;
      for I in S.Capset_Data'Range loop
         S.Capset_Data (I) := 0;
      end loop;
      S.Next_Tag := Tag_Base + 1;
      S.Next_Res_Id := 1_000;
      S.Next_Ctx_Id := 1;
      S.Exclusive_Owner := 0;
      S.Exclusive_Token := No_Lease_Token;
      for I in Session_Slot loop
         S.Sessions (I) := (others => <>);
      end loop;
      for I in Resource_Slot loop
         S.Resources (I) := (others => <>);
      end loop;
   end Init;

   function Find_Active_Session (S : State; Tag : Unsigned_64) return Natural is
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

   function Find_Any_Session (S : State; Tag : Unsigned_64) return Natural is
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

   procedure Handle_Control
     (S               : in out State;
      Request         : Words;
      Response        : out Words;
      Aborted_Session : out Natural)
   is
      Ver : constant Unsigned_64 := Request (0);
      Id  : constant Unsigned_64 := Request (1);
      Tag : constant Unsigned_64 := Request (2);
      Op  : constant Unsigned_64 := Request (3);
   begin
      Response := [Status_Bad_Request, 1, 0, 0];
      Aborted_Session := 0;
      if Ver /= 1 then
         return;
      end if;

      if Op = Ctrl_Reserve then
         if Tag /= 0 or else Id = 0 then
            return;
         end if;
         if not S.Ready then
            Response := [Status_Unavailable, 1, 0, 0];
            return;
         end if;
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
         if not S.Ready then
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
            Response := [Status_OK, 1, Tag, 0];
         end;

      elsif Op = Ctrl_Abort then
         declare
            Idx : constant Natural := Find_Any_Session (S, Tag);
         begin
            if Idx /= 0 then
               Aborted_Session := Idx;
               if S.Exclusive_Owner = Idx then
                  S.Exclusive_Owner := 0;
               end if;
               S.Sessions (Idx).Phase := Slot_Retired;
               S.Sessions (Idx).Charged_Bytes := 0;
            end if;
            Response := [Status_OK, 1, Tag, 0];
         end;
      end if;
   end Handle_Control;

   function Handle_Device_Query
     (S           : State;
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
            --  Identity: VirtIO vendor=0x1AF4, device=0x1050, rev=0, features=1 (Venus).
            declare
               Id_Word : constant Unsigned_64 :=
                 Unsigned_64'(16#1AF4#) or Shift_Left (Unsigned_64'(16#1050#), 16);
            begin
               return [Status_OK, 1, Id_Word, 1];
            end;
         when 1 =>
            return [Status_OK, 1, 1, 1];
         when 2 =>
            return [Status_OK, 1, 1_000_000_000, 0];
         when 3 =>
            --  CUBIT_GPU_MEMORY_OWNED_WB_COHERENT = 2.
            return [Status_OK, 1, 2, 0];
         when others =>
            return [Status_Bad_Request, 1, 0, 0];
      end case;
   end Handle_Device_Query;

   procedure Alloc_Hostmem
     (S          : in out State;
      Pages      : Natural;
      OK         : out Boolean;
      First_Page : out Natural)
   is
      Run_Start : Natural := 0;
      Run_Len   : Natural := 0;
   begin
      OK := False;
      First_Page := 0;
      if Pages = 0 or else Pages > S.Hostmem_Page_Limit then
         return;
      end if;
      for P in 0 .. S.Hostmem_Page_Limit - 1 loop
         if not Bit_Set (S.Hostmem_Bits, P) then
            if Run_Len = 0 then
               Run_Start := P;
            end if;
            Run_Len := Run_Len + 1;
            if Run_Len = Pages then
               for K in Run_Start .. P loop
                  Set_Bit (S.Hostmem_Bits, K, True);
               end loop;
               S.Hostmem_Used_Pages := S.Hostmem_Used_Pages + Pages;
               OK := True;
               First_Page := Run_Start;
               return;
            end if;
         else
            Run_Len := 0;
         end if;
      end loop;
   end Alloc_Hostmem;

   procedure Free_Hostmem
     (S          : in out State;
      First_Page : Natural;
      Pages      : Natural)
   is
   begin
      if Pages = 0 or else First_Page >= S.Hostmem_Page_Limit then
         return;
      end if;
      declare
         Last_Page : constant Natural :=
           Natural'Min (S.Hostmem_Page_Limit - 1, First_Page + Pages - 1);
      begin
         for P in First_Page .. Last_Page loop
            if Bit_Set (S.Hostmem_Bits, P) then
               Set_Bit (S.Hostmem_Bits, P, False);
               if S.Hostmem_Used_Pages > 0 then
                  S.Hostmem_Used_Pages := S.Hostmem_Used_Pages - 1;
               end if;
            end if;
         end loop;
      end;
   end Free_Hostmem;

   procedure Alloc_Resource
     (S             : in out State;
      Session       : Session_Slot;
      Ctx_Id        : Unsigned_32;
      Blob_Flags    : Unsigned_32;
      Aligned_Bytes : Unsigned_64;
      OK            : out Boolean;
      Slot          : out Natural;
      Res_Id        : out Unsigned_32)
   is
   begin
      OK := False;
      Slot := 0;
      Res_Id := 0;
      for I in Resource_Slot loop
         if not S.Resources (I).In_Use then
            declare
               Assigned : constant Unsigned_32 := S.Next_Res_Id;
            begin
               S.Next_Res_Id :=
                 (if S.Next_Res_Id = Unsigned_32'Last then 1_000 else S.Next_Res_Id + 1);
               S.Resources (I) :=
                 (In_Use        => True,
                  Res_Id        => Assigned,
                  Owner_Session => Session,
                  Ctx_Id        => Ctx_Id,
                  Blob_Flags    => Blob_Flags,
                  Aligned_Bytes => Aligned_Bytes,
                  others        => <>);
               OK := True;
               Slot := I;
               Res_Id := Assigned;
               return;
            end;
         end if;
      end loop;
   end Alloc_Resource;

   function Find_Resource
     (S       : State;
      Session : Session_Slot;
      Res_Id  : Unsigned_32) return Natural
   is
   begin
      if Res_Id = 0 then
         return 0;
      end if;
      for I in Resource_Slot loop
         if S.Resources (I).In_Use
           and then S.Resources (I).Owner_Session = Session
           and then S.Resources (I).Res_Id = Res_Id
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Resource;

   procedure Release_Exclusive_If_Owner
     (S       : in out State;
      Session : Session_Slot)
   is
   begin
      if S.Exclusive_Owner = Session then
         S.Exclusive_Owner := 0;
      end if;
   end Release_Exclusive_If_Owner;

   function Other_Active_Sessions
     (S       : State;
      Session : Session_Slot) return Natural
   is
      Count : Natural := 0;
   begin
      for I in Session_Slot loop
         if I /= Session and then S.Sessions (I).Phase = Slot_Active then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Other_Active_Sessions;

   procedure Grant_Exclusive_Lease
     (S       : in out State;
      Session : Session_Slot;
      Token   : out Exclusive_Lease_Token)
   is
   begin
      S.Exclusive_Owner := Session;
      if S.Exclusive_Token = Exclusive_Lease_Token'Last then
         S.Exclusive_Token := 1;
      else
         S.Exclusive_Token := S.Exclusive_Token + 1;
      end if;
      Token := S.Exclusive_Token;
   end Grant_Exclusive_Lease;

end Virtio_GPU_Venus;
