------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Kernel_Upgrade_State body (SPARK-proved).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Kernel_Upgrade_State with SPARK_Mode is

   procedure Stage
     (M          : in out Machine;
      Phys_Base  : Unsigned_64;
      Size_Bytes : Unsigned_64;
      Entry_Virt : Unsigned_64;
      Outcome    : out Transition_Outcome;
      Link_Phys  : Unsigned_64 := Link_Phys_Base)
   is
   begin
      if M.Phase not in Idle | Awaiting_Confirm then
         Outcome := Invalid_Phase;
         return;
      end if;
      if Link_Phys < Link_Phys_Base
        or else (Link_Phys mod Page_Bytes) /= 0
        or else not Valid_Span (Phys_Base, Size_Bytes, Link_Phys)
        or else Entry_Virt = 0
      then
         Outcome := Invalid_Layout;
         return;
      end if;
      if M.Swap_Generation = Unsigned_64'Last then
         Outcome := Generation_Saturated;
         return;
      end if;

      M.Return_To_Confirm := (M.Phase = Awaiting_Confirm);
      M.Phase             := Staged;
      M.Staged_Link_Phys  := Link_Phys;
      M.Staged_Phys_Base  := Phys_Base;
      M.Staged_Bytes      := Size_Bytes;
      M.Staged_Entry_Virt := Entry_Virt;
      M.Staged_Phys_Delta := Phys_Base - Link_Phys;
      Outcome             := OK;
   end Stage;

   procedure Abort_Stage
     (M             : in out Machine;
      Released_Base : out Unsigned_64;
      Released_Size : out Unsigned_64;
      Outcome       : out Transition_Outcome)
   is
   begin
      Released_Base := 0;
      Released_Size := 0;
      if M.Phase /= Staged then
         Outcome := Invalid_Phase;
         return;
      end if;

      Released_Base       := M.Staged_Phys_Base;
      Released_Size       := M.Staged_Bytes;
      M.Staged_Link_Phys  := Link_Phys_Base;
      M.Staged_Phys_Base  := 0;
      M.Staged_Bytes      := 0;
      M.Staged_Entry_Virt := 0;
      M.Staged_Phys_Delta := 0;
      if M.Return_To_Confirm then
         M.Phase             := Awaiting_Confirm;
         M.Return_To_Confirm := False;
      else
         M.Phase := Idle;
      end if;
      Outcome := OK;
   end Abort_Stage;

   procedure Begin_Quiesce
     (M       : in out Machine;
      Outcome : out Transition_Outcome)
   is
   begin
      if M.Phase /= Staged then
         Outcome := Invalid_Phase;
         return;
      end if;
      M.Phase := Quiescing;
      Outcome := OK;
   end Begin_Quiesce;

   procedure Begin_Cutover
     (M       : in out Machine;
      Outcome : out Transition_Outcome)
   is
   begin
      if M.Phase /= Quiescing then
         Outcome := Invalid_Phase;
         return;
      end if;
      M.Phase := Committing;
      Outcome := OK;
   end Begin_Cutover;

   procedure Abort_Pre_Resume
     (M       : in out Machine;
      Outcome : out Transition_Outcome)
   is
   begin
      if M.Phase not in Quiescing | Committing then
         Outcome := Invalid_Phase;
         return;
      end if;
      M.Phase := Staged;
      Outcome := OK;
   end Abort_Pre_Resume;

   procedure Enter_New_Kernel
     (M             : out Machine;
      Prev_Gen      : Unsigned_64;
      Old_Phys_Base : Unsigned_64;
      Old_Bytes     : Unsigned_64;
      Outcome       : out Transition_Outcome)
   is
   begin
      M := Initial_Machine;
      if Prev_Gen = Unsigned_64'Last then
         Outcome := Generation_Saturated;
         return;
      end if;
      if not Valid_Span (Old_Phys_Base, Old_Bytes) then
         Outcome := Invalid_Layout;
         return;
      end if;

      M.Phase                := Awaiting_Confirm;
      M.Swap_Generation      := Prev_Gen + 1;
      M.Old_Kernel_Retained  := True;
      M.Old_Kernel_Phys_Base := Old_Phys_Base;
      M.Old_Kernel_Bytes     := Old_Bytes;
      M.Return_To_Confirm    := False;
      Outcome                := OK;
   end Enter_New_Kernel;

   procedure Confirm_Healthy
     (M             : in out Machine;
      Generation    : Unsigned_64;
      Reclaim_Old   : out Boolean;
      Reclaim_Base  : out Unsigned_64;
      Reclaim_Bytes : out Unsigned_64;
      Outcome       : out Transition_Outcome)
   is
   begin
      Reclaim_Old   := False;
      Reclaim_Base  := 0;
      Reclaim_Bytes := 0;
      if M.Phase /= Awaiting_Confirm then
         Outcome := Invalid_Phase;
         return;
      end if;
      if Generation /= M.Swap_Generation then
         Outcome := Generation_Mismatch;
         return;
      end if;

      Reclaim_Old            := M.Old_Kernel_Retained;
      Reclaim_Base           := M.Old_Kernel_Phys_Base;
      Reclaim_Bytes          := M.Old_Kernel_Bytes;
      M.Old_Kernel_Retained  := False;
      M.Old_Kernel_Phys_Base := 0;
      M.Old_Kernel_Bytes     := 0;
      M.Return_To_Confirm    := False;
      M.Phase                := Idle;
      Outcome                := OK;
   end Confirm_Healthy;

end Kernel_Upgrade_State;
