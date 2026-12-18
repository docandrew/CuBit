------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK implementation of the triple-buffered mailbox flip queue.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_Flip_Queue with SPARK_Mode is
   procedure Activate (State : out Queue_State) is
   begin
      State := (Ready => True, others => <>);
   end Activate;

   procedure Fault (State : in out Queue_State) is
   begin
      State.Ready := False;
      State.Owed  := False;
   end Fault;

   procedure Submit
     (State      : in out Queue_State;
      Target     : Buffer_Index;
      Now_Us     : Unsigned_64;
      Outcome    : out Submit_Outcome;
      Superseded : out Boolean)
   is
   begin
      Superseded := False;
      if not State.Ready then
         Outcome := Not_Ready;
         return;
      end if;
      if State.Has_Shown and then Target = State.Shown then
         Outcome := Buffer_Shown;
         return;
      end if;
      if State.Owed then
         Superseded := True;
         if State.Superseded_Count < Unsigned_64'Last then
            State.Superseded_Count := State.Superseded_Count + 1;
         end if;
      end if;
      State.Owed         := True;
      State.Armed_Slot   := Target;
      State.Submitted_Us := Now_Us;
      Outcome            := Armed;
   end Submit;

   procedure Complete
     (State    : in out Queue_State;
      From_IRQ : Boolean;
      Latched  : out Buffer_Index)
   is
   begin
      Latched         := State.Armed_Slot;
      State.Shown     := State.Armed_Slot;
      State.Has_Shown := True;
      State.Owed      := False;
      if State.Total_Flips < Unsigned_64'Last then
         State.Total_Flips := State.Total_Flips + 1;
      end if;
      if From_IRQ then
         if State.IRQ_Completions < Unsigned_64'Last then
            State.IRQ_Completions := State.IRQ_Completions + 1;
         end if;
      else
         if State.Poll_Completions < Unsigned_64'Last then
            State.Poll_Completions := State.Poll_Completions + 1;
         end if;
      end if;
   end Complete;

   procedure Cancel_Stalled (State : in out Queue_State) is
   begin
      State.Owed := False;
   end Cancel_Stalled;
end Radeon_GPU_Flip_Queue;
