-------------------------------------------------------------------------------
--  CuBit Models Library — SPARK-Proved Exclusive GPU Shielding Policy (Body)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Models.GPU_Shield with SPARK_Mode => On is

   function Plan_Execution (Inp : Shield_Policy_Input) return Execution_Plan is
   begin
      if not Inp.GPU_Device_Ready
        or else not Inp.Model_On_GPU
        or else Inp.GPU_Quarantined
      then
         return (Mode                      => CPU_Only,
                 Need_Exclusive_Lease      => False,
                 Must_Scrub_Before_Release => False);
      end if;

      if Inp.Mode_Shielded then
         if Inp.Exclusive_Lease_Capable then
            return (Mode                      => Exclusive_Shielded_GPU,
                    Need_Exclusive_Lease      => True,
                    Must_Scrub_Before_Release => True);
         else
            --  Fail closed: never execute Local_Shielded on a shared GPU.
            return (Mode                      => CPU_Only,
                    Need_Exclusive_Lease      => False,
                    Must_Scrub_Before_Release => False);
         end if;
      end if;

      return (Mode                      => Shared_GPU,
              Need_Exclusive_Lease      => False,
              Must_Scrub_Before_Release => False);
   end Plan_Execution;

   function Commit_Execution
     (Plan  : Execution_Plan;
      Lease : Lease_State) return GPU_Access_Mode
   is
   begin
      if Plan.Need_Exclusive_Lease then
         if Lease.Phase = Phase_Lease_Held and then Lease.Token /= No_Lease_Token then
            return Exclusive_Shielded_GPU;
         else
            return CPU_Only;
         end if;
      end if;
      return Plan.Mode;
   end Commit_Execution;

   procedure Record_Lease_Acquired
     (S     : in out Lease_State;
      Token : Exclusive_Lease_Token)
   is
   begin
      S := (Phase => Phase_Lease_Held, Token => Token, Scrub_Completed => False);
   end Record_Lease_Acquired;

   procedure Record_Scrub_Completed (S : in out Lease_State) is
   begin
      S.Phase := Phase_Scrubbed;
      S.Scrub_Completed := True;
   end Record_Scrub_Completed;

   procedure Record_Lease_Released (S : in out Lease_State) is
   begin
      S := (Phase => Phase_Idle, Token => No_Lease_Token, Scrub_Completed => False);
   end Record_Lease_Released;

   procedure Record_Fault (S : out Lease_State) is
   begin
      S := (Phase => Phase_Faulted, Token => No_Lease_Token, Scrub_Completed => False);
   end Record_Fault;

end Models.GPU_Shield;
