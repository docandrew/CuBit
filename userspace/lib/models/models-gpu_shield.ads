-------------------------------------------------------------------------------
--  CuBit Models Library — SPARK-Proved Exclusive GPU Shielding Policy
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK state machine and decision policy enforcing Exclusive GPU
--  Shielding for Local_Shielded Trust Domains:
--    1. A Local_Shielded inference request NEVER executes on a shared GPU.
--    2. GPU execution for a shielded domain requires BOTH driver exclusive-
--       lease support AND an active non-zero Exclusive_Lease_Token.
--    3. Transitioning a shielded lease from Lease_Held -> Lease_Released is
--       ONLY permitted after LDS/shared-memory + VRAM/KV scrub completes.
--    4. Any lease refusal, fault, or missing driver support fails closed to
--       shielded CPU inference.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package Models.GPU_Shield with SPARK_Mode => On is

   --  Distinct strong type for driver-issued exclusive GPU lease tokens.
   type Exclusive_Lease_Token is new Interfaces.Unsigned_64;
   No_Lease_Token : constant Exclusive_Lease_Token := 0;

   type GPU_Access_Mode is
     (CPU_Only,
      Shared_GPU,
      Exclusive_Shielded_GPU);

   type Shield_Phase is
     (Phase_Idle,
      Phase_Lease_Held,
      Phase_Scrubbed,
      Phase_Faulted);

   type Shield_Policy_Input is record
      GPU_Device_Ready        : Boolean := False;
      Model_On_GPU            : Boolean := False;
      GPU_Quarantined         : Boolean := False;
      Mode_Shielded           : Boolean := False;
      Exclusive_Lease_Capable : Boolean := False;
   end record;

   type Execution_Plan is record
      Mode                      : GPU_Access_Mode := CPU_Only;
      Need_Exclusive_Lease      : Boolean         := False;
      Must_Scrub_Before_Release : Boolean         := False;
   end record;

   type Lease_State is record
      Phase           : Shield_Phase          := Phase_Idle;
      Token           : Exclusive_Lease_Token := No_Lease_Token;
      Scrub_Completed : Boolean               := False;
   end record;

   function Initial_Lease return Lease_State is
     ((Phase => Phase_Idle, Token => No_Lease_Token, Scrub_Completed => False));

   function Is_Valid (S : Lease_State) return Boolean is
     ((case S.Phase is
         when Phase_Idle     => S.Token = No_Lease_Token and then not S.Scrub_Completed,
         when Phase_Lease_Held => S.Token /= No_Lease_Token and then not S.Scrub_Completed,
         when Phase_Scrubbed => S.Token /= No_Lease_Token and then S.Scrub_Completed,
         when Phase_Faulted  => S.Token = No_Lease_Token));

   --  Plan execution mode before attempting a lease acquire.
   --  Proved safety property: Mode_Shielded NEVER selects Shared_GPU.
   function Plan_Execution (Inp : Shield_Policy_Input) return Execution_Plan
     with Post =>
       (if Inp.Mode_Shielded then
          Plan_Execution'Result.Mode /= Shared_GPU
          and then (if Plan_Execution'Result.Mode = Exclusive_Shielded_GPU then
                      Inp.GPU_Device_Ready
                      and then Inp.Model_On_GPU
                      and then not Inp.GPU_Quarantined
                      and then Inp.Exclusive_Lease_Capable
                      and then Plan_Execution'Result.Need_Exclusive_Lease
                      and then Plan_Execution'Result.Must_Scrub_Before_Release)
        else
          Plan_Execution'Result.Mode /= Exclusive_Shielded_GPU
          and then not Plan_Execution'Result.Need_Exclusive_Lease);

   --  Commit final execution mode after exclusive lease acquisition attempt.
   --  Proved fail-closed invariant: if shielded lease was not acquired,
   --  execution MUST fall back to CPU_Only.
   function Commit_Execution
     (Plan           : Execution_Plan;
      Lease          : Lease_State) return GPU_Access_Mode
     with Pre  => Is_Valid (Lease),
          Post =>
            (if Plan.Need_Exclusive_Lease then
               (if Lease.Phase = Phase_Lease_Held and then Lease.Token /= No_Lease_Token then
                  Commit_Execution'Result = Exclusive_Shielded_GPU
                else
                  Commit_Execution'Result = CPU_Only)
             else
               Commit_Execution'Result = Plan.Mode);

   --  Record successful exclusive lease acquisition from the GPU driver.
   procedure Record_Lease_Acquired
     (S     : in out Lease_State;
      Token : Exclusive_Lease_Token)
     with Pre  => Is_Valid (S) and then S.Phase = Phase_Idle and then Token /= No_Lease_Token,
          Post => Is_Valid (S) and then S.Phase = Phase_Lease_Held and then S.Token = Token;

   --  Record completion of LDS/shared-memory + VRAM/KV scrub + vkQueueWaitIdle.
   procedure Record_Scrub_Completed (S : in out Lease_State)
     with Pre  => Is_Valid (S) and then S.Phase = Phase_Lease_Held,
          Post => Is_Valid (S) and then S.Phase = Phase_Scrubbed and then S.Scrub_Completed;

   --  Proved release precondition: caller CANNOT release a shielded lease
   --  until Record_Scrub_Completed has transitioned Phase_Lease_Held -> Phase_Scrubbed.
   procedure Record_Lease_Released (S : in out Lease_State)
     with Pre  => Is_Valid (S) and then S.Phase = Phase_Scrubbed and then S.Scrub_Completed,
          Post => Is_Valid (S) and then S.Phase = Phase_Idle and then S.Token = No_Lease_Token;

   --  Emergency quarantine on device loss / fatal error.
   procedure Record_Fault (S : out Lease_State)
     with Post => Is_Valid (S) and then S.Phase = Phase_Faulted and then S.Token = No_Lease_Token;

end Models.GPU_Shield;
