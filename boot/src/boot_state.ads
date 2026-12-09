------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved atomic generation boot-counter & automatic rollback state
--  machine stored in /EFI/CUBIT/STATE.CCL (BOOT-001.3).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Boot_State with SPARK_Mode, Pure is

   Max_State_Bytes : constant := 1024;
   Max_Tries       : constant Unsigned_32 := 5;

   type State_Record is record
      Current          : Unsigned_32 := 1;
      Pending          : Unsigned_32 := 0;
      Tries            : Unsigned_32 := 0;
      Rolled_Back_From : Unsigned_32 := 0;
   end record;

   function Valid_State (S : State_Record) return Boolean is
     (S.Current > 0
      and then S.Tries <= Max_Tries
      and then (if S.Pending = 0 then S.Tries = 0));

   type Boot_Decision is
     (Normal_Current,
      Trying_Pending,
      Rolled_Back);

   function Decision_Image (D : Boot_Decision) return String is
     (case D is
        when Normal_Current => "normal",
        when Trying_Pending => "trying-pending",
        when Rolled_Back    => "rolled-back");

   --  Pure boot-time transition:
   --    * Pending > 0 and Tries > 0 -> boot Pending, decrement Tries, persist.
   --    * Pending > 0 and Tries = 0 -> previous trial failed to commit healthy;
   --      clear Pending, record Rolled_Back_From, persist, and boot Current.
   --    * Pending = 0 -> boot Current (no write needed).
   procedure Advance_On_Boot
     (Before      : State_Record;
      After       : out State_Record;
      Selected    : out Unsigned_32;
      Decision    : out Boot_Decision;
      Needs_Write : out Boolean)
   with Pre  => Valid_State (Before),
        Post => Valid_State (After)
                and then Selected > 0
                and then After.Current = Before.Current
                and then (if Before.Pending = 0 then
                            Decision = Normal_Current
                            and then Selected = Before.Current
                            and then not Needs_Write
                            and then After = Before
                          elsif Before.Tries > 0 then
                            Decision = Trying_Pending
                            and then Selected = Before.Pending
                            and then Needs_Write
                            and then After.Pending = Before.Pending
                            and then After.Tries = Before.Tries - 1
                          else
                            Decision = Rolled_Back
                            and then Selected = Before.Current
                            and then Needs_Write
                            and then After.Pending = 0
                            and then After.Tries = 0
                            and then After.Rolled_Back_From = Before.Pending);

   --  Called by CuBit userspace once the booted generation confirms healthy.
   function Confirm_Healthy (Before : State_Record) return State_Record
   with Pre  => Valid_State (Before),
        Post => Valid_State (Confirm_Healthy'Result)
                and then Confirm_Healthy'Result.Pending = 0
                and then Confirm_Healthy'Result.Tries = 0
                and then (if Before.Pending > 0 then
                            Confirm_Healthy'Result.Current = Before.Pending
                          else
                            Confirm_Healthy'Result.Current = Before.Current);

   --  Parse declarative (cubit-boot-state v1 ...) from /EFI/CUBIT/STATE.CCL.
   procedure Parse
     (Source : String;
      State  : out State_Record;
      OK     : out Boolean)
   with Pre  => Source'First = 1 and then Source'Length <= Max_State_Bytes,
        Post => (if OK then Valid_State (State));

   --  Format State into deterministic CCL text for writing back to the ESP.
   procedure Format
     (State  : State_Record;
      Output : out String;
      Length : out Natural)
   with Pre  => Valid_State (State)
                and then Output'First = 1
                and then Output'Length >= 256
                and then Output'Length <= Max_State_Bytes,
        Post => Length in 1 .. Output'Length;

end Boot_State;
