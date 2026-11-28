-- W4's broken variants. Blind_Count: the meeting counts the copy without
-- checking its generation. Saturating: Revoke may reach the generation
-- limit, End then cannot advance it, and "current" omits the Live test
-- (start from Saturating_Initial).
package W4_Copy_Count.Broken with SPARK_Mode => Off is
   type Variant is (Blind_Count, Saturating);
   Saturating_Initial : constant State := (Initial with delta Gen_Only => True);
   generic
      V : Variant;
   function Enabled (S : State; T : Step) return Boolean;
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W4_Copy_Count.Broken;
