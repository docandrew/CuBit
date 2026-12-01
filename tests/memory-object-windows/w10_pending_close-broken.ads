-- W10's broken variants. No_Record: the drop records nothing and Finish ends
-- the object after it. Late_Clear: Finish ends the object and clears the
-- record in a later stretch.
package W10_Pending_Close.Broken with SPARK_Mode => Off is
   type Variant is (No_Record, Late_Clear);
   generic
      V : Variant;
   function Enabled (S : State; T : Step) return Boolean;
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W10_Pending_Close.Broken;
