-- W9's broken variants. Free_Then_Advance: a window between a frame's free
-- and the cursor's advance, so a kill there leaves the freed frame recorded
-- and the exit's resume frees it again. Created_First: the exit runs step
-- (3), the created list, before step (1), treating an in-flight record as a
-- created Active one and freeing all its Pages.
package W9_Kill_Inflight.Broken with SPARK_Mode => Off is
   type Variant is (Free_Then_Advance, Created_First);
   generic
      V : Variant;
   function Enabled (S : State; T : Step) return Boolean;
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W9_Kill_Inflight.Broken;
