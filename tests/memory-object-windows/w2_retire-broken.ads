-- W2's broken variants (see W2_Retire's header). No_Epoch finalizes as soon
-- as its edits are done, with no covering round; No_Rehome keeps a swapped
-- mapping on its object; Own_Flush finalizes only after the holder's own
-- flush of its edits.
package W2_Retire.Broken with SPARK_Mode => Off is
   type Variant is (No_Epoch, No_Rehome, Own_Flush);
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W2_Retire.Broken;
