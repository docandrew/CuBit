-- W5's broken variants. Split_Adopt: the object's count and the ledger
-- first, the table's Replace in a later hold (if the entry is still there).
-- Split_Map: the mapping is counted (and installed) first, the slot bound
-- in a later hold.
package W5_Handle_Update.Broken with SPARK_Mode => Off is
   type Variant is (Split_Adopt, Split_Map);
   generic
      V : Variant;
   function Enabled (S : State; T : Step) return Boolean;
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W5_Handle_Update.Broken;
