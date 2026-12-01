-- W11's broken variants (S3A-PATH2.md section 8):
--   Late_Clear      (a) Unmap clears h's slot in a later hold than its Detach;
--   Uncovered       (b) Finalize frees the record before a covering round;
--   No_Life_Check   (c) Map_Done writes the record without its life check;
--   Double_Cancel   (d) Map_Done cancels Unbound without claiming it;
--   Rollback_Reuse  (e) the rollback checks only that h's slot is set;
--   Record_First    (f) an install records its chunk, then its table
--                       allocation fails;
--   Keep_Installing (g) Detach leaves an Installing mapping Installing.
package W11_Sibling_Map.Broken with SPARK_Mode => Off is
   type Variant is
     (Late_Clear, Uncovered, No_Life_Check, Double_Cancel, Rollback_Reuse, Record_First,
      Keep_Installing);
   generic
      V : Variant;
   function Enabled (S : State; T : Step) return Boolean;
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W11_Sibling_Map.Broken;
