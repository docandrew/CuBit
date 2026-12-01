-- W12's broken variants (S3A-PATH2.md section 8):
--   Table_Walk     (a) the takeover reaches mappings through the handles, not
--                      the holder list (a killed Unmap's mapping is missed);
--   Tables_First   (b) step 2m after page-table teardown;
--   No_Claim       (c) the takeover leaves a killed Map's Unbound;
--   Split_Reserve  (d) Reserve and its record in two stretches;
--   Early_Finalize (e) step 2m finalizes before its round;
--   Account_First  (f) the account closes before step 2m's cancels.
package W12_Kill_Mapping.Broken with SPARK_Mode => Off is
   type Variant is (Table_Walk, Tables_First, No_Claim, Split_Reserve, Early_Finalize, Account_First);
   generic
      V : Variant;
   function Enabled (S : State; T : Step) return Boolean;
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W12_Kill_Mapping.Broken;
