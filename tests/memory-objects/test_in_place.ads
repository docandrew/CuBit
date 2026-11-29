-- Memory_Objects.In_Place over Test_Memory_Tables, under proof (gnatprove
-- -u test_in_place.ads) and hosted tests.
pragma Unevaluated_Use_Of_Old (Allow);
with Memory_Objects.In_Place;
with Test_Memory_Tables;

package Test_In_Place with SPARK_Mode is
   package Rewrites is new Memory_Objects.In_Place (Test_Memory_Tables.Tables);
end Test_In_Place;
