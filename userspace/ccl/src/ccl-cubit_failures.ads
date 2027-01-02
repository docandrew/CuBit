------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK boundary conversions between CuBit.Failures.Failure (CuBit OS
--  service contracts) and CCL.Failures.Failure (standalone CCL host contracts).
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Failures;
with CuBit.Failures;

package CCL.CuBit_Failures with Pure, SPARK_Mode => On is
   function To_CCL (Item : CuBit.Failures.Failure) return CCL.Failures.Failure;
   function To_CuBit (Item : CCL.Failures.Failure) return CuBit.Failures.Failure;
end CCL.CuBit_Failures;
