------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CCL.CuBit_Failures with SPARK_Mode => On is

   function To_CCL_Reason
     (Why : CuBit.Failures.Reason) return CCL.Failures.Reason is
     (case Why is
         when CuBit.Failures.Unspecified      => CCL.Failures.Unspecified,
         when CuBit.Failures.Not_Granted      => CCL.Failures.Not_Granted,
         when CuBit.Failures.Outside_Scope    => CCL.Failures.Outside_Scope,
         when CuBit.Failures.Refused          => CCL.Failures.Refused,
         when CuBit.Failures.Not_Found        => CCL.Failures.Not_Found,
         when CuBit.Failures.Invalid_Argument => CCL.Failures.Invalid_Argument,
         when CuBit.Failures.Unavailable      => CCL.Failures.Unavailable,
         when CuBit.Failures.Exhausted        => CCL.Failures.Exhausted,
         when CuBit.Failures.Device_Error     => CCL.Failures.Device_Error);

   function To_CuBit_Reason
     (Why : CCL.Failures.Reason) return CuBit.Failures.Reason is
     (case Why is
         when CCL.Failures.Unspecified      => CuBit.Failures.Unspecified,
         when CCL.Failures.Not_Granted      => CuBit.Failures.Not_Granted,
         when CCL.Failures.Outside_Scope    => CuBit.Failures.Outside_Scope,
         when CCL.Failures.Refused |
              CCL.Failures.Stale_Handle |
              CCL.Failures.Busy             => CuBit.Failures.Refused,
         when CCL.Failures.Not_Found        => CuBit.Failures.Not_Found,
         when CCL.Failures.Invalid_Argument => CuBit.Failures.Invalid_Argument,
         when CCL.Failures.Unavailable |
              CCL.Failures.Cancelled |
              CCL.Failures.Timed_Out        => CuBit.Failures.Unavailable,
         when CCL.Failures.Exhausted        => CuBit.Failures.Exhausted,
         when CCL.Failures.Device_Error     => CuBit.Failures.Device_Error);

   function To_CCL (Item : CuBit.Failures.Failure) return CCL.Failures.Failure is
     (CCL.Failures.Failed
        (To_CCL_Reason (Item.Why),
         Item.Detail (1 .. Item.Detail_Length),
         Item.Remedy (1 .. Item.Remedy_Length)));

   function To_CuBit (Item : CCL.Failures.Failure) return CuBit.Failures.Failure is
     (CuBit.Failures.Failed
        (To_CuBit_Reason (Item.Why),
         Item.Detail (1 .. Item.Detail_Length),
         Item.Remedy (1 .. Item.Remedy_Length)));

end CCL.CuBit_Failures;
