------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Startup_State bridge for C ports (doom, sameboy) linked with libc.a:
--  delegates Granted lookups to CuBit.Libc_Startup without elaboration code.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Libc_Startup;

package body CuBit.Startup_State
  with SPARK_Mode => Off, Refined_State => (Loaded_Table => null)
is
   function Is_Loaded return Boolean is (True);

   function Current return Table is (Empty_Table);

   procedure Load (Raw : Bytes; Outcome : out Load_Result) is
      pragma Unreferenced (Raw);
   begin
      Outcome := Already_Loaded;
   end Load;

   function Granted (Label : String; Kind : Capability_Kind) return Unsigned_64 is
     (CuBit.Libc_Startup.Granted (Label, Kind));

   function Self_Recv return Unsigned_64 is
     (CuBit.Libc_Startup.Granted (Self_Recv_Text, Endpoint_Recv));

   function Self_Process return Unsigned_64 is
     (CuBit.Libc_Startup.Granted (Self_Process_Text, Process));

   function Verify (Expected : Expectations) return Verification is
      pragma Unreferenced (Expected);
   begin
      return (Status => Ready, Index => 0);
   end Verify;
end CuBit.Startup_State;
