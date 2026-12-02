------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Native Ada filesystem benchmark entry point.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with Fs_Bench_Ada;

procedure Main is
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Fs_Bench_Ada.Run;
end Main;
