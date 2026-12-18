with Interfaces;

package Desktop_Scanout_Token with SPARK_Mode is
   --  Zero-copy VRAM scanout authorization token received from display.svc
   --  for the active primary output lease (cleared on software/copy fallback).
   procedure Set
     (Secret_Lo, Secret_Hi : Interfaces.Unsigned_64;
      Pitch                : Interfaces.Unsigned_32) with Global => null;
   function Secret_Lo return Interfaces.Unsigned_64 with Global => null;
   function Secret_Hi return Interfaces.Unsigned_64 with Global => null;
   function Pitch     return Interfaces.Unsigned_32 with Global => null;
end Desktop_Scanout_Token;
