package body Desktop_Scanout_Token with SPARK_Mode => Off is
   Token_Secret_Lo : Interfaces.Unsigned_64 := 0;
   Token_Secret_Hi : Interfaces.Unsigned_64 := 0;
   Token_Pitch     : Interfaces.Unsigned_32 := 0;

   procedure Set
     (Secret_Lo, Secret_Hi : Interfaces.Unsigned_64;
      Pitch                : Interfaces.Unsigned_32) is
   begin
      Token_Secret_Lo := Secret_Lo;
      Token_Secret_Hi := Secret_Hi;
      Token_Pitch     := Pitch;
   end Set;

   function Secret_Lo return Interfaces.Unsigned_64 is (Token_Secret_Lo);
   function Secret_Hi return Interfaces.Unsigned_64 is (Token_Secret_Hi);
   function Pitch     return Interfaces.Unsigned_32 is (Token_Pitch);
end Desktop_Scanout_Token;
