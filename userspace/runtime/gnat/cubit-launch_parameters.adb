------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Launch_Parameters - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Launch_Parameter_Values;
with CuBit.Messages;

package body CuBit.Launch_Parameters is

   procedure Get
     (Expected : CuBit.Parameter_Signatures.Identity;
      Value    : out String;
      Length   : out Natural;
      Result   : out Outcome)
   is
      Got : CuBit.Launch_Parameter_Values.Outcome;
   begin
      CuBit.Launch_Parameter_Values.Get (Expected, Value, Length, Got);
      Result := Outcome'Val (CuBit.Launch_Parameter_Values.Outcome'Pos (Got));
   end Get;

   procedure Refuse (Program : String; Why : Outcome) is
      Ignore : Unsigned_64;
   begin
      CuBit.Messages.debugPrint ("parameters: ");
      CuBit.Messages.debugPrint (Program);
      CuBit.Messages.debugPrint (": ");
      case Why is
         when Found =>
            CuBit.Messages.debugPrint ("its parameters were found");
         when No_Launch_Block =>
            CuBit.Messages.debugPrint ("it has no launch block");
         when No_Parameters =>
            CuBit.Messages.debugPrint ("its launch block carries no parameters, and every parameter is required");
         when Malformed_Section =>
            CuBit.Messages.debugPrint ("its parameters section is malformed");
         when Other_Signature =>
            CuBit.Messages.debugPrint ("its parameters were checked against another signature");
         when Undecodable_Value =>
            CuBit.Messages.debugPrint ("its parameter value is not the canonical source of its parameter record");
      end case;
      CuBit.Messages.debugPrint ("; stopping");
      CuBit.Messages.debugPrint ((1 => ASCII.LF));
      loop
         Ignore := CuBit.Messages.syscall (CuBit.Messages.SYSCALL_EXIT, Parameters_Refused);
      end loop;
   end Refuse;

end CuBit.Launch_Parameters;
