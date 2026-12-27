------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.Contracts.File_Picker with
   SPARK_Mode => On
is
   procedure Lookup_Op
     (Label : Operation_Label;
      Found : out Boolean;
      Op    : out Op_Kind)
   is
   begin
      Found := False;
      Op    := Op_Kind'First;
      for Candidate in Op_Kind loop
         if Contract (Candidate).Label = Label then
            Found := True;
            Op    := Candidate;
            return;
         end if;
      end loop;
   end Lookup_Op;

   procedure Lemma_All_Contracts_Valid_And_Unique is
   begin
      null;
   end Lemma_All_Contracts_Valid_And_Unique;

end CuBit.Foundation.Contracts.File_Picker;
