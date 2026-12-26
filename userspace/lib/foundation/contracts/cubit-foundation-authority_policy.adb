------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.Authority_Policy with
   SPARK_Mode => On
is
   function Policy_Index_Of (Role : Role_ID) return Policy_Index is
   begin
      for I in Policy_Index loop
         pragma Loop_Invariant
           (for all K in Policy_Index'First .. I - 1 =>
              not (Policies (K).Issued_By_FAP and then Policies (K).Role = Role));
         if Policies (I).Issued_By_FAP and then Policies (I).Role = Role then
            return I;
         end if;
      end loop;
      return Policy_Index'First;
   end Policy_Index_Of;

   procedure Lemma_Policies_Well_Formed is
   begin
      null;
   end Lemma_Policies_Well_Formed;

   procedure Lemma_Roles_And_Badges_Unique is
   begin
      null;
   end Lemma_Roles_And_Badges_Unique;

   procedure Lemma_Observer_Cannot_Elevate is
   begin
      null;
   end Lemma_Observer_Cannot_Elevate;

   procedure Lemma_Cross_Provider_And_Zero_Denied
     (Provider : Role_ID;
      Required : Authority_Level)
   is
   begin
      null;
   end Lemma_Cross_Provider_And_Zero_Denied;

end CuBit.Foundation.Authority_Policy;
