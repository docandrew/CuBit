------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.CuBit_Failures;
with CCL.Failures;
with CCL.Interfaces.Trust;
with CCL.Objects;
with CCL_Trust;
with CuBit.Failures;

package body CCL_Trust_Bindings is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;

   package T renames CCL.Interfaces.Trust;

   Contracts : T.Contracts;

   function Handles (Binding : Unsigned_32) return Boolean is
     (for some Op in T.Operation => Binding = T.Binding_Of (Op));

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean)
   is
      Error    : CCL.Catalog.Catalog_Error;
      Grant    : CCL.Catalog.Grant_Result;
      Resolved : CCL.Catalog.Resolved_Operation;
      Found    : Boolean;
   begin
      Success := True;
      if not CCL_Trust.Available then
         return;
      end if;
      T.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then
         return;
      end if;

      CCL.Catalog.Resolve_Schema (Catalog, T.LINK_KEY, Contracts.Link);
      CCL.Catalog.Resolve_Schema (Catalog, T.LINKS_KEY, Contracts.Links);
      CCL.Catalog.Resolve_Schema (Catalog, T.CHAIN_KEY, Contracts.Chain);
      CCL.Catalog.Resolve_Schema (Catalog, T.SIGNER_KEY, Contracts.Signer);
      CCL.Catalog.Resolve_Schema (Catalog, T.SIGNERS_KEY, Contracts.Signers);
      Success :=
        CCL.Objects.Is_Bound (Contracts.Link) and then
        CCL.Objects.Is_Bound (Contracts.Links) and then
        CCL.Objects.Is_Bound (Contracts.Chain) and then
        CCL.Objects.Is_Bound (Contracts.Signer) and then
        CCL.Objects.Is_Bound (Contracts.Signers);

      for Op in T.Operation loop
         exit when not Success;
         CCL.Catalog.Resolve (Catalog, "trust." & T.Name (Op), Resolved, Found);
         Success := Found;
         if Success then
            CCL.Catalog.Install (Grants, Resolved, T.Binding_Of (Op), Grant);
            Success := Grant = CCL.Catalog.Grant_Added;
         end if;
      end loop;
   end Install;

   procedure Invoke
     (Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      Image : CCL.Objects.Image;
      Built : Boolean := False;
      Op    : T.Operation := T.Kernel;
      Found : Boolean := False;
      Why   : CuBit.Failures.Failure;
   begin
      Reply := (Value => CCL.Host_Values.Integer_Constant (0), Success => False, Why => <>);
      for Candidate in T.Operation loop
         if Binding = T.Binding_Of (Candidate) then
            Op := Candidate;
            Found := True;
            exit;
         end if;
      end loop;
      if not Found then
         return;
      end if;

      case Op is
         when T.Kernel =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then
               return;
            end if;
            declare
               Chain : T.Trust_Chain_Record;
            begin
               CCL_Trust.Query_Kernel (Chain, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               T.Chain_Value (Contracts.Chain, Chain, Image, Built);
            end;

         when T.Of_Target =>
            if Argument.Kind /= CCL.Host_Values.Text_Value then
               return;
            end if;
            declare
               Target : constant String := Argument.Content.Data (1 .. Argument.Content.Length);
               Chain  : T.Trust_Chain_Record;
            begin
               CCL_Trust.Query_Target (Target, Chain, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               T.Chain_Value (Contracts.Chain, Chain, Image, Built);
            end;

         when T.Signers =>
            if Argument.Kind /= CCL.Host_Values.Integer_Value then
               return;
            end if;
            declare
               Entries : T.Trusted_Signer_Array (1 .. T.MAX_SIGNERS);
               Count   : Natural := 0;
            begin
               CCL_Trust.List_Signers (Entries, Count, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               T.Signers_Value
                 (Contracts.Signers,
                  Entries (1 .. Natural'Min (Count, T.MAX_SIGNERS)),
                  Image, Built);
            end;

         when T.Signer_By_Id =>
            if Argument.Kind /= CCL.Host_Values.Text_Value then
               return;
            end if;
            declare
               ID   : constant String := Argument.Content.Data (1 .. Argument.Content.Length);
               Info : T.Trusted_Signer_Record;
            begin
               CCL_Trust.Query_Signer (ID, Info, Reply.Success, Why);
               if not Reply.Success then
                  Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
                  return;
               end if;
               T.Signer_Value (Contracts.Signer, Info, Image, Built);
            end;
      end case;

      if Built then
         Reply := (Value => CCL.Host_Values.Object_Constant (Image), Success => True, Why => <>);
      else
         Reply :=
           (Value   => CCL.Host_Values.Integer_Constant (0),
            Success => False,
            Why     => CCL.Failures.Failed
              (CCL.Failures.Exhausted, "trust result exceeded object image capacity"));
      end if;
   end Invoke;

end CCL_Trust_Bindings;
