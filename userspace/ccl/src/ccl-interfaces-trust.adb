------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Host_Values;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Types;
with CCL.VM;

package body CCL.Interfaces.Trust with SPARK_Mode is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Language.Analysis_Status;
   use type CCL.Types.List_Result;
   use type CCL.Objects.Catalog.Publication_Result;
   use type CCL.Objects.Build_Result;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean) is
      Checked               : CCL.Language.Analysis_Result;
      Types                 : CCL.Types.Registry;
      Link_Type, Links_Type     : CCL.Types.Type_Reference;
      Signer_Type, Signers_Type : CCL.Types.Type_Reference;
      Listed                    : CCL.Types.List_Result;
   begin
      Bound := (others => <>);
      CCL.Language.Analyze (TYPE_SOURCE & "0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then
         return;
      end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Link_Type := CCL.Types.Find (Types, CCL.Types.Named ("Trust_Link"));
      CCL.Types.Specialize_List (Types, Link_Type, Links_Type, Listed);
      Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      if Accepted then
         Signer_Type := CCL.Types.Find (Types, CCL.Types.Named ("Trusted_Signer"));
         CCL.Types.Specialize_List (Types, Signer_Type, Signers_Type, Listed);
         Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, Link_Type, LINK_KEY, Bound.Link, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, Links_Type, LINKS_KEY, Bound.Links, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind
           (Types, CCL.Types.Find (Types, CCL.Types.Named ("Trust_Chain")),
            CHAIN_KEY, Bound.Chain, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, Signer_Type, SIGNER_KEY, Bound.Signer, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, Signers_Type, SIGNERS_KEY, Bound.Signers, Accepted);
      end if;
   end Define_Types;

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error)
   is
      Bound      : Contracts;
      Accepted   : Boolean;
      Pub_Res    : CCL.Objects.Catalog.Publication_Result;
      Descriptor : CCL.Catalog.Interface_Descriptor;
      Entry_Op   : CCL.Catalog.Operation_Descriptor;

      procedure Publish_Schema (Contract : CCL.Objects.Binding) is
      begin
         if Accepted then
            CCL.Catalog.Publish_Schema (Item, Contract, Pub_Res);
            Accepted := Pub_Res in CCL.Objects.Catalog.Published | CCL.Objects.Catalog.Already_Published;
         end if;
      end Publish_Schema;

      function Contract_Of (Op : Operation) return CCL.Host_Values.Import_Declaration is
        (case Op is
            when Kernel =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => CHAIN_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Of_Target =>
              (Argument => CCL.Host_Values.Text_Value,
               Argument_Text_Limit => CCL.Host_Values.Maximum_Text_Length,
               Result => CCL.Host_Values.Object_Value, Result_Schema => CHAIN_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Signers =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SIGNERS_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Signer_By_Id =>
              (Argument => CCL.Host_Values.Text_Value,
               Argument_Text_Limit => CCL.Host_Values.Maximum_Text_Length,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SIGNER_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>));

      function Parameters (Op : Operation) return Natural is
        (case Op is when Kernel | Signers => 0, when Of_Target | Signer_By_Id => 1);
   begin
      Error := CCL.Catalog.Invalid_Host_Contract;
      Define_Types (Bound, Accepted);
      Publish_Schema (Bound.Link);
      Publish_Schema (Bound.Links);
      Publish_Schema (Bound.Chain);
      Publish_Schema (Bound.Signer);
      Publish_Schema (Bound.Signers);
      if not Accepted then
         return;
      end if;

      CCL.Catalog.Define_Interface ("trust", 1, 0, DIGEST, Descriptor, Error);
      for Op in Operation loop
         exit when Error /= CCL.Catalog.Catalog_Valid;
         CCL.Catalog.Define_Host_Operation
           (Name (Op), Parameters (Op), Contract_Of (Op), Entry_Op, Error);
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Add_Operation (Descriptor, Entry_Op, Error);
         end if;
      end loop;
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Publish (Item, Descriptor, Error);
      end if;
   end Publish;

   procedure Chain_Value
     (Contract : CCL.Objects.Binding;
      Info     : Trust_Chain_Record;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then
            CCL.Objects.Append (Result, Cell, Step);
         end if;
      end Put;
      procedure Text (Value : String) is
      begin
         if Step = CCL.Objects.Added then
            CCL.Objects.Append_Text (Result, Value, Step);
         end if;
      end Text;
   begin
      Result := CCL.Objects.Empty (Contract);
      Put (CCL.Objects.Product_Cell (3));
      Text (Info.Title (1 .. Natural'Min (Info.Title_Len, MAX_TEXT)));
      Put (CCL.Objects.Variant_Cell (Trust_Status'Pos (Info.Status) + 1));
      Put (CCL.Objects.Unit_Cell);
      Put (CCL.Objects.Sequence_Cell (Info.Link_Count));
      for I in 1 .. Info.Link_Count loop
         declare
            L : Trust_Link_Record renames Info.Links (I);
         begin
            Put (CCL.Objects.Product_Cell (6));
            Text (L.Subject (1 .. Natural'Min (L.Subject_Len, MAX_TEXT)));
            Text (L.Relation (1 .. Natural'Min (L.Relation_Len, MAX_SHORT)));
            Text (L.Summary (1 .. Natural'Min (L.Summary_Len, MAX_TEXT)));
            Text (L.Fingerprint (1 .. Natural'Min (L.Fingerprint_Len, MAX_TEXT)));
            Text (L.Technical (1 .. Natural'Min (L.Technical_Len, MAX_TEXT)));
            Put (CCL.Objects.Variant_Cell (Trust_Status'Pos (L.Status) + 1));
            Put (CCL.Objects.Unit_Cell);
         end;
      end loop;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Chain_Value;

   procedure Append_Signer
     (Result : in out CCL.Objects.Image;
      Step   : in out CCL.Objects.Build_Result;
      E      : Trusted_Signer_Record)
   is
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then
            CCL.Objects.Append (Result, Cell, Step);
         end if;
      end Put;
      procedure Text (Value : String) is
      begin
         if Step = CCL.Objects.Added then
            CCL.Objects.Append_Text (Result, Value, Step);
         end if;
      end Text;
   begin
      Put (CCL.Objects.Product_Cell (7));
      Text (E.ID (1 .. Natural'Min (E.ID_Len, MAX_SHORT)));
      Text (E.Name (1 .. Natural'Min (E.Name_Len, MAX_TEXT)));
      Text (E.Protects (1 .. Natural'Min (E.Protects_Len, MAX_TEXT)));
      Text (E.Origin (1 .. Natural'Min (E.Origin_Len, MAX_TEXT)));
      Text (E.Fingerprint (1 .. Natural'Min (E.Fingerprint_Len, MAX_TEXT)));
      Text (E.Algorithm (1 .. Natural'Min (E.Algorithm_Len, MAX_SHORT)));
      Put (CCL.Objects.Variant_Cell (Trust_Status'Pos (E.Status) + 1));
      Put (CCL.Objects.Unit_Cell);
   end Append_Signer;

   procedure Signer_Value
     (Contract : CCL.Objects.Binding;
      Info     : Trusted_Signer_Record;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Result := CCL.Objects.Empty (Contract);
      Append_Signer (Result, Step, Info);
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Signer_Value;

   procedure Signers_Value
     (Contract : CCL.Objects.Binding;
      Entries  : Trusted_Signer_Array;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Result := CCL.Objects.Empty (Contract);
      CCL.Objects.Append (Result, CCL.Objects.Sequence_Cell (Entries'Length), Step);
      for E of Entries loop
         Append_Signer (Result, Step, E);
      end loop;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Signers_Value;

end CCL.Interfaces.Trust;
