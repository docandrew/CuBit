with CCL.Call_Context;
with CCL.Highlighting;
with CCL.Hints;
with CCL.Host_Values;
with CCL.Language;
with CCL.Objects;
with CCL.Types;

package body CCL.Completions with SPARK_Mode => Off is
   use type CCL.Language.Builtin_Operation;
   use type CCL.Host_Values.Value_Kind;
   use type CCL.Objects.Schema_Key;
   use type CCL.Types.Shape;
   use type CCL.Types.Type_Reference;
   package HL renames CCL.Highlighting;

   function Starts_With (Word, Prefix : String) return Boolean is
     (Word'Length >= Prefix'Length and then
      Word (Word'First .. Word'First + Prefix'Length - 1) = Prefix);

   function Type_Name (Kind : CCL.Host_Values.Value_Kind) return String is
     (case Kind is
         when CCL.Host_Values.Integer_Value  => "Integer",
         when CCL.Host_Values.Boolean_Value  => "Boolean",
         when CCL.Host_Values.Text_Value     => "String",
         when CCL.Host_Values.Handler_Value  => "Handler",
         when CCL.Host_Values.Object_Value   => "Object",
         when CCL.Host_Values.Resource_Value => "Resource");

   function Format_Type_Ref
     (Types         : CCL.Types.Registry;
      Ref           : CCL.Types.Type_Reference;
      Expand_Fields : Boolean) return String
   is
   begin
      if Ref = CCL.Types.Integer_Type then
         return "Integer";
      elsif Ref = CCL.Types.Boolean_Type then
         return "Boolean";
      elsif Ref = CCL.Types.String_Type then
         return "String";
      elsif Ref = CCL.Types.Character_Type then
         return "Character";
      elsif Ref = CCL.Types.Handler_Type then
         return "Handler";
      elsif Ref = CCL.Types.Unit_Type then
         return "Unit";
      elsif not CCL.Types.Known (Types, Ref) then
         return "Object";
      end if;

      declare
         Desc : constant CCL.Types.Description := CCL.Types.Describe (Types, Ref);
         Name : constant String := CCL.Types.Image (Desc.Identifier);
      begin
         case Desc.Form is
            when CCL.Types.Sequence =>
               if Desc.Count >= 1 then
                  return "List<" & Format_Type_Ref (Types, Desc.Parts (1).Payload, False) & ">";
               end if;
               return "List";

            when CCL.Types.Stream =>
               if Desc.Count >= 1 then
                  return "Stream<" & Format_Type_Ref (Types, Desc.Parts (1).Payload, False) & ">";
               end if;
               return "Stream";

            when CCL.Types.Async =>
               if Desc.Count >= 1 then
                  return "Task<" & Format_Type_Ref (Types, Desc.Parts (1).Payload, False) & ">";
               end if;
               return "Task";

            when CCL.Types.Product =>
               if not Expand_Fields or else Desc.Count = 0 then
                  return (if Name'Length > 0 then Name else "Record");
               end if;
               declare
                  Buf : String (1 .. 256) := [others => ' '];
                  Len : Natural := 0;

                  procedure Put (Text : String) is
                  begin
                     for C of Text loop
                        exit when Len >= Buf'Last;
                        Len := Len + 1;
                        Buf (Len) := C;
                     end loop;
                  end Put;
               begin
                  Put ("(");
                  Put (Name);
                  for I in 1 .. Desc.Count loop
                     Put (" ");
                     Put (CCL.Types.Image (Desc.Parts (I).Identifier));
                     Put (":");
                     Put (Format_Type_Ref (Types, Desc.Parts (I).Payload, False));
                  end loop;
                  Put (")");
                  return Buf (1 .. Len);
               end;

            when others =>
               return (if Name'Length > 0 then Name else "Object");
         end case;
      end;
   end Format_Type_Ref;

   function Format_Slot_Type
     (Catalog       : CCL.Catalog.Interface_Catalog;
      Kind          : CCL.Host_Values.Value_Kind;
      Schema        : CCL.Objects.Schema_Key;
      Resource      : CCL.Types.Name;
      Is_Stream     : Boolean;
      Is_Task       : Boolean;
      Expand_Fields : Boolean) return String
   is
      function Base return String is
      begin
         if Kind = CCL.Host_Values.Object_Value and then Schema /= CCL.Objects.No_Schema then
            declare
               Ref : constant CCL.Types.Type_Reference :=
                 CCL.Catalog.Schema_Type (Catalog, Schema);
            begin
               if Ref /= CCL.Types.Invalid_Type then
                  return Format_Type_Ref
                    (CCL.Catalog.Visible_Types (Catalog), Ref,
                     Expand_Fields => Expand_Fields and then not Is_Stream and then not Is_Task);
               end if;
            end;
         elsif Kind = CCL.Host_Values.Resource_Value and then Resource.Length > 0 then
            return CCL.Types.Image (Resource);
         end if;
         return Type_Name (Kind);
      end Base;

      Inner : constant String := Base;
   begin
      if Is_Stream then
         return "Stream<" & Inner & ">";
      elsif Is_Task then
         return "Task<" & Inner & ">";
      else
         return Inner;
      end if;
   end Format_Slot_Type;

   procedure Set_Signature
     (Target : in out CCL.Catalog.Completion.Suggestion;
      Text   : String)
   is
      Count : constant Natural := Natural'Min (Text'Length, Target.Signature_Text'Length);
   begin
      Target.Signature_Text := [others => ' '];
      Target.Signature_Len := Count;
      if Count > 0 then
         Target.Signature_Text (1 .. Count) := Text (Text'First .. Text'First + Count - 1);
      end if;
   end Set_Signature;

   function Format_Host_Signature
     (Catalog : CCL.Catalog.Interface_Catalog;
      S       : CCL.Catalog.Completion.Suggestion) return String
   is
      Import   : CCL.Host_Values.Import_Declaration renames S.Contract.Import;
      Receiver : constant String :=
        (if CCL.Host_Values.Has_Receiver (Import)
         then " " & CCL.Types.Image (Import.Receiver_Resource) else "");
      Argument : constant String :=
        (if S.Contract.Parameters = 0 then ""
         else " " & Format_Slot_Type
           (Catalog, Import.Argument, Import.Argument_Schema, Import.Argument_Resource,
            Is_Stream     => Import.Argument_Stream,
            Is_Task       => False,
            Expand_Fields => True));
      Result : constant String :=
        Format_Slot_Type
          (Catalog, Import.Result, Import.Result_Schema, Import.Result_Resource,
           Is_Stream     => Import.Result_Stream,
           Is_Task       => Import.Result_Task,
           Expand_Fields => False);
   begin
      return "(" & S.Name (1 .. S.Length) & Receiver & Argument & ") -> " & Result;
   end Format_Host_Signature;

   function Signature_Image (S : CCL.Catalog.Completion.Suggestion) return String is
      Import : CCL.Host_Values.Import_Declaration renames S.Contract.Import;
   begin
      if S.Signature_Len > 0 then
         return S.Signature_Text (1 .. S.Signature_Len);
      end if;
      declare
         Receiver : constant String :=
           (if CCL.Host_Values.Has_Receiver (Import)
            then " " & CCL.Types.Image (Import.Receiver_Resource) else "");
         Argument : constant String :=
           (if S.Contract.Parameters = 0 then "" else " " & Type_Name (Import.Argument));
      begin
         return "(" & S.Name (1 .. S.Length) & Receiver & Argument & ") -> " &
           Type_Name (Import.Result);
      end;
   end Signature_Image;

   function Describe (S : CCL.Catalog.Completion.Suggestion; From : Origin) return String is
     (if From = Host_Operation then Signature_Image (S) else CCL.Hints.Hint (S.Name (1 .. S.Length)));

   procedure Complete
     (Catalog : CCL.Catalog.Interface_Catalog; Before : String; After_Caret : Character;
      Item : out Result)
   is
      Context : CCL.Call_Context.Context;
      Matches : CCL.Catalog.Completion.Match_List;
      Found   : Boolean;

      procedure Add
        (Name     : String;
         From     : Origin;
         Contract : CCL.Catalog.Resolved_Operation := (others => <>);
         Sig_Text : String := "")
      is
      begin
         if Item.Count = Maximum_Candidates then
            Item.Beyond := True;
         elsif Name'Length <= CCL.Catalog.Completion.Maximum_Qualified_Name then
            Item.Count := Item.Count + 1;
            Item.Candidates (Item.Count) :=
              (Suggestion => (Name => [others => ' '], Length => Name'Length,
                              Contract => Contract, others => <>),
               Origin     => From);
            Item.Candidates (Item.Count).Suggestion.Name (1 .. Name'Length) := Name;
            if Sig_Text'Length > 0 then
               Set_Signature (Item.Candidates (Item.Count).Suggestion, Sig_Text);
            elsif From = Host_Operation then
               Set_Signature
                 (Item.Candidates (Item.Count).Suggestion,
                  Format_Host_Signature (Catalog, Item.Candidates (Item.Count).Suggestion));
            end if;
         end if;
      end Add;

      function Record_Constructor_Signature
        (Name : String) return String
      is
         Types : constant CCL.Types.Registry := CCL.Catalog.Visible_Types (Catalog);
         Ref   : constant CCL.Types.Type_Reference :=
           (if Name'Length > 0 and then Name'Length <= CCL.Types.Maximum_Name_Length
            then CCL.Types.Find (Types, CCL.Types.Named (Name))
            else CCL.Types.Invalid_Type);
      begin
         if Ref /= CCL.Types.Invalid_Type and then CCL.Types.Known (Types, Ref) then
            declare
               Desc : constant CCL.Types.Description := CCL.Types.Describe (Types, Ref);
            begin
               if Desc.Form = CCL.Types.Product and then Desc.Count > 0 then
                  return Format_Type_Ref (Types, Ref, Expand_Fields => True) &
                    " -> " & CCL.Types.Image (Desc.Identifier);
               end if;
            end;
         end if;
         return "";
      end Record_Constructor_Signature;
   begin
      Item := (others => <>);
      if Before'Length > CCL.Call_Context.Maximum_Source then return; end if;
      CCL.Call_Context.Inspect (Before, Before'Length, Context);
      if not Context.Available then return; end if;
      declare
         Prefix : constant String := Context.Name (1 .. Context.Length);
      begin
         if Context.Arguments_Started then
            CCL.Catalog.Resolve (Catalog, Prefix, Item.Signature.Contract, Found);
            if Found then
               Item.Signature.Name := Context.Name;
               Item.Signature.Length := Context.Length;
               Set_Signature (Item.Signature, Format_Host_Signature (Catalog, Item.Signature));
               Item.Signature_Visible := True;
               Item.Signature_Origin := Host_Operation;
               return;
            end if;
            declare
               Rec_Sig : constant String := Record_Constructor_Signature (Prefix);
            begin
               if Rec_Sig'Length > 0 then
                  Item.Signature.Name := Context.Name;
                  Item.Signature.Length := Context.Length;
                  Set_Signature (Item.Signature, Rec_Sig);
                  Item.Signature_Visible := True;
                  Item.Signature_Origin := Host_Operation;
                  return;
               end if;
            end;
            if CCL.Hints.Hint (Prefix)'Length > 0 then
               Item.Signature.Name := Context.Name;
               Item.Signature.Length := Context.Length;
               Item.Signature_Visible := True;
               Item.Signature_Origin := Builtin;
            end if;
            return;
         end if;
         if After_Caret not in ' ' | ')' | ASCII.LF | ASCII.CR | ASCII.HT then return; end if;
         Item.Prefix_Length := Prefix'Length;
         CCL.Catalog.Completion.Find (Catalog, Prefix, Matches);
         for I in 1 .. Matches.Count loop
            Add (Matches.Items (I).Name (1 .. Matches.Items (I).Length), Host_Operation,
                 Matches.Items (I).Contract);
         end loop;
         Item.Beyond := Item.Beyond or else Matches.Total > Matches.Count;

         --  Also offer matching record constructors with field names & types.
         if Prefix'Length > 0 then
            declare
               Types : constant CCL.Types.Registry := CCL.Catalog.Visible_Types (Catalog);
               Last  : constant CCL.Types.Registry_Bound := CCL.Types.Last (Types);
            begin
               for Ref in CCL.Types.Unit_Type + 1 .. Last loop
                  declare
                     Desc : constant CCL.Types.Description := CCL.Types.Describe (Types, Ref);
                     T_Nm : constant String := CCL.Types.Image (Desc.Identifier);
                  begin
                     if Desc.Form = CCL.Types.Product
                       and then Desc.Count > 0
                       and then Starts_With (T_Nm, Prefix)
                     then
                        Add (T_Nm, Host_Operation,
                             Sig_Text => Format_Type_Ref (Types, Ref, Expand_Fields => True) &
                                         " -> " & T_Nm);
                     end if;
                  end;
               end loop;
            end;
         end if;

         for F in HL.Form_Word loop
            if Starts_With (HL.Special_Form_Name (F), Prefix) then
               Add (HL.Special_Form_Name (F), Form);
            end if;
         end loop;
         for Operation in CCL.Language.Builtin_Operation loop
            if Operation /= CCL.Language.No_Builtin and then
              Starts_With (CCL.Language.Builtin_Name (Operation), Prefix)
            then
               Add (CCL.Language.Builtin_Name (Operation), Builtin);
            end if;
         end loop;
         for Operator in HL.Core_Operator loop
            if Prefix'Length > 0 and then Starts_With (HL.Core_Operator_Name (Operator), Prefix) then
               Add (HL.Core_Operator_Name (Operator), Builtin);
            end if;
         end loop;
         --  A finished name needs no list, only its signature.
         if Item.Count = 1 and then Item.Candidates (1).Suggestion.Length = Prefix'Length then
            if Item.Candidates (1).Origin = Host_Operation or else
              CCL.Hints.Hint (Prefix)'Length > 0
            then
               Item.Signature := Item.Candidates (1).Suggestion;
               Item.Signature_Visible := True;
               Item.Signature_Origin := Item.Candidates (1).Origin;
            end if;
            Item.Count := 0;
         end if;
      end;
   end Complete;
end CCL.Completions;
