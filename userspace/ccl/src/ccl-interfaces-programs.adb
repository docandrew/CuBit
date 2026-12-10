with CCL.Host_Values;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Types;
with CCL.VM;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;

package body CCL.Interfaces.Programs is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Language.Analysis_Status;
   use type CCL.Objects.Catalog.Publication_Result;
   use type PD.Kind;
   use type PD.Connector_Direction;
   use type PD.Element_Kind;

   --  The last component of a launch-table name ("toolchain/bin/gcc" is
   --  "gcc"): programs installed in a tree are named as they are called.
   function Base_Name (Program : String) return String is
      Separator : constant Character := '/';
      First : Positive := Program'First;
   begin
      for K in Program'Range loop
         if Program (K) = Separator then
            First := K + 1;
         end if;
      end loop;
      declare
         Name : constant String := Program (First .. Program'Last);
      begin
         return (if Name'Length > 4
                   and then (Name (Name'Last - 3 .. Name'Last) = ".app"
                             or else Name (Name'Last - 3 .. Name'Last) = ".svc")
                 then Name (Name'First .. Name'Last - 4) else Name);
      end;
   end Base_Name;

   function Interface_Name (Program : String) return String is (Base_Name (Program));

   function Pascal_Base (Program : String) return String is
      Name : constant String := Base_Name (Program);
      Result : String (1 .. Name'Length);
      Upper : Boolean := True;
   begin
      for K in Name'Range loop
         declare
            C : constant Character := Name (K);
            R : Character renames Result (K - Name'First + 1);
         begin
            if C in '-' | '_' | '.' then
               R := '_';
               Upper := True;
            elsif Upper and then C in 'a' .. 'z' then
               R := Character'Val (Character'Pos (C) - 32);
               Upper := False;
            else
               R := C;
               Upper := False;
            end if;
         end;
      end loop;
      return Result;
   end Pascal_Base;

   function Parameters_Type (Program : String) return String is
     (Pascal_Base (Program) & "_Parameters");

   function Outcome_Type (Program : String) return String is
     (Pascal_Base (Program) & "_Outcome");

   function Key_Of (Text : String; Suffix : String := "") return CCL.Objects.Schema_Key is
      Message : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Text'Length + Suffix'Length) - 1);
      Digest : SPARKTLSCrypto.Hashing.SHA256.Digest;
      Key : CCL.Objects.Schema_Key := [others => 0];
   begin
      for K in Text'Range loop
         Message (SPARKNaCl.N32 (K - Text'First)) := Character'Pos (Text (K));
      end loop;
      for K in Suffix'Range loop
         Message (SPARKNaCl.N32 (Text'Length + K - Suffix'First)) := Character'Pos (Suffix (K));
      end loop;
      SPARKTLSCrypto.Hashing.SHA256.Hash (Digest, Message);
      for Word in Key'Range loop
         for B in 0 .. 7 loop
            Key (Word) := Shift_Left (Key (Word), 8) or
              Unsigned_64 (Digest (SPARKNaCl.Index_32 (Word * 8 + B)));
         end loop;
      end loop;
      return Key;
   end Key_Of;

   --  A parameter's field: "(name Type)", with a default when it may be
   --  absent; many or optional values are a List.
   function Field (P : PD.Parameter) return String is
      Name : constant String := P.Name (1 .. P.Name_Length);
      Base : constant String :=
        (case P.Of_Kind is
            when PD.Input_File => "Input_File", when PD.Output_File => "Output_File",
            when PD.Input_Directory => "Input_Directory",
            when PD.Output_Directory => "Output_Directory",
            when PD.Flag => "Boolean", when PD.Text => "String");
   begin
      if P.Of_Kind = PD.Flag then
         return " (" & Name & " Boolean false)";
      elsif P.Optional then
         return " (" & Name & " (List " & Base & ") [])";
      elsif P.Many then
         return " (" & Name & " (List " & Base & "))";
      else
         return " (" & Name & " " & Base & ")";
      end if;
   end Field;

   function Fields (Description : PD.Signature; From : Natural) return String is
     (if From >= Description.Parameter_Total then ""
      else Field (Description.Parameters (From)) & Fields (Description, From + 1));

   --  Remove any top-level (type Name ...) forms in Extra whose Name is
   --  already declared in Existing (so shared helper types between a program's
   --  parameters and result signatures do not collide).
   function Dedup_Declarations (Existing, Extra : String) return String is
      Out_Buf : String (1 .. Extra'Length);
      Out_Len : Natural := 0;
      I       : Integer := Extra'First;
      function Contains_Type (Haystack, Type_Name : String) return Boolean is
         Needle : constant String := "(type " & Type_Name & " ";
      begin
         if Needle'Length > Haystack'Length then
            return False;
         end if;
         for K in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
            if Haystack (K .. K + Needle'Length - 1) = Needle then
               return True;
            end if;
         end loop;
         return False;
      end Contains_Type;
   begin
      while I <= Extra'Last loop
         while I <= Extra'Last and then Extra (I) = ' ' loop
            I := I + 1;
         end loop;
         exit when I > Extra'Last;
         declare
            Start_Pos : constant Integer := I;
            Depth     : Natural := 0;
            In_Str    : Boolean := False;
            Esc       : Boolean := False;
            End_Pos   : Integer := Extra'Last;
         begin
            while I <= Extra'Last loop
               declare
                  C : constant Character := Extra (I);
               begin
                  if In_Str then
                     if Esc then
                        Esc := False;
                     elsif C = '\' then
                        Esc := True;
                     elsif C = '"' then
                        In_Str := False;
                     end if;
                  elsif C = '"' then
                     In_Str := True;
                  elsif C = '(' then
                     Depth := Depth + 1;
                  elsif C = ')' then
                     if Depth > 0 then
                        Depth := Depth - 1;
                     end if;
                     if Depth = 0 then
                        End_Pos := I;
                        I := I + 1;
                        exit;
                     end if;
                  end if;
               end;
               I := I + 1;
            end loop;
            declare
               Form : constant String := Extra (Start_Pos .. End_Pos);
               Skip : Boolean := False;
            begin
               if Form'Length > 7 and then Form (Form'First .. Form'First + 5) = "(type " then
                  declare
                     N_First : constant Integer := Form'First + 6;
                     N_Last  : Integer := N_First;
                  begin
                     while N_Last <= Form'Last and then Form (N_Last) /= ' ' loop
                        N_Last := N_Last + 1;
                     end loop;
                     if N_Last > N_First then
                        Skip := Contains_Type (Existing, Form (N_First .. N_Last - 1));
                     end if;
                  end;
               end if;
               if not Skip then
                  if Out_Len > 0 and then Out_Len < Out_Buf'Last then
                     Out_Len := Out_Len + 1;
                     Out_Buf (Out_Len) := ' ';
                  end if;
                  if Out_Len + Form'Length <= Out_Buf'Last then
                     Out_Buf (Out_Len + 1 .. Out_Len + Form'Length) := Form;
                     Out_Len := Out_Len + Form'Length;
                  end if;
               end if;
            end;
         end;
      end loop;
      return Out_Buf (1 .. Out_Len);
   end Dedup_Declarations;

   function Type_Source
     (Program           : String;
      Description       : PD.Signature;
      Native_Parameters : String := "";
      Parameters_Root   : String := "";
      Result_Signature  : String := "";
      Result_Root       : String := "") return String
   is
      Param_Part : constant String :=
        (if Parameters_Root'Length > 0 and then Native_Parameters'Length > 0
         then " " & Native_Parameters
         else " (type " & Parameters_Type (Program) & " (record" & Fields (Description, 0) & "))");
      Base : constant String := SHARED_SOURCE & Param_Part;
   begin
      if Result_Root'Length > 0 and then Result_Signature'Length > 0 then
         declare
            Clean_Result : constant String := Dedup_Declarations (Base, Result_Signature);
            Res_Part     : constant String :=
              (if Clean_Result'Length > 0 then " " & Clean_Result else "");
         begin
            return Base & Res_Part & " (type " & Outcome_Type (Program) &
              " (variant (Finished " & Result_Root & ") (Stopped) (Failed Result_Failure)))";
         end;
      end if;
      return Base;
   end Type_Source;

   procedure Publish
     (Item              : in out CCL.Catalog.Interface_Catalog;
      Grants            : in out CCL.Catalog.Granted_Bindings;
      Index             : Program_Index;
      Program           : String;
      Description       : PD.Signature;
      Bound             : out Contracts;
      Error             : out CCL.Catalog.Catalog_Error;
      Native_Parameters : String := "";
      Parameters_Root   : String := "";
      Result_Signature  : String := "";
      Result_Root       : String := "")
   is
      Source : constant String :=
        Type_Source (Program, Description, Native_Parameters, Parameters_Root,
                     Result_Signature, Result_Root);
      Record_Name : constant String :=
        (if Parameters_Root'Length > 0 and then Native_Parameters'Length > 0
         then Parameters_Root
         else Parameters_Type (Program));
      Has_Result : constant Boolean :=
        Result_Root'Length > 0 and then Result_Signature'Length > 0;
      Outcome_Name : constant String := Outcome_Type (Program);
      Name : constant String := Interface_Name (Program);
      Checked : CCL.Language.Analysis_Result;
      Types : CCL.Types.Registry;
      Accepted : Boolean;
      Result : CCL.Objects.Catalog.Publication_Result;
      Descriptor : CCL.Catalog.Interface_Descriptor;
      Operation : CCL.Catalog.Operation_Descriptor;
      Resolved : CCL.Catalog.Resolved_Operation;
      Found : Boolean;
      Grant : CCL.Catalog.Grant_Result;
      Digest : constant CCL.Objects.Schema_Key := Key_Of (Source);

      procedure Bind (Type_Name : String; Key : CCL.Objects.Schema_Key;
                      Contract : out CCL.Objects.Binding) is
         Unbound : CCL.Objects.Binding;
      begin
         Contract := Unbound;
         if Accepted then
            CCL.Objects.Bind (Types, CCL.Types.Find (Types, CCL.Types.Named (Type_Name)),
                              Key, Contract, Accepted);
         end if;
         if Accepted then
            CCL.Catalog.Publish_Schema (Item, Contract, Result);
            Accepted := Result in CCL.Objects.Catalog.Published
                                | CCL.Objects.Catalog.Already_Published;
         end if;
      end Bind;

      procedure Add (Operation_Name : String; Contract : CCL.Host_Values.Import_Declaration) is
      begin
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Define_Host_Operation (Operation_Name, 1, Contract, Operation, Error);
         end if;
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Add_Operation (Descriptor, Operation, Error);
         end if;
      end Add;

      function Outlet_Contract (P : PD.Connector) return CCL.Host_Values.Import_Declaration is
        ((Argument => CCL.Host_Values.Object_Value,
          Argument_Schema => CCL.Objects.Identity (Bound.Run),
          Result => (if P.Element = PD.Integers then CCL.Host_Values.Integer_Value
                     else CCL.Host_Values.Text_Value),
          Result_Stream => True,
          Authority => CCL.VM.Observe_Authority, others => <>));
   begin
      Error := CCL.Catalog.Invalid_Host_Contract;
      CCL.Language.Analyze (Source & " 0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then return; end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Bind ("Input_File", Key_Of (SHARED_SOURCE, "#Input_File"), Bound.Input_File);
      Bind ("Output_File", Key_Of (SHARED_SOURCE, "#Output_File"), Bound.Output_File);
      Bind ("Input_Directory", Key_Of (SHARED_SOURCE, "#Input_Directory"), Bound.Input_Directory);
      Bind ("Output_Directory", Key_Of (SHARED_SOURCE, "#Output_Directory"), Bound.Output_Directory);
      Bind ("Run", Key_Of (SHARED_SOURCE, "#Run"), Bound.Run);
      Bind (Record_Name, Key_Of (Source, "#" & Record_Name), Bound.Parameters);
      Bind ("Outlet_State", Key_Of (SHARED_SOURCE, "#Outlet_State"), Bound.Outlet_State);
      Bound.Has_Typed_Result := Has_Result;
      if Has_Result then
         Bind (Outcome_Name, Key_Of (Source, "#" & Outcome_Name), Bound.Run_Outcome);
      else
         Bind ("Run_Outcome", Key_Of (SHARED_SOURCE, "#Run_Outcome"), Bound.Run_Outcome);
      end if;
      if Accepted then
         declare
            Listed : CCL.Types.List_Result;
            List_Type : CCL.Types.Type_Reference;
            use type CCL.Types.List_Result;
         begin
            CCL.Types.Specialize_List
              (Types, CCL.Types.Find (Types, CCL.Types.Named ("Outlet_State")), List_Type, Listed);
            Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
            if Accepted then
               CCL.Objects.Bind (Types, List_Type, Key_Of (SHARED_SOURCE, "#List-Outlet_State"),
                                 Bound.Outlet_States, Accepted);
            end if;
            if Accepted then
               CCL.Catalog.Publish_Schema (Item, Bound.Outlet_States, Result);
               Accepted := Result in CCL.Objects.Catalog.Published
                                   | CCL.Objects.Catalog.Already_Published;
            end if;
         end;
      end if;
      if not Accepted then return; end if;

      CCL.Catalog.Define_Interface
        (Name, 1, 0, [for W in CCL.Catalog.Descriptor_Digest'Range => Digest (W)],
         Descriptor, Error);
      --  Starting a program is an effect on the system: it needs control.
      Add ("run", (Argument => CCL.Host_Values.Object_Value,
                   Argument_Schema => CCL.Objects.Identity (Bound.Parameters),
                   Result => CCL.Host_Values.Object_Value,
                   Result_Schema => CCL.Objects.Identity (Bound.Run),
                   Authority => CCL.VM.Control_Authority, others => <>));
      for P in 0 .. Description.Connector_Total - 1 loop
         if Description.Connectors (P).Direction = PD.Outlet then
            Add (Description.Connectors (P).Name (1 .. Description.Connectors (P).Name_Length),
                 Outlet_Contract (Description.Connectors (P)));
         end if;
      end loop;
      Add (OUTLETS_OPERATION,
           (Argument => CCL.Host_Values.Object_Value,
            Argument_Schema => CCL.Objects.Identity (Bound.Run),
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Outlet_States),
            Authority => CCL.VM.Observe_Authority, others => <>));
      Add (OUTCOME_OPERATION,
           (Argument => CCL.Host_Values.Object_Value,
            Argument_Schema => CCL.Objects.Identity (Bound.Run),
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Run_Outcome), Result_Task => True,
            Authority => CCL.VM.Observe_Authority, others => <>));
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Publish (Item, Descriptor, Error);
      end if;
      if Error /= CCL.Catalog.Catalog_Valid then return; end if;

      --  Grant: run at number 0, the outlets from 1 in declaration
      --  order (inlets have no accessor yet), then outcome and outlets.
      declare
         Number : Natural := 0;
         procedure Grant_Named (Operation_Name : String) is
         begin
            if Error /= CCL.Catalog.Catalog_Valid then return; end if;
            CCL.Catalog.Resolve (Item, Name & "." & Operation_Name, Resolved, Found);
            if Found then
               CCL.Catalog.Install (Grants, Resolved, Binding_Of (Index, Number), Grant);
            end if;
            if not Found or else Grant /= CCL.Catalog.Grant_Added then
               Error := CCL.Catalog.Invalid_Host_Contract;
            end if;
            Number := Number + 1;
         end Grant_Named;
      begin
         Grant_Named ("run");
         for P in 0 .. Description.Connector_Total - 1 loop
            Number := P + 1;
            if Description.Connectors (P).Direction = PD.Outlet then
               Grant_Named (Description.Connectors (P).Name (1 .. Description.Connectors (P).Name_Length));
            end if;
         end loop;
         Number := OUTCOME_NUMBER;
         Grant_Named (OUTCOME_OPERATION);
         Number := OUTLETS_NUMBER;
         Grant_Named (OUTLETS_OPERATION);
      end;
   end Publish;

   procedure Publish_Directory
     (Item : in out CCL.Catalog.Interface_Catalog;
      Grants : in out CCL.Catalog.Granted_Bindings;
      Bound : out Directory_Contracts; Error : out CCL.Catalog.Catalog_Error)
   is
      Checked : CCL.Language.Analysis_Result;
      Types : CCL.Types.Registry;
      Accepted : Boolean;
      Result : CCL.Objects.Catalog.Publication_Result;
      Descriptor : CCL.Catalog.Interface_Descriptor;
      Operation : CCL.Catalog.Operation_Descriptor;
      Resolved : CCL.Catalog.Resolved_Operation;
      Found : Boolean;
      Grant : CCL.Catalog.Grant_Result;
      Digest : constant CCL.Objects.Schema_Key := Key_Of (DIRECTORY_SOURCE);

      procedure Bind (Root : CCL.Types.Type_Reference; Key : CCL.Objects.Schema_Key;
                      Contract : out CCL.Objects.Binding) is
         Unbound : CCL.Objects.Binding;
      begin
         Contract := Unbound;
         if Accepted then
            CCL.Objects.Bind (Types, Root, Key, Contract, Accepted);
         end if;
         if Accepted then
            CCL.Catalog.Publish_Schema (Item, Contract, Result);
            Accepted := Result in CCL.Objects.Catalog.Published
                                | CCL.Objects.Catalog.Already_Published;
         end if;
      end Bind;

      procedure Add (Operation_Name : String; Parameters : CCL.Catalog.Parameter_Count;
                     Contract : CCL.Host_Values.Import_Declaration) is
      begin
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Define_Host_Operation (Operation_Name, Parameters, Contract, Operation, Error);
         end if;
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Add_Operation (Descriptor, Operation, Error);
         end if;
      end Add;

      procedure Grant_Named (Operation_Name : String; Binding : Unsigned_32) is
      begin
         if Error /= CCL.Catalog.Catalog_Valid then return; end if;
         CCL.Catalog.Resolve (Item, DIRECTORY_INTERFACE & "." & Operation_Name, Resolved, Found);
         if Found then
            CCL.Catalog.Install (Grants, Resolved, Binding, Grant);
         end if;
         if not Found or else Grant /= CCL.Catalog.Grant_Added then
            Error := CCL.Catalog.Invalid_Host_Contract;
         end if;
      end Grant_Named;
   begin
      Bound := (others => <>);
      Error := CCL.Catalog.Invalid_Host_Contract;
      CCL.Language.Analyze (DIRECTORY_SOURCE & " 0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then return; end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Bind (CCL.Types.Find (Types, CCL.Types.Named ("Input_File")),
            Key_Of (SHARED_SOURCE, "#Input_File"), Bound.Input_File);
      Bind (CCL.Types.Find (Types, CCL.Types.Named ("Run")),
            Key_Of (SHARED_SOURCE, "#Run"), Bound.Run);
      Bind (CCL.Types.Find (Types, CCL.Types.Named ("Run_Outcome")),
            Key_Of (SHARED_SOURCE, "#Run_Outcome"), Bound.Run_Outcome);
      Bind (CCL.Types.Find (Types, CCL.Types.Named ("Program_Entry")),
            Key_Of (DIRECTORY_SOURCE, "#Program_Entry"), Bound.Program_Entry);
      Bind (CCL.Types.Find (Types, CCL.Types.Named ("Build_Artifact")),
            Key_Of (DIRECTORY_SOURCE, "#Build_Artifact"), Bound.Build_Artifact);
      if Accepted then
         declare
            Listed : CCL.Types.List_Result;
            List_Type : CCL.Types.Type_Reference;
            use type CCL.Types.List_Result;
         begin
            CCL.Types.Specialize_List
              (Types, CCL.Types.Find (Types, CCL.Types.Named ("Program_Entry")), List_Type, Listed);
            Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
            Bind (List_Type, Key_Of (DIRECTORY_SOURCE, "#List-Program_Entry"), Bound.Program_Entries);
         end;
      end if;
      if not Accepted then return; end if;

      CCL.Catalog.Define_Interface
        (DIRECTORY_INTERFACE, 1, 0, [for W in CCL.Catalog.Descriptor_Digest'Range => Digest (W)],
         Descriptor, Error);
      --  refresh and check observe; build, run, and run-artifact execute
      --  signed local builds/programs; outcome observes a Run's completion.
      Add (REFRESH_OPERATION, 0,
           (Argument => CCL.Host_Values.Integer_Value,
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Program_Entries),
            Authority => CCL.VM.Observe_Authority, others => <>));
      Add (CHECK_OPERATION, 1,
           (Argument => CCL.Host_Values.Object_Value,
            Argument_Schema => CCL.Objects.Identity (Bound.Input_File),
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Program_Entry),
            Authority => CCL.VM.Observe_Authority, others => <>));
      Add (BUILD_OPERATION, 1,
           (Argument => CCL.Host_Values.Object_Value,
            Argument_Schema => CCL.Objects.Identity (Bound.Input_File),
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Build_Artifact), Result_Task => True,
            Authority => CCL.VM.Control_Authority, others => <>));
      Add (RUN_PATH_OPERATION, 1,
           (Argument => CCL.Host_Values.Object_Value,
            Argument_Schema => CCL.Objects.Identity (Bound.Input_File),
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Run),
            Authority => CCL.VM.Control_Authority, others => <>));
      Add (RUN_ARTIFACT_OPERATION, 1,
           (Argument => CCL.Host_Values.Object_Value,
            Argument_Schema => CCL.Objects.Identity (Bound.Build_Artifact),
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Run),
            Authority => CCL.VM.Control_Authority, others => <>));
      Add (OUTCOME_PATH_OPERATION, 1,
           (Argument => CCL.Host_Values.Object_Value,
            Argument_Schema => CCL.Objects.Identity (Bound.Run),
            Result => CCL.Host_Values.Object_Value,
            Result_Schema => CCL.Objects.Identity (Bound.Run_Outcome), Result_Task => True,
            Authority => CCL.VM.Observe_Authority, others => <>));
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Publish (Item, Descriptor, Error);
      end if;
      Grant_Named (REFRESH_OPERATION, REFRESH_BINDING);
      Grant_Named (CHECK_OPERATION, CHECK_BINDING);
      Grant_Named (BUILD_OPERATION, BUILD_BINDING);
      Grant_Named (RUN_PATH_OPERATION, RUN_PATH_BINDING);
      Grant_Named (RUN_ARTIFACT_OPERATION, RUN_ARTIFACT_BINDING);
      Grant_Named (OUTCOME_PATH_OPERATION, OUTCOME_PATH_BINDING);
   end Publish_Directory;
end CCL.Interfaces.Programs;
