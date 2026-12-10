with CCL.Host_Values;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Types;
with CCL.VM;

package body CCL.Interfaces.Snapshots with SPARK_Mode is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Language.Analysis_Status;
   use type CCL.Types.List_Result;
   use type CCL.Objects.Catalog.Publication_Result;
   use type CCL.Objects.Build_Result;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean) is
      Checked   : CCL.Language.Analysis_Result;
      Types     : CCL.Types.Registry;
      Info_Type, List_Type : CCL.Types.Type_Reference;
      Listed    : CCL.Types.List_Result;
   begin
      Bound := (others => <>);
      CCL.Language.Analyze (TYPE_SOURCE & "0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then return; end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Info_Type := CCL.Types.Find (Types, CCL.Types.Named ("Snapshot_Info"));
      CCL.Types.Specialize_List (Types, Info_Type, List_Type, Listed);
      Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      if Accepted then
         CCL.Objects.Bind (Types, CCL.Types.Find (Types, CCL.Types.Named ("Snapshot_Status")),
                           STATUS_KEY, Bound.Status, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, Info_Type, INFO_KEY, Bound.Info, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, List_Type, LIST_KEY, Bound.List, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, CCL.Types.Find (Types, CCL.Types.Named ("Snapshot_Switch_Report")),
                           SWITCH_KEY, Bound.Switch, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, CCL.Types.Find (Types, CCL.Types.Named ("Storehouse_GC_Report")),
                           GC_KEY, Bound.GC, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, CCL.Types.Find (Types, CCL.Types.Named ("Activate_Request")),
                           ACTIVATE_KEY, Bound.Activate, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, CCL.Types.String_Type, TEXT_KEY, Bound.Text, Accepted);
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
            when Status =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => STATUS_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when List =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => LIST_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Show | Diff =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => TEXT_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Record_Snap =>
              (Argument => CCL.Host_Values.Text_Value,
               Argument_Text_Limit => MAX_LABEL,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SWITCH_KEY,
               Authority => CCL.VM.Control_Authority, others => <>),
            when Activate =>
              (Argument => CCL.Host_Values.Object_Value, Argument_Schema => ACTIVATE_KEY,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SWITCH_KEY,
               Authority => CCL.VM.Control_Authority, others => <>),
            when Switch | Rollback =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SWITCH_KEY,
               Authority => CCL.VM.Control_Authority, others => <>),
            when Confirm =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SWITCH_KEY,
               Authority => CCL.VM.Control_Authority, others => <>),
            when GC =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => GC_KEY,
               Authority => CCL.VM.Control_Authority, others => <>));

      function Parameters (Op : Operation) return Natural is
        (case Op is when Status | List | Confirm => 0, when others => 1);
   begin
      Error := CCL.Catalog.Invalid_Host_Contract;
      Define_Types (Bound, Accepted);
      Publish_Schema (Bound.Status);
      Publish_Schema (Bound.Info);
      Publish_Schema (Bound.List);
      Publish_Schema (Bound.Switch);
      Publish_Schema (Bound.GC);
      Publish_Schema (Bound.Activate);
      Publish_Schema (Bound.Text);
      if not Accepted then return; end if;

      CCL.Catalog.Define_Interface ("snapshots", 1, 0, DIGEST, Descriptor, Error);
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

   procedure Status_Value
     (Contract        : CCL.Objects.Binding;
      Current         : Integer_64;
      Latest          : Integer_64;
      Try_Active      : Boolean;
      Try_Remaining_S : Integer_64;
      Result          : out CCL.Objects.Image;
      Built           : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append (Result, Cell, Step); end if;
      end Put;
   begin
      Result := CCL.Objects.Empty (Contract);
      Put (CCL.Objects.Product_Cell (4));
      Put (CCL.Objects.Integer_Cell (Current));
      Put (CCL.Objects.Integer_Cell (Latest));
      Put (CCL.Objects.Boolean_Cell (Try_Active));
      Put (CCL.Objects.Integer_Cell (Try_Remaining_S));
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Status_Value;

   procedure List_Value
     (Contract : CCL.Objects.Binding;
      Entries  : Snapshot_Entry_Array;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append (Result, Cell, Step); end if;
      end Put;
      procedure Text (Value : String) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append_Text (Result, Value, Step); end if;
      end Text;
   begin
      Result := CCL.Objects.Empty (Contract);
      Put (CCL.Objects.Sequence_Cell (Entries'Length));
      for E of Entries loop
         Put (CCL.Objects.Product_Cell (5));
         Put (CCL.Objects.Integer_Cell (E.Number));
         Put (CCL.Objects.Boolean_Cell (E.Current));
         Put (CCL.Objects.Boolean_Cell (E.Starred));
         Text (E.Label (1 .. Natural'Min (E.Label_Len, MAX_LABEL)));
         Text (E.Summary (1 .. Natural'Min (E.Summary_Len, MAX_SUMMARY)));
      end loop;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end List_Value;

   procedure Switch_Value
     (Contract : CCL.Objects.Binding;
      OK       : Boolean;
      Current  : Integer_64;
      Message  : String;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append (Result, Cell, Step); end if;
      end Put;
   begin
      Result := CCL.Objects.Empty (Contract);
      Put (CCL.Objects.Product_Cell (3));
      Put (CCL.Objects.Boolean_Cell (OK));
      Put (CCL.Objects.Integer_Cell (Current));
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (Result, Message, Step); end if;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Switch_Value;

   procedure GC_Value
     (Contract : CCL.Objects.Binding;
      OK       : Boolean;
      Removed  : Integer_64;
      Kept     : Integer_64;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append (Result, Cell, Step); end if;
      end Put;
   begin
      Result := CCL.Objects.Empty (Contract);
      Put (CCL.Objects.Product_Cell (3));
      Put (CCL.Objects.Boolean_Cell (OK));
      Put (CCL.Objects.Integer_Cell (Removed));
      Put (CCL.Objects.Integer_Cell (Kept));
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end GC_Value;

   procedure Text_Value
     (Contract : CCL.Objects.Binding;
      Content  : String;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Result := CCL.Objects.Empty (Contract);
      CCL.Objects.Append_Text (Result, Content, Step);
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Text_Value;

end CCL.Interfaces.Snapshots;
