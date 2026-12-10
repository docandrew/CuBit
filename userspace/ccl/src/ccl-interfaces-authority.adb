with CCL.Host_Values;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Types;
with CCL.VM;

package body CCL.Interfaces.Authority with SPARK_Mode is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Language.Analysis_Status;
   use type CCL.Types.List_Result;
   use type CCL.Objects.Catalog.Publication_Result;
   use type CCL.Objects.Build_Result;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean) is
      Checked               : CCL.Language.Analysis_Result;
      Types                 : CCL.Types.Registry;
      Zone_Type, Zones_Type : CCL.Types.Type_Reference;
      Listed                : CCL.Types.List_Result;
   begin
      Bound := (others => <>);
      CCL.Language.Analyze (TYPE_SOURCE & "0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then
         return;
      end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Zone_Type := CCL.Types.Find (Types, CCL.Types.Named ("Trust_Zone"));
      CCL.Types.Specialize_List (Types, Zone_Type, Zones_Type, Listed);
      Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      if Accepted then
         CCL.Objects.Bind (Types, Zone_Type, ZONE_KEY, Bound.Zone, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind (Types, Zones_Type, ZONES_KEY, Bound.Zones, Accepted);
      end if;
      if Accepted then
         CCL.Objects.Bind
           (Types, CCL.Types.Find (Types, CCL.Types.Named ("Effective_Authority")),
            AUTHORITY_KEY, Bound.Authority, Accepted);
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
            when Zones =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => ZONES_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Self | Of_Pid =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => AUTHORITY_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Zone_By_Name =>
              (Argument => CCL.Host_Values.Text_Value,
               Argument_Text_Limit => CCL.Host_Values.Maximum_Text_Length,
               Result => CCL.Host_Values.Object_Value, Result_Schema => AUTHORITY_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Export_CCL =>
              (Argument => CCL.Host_Values.Text_Value,
               Argument_Text_Limit => CCL.Host_Values.Maximum_Text_Length,
               Result => CCL.Host_Values.Text_Value,
               Result_Text_Limit => CCL.Host_Values.Maximum_Text_Length,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Create_Zone | Pause_Zone | Resume_Zone | Wipe_Zone =>
              (Argument => CCL.Host_Values.Text_Value,
               Argument_Text_Limit => CCL.Host_Values.Maximum_Text_Length,
               Result => CCL.Host_Values.Text_Value,
               Result_Text_Limit => CCL.Host_Values.Maximum_Text_Length,
               Authority => CCL.VM.Control_Authority, others => <>));

      function Parameters (Op : Operation) return Natural is
        (case Op is when Zones | Self => 0, when others => 1);
   begin
      Error := CCL.Catalog.Invalid_Host_Contract;
      Define_Types (Bound, Accepted);
      Publish_Schema (Bound.Zone);
      Publish_Schema (Bound.Zones);
      Publish_Schema (Bound.Authority);
      if not Accepted then
         return;
      end if;

      CCL.Catalog.Define_Interface ("authority", 1, 0, DIGEST, Descriptor, Error);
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

   procedure Zones_Value
     (Contract : CCL.Objects.Binding;
      Entries  : Zone_Entry_Array;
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
      Put (CCL.Objects.Sequence_Cell (Entries'Length));
      for E of Entries loop
         Put (CCL.Objects.Product_Cell (7));
         Text (E.Name (1 .. Natural'Min (E.Name_Len, MAX_NAME)));
         Put (CCL.Objects.Integer_Cell (E.Processes));
         Put (CCL.Objects.Boolean_Cell (E.Shielded));
         Put (CCL.Objects.Boolean_Cell (E.Frozen));
         Put (CCL.Objects.Boolean_Cell (E.Network));
         Put (CCL.Objects.Boolean_Cell (E.LAN));
         Put (CCL.Objects.Integer_Cell (E.Depth));
      end loop;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Zones_Value;

   procedure Authority_Value
     (Contract : CCL.Objects.Binding;
      Info     : Authority_Record;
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
      Put (CCL.Objects.Product_Cell (11));
      Put (CCL.Objects.Integer_Cell (Info.PID));
      Text (Info.Zone (1 .. Natural'Min (Info.Zone_Len, MAX_NAME)));
      Text (Info.Who (1 .. Natural'Min (Info.Who_Len, MAX_TEXT)));
      Text (Info.Where (1 .. Natural'Min (Info.Where_Len, MAX_TEXT)));
      Text (Info.When_Active (1 .. Natural'Min (Info.When_Active_Len, MAX_TEXT)));
      Text (Info.What_Network (1 .. Natural'Min (Info.What_Network_Len, MAX_TEXT)));
      Text (Info.What_FS (1 .. Natural'Min (Info.What_FS_Len, MAX_TEXT)));
      Text (Info.What_Brokers (1 .. Natural'Min (Info.What_Brokers_Len, MAX_TEXT)));
      Text (Info.Why (1 .. Natural'Min (Info.Why_Len, MAX_TEXT)));
      Put (CCL.Objects.Boolean_Cell (Info.Shielded));
      Put (CCL.Objects.Boolean_Cell (Info.Frozen));
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Authority_Value;

end CCL.Interfaces.Authority;
