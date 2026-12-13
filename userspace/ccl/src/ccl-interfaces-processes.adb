pragma Ada_2022;
with CCL.Host_Values;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Objects.Views;
with CCL.Types;
with CCL.VM;

package body CCL.Interfaces.Processes with SPARK_Mode is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Language.Analysis_Status;
   use type CCL.Types.List_Result;
   use type CCL.Objects.Catalog.Publication_Result;
   use type CCL.Objects.Build_Result;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean) is
      Checked                       : CCL.Language.Analysis_Result;
      Types                         : CCL.Types.Registry;
      Process_Type, List_Type       : CCL.Types.Type_Reference;
      Spawn_Type, Spawned_Type      : CCL.Types.Type_Reference;
      Spawned_List_Type             : CCL.Types.Type_Reference;
      Listed                        : CCL.Types.List_Result;
   begin
      Bound := (others => <>);
      --  The declarations, then a trivial expression: one checked program.
      CCL.Language.Analyze (TYPE_SOURCE & " 0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then return; end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Process_Type := CCL.Types.Find (Types, CCL.Types.Named ("Process"));
      CCL.Types.Specialize_List (Types, Process_Type, List_Type, Listed);
      Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      if not Accepted then return; end if;
      Spawn_Type := CCL.Types.Find (Types, CCL.Types.Named ("Spawn_Process"));
      Spawned_Type := CCL.Types.Find (Types, CCL.Types.Named ("Spawned_Process"));
      CCL.Types.Specialize_List (Types, Spawned_Type, Spawned_List_Type, Listed);
      Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      if not Accepted then return; end if;
      CCL.Objects.Bind (Types, Process_Type, PROCESS_KEY, Bound.Process, Accepted);
      if Accepted then CCL.Objects.Bind (Types, List_Type, PROCESSES_KEY, Bound.Processes, Accepted); end if;
      if Accepted then CCL.Objects.Bind (Types, Spawn_Type, SPAWN_KEY, Bound.Spawn, Accepted); end if;
      if Accepted then CCL.Objects.Bind (Types, Spawned_Type, SPAWNED_KEY, Bound.Spawned, Accepted); end if;
      if Accepted then CCL.Objects.Bind (Types, Spawned_List_Type, SPAWNED_LIST_KEY, Bound.Spawned_List, Accepted); end if;
   end Define_Types;

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error)
   is
      Bound : Contracts;
      Accepted : Boolean;
      Result : CCL.Objects.Catalog.Publication_Result;
      Descriptor : CCL.Catalog.Interface_Descriptor;
      Entry_Operation : CCL.Catalog.Operation_Descriptor;

      function Contract_Of (Op : Operation) return CCL.Host_Values.Import_Declaration is
        (case Op is
            when List =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => PROCESSES_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>),
            when Spawn =>
              (Argument => CCL.Host_Values.Object_Value, Argument_Schema => SPAWN_KEY,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SPAWNED_KEY,
               Authority => CCL.VM.Control_Authority, others => <>),
            when Stop | Disconnect =>
              (Argument => CCL.Host_Values.Text_Value, Argument_Text_Limit => MAX_ALIAS,
               Result => CCL.Host_Values.Text_Value, Result_Text_Limit => 128,
               Authority => CCL.VM.Control_Authority, others => <>),
            when Attached =>
              (Argument => CCL.Host_Values.Integer_Value,
               Result => CCL.Host_Values.Object_Value, Result_Schema => SPAWNED_LIST_KEY,
               Authority => CCL.VM.Observe_Authority, others => <>));

      function Parameters (Op : Operation) return Natural is
        (case Op is when List | Attached => 0, when others => 1);

      procedure Publish_Schema (Contract : CCL.Objects.Binding) is
      begin
         if Accepted then
            CCL.Catalog.Publish_Schema (Item, Contract, Result);
            Accepted := Result in CCL.Objects.Catalog.Published | CCL.Objects.Catalog.Already_Published;
         end if;
      end Publish_Schema;
   begin
      Error := CCL.Catalog.Invalid_Host_Contract;
      Define_Types (Bound, Accepted);
      Publish_Schema (Bound.Process);
      Publish_Schema (Bound.Processes);
      Publish_Schema (Bound.Spawn);
      Publish_Schema (Bound.Spawned);
      Publish_Schema (Bound.Spawned_List);
      if not Accepted then return; end if;
      CCL.Catalog.Define_Interface ("proc", 1, 0, DIGEST, Descriptor, Error);
      for Op in Operation loop
         exit when Error /= CCL.Catalog.Catalog_Valid;
         CCL.Catalog.Define_Host_Operation
           (Name (Op), Parameters (Op), Contract_Of (Op), Entry_Operation, Error);
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Add_Operation (Descriptor, Entry_Operation, Error);
         end if;
      end loop;
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Publish (Item, Descriptor, Error);
      end if;
   end Publish;

   procedure Read_Spawn
     (Contract    : CCL.Objects.Binding;
      Value       : CCL.Objects.Holders.Holder;
      Name        : out Alias_Text;
      Name_Len    : out Natural;
      Program     : out Program_Text;
      Program_Len : out Natural;
      Valid       : out Boolean)
   is
      package Views renames CCL.Objects.Views;
      Snap      : Views.Snapshot;
      Captured  : Boolean;
      Root_Cur  : Views.Cursor;
      Name_Cur  : Views.Cursor;
      Prog_Cur  : Views.Cursor;
      N_Len     : Views.Text_Size;
      P_Len     : Views.Text_Size;
      N_Ok      : Boolean;
      P_Ok      : Boolean;
   begin
      Name := [others => ' '];
      Name_Len := 0;
      Program := [others => ' '];
      Program_Len := 0;
      Valid := False;

      Views.Capture (Snap, Contract, Value, Captured);
      if not Captured then
         return;
      end if;

      Root_Cur := Views.Root (Snap);
      Name_Cur := Views.Field (Snap, Root_Cur, 1);
      Prog_Cur := Views.Field (Snap, Root_Cur, 2);
      if not Views.Is_Valid (Snap, Name_Cur) or else not Views.Is_Valid (Snap, Prog_Cur) then
         return;
      end if;

      N_Len := Views.Text_Length (Snap, Name_Cur);
      P_Len := Views.Text_Length (Snap, Prog_Cur);
      if N_Len = 0 or else N_Len > MAX_ALIAS or else P_Len = 0 or else P_Len > MAX_PROGRAM then
         return;
      end if;

      Views.Copy_Text (Snap, Name_Cur, Name (1 .. N_Len), N_Ok);
      Views.Copy_Text (Snap, Prog_Cur, Program (1 .. P_Len), P_Ok);
      if N_Ok and then P_Ok then
         Name_Len := N_Len;
         Program_Len := P_Len;
         Valid := True;
      end if;
   end Read_Spawn;

   procedure Spawned_Value
     (Contract : CCL.Objects.Binding;
      Item     : Spawned_Record;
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
      Put (CCL.Objects.Product_Cell (4));
      Put (CCL.Objects.Integer_Cell (Item.Pid));
      Text (Item.Name (1 .. Item.Name_Len));
      Text (Item.Program (1 .. Item.Program_Len));
      Text (Item.Ports (1 .. Item.Ports_Len));
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Spawned_Value;

   procedure Spawned_List_Value
     (Contract : CCL.Objects.Binding;
      Items    : Spawned_Record_Array;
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
      Put (CCL.Objects.Sequence_Cell (Items'Length));
      for E of Items loop
         Put (CCL.Objects.Product_Cell (4));
         Put (CCL.Objects.Integer_Cell (E.Pid));
         Text (E.Name (1 .. E.Name_Len));
         Text (E.Program (1 .. E.Program_Len));
         Text (E.Ports (1 .. E.Ports_Len));
      end loop;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Spawned_List_Value;
end CCL.Interfaces.Processes;
