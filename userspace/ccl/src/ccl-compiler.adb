with CCL.Text_Operations;
with CCL.List_Operations;
with Interfaces;
with CCL.Streams;
with CCL.Ownership;
with CCL.Host_Values;
with CCL.Types;
with CCL.Resource_Policies;

package body CCL.Compiler with
   SPARK_Mode => On
is
   use type CCL.Language.Analysis_Status;
   use type CCL.Language.Node_Kind;
   use type CCL.Language.Static_Type;
   use type CCL.VM.Program_Length;
   use type CCL.VM.Instruction_Index;
   use type CCL.VM.Local_Count;
   use type CCL.VM.Match_Count;
   use type CCL.VM.Function_Count;
   use type CCL.VM.Constant_Count;
   use type CCL.Host_Values.Value_Kind;
   use type CCL.Debug_Maps.Add_Result;
   use type CCL.Catalog.Intern_Result;
   use type CCL.Types.Shape;
   use type CCL.Resource_Policies.Layout_Result;
   use type CCL.VM.Validation_Error;

   --  The analyser counts with Natural; these convert its positions to the
   --  VM's typed counts and indexes (each within the VM's bound).
   function Parameter (N : Natural) return CCL.VM.Parameter_Index is (CCL.VM.Parameter_Index (N))
     with Pre => N in 1 .. CCL.VM.MAX_PARAMETERS;
   function Parameters (N : Natural) return CCL.VM.Parameter_Count is (CCL.VM.Parameter_Count (N))
     with Pre => N <= CCL.VM.MAX_PARAMETERS;
   function Function_Slot (N : Natural) return CCL.VM.Function_Index is (CCL.VM.Function_Index (N))
     with Pre => N < CCL.VM.MAX_FUNCTIONS;
   function Functions (N : Natural) return CCL.VM.Function_Count is (CCL.VM.Function_Count (N))
     with Pre => N <= CCL.VM.MAX_FUNCTIONS;
   function Local_Position (N : Natural) return CCL.VM.Local_Count is (CCL.VM.Local_Count (N))
     with Pre => N <= CCL.Ownership.MAX_BINDINGS;

   type Local_Binding is record
      Identifier : CCL.Language.Name;
      --  Its static type (a call through a function value needs it).
      Kind       : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      Local      : CCL.Ownership.Binding_Id := 0;
      On_Stack : Boolean := False;
      Stack_Level : Natural := 0;
   end record;

   type Local_Environment is
     array (CCL.VM.Local_Count range 0 .. CCL.Language.MAX_BINDINGS - 1) of Local_Binding;

   --  Compile into Result, whose rooms are Last_Instruction, Last_Constant,
   --  Text_Room and Last_Entry (its discriminants, passed as constants so
   --  the program's storage is constrained by them).
   procedure Compile_In
     (Analysis : CCL.Language.Sized_Analysis;
      Last_Instruction : CCL.VM.Instruction_Index; Last_Constant : CCL.VM.Constant_Index;
      Text_Room : CCL.VM.Constant_Text_Room; Last_Entry : CCL.Debug_Maps.Entry_Index;
      Result   : out Sized_Compilation)
     with Pre => Result.Last_Instruction = Last_Instruction and then Result.Last_Constant = Last_Constant
                 and then Result.Text_Room = Text_Room and then Result.Last_Entry = Last_Entry;
   procedure Compile_In
     (Analysis : CCL.Language.Sized_Analysis;
      Last_Instruction : CCL.VM.Instruction_Index; Last_Constant : CCL.VM.Constant_Index;
      Text_Room : CCL.VM.Constant_Text_Room; Last_Entry : CCL.Debug_Maps.Entry_Index;
      Result   : out Sized_Compilation)
   is
      Status  : Compilation_Status := Compilation_Succeeded;
      Program : CCL.VM.Sized_Program (Last_Instruction, Last_Constant, Text_Room);
      Failed_Node : CCL.Language.Node_Reference := CCL.Language.NO_NODE;
      Failed_Position : CCL.Language.Source_Position := 0;
      Environment : Local_Environment := [others => (others => <>)];
      Environment_Length : CCL.VM.Local_Count := 0;
      Next_Local : CCL.VM.Local_Count := 0;
      Debug : CCL.Debug_Maps.Debug_Map (Last_Entry);
      Linkage : CCL.Catalog.Linkage_Table;
      --  Indexed by the analysis's types, which the program's are.
      subtype Analysed_Type is CCL.Types.Type_Reference
        range 0 .. CCL.Types.Last (CCL.Language.Analysis_Types (Analysis));
      Resource_Tags : CCL.Resource_Policies.Binding_Map (Analysed_Type) := [others => 0];
      Resource_Roots : CCL.Resource_Policies.Selection (Analysed_Type) := [others => False];
      --  Kind's resource tag (0, unrestricted, for a type the analysis
      --  does not have).
      function Tag_Of (Kind : CCL.Types.Type_Reference) return CCL.Ownership.Type_Id is
        (if Kind in Analysed_Type then Resource_Tags (Kind) else 0);
      Layout_Result : CCL.Resource_Policies.Layout_Result;
      Checked : CCL.VM.Sized_Validated_Program (Last_Instruction, Last_Constant, Text_Room);
      Validation : CCL.VM.Validation_Error;
      Type_Total : CCL.Resource_Policies.Layout_Count;
      --  Compiling a function body: bindings live on the operand stack,
      --  never in program locals (docs/ccl-bytecode-format.md, "Functions").
      In_Function : Boolean := False;

      --  The VM value kind for a function parameter or result, if it has one.
      procedure Function_Kind
        (Kind : CCL.Types.Type_Reference; Value : out CCL.VM.Value_Kind;
         Data_Type : out CCL.Types.Type_Reference; Supported : out Boolean) is
      begin
         --  Any value a run holds, in its in-run representation.
         Value := CCL.VM.Kind_For_Type (Program.Data_Types, Kind);
         Data_Type := CCL.VM.Reference_For_Type (Program.Data_Types, Kind);
         Supported :=
           (case Value is
               when CCL.VM.Integer_Value | CCL.VM.Boolean_Value | CCL.VM.Text_Value |
                    CCL.VM.Character_Value | CCL.VM.Variant_Value | CCL.VM.Function_Value => True,
               when CCL.VM.List_Value => CCL.VM.Supported_List (Program.Data_Types, Kind),
               when CCL.VM.Object_Value => CCL.VM.Node_Type (Program.Data_Types, Kind),
               when CCL.VM.Resource_Value => False);
      end Function_Kind;

      procedure Find_Local
        (Name : CCL.Language.Name; Binding : out Local_Binding; Found : out Boolean) is
      begin
         Binding := (others => <>); Found := False;
         for Position in reverse 0 .. Environment_Length - 1 loop
            if CCL.Language.Names_Equal (Environment (Position).Identifier, Name) then
               Binding := Environment (Position); Found := True; return;
            end if;
         end loop;
      end Find_Local;

      procedure Fail
        (Reason : Compilation_Status;
         Index  : CCL.Language.Node_Reference;
         Position : CCL.Language.Source_Position := 0)
      is
      begin
         if Status = Compilation_Succeeded then
            Status := Reason;
            Failed_Node := Index;
            Failed_Position := Position;
         end if;
      end Fail;


      procedure Read_Node
        (Index : CCL.Language.Node_Reference;
         Item : out CCL.Language.Node)
      is
      begin
         Item := (others => <>);
         if Index >= CCL.Language.Analysis_Node_Count (Analysis) then
            Fail (Malformed_Typed_Tree, Index);
         else
            Item := CCL.Language.Analysis_Node
              (Analysis, CCL.Language.Node_Index (Index));
         end if;
      end Read_Node;

      procedure Emit
        (Op        : CCL.VM.Op_Code;
         Immediate : Interfaces.Integer_64 := 0;
         Target    : CCL.VM.Instruction_Index := 0;
         Local     : CCL.Ownership.Binding_Id := 0;
         Import    : CCL.VM.Import_Index := 0;
         Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
         Alternative : CCL.Types.Component_Count := 0)
      is
      begin
         if Status /= Compilation_Succeeded then
            return;
         elsif Program.Length >= CCL.VM.Code_Room (Program) or else
           CCL.VM.Instruction_Index (Program.Length) not in Program.Code'Range
         then
            Fail (Program_Full, CCL.Language.NO_NODE);
         else
            Program.Code (CCL.VM.Instruction_Index (Program.Length)) :=
              (Op => Op, Immediate => Immediate, Target => Target,
               Local => Local, Import => Import, Data_Type => Data_Type,
               Alternative => Alternative, others => <>);
            Program.Length := CCL.VM.Program_Length'Succ (Program.Length);
         end if;
      end Emit;

      --  A value entering a position of type Target: a range type checks its
      --  bounds, as the interpreter does (Check_Range).
      procedure Enter (Target : CCL.Types.Type_Reference) is
      begin
         if CCL.Types.Is_Range (Program.Data_Types, Target) then
            Emit (CCL.VM.Check_Range, Data_Type => Target);
         end if;
      end Enter;

      --  The value of the binding Identifier, of type Kind, pushed above
      --  Stack_Base operands: copied from the stack or a local, or moved
      --  when it is a resource.
      procedure Emit_Name
        (Identifier : CCL.Language.Name; Kind : CCL.Types.Type_Reference;
         Stack_Base : Natural; Index : CCL.Language.Node_Reference)
      is
         Binding : Local_Binding;
         Found : Boolean;
      begin
         Find_Local (Identifier, Binding, Found);
         if not Found then
            Fail (Malformed_Typed_Tree, Index);
         elsif Binding.On_Stack then
            if Stack_Base <= Binding.Stack_Level then
               Fail (Malformed_Typed_Tree, Index);
            else
               Emit (CCL.VM.Copy_Stack, Immediate => Interfaces.Integer_64 (Stack_Base - Binding.Stack_Level - 1));
            end if;
         elsif CCL.Types.Describe (Program.Data_Types, Kind).Form = CCL.Types.Resource then
            Emit (CCL.VM.Move_Local, Local => Binding.Local);
         else
            Emit (CCL.VM.Copy_Local, Local => Binding.Local);
         end if;
      end Emit_Name;

      --  Jump at Position now goes to To (a position Mark_Target gave, so
      --  inside the program's code).
      procedure Patch (Position, To : CCL.VM.Instruction_Index)
        with Post => Program.Length = Program.Length'Old and then
                     Program.Constants_Length = Program.Constants_Length'Old and then
                     Program.Matches_Length = Program.Matches_Length'Old and then
                     Program.Functions_Length = Program.Functions_Length'Old;
      procedure Patch (Position, To : CCL.VM.Instruction_Index) is
      begin
         if Position <= Program.Code'Last then
            Program.Code (Position).Target := To;
         end if;
      end Patch;

      procedure Mark_Target
        (Position : out CCL.VM.Instruction_Index;
         Ok       : out Boolean)
      is
      begin
         Ok := Status = Compilation_Succeeded and then
           Program.Length < CCL.VM.Code_Room (Program);
         if Ok then
            Position := CCL.VM.Instruction_Index (Program.Length);
         else
            Position := 0;
            if Status = Compilation_Succeeded then
               Fail (Program_Full, CCL.Language.NO_NODE);
            end if;
         end if;
      end Mark_Target;

      procedure Emit_Node
        (Index : CCL.Language.Node_Reference;
         Depth : Natural;
         In_Conditional_Branch : Boolean;
         Stack_Base : Natural := 0)
      is
         Item : CCL.Language.Node;
         False_Jump : CCL.VM.Instruction_Index := 0;
         End_Jump   : CCL.VM.Instruction_Index := 0;
         Target     : CCL.VM.Instruction_Index := 0;
         Ok         : Boolean;
         Found      : Boolean := False;
         Binding : Local_Binding;
         Local      : CCL.Ownership.Binding_Id := 0;
         Entry_Environment_Length : constant CCL.VM.Local_Count :=
           Environment_Length;
         Initializer : CCL.Language.Node;
         First_PC    : constant CCL.VM.Program_Length := Program.Length;
         Map_Result  : CCL.Debug_Maps.Add_Result;
         Import_Position : CCL.VM.Import_Index := 0;
         Bytecode_Import : CCL.VM.Import_Declaration;
         Import_Lowered : Boolean;
         Interned        : CCL.Catalog.Intern_Result;
         Argument_Node   : CCL.Language.Node;
         Receiver_Node   : CCL.Language.Node;
         Argument_Index  : CCL.Language.Node_Reference := CCL.Language.NO_NODE;
      begin
         if Status /= Compilation_Succeeded then
            return;
         elsif Stack_Base >= CCL.VM.MAX_STACK_DEPTH then
            Fail (Stack_Limit, Index); return;
         elsif Depth >= CCL.Language.MAX_NESTING or else
           Index >= CCL.Language.Analysis_Node_Count (Analysis)
         then
            Fail (Malformed_Typed_Tree, Index);
            return;
         end if;

         Read_Node (Index, Item);
         case Item.Kind is
            when CCL.Language.Field_Form =>
               Read_Node (Item.First, Initializer);
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Emit (CCL.VM.Project_Field, Immediate => Interfaces.Integer_64 (Item.Alternative),
                 Data_Type => Initializer.Static_Kind);
            when CCL.Language.Type_Definition =>
               --  Declarations are siblings: the rest of the program is not nested.
               Emit_Node (Item.Second, Depth, In_Conditional_Branch, Stack_Base);
               return; -- a declaration has no executable source-map range
            when CCL.Language.Variant_Literal | CCL.Language.Variant_Construct =>
               --  A scalar sum is a Variant_Value; any other variant is a
               --  node (or, for a unit member, an Object_Value without one).
               if not CCL.Types.Is_Scalar_Sum (Program.Data_Types, Item.Declared_Kind) and then
                 not CCL.VM.Node_Type (Program.Data_Types, Item.Declared_Kind)
               then
                  Fail (Unsupported_Form, Index); return;
               end if;
               if Item.Kind = CCL.Language.Variant_Construct then
                  Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
                  Enter (CCL.Types.Describe (Program.Data_Types, Item.Declared_Kind).Parts (Item.Alternative).Payload);
               end if;
               Emit ((if CCL.Types.Is_Scalar_Sum (Program.Data_Types, Item.Declared_Kind)
                      then CCL.VM.Make_Variant else CCL.VM.Make_Node),
                     Data_Type => Item.Declared_Kind, Alternative => Item.Alternative);
            when CCL.Language.Match_Form =>
               if Program.Matches_Length = CCL.VM.Maximum_Matches then
                  Fail (Too_Many_Matches, Index); return;
               end if;
               Read_Node (Item.First, Initializer);
               declare
                  M : constant CCL.VM.Match_Index := Program.Matches_Length;
                  Scrutinee : constant CCL.Language.Node := Initializer;
                  D : constant CCL.Types.Description := CCL.Types.Describe (Program.Data_Types, Scrutinee.Static_Kind);
                  Arm : CCL.Language.Node_Reference := Item.Second;
                  N : CCL.Language.Node;
                  Exits : CCL.VM.Alternative_Targets := [others => 0];
                  Has_Payload : Boolean;
               begin
                  Program.Matches_Length := Program.Matches_Length + 1;
                  Program.Matches (M).Data_Type := Scrutinee.Static_Kind;
                  Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
                  Emit (CCL.VM.Switch_Variant, Immediate => Interfaces.Integer_64 (M));
                  while Arm < CCL.Language.Analysis_Node_Count (Analysis) and then Status = Compilation_Succeeded loop
                     Read_Node (Arm, N);
                     Mark_Target (Target, Ok); exit when not Ok;
                     Program.Matches (M).Targets (N.Alternative) := Target;
                     Has_Payload := D.Parts (N.Alternative).Payload /= CCL.Types.Unit_Type;
                     if Has_Payload then
                        if Environment_Length = CCL.Language.MAX_BINDINGS then
                           Fail (Too_Many_Locals, Arm); exit;
                        end if;
                        Environment (Environment_Length) :=
                          (Identifier => N.Identifier, Kind => D.Parts (N.Alternative).Payload,
                           On_Stack => True, Stack_Level => Stack_Base, others => <>);
                        Environment_Length := Environment_Length + 1;
                     end if;
                     Emit_Node (N.First, Depth + 1, True, Stack_Base + (if Has_Payload then 1 else 0));
                     Environment_Length := Entry_Environment_Length;
                     if Has_Payload then Emit (CCL.VM.Drop_Under_Top); end if;
                     Mark_Target (Target, Ok); exit when not Ok;
                     Exits (N.Alternative) := Target;
                     Emit (CCL.VM.Jump);
                     Arm := N.Second;
                  end loop;
                  Mark_Target (Target, Ok);
                  if Ok then
                     for A in 1 .. D.Count loop
                        Patch (Exits (A), Target);
                     end loop;
                  end if;
               end;
            when CCL.Language.Match_Arm => Fail (Malformed_Typed_Tree, Index);
            when CCL.Language.Integer_Literal =>
               if Item.Static_Kind /= CCL.Language.Integer_Type then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               else
                  Emit (CCL.VM.Push_Integer, Item.Integer_Value);
               end if;

            when CCL.Language.Stream_Reference =>
               if not CCL.Types.Is_Handle (Program.Data_Types, Item.Static_Kind) then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               else
                  Emit (CCL.VM.Push_Stream, Item.Integer_Value, Data_Type => Item.Static_Kind);
               end if;

            when CCL.Language.Boolean_Literal =>
               if Item.Static_Kind /= CCL.Language.Boolean_Type then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               else
                  Emit
                    (CCL.VM.Push_Boolean,
                     (if Item.Boolean_Value then 1 else 0));
               end if;

            when CCL.Language.Add_Form | CCL.Language.Equal_Form =>
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Emit_Node (Item.Second, Depth + 1, In_Conditional_Branch, Stack_Base + 1);
               if Item.Kind = CCL.Language.Add_Form and then
                 Item.Static_Kind = CCL.Language.Integer_Type
               then
                  Emit (CCL.VM.Add_Integer);
               elsif Item.Kind = CCL.Language.Equal_Form and then
                 Item.Static_Kind = CCL.Language.Boolean_Type
               then
                  Read_Node (Item.First, Initializer);
                  if Initializer.Static_Kind = CCL.Language.Integer_Type then Emit (CCL.VM.Equal_Integer);
                  elsif Initializer.Static_Kind = CCL.Language.Boolean_Type then Emit (CCL.VM.Equal_Boolean);
                  elsif Initializer.Static_Kind = CCL.Language.String_Type then Emit (CCL.VM.Equal_Text);
                  elsif Initializer.Static_Kind = CCL.Language.Character_Type then Emit (CCL.VM.Equal_Character);
                  else Emit (CCL.VM.Equal_Variant, Data_Type => Initializer.Static_Kind); end if;
               else
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               end if;

            when CCL.Language.Subtract_Form | CCL.Language.Multiply_Form |
                 CCL.Language.Divide_Form | CCL.Language.Modulo_Form =>
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Emit_Node (Item.Second, Depth + 1, In_Conditional_Branch, Stack_Base + 1);
               if Item.Static_Kind /= CCL.Language.Integer_Type then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               elsif Item.Kind = CCL.Language.Subtract_Form then
                  Emit (CCL.VM.Subtract_Integer);
               elsif Item.Kind = CCL.Language.Multiply_Form then
                  Emit (CCL.VM.Multiply_Integer);
               elsif Item.Kind = CCL.Language.Divide_Form then
                  Emit (CCL.VM.Divide_Integer);
               else
                  Emit (CCL.VM.Modulo_Integer);
               end if;

            when CCL.Language.Not_Form =>
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               if Item.Static_Kind = CCL.Language.Boolean_Type then
                  Emit (CCL.VM.Not_Boolean);
               else
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               end if;

            when CCL.Language.If_Form =>
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Mark_Target (False_Jump, Ok);
               if Ok then
                  Emit (CCL.VM.Jump_If_False);
                  Emit_Node (Item.Second, Depth + 1, True, Stack_Base);
                  Mark_Target (End_Jump, Ok);
               end if;
               if Ok then
                  Emit (CCL.VM.Jump);
                  Mark_Target (Target, Ok);
               end if;
               if Ok then
                  Patch (False_Jump, Target);
                  Emit_Node (Item.Third, Depth + 1, True, Stack_Base);
                  Mark_Target (Target, Ok);
               end if;
               if Ok then
                  Patch (End_Jump, Target);
               end if;

            when CCL.Language.Name_Reference =>
               Find_Local (Item.Identifier, Binding, Found);
               if not Found and then Item.Names_Function then
                  --  A named function as a value: no captures.
                  Emit (CCL.VM.Make_Closure, Interfaces.Integer_64 (Item.Function_Id), Data_Type => Item.Static_Kind);
               else
                  Emit_Name (Item.Identifier, Item.Static_Kind, Stack_Base, Index);
               end if;

            when CCL.Language.Let_Form =>
               if In_Function then
                  --  On the operand stack, as a match payload: bind, evaluate
                  --  the body above it, then drop it from under the result.
                  Read_Node (Item.First, Initializer);
                  declare
                     Kind : CCL.VM.Value_Kind;
                     Data_Type : CCL.Types.Type_Reference;
                     Supported : Boolean;
                  begin
                     Function_Kind (Initializer.Static_Kind, Kind, Data_Type, Supported);
                     if not Supported then
                        Fail (Unsupported_Form, Index, Item.Source_Position);
                     elsif Environment_Length = CCL.Language.MAX_BINDINGS then
                        Fail (Too_Many_Locals, Index, Item.Source_Position);
                     else
                        Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
                        --  The initializer restores the environment it saw;
                        --  checked again here rather than assumed.
                        if Environment_Length = CCL.Language.MAX_BINDINGS then
                           Fail (Too_Many_Locals, Index, Item.Source_Position); return;
                        end if;
                        Environment (Environment_Length) :=
                          (Identifier => Item.Identifier, Kind => Initializer.Static_Kind,
                           On_Stack => True, Stack_Level => Stack_Base, others => <>);
                        Environment_Length := Environment_Length + 1;
                        Emit_Node (Item.Second, Depth + 1, In_Conditional_Branch, Stack_Base + 1);
                        Environment_Length := Entry_Environment_Length;
                        Emit (CCL.VM.Drop_Under_Top);
                     end if;
                  end;
               elsif In_Conditional_Branch then
                  Fail (Unsupported_Form, Index, Item.Source_Position);
               elsif Next_Local = CCL.Language.MAX_BINDINGS or else
                 Environment_Length = CCL.Language.MAX_BINDINGS
               then
                  Fail (Too_Many_Locals, Index, Item.Source_Position);
               elsif Item.First >= CCL.Language.Analysis_Node_Count (Analysis)
               then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               else
                  Read_Node (Item.First, Initializer);
                  Local := CCL.Ownership.Binding_Id (Next_Local);
                  Program.Local_Kinds (Local) :=
                    (case Initializer.Static_Kind is
                        when CCL.Language.Integer_Type => CCL.VM.Integer_Value,
                        when CCL.Language.Boolean_Type => CCL.VM.Boolean_Value,
                        when CCL.Language.String_Type => CCL.VM.Text_Value,
                        when CCL.Language.Character_Type => CCL.VM.Character_Value,
                        when CCL.Language.Handler_Type => CCL.VM.Function_Value,
                        when others => (if CCL.VM.Supported_List (Program.Data_Types, Initializer.Static_Kind)
                          then CCL.VM.List_Value
                          elsif CCL.Types.Is_Function (Program.Data_Types, Initializer.Static_Kind)
                          then CCL.VM.Function_Value
                          elsif CCL.Types.Is_Handle (Program.Data_Types, Initializer.Static_Kind)
                          then CCL.VM.Integer_Value
                          elsif CCL.Types.Describe (Program.Data_Types, Initializer.Static_Kind).Form = CCL.Types.Resource
                          then CCL.VM.Resource_Value
                          elsif CCL.Types.Is_Scalar_Sum (Program.Data_Types, Initializer.Static_Kind)
                          then CCL.VM.Variant_Value else CCL.VM.Object_Value));
                  Program.Local_Types (Local) := Tag_Of (Initializer.Static_Kind);
                  if Initializer.Static_Kind = CCL.Language.Invalid_Type then
                     Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
                  else
                     if Initializer.Static_Kind not in
                       CCL.Language.Integer_Type | CCL.Language.Boolean_Type | CCL.Language.String_Type |
                       CCL.Language.Character_Type
                     then
                        Program.Local_Data_Types (Local) := Initializer.Static_Kind;
                     end if;
                     Next_Local := Next_Local + 1;
                     Program.Locals_Length := Next_Local;
                     Program.Dynamic_Locals_Length := Next_Local;
                     CCL.Debug_Maps.Set_Local_Name
                       (Debug, Local, Item.Identifier);
                     Emit_Node
                       (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
                     Environment_Length := Entry_Environment_Length;
                     Emit (CCL.VM.Initialize_Local, Local => Local);
                     if Status = Compilation_Succeeded then
                        Environment (Environment_Length) :=
                          (Identifier => Item.Identifier, Kind => Initializer.Static_Kind, Local => Local, others => <>);
                        Environment_Length := Environment_Length + 1;
                        Emit_Node
                          (Item.Second, Depth + 1,
                           In_Conditional_Branch, Stack_Base);
                        Environment_Length := Entry_Environment_Length;
                     end if;
                  end if;
               end if;

            when CCL.Language.Host_Import_Form =>
               if In_Function and then
                 (Item.Host_Call.Import.Argument = CCL.Host_Values.Resource_Value or else
                  Item.Host_Call.Import.Result = CCL.Host_Values.Resource_Value or else
                  CCL.Host_Values.Has_Receiver (Item.Host_Call.Import))
               then
                  --  Owned resources live in program locals, outside functions.
                  Fail (Unsupported_Form, Index, Item.Source_Position); return;
               end if;
               if Item.Host_Call.Parameters = 1 then
                  Argument_Index := (if CCL.Host_Values.Has_Receiver (Item.Host_Call.Import)
                                     then Item.Second else Item.First);
                  if Argument_Index >= CCL.Language.Analysis_Node_Count (Analysis) then
                     Fail (Malformed_Typed_Tree, Index, Item.Source_Position); return;
                  end if;
                  Read_Node (Argument_Index, Argument_Node);
               end if;
               if Item.Host_Call.Import.Argument = CCL.Host_Values.Resource_Value or
                 CCL.Host_Values.Has_Receiver (Item.Host_Call.Import)
               then
                  if Item.Host_Call.Import.Argument = CCL.Host_Values.Resource_Value and then
                    Item.Host_Call.Parameters /= 1
                  then
                     Fail (Malformed_Typed_Tree, Index); return;
                  end if;
                  Read_Node (Item.First, Receiver_Node);
                  if Receiver_Node.Kind = CCL.Language.Name_Reference then
                     Find_Local (Receiver_Node.Identifier, Binding, Found);
                     if not Found or else Binding.On_Stack then
                        Fail (Unsupported_Form, Index, Item.Source_Position); return;
                     end if;
                     Local := Binding.Local;
                  else
                     -- An expression receiver needs a real owned local, too.
                     -- A temporary borrowed resource cannot disappear: the
                     -- ordinary ownership verifier still checks its scope.
                     if Next_Local = CCL.Ownership.MAX_BINDINGS then
                        Fail (Too_Many_Locals, Index); return;
                     end if;
                     Local := CCL.VM.Local_At (Next_Local);
                     Next_Local := Next_Local + 1;
                     Program.Locals_Length := Next_Local;
                     Program.Dynamic_Locals_Length := Next_Local;
                     Program.Local_Kinds (Local) := CCL.VM.Resource_Value;
                     Program.Local_Data_Types (Local) := Receiver_Node.Static_Kind;
                     Program.Local_Types (Local) := Tag_Of (Receiver_Node.Static_Kind);
                     Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
                     Emit (CCL.VM.Initialize_Local, Local => Local);
                  end if;
               end if;
               CCL.Host_Values.To_Bytecode
                 (Item.Host_Call.Import, Program.Data_Types,
                  (if Item.Host_Call.Parameters = 0 then CCL.Types.Integer_Type else Argument_Node.Static_Kind),
                  Item.Static_Kind, Bytecode_Import, Import_Lowered,
                  Result_Type_Tag => Tag_Of (Item.Static_Kind),
                  Receiver_Type => (if CCL.Host_Values.Has_Receiver (Item.Host_Call.Import)
                                    then Receiver_Node.Static_Kind else CCL.Types.Invalid_Type));
               if Item.Host_Call.Import.Argument = CCL.Host_Values.Resource_Value or
                 CCL.Host_Values.Has_Receiver (Item.Host_Call.Import)
               then
                  Bytecode_Import.Local := Local;
               end if;
               if not Import_Lowered then
                  Fail (Unsupported_Form, Index, Item.Source_Position);
               elsif (Item.Host_Call.Import.Result = CCL.Host_Values.Integer_Value and then
                   not (Item.Host_Call.Import.Result_Stream or Item.Host_Call.Import.Result_Task) and then
                   Item.Static_Kind /= CCL.Language.Integer_Type) or else
                 (Item.Host_Call.Import.Result = CCL.Host_Values.Boolean_Value and then
                   not (Item.Host_Call.Import.Result_Stream or Item.Host_Call.Import.Result_Task) and then
                   Item.Static_Kind /= CCL.Language.Boolean_Type)
               then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               else
                  CCL.Catalog.Intern
                    (Linkage, Item.Host_Call, Import_Position, Interned,
                     Local => Bytecode_Import.Local);
                  if Interned = CCL.Catalog.Linkage_Full then
                     Fail (Too_Many_Imports, Index, Item.Source_Position);
                  elsif Interned = CCL.Catalog.Linkage_Added then
                     Program.Imports (Import_Position) :=
                       Bytecode_Import;
                     Program.Imports_Length := CCL.Catalog.Length (Linkage);
                  end if;

                  if Status = Compilation_Succeeded then
                     if Item.Host_Call.Import.Argument = CCL.Host_Values.Resource_Value then
                        null; -- Invoke_Import borrows/moves the owned local.
                     elsif Item.Host_Call.Parameters = 0 then
                        --  CCLB has no standalone Unit value. The catalog validates
                        --  that a zero-parameter operation uses this canonical
                        --  scalar sentinel without ownership transfer.
                        Emit (CCL.VM.Push_Integer, Immediate => 0);
                     elsif Argument_Index >=
                       CCL.Language.Analysis_Node_Count (Analysis)
                     then
                        Fail
                          (Malformed_Typed_Tree, Index,
                           Item.Source_Position);
                     else
                        Read_Node (Argument_Index, Argument_Node);
                        if (Item.Host_Call.Import.Argument =
                              CCL.Host_Values.Integer_Value and then
                            Argument_Node.Static_Kind /=
                              CCL.Language.Integer_Type) or else
                          (Item.Host_Call.Import.Argument =
                              CCL.Host_Values.Boolean_Value and then
                            Argument_Node.Static_Kind /=
                              CCL.Language.Boolean_Type)
                        then
                           Fail
                             (Malformed_Typed_Tree, Index,
                              Item.Source_Position);
                        else
                           Emit_Node
                             (Argument_Index, Depth + 1,
                              In_Conditional_Branch, Stack_Base);
                        end if;
                     end if;
                  end if;
                  if Status = Compilation_Succeeded then
                     Emit
                       (CCL.VM.Invoke_Import,
                        Import => Import_Position);
                  end if;
               end if;

            when CCL.Language.Function_Definition =>
               --  Bodies are compiled after the main code, one region each.
               --  Declarations are siblings: the rest of the program is not nested.
               Emit_Node (Item.Second, Depth, In_Conditional_Branch, Stack_Base);
               return; -- a declaration has no executable source-map range

            when CCL.Language.Function_Call =>
               if Item.Calls_Value then
                  --  Through a function-typed binding: the value, the
                  --  arguments (range-checked against its type), the call.
                  Find_Local (Item.Identifier, Binding, Found);
                  if not Found or else not CCL.Types.Is_Function (Program.Data_Types, Binding.Kind) then
                     Fail (Malformed_Typed_Tree, Index, Item.Source_Position); return;
                  end if;
                  declare
                     D : constant CCL.Types.Description := CCL.Types.Describe (Program.Data_Types, Binding.Kind);
                  begin
                     Emit_Name (Item.Identifier, Binding.Kind, Stack_Base, Index);
                     for P in 1 .. Item.Argument_Count loop
                        Emit_Node (Item.Arguments (P), Depth + 1, In_Conditional_Branch, Stack_Base + P);
                        if P < D.Count then
                           Enter (D.Parts (P).Payload);
                        end if;
                     end loop;
                     Emit (CCL.VM.Call_Value, Data_Type => Binding.Kind);
                  end;
               else
                  --  Arguments left to right become the callee's parameters.
                  declare
                     Callee : constant CCL.Language.Function_Declaration :=
                       CCL.Language.Analysis_Function (Analysis, Item.Function_Id);
                  begin
                     for P in 1 .. Item.Argument_Count loop
                        Emit_Node (Item.Arguments (P), Depth + 1, In_Conditional_Branch, Stack_Base + P - 1);
                        if P <= Callee.Count then
                           Enter (Callee.Parameters (P).Kind);
                        end if;
                     end loop;
                  end;
                  Emit (CCL.VM.Call_Function, Immediate => Interfaces.Integer_64 (Item.Function_Id));
               end if;

            when CCL.Language.Handler_Form =>
               --  An inert reference to a named function, for the host to
               --  register: it cannot be called here (docs/ccl-type-system.md).
               Emit (CCL.VM.Make_Closure, Interfaces.Integer_64 (Item.Function_Id),
                     Data_Type => CCL.Types.Handler_Type);

            when CCL.Language.Record_Construct =>
               --  The fields in order, then the node (step 4). Range-typed
               --  fields wait for compiled range checks (step 5).
               declare
                  D : constant CCL.Types.Description := CCL.Types.Describe (Program.Data_Types, Item.Declared_Kind);
               begin
                  if not CCL.VM.Node_Type (Program.Data_Types, Item.Declared_Kind) or else
                    D.Form /= CCL.Types.Product
                  then
                     Fail (Unsupported_Form, Index, Item.Source_Position); return;
                  end if;
                  for P in 1 .. D.Count loop
                     Emit_Node (Item.Components (P), Depth + 1, In_Conditional_Branch, Stack_Base + P - 1);
                     Enter (D.Parts (P).Payload);
                  end loop;
                  Emit (CCL.VM.Make_Node, Data_Type => Item.Declared_Kind);
               end;

            when CCL.Language.Record_Update =>
               --  Evaluate the base record once on the stack, then push each
               --  field (copied from base via Copy_Stack + Project_Field or
               --  evaluated from the override expression), build the new node,
               --  and drop the base record underneath it.
               declare
                  D : constant CCL.Types.Description := CCL.Types.Describe (Program.Data_Types, Item.Declared_Kind);
               begin
                  if not CCL.VM.Node_Type (Program.Data_Types, Item.Declared_Kind) or else
                    D.Form /= CCL.Types.Product
                  then
                     Fail (Unsupported_Form, Index, Item.Source_Position); return;
                  end if;
                  Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
                  for P in 1 .. D.Count loop
                     if Item.Named_Fields (P) then
                        Emit_Node (Item.Components (P), Depth + 1, In_Conditional_Branch, Stack_Base + P);
                        Enter (D.Parts (P).Payload);
                     else
                        Emit (CCL.VM.Copy_Stack, Interfaces.Integer_64 (P - 1));
                        Emit (CCL.VM.Project_Field, Interfaces.Integer_64 (P), Data_Type => Item.Declared_Kind);
                     end if;
                  end loop;
                  Emit (CCL.VM.Make_Node, Data_Type => Item.Declared_Kind);
                  Emit (CCL.VM.Drop_Under_Top);
               end;

            when CCL.Language.Not_Equal_Form | CCL.Language.Less_Form |
                 CCL.Language.Less_Equal_Form | CCL.Language.Greater_Form |
                 CCL.Language.Greater_Equal_Form =>
               --  Operands stay left to right. On integers > and >= are
               --  exactly not <= and not <; /= is not =.
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Emit_Node (Item.Second, Depth + 1, In_Conditional_Branch, Stack_Base + 1);
               Read_Node (Item.First, Initializer);
               if Item.Static_Kind /= CCL.Language.Boolean_Type then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               elsif Item.Kind = CCL.Language.Not_Equal_Form then
                  if Initializer.Static_Kind = CCL.Language.Integer_Type then Emit (CCL.VM.Equal_Integer);
                  elsif Initializer.Static_Kind = CCL.Language.Boolean_Type then Emit (CCL.VM.Equal_Boolean);
                  elsif Initializer.Static_Kind = CCL.Language.String_Type then Emit (CCL.VM.Equal_Text);
                  elsif Initializer.Static_Kind = CCL.Language.Character_Type then Emit (CCL.VM.Equal_Character);
                  else Emit (CCL.VM.Equal_Variant, Data_Type => Initializer.Static_Kind); end if;
                  Emit (CCL.VM.Not_Boolean);
               elsif Initializer.Static_Kind /= CCL.Language.Integer_Type then
                  Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
               elsif Item.Kind = CCL.Language.Less_Form then
                  Emit (CCL.VM.Less_Integer);
               elsif Item.Kind = CCL.Language.Less_Equal_Form then
                  Emit (CCL.VM.Less_Equal_Integer);
               elsif Item.Kind = CCL.Language.Greater_Form then
                  Emit (CCL.VM.Less_Equal_Integer);
                  Emit (CCL.VM.Not_Boolean);
               else
                  Emit (CCL.VM.Less_Integer);
                  Emit (CCL.VM.Not_Boolean);
               end if;

            when CCL.Language.And_Form | CCL.Language.Or_Form =>
               --  Short-circuit, lowered as if: (and a b) is (if a b false),
               --  (or a b) is (if a true b).
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Mark_Target (False_Jump, Ok);
               if Ok then
                  Emit (CCL.VM.Jump_If_False);
                  if Item.Kind = CCL.Language.And_Form then
                     Emit_Node (Item.Second, Depth + 1, True, Stack_Base);
                  else
                     Emit (CCL.VM.Push_Boolean, 1);
                  end if;
                  Mark_Target (End_Jump, Ok);
               end if;
               if Ok then
                  Emit (CCL.VM.Jump);
                  Mark_Target (Target, Ok);
               end if;
               if Ok then
                  Patch (False_Jump, Target);
                  if Item.Kind = CCL.Language.And_Form then
                     Emit (CCL.VM.Push_Boolean, 0);
                  else
                     Emit_Node (Item.Second, Depth + 1, True, Stack_Base);
                  end if;
                  Mark_Target (Target, Ok);
               end if;
               if Ok then
                  Patch (End_Jump, Target);
               end if;

            when CCL.Language.Builtin_Form =>
               --  A string or list built-in: its operands, then the subject
               --  (last in source), then the shared operation. Built-ins
               --  that take a function arrive with function values (step 6).
               declare
                  Subject : CCL.Language.Node;
                  List_Type : CCL.Types.Type_Reference;
               begin
                  if Item.Argument_Count = 0 then
                     Fail (Unsupported_Form, Index, Item.Source_Position); return;
                  end if;
                  Read_Node (Item.Arguments (Item.Argument_Count), Subject);
                  if CCL.Language.Is_Scalar_Builtin (Item.Builtin) then
                     for P in 1 .. Item.Argument_Count loop
                        Emit_Node (Item.Arguments (P), Depth + 1, In_Conditional_Branch, Stack_Base + P - 1);
                     end loop;
                     case Item.Builtin is
                        when CCL.Language.Abs_Builtin => Emit (CCL.VM.Abs_Integer);
                        when CCL.Language.Bit_And_Builtin => Emit (CCL.VM.Bit_And_Integer);
                        when CCL.Language.Bit_Or_Builtin => Emit (CCL.VM.Bit_Or_Integer);
                        when CCL.Language.Bit_Xor_Builtin => Emit (CCL.VM.Bit_Xor_Integer);
                        when CCL.Language.Shift_Left_Builtin => Emit (CCL.VM.Shift_Left_Integer);
                        when CCL.Language.Shift_Right_Builtin => Emit (CCL.VM.Shift_Right_Integer);
                        when others => Fail (Unsupported_Form, Index, Item.Source_Position);
                     end case;
                     return;
                  end if;
                  if CCL.Language.Is_Stream_View (Item.Builtin) then
                     --  (window n s): n, then the stream; others: the stream.
                     --  (wait t) takes a task; the other views a stream.
                     if not CCL.Types.Is_Handle (Program.Data_Types, Subject.Static_Kind) or else
                       CCL.VM.Stream_View_Type
                         (Program.Data_Types, Subject.Static_Kind,
                          CCL.Language.Stream_View_Of (Item.Builtin)) = CCL.Types.Invalid_Type
                     then
                        Fail (Unsupported_Form, Index, Item.Source_Position); return;
                     end if;
                     for P in 1 .. Item.Argument_Count loop
                        Emit_Node (Item.Arguments (P), Depth + 1, In_Conditional_Branch, Stack_Base + P - 1);
                     end loop;
                     Emit (CCL.VM.Stream_View, Interfaces.Integer_64
                       (CCL.Streams.View_Kind'Enum_Rep (CCL.Language.Stream_View_Of (Item.Builtin))),
                       Data_Type => Subject.Static_Kind);
                     return;
                  end if;
                  List_Type := (if Item.Builtin in CCL.Language.Range_Builtin | CCL.Language.Split_Builtin |
                                  CCL.Language.Words_Builtin | CCL.Language.Lines_Builtin
                                then Item.Static_Kind else Subject.Static_Kind);
                  if not (CCL.Language.Is_Text_Operation (Item.Builtin) and then
                          Subject.Static_Kind = CCL.Language.String_Type) and then
                    not ((CCL.Language.Is_List_Operation (Item.Builtin) or else
                          CCL.Language.Is_Apply_Operation (Item.Builtin)) and then
                         CCL.VM.Supported_List (Program.Data_Types, List_Type))
                  then
                     Fail (Unsupported_Form, Index, Item.Source_Position); return;
                  end if;
                  for P in 1 .. Item.Argument_Count loop
                     Emit_Node (Item.Arguments (P), Depth + 1, In_Conditional_Branch, Stack_Base + P - 1);
                     if P = 1 and then CCL.Language."=" (Item.Builtin, CCL.Language.Push_Builtin) then
                        Enter (CCL.Types.Element_Of (Program.Data_Types, List_Type));
                     end if;
                  end loop;
                  if CCL.Language.Is_Apply_Operation (Item.Builtin) then
                     --  Applies a function to each element (resumable in the VM).
                     Emit (CCL.VM.List_Apply, Interfaces.Integer_64
                       (CCL.List_Operations.Apply_Operation'Enum_Rep (CCL.Language.Apply_Operation_Of (Item.Builtin))),
                       Data_Type => List_Type);
                  elsif CCL.Language.Is_Text_Operation (Item.Builtin) and then
                    Subject.Static_Kind = CCL.Language.String_Type
                  then
                     Emit (CCL.VM.Text_Builtin, Interfaces.Integer_64
                       (CCL.Text_Operations.Operation'Enum_Rep (CCL.Language.Text_Operation_Of (Item.Builtin))));
                  else
                     Emit (CCL.VM.List_Builtin, Interfaces.Integer_64
                       (CCL.List_Operations.Operation'Enum_Rep (CCL.Language.List_Operation_Of (Item.Builtin))),
                       Data_Type => List_Type);
                  end if;
               end;

            when CCL.Language.List_Construct =>
               --  Reserve the whole literal, then fill it element by element
               --  across the chained chunks: the stack holds the list and one
               --  element, however long the literal.
               if not CCL.VM.Supported_List (Program.Data_Types, Item.Static_Kind) then
                  --  Lists of records arrive with the value arena (step 4).
                  Fail (Unsupported_Form, Index, Item.Source_Position); return;
               end if;
               declare
                  Chunk : CCL.Language.Node_Reference := Index;
                  Part : CCL.Language.Node;
                  Total : Natural range 0 .. CCL.VM.DEFAULT_LIST_ELEMENTS := 0;
               begin
                  for Step in 0 .. CCL.Language.Analysis_Node_Count (Analysis) loop
                     exit when Chunk = CCL.Language.NO_NODE;
                     Read_Node (Chunk, Part);
                     if Part.Kind /= CCL.Language.List_Construct or else
                       Part.Element_Count > CCL.VM.DEFAULT_LIST_ELEMENTS - Total
                     then
                        Fail (Malformed_Typed_Tree, Index, Item.Source_Position); return;
                     end if;
                     Total := Total + Part.Element_Count;
                     Chunk := Part.Second;
                  end loop;
                  Emit (CCL.VM.New_List, Interfaces.Integer_64 (Total), Data_Type => Item.Static_Kind);
                  Chunk := Index;
                  Total := 0;
                  for Step in 0 .. CCL.Language.Analysis_Node_Count (Analysis) loop
                     exit when Chunk = CCL.Language.NO_NODE or else Status /= Compilation_Succeeded;
                     Read_Node (Chunk, Part);
                     for P in 1 .. Part.Element_Count loop
                        pragma Loop_Invariant (Total <= CCL.VM.DEFAULT_LIST_ELEMENTS);
                        --  The first pass bounded the total; checked again.
                        if Total = CCL.VM.DEFAULT_LIST_ELEMENTS then
                           Fail (Malformed_Typed_Tree, Index, Item.Source_Position); return;
                        end if;
                        Total := Total + 1;
                        Emit_Node (Part.Components (P), Depth + 1, In_Conditional_Branch, Stack_Base + 1);
                        Emit (CCL.VM.Fill_List, Interfaces.Integer_64 (Total), Data_Type => Item.Static_Kind);
                     end loop;
                     Chunk := Part.Second;
                  end loop;
               end;

            when CCL.Language.Lambda_Form =>
               --  The lifted function's captures, by value, then the value.
               declare
                  Lifted : constant CCL.Language.Function_Declaration :=
                    CCL.Language.Analysis_Function (Analysis, Item.Function_Id);
               begin
                  for C in 1 .. Lifted.Captured loop
                     Emit_Name (Lifted.Captures (C).Identifier, Lifted.Captures (C).Kind, Stack_Base + C - 1, Index);
                  end loop;
                  Emit (CCL.VM.Make_Closure, Interfaces.Integer_64 (Item.Function_Id), Data_Type => Item.Static_Kind);
               end;

            when CCL.Language.String_Literal =>
               --  A pool constant; equal literals share one entry.
               declare
                  Text : constant String := CCL.Language.Analysis_Literal (Analysis, Index);
                  Found : CCL.VM.Constant_Count := Program.Constants_Length;
                  Used : Natural := 0;
               begin
                  for C in 0 .. CCL.VM.Constant_Count'Min (Program.Constants_Length, CCL.VM.Constant_Room (Program)) - 1 loop
                     declare
                        K : constant CCL.VM.Text_Constant := Program.Constants (C);
                        First : constant Natural := Natural (K.First);
                        Length : constant Natural := Natural (K.Length);
                     begin
                        if First + Length - 1 > Used then
                           Used := First + Length - 1;
                        end if;
                        if Found = Program.Constants_Length and then Length = Text'Length and then
                          CCL.VM.In_Pool (K, Program.Text_Room) and then
                          Program.Constant_Text (First .. First + Length - 1) = Text
                        then
                           Found := C;
                        end if;
                     end;
                  end loop;
                  if Found = Program.Constants_Length then
                     if Program.Constants_Length >= CCL.VM.Constant_Room (Program) or else
                       Used > Program.Text_Room or else Text'Length > Program.Text_Room - Used
                     then
                        Fail (Program_Full, Index, Item.Source_Position); return;
                     end if;
                     Program.Constants (Program.Constants_Length) :=
                       (First => CCL.VM.Constant_First (Used + 1), Length => CCL.VM.Constant_Length (Text'Length));
                     Program.Constant_Text (Used + 1 .. Used + Text'Length) := Text;
                     Program.Constants_Length := Program.Constants_Length + 1;
                  end if;
                  Emit (CCL.VM.Push_Text, Interfaces.Integer_64 (Found));
               end;

            when CCL.Language.String_Concat_Form =>
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Emit_Node (Item.Second, Depth + 1, In_Conditional_Branch, Stack_Base + 1);
               Emit (CCL.VM.Concat_Text);

            when CCL.Language.String_Length_Form =>
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Read_Node (Item.First, Initializer);
               if Initializer.Static_Kind = CCL.Language.String_Type then
                  Emit (CCL.VM.Length_Text);
               elsif CCL.VM.Supported_List (Program.Data_Types, Initializer.Static_Kind) then
                  Emit (CCL.VM.Length_List, Data_Type => Initializer.Static_Kind);
               else
                  Fail (Unsupported_Form, Index, Item.Source_Position);
               end if;

            when CCL.Language.String_Index_Form =>
               Read_Node (Item.First, Initializer);
               if Initializer.Static_Kind /= CCL.Language.String_Type and then
                 not CCL.VM.Supported_List (Program.Data_Types, Initializer.Static_Kind)
               then
                  Fail (Unsupported_Form, Index, Item.Source_Position); return;
               end if;
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Emit_Node (Item.Second, Depth + 1, In_Conditional_Branch, Stack_Base + 1);
               if Initializer.Static_Kind = CCL.Language.String_Type then
                  Emit (CCL.VM.Text_At);
               else
                  Emit (CCL.VM.List_At, Data_Type => Initializer.Static_Kind);
               end if;

            when CCL.Language.To_String_Form =>
               Emit_Node (Item.First, Depth + 1, In_Conditional_Branch, Stack_Base);
               Read_Node (Item.First, Initializer);
               if Initializer.Static_Kind = CCL.Language.Integer_Type then
                  Emit (CCL.VM.Integer_To_Text);
               else
                  Emit (CCL.VM.Variant_To_Text, Data_Type => Initializer.Static_Kind);
               end if;

            when CCL.Language.Invalid_Node =>
               Fail (Malformed_Typed_Tree, Index, Item.Source_Position);
         end case;

         if Status = Compilation_Succeeded and then Program.Length > First_PC
         then
            CCL.Debug_Maps.Add
              (Debug,
               (First_PC => First_PC,
                End_PC => Program.Length,
                Node => Index,
                Source_First => Item.Source_Position,
                Source_End => Item.Source_End_Position),
               Map_Result);
            if Map_Result = CCL.Debug_Maps.Map_Full then
               Fail (Debug_Map_Full, Index, Item.Source_Position);
            end if;
         end if;
      end Emit_Node;
   begin
      Result.Status := Analysis_Failed;
      Result.Diagnostic_Node := CCL.Language.NO_NODE;
      Result.Source_Position := 0;
      CCL.Debug_Maps.Initialize (Debug);
      CCL.Catalog.Initialize (Linkage);
      Result.Program := Program;
      Result.Debug := Debug;
      Result.Linkage := Linkage;
      if CCL.Language.Analysis_Status_Of (Analysis) /=
        CCL.Language.Analysis_Succeeded
      then
         Result.Status := Analysis_Failed;
         return;
      end if;

      Program.Data_Types := CCL.Language.Analysis_Types (Analysis);
      for I in 0 .. CCL.Language.Analysis_Node_Count (Analysis) - 1 loop
         declare
            Kind : constant CCL.Types.Type_Reference := CCL.Language.Analysis_Node (Analysis, I).Static_Kind;
         begin
            if Kind in Analysed_Type and then
              CCL.Types.Describe (Program.Data_Types, Kind).Form = CCL.Types.Resource
            then
               Resource_Roots (Kind) := True;
            end if;
         end;
      end loop;
      CCL.Resource_Policies.Layout
        (Program.Data_Types, CCL.Language.Analysis_Resource_Policies (Analysis), Resource_Roots,
         Resource_Tags, Program.Types, Type_Total, Layout_Result);
      Program.Types_Length := CCL.VM.Type_Count (Type_Total);
      if Layout_Result /= CCL.Resource_Policies.Ready then
         Result.Status := Unsupported_Form; return;
      end if;
      Emit_Node (CCL.Language.Analysis_Root (Analysis), 0, False);
      Emit (CCL.VM.Halt);

      --  Function bodies follow the main code in declaration order; a body
      --  starts with its parameters on the stack and ends in Return_Function.
      In_Function := True;
      for F in 1 .. CCL.Language.Analysis_Function_Count (Analysis) loop
         exit when Status /= Compilation_Succeeded;
         declare
            Decl : constant CCL.Language.Function_Declaration :=
              CCL.Language.Analysis_Function (Analysis, F - 1);
            Target : CCL.VM.Function_Declaration;
            Supported : Boolean := True;
            Entry_PC : CCL.VM.Instruction_Index;
            Ok : Boolean;
         begin
            --  An anonymous function's captures are bound ahead of its
            --  parameters (lambda lifting): to the VM, leading parameters.
            Function_Kind (Decl.Result_Kind, Target.Result, Target.Result_Data_Type, Supported);
            for C in 1 .. Decl.Captured loop
               exit when not Supported;
               Function_Kind (Decl.Captures (C).Kind, Target.Kinds (Parameter (C)),
                              Target.Data_Types (Parameter (C)), Supported);
            end loop;
            for P in 1 .. Decl.Count loop
               exit when not Supported;
               Function_Kind (Decl.Parameters (P).Kind, Target.Kinds (Parameter (Decl.Captured + P)),
                              Target.Data_Types (Parameter (Decl.Captured + P)), Supported);
            end loop;
            if not Supported then
               Fail (Unsupported_Form, CCL.Language.NO_NODE); exit;
            end if;
            Mark_Target (Entry_PC, Ok);
            exit when not Ok;
            Target.Entry_PC := Entry_PC;
            Target.Captures := Parameters (Decl.Captured);
            Target.Count := Parameters (Decl.Captured + Decl.Count);
            Program.Functions (Function_Slot (F - 1)) := Target;
            Program.Functions_Length := Functions (F);
            Environment_Length := 0;
            for C in 1 .. Decl.Captured loop
               Environment (Local_Position (C - 1)) :=
                 (Identifier => Decl.Captures (C).Identifier, Kind => Decl.Captures (C).Kind,
                  On_Stack => True, Stack_Level => C - 1, others => <>);
            end loop;
            for P in 1 .. Decl.Count loop
               Environment (Local_Position (Decl.Captured + P - 1)) :=
                 (Identifier => Decl.Parameters (P).Identifier, Kind => Decl.Parameters (P).Kind,
                  On_Stack => True, Stack_Level => Decl.Captured + P - 1, others => <>);
            end loop;
            Environment_Length := Local_Position (Decl.Captured + Decl.Count);
            Emit_Node (Decl.Body_Node, 0, False, Decl.Captured + Decl.Count);
            Enter (Decl.Result_Kind);
            Emit (CCL.VM.Return_Function);
         end;
      end loop;
      if Status = Compilation_Succeeded and then (for some Needed of Resource_Roots => Needed) then
         CCL.VM.Verify (Program, Checked, Validation);
         if Validation /= CCL.VM.Valid then Status := Ownership_Check_Failed; end if;
      end if;
      Result.Status := Status;
      Result.Diagnostic_Node := Failed_Node;
      Result.Source_Position := Failed_Position;
      Result.Program := Program;
      Result.Linkage := Linkage;
      Result.Debug := Debug;
   end Compile_In;

   procedure Compile
     (Analysis : CCL.Language.Sized_Analysis;
      Result   : out Sized_Compilation)
   is
   begin
      Compile_In (Analysis, Result.Last_Instruction, Result.Last_Constant, Result.Text_Room,
                  Result.Last_Entry, Result);
   end Compile;

   function First_Rooms (Analysis : CCL.Language.Sized_Analysis) return Program_Rooms is
      Nodes : constant Natural := CCL.Language.Analysis_Node_Count (Analysis);
   begin
      return (Last_Entry =>
                (if Nodes = 0 then 0 else Natural'Min (Nodes, CCL.Debug_Maps.ENTRY_CEILING) - 1),
              others => <>);
   end First_Rooms;

   function Outgrown (Rooms : Program_Rooms; Status : Compilation_Status) return Boolean is
     ((Status = Program_Full and then
       (Rooms.Last_Instruction /= CCL.VM.Instruction_Index'Last or else
        Rooms.Last_Constant /= CCL.VM.Constant_Index'Last or else
        Rooms.Text_Room /= CCL.VM.Constant_Text_Room'Last)) or else
      (Status = Debug_Map_Full and then Rooms.Last_Entry /= CCL.Debug_Maps.Entry_Index'Last));

   function Grown (Rooms : Program_Rooms; Status : Compilation_Status) return Program_Rooms is
     (if Status = Program_Full
      then (Last_Instruction => CCL.VM.Grown_Code (Rooms.Last_Instruction),
            Last_Constant => CCL.VM.Grown_Constants (Rooms.Last_Constant),
            Text_Room => CCL.VM.Grown_Text (Rooms.Text_Room),
            Last_Entry => Rooms.Last_Entry)
      else (Rooms with delta Last_Entry => CCL.Debug_Maps.Grown_Entries (Rooms.Last_Entry)));

   --  A convenience over Compile (which need not terminate, being
   --  recursive over the tree): not itself proved.
   function Compilation_Of (Analysis : CCL.Language.Sized_Analysis) return Sized_Compilation
     with SPARK_Mode => Off
   is
      --  One attempt in Rooms (a parameter, so it may constrain storage).
      function Attempt_In (Rooms : Program_Rooms) return Sized_Compilation
        with Post => Attempt_In'Result.Last_Instruction = Rooms.Last_Instruction;
      function Attempt_In (Rooms : Program_Rooms) return Sized_Compilation is
         Attempt : Sized_Compilation
           (Rooms.Last_Instruction, Rooms.Last_Constant, Rooms.Text_Room, Rooms.Last_Entry);
      begin
         Compile (Analysis, Attempt);
         return Attempt;
      end Attempt_In;
      Rooms : Program_Rooms := First_Rooms (Analysis);
      Attempts_Left : Natural := GROWTH_STEPS;
   begin
      loop
         pragma Loop_Variant (Decreases => Attempts_Left);
         declare
            Attempt : constant Sized_Compilation := Attempt_In (Rooms);
         begin
            if not Outgrown (Rooms, Attempt.Status) or else Attempts_Left = 0 then
               return Attempt;
            end if;
            Rooms := Grown (Rooms, Attempt.Status);
         end;
         Attempts_Left := Attempts_Left - 1;
      end loop;
   end Compilation_Of;
end CCL.Compiler;
