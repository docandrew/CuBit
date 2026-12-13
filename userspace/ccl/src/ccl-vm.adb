with CCL.VM.Machine;
with CCL.VM.Operations;
with CCL.VM.Scalar_Ops;
with CCL.VM.Text_Ops;
with CCL.VM.Data_Ops;
with CCL.VM.List_Ops;
with CCL.VM.Call_Ops;
with CCL.VM.Local_Ops;
with CCL.VM.Results;
with CCL.VM.Verifier_State;
with CCL.VM.Verifier_Tables;
with CCL.VM.Verifier_Sweep;

--  The verifier's sweep and the executor's dispatch loop. Each opcode
--  family's transfer function (CCL.VM.Verifier_*) and step (CCL.VM.*_Ops)
--  is a separate unit with its own contract, so this body's proof context
--  holds only the loops and the opcodes they keep inline (CODE-002).
package body CCL.VM with
   SPARK_Mode => On
is
   use type CCL.Ownership.Ownership_Error;
   use type CCL.Imports.Import_Error;
   use type CCL.Imports.Import_Phase;
   use type Runtime_Stacks.Operation_Result;
   use type CCL.Execution_Budgets.Consume_Result;
   use type CCL.Streams.View_Kind;

   function Value_Image (Types : CCL.Types.Registry; Item : Value) return String is
      D : constant CCL.Types.Description := CCL.Types.Describe (Types, Item.Data_Type);
   begin
      if not Well_Typed (Types, Item) then return "<invalid value>"; end if;
      case Item.Kind is
         when Integer_Value => return Integer_64'Image (Item.Integer);
         when Boolean_Value => return (if Item.Boolean then "true" else "false");
         when Object_Value => return "<object " & CCL.Types.Image (D.Identifier) & ">";
         when Function_Value => return "<function" & Integer_64'Image (Item.Integer) & ">";
         when Resource_Value => return "<resource " & CCL.Types.Image (D.Identifier) & ">";
         --  The characters live in the run's region (Execution_Result).
         when Text_Value => return "<text>";
         when Character_Value => return "'" & Character'Val (Item.Integer) & "'";
         when List_Value => return "<list " & CCL.Types.Image (D.Identifier) & ">";
         when Variant_Value =>
            return CCL.Types.Image (D.Identifier) & "." &
              CCL.Types.Image (D.Parts (Item.Alternative).Identifier) &
              (case D.Parts (Item.Alternative).Payload is
                when CCL.Types.Integer_Type => "(" & Integer_64'Image (Item.Integer) & ")",
                when CCL.Types.Boolean_Type => (if Item.Boolean then "(true)" else "(false)"),
                when others => "");
      end case;
   end Value_Image;


   procedure Verify
     (Candidate : Sized_Program;
      Result    : out Sized_Validated_Program;
      Error     : out Validation_Error)
   is
      use CCL.VM.Verifier_State;
      --  Per instruction of the candidate's storage, which holds its code.
      States : State_Table (0 .. Candidate.Last_Instruction) := [others => (others => <>)];
      Switches : Switch_Table (0 .. Candidate.Last_Instruction) := [others => (others => <>)];
      Length : constant Program_Length := Candidate.Length;
      --  Whole-program stack bound. Each region's own maximum depth, and for
      --  each call site the depth under the callee's frame.
      Own_Max : Region_Demands := [others => 0];
      Base_Max : Call_Demands := [others => [others => 0]];
      Calls : Call_Presence := [others => [others => False]];
   begin
      Result.Checked := False;
      Result.Content := Candidate;
      --  Its code and pool lie in its storage (every later check relies on it).
      if not Fits_Storage (Candidate) then
         Error := Exceeds_Storage;
         return;
      end if;
      Verifier_Tables.Check_Tables (Candidate, Error);
      if Error /= Valid then
         return;
      elsif Length = 0 then
         Error := Empty_Program;
         return;
      elsif Candidate.Dynamic_Locals_Length > Candidate.Locals_Length then
         Error := Invalid_Ownership;
         return;
      end if;

      Verifier_Sweep.Enter (Candidate, States, Error);

      for PC in Instruction_Index range 0 .. Candidate.Last_Instruction loop
         exit when Program_Length (PC) >= Length;
         if Error /= Valid then
            exit;
         elsif not States (PC).Seen then
            Error := Unreachable_Instruction;
            exit;
         end if;

         Verifier_Sweep.Step (Candidate, PC, States, Switches, Own_Max, Base_Max, Calls, Error);
      end loop;

      if Error = Valid and then not Verifier_Tables.Stack_Fits (Own_Max, Base_Max, Calls) then
         Error := Stack_Overflow;
      end if;
      if Error = Valid then
         Verifier_Tables.Check_Ownership (Candidate, Switches, Error);
         if Error = Valid then
            Result.Checked := True;
         end if;
      end if;
   end Verify;

   procedure Initialize
     (Item  : Sized_Validated_Program;
      Fuel  : Natural;
      State : out Sized_Machine_State)
   is
      Initial_Locals_Length : constant Local_Count :=
        Item.Content.Locals_Length - Item.Content.Dynamic_Locals_Length;
   begin
      pragma Assert (Is_Valid (Item));
      State :=
        (Node_Room => State.Node_Room, Slot_Room => State.Slot_Room, Text_Room => State.Text_Room,
         String_Room => State.String_Room, Element_Room => State.Element_Room, List_Room => State.List_Room,
         others => <>);
      CCL.Execution_Budgets.Initialize (State.Execution_Budget, Fuel);
      CCL.Ownership.Initialize (State.Ownership);
      CCL.Imports.Initialize (State.Import_Lifecycle);
      Text_Regions.Initialize (State.Text);
      List_Regions.Initialize (State.Lists);
      if Initial_Locals_Length > 0 then
         State.Terminal := True;
         State.Terminal_Status := Invalid_Bytecode;
      end if;
   end Initialize;

   procedure Initialize_With_Locals
     (Item     : Sized_Validated_Program;
      Fuel     : Natural;
      Values   : Local_Value_Array;
      Count    : Local_Count;
      State    : out Sized_Machine_State;
      Accepted : out Boolean)
   is
      Error : CCL.Ownership.Ownership_Error;
      Initial_Locals_Length : constant Local_Count :=
        Item.Content.Locals_Length - Item.Content.Dynamic_Locals_Length;
   begin
      pragma Assert (Is_Valid (Item));
      State :=
        (Node_Room => State.Node_Room, Slot_Room => State.Slot_Room, Text_Room => State.Text_Room,
         String_Room => State.String_Room, Element_Room => State.Element_Room, List_Room => State.List_Room,
         others => <>);
      CCL.Execution_Budgets.Initialize (State.Execution_Budget, Fuel);
      CCL.Ownership.Initialize (State.Ownership);
      CCL.Imports.Initialize (State.Import_Lifecycle);
      Text_Regions.Initialize (State.Text);
      List_Regions.Initialize (State.Lists);
      Accepted := Count = Initial_Locals_Length;
      if Accepted then
         for Position in 1 .. Count loop
            declare
               Local : constant CCL.Ownership.Binding_Id := Local_At (Position - 1);
            begin
               if Values (Local).Kind in Object_Value | Resource_Value | List_Value or else
                 Values (Local).Kind /= Item.Content.Local_Kinds (Local) or else
                 Values (Local).Type_Tag /= Item.Content.Local_Types (Local) or else
                 Values (Local).Data_Type /= Item.Content.Local_Data_Types (Local) or else
                 not Well_Typed (Item.Content.Data_Types, Values (Local))
               then
                  Accepted := False;
                  exit;
               end if;
            end;
         end loop;
      end if;
      if Accepted then
         State.Locals := Values;
         for Position in 1 .. Count loop
            CCL.Ownership.Declare_Binding
              (State.Ownership, Local_At (Position - 1), Item.Content.Local_Types (Local_At (Position - 1)), Error);
            if Error /= CCL.Ownership.Ownership_Valid then
               Accepted := False;
               exit;
            end if;
         end loop;
      end if;
      if not Accepted then
         State.Terminal := True;
         State.Terminal_Status := Invalid_Bytecode;
      end if;
   end Initialize_With_Locals;

   --  A value as a cell: its scalar fields, whatever its kind (List_Element).
   function To_Slot (Item : Value) return Slot is
     ((Element => (Integer => Item.Integer, Boolean => Item.Boolean,
                   Alternative => (if Item.Kind in Variant_Value | Object_Value then Item.Alternative else 0),
                   Text => Item.Text, Node => Item.Node),
       Items => Item.Items));

   procedure From_Slot
     (Arena : Value_Arena; Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference;
      Item : Slot; Result : out Value; Good : out Boolean)
   is
      Kind : constant Value_Kind := Kind_For_Type (Types, Ref);
      D : constant CCL.Types.Description := CCL.Types.Describe (Types, Ref);
   begin
      Result := (Kind => Kind, Data_Type => Reference_For_Type (Types, Ref), others => <>);
      Good := True;
      case Kind is
         when Integer_Value => Result.Integer := Item.Element.Integer;
         when Boolean_Value => Result.Boolean := Item.Element.Boolean;
         when Character_Value =>
            Good := Item.Element.Integer in 0 .. MAX_CHARACTER_CODE;
            Result.Integer := Item.Element.Integer;
         when Text_Value => Result.Text := Item.Element.Text;
         when List_Value => Result.Items := Item.Items;
         when Variant_Value =>
            Good := Item.Element.Alternative in 1 .. D.Count;
            if Good then
               Result.Alternative := Item.Element.Alternative;
               Result.Integer := Item.Element.Integer;
               Result.Boolean := Item.Element.Boolean;
            end if;
         when Object_Value =>
            if Item.Element.Node = 0 then
               --  A payload variant's unit member, carried inline.
               Good := D.Form = CCL.Types.Sum and then Item.Element.Alternative in 1 .. D.Count and then
                 D.Parts (Item.Element.Alternative).Payload = CCL.Types.Unit_Type;
               if Good then Result.Alternative := Item.Element.Alternative; end if;
            else
               Good := Holds (Arena, Item.Element.Node) and then
                 Arena.Nodes (Item.Element.Node).Data_Type = Ref;
               if Good then
                  Result.Node := Item.Element.Node;
                  if Arena.Nodes (Item.Element.Node).Alternative in CCL.Types.Component_Index then
                     Result.Alternative := Arena.Nodes (Item.Element.Node).Alternative;
                  end if;
               end if;
            end if;
         --  Function values never sit in a slot or list (not Storable).
         when Resource_Value | Function_Value => Good := False;
      end case;
      if not Good then
         Result := (others => <>);
      end if;
   end From_Slot;

   --  Whether Item is a well-formed value of type Ref that may go in a slot
   --  of a node allocated after every node now in the arena.
   function Fits
     (Arena : Value_Arena; Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference; Item : Value)
      return Boolean is
     (Item.Kind = Kind_For_Type (Types, Ref) and then
      Item.Data_Type = Reference_For_Type (Types, Ref) and then
      Item.Copyable and then Item.Type_Tag = 0 and then
      Item.Kind not in Resource_Value and then
      (Item.Kind /= Object_Value or else Item.Node <= Arena.Nodes_Used) and then
      (Item.Kind /= Character_Value or else Item.Integer in 0 .. MAX_CHARACTER_CODE));

   procedure Allocate_Node
     (Arena : in out Value_Arena; Types : CCL.Types.Registry;
      Data_Type : CCL.Types.Type_Reference; Alternative : CCL.Types.Component_Count;
      Components : Component_Values; Count : CCL.Types.Component_Count;
      Result : out Value; Good : out Boolean)
   is
      D : constant CCL.Types.Description := CCL.Types.Describe (Types, Data_Type);
      Expected : constant CCL.Types.Component_Count :=
        (if D.Form = CCL.Types.Product then D.Count
         elsif Alternative in 1 .. D.Count and then D.Parts (Alternative).Payload /= CCL.Types.Unit_Type then 1
         else 0);
   begin
      Result := (others => <>);
      Good := Node_Type (Types, Data_Type) and then Count = Expected and then
        (if D.Form = CCL.Types.Product then Alternative = 0 else Alternative in 1 .. D.Count);
      if Good then
         for P in 1 .. Count loop
            if not Fits (Arena, Types,
                         D.Parts (if D.Form = CCL.Types.Product then P else Alternative).Payload,
                         Components (P))
            then
               Good := False;
            end if;
         end loop;
      end if;
      if not Good then
         return;
      elsif D.Form = CCL.Types.Sum and then Count = 0 then
         --  A unit member: no node. (An empty record still gets one, as in
         --  the interpreter.)
         Result := (Kind => Object_Value, Data_Type => Data_Type,
                    Alternative => (if Alternative in CCL.Types.Component_Index then Alternative else 1),
                    others => <>);
      elsif Arena.Nodes_Used >= Arena.Node_Room or else Arena.Slots_Used > Arena.Slot_Room or else
        Arena.Slot_Room - Arena.Slots_Used < Slots_For (Count)
      then
         Good := False;
      else
         for P in 1 .. Count loop
            Arena.Slots (Arena.Slots_Used + Slots_For (P)) := To_Slot (Components (P));
         end loop;
         Arena.Nodes_Used := Arena.Nodes_Used + 1;
         Arena.Nodes (Arena.Nodes_Used) :=
           (Data_Type => Data_Type, Alternative => Alternative,
            First => Arena.Slots_Used + 1, Count => Count);
         Arena.Slots_Used := Arena.Slots_Used + Slots_For (Count);
         Result := (Kind => Object_Value, Data_Type => Data_Type,
                    Alternative => (if Alternative in CCL.Types.Component_Index then Alternative else 1),
                    Node => Arena.Nodes_Used, others => <>);
      end if;
   end Allocate_Node;

   procedure Component
     (Arena : Value_Arena; Types : CCL.Types.Registry; Owner : Value;
      P : CCL.Types.Component_Index; Result : out Value; Good : out Boolean)
   is
      D : constant CCL.Types.Description := CCL.Types.Describe (Types, Owner.Data_Type);
   begin
      Result := (others => <>);
      Good := Owner.Kind = Object_Value and then Holds (Arena, Owner.Node) and then
        Arena.Nodes (Owner.Node).Data_Type = Owner.Data_Type and then
        P <= Arena.Nodes (Owner.Node).Count and then
        Arena.Nodes (Owner.Node).First <= Arena.Slot_Room - Slots_For (P - 1) and then
        (D.Form = CCL.Types.Product or else Arena.Nodes (Owner.Node).Alternative in CCL.Types.Component_Index);
      if Good then
         declare
            Part : constant CCL.Types.Component_Index :=
              (if D.Form = CCL.Types.Product then P else Arena.Nodes (Owner.Node).Alternative);
         begin
            From_Slot (Arena, Types, D.Parts (Part).Payload,
                       Arena.Slots (Arena.Nodes (Owner.Node).First + Slots_For (P - 1)), Result, Good);
         end;
      end if;
   end Component;

   procedure Copy_Arena (From : Value_Arena; Into : in out Value_Arena) is
   begin
      --  Element by element, in place: an arena may be large.
      for N in Into.Nodes'Range loop
         Into.Nodes (N) := (others => <>);
      end loop;
      for S in Into.Slots'Range loop
         Into.Slots (S) := (others => <>);
      end loop;
      if From.Nodes_Used > 0 and then From.Nodes_Used <= From.Node_Room then
         Into.Nodes (1 .. From.Nodes_Used) := From.Nodes (1 .. From.Nodes_Used);
      end if;
      if From.Slots_Used > 0 and then From.Slots_Used <= From.Slot_Room then
         Into.Slots (1 .. From.Slots_Used) := From.Slots (1 .. From.Slots_Used);
      end if;
      Into.Nodes_Used := Node_Count'Min (From.Nodes_Used, From.Node_Room);
      Into.Slots_Used := Slot_Count'Min (From.Slots_Used, From.Slot_Room);
   end Copy_Arena;

   procedure Copy_State (From : Sized_Machine_State; Into : in out Sized_Machine_State) is
   begin
      Into.Stack := From.Stack;
      Into.PC := From.PC;
      Into.Execution_Budget := From.Execution_Budget;
      Into.Waiting := From.Waiting;
      Into.Waiting_Import := From.Waiting_Import;
      Into.Waiting_Result_Kind := From.Waiting_Result_Kind;
      Into.Waiting_Argument := From.Waiting_Argument;
      Into.Waiting_Receiver := From.Waiting_Receiver;
      Into.Waiting_Owned := From.Waiting_Owned;
      Into.Import_Lifecycle := From.Import_Lifecycle;
      Into.Terminal := From.Terminal;
      Into.Terminal_Status := From.Terminal_Status;
      Into.Has_Value := From.Has_Value;
      Into.Result_Value := From.Result_Value;
      Into.Ownership := From.Ownership;
      Into.Locals := From.Locals;
      Into.Frames := From.Frames;
      Into.Frame_Count := From.Frame_Count;
      Text_Regions.Copy (From.Text, Into.Text);
      List_Regions.Copy (From.Lists, Into.Lists);
      Copy_Arena (From.Arena, Into.Arena);
      Into.Iterations := From.Iterations;
      Into.Iteration_Depth := From.Iteration_Depth;
      Into.Waiting_Stream := From.Waiting_Stream;
      Into.Stream_Request := From.Stream_Request;
      Into.Stream_Result_Type := From.Stream_Result_Type;
      Into.Growable := From.Growable;
   end Copy_State;

   --  Before executing an allocating instruction on a Growable machine, check
   --  whether any region lacks headroom for that instruction's worst-case
   --  allocation. If so (and the room can still grow within its ceiling),
   --  return Grew = True and the doubled target Rooms without touching state.
   procedure Check_Headroom
     (Item   : Sized_Validated_Program;
      State  : Sized_Machine_State;
      Regs   : Machine.Registers;
      Wanted : out Rooms;
      Grew   : out Boolean)
     with Global => null,
          Pre => Program_Length (Regs.PC) < Item.Content.Length and then
                 Regs.PC <= Item.Content.Last_Instruction
   is
      package L renames CCL.List_Operations;
      use type L.Operation;
      use type L.Apply_Operation;

      Ins : constant Instruction := Item.Content.Code (Regs.PC);
      Top, Next : Value;
      Peek_A, Peek_B : Runtime_Stacks.Operation_Result;

      procedure Ensure
        (Current, Used, Extra, Ceiling : Natural; Target : out Natural; Changed : in out Boolean)
      is
         Needed, Doubled : Natural;
      begin
         Target := Current;
         if Extra = 0 or else Used > Ceiling or else Extra > Ceiling - Used then
            return;
         end if;
         Needed := Used + Extra;
         if Needed <= Current or else Current >= Ceiling then
            return;
         end if;
         Doubled := (if Current <= Ceiling / 2 then Current * 2 else Ceiling);
         Target := Natural'Min (Ceiling, Natural'Max (Doubled, Needed));
         if Target > Current then
            Changed := True;
         end if;
      end Ensure;

      procedure Need_Arena (Nodes, Slots : Natural) is
         N_Target, S_Target : Natural;
      begin
         Ensure (Natural (State.Node_Room), Natural (State.Arena.Nodes_Used), Nodes,
                 NODE_CEILING, N_Target, Grew);
         Ensure (Natural (State.Slot_Room), Natural (State.Arena.Slots_Used), Slots,
                 SLOT_CEILING, S_Target, Grew);
         Wanted.Nodes := Node_Room_Count (N_Target);
         Wanted.Slots := Slot_Room_Count (S_Target);
      end Need_Arena;

      procedure Need_Text (Bytes, Strings : Natural) is
         B_Target, V_Target : Natural;
      begin
         Ensure (Natural (State.Text_Room), Text_Regions.Used_Bytes (State.Text), Bytes,
                 TEXT_BYTE_CEILING, B_Target, Grew);
         Ensure (Natural (State.String_Room), Text_Regions.Live_Values (State.Text), Strings,
                 TEXT_VALUE_CEILING, V_Target, Grew);
         Wanted.Text := Text_Regions.Byte_Room (B_Target);
         Wanted.Strings := Text_Regions.Value_Room_Count (V_Target);
      end Need_Text;

      procedure Need_Lists (Elements, Lists : Natural) is
         E_Target, L_Target : Natural;
      begin
         Ensure (Natural (State.Element_Room), List_Regions.Used_Bytes (State.Lists), Elements,
                 LIST_ELEMENT_CEILING, E_Target, Grew);
         Ensure (Natural (State.List_Room), List_Regions.Live_Values (State.Lists), Lists,
                 LIST_VALUE_CEILING, L_Target, Grew);
         Wanted.Elements := List_Regions.Element_Room (E_Target);
         Wanted.Lists := List_Regions.Value_Room_Count (L_Target);
      end Need_Lists;
   begin
      Wanted := Rooms_Of (State);
      Grew := False;
      case Ins.Op is
         when Make_Node =>
            Need_Arena (1, CCL.Types.Maximum_Components);

         when Push_Text | Concat_Text | Text_Builtin | Integer_To_Text | Variant_To_Text =>
            Need_Text (MAX_STRING_BYTES, 1);

         when New_List =>
            if Ins.Immediate in 0 .. Integer_64 (LIST_ELEMENT_CEILING) then
               Need_Lists (Natural (Ins.Immediate), 1);
            end if;

         when Make_Closure =>
            Need_Arena (1, MAX_PARAMETERS);

         when List_Builtin =>
            declare
               Op : L.Operation;
               Known : Boolean;
            begin
               Operations.Find_List_Operation (Ins.Immediate, Op, Known);
               if Known then
                  case Op is
                     when L.Range_Items =>
                        Runtime_Stacks.Peek_At (Regs.Stack, 0, Top, Peek_A);
                        Runtime_Stacks.Peek_At (Regs.Stack, 1, Next, Peek_B);
                        if Peek_A = Runtime_Stacks.Stack_Ok and then Peek_B = Runtime_Stacks.Stack_Ok and then
                          Top.Kind = Integer_Value and then Next.Kind = Integer_Value
                        then
                           declare
                              Size : Natural;
                              Fits : Boolean;
                           begin
                              L.Range_Length (Next.Integer, Top.Integer, LIST_ELEMENT_CEILING, Size, Fits);
                              if Fits then
                                 Need_Lists (Size, 1);
                              end if;
                           end;
                        end if;
                     when L.Split_Text | L.Words_Text | L.Lines_Text =>
                        Runtime_Stacks.Peek_Top (Regs.Stack, Top, Peek_A);
                        if Peek_A = Runtime_Stacks.Stack_Ok and then Top.Kind = Text_Value then
                           declare
                              Len : constant Natural :=
                                Natural'Min (Text_Regions.Length (Top.Text), MAX_STRING_BYTES);
                           begin
                              Need_Lists (Len + 1, 1);
                              Need_Text (Len, Len + 1);
                           end;
                        end if;
                     when L.Join_Items =>
                        Need_Text (MAX_STRING_BYTES, 1);
                     when L.Append_Items =>
                        Runtime_Stacks.Peek_At (Regs.Stack, 0, Top, Peek_A);
                        Runtime_Stacks.Peek_At (Regs.Stack, 1, Next, Peek_B);
                        if Peek_A = Runtime_Stacks.Stack_Ok and then Peek_B = Runtime_Stacks.Stack_Ok and then
                          Top.Kind = List_Value and then Next.Kind = List_Value
                        then
                           declare
                              L1 : constant Natural := List_Regions.Length (Top.Items);
                              L2 : constant Natural := List_Regions.Length (Next.Items);
                           begin
                              if L2 <= LIST_ELEMENT_CEILING - L1 then
                                 Need_Lists (L1 + L2, 1);
                              end if;
                           end;
                        end if;
                     when L.First_Items | L.Last_Items | L.Skip_Items | L.Reverse_Items |
                          L.Sort_Items | L.Distinct_Items | L.Push_Item =>
                        Runtime_Stacks.Peek_Top (Regs.Stack, Top, Peek_A);
                        if Peek_A = Runtime_Stacks.Stack_Ok and then Top.Kind = List_Value then
                           declare
                              Len : constant Natural := List_Regions.Length (Top.Items);
                           begin
                              if Len < LIST_ELEMENT_CEILING then
                                 Need_Lists (Len + 1, 1);
                              end if;
                           end;
                        end if;
                     when L.Sum_Items | L.Min_Items | L.Max_Items | L.Contains_Item | L.Index_Of_Item =>
                        null;
                  end case;
               end if;
            end;

         when List_Apply =>
            if State.Iteration_Depth > 0 and then
              State.Iterations (State.Iteration_Depth).Active and then
              State.Iterations (State.Iteration_Depth).In_Call and then
              State.Iterations (State.Iteration_Depth).At_PC = Regs.PC and then
              State.Iterations (State.Iteration_Depth).Frame_Level = State.Frame_Count
            then
               --  Resuming Flat_Map_Items may grow Built.Items to hold Answer.
               declare
                  It : Iteration renames State.Iterations (State.Iteration_Depth);
               begin
                  if It.Operation = L.Flat_Map_Items then
                     Runtime_Stacks.Peek_Top (Regs.Stack, Top, Peek_A);
                     if Peek_A = Runtime_Stacks.Stack_Ok and then Top.Kind = List_Value then
                        declare
                           Add : constant Natural := List_Regions.Length (Top.Items);
                           Cur_Kept : constant Natural := Count_Of (It.Kept);
                           Cur_Cap : constant Natural := List_Regions.Length (It.Built.Items);
                        begin
                           if Add > 0 and then Add <= LIST_ELEMENT_CEILING - Cur_Kept and then
                             Cur_Kept + Add > Cur_Cap
                           then
                              declare
                                 Need : constant Natural := Cur_Kept + Add;
                                 Doubled : constant Natural :=
                                   (if Cur_Cap <= LIST_ELEMENT_CEILING / 2
                                    then Cur_Cap * 2 else LIST_ELEMENT_CEILING);
                              begin
                                 Need_Lists (Natural'Max (Need, Doubled), 1);
                              end;
                           end if;
                        end;
                     end if;
                  end if;
               end;
            else
               --  Starting a List_Apply: reserve room for Built (and Keys for Sort_By).
               Runtime_Stacks.Peek_Top (Regs.Stack, Top, Peek_A);
               if Peek_A = Runtime_Stacks.Stack_Ok and then Top.Kind = List_Value then
                  declare
                     Len : constant Natural := List_Regions.Length (Top.Items);
                     Extra : constant Natural :=
                       (if Len <= LIST_ELEMENT_CEILING / 2 then 2 * Len + 1 else Len);
                  begin
                     Need_Lists (Extra, 2);
                  end;
               end if;
            end if;

         when others =>
            null;
      end case;
   end Check_Headroom;

   --  A list element and the value it stands for.
   function To_Element (Item : Value) return List_Element is (To_Slot (Item).Element);
   procedure From_Element
     (Arena : Value_Arena; Types : CCL.Types.Registry; List_Type : CCL.Types.Type_Reference;
      Element : List_Element; Item : out Value; Good : out Boolean) is
   begin
      From_Slot (Arena, Types, CCL.Types.Element_Of (Types, List_Type),
                 (Element => Element, Items => <>), Item, Good);
   end From_Element;

   procedure Run
     (Item   : Sized_Validated_Program;
      State  : in out Sized_Machine_State;
      Instructions : Natural;
      Result : out Execution_Result)
     with Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State),
       Post => Fuel_Limit (State) = Fuel_Limit (State)'Old and then
         Is_Well_Formed (Item, State) and then Result.Steps <= Fuel_Limit (State);
   procedure Run
     (Item   : Sized_Validated_Program;
      State  : in out Sized_Machine_State;
      Instructions : Natural;
      Result : out Execution_Result)
   is
      use CCL.VM.Machine;
      Waiting : Boolean := State.Waiting;
      Waiting_Owned : Boolean := State.Waiting_Owned;
      Wanted_Rooms : Rooms := Rooms_Of (State);
      Need_Grow : Boolean := False;
      Regs : Registers :=
        (Stack => State.Stack, PC => State.PC,
         Done => State.Terminal or else State.Waiting or else State.Waiting_Stream,
         Status => State.Terminal_Status);
      Right_Value, Left_Value : Value := (others => <>);
      Stack_Result : Runtime_Stacks.Operation_Result;
      Own_Error : CCL.Ownership.Ownership_Error;
      Import_Error : CCL.Imports.Import_Error;
      Budget_Result : CCL.Execution_Budgets.Consume_Result;
      Slice_Remaining : Natural := Instructions;
      --  The fuel limit at entry: every step keeps it (asserted after each
      --  opcode's arm, so each arm is its own small proof).
      Entry_Fuel : constant Unsigned_32 := Fuel_Limit (State) with Ghost;
   begin
      if Waiting or else (State.Waiting_Stream and then not State.Terminal) then
         Regs.Status := Waiting_For_Host;
      end if;

      pragma Assert
        (Waiting_Owned or else
         CCL.Imports.Phase (State.Import_Lifecycle) not in
           CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);

      loop
         pragma Loop_Invariant
           (not Waiting or else State.Waiting_Import < Item.Content.Imports_Length);
         pragma Loop_Invariant (not Waiting or else Regs.Done);
         pragma Loop_Invariant
           (not Waiting_Owned or else
            (Waiting and then
             CCL.Imports.Phase (State.Import_Lifecycle) in
               CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted));
         pragma Loop_Invariant
           (Waiting_Owned or else
            CCL.Imports.Phase (State.Import_Lifecycle) not in
              CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
         pragma Loop_Invariant (Fuel_Limit (State) = Entry_Fuel);
         exit when Regs.Done or else
           Slice_Remaining = 0 or else
           not CCL.Execution_Budgets.Has_Fuel (State.Execution_Budget);
         --  Running: nothing waits, so no owned import is in flight.
         pragma Assert
           (not Waiting and then not Waiting_Owned and then
            CCL.Imports.Phase (State.Import_Lifecycle) not in
              CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
         if State.Growable and then
           Program_Length (Regs.PC) < Item.Content.Length and then
           Regs.PC <= Item.Content.Last_Instruction
         then
            Check_Headroom (Item, State, Regs, Wanted_Rooms, Need_Grow);
            if Need_Grow then
               Regs.Status := Needs_Growth;
               Regs.Done := True;
               exit;
            end if;
         end if;
         CCL.Execution_Budgets.Consume (State.Execution_Budget, Budget_Result);
         pragma Assert (Fuel_Limit (State) = Entry_Fuel);
         Slice_Remaining := Slice_Remaining - 1;

         if Budget_Result /= CCL.Execution_Budgets.Consumed or else
           Program_Length (Regs.PC) >= Item.Content.Length or else
           Regs.PC > Item.Content.Last_Instruction
         then
            Trap (Regs, State, Invalid_Bytecode);
         else
            declare
               Ins : constant Instruction := Item.Content.Code (Regs.PC);
            begin
               --  Each arm ends asserting the loop's import-phase invariant:
               --  one cut point per arm keeps each proof small.
               case Ins.Op is
                  when Push_Integer | Push_Boolean =>
                     if Program_Length (Regs.PC) + 1 >= Item.Content.Length then
                        Trap (Regs, State, Invalid_Bytecode);
                     else
                        Runtime_Stacks.Push
                          (Regs.Stack,
                           (if Ins.Op = Push_Integer then Integer_Constant (Ins.Immediate)
                            else Boolean_Constant (Ins.Immediate /= 0)),
                           Stack_Result);
                        if Stack_Result = Runtime_Stacks.Stack_Ok then
                           Regs.PC := Regs.PC + 1;
                        else
                           Trap (Regs, State, Invalid_Bytecode);
                        end if;
                     end if;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Add_Integer | Subtract_Integer | Multiply_Integer | Divide_Integer | Modulo_Integer |
                       Abs_Integer | Bit_And_Integer | Bit_Or_Integer | Bit_Xor_Integer |
                       Shift_Left_Integer | Shift_Right_Integer =>
                     Scalar_Ops.Run_Arithmetic (Item, State, Regs);
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Equal_Integer | Less_Integer | Less_Equal_Integer | Equal_Boolean | Equal_Character |
                       Not_Boolean =>
                     Scalar_Ops.Run_Logic (Item, State, Regs);
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Drop =>
                     Runtime_Stacks.Pop (Regs.Stack, Right_Value, Stack_Result);
                     if Stack_Result /= Runtime_Stacks.Stack_Ok or else
                       Program_Length (Regs.PC) + 1 >= Item.Content.Length
                     then
                        Trap (Regs, State, Invalid_Bytecode);
                     else
                        Regs.PC := Regs.PC + 1;
                     end if;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Jump =>
                     if Ins.Target <= Regs.PC or else Program_Length (Ins.Target) >= Item.Content.Length then
                        Trap (Regs, State, Invalid_Bytecode);
                     else
                        Regs.PC := Ins.Target;
                     end if;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Jump_If_False =>
                     Runtime_Stacks.Pop (Regs.Stack, Right_Value, Stack_Result);
                     if Stack_Result /= Runtime_Stacks.Stack_Ok or else
                       Right_Value.Kind /= Boolean_Value or else
                       Ins.Target <= Regs.PC or else
                       Program_Length (Ins.Target) >= Item.Content.Length or else
                       Program_Length (Regs.PC) + 1 >= Item.Content.Length
                     then
                        Trap (Regs, State, Invalid_Bytecode);
                     elsif not Right_Value.Boolean then
                        Regs.PC := Ins.Target;
                     else
                        Regs.PC := Regs.PC + 1;
                     end if;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Call_Function =>
                     --  The arguments stay on the stack as the callee's parameters.
                     if State.Frame_Count = Call_Depth'Last or else
                       Ins.Immediate not in 0 .. Integer_64 (Item.Content.Functions_Length) - 1 or else
                       Program_Length (Regs.PC) + 1 >= Item.Content.Length
                     then
                        Trap (Regs, State, Invalid_Bytecode);
                     else
                        State.Frames (State.Frame_Count) :=
                          (Return_PC => Regs.PC + 1, Callee => Operations.Function_Operand (Ins.Immediate));
                        State.Frame_Count := State.Frame_Count + 1;
                        Regs.PC := Item.Content.Functions (Operations.Function_Operand (Ins.Immediate)).Entry_PC;
                     end if;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Return_Function =>
                     --  Keep the result; drop the parameters beneath it.
                     if State.Frame_Count = 0 then
                        Trap (Regs, State, Invalid_Bytecode);
                     else
                        declare
                           Frame : constant Call_Frame := State.Frames (State.Frame_Count - 1);
                           Count : constant Parameter_Count := Item.Content.Functions (Frame.Callee).Count;
                           Good  : Boolean;
                        begin
                           Runtime_Stacks.Pop (Regs.Stack, Right_Value, Stack_Result);
                           Good := Stack_Result = Runtime_Stacks.Stack_Ok;
                           for P in 1 .. Count loop
                              exit when not Good;
                              Runtime_Stacks.Pop (Regs.Stack, Left_Value, Stack_Result);
                              Good := Stack_Result = Runtime_Stacks.Stack_Ok;
                           end loop;
                           if Good then
                              Runtime_Stacks.Push (Regs.Stack, Right_Value, Stack_Result);
                              Good := Stack_Result = Runtime_Stacks.Stack_Ok;
                           end if;
                           if Good then
                              State.Frames (State.Frame_Count - 1) := (others => <>);
                              State.Frame_Count := State.Frame_Count - 1;
                              Regs.PC := Frame.Return_PC;
                           else
                              Trap (Regs, State, Invalid_Bytecode);
                           end if;
                        end;
                     end if;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Make_Variant | Equal_Variant | Switch_Variant | Copy_Stack | Drop_Under_Top |
                       Project_Field =>
                     Data_Ops.Run_Data (Item, State, Regs);
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Push_Text | Concat_Text | Text_Builtin | Length_Text | Equal_Text | Text_At |
                       Integer_To_Text | Variant_To_Text =>
                     Text_Ops.Run_Text (Item, State, Regs);
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when New_List | Fill_List | Length_List | List_At | List_Builtin | Make_Node | Check_Range =>
                     List_Ops.Run_List (Item, State, Regs);
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Make_Closure | Call_Value | List_Apply =>
                     Call_Ops.Run_Call (Item, State, Regs);
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Initialize_Local | Copy_Local | Move_Local | Drop_Local | Borrow_Local_RO |
                       Return_Local_RO | Borrow_Local_RW | Return_Local_RW | Apply_Local_Disposition =>
                     Local_Ops.Run_Local (Item, State, Regs);
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Halt =>
                     CCL.Ownership.Check_Scope (State.Ownership, Item.Content.Types, Own_Error);
                     if Own_Error /= CCL.Ownership.Ownership_Valid then
                        Regs.Status := Invalid_Bytecode;
                        State.Terminal_Status := Invalid_Bytecode;
                     else
                        Regs.Status := Completed;
                        Runtime_Stacks.Peek_Top (Regs.Stack, State.Result_Value, Stack_Result);
                        if Stack_Result = Runtime_Stacks.Stack_Ok then
                           State.Has_Value := True;
                        end if;
                        State.Terminal_Status := Completed;
                     end if;
                     State.Terminal := True;
                     Regs.Done := True;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Push_Stream =>
                     if Program_Length (Regs.PC) + 1 >= Item.Content.Length then
                        Trap (Regs, State, Invalid_Bytecode);
                     else
                        Runtime_Stacks.Push
                          (Regs.Stack, (Kind => Integer_Value, Integer => Ins.Immediate,
                                        Data_Type => Ins.Data_Type, others => <>),
                           Stack_Result);
                        if Stack_Result = Runtime_Stacks.Stack_Ok then
                           Regs.PC := Regs.PC + 1;
                        else
                           Trap (Regs, State, Invalid_Bytecode);
                        end if;
                     end if;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Stream_View =>
                     --  Pop the stream (and a window's count), then suspend until
                     --  the host's reader answers (Complete_Stream_Call).
                     declare
                        View : CCL.Streams.View_Kind;
                        Known : Boolean;
                        Count : Value := Integer_Constant (1);
                     begin
                        Operations.Find_View (Ins.Immediate, View, Known);
                        Runtime_Stacks.Pop (Regs.Stack, Right_Value, Stack_Result);
                        if Known and then Stack_Result = Runtime_Stacks.Stack_Ok and then
                          View = CCL.Streams.Window_View
                        then
                           Runtime_Stacks.Pop (Regs.Stack, Count, Stack_Result);
                        end if;
                        if not Known or else Stack_Result /= Runtime_Stacks.Stack_Ok or else
                          Right_Value.Kind /= Integer_Value or else Count.Kind /= Integer_Value or else
                          Right_Value.Data_Type /= Ins.Data_Type or else
                          Right_Value.Integer not in 1 .. CCL.Streams.Maximum_Handle
                        then
                           Trap (Regs, State, Invalid_Bytecode);
                        elsif Count.Integer not in 1 .. CCL.Streams.Maximum_Window then
                           Trap (Regs, State, Stream_Window_Out_Of_Range);
                        else
                           State.Waiting_Stream := True;
                           State.Stream_Request :=
                             (Stream => CCL.Streams.Handle (Right_Value.Integer), View => View,
                              Count => CCL.Streams.Window_Length (Count.Integer));
                           State.Stream_Result_Type := Stream_View_Type (Item.Content.Data_Types, Ins.Data_Type, View);
                           Regs.Status := Waiting_For_Host;
                        end if;
                        Regs.Done := True;
                     end;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
                  when Invoke_Import =>
                     declare
                        Import_Number : constant Import_Index := Ins.Import;
                        Operation : constant Import_Declaration := Item.Content.Imports (Import_Number);
                        Argument_Valid : Boolean := True;
                     begin
                        State.Waiting_Receiver := CCL.Resources.No_Reference;
                        if Import_Number < Item.Content.Imports_Length and then
                          (not Operation.Ownership_Argument or else Has_Receiver (Operation))
                        then
                           Runtime_Stacks.Pop (Regs.Stack, Right_Value, Stack_Result);
                           Argument_Valid := Stack_Result = Runtime_Stacks.Stack_Ok and then
                             Right_Value.Kind = Operation.Argument and then
                             Right_Value.Data_Type = Operation.Argument_Data_Type and then
                             Well_Typed (Item.Content.Data_Types, Right_Value) and then
                             Right_Value.Copyable and then Right_Value.Type_Tag = 0;
                        end if;
                        if Import_Number >= Item.Content.Imports_Length or else not Argument_Valid then
                           Regs.Status := Invalid_Bytecode;
                           State.Terminal := True;
                           State.Terminal_Status := Invalid_Bytecode;
                        elsif Operation.Argument = Text_Value and then
                          (not Text_Regions.Is_Valid (State.Text, Right_Value.Text) or else
                           not Within (Text_Regions.Length (Right_Value.Text), Operation.Argument_Text_Limit))
                        then
                           Regs.Status := Host_Argument_Out_Of_Bounds;
                           State.Terminal := True;
                           State.Terminal_Status := Host_Argument_Out_Of_Bounds;
                        elsif Operation.Ownership_Argument then
                           -- A terminal completion has already returned its borrow
                           -- or applied its disposition. Start a fresh lifecycle for
                           -- the next call, never reset an offered/accepted call.
                           if CCL.Imports.Phase (State.Import_Lifecycle) = CCL.Imports.Import_Completed then
                              CCL.Imports.Initialize (State.Import_Lifecycle);
                           end if;
                           CCL.Imports.Offer
                             (State.Import_Lifecycle, Operation.Local, Operation.Transfer,
                              Operation.Cancellation, Operation.Success_Verb, Operation.Failure_Verb,
                              Operation.Cancel_Verb, Import_Error);
                           if Import_Error /= CCL.Imports.Import_Valid then
                              Regs.Status := Invalid_Bytecode;
                              State.Terminal := True;
                              State.Terminal_Status := Invalid_Bytecode;
                           else
                              Waiting := True;
                              Waiting_Owned := True;
                              State.Waiting_Import := Import_Number;
                              State.Waiting_Result_Kind := Operation.Result;
                              if Has_Receiver (Operation) then
                                 State.Waiting_Receiver := State.Locals (Operation.Local).Resource;
                                 State.Waiting_Argument := Right_Value;
                              else
                                 State.Waiting_Argument := State.Locals (Operation.Local);
                              end if;
                              Regs.Status := Waiting_For_Host;
                           end if;
                        else
                           Waiting := True;
                           State.Waiting_Import := Import_Number;
                           State.Waiting_Result_Kind := Operation.Result;
                           State.Waiting_Argument := Right_Value;
                           Waiting_Owned := False;
                           Regs.Status := Waiting_For_Host;
                        end if;
                        Regs.Done := True;
                     end;
                     pragma Assert
                       (Waiting_Owned or else CCL.Imports.Phase (State.Import_Lifecycle) not in
                          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
                     pragma Assert (Fuel_Limit (State) = Entry_Fuel);
               end case;
            end;
         end if;
      end loop;

      if not Regs.Done and then
        not CCL.Execution_Budgets.Has_Fuel (State.Execution_Budget)
      then
         Regs.Status := Fuel_Exhausted;
         State.Terminal := True;
         State.Terminal_Status := Fuel_Exhausted;
      elsif not Regs.Done then
         Regs.Status := Paused;
      end if;

      State.Stack := Regs.Stack;
      State.PC := Regs.PC;
      pragma Assert
        (Waiting_Owned or else
         CCL.Imports.Phase (State.Import_Lifecycle) not in
           CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted);
      State.Waiting := Waiting;
      State.Waiting_Owned := Waiting_Owned;
      Results.Report (Item, State, Regs.Status, Waiting, Waiting_Owned, Result);
      if Regs.Status = Needs_Growth then
         Result.Wanted_Rooms := Wanted_Rooms;
      end if;
   end Run;

   procedure Continue_Execution_For
     (Item : Sized_Validated_Program; State : in out Sized_Machine_State;
      Instructions : Natural; Result : out Execution_Result) is
   begin
      Run (Item, State, Instructions, Result);
   end Continue_Execution_For;

   procedure Continue_Execution
     (Item   : Sized_Validated_Program;
      State  : in out Sized_Machine_State;
      Result : out Execution_Result)
   is
   begin
      Continue_Execution_For
        (Item, State,
         Natural (CCL.Execution_Budgets.Limit (State.Execution_Budget)),
         Result);
   end Continue_Execution;

   function Snapshot (State : Sized_Machine_State) return Machine_Snapshot is
     ((Instruction => State.PC,
       Fuel_Remaining =>
         CCL.Execution_Budgets.Remaining (State.Execution_Budget),
       Steps => CCL.Execution_Budgets.Steps (State.Execution_Budget),
       Waiting => State.Waiting,
       Terminal => State.Terminal,
       Status => State.Terminal_Status));

   procedure Inspect
     (Item   : Sized_Validated_Program;
      State  : Sized_Machine_State;
      Result : out Inspection_Snapshot)
   is
      Stack_Copy : Runtime_Stacks.Stack := State.Stack;
      Stack_Value : Value;
      Stack_Result : Runtime_Stacks.Operation_Result;
      Local : CCL.Ownership.Binding_Id;
      Type_Tag : CCL.Ownership.Type_Id;
   begin
      Result := (others => <>);
      Result.Machine := Snapshot (State);
      Result.Locals_Length := Item.Content.Locals_Length;
      Result.Waiting_Import := State.Waiting_Import;
      Result.Waiting_Result_Kind := State.Waiting_Result_Kind;
      Result.Waiting_Argument := State.Waiting_Argument;
      Result.Waiting_Receiver := State.Waiting_Receiver;
      Result.Waiting_Owned := State.Waiting_Owned;
      Result.Import_Phase := CCL.Imports.Phase (State.Import_Lifecycle);

      for Position in Stack_Index loop
         Runtime_Stacks.Pop (Stack_Copy, Stack_Value, Stack_Result);
         exit when Stack_Result /= Runtime_Stacks.Stack_Ok;
         Result.Stack (Position) := Stack_Value;
         Result.Stack_Length := Depth_After (Position);
      end loop;

      if Item.Content.Locals_Length > 0 then
         for Position in 0 .. Item.Content.Locals_Length - 1 loop
            Local := Local_At (Position);
            Type_Tag := Item.Content.Local_Types (Local);
            Result.Locals (Local) :=
              (Value => State.Locals (Local),
               Kind => Item.Content.Local_Kinds (Local),
               Type_Tag => Type_Tag,
               Mode => Item.Content.Types (Type_Tag).Mode,
               Ownership_State =>
                 CCL.Ownership.State (State.Ownership, Local),
               Read_Borrows =>
                 CCL.Ownership.Read_Borrows (State.Ownership, Local),
               Write_Borrow =>
                 CCL.Ownership.Has_Write_Borrow (State.Ownership, Local));
         end loop;
      end if;
   end Inspect;

   procedure Stop (State : in out Sized_Machine_State) is
   begin
      if not State.Terminal then
         State.Terminal := True;
         State.Terminal_Status := Stopped;
      end if;
   end Stop;

   procedure Complete_Stream_Call
     (Item : Sized_Validated_Program; State : in out Sized_Machine_State;
      Response : Value; Failure : Execution_Status)
   is
      Stack_Result : Runtime_Stacks.Operation_Result;
      Expected : constant CCL.Types.Type_Reference := State.Stream_Result_Type;
   begin
      if not State.Waiting_Stream or else State.Terminal then
         return;
      end if;
      State.Waiting_Stream := False;
      if Failure /= Completed then
         State.Terminal := True;
         State.Terminal_Status := Failure;
      elsif not CCL.Types.Known (Item.Content.Data_Types, Expected) or else
        Response.Kind /= Kind_For_Type (Item.Content.Data_Types, Expected) or else
        Response.Data_Type /= Reference_For_Type (Item.Content.Data_Types, Expected) or else
        not Well_Typed (Item.Content.Data_Types, Response) or else
        not Response.Copyable or else Response.Type_Tag /= 0 or else
        Program_Length (State.PC) + 1 >= Item.Content.Length
      then
         State.Terminal := True;
         State.Terminal_Status := Invalid_Bytecode;
      else
         Runtime_Stacks.Push (State.Stack, Response, Stack_Result);
         if Stack_Result = Runtime_Stacks.Stack_Ok then
            State.PC := State.PC + 1;
         else
            State.Terminal := True;
            State.Terminal_Status := Invalid_Bytecode;
         end if;
      end if;
   end Complete_Stream_Call;

   procedure Complete_Checked_Host_Call
     (Item     : Sized_Validated_Program;
      State    : in out Sized_Machine_State;
      Host_Response : Value;
      Accepted : Boolean;
      Native_Response : Boolean;
      Resource_Response : Boolean := False)
   is
      Import_Error : CCL.Imports.Import_Error;
      --  A stream import's reply is the bare handle: it takes the stream
      --  type the program declared (and Well_Typed checks the handle).
      Response : Value := Host_Response;
      Stack_Result : Runtime_Stacks.Operation_Result;
   begin
      if not State.Waiting or else State.Terminal then
         null;
      elsif not Accepted then
         if State.Waiting_Owned then
            CCL.Imports.Complete
              (State.Import_Lifecycle, State.Ownership, Item.Content.Types,
               CCL.Imports.Import_Failed, Import_Error);
            if Import_Error /= CCL.Imports.Import_Valid then
               State.Terminal := True;
               State.Terminal_Status := Invalid_Bytecode;
               return;
            end if;
         end if;
         State.Waiting := False;
         State.Waiting_Owned := False;
         State.Terminal := True;
         State.Terminal_Status := Host_Call_Failed;
      else
         if State.Waiting_Owned then
            CCL.Imports.Complete
              (State.Import_Lifecycle, State.Ownership, Item.Content.Types,
               CCL.Imports.Import_Succeeded, Import_Error);
            if Import_Error /= CCL.Imports.Import_Valid then
               State.Terminal := True;
               State.Terminal_Status := Invalid_Bytecode;
               return;
            end if;
         end if;
         if Response.Kind = Integer_Value and then Response.Data_Type = CCL.Types.Invalid_Type and then
           CCL.Types.Is_Handle (Item.Content.Data_Types, Item.Content.Imports (State.Waiting_Import).Result_Data_Type)
         then
            Response.Data_Type := Item.Content.Imports (State.Waiting_Import).Result_Data_Type;
         end if;
         if (Response.Kind = Object_Value and then not Native_Response) or else
           (Response.Kind = Resource_Value and then not Resource_Response) or else
           Response.Kind /= State.Waiting_Result_Kind or else
           Response.Data_Type /= Item.Content.Imports (State.Waiting_Import).Result_Data_Type or else
           not Well_Typed (Item.Content.Data_Types, Response) or else
           Response.Copyable /= (Response.Kind /= Resource_Value) or else
           Response.Type_Tag /= Item.Content.Imports (State.Waiting_Import).Result_Type_Tag or else
           Program_Length (State.PC) + 1 >= Item.Content.Length
         then
            State.Terminal := True;
            State.Terminal_Status := Invalid_Bytecode;
         else
            Runtime_Stacks.Push (State.Stack, Response, Stack_Result);
            if Stack_Result = Runtime_Stacks.Stack_Ok then
               State.PC := State.PC + 1;
            else
               State.Terminal := True;
               State.Terminal_Status := Invalid_Bytecode;
            end if;
         end if;
         State.Waiting := False;
         State.Waiting_Owned := False;
      end if;
   end Complete_Checked_Host_Call;

   procedure Complete_Host_Call
     (Item : Sized_Validated_Program; State : in out Sized_Machine_State;
      Response : Value; Accepted : Boolean) is
   begin
      Complete_Checked_Host_Call (Item, State, Response, Accepted, False);
   end Complete_Host_Call;

   procedure Acknowledge_Host_Submission
     (Item     : Sized_Validated_Program;
      State    : in out Sized_Machine_State;
      Accepted : Boolean)
   is
      Import_Error : CCL.Imports.Import_Error;
   begin
      if not State.Waiting or else not State.Waiting_Owned or else
        State.Terminal
      then
         null;
      elsif Accepted then
         CCL.Imports.Accept_Submission
           (State.Import_Lifecycle, State.Ownership, Item.Content.Types,
            Import_Error);
         if Import_Error /= CCL.Imports.Import_Valid then
            State.Terminal := True;
            State.Terminal_Status := Invalid_Bytecode;
         end if;
      else
         CCL.Imports.Reject_Submission
           (State.Import_Lifecycle, Import_Error);
         State.Terminal := True;
         if Import_Error = CCL.Imports.Import_Valid then
            State.Waiting := False;
            State.Waiting_Owned := False;
            State.Terminal_Status := Host_Call_Failed;
         else
            State.Terminal_Status := Invalid_Bytecode;
         end if;
      end if;
   end Acknowledge_Host_Submission;

   procedure Execute
     (Item   : Sized_Validated_Program;
      Fuel   : Natural;
      Result : out Execution_Result)
   is
      State : Machine_State;
   begin
      Initialize (Item, Fuel, State);
      Continue_Execution (Item, State, Result);
   end Execute;
end CCL.VM;
