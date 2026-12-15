with Interfaces;
with CCL.Ownership;
with CCL.Ownership.Bytecode;
with CCL.Imports;
with CCL.Bounded_Stacks;
with CCL.Execution_Budgets;
with CCL.Types;
with CCL.Types.Shapes;
with CCL.Objects;
with CCL.Resources;
with CCL.Streams;
with CCL.Secondary_Stacks;
with CCL.Secondary_Arrays;
with CCL.List_Operations;

package CCL.VM with
   SPARK_Mode => On
is
   use Interfaces;
   use type CCL.Types.Type_Reference;
   use type CCL.Types.Shape;
   use type CCL.Resources.Reference;

   --  A program's code: a named ceiling (CAPACITY, the most one program may
   --  hold) and the room of the default Program subtype. Storage is sized
   --  by what a program holds (Sized_Program's discriminants): a compilation
   --  starts at the default room and doubles it until the program fits or
   --  the ceiling refuses it (CCL.Compiler.Program_Full).
   INSTRUCTION_CEILING  : constant := CCL.Ownership.Bytecode.CODE_CEILING;
   DEFAULT_INSTRUCTIONS : constant := CCL.Ownership.Bytecode.DEFAULT_CODE;
   --  Functions per program ("Functions" below).
   MAX_FUNCTIONS    : constant := 64;
   MAX_STACK_DEPTH  : constant := 64;
   MAX_IMPORTS      : constant := 16;

   --  Each dimension is its own type, so a count or index of one kind never
   --  flows into another without one of the named conversions below.
   type Instruction_Index is mod INSTRUCTION_CEILING;
   type Stack_Index is range 0 .. MAX_STACK_DEPTH - 1;
   type Program_Length is range 0 .. INSTRUCTION_CEILING;
   type Stack_Depth is range 0 .. MAX_STACK_DEPTH;
   type Import_Count is range 0 .. MAX_IMPORTS;
   subtype Import_Index is Import_Count range 0 .. MAX_IMPORTS - 1;
   --  A program's locals are its first Local_Count ownership bindings, and
   --  its ownership types the first Type_Count type ids.
   type Local_Count is range 0 .. CCL.Ownership.MAX_BINDINGS;
   type Type_Count is range 0 .. CCL.Ownership.MAX_TYPES;
   function Declared_Local (Local : CCL.Ownership.Binding_Id; Count : Local_Count) return Boolean is
     (Local_Count (Local) < Count);
   function Declared_Type (Id : CCL.Ownership.Type_Id; Count : Type_Count) return Boolean is
     (Type_Count (Id) < Count);
   --  The binding at 0-based position Position of the locals.
   function Local_At (Position : Local_Count) return CCL.Ownership.Binding_Id is
     (CCL.Ownership.Binding_Id (Position))
     with Pre => Position < Local_Count'Last;
   type Local_Type_Array is
     array (CCL.Ownership.Binding_Id) of CCL.Ownership.Type_Id;

   type Value_Kind is
     (Integer_Value, Boolean_Value, Variant_Value, Object_Value, Resource_Value, Text_Value,
      Character_Value, List_Value, Function_Value);
   for Value_Kind use
     (Integer_Value => 0, Boolean_Value => 1, Variant_Value => 2, Object_Value => 3,
      Resource_Value => 4, Text_Value => 5, Character_Value => 6, List_Value => 7,
      Function_Value => 8);
   for Value_Kind'Size use 8;
   subtype Scalar_Kind is Value_Kind range Integer_Value .. Boolean_Value;

   --  The value arena (docs/ccl-bytecode-format.md, step 4): the records and
   --  payload variants a run builds or copies in from the host. An
   --  Object_Value holds a node index (0 for a payload variant's unit
   --  alternative).
   --  A machine's storage is sized by what it holds (Sized_Machine_State's
   --  rooms): it starts at the DEFAULT_ rooms (Machine_State) and a host
   --  that admits a larger value grows it by copying
   --  (CCL.VM.Native_Objects.Grow), up to the named ceilings (CAPACITY).
   DEFAULT_VALUE_NODES : constant := 512;
   DEFAULT_VALUE_SLOTS : constant := 2_048;
   NODE_CEILING : constant := 2 ** 21;
   SLOT_CEILING : constant := 2 ** 23;
   type Node_Count is range 0 .. NODE_CEILING;
   subtype Node_Index is Node_Count range 1 .. NODE_CEILING;
   subtype Node_Room_Count is Node_Count range 1 .. NODE_CEILING;
   --  Slot positions run one past the last slot: a node's First when it
   --  ends the arena.
   type Slot_Position is range 0 .. SLOT_CEILING + 1;
   subtype Slot_Count is Slot_Position range 0 .. SLOT_CEILING;
   subtype Slot_Index is Slot_Position range 1 .. SLOT_CEILING;
   subtype Slot_Room_Count is Slot_Position range 1 .. SLOT_CEILING;

   --  Text (docs/ccl-bytecode-format.md, "Version 8 plan", step 2): a run's
   --  strings live in a bounded region of its machine state; a Text_Value
   --  holds a checked descriptor into it, never a pointer, so the state
   --  stays serializable. Literals come from the program's constant pool.
   --  A string holds at most 8 KiB (a page image's text), a host-owned
   --  text value (CCL.Host_Values.Text), and so a result's text, at most
   --  1 KiB. The text region starts at DEFAULT_TEXT_BYTES in
   --  DEFAULT_TEXT_VALUES strings and grows with the machine.
   MAX_STRING_BYTES   : constant := CCL.Objects.Maximum_Text_Bytes;
   MAX_HOST_TEXT      : constant := 1_024;
   DEFAULT_TEXT_BYTES  : constant := 65_536;
   DEFAULT_TEXT_VALUES : constant := 512;
   TEXT_BYTE_CEILING   : constant := 2 ** 26;
   TEXT_VALUE_CEILING  : constant := 2 ** 21;
   MAX_RESULT_TEXT    : constant := MAX_HOST_TEXT;
   --  The constant pool: its entries and its text, each a named ceiling
   --  (CAPACITY) and the default Program subtype's room, grown as the code is.
   CONSTANT_CEILING       : constant := 2 ** 16;
   CONSTANT_BYTE_CEILING  : constant := 2 ** 24;
   DEFAULT_CONSTANTS      : constant := 32;
   DEFAULT_CONSTANT_BYTES : constant := 4_096;
   package Text_Regions is new CCL.Secondary_Stacks
     (Capacity => TEXT_BYTE_CEILING, Max_Values => TEXT_VALUE_CEILING,
      Max_String_Length => MAX_STRING_BYTES);
   type Constant_Count is range 0 .. CONSTANT_CEILING;
   subtype Constant_Index is Constant_Count range 0 .. CONSTANT_CEILING - 1;
   --  Byte positions in the constant pool's text, one past its end for an
   --  empty constant there.
   type Constant_Position is range 0 .. CONSTANT_BYTE_CEILING + 1;
   subtype Constant_Length is Constant_Position range 0 .. CONSTANT_BYTE_CEILING;
   subtype Constant_First is Constant_Position range 1 .. CONSTANT_BYTE_CEILING + 1;
   --  The room of a pool's text (a Sized_Program discriminant).
   subtype Constant_Text_Room is Positive range 1 .. CONSTANT_BYTE_CEILING;
   type Text_Constant is record
      First  : Constant_First := 1;
      Length : Constant_Length := 0;
   end record;
   type Text_Constants is array (Constant_Index range <>) of Text_Constant;
   --  Whether a pool entry lies inside a pool text of Room bytes.
   function In_Pool (Item : Text_Constant; Room : Constant_Text_Room) return Boolean is
     (Item.First - 1 <= Constant_Position (Room) and then
      Item.Length <= Constant_Position (Room) - (Item.First - 1));
   type Result_Text_Length is range 0 .. MAX_RESULT_TEXT;
   type Result_Text is record
      Length : Result_Text_Length := 0;
      Data   : String (1 .. MAX_RESULT_TEXT) := [others => ' '];
   end record;
   --  Text crossing a host import, and an import contract's text limit: up
   --  to a whole string (an object image's text bound,
   --  CCL.Objects.Maximum_Text_Bytes). A plain host text value holds at most
   --  MAX_HOST_TEXT of it (CCL.Host_Values.To_Host_Limit).
   type Import_Text_Length is range 0 .. MAX_STRING_BYTES;
   type Import_Text is record
      Length : Import_Text_Length := 0;
      Data   : String (1 .. MAX_STRING_BYTES) := [others => ' '];
   end record;
   --  A record or list result's printed literal is as long as the value
   --  (Native_Objects.Result_Literal prints it into a string of exactly
   --  its length), up to LITERAL_CEILING (CAPACITY: Result_Too_Large).
   LITERAL_CEILING : constant := 2 ** 27;
   type Literal_Length is range 0 .. LITERAL_CEILING;
   --  The characters each text record holds, and how many.
   function Length_Of (Item : Result_Text) return Natural is (Natural (Item.Length))
     with Post => Length_Of'Result <= MAX_RESULT_TEXT;
   function Image (Item : Result_Text) return String is (Item.Data (1 .. Length_Of (Item)));
   function Length_Of (Item : Import_Text) return Natural is (Natural (Item.Length))
     with Post => Length_Of'Result <= MAX_STRING_BYTES;
   function Image (Item : Import_Text) return String is (Item.Data (1 .. Length_Of (Item)));
   --  Whether Count bytes fit an import text limit.
   function Within (Count : Natural; Limit : Import_Text_Length) return Boolean is
     (Count <= Natural (Limit));

   --  Lists (step 3): a run's lists live in a bounded region of its machine
   --  state, as strings do; a List_Value holds a checked descriptor and
   --  names its List<T> type in Data_Type. Elements across all lists of a
   --  run and live lists start at the DEFAULT_ rooms and grow with the
   --  machine; MAX_LIST_RESULT elements of a scalar list are carried out.
   DEFAULT_LIST_ELEMENTS : constant := 4_096;
   DEFAULT_LIST_VALUES   : constant := 512;
   LIST_ELEMENT_CEILING  : constant := 2 ** 22;
   LIST_VALUE_CEILING    : constant := 2 ** 21;
   MAX_LIST_RESULT   : constant := 64;
   --  One element: a value's scalar fields, read back by the element type.
   --  Integer holds an Integer, a Character's code or a scalar variant's
   --  Integer payload; Boolean a Boolean or Boolean payload; Alternative a
   --  variant's member; Text a String; Node a record or payload variant.
   type List_Element is record
      Integer : Integer_64 := 0;
      Boolean : Standard.Boolean := False;
      Alternative : CCL.Types.Component_Count := 0;
      Text : Text_Regions.String_Value;
      Node : Node_Count := 0;
   end record;
   Null_List_Element : constant List_Element := (others => <>);
   type List_Element_Array is array (Positive range <>) of List_Element;
   package List_Regions is new CCL.Secondary_Arrays
     (Element_Type => List_Element, Null_Element => Null_List_Element,
      Element_Array => List_Element_Array,
      Capacity => LIST_ELEMENT_CEILING, Max_Values => LIST_VALUE_CEILING);

   type Value is record
      Kind    : Value_Kind := Integer_Value;
      Integer : Integer_64 := 0;
      Boolean : Standard.Boolean := False;
      Type_Tag : CCL.Ownership.Type_Id := 0;
      Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      Alternative : CCL.Types.Component_Index := 1;
      Copyable : Standard.Boolean := True;
      Node : Node_Count := 0;
      Resource : CCL.Resources.Reference := CCL.Resources.No_Reference;
      Text : Text_Regions.String_Value;
      Items : List_Regions.Array_Value;
   end record;

   --  A list result: its first elements as values (Integer, Boolean; a
   --  Character as its code; an enumeration member as its position) or, for
   --  strings, as consecutive slices of List_Text ending at List_Text_Ends.
   type List_Result_Count is range 0 .. MAX_LIST_RESULT;
   subtype List_Result_Index is List_Result_Count range 1 .. MAX_LIST_RESULT;
   type List_Result_Values is array (List_Result_Index) of Value;
   type List_Result_Ends is array (List_Result_Index) of Result_Text_Length;
   --  String element I of a list result: its slice of Text.
   function List_Piece
     (Text : Result_Text; Ends : List_Result_Ends; I : List_Result_Index) return String is
     (Text.Data (Natural (if I = List_Result_Index'First then 0 else Ends (I - 1)) + 1 ..
                 Natural (Ends (I))));
   --  Elements across all lists of a run (a list's length, a position in it).
   type List_Element_Count is range 0 .. LIST_ELEMENT_CEILING;
   function Element_Count (Items : List_Regions.Array_Value) return List_Element_Count is
     (List_Element_Count (List_Regions.Length (Items)));
   --  How many of Total a list result carries out.
   function Carried (Total : List_Element_Count) return List_Result_Count is
     (if Total >= MAX_LIST_RESULT then List_Result_Count'Last else List_Result_Count (Total));
   function Count_Of (Count : List_Result_Count) return Natural is (Natural (Count));
   function Count_Of (Count : List_Element_Count) return Natural is (Natural (Count));

   function Integer_Constant (Item : Integer_64) return Value is
     ((Kind => Integer_Value, Integer => Item, others => <>));

   function Boolean_Constant (Item : Standard.Boolean) return Value is
     ((Kind => Boolean_Value, Boolean => Item, others => <>));

   --  A character is its code in Integer.
   MAX_CHARACTER_CODE : constant := Character'Pos (Character'Last);
   function Character_Constant (Item : Character) return Value is
     ((Kind => Character_Value, Integer => Integer_64 (Character'Pos (Item)), others => <>));

   function With_Type
     (Item : Value; Type_Tag : CCL.Ownership.Type_Id) return Value is
     ((Kind => Item.Kind, Integer => Item.Integer, Boolean => Item.Boolean,
       Type_Tag => Type_Tag, Data_Type => Item.Data_Type, Alternative => Item.Alternative,
       Copyable => Item.Copyable, Node => Item.Node,
       Resource => Item.Resource, Text => Item.Text, Items => Item.Items));

   function Native_Object_Type
     (Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference) return Boolean is
     (CCL.Objects.Persistable (Types, Ref) and then
      Ref not in CCL.Types.Integer_Type | CCL.Types.Boolean_Type and then
      not CCL.Types.Is_Scalar_Sum (Types, Ref) and then not CCL.Types.Is_List (Types, Ref));
   function Known_Value_Type
     (Types : CCL.Types.Registry; Kind : Value_Kind; Ref : CCL.Types.Type_Reference) return Boolean is
     (case Kind is
        --  An Integer carrying a stream or task type is a session handle.
        when Integer_Value => Ref = CCL.Types.Invalid_Type or else CCL.Types.Is_Handle (Types, Ref),
        when Boolean_Value => Ref = CCL.Types.Invalid_Type,
        when Variant_Value => CCL.Types.Is_Scalar_Sum (Types, Ref),
        when Object_Value => Native_Object_Type (Types, Ref),
        when Resource_Value => CCL.Types.Known (Types, Ref) and then
          CCL.Types.Describe (Types, Ref).Form = CCL.Types.Resource,
        --  A handler crosses as an inert function reference (an argument).
        when Function_Value => Ref = CCL.Types.Handler_Type,
        --  A list crosses as an image (copied into the run's list region).
        when List_Value => CCL.Types.Is_List (Types, Ref) and then CCL.Objects.Persistable (Types, Ref),
        --  Text lives in the run's region, and neither text nor characters
        --  cross the host boundary yet: only compiler-created locals hold them.
        when Text_Value | Character_Value => False);
   --  How a value of type Ref lives in a run: one representation per type.
   --  A range subtype is an Integer; a record or payload variant is an
   --  Object_Value in the arena, whether built here or copied in.
   function Kind_For_Type
     (Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference) return Value_Kind is
     (if Ref = CCL.Types.Integer_Type then Integer_Value
      elsif Ref = CCL.Types.Boolean_Type then Boolean_Value
      elsif Ref = CCL.Types.String_Type then Text_Value
      elsif Ref = CCL.Types.Character_Type then Character_Value
      elsif Ref = CCL.Types.Handler_Type then Function_Value
      elsif CCL.Types.Describe (Types, Ref).Form = CCL.Types.Bounded then Integer_Value
      elsif CCL.Types.Describe (Types, Ref).Form = CCL.Types.Resource then Resource_Value
      --  A stream or task is its session handle: an Integer carrying its type.
      elsif CCL.Types.Is_Handle (Types, Ref) then Integer_Value
      elsif CCL.Types.Is_List (Types, Ref) then List_Value
      elsif CCL.Types.Is_Function (Types, Ref) then Function_Value
      elsif CCL.Types.Is_Scalar_Sum (Types, Ref) then Variant_Value else Object_Value);
   --  The data type a value of type Ref carries on the stack: none for the
   --  types its kind already says.
   function Reference_For_Type
     (Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference) return CCL.Types.Type_Reference is
     (if Kind_For_Type (Types, Ref) in Integer_Value | Boolean_Value | Text_Value | Character_Value and then
        not CCL.Types.Is_Handle (Types, Ref)
      then CCL.Types.Invalid_Type else Ref);
   --  What a view of a stream of type Stream_Type yields: its element type
   --  (latest), the list of it (window) or Integer (arrived, lost).
   --  Invalid_Type when Stream_Type is not a stream, or the list does not
   --  exist in Types.
   function Stream_View_Type
     (Types : CCL.Types.Registry; Stream_Type : CCL.Types.Type_Reference;
      View : CCL.Streams.View_Kind) return CCL.Types.Type_Reference is
     (if CCL.Streams."=" (View, CCL.Streams.Wait_View) then
        --  wait takes a task, and yields its result type.
        (if CCL.Types.Is_Task (Types, Stream_Type)
         then CCL.Types.Task_Result (Types, Stream_Type) else CCL.Types.Invalid_Type)
      elsif not CCL.Types.Is_Stream (Types, Stream_Type) then CCL.Types.Invalid_Type
      else
        (case View is
            when CCL.Streams.Latest_View => CCL.Types.Stream_Element (Types, Stream_Type),
            when CCL.Streams.Window_View =>
               CCL.Types.List_Of (Types, CCL.Types.Stream_Element (Types, Stream_Type)),
            when CCL.Streams.Arrived_View | CCL.Streams.Lost_View => CCL.Types.Integer_Type,
            when CCL.Streams.Wait_View => CCL.Types.Invalid_Type));

   --  A record or payload variant the arena holds.
   function Node_Type
     (Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference) return Boolean is
     (CCL.Objects.Storable (Types, Ref) and then
      CCL.Types.Describe (Types, Ref).Form in CCL.Types.Product | CCL.Types.Sum and then
      not CCL.Types.Is_Scalar_Sum (Types, Ref));
   --  A List<T> a run holds: any storable element except another list.
   function Supported_List
     (Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference) return Boolean is
     (CCL.Types.Is_List (Types, Ref) and then CCL.Objects.Storable (Types, Ref));
   function Element_Kind
     (Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference) return Value_Kind is
     (Kind_For_Type (Types, CCL.Types.Element_Of (Types, Ref)));
   function Element_Data_Type
     (Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference) return CCL.Types.Type_Reference is
     (Reference_For_Type (Types, CCL.Types.Element_Of (Types, Ref)));

   function Value_Image (Types : CCL.Types.Registry; Item : Value) return String;
   function Well_Typed (Types : CCL.Types.Registry; Item : Value) return Boolean is
     (if Item.Kind = Resource_Value then
         Known_Value_Type (Types, Item.Kind, Item.Data_Type) and then
         not Item.Copyable and then Item.Resource /= CCL.Resources.No_Reference and then
         Item.Node = 0
      elsif Item.Resource /= CCL.Resources.No_Reference then False
      elsif Item.Kind = Object_Value then
         Node_Type (Types, Item.Data_Type) and then
         (Item.Node /= 0 or else
          (CCL.Types.Describe (Types, Item.Data_Type).Form = CCL.Types.Sum and then
           Item.Alternative <= CCL.Types.Describe (Types, Item.Data_Type).Count and then
           CCL.Types.Describe (Types, Item.Data_Type).Parts (Item.Alternative).Payload =
             CCL.Types.Unit_Type))
      elsif Item.Node /= 0 then False
      elsif Item.Kind = List_Value then Supported_List (Types, Item.Data_Type)
      elsif Item.Kind = Function_Value then
         (CCL.Types.Is_Function (Types, Item.Data_Type) or else
          (Item.Data_Type = CCL.Types.Handler_Type and then Item.Node = 0)) and then
         Item.Integer in 0 .. MAX_FUNCTIONS - 1
      elsif Item.Kind = Character_Value then
         Item.Data_Type = CCL.Types.Invalid_Type and then Item.Integer in 0 .. MAX_CHARACTER_CODE
      elsif Item.Kind = Integer_Value and then Item.Data_Type /= CCL.Types.Invalid_Type then
         CCL.Types.Is_Handle (Types, Item.Data_Type) and then
         Item.Integer in 1 .. CCL.Streams.Maximum_Handle
      elsif Item.Kind /= Variant_Value then Item.Data_Type = CCL.Types.Invalid_Type
      else CCL.Types.Is_Scalar_Sum (Types, Item.Data_Type) and then
         Item.Alternative <= CCL.Types.Describe (Types, Item.Data_Type).Count);

   type Local_Value_Array is
     array (CCL.Ownership.Binding_Id) of Value;
   type Local_Kind_Array is
     array (CCL.Ownership.Binding_Id) of Value_Kind;
   type Local_Data_Type_Array is
     array (CCL.Ownership.Binding_Id) of CCL.Types.Type_Reference;

   type Op_Code is
     (Halt,
      Push_Integer,
      Push_Boolean,
      Add_Integer,
      Equal_Integer,
      Not_Boolean,
      Drop,
      Jump,
      Jump_If_False,
      Invoke_Import,
      Copy_Local,
      Move_Local,
      Drop_Local,
      Borrow_Local_RO,
      Return_Local_RO,
      Borrow_Local_RW,
      Return_Local_RW,
      Apply_Local_Disposition,
      Initialize_Local,
      Multiply_Integer,
      Divide_Integer,
      Modulo_Integer,
      Make_Variant,
      Equal_Variant,
      Switch_Variant,
      Copy_Stack,
      Drop_Under_Top,
      Project_Field,
      Subtract_Integer,
      Less_Integer,
      Less_Equal_Integer,
      Equal_Boolean,
      Call_Function,
      Return_Function,
      --  Text: Push_Text pushes constant Immediate; Concat_Text joins the
      --  two top texts (left below right); Length_Text and Equal_Text.
      Push_Text,
      Concat_Text,
      Length_Text,
      Equal_Text,
      --  A string built-in (CCL.Text_Operations): Immediate is the
      --  operation; its operands are below the subject on the stack.
      Text_Builtin,
      --  Characters and to-string. Text_At pops an index (1-based) and the
      --  text below it. Variant_To_Text names its enumeration in Data_Type.
      Equal_Character,
      Text_At,
      Integer_To_Text,
      Variant_To_Text,
      --  Lists; Data_Type names the List<T>. New_List reserves Immediate
      --  elements; Fill_List pops an element into position Immediate of the
      --  list below it, which stays; List_At pops an index and a list.
      New_List,
      Fill_List,
      Length_List,
      List_At,
      --  A list built-in (CCL.List_Operations): Immediate is the operation,
      --  Data_Type the subject's list type (the result's, for range and
      --  split); its operands are below the subject on the stack.
      List_Builtin,
      --  A record (Alternative 0) or payload-variant member built in the
      --  arena (step 4): pops the record's components, or the member's
      --  payload; a unit member pops nothing.
      Make_Node,
      --  An Integer entering a position of the range type in Data_Type
      --  (step 5): kept within its bounds, or Range_Error.
      Check_Range,
      --  Function values (step 6): Make_Closure makes a value of the function
      --  type in Data_Type for function Immediate, popping its captures;
      --  Call_Value pops the arguments and the function value beneath them,
      --  then calls it with the captures ahead of the arguments.
      Make_Closure,
      Call_Value,
      --  each, where, fold, any, all, count and sort-by
      --  (CCL.List_Operations.Apply_Operation in Immediate) over the list
      --  type in Data_Type. Resumable: each element is an ordinary call whose
      --  return comes back to this instruction, with the iteration's state in
      --  the machine (no loop in the code, no recursion in the VM).
      List_Apply,
      --  Streams (docs/ccl-streams.md). Push_Stream pushes the session's
      --  stream Immediate as a value of the stream type in Data_Type: an
      --  Integer handle that no arithmetic or comparison accepts.
      --  Stream_View (CCL.Streams.View_Kind in Immediate) pops the stream
      --  in Data_Type, and for a window the count below it, then suspends
      --  for the host's reader (Waiting_For_Host with Stream_Requested).
      Push_Stream,
      Stream_View,
      --  Scalar math & bitwise integer operations.
      Abs_Integer,
      Bit_And_Integer,
      Bit_Or_Integer,
      Bit_Xor_Integer,
      Shift_Left_Integer,
      Shift_Right_Integer);
   for Op_Code use
     (Halt                    => 0,
      Push_Integer            => 1,
      Push_Boolean            => 2,
      Add_Integer             => 3,
      Equal_Integer           => 4,
      Not_Boolean             => 5,
      Drop                    => 6,
      Jump                    => 7,
      Jump_If_False           => 8,
      Invoke_Import           => 9,
      Copy_Local              => 10,
      Move_Local              => 11,
      Drop_Local              => 12,
      Borrow_Local_RO         => 13,
      Return_Local_RO         => 14,
      Borrow_Local_RW         => 15,
      Return_Local_RW         => 16,
      Apply_Local_Disposition => 17,
      Initialize_Local        => 18,
      Multiply_Integer        => 19,
      Divide_Integer          => 20,
      Modulo_Integer          => 21,
      Make_Variant            => 22,
      Equal_Variant           => 23,
      Switch_Variant          => 24,
      Copy_Stack              => 25,
      Drop_Under_Top          => 26,
      Project_Field           => 27,
      Subtract_Integer        => 28,
      Less_Integer            => 29,
      Less_Equal_Integer      => 30,
      Equal_Boolean           => 31,
      Call_Function           => 32,
      Return_Function         => 33,
      Push_Text               => 34,
      Concat_Text             => 35,
      Length_Text             => 36,
      Equal_Text              => 37,
      Text_Builtin            => 38,
      Equal_Character         => 39,
      Text_At                 => 40,
      Integer_To_Text         => 41,
      Variant_To_Text         => 42,
      New_List                => 43,
      Fill_List               => 44,
      Length_List             => 45,
      List_At                 => 46,
      List_Builtin            => 47,
      Make_Node               => 48,
      Check_Range             => 49,
      Make_Closure            => 50,
      Call_Value              => 51,
      List_Apply              => 52,
      Push_Stream             => 53,
      Stream_View             => 54,
      Abs_Integer             => 55,
      Bit_And_Integer         => 56,
      Bit_Or_Integer          => 57,
      Bit_Xor_Integer         => 58,
      Shift_Left_Integer      => 59,
      Shift_Right_Integer     => 60);
   for Op_Code'Size use 8;

   type Authority_Class is
     (No_Authority,
      Observe_Authority,
      Control_Authority,
      Secret_Use_Authority,
      Network_Authority);
   for Authority_Class use
     (No_Authority         => 0,
      Observe_Authority    => 1,
      Control_Authority    => 2,
      Secret_Use_Authority => 3,
      Network_Authority    => 4);
   for Authority_Class'Size use 8;

   type Import_Declaration is record
      Argument  : Value_Kind := Integer_Value;
      Result    : Value_Kind := Integer_Value;
      Argument_Data_Type, Result_Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      --  A text argument or reply: the longest the contract allows, in bytes
      --  (0 for other kinds). The VM refuses a longer argument before the
      --  host sees it, and a longer reply.
      Argument_Text_Limit, Result_Text_Limit : Import_Text_Length := 0;
      Result_Type_Tag : CCL.Ownership.Type_Id := 0;
      Receiver_Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      -- When present, Local is an owned resource receiver. Argument is a
      -- separate, unrestricted data operand, never part of the authority.
      -- A resource result is moved onto the operand stack under this declared
      -- ownership type. Data results retain the canonical unrestricted tag 0.
      Authority : Authority_Class := No_Authority;
      Binding   : Unsigned_32 := 0;
      Ownership_Argument : Boolean := False;
      Local       : CCL.Ownership.Binding_Id := 0;
      Transfer    : CCL.Imports.Transfer_Mode := CCL.Imports.Copy_Argument;
      Cancellation : CCL.Imports.Cancellation_Mode :=
        CCL.Imports.Not_Cancellable;
      Success_Verb : CCL.Ownership.Disposition_Id := 0;
      Failure_Verb : CCL.Ownership.Disposition_Id := 0;
      Cancel_Verb  : CCL.Ownership.Disposition_Id := 0;
   end record;

   -- Scalar-only operations need no nominal type references. Schema-bearing
   -- imports require separate pinned linkage; this predicate grants nothing.
   function Scalar_Import (Item : Import_Declaration) return Boolean is
     (Item.Argument in Scalar_Kind and Item.Result in Scalar_Kind and
      Item.Argument_Data_Type = CCL.Types.Invalid_Type and
      Item.Result_Data_Type = CCL.Types.Invalid_Type and Item.Result_Type_Tag = 0 and
      Item.Receiver_Data_Type = CCL.Types.Invalid_Type);

   type Import_Array is array (Import_Index) of Import_Declaration;

   function Has_Receiver (Item : Import_Declaration) return Boolean is
     (Item.Receiver_Data_Type /= CCL.Types.Invalid_Type);
   function Local_Argument_Kind (Item : Import_Declaration) return Value_Kind is
     (if Has_Receiver (Item) then Resource_Value else Item.Argument);
   function Local_Argument_Type (Item : Import_Declaration) return CCL.Types.Type_Reference is
     (if Has_Receiver (Item) then Item.Receiver_Data_Type else Item.Argument_Data_Type);

   type Instruction is record
      Op        : Op_Code := Halt;
      Immediate : Integer_64 := 0;
      Target    : Instruction_Index := 0;
      Import    : Import_Index := 0;
      Local     : CCL.Ownership.Binding_Id := 0;
      Verb      : CCL.Ownership.Disposition_Id := 0;
      Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      Alternative : CCL.Types.Component_Count := 0;
   end record;

   type Instruction_Array is array (Instruction_Index range <>) of Instruction;

   --  The default rooms' last indexes (Program, Validated_Program).
   DEFAULT_LAST_INSTRUCTION : constant Instruction_Index := DEFAULT_INSTRUCTIONS - 1;
   DEFAULT_LAST_CONSTANT    : constant Constant_Index := DEFAULT_CONSTANTS - 1;


   Maximum_Matches : constant := 16;
   type Match_Count is range 0 .. Maximum_Matches;
   subtype Match_Index is Match_Count range 0 .. Maximum_Matches - 1;
   type Alternative_Targets is array (CCL.Types.Component_Index) of Instruction_Index;
   type Match_Table is record
      Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      Targets : Alternative_Targets := [others => 0];
   end record;
   type Match_Tables is array (Match_Index) of Match_Table;

   --  Functions (docs/ccl-bytecode-format.md, "Functions"): code after the
   --  main body, one contiguous region each, in declaration order. A function
   --  calls by name only functions declared before it; a call through a
   --  function value is bounded by the verifier's stack analysis and the
   --  frame table, so every program still terminates; at most MAX_FUNCTIONS
   --  frames are live. Parameters and results are any value a run holds. An
   --  anonymous function's captured values are its leading parameters: a
   --  language function's 8 parameters plus 4 captures.
   MAX_PARAMETERS : constant := 12;
   type Function_Count is range 0 .. MAX_FUNCTIONS;
   subtype Function_Index is Function_Count range 0 .. MAX_FUNCTIONS - 1;
   type Parameter_Count is range 0 .. MAX_PARAMETERS;
   subtype Parameter_Index is Parameter_Count range 1 .. MAX_PARAMETERS;
   --  A parameter position as a type's component position (a function
   --  type's parts are its parameters, then its result), and back.
   function Component_Of (P : Parameter_Count) return CCL.Types.Component_Count is
     (CCL.Types.Component_Count (P))
     with Pre => Natural (P) <= CCL.Types.Maximum_Components;
   function Parameters_Of (Count : CCL.Types.Component_Count) return Parameter_Count is
     (Parameter_Count (Count))
     with Pre => Count <= MAX_PARAMETERS;
   type Parameter_Kinds is array (Parameter_Index) of Value_Kind;
   type Parameter_Data_Types is array (Parameter_Index) of CCL.Types.Type_Reference;
   type Function_Declaration is record
      Entry_PC : Instruction_Index := 0;
      --  Parameters, the first Captures of them bound by its function value.
      Count : Parameter_Count := 0;
      Captures : Parameter_Count := 0;
      Kinds : Parameter_Kinds := [others => Integer_Value];
      Data_Types : Parameter_Data_Types := [others => CCL.Types.Invalid_Type];
      Result : Value_Kind := Integer_Value;
      Result_Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
   end record;
   type Function_Array is array (Function_Index) of Function_Declaration;

   --  A program whose storage holds Last_Instruction + 1 instructions,
   --  Last_Constant + 1 pool entries and Text_Room bytes of pool text: sized
   --  by what it holds. Program is the default room every program starts
   --  from; a larger one is a Sized_Program of the room it grew to.
   type Sized_Program
     (Last_Instruction : Instruction_Index;
      Last_Constant    : Constant_Index;
      Text_Room        : Constant_Text_Room) is
   record
      Length : Program_Length := 0;
      Code   : Instruction_Array (0 .. Last_Instruction) := [others => (others => <>)];
      Imports_Length : Import_Count := 0;
      Imports : Import_Array := [others => (others => <>)];
      Locals_Length : Local_Count := 0;
      Dynamic_Locals_Length : Local_Count := 0;
      Types_Length : Type_Count := 0;
      Local_Types : Local_Type_Array := [others => 0];
      Local_Kinds : Local_Kind_Array := [others => Integer_Value];
      Types : CCL.Ownership.Type_Table := [others => (others => <>)];
      Data_Types : CCL.Types.Registry;
      Local_Data_Types : Local_Data_Type_Array := [others => CCL.Types.Invalid_Type];
      Matches_Length : Match_Count := 0;
      Matches : Match_Tables := [others => (others => <>)];
      Functions_Length : Function_Count := 0;
      Functions : Function_Array := [others => (others => <>)];
      --  Text literals: Constants (I) is Constant_Text (First .. First + Length - 1).
      Constants_Length : Constant_Count := 0;
      Constants : Text_Constants (0 .. Last_Constant) := [others => (others => <>)];
      Constant_Text : String (1 .. Text_Room) := [others => ' '];
   end record;
   subtype Program is Sized_Program
     (Last_Instruction => DEFAULT_LAST_INSTRUCTION,
      Last_Constant    => DEFAULT_LAST_CONSTANT,
      Text_Room        => DEFAULT_CONSTANT_BYTES);

   --  A room after it doubles, within its ceiling (Last is a room's last
   --  index: the room is Last + 1).
   function Grown_Code (Last : Instruction_Index) return Instruction_Index is
     (if Last >= Instruction_Index'Last / 2 then Instruction_Index'Last else 2 * Last + 1);
   function Grown_Constants (Last : Constant_Index) return Constant_Index is
     (if Last >= Constant_Index'Last / 2 then Constant_Index'Last else 2 * Last + 1);
   function Grown_Text (Room : Constant_Text_Room) return Constant_Text_Room is
     (if Room >= Constant_Text_Room'Last / 2 then Constant_Text_Room'Last else 2 * Room);

   --  A program of the default room holding nothing (for a builder's start).
   function Empty_Program return Program is
     ((Last_Instruction => DEFAULT_LAST_INSTRUCTION, Last_Constant => DEFAULT_LAST_CONSTANT,
       Text_Room => DEFAULT_CONSTANT_BYTES, others => <>));

   --  What a program's storage holds, and whether its counts lie in it.
   function Code_Room (Item : Sized_Program) return Program_Length is
     (Program_Length (Item.Last_Instruction) + 1);
   function Constant_Room (Item : Sized_Program) return Constant_Count is
     (Constant_Count (Item.Last_Constant) + 1);
   function Fits_Storage (Item : Sized_Program) return Boolean is
     (Item.Length <= Code_Room (Item) and then Item.Constants_Length <= Constant_Room (Item));

   type Validation_Error is
     (Valid,
      Empty_Program,
      Unreachable_Instruction,
      Missing_Halt,
      Invalid_Jump_Target,
      Backward_Jump,
      Stack_Underflow,
      Stack_Overflow,
      Type_Mismatch,
      Inconsistent_Stack,
      Invalid_Import,
      Invalid_Data_Type,
      Invalid_Match,
      Invalid_Ownership,
      Invalid_Function,
      --  A text constant outside the pool, or a pool entry outside its text.
      Invalid_Constant,
      --  A Text_Builtin or List_Builtin naming no operation, or a
      --  List_Builtin on a list it does not apply to.
      Invalid_Builtin,
      --  Its code or constant pool says it holds more than its storage does.
      Exceeds_Storage);

   --  A verified program, sized as the program it was verified from.
   type Sized_Validated_Program
     (Last_Instruction : Instruction_Index;
      Last_Constant    : Constant_Index;
      Text_Room        : Constant_Text_Room) is private;
   subtype Validated_Program is Sized_Validated_Program
     (Last_Instruction => DEFAULT_LAST_INSTRUCTION,
      Last_Constant    => DEFAULT_LAST_CONSTANT,
      Text_Room        => DEFAULT_CONSTANT_BYTES);

   procedure Verify
     (Candidate : Sized_Program;
      Result    : out Sized_Validated_Program;
      Error     : out Validation_Error)
   with
      Pre =>
        Result.Last_Instruction = Candidate.Last_Instruction and then
        Result.Last_Constant = Candidate.Last_Constant and then
        Result.Text_Room = Candidate.Text_Room,
      Post =>
        (if Error = Valid then Is_Valid (Result));

   function Is_Valid (Item : Sized_Validated_Program) return Boolean;

   type Execution_Status is
     (Completed,
      Paused,
      Stopped,
      Fuel_Exhausted,
      Arithmetic_Overflow,
      Division_By_Zero,
      --  The run's value arena is full.
      Object_Storage_Exhausted,
      --  The run's text region is full.
      Text_Storage_Exhausted,
      --  parse-int on text that is not a decimal integer.
      Invalid_Number,
      --  at outside 1 .. the text's or list's length.
      Index_Out_Of_Range,
      --  The run's list region is full.
      List_Storage_Exhausted,
      --  A value outside the range type of the position it enters.
      Range_Error,
      --  Calls through function values nested deeper than the frame table.
      Call_Depth_Exhausted,
      --  A stream view the host could not answer (CCL.Streams.View_Status),
      --  a window outside 1 .. Maximum_Window, or elements not of the type
      --  the program names.
      Stream_Unavailable,
      Stream_Empty,
      Stream_Window_Out_Of_Range,
      Stream_Element_Mismatch,
      --  A text argument longer than its import's contract allows: the
      --  host never saw the call.
      Host_Argument_Out_Of_Bounds,
      Invalid_Bytecode,
      Waiting_For_Host,
      Needs_Growth,
      Host_Call_Failed,
      No_Result);

   type Rooms is record
      Nodes : Node_Room_Count := DEFAULT_VALUE_NODES;
      Slots : Slot_Room_Count := DEFAULT_VALUE_SLOTS;
      Text : Text_Regions.Byte_Room := DEFAULT_TEXT_BYTES;
      Strings : Text_Regions.Value_Room_Count := DEFAULT_TEXT_VALUES;
      Elements : List_Regions.Element_Room := DEFAULT_LIST_ELEMENTS;
      Lists : List_Regions.Value_Room_Count := DEFAULT_LIST_VALUES;
   end record;
   DEFAULT_ROOMS : constant Rooms := (others => <>);

   type Execution_Result is record
      Status         : Execution_Status := No_Result;
      Has_Value      : Boolean := False;
      Result_Value   : Value := (others => <>);
      Fuel_Remaining : Unsigned_32 := 0;
      Steps          : Unsigned_32 := 0;
      Requested_Import : Import_Index := 0;
      Request_Argument : Value := (others => <>);
      --  A text argument's characters (Request_Argument.Kind = Text_Value),
      --  within the import's Argument_Text_Limit.
      Has_Request_Text : Boolean := False;
      Request_Text : Import_Text := (others => <>);
      Request_Receiver : CCL.Resources.Reference := CCL.Resources.No_Reference;
      Request_Owned : Boolean := False;
      Requested_Authority : Authority_Class := No_Authority;
      Requested_Binding   : Unsigned_32 := 0;
      --  A text result's characters (Result_Value.Kind = Text_Value), when
      --  they fit; a longer text still completes, and a host exports it.
      Has_Result_Text : Boolean := False;
      Result_Text_Value : Result_Text := (others => <>);
      --  A list result (Result_Value.Kind = List_Value): List_Length of its
      --  List_Total elements are carried out.
      List_Length : List_Result_Count := 0;
      List_Total : List_Element_Count := 0;
      List_Values : List_Result_Values := [others => (others => <>)];
      List_Text : Result_Text := (others => <>);
      List_Text_Ends : List_Result_Ends := [others => 0];
      --  A record or payload variant, or a list of them: it has a canonical
      --  CCL literal, as the interpreter prints it, of Literal_Length
      --  characters (Native_Objects.Result_Literal prints it).
      Has_Literal : Boolean := False;
      Literal_Length : CCL.VM.Literal_Length := 0;
      --  Without one: because it is longer than LITERAL_CEILING (a list's
      --  length is then in List_Total), not because a part has no literal.
      Literal_Too_Long : Boolean := False;
      --  Its rows' record type and fields, for a table (Count = 0: none).
      Literal_Shape : CCL.Types.Shapes.Row_Shape := (others => <>);
      --  Waiting_For_Host on a stream view, not an import: the host answers
      --  Stream_Request through Native_Objects.Complete_Stream_View. For an
      --  Wait_View on a pending task the host does not answer until the
      --  task completes: the machine stays suspended there (unlike the
      --  interpreter, which stops with Waiting_On_Task and is run again).
      Stream_Requested : Boolean := False;
      Stream_Request : CCL.Streams.View_Request := (others => <>);
      --  Needs_Growth: the next instruction needs larger rooms than the
      --  machine currently holds; the host grows into Wanted_Rooms and resumes.
      Wanted_Rooms : Rooms := DEFAULT_ROOMS;
   end record;

   --  A machine whose value arena holds Node_Room nodes in Slot_Room slots,
   --  its text region Text_Room bytes in String_Room strings, and its list
   --  region Element_Room elements in List_Room lists. Machine_State is the
   --  default room; Rooms names a machine's rooms.
   type Sized_Machine_State
     (Node_Room : Node_Room_Count; Slot_Room : Slot_Room_Count;
      Text_Room : Text_Regions.Byte_Room; String_Room : Text_Regions.Value_Room_Count;
      Element_Room : List_Regions.Element_Room; List_Room : List_Regions.Value_Room_Count) is private;
   subtype Machine_State is Sized_Machine_State
     (Node_Room => DEFAULT_VALUE_NODES, Slot_Room => DEFAULT_VALUE_SLOTS,
      Text_Room => DEFAULT_TEXT_BYTES, String_Room => DEFAULT_TEXT_VALUES,
      Element_Room => DEFAULT_LIST_ELEMENTS, List_Room => DEFAULT_LIST_VALUES);
   function Rooms_Of (State : Sized_Machine_State) return Rooms is
     ((State.Node_Room, State.Slot_Room, State.Text_Room, State.String_Room, State.Element_Room,
       State.List_Room));

   function Is_Well_Formed
     (Item : Sized_Validated_Program; State : Sized_Machine_State) return Boolean;

   function Fuel_Limit (State : Sized_Machine_State) return Unsigned_32;

   procedure Initialize
     (Item  : Sized_Validated_Program;
      Fuel  : Natural;
      State : out Sized_Machine_State)
   with
     Pre => Is_Valid (Item),
     Post => Is_Well_Formed (Item, State) and then
       Fuel_Limit (State) = Unsigned_32 (Fuel);

   procedure Initialize_With_Locals
     (Item     : Sized_Validated_Program;
      Fuel     : Natural;
      Values   : Local_Value_Array;
      Count    : Local_Count;
      State    : out Sized_Machine_State;
      Accepted : out Boolean)
   with
     Pre => Is_Valid (Item),
     Post =>
       (if Accepted then
          Is_Well_Formed (Item, State) and then
          Fuel_Limit (State) = Unsigned_32 (Fuel));

   procedure Continue_Execution
     (Item   : Sized_Validated_Program;
      State  : in out Sized_Machine_State;
      Result : out Execution_Result)
   with
     Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State),
     Post => Fuel_Limit (State) = Fuel_Limit (State)'Old and then
       Is_Well_Formed (Item, State) and then
       Result.Steps <= Fuel_Limit (State);

   procedure Continue_Execution_For
     (Item         : Sized_Validated_Program;
      State        : in out Sized_Machine_State;
      Instructions : Natural;
      Result       : out Execution_Result)
   with
     Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State),
     Post => Fuel_Limit (State) = Fuel_Limit (State)'Old and then
       Is_Well_Formed (Item, State) and then
       Result.Steps <= Fuel_Limit (State);

   type Machine_Snapshot is record
      Instruction : Instruction_Index := 0;
      Fuel_Remaining : Unsigned_32 := 0;
      Steps : Unsigned_32 := 0;
      Waiting : Boolean := False;
      Terminal : Boolean := False;
      Status : Execution_Status := No_Result;
   end record;

   function Snapshot (State : Sized_Machine_State) return Machine_Snapshot;

   type Stack_Snapshot_Array is array (Stack_Index) of Value;
   --  The depth of a stack whose deepest value is at Position.
   function Depth_After (Position : Stack_Index) return Stack_Depth is (Stack_Depth (Position) + 1);

   type Local_Inspection is record
      Value           : CCL.VM.Value := (others => <>);
      Kind            : Value_Kind := Integer_Value;
      Type_Tag        : CCL.Ownership.Type_Id := 0;
      Mode            : CCL.Ownership.Ownership_Mode :=
        CCL.Ownership.Unrestricted;
      Ownership_State : CCL.Ownership.Binding_State :=
        CCL.Ownership.Not_Declared;
      Read_Borrows    : CCL.Ownership.Borrow_Count := 0;
      Write_Borrow    : Boolean := False;
   end record;

   type Local_Inspection_Array is
     array (CCL.Ownership.Binding_Id) of Local_Inspection;

   type Inspection_Snapshot is record
      Machine       : Machine_Snapshot;
      Stack_Length  : Stack_Depth := 0;
      --  Position zero is the current operand-stack top.
      Stack         : Stack_Snapshot_Array := [others => (others => <>)];
      Locals_Length : Local_Count := 0;
      Locals        : Local_Inspection_Array := [others => (others => <>)];
      Waiting_Import : Import_Index := 0;
      Waiting_Result_Kind : Value_Kind := Integer_Value;
      Waiting_Argument : Value := (others => <>);
      Waiting_Receiver : CCL.Resources.Reference := CCL.Resources.No_Reference;
      Waiting_Owned : Boolean := False;
      Import_Phase : CCL.Imports.Import_Phase := CCL.Imports.Import_Idle;
   end record;

   procedure Inspect
     (Item   : Sized_Validated_Program;
      State  : Sized_Machine_State;
      Result : out Inspection_Snapshot)
   with
      Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State);

   procedure Stop (State : in out Sized_Machine_State);

   procedure Complete_Host_Call
     (Item     : Sized_Validated_Program;
      State    : in out Sized_Machine_State;
      Response : Value;
      Accepted : Boolean)
   with
     Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State),
     Post => Is_Well_Formed (Item, State);

   --  Must be called after the host attempts to enqueue an owned import.
   --  Rejection preserves ownership; acceptance activates move/borrow state.
   procedure Acknowledge_Host_Submission
     (Item     : Sized_Validated_Program;
      State    : in out Sized_Machine_State;
      Accepted : Boolean)
   with
     Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State),
     Post => Is_Well_Formed (Item, State);

   procedure Execute
     (Item   : Sized_Validated_Program;
      Fuel   : Natural;
      Result : out Execution_Result)
   with
      Pre => Is_Valid (Item),
      Post => Result.Steps <= Unsigned_32 (Fuel);

private
   --  The value arena. A node's components are Count slots from First; a
   --  slot holds one component as a cell, read back by the component's
   --  static type. Every node a slot refers to is older than the slot's own
   --  node (Allocate_Node checks it), so the arena is acyclic.
   type Slot is record
      Element : List_Element;
      Items : List_Regions.Array_Value;
   end record;
   type Arena_Node is record
      Data_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      Alternative : CCL.Types.Component_Count := 0;
      First : Slot_Position range 1 .. SLOT_CEILING + 1 := 1;
      Count : CCL.Types.Component_Count := 0;
   end record;
   --  A node's component count as arena slots.
   function Slots_For (Count : CCL.Types.Component_Count) return Slot_Count is (Slot_Count (Count));
   type Node_Array is array (Node_Index range <>) of Arena_Node;
   type Slot_Array is array (Slot_Index range <>) of Slot;
   --  Nodes_Used <= Node_Room and Slots_Used <= Slot_Room: Allocate_Node
   --  keeps it; readers check a node against both (Holds).
   type Value_Arena (Node_Room : Node_Room_Count; Slot_Room : Slot_Room_Count) is record
      Nodes : Node_Array (1 .. Node_Room) := [others => (others => <>)];
      Slots : Slot_Array (1 .. Slot_Room) := [others => (others => <>)];
      Nodes_Used : Node_Count := 0;
      Slots_Used : Slot_Count := 0;
   end record;
   --  Whether Node is one of the arena's nodes.
   function Holds (Arena : Value_Arena; Node : Node_Count) return Boolean is
     (Node in 1 .. Arena.Nodes_Used and then Node <= Arena.Node_Room);
   --  Copy From's nodes and slots into Into (as large or larger).
   procedure Copy_Arena (From : Value_Arena; Into : in out Value_Arena)
     with Pre => Into.Node_Room >= From.Nodes_Used and then Into.Slot_Room >= From.Slots_Used;
   type Component_Values is array (CCL.Types.Component_Index) of Value;

   --  Live calls: frames on the call table, at most one per function.
   type Call_Depth is range 0 .. MAX_FUNCTIONS;
   subtype Frame_Index is Call_Depth range 0 .. MAX_FUNCTIONS - 1;

   --  A List_Apply in progress: bounded nesting depth of active higher-order
   --  list iterations (decoupled from MAX_FUNCTIONS so programs may define up
   --  to MAX_FUNCTIONS functions/lambdas without inflating machine state).
   MAX_ITERATIONS : constant := 17;
   type Iteration is record
      Active : Boolean := False;
      --  Calling the function for element Position: its result is next.
      In_Call : Boolean := False;
      At_PC : Instruction_Index := 0;
      Frame_Level : Call_Depth := 0;
      Operation : CCL.List_Operations.Apply_Operation := CCL.List_Operations.Each_Items;
      List_Type : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      Subject : Value := (others => <>);
      Callee : Value := (others => <>);
      --  fold's accumulator; count's count; any/all's answer so far.
      Accumulator : Value := (others => <>);
      Position : List_Element_Count := 0;
      --  each/where/sort-by build into Built (Kept elements); sort-by's keys.
      Built : Value := (others => <>);
      Kept : List_Element_Count := 0;
      Keys : List_Regions.Array_Value;
   end record;
   type Iteration_Count is range 0 .. MAX_ITERATIONS;
   subtype Iteration_Index is Iteration_Count range 1 .. MAX_ITERATIONS;
   type Iteration_Array is array (Iteration_Index) of Iteration;

   --  A value of type Ref (Kind_For_Type) as a cell, and back. From_Slot
   --  checks what a cell cannot carry by itself: a character's range, a
   --  member within its type, and a node of the right type in the arena.
   function To_Slot (Item : Value) return Slot;
   procedure From_Slot
     (Arena : Value_Arena; Types : CCL.Types.Registry; Ref : CCL.Types.Type_Reference;
      Item : Slot; Result : out Value; Good : out Boolean);
   --  A node of a record (Alternative 0) or payload-variant member from
   --  Count components; Good is False when the arena is full or a component
   --  does not fit its part. A unit member needs no node.
   procedure Allocate_Node
     (Arena : in out Value_Arena; Types : CCL.Types.Registry;
      Data_Type : CCL.Types.Type_Reference; Alternative : CCL.Types.Component_Count;
      Components : Component_Values; Count : CCL.Types.Component_Count;
      Result : out Value; Good : out Boolean);
   --  A list element and the value it stands for in a list of type
   --  List_Type (From_Element checks it as From_Slot does).
   function To_Element (Item : Value) return List_Element;
   procedure From_Element
     (Arena : Value_Arena; Types : CCL.Types.Registry; List_Type : CCL.Types.Type_Reference;
      Element : List_Element; Item : out Value; Good : out Boolean);
   --  Component P of a record (a field) or payload variant (P = 1, payload).
   procedure Component
     (Arena : Value_Arena; Types : CCL.Types.Registry; Owner : Value;
      P : CCL.Types.Component_Index; Result : out Value; Good : out Boolean);
   -- Only the native-object child admits object references, after copying and
   -- validating their owned storage. Public scalar completion cannot mint one.
   --  Answer a stream view: push Response (already of Stream_Result_Type)
   --  and continue, or stop the run with Failure.
   procedure Complete_Stream_Call
     (Item : Sized_Validated_Program; State : in out Sized_Machine_State;
      Response : Value; Failure : Execution_Status)
     with Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State),
       Post => Is_Well_Formed (Item, State);
   procedure Complete_Checked_Host_Call
     (Item : Sized_Validated_Program; State : in out Sized_Machine_State;
      Host_Response : Value; Accepted : Boolean; Native_Response : Boolean;
      Resource_Response : Boolean := False)
     with Pre => Is_Valid (Item) and then Is_Well_Formed (Item, State),
       Post => Is_Well_Formed (Item, State);
   type Runtime_Stack_Index is mod MAX_STACK_DEPTH;
   package Runtime_Stacks is new CCL.Bounded_Stacks
     (Index_Type    => Runtime_Stack_Index,
      Element_Type  => Value,
      Default_Value => (others => <>));

   type Sized_Validated_Program
     (Last_Instruction : Instruction_Index;
      Last_Constant    : Constant_Index;
      Text_Room        : Constant_Text_Room) is
   record
      Checked : Boolean := False;
      Content : Sized_Program (Last_Instruction, Last_Constant, Text_Room);
   end record;

   --  A live call: where to continue, and whose frame it is.
   type Call_Frame is record
      Return_PC : Instruction_Index := 0;
      Callee    : Function_Index := 0;
   end record;
   type Call_Frames is array (Frame_Index) of Call_Frame;

   type Sized_Machine_State
     (Node_Room : Node_Room_Count; Slot_Room : Slot_Room_Count;
      Text_Room : Text_Regions.Byte_Room; String_Room : Text_Regions.Value_Room_Count;
      Element_Room : List_Regions.Element_Room; List_Room : List_Regions.Value_Room_Count) is
   record
      --  Copy_State copies every field: a new one goes there too.
      Stack               : Runtime_Stacks.Stack;
      PC                  : Instruction_Index := 0;
      Execution_Budget    : CCL.Execution_Budgets.Budget;
      Waiting             : Boolean := False;
      Waiting_Import      : Import_Index := 0;
      Waiting_Result_Kind : Value_Kind := Integer_Value;
      Waiting_Argument    : Value := (others => <>);
      Waiting_Receiver    : CCL.Resources.Reference := CCL.Resources.No_Reference;
      Waiting_Owned       : Boolean := False;
      Import_Lifecycle    : CCL.Imports.Lifecycle;
      Terminal            : Boolean := False;
      Terminal_Status     : Execution_Status := No_Result;
      Has_Value           : Boolean := False;
      Result_Value        : Value := (others => <>);
      Ownership           : CCL.Ownership.Environment;
      Locals              : Local_Value_Array := [others => (others => <>)];
      Frames              : Call_Frames := [others => (others => <>)];
      Frame_Count         : Call_Depth := 0;
      Text                : Text_Regions.Stack (Text_Room, String_Room);
      Lists               : List_Regions.Stack (Element_Room, List_Room);
      Arena               : Value_Arena (Node_Room, Slot_Room);
      Iterations          : Iteration_Array := [others => (others => <>)];
      Iteration_Depth     : Iteration_Count := 0;
      --  Suspended on a stream view (separate from import waits): the
      --  request, and the type its answer must have (T, List<T>, Integer).
      Waiting_Stream      : Boolean := False;
      Stream_Request      : CCL.Streams.View_Request := (others => <>);
      Stream_Result_Type  : CCL.Types.Type_Reference := CCL.Types.Invalid_Type;
      --  When True, Continue_Execution_For pauses with Needs_Growth before an
      --  allocating instruction whose room would be exhausted, letting the
      --  host grow the machine via Copy_State and resume without side effects.
      Growable            : Boolean := False;
   end record;

   --  Whether Into's rooms hold everything From holds now.
   function Holds_All (From, Into : Sized_Machine_State) return Boolean is
     (Into.Node_Room >= From.Arena.Nodes_Used and then Into.Slot_Room >= From.Arena.Slots_Used and then
      Into.Text_Room >= Text_Regions.Used_Bytes (From.Text) and then
      Into.String_Room >= Text_Regions.Live_Values (From.Text) and then
      Into.Element_Room >= List_Regions.Used_Bytes (From.Lists) and then
      Into.List_Room >= List_Regions.Live_Values (From.Lists));
   --  Into becomes From in rooms at least as large: every value, descriptor
   --  and position the same (a machine grows by copying itself).
   procedure Copy_State (From : Sized_Machine_State; Into : in out Sized_Machine_State)
     with Pre => Holds_All (From, Into);

   function Is_Valid (Item : Sized_Validated_Program) return Boolean is
     (Item.Checked and then Item.Content.Length > 0 and then Fits_Storage (Item.Content) and then
      Item.Content.Dynamic_Locals_Length <= Item.Content.Locals_Length);

   function Fuel_Limit (State : Sized_Machine_State) return Unsigned_32 is
     (CCL.Execution_Budgets.Limit (State.Execution_Budget));

   function Is_Well_Formed
     (Item : Sized_Validated_Program; State : Sized_Machine_State) return Boolean is
     ((not State.Waiting or else
       State.Waiting_Import < Item.Content.Imports_Length) and then
      (not State.Waiting_Owned or else
       (State.Waiting and then
        CCL.Imports.Phase (State.Import_Lifecycle) in
          CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted)) and then
      (State.Waiting_Owned or else
       CCL.Imports.Phase (State.Import_Lifecycle) not in
         CCL.Imports.Import_Offered | CCL.Imports.Import_Accepted));
end CCL.VM;
