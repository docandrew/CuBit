package body CCL.Types with SPARK_Mode is
   use type Interfaces.Integer_64;
   function Named (Text : String) return Name is
      Result : Name;
   begin
      if Text'Length <= Maximum_Name_Length then
         Result.Length := Text'Length;
         Result.Data (1 .. Result.Length) := Text;
      end if;
      return Result;
   end Named;

   --  A natural number as text, without Ada's leading blank.
   --  Decimal digits of Value, bounded so generated names provably fit.
   Natural_Digits : constant := 10;
   function Image_Of (Value : Natural) return String
     with Post => Image_Of'Result'First = 1 and then
                  Image_Of'Result'Length in 1 .. Natural_Digits
   is
      Text : String (1 .. Natural_Digits) := [others => '0'];
      Rest : Natural := Value;
      Count : Natural range 0 .. Natural_Digits := 0;
   begin
      loop
         pragma Loop_Invariant (Count < Natural_Digits);
         pragma Loop_Variant (Increases => Count);
         Count := Count + 1;
         Text (Natural_Digits + 1 - Count) :=
           Character'Val (Character'Pos ('0') + Rest mod 10);
         Rest := Rest / 10;
         exit when Rest = 0 or else Count = Natural_Digits;
      end loop;
      --  The loop writes at least one digit.
      pragma Assert (Count >= 1);
      declare
         Result : String (1 .. Natural_Digits) := [others => '0'];
      begin
         for I in 1 .. Count loop
            Result (I) := Text (Natural_Digits - Count + I);
         end loop;
         return Result (1 .. Count);
      end;
   end Image_Of;

   function Valid_Name (Item : Name) return Boolean is
   begin
      if Item.Length = 0 or else Item.Data (1) not in
        'A' .. 'Z' | 'a' .. 'z' | '_'
      then return False; end if;
      return (for all C of Item.Data (1 .. Item.Length) =>
        C in 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-');
   end Valid_Name;

   --  Declared type Ref's slot in the registry's table.
   function Position (Ref : Declared_Type) return Slot_Tables.Index is
     (Slot_Tables.Index (Ref - Unit_Type));
   function Slot_Of (Item : Registry; Ref : Declared_Type) return Slot is
     (Slot_Tables.Get (Item.Slots, Position (Ref)))
   with Pre => Ref <= Last (Item);

   function Identifier_Of (Item : Slot) return Name is (Item.Definition.Identifier);
   --  Same, without building either image (Find compares every name).
   function Same_Identifier (Left, Right : Name) return Boolean is
     (Left.Length = Right.Length and then
      Left.Data (1 .. Left.Length) = Right.Data (1 .. Right.Length));
   function Search_Identifier is new Slot_Tables.Search
     (Key => Name, Key_Of => Identifier_Of, Same_Key => Same_Identifier);

   function Describe (Item : Registry; Ref : Type_Reference) return Description is
   begin
      if Ref in Declared_Type and then Ref <= Last (Item) then
         return Slot_Of (Item, Ref).Definition;
      end if;
      return
        (Identifier => Named
           (case Ref is when Integer_Type => "Integer",
            when Boolean_Type => "Boolean", when String_Type => "String",
            when Character_Type => "Character", when Handler_Type => "Handler",
            when Unit_Type => "Unit", when others => ""),
         Form => (if Ref = Unit_Type then Product else Primitive), others => <>);
   end Describe;

   function Find (Item : Registry; Identifier : Name) return Type_Reference is
   begin
      if not Valid_Name (Identifier) then return Invalid_Type; end if;
      for Ref in Integer_Type .. Unit_Type loop
         if Same (Describe (Item, Ref).Identifier, Identifier) then return Ref; end if;
      end loop;
      declare
         Found : constant Slot_Tables.Count := Search_Identifier (Item.Slots, Identifier);
      begin
         return (if Found = 0 then Invalid_Type else Unit_Type + Type_Reference (Found));
      end;
   end Find;

   function Cells (Item : Registry; Ref : Type_Reference) return Cell_Count is
   begin
      if not Known (Item, Ref) then return 0;
      elsif Ref in Declared_Type then return Slot_Of (Item, Ref).Layout;
      else return 1; -- scalar cell or empty-product marker; text is a region reference
      end if;
   end Cells;

   function Is_Enumeration (Item : Registry; Ref : Type_Reference) return Boolean is
      D : constant Description := Describe (Item, Ref);
   begin
      return Known (Item, Ref) and then D.Form = Sum and then D.Count > 0 and then
        (for all I in 1 .. D.Count => D.Parts (I).Payload = Unit_Type);
   end Is_Enumeration;

   function Is_Scalar_Sum (Item : Registry; Ref : Type_Reference) return Boolean is
      D : constant Description := Describe (Item, Ref);
   begin
      return Ref in Declared_Type and then Known (Item, Ref) and then
        D.Form = Sum and then D.Count > 0 and then
        (for all I in 1 .. D.Count =>
          D.Parts (I).Payload in Unit_Type | Integer_Type | Boolean_Type);
   end Is_Scalar_Sum;

   function Alternative (Item : Registry; Ref : Type_Reference; Identifier : Name)
     return Component_Count is
      D : constant Description := Describe (Item, Ref);
   begin
      if D.Form /= Sum then return 0; end if;
      for I in 1 .. D.Count loop
         if Same (D.Parts (I).Identifier, Identifier) then return I; end if;
      end loop;
      return 0;
   end Alternative;

   procedure Resolve_Alternative
     (Item : Registry; Qualified : Name; Ref : out Type_Reference;
      Choice : out Component_Count) is
   begin
      Ref := Invalid_Type; Choice := 0;
      for Dot in 2 .. Qualified.Length loop
         if Qualified.Data (Dot) = '.' then
            Ref := Find (Item, Named (Qualified.Data (1 .. Dot - 1)));
            Choice := Alternative (Item, Ref,
              Named (Qualified.Data (Dot + 1 .. Qualified.Length)));
            return;
         end if;
      end loop;
   end Resolve_Alternative;

   procedure Define
     (Item : in out Registry; Definition : Description;
      Ref : out Type_Reference; Result : out Definition_Result)
   is
      Layout : Cell_Count := 1;
      Size : Cell_Count;
      Added : Boolean;
   begin
      Ref := Invalid_Type;
      Result := Invalid_Name;
      if not Valid_Name (Definition.Identifier) then return; end if;
      Result := Duplicate_Name;
      if Find (Item, Definition.Identifier) /= Invalid_Type then return; end if;
      Result := Invalid_Shape;
      --  Range types carry bounds: Define_Range only.
      if Definition.Form in Primitive | Bounded or else
        (Definition.Form = Sum and Definition.Count = 0)
      then return; end if;
      for I in 1 .. Definition.Count loop
         Result := Invalid_Name;
         if not Valid_Name (Definition.Parts (I).Identifier) then return; end if;
         Result := Duplicate_Name;
         for J in 1 .. I - 1 loop
            if Same (Definition.Parts (I).Identifier,
                     Definition.Parts (J).Identifier) then return; end if;
         end loop;
         Result := Invalid_Reference;
         if not Known (Item, Definition.Parts (I).Payload) then return; end if;
         Size := Cells (Item, Definition.Parts (I).Payload);
         Result := Layout_Too_Large;
         if Definition.Form = Product then
            if Size > Maximum_Value_Cells - Layout then return; end if;
            Layout := Layout + Size;
         elsif Definition.Form = Sum then
            if Size = Maximum_Value_Cells then return; end if;
            Layout := Cell_Count'Max (Layout, Size + 1);
         end if;
      end loop;
      Result := Registry_Full;
      Slot_Tables.Append
        (Item.Slots, (Definition => Definition, Layout => Layout, others => <>), Added);
      if not Added then return; end if;
      Ref := Last (Item);
      Result := Defined;
   end Define;

   function Same_Description (Left, Right : Description) return Boolean is
   begin
      if not Same (Left.Identifier, Right.Identifier) or else
        Left.Form /= Right.Form or else Left.Count /= Right.Count
      then
         return False;
      end if;
      for I in 1 .. Left.Count loop
         if not Same (Left.Parts (I).Identifier, Right.Parts (I).Identifier)
           or else Left.Parts (I).Payload /= Right.Parts (I).Payload
         then
            return False;
         end if;
      end loop;
      return True;
   end Same_Description;

   procedure Specialize_Unary_Resource
     (Item : in out Registry; Family, Parameter_Label : Name;
      Parameter : Type_Reference; Ref : out Type_Reference;
      Result : out Unary_Resource_Result)
   is
      Candidate : Description;
      Existing : Type_Reference;
      Defined_As : Definition_Result;
   begin
      Ref := Invalid_Type;
      Result := Invalid_Resource_Family;
      if not Valid_Name (Family) then
         return;
      end if;
      Result := Invalid_Resource_Parameter;
      if not Valid_Name (Parameter_Label) or else not Known (Item, Parameter) then
         return;
      end if;
      Candidate :=
        (Identifier => Named (Image (Family) & "-" &
             Image (Describe (Item, Parameter).Identifier)),
         Form => Resource,
         Count => 1,
         Parts => [1 => (Parameter_Label, Parameter), others => <>]);
      Result := Resource_Name_Too_Long;
      if not Valid_Name (Candidate.Identifier) then
         return;
      end if;
      Existing := Find (Item, Candidate.Identifier);
      if Existing /= Invalid_Type then
         Result := Resource_Definition_Conflict;
         if Same_Description (Describe (Item, Existing), Candidate) then
            Ref := Existing;
            Result := Resource_Already_Specialized;
         end if;
         return;
      end if;
      Define (Item, Candidate, Ref, Defined_As);
      case Defined_As is
         when Defined => Result := Resource_Specialized;
         when Registry_Full => Result := Resource_Registry_Full;
         when others =>
            -- Candidate was validated above; retain a precise failure if the
            -- ordinary definition rules become more restrictive later.
            Result := Resource_Definition_Conflict;
      end case;
   end Specialize_Unary_Resource;

   procedure Specialize_List
     (Item : in out Registry; Element : Type_Reference;
      Ref : out Type_Reference; Result : out List_Result)
   is
      Candidate : Description;
      Existing : Type_Reference;
      Defined_As : Definition_Result;
   begin
      Ref := Invalid_Type;
      Result := Invalid_List_Element;
      --  Scalars, strings, enumerations, records and variants (records and
      --  payload variants are value-arena nodes). Lists of lists and of
      --  functions are not elements yet.
      if not Known (Item, Element) or else Element = Handler_Type or else
        Element = Unit_Type or else
        Describe (Item, Element).Form not in Primitive | Product | Sum
      then
         return;
      end if;
      Candidate :=
        (Identifier => Named ("List-" & Image (Describe (Item, Element).Identifier)),
         Form => Sequence,
         Count => 1,
         Parts => [1 => (Named ("element"), Element), others => <>]);
      Result := List_Name_Too_Long;
      if not Valid_Name (Candidate.Identifier) then
         return;
      end if;
      Existing := Find (Item, Candidate.Identifier);
      if Existing /= Invalid_Type then
         Result := Invalid_List_Element;
         if Same_Description (Describe (Item, Existing), Candidate) then
            Ref := Existing;
            Result := List_Already_Specialized;
         end if;
         return;
      end if;
      Define (Item, Candidate, Ref, Defined_As);
      Result := (if Defined_As = Defined then List_Specialized
                 elsif Defined_As = Registry_Full then List_Registry_Full
                 else Invalid_List_Element);
      if Defined_As /= Defined then Ref := Invalid_Type; end if;
   end Specialize_List;

   function Is_Range (Item : Registry; Ref : Type_Reference) return Boolean is
     (Ref in Declared_Type and then Ref <= Last (Item) and then
      Slot_Of (Item, Ref).Definition.Form = Bounded);
   function Low_Of (Item : Registry; Ref : Type_Reference) return Bound is
     (if Is_Range (Item, Ref) then Slot_Of (Item, Ref).Low else Bound'First);
   function High_Of (Item : Registry; Ref : Type_Reference) return Bound is
     (if Is_Range (Item, Ref) then Slot_Of (Item, Ref).High else Bound'Last);
   function Base_Of (Item : Registry; Ref : Type_Reference) return Type_Reference is
     (if Is_Range (Item, Ref) then Integer_Type else Ref);

   procedure Define_Range
     (Item : in out Registry; Identifier : Name; Low, High : Bound;
      Ref : out Type_Reference; Result : out Definition_Result)
   is
      Added : Boolean;
   begin
      Ref := Invalid_Type;
      Result := Invalid_Name;
      if not Valid_Name (Identifier) then return; end if;
      Result := Duplicate_Name;
      if Find (Item, Identifier) /= Invalid_Type then return; end if;
      Result := Invalid_Shape;
      if Low > High then return; end if;
      Result := Registry_Full;
      Slot_Tables.Append
        (Item.Slots,
         (Definition => (Identifier => Identifier, Form => Bounded, others => <>),
          Layout => 1, Low => Low, High => High, others => <>),
         Added);
      if not Added then return; end if;
      Ref := Last (Item);
      Result := Defined;
   end Define_Range;

   procedure Complete_Self_List
     (Item : in out Registry; Ref : Type_Reference; Part : Component_Index;
      List_Ref : Type_Reference; Completed : out Boolean)
   is
   begin
      Completed := False;
      if Ref not in Declared_Type or else Ref > Last (Item) or else
        not Known (Item, List_Ref)
      then
         return;
      end if;
      declare
         D : constant Description := Describe (Item, Ref);
         L : constant Description := Describe (Item, List_Ref);
      begin
         if D.Form not in Product | Sum or else Part > D.Count or else
           D.Parts (Part).Payload /= Unit_Type or else
           L.Form /= Sequence or else L.Count /= 1 or else L.Parts (1).Payload /= Ref
         then
            return;
         end if;
      end;
      declare
         Completed_Slot : Slot := Slot_Of (Item, Ref);
      begin
         Completed_Slot.Definition.Parts (Part).Payload := List_Ref;
         Slot_Tables.Replace (Item.Slots, Position (Ref), Completed_Slot, Completed);
      end;
   end Complete_Self_List;

   function Is_Function (Item : Registry; Ref : Type_Reference) return Boolean is
     (Known (Item, Ref) and then Describe (Item, Ref).Form = Callable);

   procedure Specialize_Function
     (Item : in out Registry; Parameters : Function_Parameters;
      Count : Function_Parameter_Count; Result_Type : Type_Reference;
      Ref : out Type_Reference; Result : out Function_Result)
   is
      Candidate : Description;
      Defined_As : Definition_Result;
      D : Description;
      Same_Parts : Boolean;
   begin
      Ref := Invalid_Type;
      Result := Invalid_Function_Part;
      if not Known (Item, Result_Type) or else Result_Type = Handler_Type then
         return;
      end if;
      for P in 1 .. Count loop
         if not Known (Item, Parameters (P)) or else Parameters (P) in Unit_Type | Handler_Type then
            return;
         end if;
      end loop;
      --  An existing function type with the same parts.
      for Existing in Declared_Type'First .. Last (Item) loop
         D := Describe (Item, Existing);
         if D.Form = Callable and then D.Count = Count + 1 then
            Same_Parts := D.Parts (Count + 1).Payload = Result_Type;
            for P in 1 .. Count loop
               Same_Parts := Same_Parts and then D.Parts (P).Payload = Parameters (P);
            end loop;
            if Same_Parts then
               Ref := Existing;
               Result := Function_Already_Specialized;
               return;
            end if;
         end if;
      end loop;
      Candidate :=
        (Identifier => Named ("Fn" & Image_Of (Natural (Last (Item)) + 1)),
         Form => Callable,
         Count => Count + 1,
         Parts => [others => <>]);
      for P in 1 .. Count loop
         Candidate.Parts (P) := (Named ("p" & Image_Of (P)), Parameters (P));
      end loop;
      Candidate.Parts (Count + 1) := (Named ("result"), Result_Type);
      Define (Item, Candidate, Ref, Defined_As);
      Result := (if Defined_As = Defined then Function_Specialized
                 elsif Defined_As = Registry_Full then Function_Registry_Full
                 else Invalid_Function_Part);
      if Defined_As /= Defined then Ref := Invalid_Type; end if;
   end Specialize_Function;

   function Is_List (Item : Registry; Ref : Type_Reference) return Boolean is
     (Known (Item, Ref) and then Describe (Item, Ref).Form = Sequence);

   function List_Of (Item : Registry; Element : Type_Reference) return Type_Reference is
   begin
      for R in Declared_Type'First .. Last (Item) loop
         if Is_List (Item, R) and then Describe (Item, R).Parts (1).Payload = Element then
            return R;
         end if;
      end loop;
      return Invalid_Type;
   end List_Of;

   function Is_Stream (Item : Registry; Ref : Type_Reference) return Boolean is
     (Known (Item, Ref) and then Describe (Item, Ref).Form = Stream);

   function Is_Task (Item : Registry; Ref : Type_Reference) return Boolean is
     (Known (Item, Ref) and then Describe (Item, Ref).Form = Async);

   function Task_Result (Item : Registry; Ref : Type_Reference) return Type_Reference is
     (if Is_Task (Item, Ref) then Describe (Item, Ref).Parts (1).Payload
      else Invalid_Type);

   function Stream_Element (Item : Registry; Ref : Type_Reference) return Type_Reference is
     (if Is_Stream (Item, Ref) then Describe (Item, Ref).Parts (1).Payload
      else Invalid_Type);

   function Persistable (Item : Registry; Root : Type_Reference) return Boolean is
      Allowed : array (Type_Reference range 0 .. Last (Item)) of Boolean := [others => False];
      D : Description;
   begin
      if not Known (Item, Root) then return False; end if;
      Allowed (Integer_Type) := True;
      Allowed (Boolean_Type) := True;
      Allowed (String_Type) := True;
      Allowed (Character_Type) := True;
      Allowed (Unit_Type) := True;
      --  Define publishes only backward references. Check every alternative,
      --  not just the active one: a dormant handler is not persistable data.
      for Ref in Declared_Type'First .. Last (Item) loop
         D := Describe (Item, Ref);
         if D.Form = Bounded then
            --  A range of Integer (Bytes, Timestamp): one Integer, and
            --  Validate checks it is within the range.
            Allowed (Ref) := True;
         elsif D.Form = Sequence then
            --  A list of earlier, persistable elements that are not lists:
            --  a count, then the elements depth first.
            Allowed (Ref) := D.Count = 1 and then D.Parts (1).Payload < Ref and then
              Allowed (D.Parts (1).Payload) and then Describe (Item, D.Parts (1).Payload).Form /= Sequence;
         else
            Allowed (Ref) := D.Form in Product | Sum;
            for I in 1 .. D.Count loop
               if D.Parts (I).Payload >= Ref or else not Allowed (D.Parts (I).Payload) then
                  Allowed (Ref) := False;
               end if;
            end loop;
         end if;
      end loop;
      return Allowed (Root);
   end Persistable;

   --  Stream<Element> or Task<Element>: one generic part, by form.
   procedure Specialize_Handle
     (Item : in out Registry; Element : Type_Reference; Form : Shape; Prefix : String;
      Ref : out Type_Reference; Result : out Stream_Result)
   with Pre  => Form in Stream | Async and then Prefix'First = 1 and then
                Prefix'Length <= Maximum_Name_Length,
        Post =>
          (if Result = Stream_Specialized then Ref = Last (Item) and
             Last (Item) = Last (Item'Old) + 1
           elsif Result = Stream_Already_Specialized then
             Ref /= Invalid_Type and Item = Item'Old
           else Ref = Invalid_Type and Item = Item'Old);
   procedure Specialize_Handle
     (Item : in out Registry; Element : Type_Reference; Form : Shape; Prefix : String;
      Ref : out Type_Reference; Result : out Stream_Result)
   is
      Candidate : Description;
      Existing : Type_Reference;
      Defined_As : Definition_Result;
   begin
      Ref := Invalid_Type;
      Result := Invalid_Stream_Element;
      if not Persistable (Item, Element) or else Element = Unit_Type then
         return;
      end if;
      Candidate :=
        (Identifier => Named (Prefix & Image (Describe (Item, Element).Identifier)),
         Form => Form,
         Count => 1,
         Parts => [1 => (Named ((if Form = Stream then "element" else "result")), Element), others => <>]);
      Result := Stream_Name_Too_Long;
      if not Valid_Name (Candidate.Identifier) then
         return;
      end if;
      Existing := Find (Item, Candidate.Identifier);
      if Existing /= Invalid_Type then
         Result := Invalid_Stream_Element;
         if Same_Description (Describe (Item, Existing), Candidate) then
            Ref := Existing;
            Result := Stream_Already_Specialized;
         end if;
         return;
      end if;
      Define (Item, Candidate, Ref, Defined_As);
      Result := (if Defined_As = Defined then Stream_Specialized
                 elsif Defined_As = Registry_Full then Stream_Registry_Full
                 else Invalid_Stream_Element);
   end Specialize_Handle;

   procedure Specialize_Stream
     (Item : in out Registry; Element : Type_Reference;
      Ref : out Type_Reference; Result : out Stream_Result) is
   begin
      Specialize_Handle (Item, Element, Stream, "Stream-", Ref, Result);
   end Specialize_Stream;

   procedure Specialize_Task
     (Item : in out Registry; Result_Type : Type_Reference;
      Ref : out Type_Reference; Result : out Stream_Result) is
   begin
      Specialize_Handle (Item, Result_Type, Async, "Task-", Ref, Result);
   end Specialize_Task;

   function Element_Of (Item : Registry; Ref : Type_Reference) return Type_Reference is
     (if Is_List (Item, Ref) then Describe (Item, Ref).Parts (1).Payload
      else Invalid_Type);

   function Default_Fits (Item : Registry; Payload : Type_Reference; Default : Field_Default) return Boolean is
     (Known (Item, Payload) and then
      (case Default.Kind is
          when No_Default => True,
          when Integer_Default =>
            Payload = Integer_Type or else
            (Describe (Item, Payload).Form = Bounded and then
             Default.Value in Low_Of (Item, Payload) .. High_Of (Item, Payload)),
          when Boolean_Default => Payload = Boolean_Type and then Default.Value in 0 .. 1,
          when Alternative_Default =>
            Describe (Item, Payload).Form = Sum and then
            Default.Value in 1 .. Interfaces.Integer_64 (Describe (Item, Payload).Count) and then
            Describe (Item, Payload).Parts (Component_Index (Default.Value)).Payload = Unit_Type,
          when Empty_List_Default => Is_List (Item, Payload) and then Default.Value = 0,
          when String_Default =>
            Payload = String_Type and then Default.Value in 1 .. Interfaces.Integer_64 (Default_Texts (Item))));

   function Default_Text (Item : Registry; Default : Field_Default) return String is
     (if Default.Kind = String_Default and then Default.Value in 1 .. Interfaces.Integer_64 (Default_Texts (Item))
      then Text_Tables.Get (Item.Texts, Text_Tables.Index (Default.Value)).Data
             (1 .. Text_Tables.Get (Item.Texts, Text_Tables.Index (Default.Value)).Length)
      else "");

   function Same_Default
     (Left : Registry; Left_Default : Field_Default; Right : Registry; Right_Default : Field_Default)
      return Boolean
   is (Left_Default.Kind = Right_Default.Kind and then
       (if Left_Default.Kind = String_Default
        then Default_Text (Left, Left_Default) = Default_Text (Right, Right_Default)
        else Left_Default.Value = Right_Default.Value));

   function Valid_UTF_8 (Text : String) return Boolean is
      subtype Byte is Natural range 0 .. 255;
      --  Byte Offset of Text (from 0), and whether one is a continuation.
      function At_Offset (Offset : Natural) return Byte is
        (Character'Pos (Text (Text'First + Offset)))
      with Pre => Offset < Text'Length;
      function Follows (Offset : Natural; Low : Byte := 16#80#; High : Byte := 16#BF#) return Boolean is
        (Offset < Text'Length and then At_Offset (Offset) in Low .. High);
      Offset : Natural := 0;
      Lead : Byte;
   begin
      while Offset < Text'Length loop
         pragma Loop_Variant (Increases => Offset);
         Lead := At_Offset (Offset);
         if Lead < 16#80# then
            Offset := Offset + 1;
         elsif Lead in 16#C2# .. 16#DF# and then Follows (Offset + 1) then
            Offset := Offset + 2;
         elsif ((Lead = 16#E0# and then Follows (Offset + 1, Low => 16#A0#))
                or else (Lead = 16#ED# and then Follows (Offset + 1, High => 16#9F#))
                or else (Lead in 16#E1# .. 16#EC# | 16#EE# .. 16#EF# and then Follows (Offset + 1)))
           and then Follows (Offset + 2)
         then
            Offset := Offset + 3;
         elsif ((Lead = 16#F0# and then Follows (Offset + 1, Low => 16#90#))
                or else (Lead = 16#F4# and then Follows (Offset + 1, High => 16#8F#))
                or else (Lead in 16#F1# .. 16#F3# and then Follows (Offset + 1)))
           and then Follows (Offset + 2) and then Follows (Offset + 3)
         then
            Offset := Offset + 4;
         else
            return False;
         end if;
      end loop;
      return True;
   end Valid_UTF_8;

   procedure Hold_Default_Text
     (Item : in out Registry; Text : String; Default : out Field_Default; Result : out Default_Result)
   is
      Held : Default_Text_Slot;
      Done : Boolean;
   begin
      Default := No_Field_Default;
      Result := Default_Mismatch;
      if not Valid_Default_Text (Text) then
         return;
      end if;
      Held.Length := Text'Length;
      Held.Data (1 .. Text'Length) := Text;
      Result := Default_Registry_Full;
      Text_Tables.Append (Item.Texts, Held, Done);
      if Done then
         Default := (Kind => String_Default, Value => Interfaces.Integer_64 (Text_Tables.Length (Item.Texts)));
         Result := Default_Set;
      end if;
   end Hold_Default_Text;

   procedure Set_Default
     (Item : in out Registry; Ref : Type_Reference; Field : Component_Index;
      Default : Field_Default; Result : out Default_Result)
   is
      Changed : Boolean;
   begin
      Result := Not_A_Field;
      if Ref not in Declared_Type or else Ref > Last (Item) then
         return;
      end if;
      declare
         Changed_Slot : Slot := Slot_Of (Item, Ref);
      begin
         if Changed_Slot.Definition.Form /= Product or else Field > Changed_Slot.Definition.Count then
            return;
         end if;
         Result := Default_Mismatch;
         if not Default_Fits (Item, Changed_Slot.Definition.Parts (Field).Payload, Default) then
            return;
         end if;
         Result := Default_Registry_Full;
         Changed_Slot.Defaults (Field) := Default;
         Slot_Tables.Replace (Item.Slots, Position (Ref), Changed_Slot, Changed);
         if Changed then Result := Default_Set; end if;
      end;
   end Set_Default;

   function Default_Of (Item : Registry; Ref : Type_Reference; Field : Component_Index) return Field_Default is
     (if Ref in Declared_Type and then Ref <= Last (Item) then Slot_Of (Item, Ref).Defaults (Field)
      else No_Field_Default);

   procedure Import_Definition
     (Source : Registry; Root : Type_Reference; Target : in out Registry;
      Ref : out Type_Reference; Result : out Import_Result)
   is
      --  Sized by the source: definitions refer only to its own types.
      Needed : array (Type_Reference range 0 .. Last (Source)) of Boolean := [others => False];
      Mapping : array (Type_Reference range 0 .. Last (Source)) of Type_Reference :=
        [others => Invalid_Type];
      Staged : Registry := Target;
      Translated, Existing : Description;
      Candidate : Type_Reference;
      Defined_As : Definition_Result;
   begin
      Ref := Invalid_Type;
      Result := Invalid_Root;
      if not Known (Source, Root) then return; end if;
      if Root <= Unit_Type then
         Ref := Root; Result := Imported; return;
      end if;
      Needed (Root) := True;
      --  Published definitions only refer backwards. Reverse traversal marks
      --  the closure; forward traversal below translates it without recursion.
      for Index in reverse Declared_Type'First .. Root loop
         if Needed (Index) then
            declare
               D : constant Description := Describe (Source, Index);
            begin
               for Part in 1 .. D.Count loop
                  if D.Parts (Part).Payload in Needed'Range then
                     Needed (D.Parts (Part).Payload) := True;
                  end if;
               end loop;
            end;
         end if;
      end loop;
      for Index in Integer_Type .. Unit_Type loop Mapping (Index) := Index; end loop;
      Result := Conflicting_Definition;
      for Index in Declared_Type'First .. Root loop
         if Needed (Index) then
            Translated := Describe (Source, Index);
            for Part in 1 .. Translated.Count loop
               Translated.Parts (Part).Payload :=
                 (if Translated.Parts (Part).Payload in Mapping'Range
                  then Mapping (Translated.Parts (Part).Payload) else Invalid_Type);
            end loop;
            Candidate := Find (Staged, Translated.Identifier);
            if Candidate = Invalid_Type and then Translated.Form = Bounded then
               Define_Range (Staged, Translated.Identifier, Low_Of (Source, Index),
                             High_Of (Source, Index), Candidate, Defined_As);
               if Defined_As /= Defined then
                  if Defined_As = Registry_Full then Result := Import_Full; end if;
                  return;
               end if;
            elsif Candidate = Invalid_Type then
               Define (Staged, Translated, Candidate, Defined_As);
               if Defined_As /= Defined then
                  if Defined_As = Registry_Full then Result := Import_Full; end if;
                  return;
               end if;
               --  Defaults travel with the type; they only name constants.
               if Translated.Form = Product then
                  declare
                     Defaulted : Slot := Slot_Of (Staged, Candidate);
                     Changed : Boolean;
                     Held : Default_Result;
                  begin
                     for Part in 1 .. Translated.Count loop
                        Defaulted.Defaults (Part) := Default_Of (Source, Index, Part);
                        --  A String default's text is held by its registry.
                        if Defaulted.Defaults (Part).Kind = String_Default then
                           Hold_Default_Text (Staged, Default_Text (Source, Defaulted.Defaults (Part)),
                                              Defaulted.Defaults (Part), Held);
                           if Held /= Default_Set then
                              if Held = Default_Registry_Full then Result := Import_Full; end if;
                              return;
                           end if;
                        end if;
                     end loop;
                     Slot_Tables.Replace (Staged.Slots, Position (Candidate), Defaulted, Changed);
                     if not Changed then Result := Import_Full; return; end if;
                  end;
               end if;
            else
               Existing := Describe (Staged, Candidate);
               if Existing.Form /= Translated.Form or Existing.Count /= Translated.Count then return; end if;
               if Existing.Form = Bounded and then
                 (Low_Of (Staged, Candidate) /= Low_Of (Source, Index) or else
                  High_Of (Staged, Candidate) /= High_Of (Source, Index))
               then
                  return;
               end if;
               for Part in 1 .. Translated.Count loop
                  if not Same (Existing.Parts (Part).Identifier, Translated.Parts (Part).Identifier)
                    or else Existing.Parts (Part).Payload /= Translated.Parts (Part).Payload
                    or else not Same_Default (Staged, Default_Of (Staged, Candidate, Part),
                                              Source, Default_Of (Source, Index, Part))
                  then return; end if;
               end loop;
            end if;
            Mapping (Index) := Candidate;
         end if;
      end loop;
      Target := Staged;
      Ref := Mapping (Root);
      Result := Imported;
   end Import_Definition;
end CCL.Types;
