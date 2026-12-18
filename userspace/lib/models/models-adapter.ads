-------------------------------------------------------------------------------
--  CuBit Models Library — Strongly-Typed Model_Adapter Recipes (SPARK-Proved)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Declarative, data-only Model_Adapter recipes that disambiguate classical /
--  purpose-built Direct_Native models from general-purpose LLMs adapted to
--  strongly-typed COMP-001 interfaces (com.cubit-os.model.*@1).
--
--  @description
--  Proved at gnatprove level 2 with 0 pragma Assume.
--  Security guarantees:
--    1. Explicit Binding_Mode disambiguation: Direct_Native (no prompt wrapper)
--       vs LLM_Adapted (requires a valid declarative Model_Adapter recipe).
--    2. Every Constrained_Enum recipe is guaranteed to carry Output_Channel =
--       Closed_Narrow and >= 2 valid enum variants with non-empty labels and
--       primary candidate tokens.
--    3. Render_Template substitutes {key} placeholders from typed caller fields
--       while neutralizing chat-template control delimiters ("<|", "|>") and
--       control characters inside untrusted caller values.
--    4. Validate_Cloud_Enum_Output enforces a strict closed-enum boundary on
--       remote llm.svc replies so untrusted prose can never leak past the slot.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.Policy;

package Models.Adapter with
   SPARK_Mode => On,
   Pure
is
   use type Models.Policy.Output_Channel;

   --  Explicit architectural disambiguation between classical/purpose-built
   --  models and general-purpose LLMs adapted via declarative recipes.
   type Binding_Mode is
     (Direct_Native,  --  Classical ML / fine-tuned / task-specific (no prompt wrapper)
      LLM_Adapted);   --  General-purpose LLM (local GGUF or cloud llm.svc) + recipe

   type Projection_Kind is
     (Proj_Constrained_Enum,  --  K-row exact LM-head scoring / strict enum boundary
      Proj_Bounded_Text);     --  Capped-token text generation (e.g., summarizer)

   Max_Adapters      : constant := 8;
   Max_Variants      : constant := 6;
   Max_Fields        : constant := 4;
   Max_Interface_Len : constant := 64;
   Max_Hint_Len      : constant := 48;
   Max_System_Len    : constant := 192;
   Max_Template_Len  : constant := 256;
   Max_Label_Len     : constant := 32;
   Max_Token_Len     : constant := 16;
   Max_Key_Len       : constant := 16;
   Max_Val_Len       : constant := 320;
   Max_Rendered_Len  : constant := 768;

   subtype Adapter_Count   is Natural range 0 .. Max_Adapters;
   subtype Adapter_Index   is Positive range 1 .. Max_Adapters;
   subtype Variant_Count_T is Natural range 0 .. Max_Variants;
   subtype Variant_Index   is Positive range 1 .. Max_Variants;
   subtype Field_Count_T   is Natural range 0 .. Max_Fields;
   subtype Field_Index     is Positive range 1 .. Max_Fields;

   subtype Interface_Length is Natural range 0 .. Max_Interface_Len;
   subtype Hint_Length      is Natural range 0 .. Max_Hint_Len;
   subtype System_Length    is Natural range 0 .. Max_System_Len;
   subtype Template_Length  is Natural range 0 .. Max_Template_Len;
   subtype Label_Length     is Natural range 0 .. Max_Label_Len;
   subtype Token_Length     is Natural range 0 .. Max_Token_Len;
   subtype Key_Length       is Natural range 0 .. Max_Key_Len;
   subtype Val_Length       is Natural range 0 .. Max_Val_Len;
   subtype Rendered_Length  is Natural range 0 .. Max_Rendered_Len;

   --  Canonical schema key for the 3-way email-urgency enum interface.
   Urgency_Verdict_Key : constant Schema_Key :=
     [16#4355_4249_5455_5247#, 16#454E_4359_5645_5244#,
      16#0000_0000_0000_0001#, 16#E550_2905_2026_0001#];

   Slot_Urgency_Contract : constant String := "com.cubit-os.model.email-urgency@1";

   type Enum_Variant_Spec is record
      Label        : String (1 .. Max_Label_Len) := [others => ' '];
      Label_Len    : Label_Length                := 0;
      Primary_Tok  : String (1 .. Max_Token_Len) := [others => ' '];
      Primary_Len  : Token_Length                := 0;
      Fallback_Tok : String (1 .. Max_Token_Len) := [others => ' '];
      Fallback_Len : Token_Length                := 0;
   end record;

   type Variant_Array is array (Variant_Index) of Enum_Variant_Spec;

   type Adapter_Recipe is record
      Active            : Boolean                      := False;
      Interface_Name    : String (1 .. Max_Interface_Len) := [others => ' '];
      Interface_Len     : Interface_Length             := 0;
      Model_Hint        : String (1 .. Max_Hint_Len)   := [others => ' '];
      Model_Hint_Len    : Hint_Length                  := 0;
      Input_Key         : Schema_Key                   := Zero_Schema_Key;
      Output_Key        : Schema_Key                   := Zero_Schema_Key;
      Channel           : Models.Policy.Output_Channel := Models.Policy.Closed_Narrow;
      Projection        : Projection_Kind              := Proj_Constrained_Enum;
      System_Prompt     : String (1 .. Max_System_Len) := [others => ' '];
      System_Len        : System_Length                := 0;
      Input_Template    : String (1 .. Max_Template_Len) := [others => ' '];
      Template_Len      : Template_Length              := 0;
      Max_Output_Tokens : Positive                     := 24;
      Variant_Count     : Variant_Count_T              := 0;
      Variants          : Variant_Array                := [others => (others => <>)];
   end record;

   --  Structural & security invariant for any active Model_Adapter recipe.
   function Recipe_Valid (R : Adapter_Recipe) return Boolean is
     (R.Active
      and then R.Interface_Len > 0
      and then R.Model_Hint_Len > 0
      and then R.Template_Len > 0
      and then
        (if R.Projection = Proj_Constrained_Enum then
            R.Channel = Models.Policy.Closed_Narrow
            and then R.Variant_Count >= 2
            and then (for all I in 1 .. R.Variant_Count =>
                        R.Variants (I).Label_Len > 0
                        and then R.Variants (I).Primary_Len > 0)
         else
            R.Max_Output_Tokens <= 512));

   type Recipe_Array is array (Adapter_Index) of Adapter_Recipe;

   type Adapter_Registry is record
      Count : Adapter_Count := 0;
      Items : Recipe_Array  := [others => (others => <>)];
   end record;

   type Field_Binding is record
      Key     : String (1 .. Max_Key_Len) := [others => ' '];
      Key_Len : Key_Length                := 0;
      Val     : String (1 .. Max_Val_Len) := [others => ' '];
      Val_Len : Val_Length                := 0;
   end record;

   type Field_Binding_Array is array (Field_Index) of Field_Binding;

   --  Initialize a registry with the vetted default recipes matching
   --  userspace/services/models/models-adapters.ccl.
   procedure Init_Default_Registry (Reg : out Adapter_Registry)
   with
      Post => Reg.Count > 0
              and then (for all I in 1 .. Reg.Count => Recipe_Valid (Reg.Items (I)));

   --  Register an additional declarative recipe (e.g., loaded at runtime).
   procedure Register_Recipe
     (Reg    : in out Adapter_Registry;
      Recipe : Adapter_Recipe;
      Added  : out Boolean)
   with
      Pre  => Recipe_Valid (Recipe),
      Post => (if Added then
                  Reg.Count = Reg.Count'Old + 1
                  and then Recipe_Valid (Reg.Items (Reg.Count))
               else
                  Reg.Count = Reg.Count'Old);

   --  Resolve the best adapter recipe for (Interface_Name, Model_Name):
   --    1. Exact model-specific override (matching base filename if path given)
   --    2. Universal wildcard recipe ("*") for that interface
   procedure Resolve_Adapter
     (Reg            : Adapter_Registry;
      Interface_Name : String;
      Model_Name     : String;
      Found          : out Boolean;
      Idx            : out Adapter_Index)
   with
      Post => (if Found then
                  Idx <= Reg.Count
                  and then Recipe_Valid (Reg.Items (Idx)));

   --  Helper to populate one typed Field_Binding entry cleanly.
   function Make_Field (Key, Val : String) return Field_Binding;

   --  Parse semicolon-separated "key=val;key=val" arguments into Field_Binding_Array
   --  for generic models.invoke-adapted calls.
   procedure Parse_Field_Args
     (Text        : String;
      Fields      : out Field_Binding_Array;
      Field_Count : out Field_Count_T);

   --  Render Recipe.Input_Template with typed caller fields into Out_Buf.
   --  Untrusted field values are sanitized so chat-template control delimiters
   --  ("<|", "|>") and ASCII control bytes can never escape the data slot.
   procedure Render_Template
     (Recipe      : Adapter_Recipe;
      Fields      : Field_Binding_Array;
      Field_Count : Field_Count_T;
      Out_Buf     : out String;
      Out_Len     : out Natural)
   with
      Pre  => Recipe_Valid (Recipe)
              and then Out_Buf'Length > 0
              and then Out_Buf'First <= Out_Buf'Last
              and then Out_Buf'Last < Natural'Last,
      Post => Out_Len <= Out_Buf'Length;

   --  Strictly validate a remote cloud LLM reply against a Constrained_Enum
   --  recipe's declared variants. Returns 0 if the output does not match any
   --  declared variant (enforcing the Closed_Narrow output boundary).
   function Validate_Cloud_Enum_Output
     (Recipe     : Adapter_Recipe;
      Raw_Output : String) return Variant_Count_T
   with
      Pre  => Recipe_Valid (Recipe)
              and then Recipe.Projection = Proj_Constrained_Enum,
      Post => Validate_Cloud_Enum_Output'Result <= Recipe.Variant_Count;

   --  Concise single-line summary of registered adapters for CCL.IPC `models.adapters`.
   function Registry_Summary (Reg : Adapter_Registry) return String;

end Models.Adapter;
