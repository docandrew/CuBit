-------------------------------------------------------------------------------
--  CuBit Models Library — Strongly-Typed Model_Adapter Recipes (SPARK-Proved)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.Catalog;

package body Models.Adapter with
   SPARK_Mode => On
is
   procedure Copy_Str
     (Src : String;
      Dst : out String;
      Len : out Natural)
   with
      Pre  => Dst'First = 1 and then Dst'Last < Natural'Last,
      Post => Len <= Dst'Length
              and then Len = Natural'Min (Src'Length, Dst'Length)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      for I in 0 .. N - 1 loop
         pragma Loop_Invariant (N <= Src'Length and then N <= Dst'Length);
         Dst (1 + I) := Src (Src'First + I);
      end loop;
      Len := N;
   end Copy_Str;

   function Make_Variant
     (Label        : String;
      Primary_Tok  : String;
      Fallback_Tok : String) return Enum_Variant_Spec
   with
      Pre  => Label'Length > 0 and then Primary_Tok'Length > 0,
      Post => Make_Variant'Result.Label_Len > 0
              and then Make_Variant'Result.Primary_Len > 0
   is
      V : Enum_Variant_Spec;
      L_Len, P_Len, F_Len : Natural;
   begin
      Copy_Str (Label, V.Label, L_Len);
      Copy_Str (Primary_Tok, V.Primary_Tok, P_Len);
      Copy_Str (Fallback_Tok, V.Fallback_Tok, F_Len);
      V.Label_Len    := L_Len;
      V.Primary_Len  := P_Len;
      V.Fallback_Len := F_Len;
      return V;
   end Make_Variant;

   function Base_Filename (Path : String) return String is
      Cut : Natural := 0;
   begin
      if Path'Length = 0 then
         return "";
      end if;
      for I in Path'Range loop
         pragma Loop_Invariant
           (Cut = 0 or else (Cut >= Path'First and then Cut <= Path'Last));
         if Path (I) = '/' then
            Cut := I;
         end if;
      end loop;
      if Cut = 0 then
         return Path;
      elsif Cut = Path'Last then
         return "";
      else
         return Path (Cut + 1 .. Path'Last);
      end if;
   end Base_Filename;

   function Canonical_Interface_Name (Name : String) return String is
   begin
      if Models.Catalog.Is_Spam_Slot_Name (Name) then
         return Models.Catalog.Slot_Email_Spam_Contract;
      elsif Models.Catalog.Is_Summarize_Slot_Name (Name) then
         return Models.Catalog.Slot_Summarize_Contract;
      elsif Name = "mail.urgency" or else Name = Slot_Urgency_Contract then
         return Slot_Urgency_Contract;
      else
         return Name;
      end if;
   end Canonical_Interface_Name;

   procedure Init_Default_Registry (Reg : out Adapter_Registry) is
      R1, R2, R3, R4 : Adapter_Recipe;
      L : Natural;
   begin
      Reg := (Count => 0, Items => [others => (others => <>)]);

      --  1. Universal email-spam-classifier@1 (Constrained_Enum, Closed_Narrow)
      R1.Active := True;
      Copy_Str (Models.Catalog.Slot_Email_Spam_Contract, R1.Interface_Name, L);
      R1.Interface_Len := L;
      Copy_Str ("*", R1.Model_Hint, L);
      R1.Model_Hint_Len := L;
      R1.Input_Key  := Models.Email_Sample_Key;
      R1.Output_Key := Models.Spam_Verdict_Key;
      R1.Channel    := Models.Policy.Closed_Narrow;
      R1.Projection := Proj_Constrained_Enum;
      Copy_Str
        ("You classify emails strictly as Spam or Ham. Reply ONLY with Probably_Spam or Probably_Not_Spam.",
         R1.System_Prompt, L);
      R1.System_Len := L;
      Copy_Str
        ("Classify this email as Spam or Ham." & ASCII.LF &
         "From: {sender}" & ASCII.LF &
         "Subject: {subject}" & ASCII.LF &
         "Body: {body}" & ASCII.LF &
         "Label:",
         R1.Input_Template, L);
      R1.Template_Len      := L;
      R1.Max_Output_Tokens := 12;
      R1.Variant_Count     := 2;
      R1.Variants (1)      := Make_Variant ("Probably_Spam", "Spam", "Yes");
      R1.Variants (2)      := Make_Variant ("Probably_Not_Spam", "Ham", "No");

      --  2. Small-model override for SmolLM2-135M on email-spam-classifier@1
      R2.Active := True;
      Copy_Str (Models.Catalog.Slot_Email_Spam_Contract, R2.Interface_Name, L);
      R2.Interface_Len := L;
      Copy_Str ("smollm2-135m-q8_0.gguf", R2.Model_Hint, L);
      R2.Model_Hint_Len := L;
      R2.Input_Key  := Models.Email_Sample_Key;
      R2.Output_Key := Models.Spam_Verdict_Key;
      R2.Channel    := Models.Policy.Closed_Narrow;
      R2.Projection := Proj_Constrained_Enum;
      Copy_Str ("Classify email as Spam or Ham.", R2.System_Prompt, L);
      R2.System_Len := L;
      Copy_Str
        ("Email triage (Spam or Ham)." & ASCII.LF &
         "From: {sender}" & ASCII.LF &
         "Subject: {subject}" & ASCII.LF &
         "Body: {body}" & ASCII.LF &
         "Class:",
         R2.Input_Template, L);
      R2.Template_Len      := L;
      R2.Max_Output_Tokens := 12;
      R2.Variant_Count     := 2;
      R2.Variants (1)      := Make_Variant ("Probably_Spam", "Spam", "Yes");
      R2.Variants (2)      := Make_Variant ("Probably_Not_Spam", "Ham", "No");

      --  3. Universal text-summarizer@1 (Bounded_Text, Open_Text)
      R3.Active := True;
      Copy_Str (Models.Catalog.Slot_Summarize_Contract, R3.Interface_Name, L);
      R3.Interface_Len := L;
      Copy_Str ("*", R3.Model_Hint, L);
      R3.Model_Hint_Len := L;
      R3.Input_Key  := Models.Agent_Prompt_Key;
      R3.Output_Key := Models.Agent_Stream_Key;
      R3.Channel    := Models.Policy.Open_Text;
      R3.Projection := Proj_Bounded_Text;
      Copy_Str ("Summarize the text in one concise sentence.", R3.System_Prompt, L);
      R3.System_Len := L;
      Copy_Str ("Summarize: {text}", R3.Input_Template, L);
      R3.Template_Len      := L;
      R3.Max_Output_Tokens := 24;
      R3.Variant_Count     := 0;

      --  4. Universal 3-way email-urgency@1 (Constrained_Enum, Closed_Narrow)
      R4.Active := True;
      Copy_Str (Slot_Urgency_Contract, R4.Interface_Name, L);
      R4.Interface_Len := L;
      Copy_Str ("*", R4.Model_Hint, L);
      R4.Model_Hint_Len := L;
      R4.Input_Key  := Models.Email_Sample_Key;
      R4.Output_Key := Urgency_Verdict_Key;
      R4.Channel    := Models.Policy.Closed_Narrow;
      R4.Projection := Proj_Constrained_Enum;
      Copy_Str ("Rate email urgency strictly as Urgent, Normal, or Low_Priority.", R4.System_Prompt, L);
      R4.System_Len := L;
      Copy_Str
        ("Rate urgency (Urgent, Normal, Low)." & ASCII.LF &
         "From: {sender}" & ASCII.LF &
         "Subject: {subject}" & ASCII.LF &
         "Body: {body}" & ASCII.LF &
         "Urgency:",
         R4.Input_Template, L);
      R4.Template_Len      := L;
      R4.Max_Output_Tokens := 12;
      R4.Variant_Count     := 3;
      R4.Variants (1)      := Make_Variant ("Urgent", "Urgent", "High");
      R4.Variants (2)      := Make_Variant ("Normal", "Normal", "Medium");
      R4.Variants (3)      := Make_Variant ("Low_Priority", "Low", "Later");

      Reg.Items (1) := R1;
      Reg.Items (2) := R2;
      Reg.Items (3) := R3;
      Reg.Items (4) := R4;
      Reg.Count     := 4;
   end Init_Default_Registry;

   procedure Register_Recipe
     (Reg    : in out Adapter_Registry;
      Recipe : Adapter_Recipe;
      Added  : out Boolean)
   is
   begin
      if Reg.Count = Max_Adapters then
         Added := False;
         return;
      end if;
      Reg.Count := Reg.Count + 1;
      Reg.Items (Reg.Count) := Recipe;
      Added := True;
   end Register_Recipe;

   procedure Resolve_Adapter
     (Reg            : Adapter_Registry;
      Interface_Name : String;
      Model_Name     : String;
      Found          : out Boolean;
      Idx            : out Adapter_Index)
   is
      Canon_Iface : constant String := Canonical_Interface_Name (Interface_Name);
      Base_Model  : constant String := Base_Filename (Model_Name);
      Wild_Found  : Boolean         := False;
      Wild_Idx    : Adapter_Index   := 1;
   begin
      Found := False;
      Idx   := 1;

      for I in 1 .. Reg.Count loop
         pragma Loop_Invariant
           ((if Wild_Found then Wild_Idx <= Reg.Count
                                and then Recipe_Valid (Reg.Items (Wild_Idx))));
         declare
            R : Adapter_Recipe renames Reg.Items (I);
         begin
            if Recipe_Valid (R)
              and then R.Interface_Name (1 .. R.Interface_Len) = Canon_Iface
            then
               declare
                  Hint : constant String := R.Model_Hint (1 .. R.Model_Hint_Len);
               begin
                  if Base_Model'Length > 0 and then Hint = Base_Model then
                     Found := True;
                     Idx   := I;
                     return;
                  elsif Hint = "*" and then not Wild_Found then
                     Wild_Found := True;
                     Wild_Idx   := I;
                  end if;
               end;
            end if;
         end;
      end loop;

      if Wild_Found then
         Found := True;
         Idx   := Wild_Idx;
      end if;
   end Resolve_Adapter;

   function Make_Field (Key, Val : String) return Field_Binding is
      F : Field_Binding;
      K_Len, V_Len : Natural;
   begin
      Copy_Str (Key, F.Key, K_Len);
      Copy_Str (Val, F.Val, V_Len);
      F.Key_Len := K_Len;
      F.Val_Len := V_Len;
      return F;
   end Make_Field;

   procedure Parse_Field_Args
     (Text        : String;
      Fields      : out Field_Binding_Array;
      Field_Count : out Field_Count_T)
   is
      Pos : Natural;
   begin
      Fields      := [others => (others => <>)];
      Field_Count := 0;

      if Text'Length = 0 then
         return;
      end if;

      Pos := Text'First;
      while Pos <= Text'Last and then Field_Count < Max_Fields loop
         pragma Loop_Invariant (Pos >= Text'First and then Pos <= Text'Last);
         pragma Loop_Invariant (Field_Count < Max_Fields);
         pragma Loop_Variant (Increases => Pos);
         declare
            Seg_End : Natural := Text'Last;
            Eq_Pos  : Natural := 0;
         begin
            for I in Pos .. Text'Last loop
               pragma Loop_Invariant (Eq_Pos = 0 or else (Eq_Pos >= Pos and then Eq_Pos < I));
               if Text (I) = ';' then
                  Seg_End := I - 1;
                  exit;
               elsif Text (I) = '=' and then Eq_Pos = 0 then
                  Eq_Pos := I;
               end if;
            end loop;

            if Eq_Pos > Pos and then Eq_Pos <= Seg_End then
               Field_Count := Field_Count + 1;
               if Eq_Pos < Seg_End then
                  Fields (Field_Count) :=
                    Make_Field (Text (Pos .. Eq_Pos - 1), Text (Eq_Pos + 1 .. Seg_End));
               else
                  Fields (Field_Count) :=
                    Make_Field (Text (Pos .. Eq_Pos - 1), "");
               end if;
            end if;

            exit when Seg_End >= Text'Last - 1;
            Pos := Seg_End + 2;
         end;
      end loop;
   end Parse_Field_Args;

   procedure Append_Char
     (Out_Buf : in out String;
      Out_Len : in out Natural;
      C       : Character)
   with
      Pre  => Out_Buf'Length > 0
              and then Out_Buf'First <= Out_Buf'Last
              and then Out_Buf'Last < Natural'Last
              and then Out_Len <= Out_Buf'Length,
      Post => Out_Len <= Out_Buf'Length
   is
   begin
      if Out_Len < Out_Buf'Length then
         Out_Buf (Out_Buf'First + Out_Len) := C;
         Out_Len := Out_Len + 1;
      end if;
   end Append_Char;

   --  Append untrusted caller field text while neutralizing chat-template
   --  delimiters ("<|", "|>") and ASCII control bytes so untrusted data can
   --  never break out of its data slot into a system/role instruction.
   procedure Append_Sanitized
     (Val     : String;
      Out_Buf : in out String;
      Out_Len : in out Natural)
   with
      Pre  => Out_Buf'Length > 0
              and then Out_Buf'First <= Out_Buf'Last
              and then Out_Buf'Last < Natural'Last
              and then Out_Len <= Out_Buf'Length,
      Post => Out_Len <= Out_Buf'Length
   is
      I : Natural;
   begin
      if Val'Length = 0 then
         return;
      end if;

      I := Val'First;
      while I <= Val'Last loop
         pragma Loop_Invariant (I >= Val'First and then I <= Val'Last);
         pragma Loop_Invariant (Out_Len <= Out_Buf'Length);
         pragma Loop_Variant (Increases => I);

         if I < Val'Last
           and then ((Val (I) = '<' and then Val (I + 1) = '|')
                     or else (Val (I) = '|' and then Val (I + 1) = '>'))
         then
            --  Neutralize special chat-template delimiter tokens ("<|", "|>")
            Append_Char (Out_Buf, Out_Len, ' ');
            exit when I >= Val'Last - 1;
            I := I + 2;
         else
            declare
               C : constant Character := Val (I);
            begin
               if C in ' ' .. '~' then
                  Append_Char (Out_Buf, Out_Len, C);
               elsif C = ASCII.LF or else C = ASCII.HT then
                  Append_Char (Out_Buf, Out_Len, ' ');
               end if;
            end;
            exit when I = Val'Last;
            I := I + 1;
         end if;
      end loop;
   end Append_Sanitized;

   procedure Render_Template
     (Recipe      : Adapter_Recipe;
      Fields      : Field_Binding_Array;
      Field_Count : Field_Count_T;
      Out_Buf     : out String;
      Out_Len     : out Natural)
   is
      Tmpl : constant String := Recipe.Input_Template (1 .. Recipe.Template_Len);
      Pos  : Positive := Tmpl'First;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;

      while Pos <= Tmpl'Last loop
         pragma Loop_Invariant (Pos >= Tmpl'First and then Pos <= Tmpl'Last);
         pragma Loop_Invariant (Out_Len <= Out_Buf'Length);
         pragma Loop_Variant (Increases => Pos);

         if Tmpl (Pos) = '{' and then Pos < Tmpl'Last then
            declare
               Close_Pos : Natural := 0;
            begin
               for J in Pos + 1 .. Tmpl'Last loop
                  if Tmpl (J) = '}' then
                     Close_Pos := J;
                     exit;
                  end if;
               end loop;

               if Close_Pos > Pos + 1 then
                  declare
                     Key_S   : constant String := Tmpl (Pos + 1 .. Close_Pos - 1);
                     Matched : Boolean := False;
                  begin
                     for K in 1 .. Field_Count loop
                        pragma Loop_Invariant (Out_Len <= Out_Buf'Length);
                        if Fields (K).Key_Len > 0
                          and then Fields (K).Key (1 .. Fields (K).Key_Len) = Key_S
                        then
                           if Fields (K).Val_Len > 0 then
                              Append_Sanitized
                                (Fields (K).Val (1 .. Fields (K).Val_Len),
                                 Out_Buf, Out_Len);
                           end if;
                           Matched := True;
                           exit;
                        end if;
                     end loop;
                     pragma Unreferenced (Matched);
                  end;
                  exit when Close_Pos = Tmpl'Last;
                  Pos := Close_Pos + 1;
               else
                  Append_Char (Out_Buf, Out_Len, Tmpl (Pos));
                  Pos := Pos + 1;
               end if;
            end;
         else
            Append_Char (Out_Buf, Out_Len, Tmpl (Pos));
            exit when Pos = Tmpl'Last;
            Pos := Pos + 1;
         end if;
      end loop;
   end Render_Template;

   function Is_Trim_Char (C : Character) return Boolean is
     (C = ' ' or else C = ASCII.LF or else C = ASCII.CR or else C = ASCII.HT
      or else C = '.' or else C = '"' or else C = ''' or else C = ':');

   function Validate_Cloud_Enum_Output
     (Recipe     : Adapter_Recipe;
      Raw_Output : String) return Variant_Count_T
   is
      First_Idx : Natural;
      Last_Idx  : Natural;
   begin
      if Raw_Output'Length = 0 then
         return 0;
      end if;

      First_Idx := Raw_Output'First;
      while First_Idx <= Raw_Output'Last and then Is_Trim_Char (Raw_Output (First_Idx)) loop
         pragma Loop_Invariant (First_Idx >= Raw_Output'First and then First_Idx <= Raw_Output'Last);
         pragma Loop_Variant (Increases => First_Idx);
         exit when First_Idx = Raw_Output'Last;
         First_Idx := First_Idx + 1;
      end loop;

      if Is_Trim_Char (Raw_Output (First_Idx)) then
         return 0;
      end if;

      Last_Idx := Raw_Output'Last;
      while Last_Idx > First_Idx and then Is_Trim_Char (Raw_Output (Last_Idx)) loop
         pragma Loop_Invariant (Last_Idx > First_Idx and then Last_Idx <= Raw_Output'Last);
         pragma Loop_Variant (Decreases => Last_Idx);
         Last_Idx := Last_Idx - 1;
      end loop;

      declare
         Clean : constant String := Raw_Output (First_Idx .. Last_Idx);
      begin
         for I in 1 .. Recipe.Variant_Count loop
            declare
               V : Enum_Variant_Spec renames Recipe.Variants (I);
            begin
               if Clean = V.Label (1 .. V.Label_Len)
                 or else Clean = V.Primary_Tok (1 .. V.Primary_Len)
               then
                  return I;
               end if;
            end;
         end loop;
      end;

      return 0;
   end Validate_Cloud_Enum_Output;

   function Registry_Summary (Reg : Adapter_Registry) return String is
      Buf : String (1 .. 480) := [others => ' '];
      Len : Natural := 0;

      procedure Emit (S : String)
      with
         Pre  => Len <= Buf'Length,
         Post => Len <= Buf'Length
      is
      begin
         for C of S loop
            pragma Loop_Invariant (Len <= Buf'Length);
            if Len < Buf'Length then
               Len := Len + 1;
               Buf (Len) := C;
            end if;
         end loop;
      end Emit;
   begin
      Emit ("adapters=" & Natural'Image (Reg.Count));
      for I in 1 .. Reg.Count loop
         pragma Loop_Invariant (Len <= Buf'Length);
         declare
            R : Adapter_Recipe renames Reg.Items (I);
         begin
            if Recipe_Valid (R) then
               Emit (" | ");
               Emit (R.Interface_Name (1 .. R.Interface_Len));
               Emit ("[");
               Emit (R.Model_Hint (1 .. R.Model_Hint_Len));
               if R.Projection = Proj_Constrained_Enum then
                  Emit (",Constrained_Enum(");
                  Emit (Natural'Image (R.Variant_Count));
                  Emit ("),Closed_Narrow]");
               else
                  Emit (",Bounded_Text,Open_Text]");
               end if;
            end if;
         end;
      end loop;
      return Buf (1 .. Len);
   end Registry_Summary;

end Models.Adapter;
