with Client_Text_Fold;

package body CuBit.Fonts is
   use type Interfaces.Unsigned_32;
   subtype Code is Natural range 32 .. 126;
   subtype Extended_Code is Natural range 16#80# .. 16#FF#;
   Fallback_Code : constant Code := Character'Pos ('?');

   function Native_Glyph (Font, Size, Code, At_Phase : Interfaces.Unsigned_32)
     return Glyph_Access
     with Import, Convention => C, External_Name => "cubit_font_glyph";

   function Native_Advance (Font, Code : Interfaces.Unsigned_32)
     return Interfaces.Unsigned_32
     with Import, Convention => C, External_Name => "cubit_font_advance";

   type Advances is array (Code) of Interfaces.Unsigned_32 with Convention => C;
   type Pairs is array (Code, Code) of Interfaces.Integer_16 with Convention => C;
   type Extended_Advances is array (Extended_Code) of Interfaces.Unsigned_32 with Convention => C;
   type Layout is record
      Advance : Advances;
      Kerning : Pairs;
      Extended : Extended_Advances;
   end record with Convention => C;
   type Layout_Access is access constant Layout with Convention => C;
   function Native_Layout (Font : Interfaces.Unsigned_32) return Layout_Access
     with Import, Convention => C, External_Name => "cubit_font_layout";

   function Native_Register (Font : Interfaces.Unsigned_32; Bytes : System.Address; Length : Interfaces.Unsigned_64)
     return Interfaces.Unsigned_32
     with Import, Convention => C, External_Name => "cubit_font_register";

   --  Defensive fallback if the bundled asset cannot be decoded; do not
   --  dereference a failed FFI result. This is not a second font backend.
   Missing : aliased constant Glyph :=
     (Advance => Mono_Width * Glyph_Pen.Unit, Height => Line_Height, Origin => Origin,
      Ink_Left | Ink_Top | Ink_Width | Ink_Height | Baseline => 0,
      Alpha => [others => [others => 0]]);

   function Get (Font : Face; Ch : Character;
                 Size : Raster_Size := Normal; At_Phase : Phase := 0) return not null Glyph_Access
   is
      Result : constant Glyph_Access := Native_Glyph
        (Face'Pos (Font), Raster_Size'Pos (Size), Character'Pos (Ch),
         Interfaces.Unsigned_32 (At_Phase));
   begin
      return (if Result = null then Missing'Access else Result);
   end Get;

   function Get_Code (Font : Face; Code : Interfaces.Unsigned_32;
                      Size : Raster_Size := Normal; At_Phase : Phase := 0) return not null Glyph_Access
   is
      Result : constant Glyph_Access := Native_Glyph
        (Face'Pos (Font), Raster_Size'Pos (Size), Code,
         Interfaces.Unsigned_32 (At_Phase));
   begin
      return (if Result = null then Missing'Access else Result);
   end Get_Code;

   procedure Register
     (Slot : Reading_Face; Bytes : System.Address; Length : Natural; Status : out Register_Status)
   is
      Answer : constant Interfaces.Unsigned_32 :=
        Native_Register (Face'Pos (Slot), Bytes, Interfaces.Unsigned_64 (Length));
   begin
      Status := (case Answer is when 0 => Registered, when 2 => Not_A_Font, when others => Refused);
   end Register;

   function Available (Font : Face) return Boolean is
     (Font = Monospace or else Native_Layout (Face'Pos (Font)) /= null);

   --  A size's em over the base em.
   type Scale is record
      Numerator, Denominator : Positive;
   end record;
   function Scale_Of (Size : Raster_Size) return Scale is
     (case Size is when Normal => (1, 1), when Double_Size => (2, 1), when Small => (3, 4));

   function Scaled (Value : Natural; Size : Raster_Size) return Natural is
     (Value * Scale_Of (Size).Numerator / Scale_Of (Size).Denominator);
   function Scaled_Pair (Value : Integer; Size : Raster_Size) return Integer is
     (Value * Scale_Of (Size).Numerator / Scale_Of (Size).Denominator);

   --  The code the faces draw for Ch (Fallback_Code for a control).
   function Code_Of (Ch : Character) return Natural is
     (if Character'Pos (Ch) in Code then Character'Pos (Ch)
      elsif Character'Pos (Ch) in Extended_Code then Character'Pos (Ch)
      else Fallback_Code);

   function Advance_Of (Table : Layout_Access; Ch : Natural) return Natural is
     (Natural (Interfaces.Unsigned_32'Min
        ((if Ch in Code then Table.Advance (Ch) else Table.Extended (Ch)), Glyph_Pen.Advance_Limit)))
   with Pre => Table /= null and then (Ch in Code or else Ch in Extended_Code);

   procedure Lay_Out (Font : Face; Text : String; X : Glyph_Pen.Pixel; Size : Raster_Size := Normal) is
      Table : constant Layout_Access :=
        (if Font = Monospace then null else Native_Layout (Face'Pos (Font)));
      Pen : Glyph_Pen.Position := Glyph_Pen.Start (X);
      Previous : Natural := Fallback_Code;
      Current : Natural;
   begin
      for I in Text'Range loop
         Current := Code_Of (Text (I));
         if Table /= null and then I > Text'First and then Previous in Code and then Current in Code then
            Pen := Glyph_Pen.Step
              (Pen, 0, Integer'Max (-Glyph_Pen.Kerning_Limit, Integer'Min
                 (Glyph_Pen.Kerning_Limit, Scaled_Pair (Integer (Table.Kerning (Previous, Current)), Size))));
         end if;
         Visit (I, Text (I), Pen);
         Pen := Glyph_Pen.Step
           (Pen, Natural'Min (Glyph_Pen.Advance_Limit,
                              Scaled ((if Table = null then Mono_Width * Glyph_Pen.Unit
                                       else Advance_Of (Table, Current)), Size)), 0);
         Previous := Current;
      end loop;
   end Lay_Out;

   function Width (Font : Face; Text : String; Size : Raster_Size := Normal) return Natural is
      Last : Glyph_Pen.Position := 0;
      Table : constant Layout_Access :=
        (if Font = Monospace then null else Native_Layout (Face'Pos (Font)));
   begin
      if Font = Monospace then
         return Scaled (Text'Length * Mono_Width, Size);
      elsif Table = null then
         return 0;   --  a reading face not registered: nothing is drawn
      end if;
      declare
         procedure Note (Index : Positive; Ch : Character; Pen : Glyph_Pen.Position) is
            pragma Unreferenced (Index);
         begin
            Last := Glyph_Pen.Step
              (Pen, Natural'Min (Glyph_Pen.Advance_Limit, Scaled (Advance_Of (Table, Code_Of (Ch)), Size)), 0);
         end Note;
         procedure Measure is new Lay_Out (Note);
      begin
         Measure (Font, Text, 0, Size);
      end;
      return Glyph_Pen.Nearest (Last);
   end Width;

   function Baseline (Font : Face; Size : Raster_Size := Normal) return Natural is
     (Natural (Interfaces.Unsigned_32'Min (Get (Font, 'x', Size).Baseline, Interfaces.Unsigned_32 (Max_Width))));
   function Line (Font : Face; Size : Raster_Size := Normal) return Natural is
     (Natural (Interfaces.Unsigned_32'Min (Get (Font, 'x', Size).Height, Interfaces.Unsigned_32 (2 * Line_Height))));

   function Boundary (Font : Face; Text : String; Count : Natural) return Natural is
   begin
      if Count = 0 or else Text'Length = 0 then
         return 0;
      elsif Count >= Text'Length then
         return Width (Font, Text);
      end if;
      declare
         Last : constant Positive := Text'First + Count;
         Result : Natural := 0;
         procedure Note (Index : Positive; Ch : Character; Pen : Glyph_Pen.Position) is
            pragma Unreferenced (Ch);
         begin
            if Index = Last then Result := Glyph_Pen.Nearest (Pen); end if;
         end Note;
         procedure Find is new Lay_Out (Note);
      begin
         --  Through character Last: its pen includes the kerning before it.
         Find (Font, Text (Text'First .. Last), 0);
         return Result;
      end;
   end Boundary;

   function Boundary_At (Font : Face; Text : String; X : Natural) return Natural is
      Result : Natural := Text'Length;
      Found : Boolean := False;
      Previous : Natural := 0;
      procedure Note (Index : Positive; Ch : Character; Pen : Glyph_Pen.Position) is
         pragma Unreferenced (Ch);
         Here : constant Natural := Glyph_Pen.Nearest (Pen);
      begin
         --  Left of the midpoint between the boundaries around the previous
         --  character: the caret goes before it.
         if not Found and then Index > Text'First and then X < (Previous + Here) / 2 then
            Result := Index - 1 - Text'First;
            Found := True;
         end if;
         Previous := Here;
      end Note;
      procedure Scan is new Lay_Out (Note);
   begin
      if Text'Length = 0 then
         return 0;
      end if;
      Scan (Font, Text, 0);
      if not Found and then X < (Previous + Width (Font, Text)) / 2 then
         Result := Text'Length - 1;
      end if;
      return Result;
   end Boundary_At;
   function Advance_Code (Font : Face; Code : Interfaces.Unsigned_32;
                          Size : Raster_Size := Normal) return Natural
   is
      Table : constant Layout_Access :=
        (if Font = Monospace then null else Native_Layout (Face'Pos (Font)));
      Raw : Interfaces.Unsigned_32;
   begin
      if Font = Monospace then
         return Natural'Min (Glyph_Pen.Advance_Limit, Scaled (Mono_Width * Glyph_Pen.Unit, Size));
      elsif Table = null then
         return 0;
      elsif Code in 32 .. 126 then
         Raw := Table.Advance (Natural (Code));
      elsif Code in 16#80# .. 16#FF# then
         Raw := Table.Extended (Natural (Code));
      else
         Raw := Native_Advance (Face'Pos (Font), Code);
      end if;
      return Natural'Min (Glyph_Pen.Advance_Limit,
                          Scaled (Natural (Interfaces.Unsigned_32'Min (Raw, Glyph_Pen.Advance_Limit)), Size));
   end Advance_Code;

   procedure Lay_Out_UTF8 (Font : Face; Text : String; X : Glyph_Pen.Pixel; Size : Raster_Size := Normal) is
      Table : constant Layout_Access :=
        (if Font = Monospace then null else Native_Layout (Face'Pos (Font)));
      Pen : Glyph_Pen.Position := Glyph_Pen.Start (X);
      Previous : Natural := Fallback_Code;
      Index : Positive;
      Scalar : Natural;
      Length : Positive;
      Valid : Boolean;
      Eff_Code : Interfaces.Unsigned_32;
      Adv : Natural;
   begin
      if Text'Length = 0 then
         return;
      end if;
      Index := Text'First;
      loop
         Client_Text_Fold.Decode (Text, Index, Scalar, Length, Valid);
         if Valid and then (Scalar in 32 .. 126 or else Scalar >= 16#A0#) then
            Eff_Code := Interfaces.Unsigned_32 (Scalar);
         elsif not Valid and then Character'Pos (Text (Index)) in 16#80# .. 16#FF# then
            --  Gracefully handle any legacy Windows-1252 single-byte string.
            Eff_Code := Interfaces.Unsigned_32 (Character'Pos (Text (Index)));
            Length := 1;
         else
            Eff_Code := Interfaces.Unsigned_32 (Fallback_Code);
         end if;
         if Table /= null and then Index > Text'First
           and then Previous in Code and then Eff_Code in 32 .. 126
         then
            Pen := Glyph_Pen.Step
              (Pen, 0, Integer'Max (-Glyph_Pen.Kerning_Limit, Integer'Min
                 (Glyph_Pen.Kerning_Limit,
                  Scaled_Pair (Integer (Table.Kerning (Previous, Natural (Eff_Code))), Size))));
         end if;
         Visit (Index, Eff_Code, Pen);
         if Table = null then
            Adv := Natural'Min (Glyph_Pen.Advance_Limit, Scaled (Mono_Width * Glyph_Pen.Unit, Size));
         elsif Eff_Code in 32 .. 126 then
            Adv := Natural'Min (Glyph_Pen.Advance_Limit, Scaled (Advance_Of (Table, Natural (Eff_Code)), Size));
         elsif Eff_Code in 16#80# .. 16#FF# then
            Adv := Natural'Min (Glyph_Pen.Advance_Limit, Scaled (Advance_Of (Table, Natural (Eff_Code)), Size));
         else
            Adv := Advance_Code (Font, Eff_Code, Size);
         end if;
         Pen := Glyph_Pen.Step (Pen, Adv, 0);
         Previous := (if Eff_Code in 32 .. 126 then Natural (Eff_Code) else Fallback_Code);
         exit when Text'Last - Index < Length;
         Index := Index + Length;
      end loop;
   end Lay_Out_UTF8;

   function Width_UTF8 (Font : Face; Text : String; Size : Raster_Size := Normal) return Natural is
      Last : Glyph_Pen.Position := 0;
      Table : constant Layout_Access :=
        (if Font = Monospace then null else Native_Layout (Face'Pos (Font)));
   begin
      if Text'Length = 0 then
         return 0;
      elsif Font /= Monospace and then Table = null then
         return 0;
      end if;
      declare
         procedure Note (Index : Positive; CP : Interfaces.Unsigned_32; Pen : Glyph_Pen.Position) is
            pragma Unreferenced (Index);
         begin
            Last := Glyph_Pen.Step (Pen, Advance_Code (Font, CP, Size), 0);
         end Note;
         procedure Measure is new Lay_Out_UTF8 (Note);
      begin
         Measure (Font, Text, 0, Size);
      end;
      return Glyph_Pen.Nearest (Last);
   end Width_UTF8;

   function Boundary_UTF8 (Font : Face; Text : String; Byte_Count : Natural) return Natural is
   begin
      if Byte_Count = 0 or else Text'Length = 0 then
         return 0;
      elsif Byte_Count >= Text'Length then
         return Width_UTF8 (Font, Text);
      end if;
      declare
         Target : constant Positive := Text'First + Byte_Count;
         Result : Natural := 0;
         Found  : Boolean := False;
         procedure Note (Index : Positive; CP : Interfaces.Unsigned_32; Pen : Glyph_Pen.Position) is
            pragma Unreferenced (CP);
         begin
            if not Found and then Index >= Target then
               Result := Glyph_Pen.Nearest (Pen);
               Found := True;
            end if;
         end Note;
         procedure Find is new Lay_Out_UTF8 (Note);
      begin
         Find (Font, Text, 0);
         return (if Found then Result else Width_UTF8 (Font, Text));
      end;
   end Boundary_UTF8;

   function Boundary_At_UTF8 (Font : Face; Text : String; X : Natural) return Natural is
      Result : Natural := Text'Length;
      Found : Boolean := False;
      Previous : Natural := 0;
      Prev_Byte : Natural := 0;
      procedure Note (Index : Positive; CP : Interfaces.Unsigned_32; Pen : Glyph_Pen.Position) is
         pragma Unreferenced (CP);
         Here : constant Natural := Glyph_Pen.Nearest (Pen);
      begin
         if not Found and then Index > Text'First and then X < (Previous + Here) / 2 then
            Result := Prev_Byte;
            Found := True;
         end if;
         Previous := Here;
         Prev_Byte := Index - Text'First;
      end Note;
      procedure Scan is new Lay_Out_UTF8 (Note);
   begin
      if Text'Length = 0 then
         return 0;
      end if;
      Scan (Font, Text, 0);
      if not Found and then X < (Previous + Width_UTF8 (Font, Text)) / 2 then
         Result := Prev_Byte;
      end if;
      return Result;
   end Boundary_At_UTF8;
end CuBit.Fonts;
