------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.CVIF.Codec with SPARK_Mode is

   Magic_0 : constant Unsigned_8 := 16#43#;  --  'C'
   Magic_1 : constant Unsigned_8 := 16#56#;  --  'V'
   Magic_2 : constant Unsigned_8 := 16#49#;  --  'I'
   Magic_3 : constant Unsigned_8 := 16#46#;  --  'F'

   function Read_U16 (B : Byte_Array; Pos : Natural) return Unsigned_16 is
     (Unsigned_16 (B (Pos)) or Shift_Left (Unsigned_16 (B (Pos + 1)), 8))
     with Pre => B'First = 0 and then B'Length >= 2 and then Pos <= B'Length - 2;

   function Read_U32 (B : Byte_Array; Pos : Natural) return Unsigned_32 is
     (Unsigned_32 (B (Pos))
      or Shift_Left (Unsigned_32 (B (Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (B (Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (B (Pos + 3)), 24))
     with Pre => B'First = 0 and then B'Length >= 4 and then Pos <= B'Length - 4;

   function Read_I16 (B : Byte_Array; Pos : Natural) return Integer
     with Pre  => B'First = 0 and then B'Length >= 2 and then Pos <= B'Length - 2,
          Post => Read_I16'Result in -32_768 .. 32_767
   is
      U : constant Unsigned_16 := Read_U16 (B, Pos);
   begin
      if U >= 32_768 then
         return Integer (U) - 65_536;
      else
         return Integer (U);
      end if;
   end Read_I16;

   procedure Write_U16 (B : in out Byte_Array; Pos : Natural; Val : Unsigned_16)
     with Pre => B'First = 0 and then B'Length >= 2 and then Pos <= B'Length - 2
   is
   begin
      B (Pos)     := Unsigned_8 (Val and 16#FF#);
      B (Pos + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
   end Write_U16;

   procedure Write_U32 (B : in out Byte_Array; Pos : Natural; Val : Unsigned_32)
     with Pre => B'First = 0 and then B'Length >= 4 and then Pos <= B'Length - 4
   is
   begin
      B (Pos)     := Unsigned_8 (Val and 16#FF#);
      B (Pos + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
      B (Pos + 2) := Unsigned_8 (Shift_Right (Val, 16) and 16#FF#);
      B (Pos + 3) := Unsigned_8 (Shift_Right (Val, 24) and 16#FF#);
   end Write_U32;

   procedure Write_I16 (B : in out Byte_Array; Pos : Natural; Val : Coord)
     with Pre => B'First = 0 and then B'Length >= 2 and then Pos <= B'Length - 2
   is
      U : constant Unsigned_16 :=
        (if Val < 0 then Unsigned_16 (65_536 + Val) else Unsigned_16 (Val));
   begin
      Write_U16 (B, Pos, U);
   end Write_I16;

   procedure Write_RGB (B : in out Byte_Array; Pos : Natural; C : Color)
     with Pre => B'First = 0 and then B'Length >= 3 and then Pos <= B'Length - 3
   is
   begin
      B (Pos)     := Unsigned_8 (Shift_Right (C, 16) and 16#FF#);
      B (Pos + 1) := Unsigned_8 (Shift_Right (C, 8) and 16#FF#);
      B (Pos + 2) := Unsigned_8 (C and 16#FF#);
   end Write_RGB;

   function Read_RGB (B : Byte_Array; Pos : Natural) return Color is
     (Shift_Left (Unsigned_32 (B (Pos)), 16)
      or Shift_Left (Unsigned_32 (B (Pos + 1)), 8)
      or Unsigned_32 (B (Pos + 2)))
     with Pre => B'First = 0 and then B'Length >= 3 and then Pos <= B'Length - 3;

   procedure Read_Coord
     (B      : Byte_Array;
      Pos    : Natural;
      Value  : out Coord;
      Status : out Decode_Status)
     with Pre => B'First = 0 and then B'Length >= 2 and then Pos <= B'Length - 2
   is
      Raw : constant Integer := Read_I16 (B, Pos);
   begin
      if Raw < Coord'First or else Raw > Coord'Last then
         Value := 0;
         Status := Bad_Coord;
      else
         Value := Coord (Raw);
         Status := OK;
      end if;
   end Read_Coord;

   procedure Read_Point
     (B      : Byte_Array;
      Pos    : Natural;
      X, Y   : out Coord;
      Status : out Decode_Status)
     with Pre => B'First = 0 and then B'Length >= 4 and then Pos <= B'Length - 4
   is
   begin
      Read_Coord (B, Pos, X, Status);
      if Status /= OK then
         Y := 0;
         return;
      end if;
      Read_Coord (B, Pos + 2, Y, Status);
   end Read_Point;

   function Op_Code (K : Shape_Kind) return Unsigned_8 is
     (case K is
         when Shape_Polygon       => 0,
         when Shape_RRect         => 1,
         when Shape_Circle        => 2,
         when Shape_Polyline      => 3,
         when Shape_Bezier_Fill   => 4,
         when Shape_Bezier_Stroke => 5);

   function Axis_Code (A : Gradient_Axis) return Unsigned_8 is
     (case A is
         when Solid      => 0,
         when Vertical   => 1,
         when Horizontal => 2,
         when Diagonal   => 3);

   function Seg_Code (K : Segment_Kind) return Unsigned_8 is
     (case K is
         when Seg_Line_To  => 0,
         when Seg_Quad_To  => 1,
         when Seg_Cubic_To => 2,
         when Seg_Move_To  => 3,
         when Seg_Close    => 4);

   procedure Decode_Poly_Payload
     (Bytes     : Byte_Array;
      Slice_End : Natural;
      Pos       : in out Natural;
      Min_V     : Positive;
      N_V       : Natural;
      Cmd       : in out Command;
      Status    : out Decode_Status)
     with Pre  => Bytes'First = 0
            and then Slice_End <= Bytes'Length
            and then Pos <= Slice_End
            and then Min_V <= Max_Vertices,
          Post => Pos >= Pos'Old and then Pos <= Slice_End
            and then Cmd.Kind = Cmd.Kind'Old
            and then (if Status = OK then Cmd.Count >= Min_V)
   is
      St : Decode_Status;
   begin
      if N_V < Min_V or else N_V > Max_Vertices then
         Status := Bad_Count;
         return;
      end if;
      if Slice_End - Pos < N_V * 4 then
         Status := Truncated;
         return;
      end if;
      Cmd.Count := N_V;
      for VI in 1 .. N_V loop
         pragma Loop_Invariant (Pos >= Pos'Loop_Entry and then Pos <= Slice_End);
         pragma Loop_Invariant (Slice_End - Pos >= (N_V - VI + 1) * 4);
         declare
            PX, PY : Coord;
         begin
            Read_Point (Bytes, Pos, PX, PY, St);
            if St /= OK then
               Status := St;
               return;
            end if;
            Cmd.Verts (VI) := (X => PX, Y => PY);
            Pos := Pos + 4;
         end;
      end loop;
      Status := OK;
   end Decode_Poly_Payload;

   procedure Decode_RRect_Payload
     (Bytes     : Byte_Array;
      Slice_End : Natural;
      Pos       : in out Natural;
      Cnt_B     : Unsigned_8;
      Cmd       : in out Command;
      Status    : out Decode_Status)
     with Pre  => Bytes'First = 0
            and then Slice_End <= Bytes'Length
            and then Pos <= Slice_End,
          Post => Pos >= Pos'Old and then Pos <= Slice_End
            and then Cmd.Kind = Cmd.Kind'Old
            and then (if Status = OK then
                        Cmd.W >= 0 and then Cmd.H >= 0
                          and then Integer (Cmd.X) + Integer (Cmd.W) <= Coord'Last
                          and then Integer (Cmd.Y) + Integer (Cmd.H) <= Coord'Last)
   is
      RX, RY, RW, RH : Coord;
      Rad_U          : Unsigned_16;
      St             : Decode_Status;
   begin
      if Cnt_B /= 0 then
         Status := Bad_Count;
         return;
      end if;
      if Slice_End - Pos < 10 then
         Status := Truncated;
         return;
      end if;
      Read_Point (Bytes, Pos, RX, RY, St);
      if St /= OK then
         Status := St;
         return;
      end if;
      Read_Point (Bytes, Pos + 4, RW, RH, St);
      if St /= OK then
         Status := St;
         return;
      end if;
      Rad_U := Read_U16 (Bytes, Pos + 8);
      Pos := Pos + 10;
      if RW < 0 or else RH < 0
        or else Integer (RX) + Integer (RW) > Coord'Last
        or else Integer (RY) + Integer (RH) > Coord'Last
      then
         Status := Bad_Coord;
         return;
      end if;
      if Natural (Rad_U) > Radius_Value'Last then
         Status := Bad_Radius;
         return;
      end if;
      Cmd.X := RX;
      Cmd.Y := RY;
      Cmd.W := RW;
      Cmd.H := RH;
      Cmd.Radius := Radius_Value (Rad_U);
      Status := OK;
   end Decode_RRect_Payload;

   procedure Decode_Circle_Payload
     (Bytes     : Byte_Array;
      Slice_End : Natural;
      Pos       : in out Natural;
      Cnt_B     : Unsigned_8;
      Cmd       : in out Command;
      Status    : out Decode_Status)
     with Pre  => Bytes'First = 0
            and then Slice_End <= Bytes'Length
            and then Pos <= Slice_End,
          Post => Pos >= Pos'Old and then Pos <= Slice_End
            and then Cmd.Kind = Cmd.Kind'Old
   is
      CX, CY : Coord;
      Rad_U  : Unsigned_16;
      St     : Decode_Status;
   begin
      if Cnt_B /= 0 then
         Status := Bad_Count;
         return;
      end if;
      if Slice_End - Pos < 6 then
         Status := Truncated;
         return;
      end if;
      Read_Point (Bytes, Pos, CX, CY, St);
      if St /= OK then
         Status := St;
         return;
      end if;
      Rad_U := Read_U16 (Bytes, Pos + 4);
      Pos := Pos + 6;
      if Natural (Rad_U) > Radius_Value'Last then
         Status := Bad_Radius;
         return;
      end if;
      Cmd.X := CX;
      Cmd.Y := CY;
      Cmd.Radius := Radius_Value (Rad_U);
      Status := OK;
   end Decode_Circle_Payload;

   procedure Decode_Bezier_Payload
     (Bytes     : Byte_Array;
      Slice_End : Natural;
      Pos       : in out Natural;
      N_Seg     : Natural;
      Segs      : in out Path_Segment_Pool;
      Seg_Used  : in out Pool_Segment_Count;
      Cmd       : in out Command;
      Status    : out Decode_Status)
     with Pre  => Bytes'First = 0
            and then Slice_End <= Bytes'Length
            and then Pos <= Slice_End,
          Post => Pos >= Pos'Old and then Pos <= Slice_End
            and then Cmd.Kind = Cmd.Kind'Old
            and then Seg_Used >= Seg_Used'Old
            and then (if Status = OK then
                        Cmd.Seg_Count >= 1
                          and then Cmd.Seg_First <= Seg_Used
                          and then Cmd.Seg_Count <= Seg_Used - Cmd.Seg_First + 1)
   is
      SX, SY    : Coord;
      First_Seg : Pool_Segment_Index;
      St        : Decode_Status;
   begin
      if N_Seg < 1 or else N_Seg > Max_Path_Segments then
         Status := Bad_Count;
         return;
      end if;
      if N_Seg > Max_Icon_Segments - Seg_Used then
         Status := Segment_Overflow;
         return;
      end if;
      if Slice_End - Pos < 4 then
         Status := Truncated;
         return;
      end if;
      Read_Point (Bytes, Pos, SX, SY, St);
      if St /= OK then
         Status := St;
         return;
      end if;
      Pos := Pos + 4;
      Cmd.X := SX;
      Cmd.Y := SY;
      First_Seg := Seg_Used + 1;
      Cmd.Seg_First := First_Seg;
      Cmd.Seg_Count := N_Seg;

      for SI in 0 .. N_Seg - 1 loop
         pragma Loop_Invariant (Pos >= Pos'Loop_Entry and then Pos <= Slice_End);
         pragma Loop_Invariant (Seg_Used = First_Seg - 1 + SI);
         pragma Loop_Invariant (First_Seg - 1 + N_Seg <= Max_Icon_Segments);

         if Slice_End - Pos < 1 then
            Status := Truncated;
            return;
         end if;
         declare
            SK  : constant Unsigned_8 := Bytes (Pos);
            Seg : Path_Segment := (others => <>);
         begin
            Pos := Pos + 1;
            case SK is
               when 0 | 3 =>
                  Seg.Kind := (if SK = 0 then Seg_Line_To else Seg_Move_To);
                  if Slice_End - Pos < 4 then
                     Status := Truncated;
                     return;
                  end if;
                  Read_Point (Bytes, Pos, Seg.X, Seg.Y, St);
                  if St /= OK then
                     Status := St;
                     return;
                  end if;
                  Pos := Pos + 4;

               when 1 =>
                  Seg.Kind := Seg_Quad_To;
                  if Slice_End - Pos < 8 then
                     Status := Truncated;
                     return;
                  end if;
                  Read_Point (Bytes, Pos, Seg.CX1, Seg.CY1, St);
                  if St /= OK then
                     Status := St;
                     return;
                  end if;
                  Read_Point (Bytes, Pos + 4, Seg.X, Seg.Y, St);
                  if St /= OK then
                     Status := St;
                     return;
                  end if;
                  Pos := Pos + 8;

               when 2 =>
                  Seg.Kind := Seg_Cubic_To;
                  if Slice_End - Pos < 12 then
                     Status := Truncated;
                     return;
                  end if;
                  Read_Point (Bytes, Pos, Seg.CX1, Seg.CY1, St);
                  if St /= OK then
                     Status := St;
                     return;
                  end if;
                  Read_Point (Bytes, Pos + 4, Seg.CX2, Seg.CY2, St);
                  if St /= OK then
                     Status := St;
                     return;
                  end if;
                  Read_Point (Bytes, Pos + 8, Seg.X, Seg.Y, St);
                  if St /= OK then
                     Status := St;
                     return;
                  end if;
                  Pos := Pos + 12;

               when 4 =>
                  Seg.Kind := Seg_Close;

               when others =>
                  Status := Bad_Segment;
                  return;
            end case;

            Seg_Used := Seg_Used + 1;
            Segs (Seg_Used) := Seg;
         end;
      end loop;
      Status := OK;
   end Decode_Bezier_Payload;

   procedure Decode_Icon_Slice
     (Bytes   : Byte_Array;
      Start   : Natural;
      Length  : Natural;
      Program : out Icon_Program;
      Status  : out Decode_Status)
     with Pre  => Bytes'First = 0
            and then Bytes'Length <= Max_Pack_Bytes
            and then Start <= Bytes'Length
            and then Length <= Bytes'Length - Start,
          Post => (if Status = OK then Valid_Program (Program))
   is
      Slice_End : constant Natural := Start + Length;
      Pos       : Natural := Start;
      Units     : Unsigned_16;
      Cmd_Cnt   : Unsigned_16;
      Icon_Fl   : Unsigned_8;
      Seg_Used  : Pool_Segment_Count := 0;
   begin
      Program := Empty_Program;
      if Length < Icon_Header_Bytes then
         Status := Too_Small;
         return;
      end if;
      if Length > Max_Icon_Bytes then
         Status := Too_Large;
         return;
      end if;

      Units   := Read_U16 (Bytes, Pos);
      Cmd_Cnt := Read_U16 (Bytes, Pos + 2);
      Program.Ink := Read_RGB (Bytes, Pos + 4);
      Icon_Fl := Bytes (Pos + 7);
      Pos := Pos + Icon_Header_Bytes;

      if Units /= Design_Units then
         Program := Empty_Program;
         Status := Bad_Design_Units;
         return;
      end if;
      if Natural (Cmd_Cnt) > Max_Commands then
         Program := Empty_Program;
         Status := Bad_Count;
         return;
      end if;
      if (Icon_Fl and (not Flag_Tintable_Bit)) /= 0 then
         Program := Empty_Program;
         Status := Bad_Flags;
         return;
      end if;
      Program.Tintable := (Icon_Fl and Flag_Tintable_Bit) /= 0;

      for CI in 1 .. Natural (Cmd_Cnt) loop
         pragma Loop_Invariant (Pos >= Start and then Pos <= Slice_End);
         pragma Loop_Invariant (Program.Cmd_Count = CI - 1);
         pragma Loop_Invariant (Program.Seg_Total = Seg_Used);
         pragma Loop_Invariant (Valid_Program (Program));

         if Slice_End - Pos < Cmd_Header_Bytes then
            Program := Empty_Program;
            Status := Truncated;
            return;
         end if;

         declare
            Op_Byte   : constant Unsigned_8  := Bytes (Pos);
            Axis_Byte : constant Unsigned_8  := Bytes (Pos + 1);
            Alpha_B   : constant Unsigned_8  := Bytes (Pos + 2);
            Sil_B     : constant Unsigned_8  := Bytes (Pos + 3);
            Str_B     : constant Unsigned_8  := Bytes (Pos + 4);
            Cnt_B     : constant Unsigned_8  := Bytes (Pos + 5);
            C0_Val    : constant Color       := Read_RGB (Bytes, Pos + 6);
            C1_Val    : constant Color       := Read_RGB (Bytes, Pos + 9);
            Cmd_Flags : constant Unsigned_16 := Read_U16 (Bytes, Pos + 12);
            Cmd       : Command := (others => <>);
            St        : Decode_Status;
         begin
            Pos := Pos + Cmd_Header_Bytes;

            if Cmd_Flags /= 0 then
               Program := Empty_Program;
               Status := Bad_Flags;
               return;
            end if;
            if Natural (Sil_B) > Stroke_Width'Last or else Natural (Str_B) > Stroke_Width'Last then
               Program := Empty_Program;
               Status := Bad_Stroke;
               return;
            end if;

            case Axis_Byte is
               when 0 => Cmd.Axis := Solid;
               when 1 => Cmd.Axis := Vertical;
               when 2 => Cmd.Axis := Horizontal;
               when 3 => Cmd.Axis := Diagonal;
               when others =>
                  Program := Empty_Program;
                  Status := Bad_Axis;
                  return;
            end case;

            Cmd.Alpha      := Alpha_B;
            Cmd.Silhouette := Stroke_Width (Sil_B);
            Cmd.Width      := Stroke_Width (Str_B);
            Cmd.C0         := C0_Val;
            Cmd.C1         := C1_Val;

            case Op_Byte is
               when 0 =>
                  Cmd.Kind := Shape_Polygon;
                  Decode_Poly_Payload (Bytes, Slice_End, Pos, 3, Natural (Cnt_B), Cmd, St);
               when 3 =>
                  Cmd.Kind := Shape_Polyline;
                  Decode_Poly_Payload (Bytes, Slice_End, Pos, 2, Natural (Cnt_B), Cmd, St);
               when 1 =>
                  Cmd.Kind := Shape_RRect;
                  Decode_RRect_Payload (Bytes, Slice_End, Pos, Cnt_B, Cmd, St);
               when 2 =>
                  Cmd.Kind := Shape_Circle;
                  Decode_Circle_Payload (Bytes, Slice_End, Pos, Cnt_B, Cmd, St);
               when 4 =>
                  Cmd.Kind := Shape_Bezier_Fill;
                  Decode_Bezier_Payload (Bytes, Slice_End, Pos, Natural (Cnt_B), Program.Segs, Seg_Used, Cmd, St);
                  Program.Seg_Total := Seg_Used;
               when 5 =>
                  Cmd.Kind := Shape_Bezier_Stroke;
                  Decode_Bezier_Payload (Bytes, Slice_End, Pos, Natural (Cnt_B), Program.Segs, Seg_Used, Cmd, St);
                  Program.Seg_Total := Seg_Used;
               when others =>
                  St := Bad_Op;
            end case;

            if St /= OK then
               Program := Empty_Program;
               Status := St;
               return;
            end if;

            Program.Cmds (CI) := Cmd;
            Program.Cmd_Count := CI;
         end;
      end loop;

      if Pos /= Slice_End then
         Program := Empty_Program;
         Status := Trailing_Bytes;
         return;
      end if;

      Status := OK;
   end Decode_Icon_Slice;

   procedure Encode_Bezier_Payload
     (Program   : Icon_Program;
      Cmd       : Command;
      Max_End   : Natural;
      Out_Bytes : in out Byte_Array;
      Pos       : in out Natural;
      Status    : out Decode_Status)
     with Pre  => Out_Bytes'First = 0
            and then Max_End <= Out_Bytes'Length
            and then Pos <= Max_End
            and then Cmd.Kind in Shape_Bezier_Fill | Shape_Bezier_Stroke
            and then Valid_Command_Bounds (Cmd, Program.Seg_Total),
          Post => Pos >= Pos'Old and then Pos <= Max_End
   is
   begin
      if Max_End - Pos < 4 then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_I16 (Out_Bytes, Pos, Cmd.X);
      Write_I16 (Out_Bytes, Pos + 2, Cmd.Y);
      Pos := Pos + 4;

      for Off in 0 .. Cmd.Seg_Count - 1 loop
         pragma Loop_Invariant (Pos >= Pos'Loop_Entry and then Pos <= Max_End);
         declare
            Seg : constant Path_Segment := Program.Segs (Cmd.Seg_First + Off);
         begin
            case Seg.Kind is
               when Seg_Line_To | Seg_Move_To =>
                  if Max_End - Pos < 5 then
                     Status := Buffer_Too_Small;
                     return;
                  end if;
                  Out_Bytes (Pos) := Seg_Code (Seg.Kind);
                  Write_I16 (Out_Bytes, Pos + 1, Seg.X);
                  Write_I16 (Out_Bytes, Pos + 3, Seg.Y);
                  Pos := Pos + 5;

               when Seg_Quad_To =>
                  if Max_End - Pos < 9 then
                     Status := Buffer_Too_Small;
                     return;
                  end if;
                  Out_Bytes (Pos) := Seg_Code (Seg.Kind);
                  Write_I16 (Out_Bytes, Pos + 1, Seg.CX1);
                  Write_I16 (Out_Bytes, Pos + 3, Seg.CY1);
                  Write_I16 (Out_Bytes, Pos + 5, Seg.X);
                  Write_I16 (Out_Bytes, Pos + 7, Seg.Y);
                  Pos := Pos + 9;

               when Seg_Cubic_To =>
                  if Max_End - Pos < 13 then
                     Status := Buffer_Too_Small;
                     return;
                  end if;
                  Out_Bytes (Pos) := Seg_Code (Seg.Kind);
                  Write_I16 (Out_Bytes, Pos + 1, Seg.CX1);
                  Write_I16 (Out_Bytes, Pos + 3, Seg.CY1);
                  Write_I16 (Out_Bytes, Pos + 5, Seg.CX2);
                  Write_I16 (Out_Bytes, Pos + 7, Seg.CY2);
                  Write_I16 (Out_Bytes, Pos + 9, Seg.X);
                  Write_I16 (Out_Bytes, Pos + 11, Seg.Y);
                  Pos := Pos + 13;

               when Seg_Close =>
                  if Max_End - Pos < 1 then
                     Status := Buffer_Too_Small;
                     return;
                  end if;
                  Out_Bytes (Pos) := Seg_Code (Seg.Kind);
                  Pos := Pos + 1;
            end case;
         end;
      end loop;
      Status := OK;
   end Encode_Bezier_Payload;

   procedure Encode_Icon_Record
     (Program   : Icon_Program;
      Out_Bytes : in out Byte_Array;
      Start_At  : Natural;
      Written   : out Natural;
      Status    : out Decode_Status)
   is
      Pos     : Natural := Start_At;
      Max_End : constant Natural :=
        Start_At + Natural'Min (Out_Bytes'Length - Start_At, Max_Icon_Bytes);
      Icon_Fl : constant Unsigned_8 := (if Program.Tintable then Flag_Tintable_Bit else 0);
      St      : Decode_Status;
   begin
      Written := 0;
      if not Valid_Program (Program) then
         Status := Invalid_Program;
         return;
      end if;
      if Max_End - Pos < Icon_Header_Bytes then
         Status := Buffer_Too_Small;
         return;
      end if;

      Write_U16 (Out_Bytes, Pos, Unsigned_16 (Design_Units));
      Write_U16 (Out_Bytes, Pos + 2, Unsigned_16 (Program.Cmd_Count));
      Write_RGB (Out_Bytes, Pos + 4, Program.Ink);
      Out_Bytes (Pos + 7) := Icon_Fl;
      Pos := Pos + Icon_Header_Bytes;

      for CI in 1 .. Program.Cmd_Count loop
         pragma Loop_Invariant (Pos >= Start_At and then Pos <= Max_End);
         declare
            Cmd   : constant Command := Program.Cmds (CI);
            Cnt_B : Unsigned_8;
         begin
            if Max_End - Pos < Cmd_Header_Bytes then
               Status := Buffer_Too_Small;
               return;
            end if;
            case Cmd.Kind is
               when Shape_Polygon | Shape_Polyline =>
                  Cnt_B := Unsigned_8 (Cmd.Count);
               when Shape_RRect | Shape_Circle =>
                  Cnt_B := 0;
               when Shape_Bezier_Fill | Shape_Bezier_Stroke =>
                  Cnt_B := Unsigned_8 (Cmd.Seg_Count);
            end case;

            Out_Bytes (Pos)     := Op_Code (Cmd.Kind);
            Out_Bytes (Pos + 1) := Axis_Code (Cmd.Axis);
            Out_Bytes (Pos + 2) := Cmd.Alpha;
            Out_Bytes (Pos + 3) := Unsigned_8 (Cmd.Silhouette);
            Out_Bytes (Pos + 4) := Unsigned_8 (Cmd.Width);
            Out_Bytes (Pos + 5) := Cnt_B;
            Write_RGB (Out_Bytes, Pos + 6, Cmd.C0);
            Write_RGB (Out_Bytes, Pos + 9, Cmd.C1);
            Write_U16 (Out_Bytes, Pos + 12, 0);
            Pos := Pos + Cmd_Header_Bytes;

            case Cmd.Kind is
               when Shape_Polygon | Shape_Polyline =>
                  if Max_End - Pos < Cmd.Count * 4 then
                     Status := Buffer_Too_Small;
                     return;
                  end if;
                  for VI in 1 .. Cmd.Count loop
                     pragma Loop_Invariant (Pos >= Start_At and then Pos <= Max_End);
                     pragma Loop_Invariant (Max_End - Pos >= (Cmd.Count - VI + 1) * 4);
                     Write_I16 (Out_Bytes, Pos, Cmd.Verts (VI).X);
                     Write_I16 (Out_Bytes, Pos + 2, Cmd.Verts (VI).Y);
                     Pos := Pos + 4;
                  end loop;

               when Shape_RRect =>
                  if Max_End - Pos < 10 then
                     Status := Buffer_Too_Small;
                     return;
                  end if;
                  Write_I16 (Out_Bytes, Pos, Cmd.X);
                  Write_I16 (Out_Bytes, Pos + 2, Cmd.Y);
                  Write_I16 (Out_Bytes, Pos + 4, Cmd.W);
                  Write_I16 (Out_Bytes, Pos + 6, Cmd.H);
                  Write_U16 (Out_Bytes, Pos + 8, Unsigned_16 (Cmd.Radius));
                  Pos := Pos + 10;

               when Shape_Circle =>
                  if Max_End - Pos < 6 then
                     Status := Buffer_Too_Small;
                     return;
                  end if;
                  Write_I16 (Out_Bytes, Pos, Cmd.X);
                  Write_I16 (Out_Bytes, Pos + 2, Cmd.Y);
                  Write_U16 (Out_Bytes, Pos + 4, Unsigned_16 (Cmd.Radius));
                  Pos := Pos + 6;

               when Shape_Bezier_Fill | Shape_Bezier_Stroke =>
                  Encode_Bezier_Payload (Program, Cmd, Max_End, Out_Bytes, Pos, St);
                  if St /= OK then
                     Status := St;
                     return;
                  end if;
            end case;
         end;
      end loop;

      Written := Pos - Start_At;
      Status := OK;
   end Encode_Icon_Record;

   procedure Encode_Icon
     (Program   : Icon_Program;
      Out_Bytes : out Byte_Array;
      Written   : out Natural;
      Status    : out Decode_Status)
   is
      Rec_Written : Natural;
   begin
      Out_Bytes := [others => 0];
      Written := 0;
      if Out_Bytes'Length < File_Header_Bytes then
         Status := Buffer_Too_Small;
         return;
      end if;
      Out_Bytes (0) := Magic_0;
      Out_Bytes (1) := Magic_1;
      Out_Bytes (2) := Magic_2;
      Out_Bytes (3) := Magic_3;
      Out_Bytes (4) := Format_Version;
      Out_Bytes (5) := Kind_Single_Icon;
      Write_U16 (Out_Bytes, 6, 0);
      Write_U16 (Out_Bytes, 8, 1);
      Write_U16 (Out_Bytes, 10, 0);

      Encode_Icon_Record (Program, Out_Bytes, File_Header_Bytes, Rec_Written, Status);
      if Status = OK then
         Written := File_Header_Bytes + Rec_Written;
      else
         Written := 0;
      end if;
   end Encode_Icon;

   procedure Decode_Icon
     (Bytes   : Byte_Array;
      Program : out Icon_Program;
      Status  : out Decode_Status)
   is
      Flags : Unsigned_16;
      Count : Unsigned_16;
      Res   : Unsigned_16;
   begin
      Program := Empty_Program;
      if Bytes'Length < File_Header_Bytes then
         Status := Too_Small;
         return;
      end if;
      if Bytes (0) /= Magic_0 or else Bytes (1) /= Magic_1
        or else Bytes (2) /= Magic_2 or else Bytes (3) /= Magic_3
      then
         Status := Bad_Magic;
         return;
      end if;
      if Bytes (4) /= Format_Version then
         Status := Unsupported_Version;
         return;
      end if;
      if Bytes (5) /= Kind_Single_Icon then
         Status := Bad_Kind;
         return;
      end if;
      Flags := Read_U16 (Bytes, 6);
      Count := Read_U16 (Bytes, 8);
      Res   := Read_U16 (Bytes, 10);
      if Flags /= 0 or else Res /= 0 then
         Status := Bad_Flags;
         return;
      end if;
      if Count /= 1 then
         Status := Bad_Count;
         return;
      end if;

      Decode_Icon_Slice
        (Bytes   => Bytes,
         Start   => File_Header_Bytes,
         Length  => Bytes'Length - File_Header_Bytes,
         Program => Program,
         Status  => Status);
   end Decode_Icon;

   --  Compare two raw 32-byte NUL-padded names in Bytes at Pos_A and Pos_B.
   --  Returns -1 if A < B, 0 if A = B, +1 if A > B.
   function Compare_Raw_Names
     (Bytes : Byte_Array; Pos_A, Pos_B : Natural) return Integer
     with Pre => Bytes'First = 0
            and then Bytes'Length >= Pack_Name_Max
            and then Pos_A <= Bytes'Length - Pack_Name_Max
            and then Pos_B <= Bytes'Length - Pack_Name_Max
   is
   begin
      for I in 0 .. Pack_Name_Max - 1 loop
         if Bytes (Pos_A + I) < Bytes (Pos_B + I) then
            return -1;
         elsif Bytes (Pos_A + I) > Bytes (Pos_B + I) then
            return 1;
         end if;
      end loop;
      return 0;
   end Compare_Raw_Names;

   --  Compare a raw 32-byte NUL-padded directory name at Pos against an Ada String.
   function Compare_Entry_To_String
     (Bytes : Byte_Array; Pos : Natural; Name : String) return Integer
     with Pre => Bytes'First = 0
            and then Bytes'Length >= Pack_Name_Max
            and then Pos <= Bytes'Length - Pack_Name_Max
   is
      EB, NB : Unsigned_8;
   begin
      for I in 0 .. Pack_Name_Max - 1 loop
         EB := Bytes (Pos + I);
         if I < Name'Length then
            NB := Character'Pos (Name (Name'First + I));
         else
            NB := 0;
         end if;
         if EB < NB then
            return -1;
         elsif EB > NB then
            return 1;
         end if;
      end loop;
      if Name'Length > Pack_Name_Max then
         return -1;
      end if;
      return 0;
   end Compare_Entry_To_String;

   function Valid_Raw_Name (Bytes : Byte_Array; Pos : Natural) return Boolean
     with Pre => Bytes'First = 0
            and then Bytes'Length >= Pack_Name_Max
            and then Pos <= Bytes'Length - Pack_Name_Max
   is
      Saw_Nul : Boolean := False;
      Len     : Natural := 0;
      B       : Unsigned_8;
   begin
      for I in 0 .. Pack_Name_Max - 1 loop
         pragma Loop_Invariant (Len <= I);
         B := Bytes (Pos + I);
         if B = 0 then
            Saw_Nul := True;
         elsif Saw_Nul then
            return False;
         else
            if B > 127 or else not Valid_Pack_Name_Char (Character'Val (B)) then
               return False;
            end if;
            Len := Len + 1;
         end if;
      end loop;
      return Len > 0;
   end Valid_Raw_Name;

   procedure Inspect_Pack
     (Bytes  : Byte_Array;
      Pack   : out Pack_View;
      Status : out Decode_Status)
   is
      Flags      : Unsigned_16;
      Count_U16  : Unsigned_16;
      Res        : Unsigned_16;
      Count      : Pack_Icon_Count;
      Data_Start : Natural;
      Expected   : Natural;
   begin
      Pack := Empty_Pack;
      if Bytes'Length < File_Header_Bytes then
         Status := Too_Small;
         return;
      end if;
      if Bytes (0) /= Magic_0 or else Bytes (1) /= Magic_1
        or else Bytes (2) /= Magic_2 or else Bytes (3) /= Magic_3
      then
         Status := Bad_Magic;
         return;
      end if;
      if Bytes (4) /= Format_Version then
         Status := Unsupported_Version;
         return;
      end if;
      if Bytes (5) /= Kind_Icon_Pack then
         Status := Bad_Kind;
         return;
      end if;
      Flags     := Read_U16 (Bytes, 6);
      Count_U16 := Read_U16 (Bytes, 8);
      Res       := Read_U16 (Bytes, 10);
      if Flags /= 0 or else Res /= 0 then
         Status := Bad_Flags;
         return;
      end if;
      if Count_U16 = 0 then
         Status := Bad_Count;
         return;
      end if;

      Count := Pack_Icon_Count (Count_U16);
      Data_Start := File_Header_Bytes + Count * Pack_Entry_Bytes;
      if Bytes'Length < Data_Start then
         Status := Truncated;
         return;
      end if;

      Expected := Data_Start;
      for I in 1 .. Count loop
         pragma Loop_Invariant (Expected >= Data_Start and then Expected <= Bytes'Length);
         declare
            EPos   : constant Natural     := File_Header_Bytes + (I - 1) * Pack_Entry_Bytes;
            CP     : constant Unsigned_32 := Read_U32 (Bytes, EPos + 32);
            Off_U  : constant Unsigned_32 := Read_U32 (Bytes, EPos + 36);
            Len_U  : constant Unsigned_32 := Read_U32 (Bytes, EPos + 40);
            EFlags : constant Unsigned_32 := Read_U32 (Bytes, EPos + 44);
         begin
            if not Valid_Raw_Name (Bytes, EPos) then
               Status := Bad_Pack_Name;
               return;
            end if;
            if I > 1 then
               declare
                  Prev_Pos : constant Natural := File_Header_Bytes + (I - 2) * Pack_Entry_Bytes;
               begin
                  if Compare_Raw_Names (Bytes, Prev_Pos, EPos) >= 0 then
                     Status := Unsorted_Pack_Names;
                     return;
                  end if;
               end;
            end if;
            if not Valid_Unicode_Scalar (CP) then
               Status := Bad_Codepoint;
               return;
            end if;
            if (EFlags and (not Unsigned_32 (Flag_Tintable_Bit))) /= 0 then
               Status := Bad_Flags;
               return;
            end if;
            if Off_U /= Unsigned_32 (Expected) then
               Status := Bad_Pack_Layout;
               return;
            end if;
            if Len_U < Unsigned_32 (Icon_Header_Bytes)
              or else Len_U > Unsigned_32 (Max_Icon_Bytes)
            then
               Status := Bad_Pack_Layout;
               return;
            end if;
            declare
               Len_N : constant Natural := Natural (Len_U);
            begin
               if Len_N > Bytes'Length - Expected then
                  Status := Bad_Pack_Layout;
                  return;
               end if;
               Expected := Expected + Len_N;
            end;
         end;
      end loop;

      if Expected /= Bytes'Length then
         Status := Trailing_Bytes;
         return;
      end if;

      Pack :=
        (Valid       => True,
         Icon_Count  => Count,
         Data_Start  => Data_Start,
         Total_Bytes => Bytes'Length);
      Status := OK;
   end Inspect_Pack;

   procedure Read_Pack_Entry
     (Bytes : Byte_Array;
      Pack  : Pack_View;
      Index : Pack_Icon_Index;
      Info  : out Pack_Entry_Info)
   is
      EPos   : constant Natural     := File_Header_Bytes + (Index - 1) * Pack_Entry_Bytes;
      Off_U  : constant Unsigned_32 := Read_U32 (Bytes, EPos + 36);
      Len_U  : constant Unsigned_32 := Read_U32 (Bytes, EPos + 40);
      EFlags : constant Unsigned_32 := Read_U32 (Bytes, EPos + 44);
      NLen   : Pack_Name_Length := 0;
   begin
      Info := (others => <>);
      for I in 0 .. Pack_Name_Max - 1 loop
         pragma Loop_Invariant (NLen <= I);
         exit when Bytes (EPos + I) = 0;
         NLen := NLen + 1;
         Info.Name (NLen) := Character'Val (Bytes (EPos + I));
      end loop;
      Info.Name_Len  := NLen;
      Info.Codepoint := Read_U32 (Bytes, EPos + 32);
      Info.Offset    := (if Off_U <= Unsigned_32 (Pack.Total_Bytes) then Natural (Off_U) else 0);
      Info.Length    := (if Len_U <= Unsigned_32 (Max_Icon_Bytes) then Natural (Len_U) else 0);
      Info.Tintable  := (EFlags and Unsigned_32 (Flag_Tintable_Bit)) /= 0;
   end Read_Pack_Entry;

   procedure Find_Pack_Icon_By_Name
     (Bytes : Byte_Array;
      Pack  : Pack_View;
      Name  : String;
      Found : out Boolean;
      Index : out Pack_Icon_Count)
   is
      Lo  : Pack_Icon_Index := 1;
      Hi  : Pack_Icon_Index := Pack.Icon_Count;
      Mid : Pack_Icon_Index;
      Cmp : Integer;
   begin
      Found := False;
      Index := 0;
      if Name'Length = 0 or else Name'Length > Pack_Name_Max then
         return;
      end if;

      while Lo <= Hi loop
         pragma Loop_Variant (Decreases => Hi - Lo);
         pragma Loop_Invariant (Lo >= 1 and then Hi <= Pack.Icon_Count);
         Mid := Lo + (Hi - Lo) / 2;
         Cmp := Compare_Entry_To_String
           (Bytes, File_Header_Bytes + (Mid - 1) * Pack_Entry_Bytes, Name);
         if Cmp = 0 then
            Found := True;
            Index := Mid;
            return;
         elsif Cmp < 0 then
            exit when Mid = Hi;
            Lo := Mid + 1;
         else
            exit when Mid = Lo;
            Hi := Mid - 1;
         end if;
      end loop;
   end Find_Pack_Icon_By_Name;

   procedure Find_Pack_Icon_By_Codepoint
     (Bytes     : Byte_Array;
      Pack      : Pack_View;
      Codepoint : Unsigned_32;
      Found     : out Boolean;
      Index     : out Pack_Icon_Count)
   is
   begin
      Found := False;
      Index := 0;
      if Codepoint = 0 then
         return;
      end if;
      for I in 1 .. Pack.Icon_Count loop
         declare
            EPos : constant Natural := File_Header_Bytes + (I - 1) * Pack_Entry_Bytes;
         begin
            if Read_U32 (Bytes, EPos + 32) = Codepoint then
               Found := True;
               Index := I;
               return;
            end if;
         end;
      end loop;
   end Find_Pack_Icon_By_Codepoint;

   procedure Decode_Pack_Icon
     (Bytes   : Byte_Array;
      Pack    : Pack_View;
      Index   : Pack_Icon_Index;
      Program : out Icon_Program;
      Status  : out Decode_Status)
   is
      EPos  : constant Natural     := File_Header_Bytes + (Index - 1) * Pack_Entry_Bytes;
      Off_U : constant Unsigned_32 := Read_U32 (Bytes, EPos + 36);
      Len_U : constant Unsigned_32 := Read_U32 (Bytes, EPos + 40);
   begin
      Program := Empty_Program;
      if Off_U < Unsigned_32 (Pack.Data_Start)
        or else Off_U > Unsigned_32 (Bytes'Length)
        or else Len_U > Unsigned_32 (Max_Icon_Bytes)
      then
         Status := Bad_Pack_Layout;
         return;
      end if;
      declare
         Off_N : constant Natural := Natural (Off_U);
         Len_N : constant Natural := Natural (Len_U);
      begin
         if Len_N > Bytes'Length - Off_N then
            Status := Bad_Pack_Layout;
            return;
         end if;

         Decode_Icon_Slice
           (Bytes   => Bytes,
            Start   => Off_N,
            Length  => Len_N,
            Program => Program,
            Status  => Status);
      end;
   end Decode_Pack_Icon;

   procedure Write_Pack_Header
     (Out_Bytes  : in out Byte_Array;
      Icon_Count : Pack_Icon_Index;
      Status     : out Decode_Status)
   is
   begin
      if Out_Bytes'Length < File_Header_Bytes then
         Status := Buffer_Too_Small;
         return;
      end if;
      Out_Bytes (0) := Magic_0;
      Out_Bytes (1) := Magic_1;
      Out_Bytes (2) := Magic_2;
      Out_Bytes (3) := Magic_3;
      Out_Bytes (4) := Format_Version;
      Out_Bytes (5) := Kind_Icon_Pack;
      Write_U16 (Out_Bytes, 6, 0);
      Write_U16 (Out_Bytes, 8, Unsigned_16 (Icon_Count));
      Write_U16 (Out_Bytes, 10, 0);
      Status := OK;
   end Write_Pack_Header;

   procedure Write_Pack_Entry
     (Out_Bytes : in out Byte_Array;
      Index     : Pack_Icon_Index;
      Name      : String;
      Codepoint : Unsigned_32;
      Offset    : Natural;
      Length    : Natural;
      Tintable  : Boolean;
      Status    : out Decode_Status)
   is
      EPos : constant Natural := File_Header_Bytes + (Index - 1) * Pack_Entry_Bytes;
   begin
      if Name'Length = 0 or else Name'Length > Pack_Name_Max then
         Status := Bad_Pack_Name;
         return;
      end if;
      for I in Name'Range loop
         if not Valid_Pack_Name_Char (Name (I)) then
            Status := Bad_Pack_Name;
            return;
         end if;
      end loop;
      if not Valid_Unicode_Scalar (Codepoint) then
         Status := Bad_Codepoint;
         return;
      end if;
      if Out_Bytes'Length < Pack_Entry_Bytes or else EPos > Out_Bytes'Length - Pack_Entry_Bytes then
         Status := Buffer_Too_Small;
         return;
      end if;
      if Length < Icon_Header_Bytes or else Length > Max_Icon_Bytes
        or else Offset > Max_Pack_Bytes or else Length > Max_Pack_Bytes - Offset
      then
         Status := Bad_Pack_Layout;
         return;
      end if;

      for I in 0 .. Pack_Name_Max - 1 loop
         if I < Name'Length then
            Out_Bytes (EPos + I) := Character'Pos (Name (Name'First + I));
         else
            Out_Bytes (EPos + I) := 0;
         end if;
      end loop;
      Write_U32 (Out_Bytes, EPos + 32, Codepoint);
      Write_U32 (Out_Bytes, EPos + 36, Unsigned_32 (Offset));
      Write_U32 (Out_Bytes, EPos + 40, Unsigned_32 (Length));
      Write_U32 (Out_Bytes, EPos + 44, (if Tintable then Unsigned_32 (Flag_Tintable_Bit) else 0));
      Status := OK;
   end Write_Pack_Entry;
end CuBit.CVIF.Codec;
