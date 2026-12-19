pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.CVIF; use CuBit.CVIF;
with CuBit.CVIF.Codec; use CuBit.CVIF.Codec;

procedure CVIF_Tests is
   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   function Make_Rich_Icon return Icon_Program is
      P : Icon_Program := Empty_Program;
      C : Command;
   begin
      P.Ink := 16#18222C#;
      P.Tintable := False;

      --  1. Polygon
      C := (others => <>);
      C.Kind := Shape_Polygon;
      C.Count := 4;
      C.Verts (1) := (64, 64);
      C.Verts (2) := (320, 64);
      C.Verts (3) := (320, 320);
      C.Verts (4) := (64, 320);
      C.C0 := 16#7CE2EF#;
      C.C1 := 16#18687A#;
      C.Axis := Vertical;
      C.Silhouette := 16;
      P.Cmds (1) := C;

      --  2. RRect
      C := (others => <>);
      C.Kind := Shape_RRect;
      C.X := 80; C.Y := 80; C.W := 224; C.H := 224; C.Radius := 32;
      C.C0 := 16#C6B0FF#;
      C.C1 := 16#5638B5#;
      C.Axis := Diagonal;
      C.Alpha := 220;
      P.Cmds (2) := C;

      --  3. Circle
      C := (others => <>);
      C.Kind := Shape_Circle;
      C.X := 192; C.Y := 192; C.Radius := 48;
      C.C0 := 16#FFE294#;
      C.C1 := 16#E2A236#;
      C.Axis := Horizontal;
      P.Cmds (3) := C;

      --  4. Polyline
      C := (others => <>);
      C.Kind := Shape_Polyline;
      C.Count := 3;
      C.Verts (1) := (48, 336);
      C.Verts (2) := (192, 288);
      C.Verts (3) := (336, 336);
      C.Width := 16;
      C.C0 := 16#FFFFFF#;
      C.C1 := 16#FFFFFF#;
      C.Axis := Solid;
      P.Cmds (4) := C;

      --  5. Bezier_Fill (outer cubic arch + inner square cutout hole)
      C := (others => <>);
      C.Kind := Shape_Bezier_Fill;
      C.X := 64; C.Y := 192;
      C.C0 := 16#7EE3AF#;
      C.C1 := 16#1D734B#;
      C.Axis := Vertical;
      C.Silhouette := 12;
      C.Seg_First := 1;
      C.Seg_Count := 9;
      P.Segs (1) := (Kind => Seg_Cubic_To, CX1 => 64, CY1 => 64, CX2 => 320, CY2 => 64, X => 320, Y => 192);
      P.Segs (2) := (Kind => Seg_Cubic_To, CX1 => 320, CY1 => 320, CX2 => 64, CY2 => 320, X => 64, Y => 192);
      P.Segs (3) := (Kind => Seg_Close, others => <>);
      P.Segs (4) := (Kind => Seg_Move_To, X => 144, Y => 144, others => <>);
      P.Segs (5) := (Kind => Seg_Line_To, X => 240, Y => 144, others => <>);
      P.Segs (6) := (Kind => Seg_Line_To, X => 240, Y => 240, others => <>);
      P.Segs (7) := (Kind => Seg_Line_To, X => 144, Y => 240, others => <>);
      P.Segs (8) := (Kind => Seg_Line_To, X => 144, Y => 144, others => <>);
      P.Segs (9) := (Kind => Seg_Close, others => <>);
      P.Cmds (5) := C;

      --  6. Bezier_Stroke (quadratic wave)
      C := (others => <>);
      C.Kind := Shape_Bezier_Stroke;
      C.X := 48; C.Y := 192;
      C.Width := 16;
      C.C0 := 16#FF9B8F#;
      C.C1 := 16#FF9B8F#;
      C.Axis := Solid;
      C.Seg_First := 10;
      C.Seg_Count := 2;
      P.Segs (10) := (Kind => Seg_Quad_To, CX1 => 120, CY1 => 96, X => 192, Y => 192, others => <>);
      P.Segs (11) := (Kind => Seg_Quad_To, CX1 => 264, CY1 => 288, X => 336, Y => 192, others => <>);
      P.Cmds (6) := C;

      P.Cmd_Count := 6;
      P.Seg_Total := 11;
      return P;
   end Make_Rich_Icon;

   procedure Test_Round_Trip is
      Orig    : constant Icon_Program := Make_Rich_Icon;
      Buf     : Byte_Array (0 .. Max_Icon_Bytes - 1);
      Written : Natural;
      St      : Decode_Status;
      Dec     : Icon_Program;
      P1, P2  : Pixel_Grid (0 .. 31, 0 .. 31);
   begin
      Encode_Icon (Orig, Buf, Written, St);
      Check (St = OK and then Written > File_Header_Bytes, "encode rich icon succeeds");

      Decode_Icon (Buf (0 .. Written - 1), Dec, St);
      Check (St = OK, "decode rich icon succeeds");
      Check (Dec.Cmd_Count = Orig.Cmd_Count, "cmd count matches");
      Check (Dec.Seg_Total = Orig.Seg_Total, "seg total matches");
      Check (Dec.Ink = Orig.Ink and then Dec.Tintable = Orig.Tintable, "icon header matches");
      for I in 1 .. Orig.Cmd_Count loop
         Check (Dec.Cmds (I) = Orig.Cmds (I), "cmd " & I'Image & " exact round-trip");
      end loop;
      for I in 1 .. Orig.Seg_Total loop
         Check (Dec.Segs (I) = Orig.Segs (I), "seg " & I'Image & " exact round-trip");
      end loop;

      Rasterize_Grid (Orig, 32, P1);
      Rasterize_Grid (Dec, 32, P2);
      Check (P1 = P2, "rasterized output identical after binary round-trip");
   end Test_Round_Trip;

   procedure Test_Bezier_Donut_And_Tint is
      P   : Icon_Program := Empty_Program;
      C   : Command := (others => <>);
      Pix : Pixel_Grid (0 .. 47, 0 .. 47);
      Tnt : Pixel_Grid (0 .. 47, 0 .. 47);
   begin
      P.Tintable := True;
      P.Ink := 16#102030#;
      C.Kind := Shape_Bezier_Fill;
      C.X := 64; C.Y := 192;
      C.C0 := 16#00FF00#;
      C.C1 := 16#00FF00#;
      C.Axis := Solid;
      C.Silhouette := 0;
      C.Seg_First := 1;
      C.Seg_Count := 9;
      --  Outer circle-like cubic contour (radius ~16 u around (24,24) = (192,192))
      P.Segs (1) := (Kind => Seg_Cubic_To, CX1 => 64, CY1 => 112, CX2 => 112, CY2 => 64, X => 192, Y => 64);
      P.Segs (2) := (Kind => Seg_Cubic_To, CX1 => 272, CY1 => 64, CX2 => 320, CY2 => 112, X => 320, Y => 192);
      P.Segs (3) := (Kind => Seg_Cubic_To, CX1 => 320, CY1 => 272, CX2 => 272, CY2 => 320, X => 192, Y => 320);
      P.Segs (4) := (Kind => Seg_Cubic_To, CX1 => 112, CY1 => 320, CX2 => 64, CY2 => 272, X => 64, Y => 192);
      --  Inner square hole around center (152..232 = px 19..29)
      P.Segs (5) := (Kind => Seg_Move_To, X => 152, Y => 152, others => <>);
      P.Segs (6) := (Kind => Seg_Line_To, X => 232, Y => 152, others => <>);
      P.Segs (7) := (Kind => Seg_Line_To, X => 232, Y => 232, others => <>);
      P.Segs (8) := (Kind => Seg_Line_To, X => 152, Y => 232, others => <>);
      P.Segs (9) := (Kind => Seg_Close, others => <>);
      P.Cmds (1) := C;
      P.Cmd_Count := 1;
      P.Seg_Total := 9;

      Rasterize_Grid (P, 48, Pix, Use_Tint => False);
      --  Center (24, 24) must be transparent (inside hole)
      Check (Pix (24, 24) = 0, "bezier donut center hole is transparent");
      --  Ring at (24, 12) must be opaque green
      Check (Pix (12, 24) = 16#FF00FF00#, "bezier donut ring is solid green");
      --  Outside corner (2, 2) must be transparent
      Check (Pix (2, 2) = 0, "bezier donut outside is transparent");

      --  Tintable override replaces fill color with requested tint
      Rasterize_Grid (P, 48, Tnt, Use_Tint => True, Tint => 16#AABBCC#);
      Check (Tnt (12, 24) = 16#FFAABBCC#, "tintable monochrome icon adopts theme tint");
      Check (Tnt (24, 24) = 0, "tinted donut keeps transparent hole");
   end Test_Bezier_Donut_And_Tint;

   procedure Test_Large_Pack_1024 is
      Count     : constant := 1_024;
      type Byte_Buf_Access is access Byte_Array;
      Buf       : constant Byte_Buf_Access := new Byte_Array'(0 .. 250_000 - 1 => 0);
      Data_Pos  : Natural := File_Header_Bytes + Count * Pack_Entry_Bytes;
      St        : Decode_Status;
      Pack      : Pack_View;
      Found     : Boolean;
      Idx       : Pack_Icon_Count;
      Info      : Pack_Entry_Info;
      Dec       : Icon_Program;

      function Pad4 (N : Natural) return String is
         S : String (1 .. 4) := "0000";
         V : Natural := N;
      begin
         for I in reverse 1 .. 4 loop
            S (I) := Character'Val (Character'Pos ('0') + (V mod 10));
            V := V / 10;
         end loop;
         return S;
      end Pad4;
   begin
      Write_Pack_Header (Buf.all, Count, St);
      Check (St = OK, "write 1024-icon pack header");

      for I in 1 .. Count loop
         declare
            P   : Icon_Program := Empty_Program;
            C   : Command := (others => <>);
            W   : Natural;
            Nm  : constant String := "sym-" & Pad4 (I);
            CP  : constant Unsigned_32 := 16#E000# + Unsigned_32 (I - 1);
         begin
            P.Tintable := (I mod 2 = 0);
            C.Kind := Shape_Circle;
            C.X := 192;
            C.Y := 192;
            C.Radius := Radius_Value (16 + (I mod 128));
            C.C0 := 16#2693A8#;
            C.C1 := 16#2693A8#;
            P.Cmds (1) := C;
            P.Cmd_Count := 1;

            Encode_Icon_Record (P, Buf.all, Data_Pos, W, St);
            if St /= OK then
               Check (False, "encode pack icon " & I'Image);
               return;
            end if;
            Write_Pack_Entry (Buf.all, I, Nm, CP, Data_Pos, W, P.Tintable, St);
            if St /= OK then
               Check (False, "write pack entry " & I'Image);
               return;
            end if;
            Data_Pos := Data_Pos + W;
         end;
      end loop;

      Inspect_Pack (Buf (0 .. Data_Pos - 1), Pack, St);
      Check (St = OK and then Pack.Valid and then Pack.Icon_Count = Count,
             "inspect 1024-icon pack succeeds");

      --  O(log N) lookup by name: first, middle, last, missing
      Find_Pack_Icon_By_Name (Buf (0 .. Data_Pos - 1), Pack, "sym-0001", Found, Idx);
      Check (Found and then Idx = 1, "find first symbol by name");
      Find_Pack_Icon_By_Name (Buf (0 .. Data_Pos - 1), Pack, "sym-0512", Found, Idx);
      Check (Found and then Idx = 512, "find middle symbol by name");
      Find_Pack_Icon_By_Name (Buf (0 .. Data_Pos - 1), Pack, "sym-1024", Found, Idx);
      Check (Found and then Idx = 1024, "find last symbol by name");
      Find_Pack_Icon_By_Name (Buf (0 .. Data_Pos - 1), Pack, "sym-9999", Found, Idx);
      Check (not Found and then Idx = 0, "missing symbol returns not found");

      --  Lookup by Unicode PUA codepoint
      Find_Pack_Icon_By_Codepoint (Buf (0 .. Data_Pos - 1), Pack, 16#E000# + 777, Found, Idx);
      Check (Found and then Idx = 778, "find symbol by codepoint");

      --  Read metadata and decode single icon without copying directory
      Read_Pack_Entry (Buf (0 .. Data_Pos - 1), Pack, 778, Info);
      Check (Info.Name (1 .. Info.Name_Len) = "sym-0778" and then Info.Tintable,
             "pack entry metadata matches");
      Decode_Pack_Icon (Buf (0 .. Data_Pos - 1), Pack, 778, Dec, St);
      Check (St = OK and then Dec.Cmd_Count = 1
             and then Dec.Cmds (1).Radius = Radius_Value (16 + (778 mod 128)),
             "decode single icon from 1024-icon pack");
   end Test_Large_Pack_1024;

   procedure Test_Adversarial_Fuzz is
      Orig    : constant Icon_Program := Make_Rich_Icon;
      Buf     : Byte_Array (0 .. Max_Icon_Bytes - 1);
      Written : Natural;
      St      : Decode_Status;
      Dec     : Icon_Program;
      Pack    : Pack_View;
   begin
      Encode_Icon (Orig, Buf, Written, St);
      Check (St = OK, "fuzz baseline encodes");

      --  1. Every truncation length 0 .. Written - 1 must fail closed
      declare
         All_Rejected : Boolean := True;
      begin
         for L in 0 .. Written - 1 loop
            Decode_Icon (Buf (0 .. L - 1), Dec, St);
            if St = OK or else Dec.Cmd_Count /= 0 then
               All_Rejected := False;
               exit;
            end if;
         end loop;
         Check (All_Rejected, "all " & Written'Image & " truncation prefixes fail closed");
      end;

      --  2. Trailing byte rejected
      Buf (Written) := 16#AA#;
      Decode_Icon (Buf (0 .. Written), Dec, St);
      Check (St = Trailing_Bytes, "trailing byte rejected");

      --  3. Bad magic / version / kind / flags / count
      declare
         Mut : Byte_Array := Buf (0 .. Written - 1);
      begin
         Mut (0) := 16#00#;
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Magic, "bad magic rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (4) := 2;
         Decode_Icon (Mut, Dec, St);
         Check (St = Unsupported_Version, "unsupported version rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (5) := 1;
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Kind, "pack kind rejected by single-icon decoder");

         Mut := Buf (0 .. Written - 1);
         Mut (6) := 1;
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Flags, "non-zero header flags rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (8) := 2;
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Count, "icon count != 1 rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (12) := 64; --  bad design units != 48
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Design_Units, "bad design units rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (19) := 16#FE#; --  reserved icon flag bits
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Flags, "reserved icon flag bits rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (20) := 99; --  unknown command op
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Op, "unknown op rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (21) := 9; --  invalid gradient axis
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Axis, "invalid axis rejected");

         Mut := Buf (0 .. Written - 1);
         Mut (23) := 200; --  silhouette > 128
         Decode_Icon (Mut, Dec, St);
         Check (St = Bad_Stroke, "excessive silhouette rejected");
      end;

      --  4. Pack adversarial attacks: unsorted names, overlapping offsets, bad codepoint
      declare
         PB : Byte_Array (0 .. 1_023) := [others => 0];
         Rec_W1, Rec_W2 : Natural;
         P1 : Icon_Program := Empty_Program;
         Off1 : constant Natural := File_Header_Bytes + 2 * Pack_Entry_Bytes;
         Off2 : Natural;
      begin
         P1.Cmd_Count := 1;
         P1.Cmds (1) := (Kind => Shape_Circle, X => 192, Y => 192, Radius => 64, others => <>);

         Write_Pack_Header (PB, 2, St);
         Encode_Icon_Record (P1, PB, Off1, Rec_W1, St);
         Off2 := Off1 + Rec_W1;
         Encode_Icon_Record (P1, PB, Off2, Rec_W2, St);
         Write_Pack_Entry (PB, 1, "zeta", 0, Off1, Rec_W1, False, St);
         Write_Pack_Entry (PB, 2, "alpha", 0, Off2, Rec_W2, False, St);
         Inspect_Pack (PB (0 .. Off2 + Rec_W2 - 1), Pack, St);
         Check (St = Unsorted_Pack_Names and then not Pack.Valid, "unsorted pack rejected");

         --  Duplicate names rejected
         Write_Pack_Entry (PB, 1, "alpha", 0, Off1, Rec_W1, False, St);
         Write_Pack_Entry (PB, 2, "alpha", 0, Off2, Rec_W2, False, St);
         Inspect_Pack (PB (0 .. Off2 + Rec_W2 - 1), Pack, St);
         Check (St = Unsorted_Pack_Names, "duplicate pack names rejected");

         --  Overlapping offsets (entry 2 points back to entry 1 -> zip-bomb style)
         Write_Pack_Entry (PB, 1, "alpha", 0, Off1, Rec_W1, False, St);
         Write_Pack_Entry (PB, 2, "beta", 0, Off1, Rec_W1, False, St);
         Inspect_Pack (PB (0 .. Off2 + Rec_W2 - 1), Pack, St);
         Check (St = Bad_Pack_Layout, "overlapping pack offsets rejected");

         --  Valid sorted pack succeeds, then trailing byte fails
         Write_Pack_Entry (PB, 1, "alpha", 0, Off1, Rec_W1, False, St);
         Write_Pack_Entry (PB, 2, "beta", 0, Off2, Rec_W2, False, St);
         Inspect_Pack (PB (0 .. Off2 + Rec_W2 - 1), Pack, St);
         Check (St = OK and then Pack.Valid, "valid 2-icon pack accepted");

         Inspect_Pack (PB (0 .. Off2 + Rec_W2), Pack, St);
         Check (St = Trailing_Bytes, "trailing byte after pack rejected");

         --  Surrogate Unicode codepoint rejected by writer & inspector
         Write_Pack_Entry (PB, 1, "alpha", 16#D800#, Off1, Rec_W1, False, St);
         Check (St = Bad_Codepoint, "surrogate codepoint rejected");
      end;
   end Test_Adversarial_Fuzz;

begin
   Test_Round_Trip;
   Test_Bezier_Donut_And_Tint;
   Test_Large_Pack_1024;
   Test_Adversarial_Fuzz;

   Put_Line ("CVIF tests:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end CVIF_Tests;
