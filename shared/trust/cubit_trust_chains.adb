------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit_Trust_Chains with SPARK_Mode => On is

   function Make_Text (S : String) return Bounded_Text is
      R : Bounded_Text := Empty_Text;
      N : constant Text_Length :=
        (if S'Length > Max_Text then Max_Text else S'Length);
   begin
      R.Length := N;
      for I in 1 .. N loop
         R.Data (I) := S (S'First + (I - 1));
      end loop;
      return R;
   end Make_Text;

   procedure Append_Link
     (Chain : in out Trust_Chain;
      Link  : Trust_Link;
      OK    : out Boolean)
   is
   begin
      if Chain.Count = Max_Links then
         OK := False;
         return;
      end if;
      Chain.Count := Chain.Count + 1;
      Chain.Links (Chain.Count) := Link;
      OK := True;
   end Append_Link;

   function Format_Grouped_Hex
     (Hex        : String;
      Max_Groups : Positive := 8) return Bounded_Text
   is
      R        : Bounded_Text := Empty_Text;
      Pos      : Text_Length  := 0;
      Group_N  : Natural      := 0;
      In_Group : Natural      := 0;
      Truncated : Boolean     := False;
   begin
      for I in Hex'Range loop
         pragma Loop_Invariant (Pos <= Max_Text);
         pragma Loop_Invariant (In_Group <= 4);
         pragma Loop_Invariant (Group_N < Max_Groups);
         if In_Group = 4 then
            if Group_N >= Max_Groups - 1 then
               Truncated := True;
               exit;
            end if;
            Group_N := Group_N + 1;
            if Pos < Max_Text then
               Pos := Pos + 1;
               R.Data (Pos) := '-';
            end if;
            In_Group := 0;
         end if;
         if Pos < Max_Text then
            Pos := Pos + 1;
            R.Data (Pos) := Hex (I);
            In_Group := In_Group + 1;
         else
            Truncated := True;
            exit;
         end if;
      end loop;

      if Truncated and then Pos <= Max_Text - 3 then
         R.Data (Pos + 1) := '.';
         R.Data (Pos + 2) := '.';
         R.Data (Pos + 3) := '.';
         Pos := Pos + 3;
      end if;

      R.Length := Pos;
      return R;
   end Format_Grouped_Hex;

   function Format_Key_ID (Key_ID : Unsigned_64) return Bounded_Text is
      Digits_Hex : constant String (1 .. 16) := "0123456789abcdef";
      Hex_16     : String (1 .. 16) := [others => '0'];
      X          : Unsigned_64 := Key_ID;
      R          : Bounded_Text := Empty_Text;
   begin
      for I in reverse 1 .. 16 loop
         Hex_16 (I) := Digits_Hex (Natural (X and 16#F#) + 1);
         X := Shift_Right (X, 4);
      end loop;
      R.Data (1 .. 2)   := "0x";
      R.Data (3 .. 6)   := Hex_16 (1 .. 4);
      R.Data (7)        := '-';
      R.Data (8 .. 11)  := Hex_16 (5 .. 8);
      R.Data (12)       := '-';
      R.Data (13 .. 16) := Hex_16 (9 .. 12);
      R.Data (17)       := '-';
      R.Data (18 .. 21) := Hex_16 (13 .. 16);
      R.Length := 21;
      return R;
   end Format_Key_ID;

   procedure Format_Text
     (Chain        : Trust_Chain;
      Out_Buf      : out String;
      Out_Len      : out Natural;
      Show_Details : Boolean := False)
   is
      Pos : Natural := 0;
      Box_W : constant := 70;

      procedure Put (S : String)
      with Pre  => Out_Buf'First = 1 and then Pos <= Out_Buf'Length,
           Post => Pos <= Out_Buf'Length
      is
      begin
         for I in S'Range loop
            pragma Loop_Invariant (Pos <= Out_Buf'Length);
            exit when Pos >= Out_Buf'Length;
            Pos := Pos + 1;
            Out_Buf (Pos) := S (I);
         end loop;
      end Put;

      procedure Put_Char (C : Character; Count : Natural)
      with Pre  => Out_Buf'First = 1 and then Pos <= Out_Buf'Length,
           Post => Pos <= Out_Buf'Length
      is
      begin
         for I in 1 .. Count loop
            pragma Loop_Invariant (Pos <= Out_Buf'Length);
            exit when Pos >= Out_Buf'Length;
            Pos := Pos + 1;
            Out_Buf (Pos) := C;
         end loop;
      end Put_Char;

      procedure Put_Line (S : String)
      with Pre  => Out_Buf'First = 1 and then Pos <= Out_Buf'Length,
           Post => Pos <= Out_Buf'Length
      is
      begin
         Put (S);
         Put ([1 => ASCII.LF]);
      end Put_Line;

      procedure Put_Border
      with Pre  => Out_Buf'First = 1 and then Pos <= Out_Buf'Length,
           Post => Pos <= Out_Buf'Length
      is
      begin
         Put ("+");
         Put_Char ('-', Box_W - 2);
         Put_Line ("+");
      end Put_Border;

      procedure Put_Box_Row (Left : String; Right : String := "")
      with Pre  => Out_Buf'First = 1 and then Pos <= Out_Buf'Length,
           Post => Pos <= Out_Buf'Length
      is
         Inner : constant Natural := Box_W - 4;
         R_Len : constant Natural := (if Right'Length > 20 then 20 else Right'Length);
         Max_L : constant Natural :=
           (if R_Len > 0 and then Inner > R_Len + 1 then Inner - R_Len - 1 else Inner);
         L_Len : constant Natural := (if Left'Length > Max_L then Max_L else Left'Length);
         Pad   : constant Natural :=
           (if Inner >= L_Len + R_Len then Inner - L_Len - R_Len else 0);
      begin
         Put ("| ");
         if L_Len > 0 then
            Put (Left (Left'First .. Left'First + (L_Len - 1)));
         end if;
         Put_Char (' ', Pad);
         if R_Len > 0 then
            Put (Right (Right'First .. Right'First + (R_Len - 1)));
         end if;
         Put_Line (" |");
      end Put_Box_Row;
   begin
      Out_Buf := [others => ' '];

      if Chain.Title.Length > 0 then
         Put_Line ("=== " & Text_Slice (Chain.Title) & " ===");
      end if;

      for I in 1 .. Chain.Count loop
         pragma Loop_Invariant (Pos <= Out_Buf'Length);
         declare
            L : Trust_Link renames Chain.Links (I);
         begin
            if I > 1 and then L.Relation /= Rel_None then
               Put ("                 |  ");
               Put (Relation_Tag (L.Relation));
               if Show_Details and then L.Relation_Detail.Length > 0 then
                  Put (" (");
                  Put (Text_Slice (L.Relation_Detail));
                  Put (")");
               end if;
               Put_Line ("");
               Put_Line ("                 v");
            end if;

            Put_Border;
            Put_Box_Row
              (Text_Slice (L.Subject),
               "[" & Verdict_Tag (L.Verdict) & "]");
            if L.Detail_Line.Length > 0 then
               Put_Box_Row ("  " & Text_Slice (L.Detail_Line));
            end if;
            if L.Origin_Line.Length > 0 then
               Put_Box_Row ("  " & Text_Slice (L.Origin_Line));
            end if;
            if Show_Details and then L.Technical_Line.Length > 0 then
               Put_Box_Row ("  Tech: " & Text_Slice (L.Technical_Line));
            end if;
            Put_Border;
         end;
      end loop;

      Out_Len := Pos;
   end Format_Text;

end CuBit_Trust_Chains;
