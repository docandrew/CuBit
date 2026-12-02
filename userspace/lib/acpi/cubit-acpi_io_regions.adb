------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The I/O-port ranges AML declares statically (see the spec).
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.ACPI_IO_Regions with SPARK_Mode is

   --  AML encodings (ACPI 6.5, 20.2).
   Ext_Op_Prefix     : constant Unsigned_8 := 16#5B#;
   Op_Region_Op      : constant Unsigned_8 := 16#80#;
   Root_Char         : constant Unsigned_8 := 16#5C#;   --  '\'
   Parent_Prefix     : constant Unsigned_8 := 16#5E#;   --  '^'
   Dual_Name_Prefix  : constant Unsigned_8 := 16#2E#;
   Multi_Name_Prefix : constant Unsigned_8 := 16#2F#;
   Null_Name         : constant Unsigned_8 := 16#00#;
   Zero_Op           : constant Unsigned_8 := 16#00#;
   One_Op            : constant Unsigned_8 := 16#01#;
   Byte_Prefix       : constant Unsigned_8 := 16#0A#;
   Word_Prefix       : constant Unsigned_8 := 16#0B#;
   DWord_Prefix      : constant Unsigned_8 := 16#0C#;
   QWord_Prefix      : constant Unsigned_8 := 16#0E#;
   System_IO_Space   : constant Unsigned_8 := 16#01#;
   Name_Seg_Bytes    : constant := 4;
   Max_Parent_Prefix : constant := 255;
   Byte_Bits         : constant := 8;

   function Lead_Char (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('A') .. Character'Pos ('Z') or else B = Character'Pos ('_'));

   function Name_Char (B : Unsigned_8) return Boolean is
     (Lead_Char (B) or else B in Character'Pos ('0') .. Character'Pos ('9'));

   --  A NameSeg at Data (At_Byte .. At_Byte + 3).
   function Name_Seg_At (Data : Byte_Array; At_Byte : Positive) return Boolean is
     (At_Byte >= Data'First and then At_Byte <= Data'Last and then Data'Last - At_Byte >= Name_Seg_Bytes - 1
      and then Lead_Char (Data (At_Byte))
      and then (for all K in 1 .. Name_Seg_Bytes - 1 => Name_Char (Data (At_Byte + K))))
   with Pre => Data'Last < Positive'Last - 32;

   --  Skips the NameString at Cursor (Found False: none there).
   procedure Skip_Name (Data : Byte_Array; Cursor : in out Positive; Found : out Boolean)
   with Pre  => Data'Last < Positive'Last - 32 and then Cursor >= Data'First and then Cursor <= Data'Last + 1,
        Post => (if Found then Cursor >= Data'First and then Cursor <= Data'Last + 1);

   procedure Skip_Name (Data : Byte_Array; Cursor : in out Positive; Found : out Boolean) is
      Segments : Natural;
   begin
      Found := False;
      if Cursor > Data'Last then
         return;
      end if;
      if Data (Cursor) = Root_Char then
         Cursor := Cursor + 1;
      else
         for P in 1 .. Max_Parent_Prefix loop
            pragma Loop_Invariant (Cursor >= Data'First and then Cursor <= Data'Last + 1);
            exit when Cursor > Data'Last or else Data (Cursor) /= Parent_Prefix;
            Cursor := Cursor + 1;
         end loop;
      end if;
      if Cursor > Data'Last then
         return;
      end if;
      if Data (Cursor) = Null_Name then
         Cursor := Cursor + 1;
         Found := True;
         return;
      elsif Data (Cursor) = Dual_Name_Prefix then
         Segments := 2;
         Cursor := Cursor + 1;
      elsif Data (Cursor) = Multi_Name_Prefix then
         if Cursor = Data'Last then
            return;
         end if;
         Segments := Natural (Data (Cursor + 1));
         Cursor := Cursor + 2;
         if Segments = 0 then
            return;
         end if;
      else
         Segments := 1;
      end if;
      for S in 1 .. Segments loop
         pragma Loop_Invariant (Cursor >= Data'First and then Cursor <= Data'Last + 1);
         if Cursor > Data'Last or else not Name_Seg_At (Data, Cursor) then
            return;
         end if;
         Cursor := Cursor + Name_Seg_Bytes;
      end loop;
      Found := True;
   end Skip_Name;

   --  A constant TermArg at Cursor (Found False: not a constant).
   procedure Read_Constant
     (Data : Byte_Array; Cursor : in out Positive; Value : out Unsigned_64; Found : out Boolean)
   with Pre  => Data'Last < Positive'Last - 32 and then Cursor >= Data'First and then Cursor <= Data'Last + 1,
        Post => Cursor >= Data'First and then Cursor <= Data'Last + 1;

   procedure Read_Constant
     (Data : Byte_Array; Cursor : in out Positive; Value : out Unsigned_64; Found : out Boolean) is
      Width : Natural;
   begin
      Value := 0;
      Found := False;
      if Cursor > Data'Last then
         return;
      end if;
      case Data (Cursor) is
         when Zero_Op => Width := 0;
         when One_Op => Width := 0; Value := 1;
         when Byte_Prefix => Width := 1;
         when Word_Prefix => Width := 2;
         when DWord_Prefix => Width := 4;
         when QWord_Prefix => Width := 8;
         when others => return;
      end case;
      if Data'Last - Cursor < Width then
         return;
      end if;
      for K in 1 .. Width loop
         Value := Value or Shift_Left (Unsigned_64 (Data (Cursor + K)), Byte_Bits * (K - 1));
      end loop;
      Cursor := Cursor + 1 + Width;
      Found := True;
   end Read_Constant;

   procedure Scan (Data : Byte_Array; Start_Limit : Natural; Into : in out Region_List) is
      Cursor : Positive;
      Found : Boolean;
      Space : Unsigned_8;
      Offset : Unsigned_64;
      Length : Unsigned_64 := 0;
   begin
      if Data'Length < 2 then
         return;
      end if;
      for Start in Data'First .. Data'Last - 1 loop
         pragma Loop_Invariant (Valid (Into));
         exit when Start - Data'First >= Start_Limit;
         if Data (Start) = Ext_Op_Prefix and then Data (Start + 1) = Op_Region_Op then
            Cursor := Start + 2;
            Skip_Name (Data, Cursor, Found);
            if Found and then Cursor <= Data'Last then
               Space := Data (Cursor);
               Cursor := Cursor + 1;
               if Space = System_IO_Space then
                  Read_Constant (Data, Cursor, Offset, Found);
                  if Found then
                     pragma Warnings
                       (GNATprove, Off, "* is set by * but not used after the call",
                        Reason => "the cursor after the region is not needed");
                     Read_Constant (Data, Cursor, Length, Found);
                     pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                  end if;
                  if Found and then Length in 1 .. Maximum_Region_Ports and then Offset < Port_Space
                    and then Offset + Length <= Port_Space
                  then
                     declare
                        Item : constant Port_Range := (First => Port_Number (Offset), Count => Port_Count (Length));
                     begin
                        if Touches_PCI_Config (Item) then
                           Into.Refused := (if Into.Refused < Natural'Last then Into.Refused + 1 else Natural'Last);
                        elsif Into.Count = Maximum_Regions then
                           Into.Dropped := (if Into.Dropped < Natural'Last then Into.Dropped + 1 else Natural'Last);
                        else
                           Into.Count := Into.Count + 1;
                           Into.Items (Into.Count) := Item;
                        end if;
                     end;
                  end if;
               end if;
            end if;
         end if;
      end loop;
   end Scan;

end CuBit.ACPI_IO_Regions;
