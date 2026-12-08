------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body USB_Mouse_Report with SPARK_Mode is

   Page_Generic_Desktop : constant Unsigned_32 := 16#01#;
   Page_Button          : constant Unsigned_32 := 16#09#;

   Usage_Mouse : constant Unsigned_32 := 16#02#;
   Usage_X     : constant Unsigned_32 := 16#30#;
   Usage_Y     : constant Unsigned_32 := 16#31#;
   Usage_Wheel : constant Unsigned_32 := 16#38#;

   Max_Local_Usages : constant := 16;
   subtype Local_Count is Natural range 0 .. Max_Local_Usages;
   type Usage_List is array (1 .. Max_Local_Usages) of Unsigned_32;

   type Global_State is record
      Usage_Page   : Unsigned_32 := 0;
      Report_Size  : Natural range 0 .. 256 := 0;
      Report_Count : Natural range 0 .. 256 := 0;
      Report_ID    : Unsigned_8 := 0;
   end record;

   Max_Stack : constant := 4;
   type Global_Stack is array (1 .. Max_Stack) of Global_State;

   function Read_Item_Value (Data : Byte_Array; Pos : Natural; Size : Natural) return Unsigned_32
   with Pre => Data'First = 0 and then Data'Length <= Max_Descriptor_Bytes
               and then Size in 0 .. 4 and then Pos <= Data'Length - Size
   is
      V : Unsigned_32 := 0;
   begin
      for I in 0 .. Size - 1 loop
         V := V or Shift_Left (Unsigned_32 (Data (Pos + I)), I * 8);
      end loop;
      return V;
   end Read_Item_Value;

   function Extract_Unsigned
     (Packet : Byte_Array; Bit_Pos : Bit_Offset; Width : Positive) return Unsigned_32
   with Pre  => Packet'First = 0 and then Packet'Length <= Max_Report_Bytes
                and then Width <= 16
                and then Bit_Pos + Width <= Packet'Length * 8,
        Post => Extract_Unsigned'Result <= 16#FFFF#
   is
      Result : Unsigned_32 := 0;
   begin
      for B in 0 .. Width - 1 loop
         pragma Loop_Invariant (Result <= 16#FFFF#);
         declare
            Idx : constant Natural := (Bit_Pos + B) / 8;
            Bit : constant Natural := (Bit_Pos + B) mod 8;
         begin
            if (Shift_Right (Packet (Idx), Bit) and 1) /= 0 then
               Result := Result or Shift_Left (Unsigned_32'(1), B);
            end if;
         end;
      end loop;
      return Result;
   end Extract_Unsigned;

   function Extract_Signed
     (Packet : Byte_Array; Bit_Pos : Bit_Offset; Width : Positive) return Integer
   with Pre => Packet'First = 0 and then Packet'Length <= Max_Report_Bytes
               and then Width in 2 .. 16
               and then Bit_Pos + Width <= Packet'Length * 8
   is
      Raw  : constant Unsigned_32 := Extract_Unsigned (Packet, Bit_Pos, Width);
      Sign : constant Unsigned_32 := Shift_Left (Unsigned_32'(1), Width - 1);
      Span : constant Unsigned_32 := Shift_Left (Unsigned_32'(1), Width);
   begin
      if (Raw and Sign) /= 0 then
         return Integer (Raw) - Integer (Span);
      else
         return Integer (Raw);
      end if;
   end Extract_Signed;

   procedure Parse (Data : Byte_Array; Result : out Layout) is
      Pos         : Natural := 0;
      G           : Global_State;
      Stack       : Global_Stack := [others => <>];
      SP          : Natural range 0 .. Max_Stack := 0;
      Usages      : Usage_List := [others => 0];
      U_Count     : Local_Count := 0;
      Usage_Min   : Unsigned_32 := 0;
      Usage_Max   : Unsigned_32 := 0;
      Has_Min     : Boolean := False;
      Has_Max     : Boolean := False;

      Col_Depth   : Natural range 0 .. 64 := 0;
      Mouse_Depth : Natural range 0 .. 64 := 0; -- 0 = not inside Mouse app collection
      Bit_Pos     : array (Unsigned_8) of Natural := [others => 0];
      ID_Started  : array (Unsigned_8) of Boolean := [others => False];

      Has_Buttons : Boolean := False;
      Has_X       : Boolean := False;
      Has_Y       : Boolean := False;
      Target_ID   : Unsigned_8 := 0;
      Have_Target : Boolean := False;
      L           : Layout := Boot_Fallback;

      procedure Clear_Locals is
      begin
         U_Count := 0;
         Usage_Min := 0;
         Usage_Max := 0;
         Has_Min := False;
         Has_Max := False;
      end Clear_Locals;

      function Resolve_Usage (Elem : Natural) return Unsigned_32 is
      begin
         if U_Count > 0 then
            if Elem < U_Count then
               return Usages (Elem + 1);
            else
               return Usages (U_Count);
            end if;
         elsif Has_Min and then Has_Max then
            if Unsigned_32 (Elem) <= Usage_Max - Usage_Min then
               return Usage_Min + Unsigned_32 (Elem);
            else
               return Usage_Max;
            end if;
         end if;
         return 0;
      end Resolve_Usage;
   begin
      Result := Boot_Fallback;
      if Data'Length = 0 then
         return;
      end if;

      while Pos < Data'Length loop
         pragma Loop_Invariant (Pos <= Data'Length);
         declare
            Prefix : constant Unsigned_8 := Data (Pos);
         begin
            --  Long item (0xFE): skip header + data length.
            if Prefix = 16#FE# then
               if Data'Length - Pos < 3 then
                  exit;
               end if;
               declare
                  Long_Len : constant Natural := Natural (Data (Pos + 1));
               begin
                  if Data'Length - Pos < 3 + Long_Len then
                     exit;
                  end if;
                  Pos := Pos + 3 + Long_Len;
               end;
            else
               declare
                  Size_Code : constant Natural := Natural (Prefix and 16#03#);
                  Size      : constant Natural := (if Size_Code = 3 then 4 else Size_Code);
                  Item_Type : constant Unsigned_8 := Shift_Right (Prefix, 2) and 16#03#;
                  Tag       : constant Unsigned_8 := Shift_Right (Prefix, 4) and 16#0F#;
                  Val       : Unsigned_32;
               begin
                  if Data'Length - Pos < 1 + Size then
                     exit;
                  end if;
                  Val := Read_Item_Value (Data, Pos + 1, Size);
                  Pos := Pos + 1 + Size;

                  case Item_Type is
                     when 0 => -- Main item
                        case Tag is
                           when 16#0A# => -- Collection
                              if Col_Depth < 64 then
                                 Col_Depth := Col_Depth + 1;
                                 --  Application collection (Val = 1) for Generic Desktop Mouse.
                                 if Mouse_Depth = 0 and then Val = 1
                                   and then G.Usage_Page = Page_Generic_Desktop
                                   and then Resolve_Usage (0) = Usage_Mouse
                                 then
                                    Mouse_Depth := Col_Depth;
                                 end if;
                              end if;
                           when 16#0C# => -- End Collection
                              if Col_Depth > 0 then
                                 if Col_Depth = Mouse_Depth then
                                    Mouse_Depth := 0;
                                 end if;
                                 Col_Depth := Col_Depth - 1;
                              end if;
                           when 16#08# => -- Input
                              declare
                                 RID : constant Unsigned_8 := G.Report_ID;
                                 Total_Bits : constant Natural := G.Report_Size * G.Report_Count;
                                 Is_Constant : constant Boolean := (Val and 16#01#) /= 0;
                                 Is_Variable : constant Boolean := (Val and 16#02#) /= 0;
                              begin
                                 if not ID_Started (RID) then
                                    ID_Started (RID) := True;
                                    Bit_Pos (RID) := (if RID /= 0 then 8 else 0);
                                 end if;
                                 if Mouse_Depth > 0 and then not Is_Constant and then Is_Variable
                                   and then G.Report_Size > 0 and then G.Report_Count > 0
                                 then
                                    if (not Have_Target or else Target_ID = RID)
                                      and then Bit_Pos (RID) <= Max_Report_Bits
                                      and then Total_Bits <= Max_Report_Bits - Bit_Pos (RID)
                                    then
                                       if G.Usage_Page = Page_Button and then G.Report_Size = 1
                                         and then not Has_Buttons
                                       then
                                          Have_Target := True;
                                          Target_ID := RID;
                                          L.Has_Report_ID := RID /= 0;
                                          L.Report_ID := RID;
                                          L.Buttons_Bit := Bit_Pos (RID);
                                          L.Buttons_Count := Natural'Min (G.Report_Count, 8);
                                          Has_Buttons := True;
                                       elsif G.Usage_Page = Page_Generic_Desktop
                                         and then G.Report_Size in 8 .. 16
                                       then
                                          for E in 0 .. G.Report_Count - 1 loop
                                             declare
                                                U : constant Unsigned_32 := Resolve_Usage (E);
                                                Field_Bit : constant Natural := Bit_Pos (RID) + E * G.Report_Size;
                                             begin
                                                if Field_Bit + G.Report_Size <= Max_Report_Bits then
                                                   if U = Usage_X and then not Has_X then
                                                      Have_Target := True;
                                                      Target_ID := RID;
                                                      L.Has_Report_ID := RID /= 0;
                                                      L.Report_ID := RID;
                                                      L.X_Bit := Field_Bit;
                                                      L.X_Size := G.Report_Size;
                                                      Has_X := True;
                                                   elsif U = Usage_Y and then not Has_Y then
                                                      Have_Target := True;
                                                      Target_ID := RID;
                                                      L.Has_Report_ID := RID /= 0;
                                                      L.Report_ID := RID;
                                                      L.Y_Bit := Field_Bit;
                                                      L.Y_Size := G.Report_Size;
                                                      Has_Y := True;
                                                   elsif U = Usage_Wheel and then not L.Has_Wheel then
                                                      Have_Target := True;
                                                      Target_ID := RID;
                                                      L.Has_Report_ID := RID /= 0;
                                                      L.Report_ID := RID;
                                                      L.Wheel_Bit := Field_Bit;
                                                      L.Wheel_Size := G.Report_Size;
                                                      L.Has_Wheel := True;
                                                   end if;
                                                end if;
                                             end;
                                          end loop;
                                       end if;
                                    end if;
                                 end if;
                                 if Total_Bits <= Max_Report_Bits - Bit_Pos (RID) then
                                    Bit_Pos (RID) := Bit_Pos (RID) + Total_Bits;
                                 else
                                    Bit_Pos (RID) := Max_Report_Bits;
                                 end if;
                              end;
                           when others => null;
                        end case;
                        Clear_Locals;

                     when 1 => -- Global item
                        case Tag is
                           when 16#00# => G.Usage_Page := Val;
                           when 16#07# => G.Report_Size := (if Val > 256 then 256 else Natural (Val));
                           when 16#08# => G.Report_ID := Unsigned_8 (Val and 16#FF#);
                           when 16#09# => G.Report_Count := (if Val > 256 then 256 else Natural (Val));
                           when 16#0A# => -- Push
                              if SP < Max_Stack then
                                 SP := SP + 1;
                                 Stack (SP) := G;
                              end if;
                           when 16#0B# => -- Pop
                              if SP > 0 then
                                 G := Stack (SP);
                                 SP := SP - 1;
                              end if;
                           when others => null;
                        end case;

                     when 2 => -- Local item
                        case Tag is
                           when 16#00# => -- Usage
                              if U_Count < Max_Local_Usages then
                                 U_Count := U_Count + 1;
                                 Usages (U_Count) := Val;
                              end if;
                           when 16#01# => -- Usage Minimum
                              Usage_Min := Val;
                              Has_Min := True;
                           when 16#02# => -- Usage Maximum
                              Usage_Max := Val;
                              Has_Max := True;
                           when others => null;
                        end case;

                     when others => null;
                  end case;
               end;
            end if;
         end;
      end loop;

      if Have_Target and then Has_Buttons and then Has_X and then Has_Y and then L.Has_Wheel then
         declare
            Max_Bit : Natural := 0;
            Bytes   : Natural;
         begin
            Max_Bit := Natural'Max (Max_Bit, L.Buttons_Bit + L.Buttons_Count);
            Max_Bit := Natural'Max (Max_Bit, L.X_Bit + L.X_Size);
            Max_Bit := Natural'Max (Max_Bit, L.Y_Bit + L.Y_Size);
            Max_Bit := Natural'Max (Max_Bit, L.Wheel_Bit + L.Wheel_Size);
            Bytes := (Max_Bit + 7) / 8;
            if Bytes in 4 .. Max_Report_Bytes then
               L.Min_Bytes := Bytes;
               L.Valid := True;
               Result := L;
            end if;
         end;
      end if;
   end Parse;

   procedure Decode
     (L       : Layout;
      Packet  : Byte_Array;
      Buttons : out Unsigned_8;
      DX      : out Integer;
      DY      : out Integer;
      DZ      : out Integer;
      OK      : out Boolean)
   is
      Raw_Btns : Unsigned_32;
   begin
      Buttons := 0;
      DX := 0;
      DY := 0;
      DZ := 0;
      OK := False;
      if Packet'Length < L.Min_Bytes or else L.Min_Bytes = 0 then
         return;
      end if;
      if L.Has_Report_ID then
         if Packet'Length < 1 or else Packet (0) /= L.Report_ID then
            return;
         end if;
      end if;
      if L.Buttons_Count = 0 or else L.X_Size not in 2 .. 16 or else L.Y_Size not in 2 .. 16
        or else L.Wheel_Size not in 2 .. 16
      then
         return;
      end if;
      if L.Buttons_Bit + L.Buttons_Count > Packet'Length * 8
        or else L.X_Bit + L.X_Size > Packet'Length * 8
        or else L.Y_Bit + L.Y_Size > Packet'Length * 8
        or else L.Wheel_Bit + L.Wheel_Size > Packet'Length * 8
      then
         return;
      end if;
      Raw_Btns := Extract_Unsigned (Packet, L.Buttons_Bit, L.Buttons_Count);
      Buttons := Unsigned_8 (Raw_Btns and 16#07#);
      DX := Extract_Signed (Packet, L.X_Bit, L.X_Size);
      DY := Extract_Signed (Packet, L.Y_Bit, L.Y_Size);
      DZ := Extract_Signed (Packet, L.Wheel_Bit, L.Wheel_Size);
      OK := True;
   end Decode;

end USB_Mouse_Report;
