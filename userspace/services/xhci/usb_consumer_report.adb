------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body USB_Consumer_Report with SPARK_Mode is

   Page_Consumer   : constant Unsigned_32 := 16#0C#;
   Usage_Mute      : constant Unsigned_32 := 16#E2#;
   Usage_Vol_Up    : constant Unsigned_32 := 16#E9#;
   Usage_Vol_Down  : constant Unsigned_32 := 16#EA#;

   Max_Local_Usages : constant := 64;
   type Usage_Queue is array (0 .. Max_Local_Usages - 1) of Unsigned_32;

   function Read_LE (Data : Byte_Array; Offset : Natural; Size : Natural) return Unsigned_32
   with Pre => Data'First = 0
               and then Data'Last < Max_Descriptor_Bytes
               and then Size in 0 .. 4
               and then Offset <= Data'Length and then Size <= Data'Length - Offset
   is
      V : Unsigned_32 := 0;
   begin
      for I in 0 .. Size - 1 loop
         V := V or Shift_Left (Unsigned_32 (Data (Offset + I)), I * 8);
      end loop;
      return V;
   end Read_LE;

   function Bit_At (Packet : Byte_Array; Bit : Natural) return Boolean
   with Pre => Packet'First = 0
               and then Packet'Last < Max_Report_Bytes
               and then Bit / 8 < Packet'Length
   is
      Byte_Idx : constant Natural := Bit / 8;
      Bit_Idx  : constant Natural := Bit mod 8;
   begin
      return (Packet (Byte_Idx) and Shift_Left (Unsigned_8 (1), Bit_Idx)) /= 0;
   end Bit_At;

   function Extract_Bits
     (Packet : Byte_Array;
      Bit    : Natural;
      Width  : Positive) return Unsigned_32
   with Pre => Packet'First = 0
               and then Packet'Last < Max_Report_Bytes
               and then Width <= 16
               and then Bit <= Max_Report_Bits - Width
               and then (Bit + Width + 7) / 8 <= Packet'Length
   is
      V : Unsigned_32 := 0;
   begin
      for I in 0 .. Width - 1 loop
         if Bit_At (Packet, Bit + I) then
            V := V or Shift_Left (Unsigned_32 (1), I);
         end if;
      end loop;
      return V;
   end Extract_Bits;

   procedure Parse (Data : Byte_Array; Result : out Layout) is
      Pos          : Natural := 0;
      Usage_Page   : Unsigned_32 := 0;
      Logical_Min  : Unsigned_32 := 0;
      Report_Size  : Natural := 0;
      Report_Count : Natural := 0;
      Cur_RID      : Unsigned_8 := 0;
      Has_RID      : Boolean := False;
      --  Per-Report-ID bit cursor (0 means no report ID).
      Bit_Cursors  : array (Unsigned_8) of Natural := [others => 0];

      Local_Usages : Usage_Queue := [others => 0];
      Local_Count  : Natural range 0 .. Max_Local_Usages := 0;
      Has_Min      : Boolean := False;
      Has_Max      : Boolean := False;
      Usage_Min    : Unsigned_32 := 0;
      Usage_Max    : Unsigned_32 := 0;

      procedure Clear_Locals is
      begin
         Local_Count := 0;
         Has_Min := False;
         Has_Max := False;
         Usage_Min := 0;
         Usage_Max := 0;
      end Clear_Locals;

      function Covers_Volume (Lo, Hi : Unsigned_32) return Boolean is
        ((Usage_Mute >= Lo and then Usage_Mute <= Hi)
         or else (Usage_Vol_Up >= Lo and then Usage_Vol_Up <= Hi)
         or else (Usage_Vol_Down >= Lo and then Usage_Vol_Down <= Hi));
   begin
      Result := Empty_Layout;
      while Pos < Data'Length loop
         declare
            Prefix : constant Unsigned_8 := Data (Pos);
         begin
            if Prefix = 16#FE# then
               --  Long item: skip header + bDataSize
               exit when Pos + 1 >= Data'Length;
               declare
                  Long_Len : constant Natural := Natural (Data (Pos + 1));
               begin
                  exit when 3 + Long_Len > Data'Length - Pos;
                  Pos := Pos + 3 + Long_Len;
               end;
            else
               declare
                  Raw_Size  : constant Natural := Natural (Prefix and 16#03#);
                  Data_Size : constant Natural := (if Raw_Size = 3 then 4 else Raw_Size);
                  Item_Type : constant Unsigned_8 := Shift_Right (Prefix, 2) and 16#03#;
                  Item_Tag  : constant Unsigned_8 := Shift_Right (Prefix, 4) and 16#0F#;
                  Val       : Unsigned_32;
               begin
                  exit when 1 + Data_Size > Data'Length - Pos;
                  Val := Read_LE (Data, Pos + 1, Data_Size);
                  Pos := Pos + 1 + Data_Size;

                  case Item_Type is
                     when 1 =>  --  Global
                        case Item_Tag is
                           when 0 => Usage_Page := Val;
                           when 1 =>
                              --  HID Logical Minimum (treat non-negative values).
                              if (Data_Size = 1 and then Val < 16#80#)
                                or else (Data_Size = 2 and then Val < 16#8000#)
                                or else (Data_Size = 4 and then Val < 16#8000_0000#)
                                or else Data_Size = 0
                              then
                                 Logical_Min := Val;
                              else
                                 Logical_Min := 0;
                              end if;
                           when 7 => Report_Size := Natural (Unsigned_32'Min (256, Val));
                           when 8 =>
                              if Val in 1 .. 255 then
                                 Has_RID := True;
                                 Cur_RID := Unsigned_8 (Val);
                                 if Bit_Cursors (Cur_RID) = 0 then
                                    Bit_Cursors (Cur_RID) := 8;
                                 end if;
                              end if;
                           when 9 => Report_Count := Natural (Unsigned_32'Min (256, Val));
                           when others => null;
                        end case;

                     when 2 =>  --  Local
                        case Item_Tag is
                           when 0 =>  --  Usage
                              if Local_Count < Max_Local_Usages then
                                 Local_Usages (Local_Count) := Val;
                                 Local_Count := Local_Count + 1;
                              end if;
                           when 1 =>  --  Usage Minimum
                              Usage_Min := Val;
                              Has_Min := True;
                           when 2 =>  --  Usage Maximum
                              Usage_Max := Val;
                              Has_Max := True;
                           when others => null;
                        end case;

                     when 0 =>  --  Main
                        if Item_Tag = 8 then  --  Input
                           declare
                              Is_Const : constant Boolean := (Val and 1) /= 0;
                              Is_Var   : constant Boolean := (Val and 2) /= 0;
                              Cur_Bit  : constant Natural := Bit_Cursors (Cur_RID);
                              Total_Bits : constant Natural :=
                                (if Report_Size <= Max_Report_Bits and then Report_Count <= Max_Report_Bits
                                   and then Report_Size * Report_Count <= Max_Report_Bits
                                 then Report_Size * Report_Count
                                 else Max_Report_Bits);
                           begin
                              if not Is_Const and then Usage_Page = Page_Consumer
                                and then Cur_Bit <= Max_Report_Bits
                                and then Total_Bits <= Max_Report_Bits - Cur_Bit
                              then
                                 if Is_Var and then Report_Size = 1 then
                                    --  Bitmap variable flags (1 bit per usage)
                                    for I in 0 .. Report_Count - 1 loop
                                       declare
                                          U : Unsigned_32 := 0;
                                          Bit_Pos : constant Natural := Cur_Bit + I;
                                       begin
                                          if Local_Count > 0 then
                                             U := Local_Usages
                                               (Natural'Min (I, Local_Count - 1));
                                          elsif Has_Min and then Has_Max
                                            and then Unsigned_32 (I) <= Usage_Max - Usage_Min
                                          then
                                             U := Usage_Min + Unsigned_32 (I);
                                          end if;
                                          if Bit_Pos < Max_Report_Bits
                                            and then U in Usage_Mute | Usage_Vol_Up | Usage_Vol_Down
                                          then
                                             if Result.Mode = Mode_None then
                                                Result.Mode := Mode_Bitmap;
                                                Result.Has_Report_ID := Has_RID;
                                                Result.Report_ID := Cur_RID;
                                             end if;
                                             if Result.Mode = Mode_Bitmap
                                               and then Result.Has_Report_ID = Has_RID
                                               and then Result.Report_ID = Cur_RID
                                             then
                                                if U = Usage_Mute and then not Result.Has_Mute then
                                                   Result.Has_Mute := True;
                                                   Result.Mute_Bit := Bit_Pos;
                                                elsif U = Usage_Vol_Up and then not Result.Has_Vol_Up then
                                                   Result.Has_Vol_Up := True;
                                                   Result.Vol_Up_Bit := Bit_Pos;
                                                elsif U = Usage_Vol_Down and then not Result.Has_Vol_Down then
                                                   Result.Has_Vol_Down := True;
                                                   Result.Vol_Down_Bit := Bit_Pos;
                                                end if;
                                                declare
                                                   Need : constant Natural := (Bit_Pos + 8) / 8;
                                                begin
                                                   if Need <= Max_Report_Bytes
                                                     and then Need > Result.Min_Bytes
                                                   then
                                                      Result.Min_Bytes := Need;
                                                   end if;
                                                end;
                                                Result.Valid := True;
                                             end if;
                                          end if;
                                       end;
                                    end loop;

                                 elsif not Is_Var
                                   and then Report_Size in 8 | 16
                                   and then Report_Count in 1 .. 8
                                   and then Has_Min and then Has_Max
                                   and then Covers_Volume (Usage_Min, Usage_Max)
                                   and then Result.Mode = Mode_None
                                 then
                                    --  Selector array (8-bit or 16-bit consumer usage codes)
                                    declare
                                       Need : constant Natural := (Cur_Bit + Total_Bits + 7) / 8;
                                    begin
                                       if Need in 1 .. Max_Report_Bytes then
                                          Result.Valid := True;
                                          Result.Mode := Mode_Array;
                                          Result.Has_Report_ID := Has_RID;
                                          Result.Report_ID := Cur_RID;
                                          Result.Array_Bit := Cur_Bit;
                                          Result.Array_Bits := Report_Size;
                                          Result.Array_Count := Report_Count;
                                          Result.Usage_Min := Usage_Min;
                                          Result.Logical_Min := Logical_Min;
                                          Result.Min_Bytes := Need;
                                       end if;
                                    end;
                                 end if;
                              end if;

                              if Total_Bits <= Max_Report_Bits - Cur_Bit then
                                 Bit_Cursors (Cur_RID) := Cur_Bit + Total_Bits;
                              else
                                 Bit_Cursors (Cur_RID) := Max_Report_Bits;
                              end if;
                           end;
                        end if;
                        Clear_Locals;

                     when others =>
                        null;
                  end case;
               end;
            end if;
         end;
      end loop;
   end Parse;

   procedure Decode
     (L        : Layout;
      Packet   : Byte_Array;
      Mute     : out Boolean;
      Vol_Up   : out Boolean;
      Vol_Down : out Boolean;
      OK       : out Boolean)
   is
   begin
      Mute := False;
      Vol_Up := False;
      Vol_Down := False;
      OK := False;
      if not L.Valid or else Packet'Length < L.Min_Bytes or else Packet'Length = 0 then
         return;
      end if;
      if L.Has_Report_ID and then Packet (0) /= L.Report_ID then
         return;
      end if;

      if L.Mode = Mode_Bitmap then
         if L.Has_Mute and then L.Mute_Bit / 8 < Packet'Length then
            Mute := Bit_At (Packet, L.Mute_Bit);
         end if;
         if L.Has_Vol_Up and then L.Vol_Up_Bit / 8 < Packet'Length then
            Vol_Up := Bit_At (Packet, L.Vol_Up_Bit);
         end if;
         if L.Has_Vol_Down and then L.Vol_Down_Bit / 8 < Packet'Length then
            Vol_Down := Bit_At (Packet, L.Vol_Down_Bit);
         end if;
         OK := True;
      elsif L.Mode = Mode_Array and then L.Array_Bits in 8 | 16 and then L.Array_Count >= 1 then
         for I in 0 .. L.Array_Count - 1 loop
            declare
               Bit_Pos : constant Natural := L.Array_Bit + I * L.Array_Bits;
               Code    : Unsigned_32;
               Usage   : Unsigned_32;
            begin
               exit when Bit_Pos > Max_Report_Bits - L.Array_Bits;
               exit when (Bit_Pos + L.Array_Bits + 7) / 8 > Packet'Length;
               Code := Extract_Bits (Packet, Bit_Pos, L.Array_Bits);
               --  HID 1.11 6.2.2.5 Array selector: 0 = no key pressed; otherwise
               --  Usage = Usage_Min + (Code - Logical_Min).
               if Code /= 0
                 and then Code >= L.Logical_Min
                 and then Code - L.Logical_Min <= Unsigned_32'Last - L.Usage_Min
               then
                  Usage := L.Usage_Min + (Code - L.Logical_Min);
                  if Usage = Usage_Mute then
                     Mute := True;
                  elsif Usage = Usage_Vol_Up then
                     Vol_Up := True;
                  elsif Usage = Usage_Vol_Down then
                     Vol_Down := True;
                  end if;
               end if;
            end;
         end loop;
         OK := True;
      end if;
   end Decode;

end USB_Consumer_Report;
