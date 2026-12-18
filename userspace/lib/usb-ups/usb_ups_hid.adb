------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Self-contained, 100% SPARK-proved (level 2) USB HID Power Device Class
--  (Usage Page 0x84 Power Device & Usage Page 0x85 Battery System) report
--  descriptor parser, bit-field extractor, SI unit scaler, and
--  CuBit.Power_Sources normalizer.
------------------------------------------------------------------------------
pragma Ada_2022;

package body USB_UPS_HID with
   SPARK_Mode => On
is
   use type PS.Flag, PS.Source_State, PS.Runtime_Kind;

   Constant_Flag_Bit : constant Unsigned_32 := 1;
   Variable_Flag_Bit : constant Unsigned_32 := 2;

   Max_Global_Depth     : constant := 8;
   Max_Collection_Depth : constant := 16;
   Max_Local_Terms      : constant := 64;
   Max_Report_Bits      : constant := 32_768;

   subtype Bit_Pos is Natural range 0 .. Max_Report_Bits;

   type Context_Kind is (Ctx_Generic, Ctx_Power_Summary, Ctx_Battery, Ctx_Input, Ctx_Output);

   type Global_State is record
      Usage_Page    : Unsigned_16 := 0;
      Logical_Min   : Integer_64  := 0;
      Logical_Max_U : Unsigned_32 := 0;
      Logical_Max_W : Natural range 0 .. 4 := 0;
      Unit          : Unsigned_32 := 0;
      Unit_Exponent : Integer range -8 .. 7 := 0;
      Report_Size   : Unsigned_32 := 0;
      Report_Count  : Unsigned_32 := 0;
      Report_ID     : Unsigned_8  := 0;
   end record;

   type Local_Term is record
      First      : Unsigned_32 := 0;
      Last       : Unsigned_32 := 0;
      Has_Page   : Boolean := False;
   end record;

   type Global_Stack_Array is array (1 .. Max_Global_Depth) of Global_State;
   type Context_Stack_Array is array (1 .. Max_Collection_Depth) of Unsigned_32;
   type Local_Term_Array is array (1 .. Max_Local_Terms) of Local_Term;
   type Report_Bits_Table is array (Report_Kind, Unsigned_8) of Bit_Pos;

   function Sign_Extend_32 (Raw : Unsigned_32; Width : Natural) return Integer_64 is
   begin
      case Width is
         when 1 =>
            declare
               B : constant Unsigned_32 := Raw and 16#FF#;
            begin
               if B >= 128 then
                  return Integer_64 (B) - 256;
               else
                  return Integer_64 (B);
               end if;
            end;
         when 2 =>
            declare
               W : constant Unsigned_32 := Raw and 16#FFFF#;
            begin
               if W >= 32_768 then
                  return Integer_64 (W) - 65_536;
               else
                  return Integer_64 (W);
               end if;
            end;
         when 4 =>
            if Raw >= 16#8000_0000# then
               return Integer_64 (Raw) - Integer_64 (2 ** 32);
            else
               return Integer_64 (Raw);
            end if;
         when others =>
            return 0;
      end case;
   end Sign_Extend_32;

   function Decode_Exponent (Raw : Unsigned_32) return Integer is
      Nibble : constant Natural := Natural (Raw and 16#0F#);
   begin
      if Nibble >= 8 then
         return Nibble - 16;
      else
         return Nibble;
      end if;
   end Decode_Exponent;

   function Classify_Stack
     (Stack : Context_Stack_Array;
      Depth : Natural) return Context_Kind
   with Pre => Depth <= Max_Collection_Depth
   is
      Found_Summary : Boolean := False;
      Found_Battery : Boolean := False;
   begin
      for I in reverse 1 .. Depth loop
         declare
            U : constant Unsigned_32 := Stack (I);
         begin
            if U = Usage_PD_Input then
               return Ctx_Input;
            elsif U = Usage_PD_Output then
               return Ctx_Output;
            elsif U = Usage_PD_Power_Summary then
               Found_Summary := True;
            elsif U in Usage_PD_Battery | Usage_PD_Battery_System then
               Found_Battery := True;
            end if;
         end;
      end loop;
      if Found_Summary then
         return Ctx_Power_Summary;
      elsif Found_Battery then
         return Ctx_Battery;
      else
         return Ctx_Generic;
      end if;
   end Classify_Stack;

   procedure Match_Usage
     (Usage   : Unsigned_32;
      Context : Context_Kind;
      Kind    : out UPS_Field_Kind;
      Matched : out Boolean)
   is
   begin
      Kind := Field_AC_Present;
      Matched := True;
      case Usage is
         when Usage_BS_AC_Present           => Kind := Field_AC_Present;
         when Usage_BS_Charging             => Kind := Field_Charging;
         when Usage_BS_Discharging          => Kind := Field_Discharging;
         when Usage_BS_Fully_Charged        => Kind := Field_Fully_Charged;
         when Usage_BS_Fully_Discharged     => Kind := Field_Fully_Discharged;
         when Usage_BS_Below_Rem_Cap_Limit  => Kind := Field_Below_Remaining_Capacity;
         when Usage_BS_Rem_Time_Expired     => Kind := Field_Remaining_Time_Expired;
         when Usage_BS_Battery_Present      => Kind := Field_Battery_Present;
         when Usage_BS_Need_Replacement     => Kind := Field_Need_Replacement;
         when Usage_PD_Overload             => Kind := Field_Overload;
         when Usage_PD_Shutdown_Imminent    => Kind := Field_Shutdown_Imminent;
         when Usage_PD_Internal_Failure     => Kind := Field_Internal_Failure;
         when Usage_PD_Good                 => Kind := Field_Good;
         when Usage_PD_Boost                => Kind := Field_Boost;
         when Usage_PD_Buck                 => Kind := Field_Buck;
         when Usage_BS_Remaining_Capacity   => Kind := Field_Remaining_Capacity;
         when Usage_BS_Full_Charge_Capacity => Kind := Field_Full_Charge_Capacity;
         when Usage_BS_Design_Capacity      => Kind := Field_Design_Capacity;
         when Usage_BS_Capacity_Mode        => Kind := Field_Capacity_Mode;
         when Usage_BS_Run_Time_To_Empty    => Kind := Field_Run_Time_To_Empty;
         when Usage_BS_Average_Time_To_Full => Kind := Field_Average_Time_To_Full;
         when Usage_PD_Percent_Load         => Kind := Field_Percent_Load;
         when Usage_PD_Active_Power         => Kind := Field_Active_Power;
         when Usage_PD_Config_Active_Power  => Kind := Field_Config_Active_Power;
         when Usage_PD_Voltage =>
            case Context is
               when Ctx_Input  => Kind := Field_Input_Voltage;
               when Ctx_Output => Kind := Field_Output_Voltage;
               when others     => Kind := Field_Battery_Voltage;
            end case;
         when Usage_PD_Config_Voltage =>
            case Context is
               when Ctx_Input  => Kind := Field_Input_Config_Voltage;
               when Ctx_Output => Kind := Field_Output_Config_Voltage;
               when others     => Kind := Field_Battery_Config_Voltage;
            end case;
         when others =>
            Matched := False;
      end case;
   end Match_Usage;

   function Resolve_Term_Usage
     (Term       : Local_Term;
      Usage_Page : Unsigned_16;
      Offset     : Unsigned_32) return Unsigned_32
   is
      Base : constant Unsigned_32 :=
        (if Term.Has_Page then Term.First
         else Shift_Left (Unsigned_32 (Usage_Page), 16) or (Term.First and 16#FFFF#));
   begin
      if Offset <= Unsigned_32'Last - Base then
         return Base + Offset;
      else
         return Base;
      end if;
   end Resolve_Term_Usage;

   procedure Resolve_Element_Usage
     (Terms      : Local_Term_Array;
      Term_Count : Natural;
      Usage_Page : Unsigned_16;
      Elem       : Natural;
      Usage      : out Unsigned_32;
      Found      : out Boolean)
   with Pre => Term_Count <= Max_Local_Terms
   is
      Remaining  : Unsigned_64 := Unsigned_64 (Elem);
      Last_Usage : Unsigned_32 := 0;
   begin
      Usage := 0;
      Found := False;
      if Term_Count = 0 then
         return;
      end if;
      for I in 1 .. Term_Count loop
         declare
            T : constant Local_Term := Terms (I);
            Span : constant Unsigned_64 :=
              (if T.Last >= T.First then Unsigned_64 (T.Last - T.First) + 1 else 1);
         begin
            if Remaining < Span then
               Usage := Resolve_Term_Usage (T, Usage_Page, Unsigned_32 (Remaining));
               Found := True;
               return;
            end if;
            Remaining := Remaining - Span;
            if T.Last >= T.First then
               Last_Usage := Resolve_Term_Usage (T, Usage_Page, T.Last - T.First);
            else
               Last_Usage := Resolve_Term_Usage (T, Usage_Page, 0);
            end if;
         end;
      end loop;
      --  HID 1.11 6.2.2.8: excess elements repeat the final local usage.
      Usage := Last_Usage;
      Found := True;
   end Resolve_Element_Usage;

   function Add_Clamped_Bits
     (Start : Bit_Pos;
      Size  : Unsigned_32;
      Count : Unsigned_32) return Bit_Pos
   with Post => Add_Clamped_Bits'Result in Start .. Max_Report_Bits
   is
      Room : constant Bit_Pos := Max_Report_Bits - Start;
   begin
      if Size = 0 or else Count = 0 then
         return Start;
      end if;
      if Size > Unsigned_32 (Room) or else Count > Unsigned_32 (Room) then
         return Max_Report_Bits;
      end if;
      declare
         S : constant Bit_Pos := Bit_Pos (Size);
         C : constant Bit_Pos := Bit_Pos (Count);
      begin
         if C > Room / S then
            return Max_Report_Bits;
         end if;
         return Start + S * C;
      end;
   end Add_Clamped_Bits;

   procedure Add_Poll_Entry
     (Map        : in out UPS_Field_Map;
      Kind       : Report_Kind;
      Report_ID  : Unsigned_8;
      Byte_Count : Natural)
   is
      Clamped : constant Natural := Natural'Max (1, Natural'Min (256, Byte_Count));
   begin
      for I in 1 .. Map.Poll_Count loop
         if Map.Polls (I).Kind = Kind and then Map.Polls (I).Report_ID = Report_ID then
            if Clamped > Map.Polls (I).Byte_Count then
               Map.Polls (I).Byte_Count := Clamped;
            end if;
            return;
         end if;
      end loop;
      if Map.Poll_Count < Maximum_Poll_Entries then
         Map.Poll_Count := Map.Poll_Count + 1;
         Map.Polls (Map.Poll_Count) :=
           (Kind       => Kind,
            Report_ID  => Report_ID,
            Byte_Count => Clamped);
      end if;
   end Add_Poll_Entry;

   procedure Analyze_Descriptor
     (Data : Bytes;
      Map  : out UPS_Field_Map)
   is
      G            : Global_State;
      G_Stack      : Global_Stack_Array := [others => <>];
      G_Depth      : Natural range 0 .. Max_Global_Depth := 0;
      C_Stack      : Context_Stack_Array := [others => 0];
      C_Depth      : Natural range 0 .. Max_Collection_Depth := 0;
      Terms        : Local_Term_Array := [others => <>];
      Term_Count   : Natural range 0 .. Max_Local_Terms := 0;
      Range_Open   : Boolean := False;
      Range_Min    : Unsigned_32 := 0;
      Range_Has_Pg : Boolean := False;
      Bits         : Report_Bits_Table := [others => [others => 0]];
      Is_Power_Dev : Boolean := False;
      Preferred_Feature : array (UPS_Field_Kind) of Mapped_Field_Count := [others => 0];
      Preferred_Input   : array (UPS_Field_Kind) of Mapped_Field_Count := [others => 0];
      Pos          : Natural range 0 .. 4096 := 0;
      Len          : Natural range 0 .. 4096;
   begin
      Map := (Valid => False, Has_Report_IDs => False, Field_Count => 0,
              Fields => [others => <>], Poll_Count => 0, Polls => [others => <>]);
      if Data'Length = 0 or else Data'Length > 4096 then
         return;
      end if;
      Len := Data'Length;

      while Pos < Len loop
         pragma Loop_Invariant (Pos <= Len);
         pragma Loop_Invariant (Len = Data'Length);
         pragma Loop_Invariant
           (for all K in UPS_Field_Kind =>
              Preferred_Feature (K) <= Map.Field_Count
              and then Preferred_Input (K) <= Map.Field_Count);

         declare
            Prefix : constant Unsigned_8 := Data (Data'First + Pos);
            Width_Code : constant Natural := Natural (Prefix and 3);
            Width      : constant Natural range 0 .. 4 := (if Width_Code = 3 then 4 else Width_Code);
            Category   : constant Natural := Natural (Shift_Right (Prefix, 2) and 3);
            Tag        : constant Natural := Natural (Shift_Right (Prefix, 4) and 15);
            Val        : Unsigned_32 := 0;
         begin
            Pos := Pos + 1;
            if Prefix = 16#FE# then
               --  HID Long Item: skip 2-byte header (bDataSize, bLongItemTag) + payload.
               if Len - Pos < 2 then
                  return;
               end if;
               declare
                  Skip : constant Natural := 2 + Natural (Data (Data'First + Pos));
               begin
                  if Skip > Len - Pos then
                     return;
                  end if;
                  Pos := Pos + Skip;
               end;
            else
               if Width > Len - Pos then
                  return;
               end if;
               for B in 0 .. Width - 1 loop
                  pragma Loop_Invariant (Pos + Width <= Len);
                  Val := Val or Shift_Left (Unsigned_32 (Data (Data'First + Pos + B)), B * 8);
               end loop;
               Pos := Pos + Width;

               case Category is
                  when 1 =>
                     --  Global item
                     case Tag is
                        when 0 =>
                           G.Usage_Page := Unsigned_16 (Val and 16#FFFF#);
                           if Unsigned_32 (G.Usage_Page) in Usage_Page_Power_Device | Usage_Page_Battery_System then
                              Is_Power_Dev := True;
                           end if;
                        when 1 =>
                           G.Logical_Min := Sign_Extend_32 (Val, Width);
                        when 2 =>
                           G.Logical_Max_U := Val;
                           G.Logical_Max_W := Width;
                        when 5 =>
                           G.Unit_Exponent := Decode_Exponent (Val);
                        when 6 =>
                           G.Unit := Val;
                        when 7 =>
                           G.Report_Size := Val;
                        when 8 =>
                           if Val in 1 .. 255 then
                              G.Report_ID := Unsigned_8 (Val);
                              Map.Has_Report_IDs := True;
                           end if;
                        when 9 =>
                           G.Report_Count := Val;
                        when 10 =>
                           if G_Depth < Max_Global_Depth then
                              G_Depth := G_Depth + 1;
                              G_Stack (G_Depth) := G;
                           end if;
                        when 11 =>
                           if G_Depth > 0 then
                              G := G_Stack (G_Depth);
                              G_Depth := G_Depth - 1;
                           end if;
                        when others =>
                           null;
                     end case;

                  when 2 =>
                     --  Local item
                     case Tag is
                        when 0 =>
                           if Term_Count < Max_Local_Terms then
                              Term_Count := Term_Count + 1;
                              Terms (Term_Count) :=
                                (First    => Val,
                                 Last     => Val,
                                 Has_Page => Width = 4);
                           end if;
                        when 1 =>
                           Range_Min := Val;
                           Range_Has_Pg := Width = 4;
                           Range_Open := True;
                        when 2 =>
                           if Range_Open and then Val >= Range_Min and then Term_Count < Max_Local_Terms then
                              Term_Count := Term_Count + 1;
                              Terms (Term_Count) :=
                                (First    => Range_Min,
                                 Last     => Val,
                                 Has_Page => Range_Has_Pg);
                           end if;
                           Range_Open := False;
                        when others =>
                           null;
                     end case;

                  when 0 =>
                     --  Main item
                     case Tag is
                        when 10 =>
                           --  Collection
                           declare
                              Coll_Usage : Unsigned_32 := 0;
                           begin
                              if Term_Count > 0 then
                                 Coll_Usage := Resolve_Term_Usage (Terms (1), G.Usage_Page, 0);
                              end if;
                              if Shift_Right (Coll_Usage, 16) in Usage_Page_Power_Device | Usage_Page_Battery_System then
                                 Is_Power_Dev := True;
                              end if;
                              if C_Depth < Max_Collection_Depth then
                                 C_Depth := C_Depth + 1;
                                 C_Stack (C_Depth) := Coll_Usage;
                              end if;
                           end;
                        when 12 =>
                           --  End Collection
                           if C_Depth > 0 then
                              C_Depth := C_Depth - 1;
                           end if;
                        when 8 | 11 =>
                           --  Input (8) or Feature (11)
                           declare
                              R_Kind  : constant Report_Kind :=
                                (if Tag = 8 then Report_Input else Report_Feature);
                              Start_B : constant Bit_Pos := Bits (R_Kind, G.Report_ID);
                              Ctx     : constant Context_Kind := Classify_Stack (C_Stack, C_Depth);
                              Log_Max : constant Integer_64 :=
                                (if G.Logical_Min < 0
                                 then Sign_Extend_32 (G.Logical_Max_U, G.Logical_Max_W)
                                 else Integer_64 (G.Logical_Max_U));
                           begin
                              if (Val and Constant_Flag_Bit) = 0
                                and then (Val and Variable_Flag_Bit) /= 0
                                and then G.Report_Size in 1 .. 32
                                and then G.Report_Count in 1 .. 64
                              then
                                 for Elem in 0 .. Natural (G.Report_Count) - 1 loop
                                    pragma Loop_Invariant
                                      (for all K in UPS_Field_Kind =>
                                         Preferred_Feature (K) <= Map.Field_Count
                                         and then Preferred_Input (K) <= Map.Field_Count);
                                    declare
                                       Usage   : Unsigned_32;
                                       Found   : Boolean;
                                       F_Kind  : UPS_Field_Kind;
                                       Matched : Boolean;
                                       Bit_Off : constant Unsigned_64 :=
                                         Unsigned_64 (Start_B)
                                         + Unsigned_64 (Elem) * Unsigned_64 (G.Report_Size);
                                    begin
                                       Resolve_Element_Usage
                                         (Terms, Term_Count, G.Usage_Page, Elem, Usage, Found);
                                       if Found then
                                          if Shift_Right (Usage, 16)
                                            in Usage_Page_Power_Device | Usage_Page_Battery_System
                                          then
                                             Is_Power_Dev := True;
                                          end if;
                                          Match_Usage (Usage, Ctx, F_Kind, Matched);
                                          if Matched
                                            and then Bit_Off <= 4096
                                            and then Map.Field_Count < Maximum_Mapped_Fields
                                          then
                                             Map.Field_Count := Map.Field_Count + 1;
                                             Map.Fields (Map.Field_Count) :=
                                               (Field            => F_Kind,
                                                Kind             => R_Kind,
                                                Report_ID        => G.Report_ID,
                                                Bit_Offset       => Natural (Bit_Off),
                                                Bit_Size         => Positive (G.Report_Size),
                                                Is_Signed        => G.Logical_Min < 0,
                                                Logical_Min      => G.Logical_Min,
                                                Logical_Max      => Log_Max,
                                                Unit             => G.Unit,
                                                Unit_Exponent    => G.Unit_Exponent,
                                                In_Power_Summary => Ctx = Ctx_Power_Summary);
                                             if R_Kind = Report_Feature then
                                                if Preferred_Feature (F_Kind) = 0
                                                  or else (Ctx = Ctx_Power_Summary
                                                           and then not Map.Fields (Preferred_Feature (F_Kind)).In_Power_Summary)
                                                then
                                                   Preferred_Feature (F_Kind) := Map.Field_Count;
                                                end if;
                                             else
                                                if Preferred_Input (F_Kind) = 0
                                                  or else (Ctx = Ctx_Power_Summary
                                                           and then not Map.Fields (Preferred_Input (F_Kind)).In_Power_Summary)
                                                then
                                                   Preferred_Input (F_Kind) := Map.Field_Count;
                                                end if;
                                             end if;
                                          end if;
                                       end if;
                                    end;
                                 end loop;
                              end if;

                              Bits (R_Kind, G.Report_ID) :=
                                Add_Clamped_Bits (Start_B, G.Report_Size, G.Report_Count);
                           end;
                        when others =>
                           null;
                     end case;
                     --  HID 1.11 6.2.2.8: every Main item clears the Local item table.
                     Term_Count := 0;
                     Range_Open := False;

                  when others =>
                     null;
               end case;
            end if;
         end;
      end loop;

      if not Is_Power_Dev or else Map.Field_Count = 0 then
         Map.Valid := False;
         return;
      end if;

      --  Build deduplicated poll list: prefer Feature reports for each mapped
      --  field; fall back to Input reports (via GET_REPORT(Input)) for fields
      --  that only exist as Input reports.
      for K in UPS_Field_Kind loop
         declare
            Idx : constant Mapped_Field_Count :=
              (if Preferred_Feature (K) /= 0 then Preferred_Feature (K)
               else Preferred_Input (K));
         begin
            if Idx /= 0 then
               declare
                  MF          : constant Mapped_Field := Map.Fields (Idx);
                  Report_B    : constant Bit_Pos := Bits (MF.Kind, MF.Report_ID);
                  Total_Bytes : constant Natural :=
                    (if Map.Has_Report_IDs then 1 else 0) + (Report_B + 7) / 8;
               begin
                  Add_Poll_Entry (Map, MF.Kind, MF.Report_ID, Total_Bytes);
               end;
            end if;
         end;
      end loop;

      Map.Valid := True;
   end Analyze_Descriptor;

   procedure Extract_Bits
     (Data          : Bytes;
      Has_Report_ID : Boolean;
      Bit_Offset    : Natural;
      Bit_Size      : Positive;
      Is_Signed     : Boolean;
      Value         : out Integer_64;
      OK            : out Boolean)
   is
      Header_Bits : constant Natural := (if Has_Report_ID then 8 else 0);
      Start_Bit   : Natural;
      Need_Bytes  : Natural;
      Raw         : Unsigned_32 := 0;
   begin
      Value := 0;
      OK := False;
      if Bit_Offset > Max_Report_Bits or else Data'Length = 0 or else Data'Length > 4096 then
         return;
      end if;
      Start_Bit := Header_Bits + Bit_Offset;
      Need_Bytes := (Start_Bit + Bit_Size + 7) / 8;
      if Need_Bytes > Data'Length then
         return;
      end if;
      for Bit_Idx in 0 .. Bit_Size - 1 loop
         declare
            Abs_Bit  : constant Natural := Start_Bit + Bit_Idx;
            Byte_Off : constant Natural := Abs_Bit / 8;
            Bit_Pos_In_Byte : constant Natural := Abs_Bit mod 8;
            Bit_Val  : constant Unsigned_32 :=
              Unsigned_32 (Shift_Right (Data (Data'First + Byte_Off), Bit_Pos_In_Byte) and 1);
         begin
            pragma Assert (Byte_Off < Data'Length);
            Raw := Raw or Shift_Left (Bit_Val, Bit_Idx);
         end;
      end loop;

      if Is_Signed then
         if Bit_Size = 32 then
            if (Raw and 16#8000_0000#) /= 0 then
               Value := Integer_64 (Raw) - Integer_64 (2 ** 32);
            else
               Value := Integer_64 (Raw);
            end if;
         else
            declare
               Sign_Mask : constant Unsigned_32 := Shift_Left (1, Bit_Size - 1);
               Full_Span : constant Integer_64 := Integer_64 (Shift_Left (Unsigned_64 (1), Bit_Size));
            begin
               if (Raw and Sign_Mask) /= 0 then
                  Value := Integer_64 (Raw) - Full_Span;
               else
                  Value := Integer_64 (Raw);
               end if;
            end;
         end if;
      else
         Value := Integer_64 (Raw);
      end if;
      OK := True;
   end Extract_Bits;

   subtype Bounded_Power10 is Integer range -16 .. 16;

   function Scale_Decimal
     (Raw     : Integer_64;
      Power10 : Bounded_Power10) return PS.Quantity
   is
      Max_Val : constant Unsigned_64 := Unsigned_64 (PS.Maximum_Quantity);
      Acc     : Unsigned_64;
   begin
      if Raw < 0 then
         return PS.Unknown_Quantity;
      end if;
      Acc := Unsigned_64 (Raw);
      if Power10 >= 0 then
         if Power10 > 9 then
            if Acc = 0 then
               return PS.Known_Quantity (0);
            else
               return PS.Unknown_Quantity;
            end if;
         end if;
         for Step in 1 .. Power10 loop
            if Acc > Max_Val / 10 then
               return PS.Unknown_Quantity;
            end if;
            Acc := Acc * 10;
         end loop;
      else
         declare
            Div_Steps : constant Natural := Natural'Min (9, -Power10);
         begin
            for Step in 1 .. Div_Steps loop
               Acc := Acc / 10;
            end loop;
         end;
      end if;
      if Acc > Max_Val then
         return PS.Unknown_Quantity;
      end if;
      return PS.Known_Quantity (PS.Quantity_Value (Acc));
   end Scale_Decimal;

   function Scale_Voltage_mV
     (Raw           : Integer_64;
      Unit          : Unsigned_32;
      Unit_Exponent : Integer) return PS.Quantity
   is
   begin
      if Unit_Exponent not in -8 .. 7 then
         return PS.Unknown_Quantity;
      end if;
      if Unit = HID_Unit_Volt then
         --  HID SI Linear Volt base unit is 10^-7 V = 10^-4 mV.
         return Scale_Decimal (Raw, Unit_Exponent - 4);
      elsif Unit = 0 then
         --  Dimensionless Volts scaled by Unit_Exponent -> mV.
         return Scale_Decimal (Raw, Unit_Exponent + 3);
      else
         return Scale_Decimal (Raw, Unit_Exponent - 4);
      end if;
   end Scale_Voltage_mV;

   function Scale_Power_mW
     (Raw           : Integer_64;
      Unit          : Unsigned_32;
      Unit_Exponent : Integer) return PS.Quantity
   is
   begin
      if Unit_Exponent not in -8 .. 7 then
         return PS.Unknown_Quantity;
      end if;
      if Unit = HID_Unit_Watt then
         --  HID SI Linear Watt base unit is 10^-7 W = 10^-4 mW.
         return Scale_Decimal (Raw, Unit_Exponent - 4);
      elsif Unit = 0 then
         return Scale_Decimal (Raw, Unit_Exponent + 3);
      else
         return Scale_Decimal (Raw, Unit_Exponent - 4);
      end if;
   end Scale_Power_mW;

   function Scale_Seconds
     (Raw           : Integer_64;
      Unit          : Unsigned_32;
      Unit_Exponent : Integer) return PS.Quantity
   is
      pragma Unreferenced (Unit);
   begin
      if Unit_Exponent not in -8 .. 7 then
         return PS.Unknown_Quantity;
      end if;
      return Scale_Decimal (Raw, Unit_Exponent);
   end Scale_Seconds;

   function Flag_Of (Val : Integer_64) return PS.Flag is
     (if Val /= 0 then PS.Set else PS.Clear);

   function Per_Mille_From_Percent (Val : Integer_64) return PS.Per_Mille is
   begin
      if Val < 0 then
         return PS.Unknown_Per_Mille;
      elsif Val >= 100 then
         return (Known => True, Value => PS.Whole);
      else
         return (Known => True, Value => PS.Per_Mille_Value (Val * 10));
      end if;
   end Per_Mille_From_Percent;

   function Quantity_Of (Val : Integer_64) return PS.Quantity is
   begin
      if Val < 0 or else Val > Integer_64 (PS.Maximum_Quantity) then
         return PS.Unknown_Quantity;
      end if;
      return PS.Known_Quantity (PS.Quantity_Value (Val));
   end Quantity_Of;

   procedure Apply_Report
     (Map       : UPS_Field_Map;
      Kind      : Report_Kind;
      Data      : Bytes;
      Telemetry : in out UPS_Telemetry;
      Matched   : out Boolean)
   is
      Incoming_ID : Unsigned_8 := 0;
   begin
      Matched := False;
      if not Map.Valid or else Data'Length = 0 then
         return;
      end if;
      if Map.Has_Report_IDs then
         Incoming_ID := Data (Data'First);
      end if;

      for I in 1 .. Map.Field_Count loop
         declare
            MF  : constant Mapped_Field := Map.Fields (I);
            Val : Integer_64;
            OK  : Boolean;
         begin
            if MF.Kind = Kind
              and then (not Map.Has_Report_IDs or else MF.Report_ID = Incoming_ID)
            then
               Extract_Bits
                 (Data, Map.Has_Report_IDs, MF.Bit_Offset, MF.Bit_Size, MF.Is_Signed, Val, OK);
               if OK then
                  Matched := True;
                  case MF.Field is
                     when Field_AC_Present               => Telemetry.AC_Present := Flag_Of (Val);
                     when Field_Charging                 => Telemetry.Charging := Flag_Of (Val);
                     when Field_Discharging              => Telemetry.Discharging := Flag_Of (Val);
                     when Field_Fully_Charged            => Telemetry.Fully_Charged := Flag_Of (Val);
                     when Field_Fully_Discharged         => Telemetry.Fully_Discharged := Flag_Of (Val);
                     when Field_Below_Remaining_Capacity => Telemetry.Below_Rem_Cap_Limit := Flag_Of (Val);
                     when Field_Remaining_Time_Expired   => Telemetry.Rem_Time_Expired := Flag_Of (Val);
                     when Field_Battery_Present          => Telemetry.Battery_Present := Flag_Of (Val);
                     when Field_Need_Replacement         => Telemetry.Need_Replacement := Flag_Of (Val);
                     when Field_Overload                 => Telemetry.Overload := Flag_Of (Val);
                     when Field_Shutdown_Imminent        => Telemetry.Shutdown_Imminent := Flag_Of (Val);
                     when Field_Internal_Failure         => Telemetry.Internal_Failure := Flag_Of (Val);
                     when Field_Good                     => Telemetry.Good := Flag_Of (Val);
                     when Field_Boost                    => Telemetry.Boost := Flag_Of (Val);
                     when Field_Buck                     => Telemetry.Buck := Flag_Of (Val);
                     when Field_Capacity_Mode =>
                        case Val is
                           when 0      => Telemetry.Mode := Units_mAh;
                           when 1      => Telemetry.Mode := Units_mWh;
                           when 2      => Telemetry.Mode := Units_Percent;
                           when 3      => Telemetry.Mode := Units_Boolean;
                           when others => null;
                        end case;
                     when Field_Remaining_Capacity   => Telemetry.Remaining_Capacity := Quantity_Of (Val);
                     when Field_Full_Charge_Capacity => Telemetry.Full_Charge_Capacity := Quantity_Of (Val);
                     when Field_Design_Capacity      => Telemetry.Design_Capacity := Quantity_Of (Val);
                     when Field_Run_Time_To_Empty =>
                        Telemetry.Run_Time_To_Empty_S :=
                          Scale_Seconds (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Average_Time_To_Full =>
                        Telemetry.Avg_Time_To_Full_S :=
                          Scale_Seconds (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Battery_Voltage =>
                        Telemetry.Battery_Voltage_mV :=
                          Scale_Voltage_mV (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Battery_Config_Voltage =>
                        Telemetry.Battery_Config_mV :=
                          Scale_Voltage_mV (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Percent_Load =>
                        Telemetry.Percent_Load := Per_Mille_From_Percent (Val);
                     when Field_Active_Power =>
                        Telemetry.Active_Power_mW :=
                          Scale_Power_mW (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Config_Active_Power =>
                        Telemetry.Config_Power_mW :=
                          Scale_Power_mW (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Input_Voltage =>
                        Telemetry.Input_Voltage_mV :=
                          Scale_Voltage_mV (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Output_Voltage =>
                        Telemetry.Output_Voltage_mV :=
                          Scale_Voltage_mV (Val, MF.Unit, MF.Unit_Exponent);
                     when Field_Input_Config_Voltage | Field_Output_Config_Voltage =>
                        null;
                  end case;
               end if;
            end if;
         end;
      end loop;

      if Matched and then Telemetry.Reports_Decoded < Unsigned_32'Last then
         Telemetry.Reports_Decoded := Telemetry.Reports_Decoded + 1;
      end if;
   end Apply_Report;

   function Make_Name (Text : String) return PS.Source_Name
   with Pre => Text'Length <= PS.Name_Capacity
     and then (for all C of Text => C in PS.Name_Character)
   is
      Result : PS.Source_Name := (Length => Text'Length, Text => [others => ' ']);
   begin
      for I in Text'Range loop
         Result.Text (I - Text'First + 1) := Text (I);
         pragma Loop_Invariant (for all C of Result.Text => C in PS.Name_Character);
      end loop;
      return Result;
   end Make_Name;

   function UPS_Name
     (Vendor_ID : Unsigned_16;
      Slot      : Positive := 1) return PS.Source_Name
   is
      Suffix_Digit : constant Character :=
        Character'Val (Character'Pos ('0') + (Slot mod 10));
   begin
      case Vendor_ID is
         when 16#051D# =>
            return (if Slot = 1 then Make_Name ("apc-ups")
                    else Make_Name ("apc-ups-" & Suffix_Digit));
         when 16#0764# =>
            return (if Slot = 1 then Make_Name ("cyberpower-ups")
                    else Make_Name ("cyberpower-" & Suffix_Digit));
         when 16#0463# =>
            return (if Slot = 1 then Make_Name ("eaton-ups")
                    else Make_Name ("eaton-ups-" & Suffix_Digit));
         when 16#09AE# =>
            return (if Slot = 1 then Make_Name ("tripplite-ups")
                    else Make_Name ("tripplite-" & Suffix_Digit));
         when 16#050D# =>
            return (if Slot = 1 then Make_Name ("belkin-ups")
                    else Make_Name ("belkin-ups-" & Suffix_Digit));
         when others =>
            return (if Slot = 1 then Make_Name ("usb-ups")
                    else Make_Name ("usb-ups-" & Suffix_Digit));
      end case;
   end UPS_Name;

   function mAh_To_mWh (Cap_mAh, Volt_mV : PS.Quantity) return PS.Quantity is
      Product : Unsigned_64;
   begin
      if not Cap_mAh.Known or else not Volt_mV.Known or else Volt_mV.Value = 0 then
         return PS.Unknown_Quantity;
      end if;
      Product := Unsigned_64 (Cap_mAh.Value) * Unsigned_64 (Volt_mV.Value) / 1_000;
      if Product > Unsigned_64 (PS.Maximum_Quantity) then
         return PS.Unknown_Quantity;
      end if;
      return PS.Known_Quantity (PS.Quantity_Value (Product));
   end mAh_To_mWh;

   function To_Power_Source
     (Telemetry : UPS_Telemetry;
      Vendor_ID : Unsigned_16;
      Fresh     : PS.Freshness;
      Slot      : Positive := 1) return PS.Source
   is
      S : PS.Source :=
        (Kind  => PS.UPS,
         Name  => UPS_Name (Vendor_ID, Slot),
         Fresh => Fresh,
         others => <>);
      Any_Low_Known : constant Boolean :=
        Telemetry.Below_Rem_Cap_Limit /= PS.Unknown
        or else Telemetry.Rem_Time_Expired /= PS.Unknown
        or else Telemetry.Shutdown_Imminent /= PS.Unknown
        or else Telemetry.Fully_Discharged /= PS.Unknown;
      Any_Low_Set : constant Boolean :=
        Telemetry.Below_Rem_Cap_Limit = PS.Set
        or else Telemetry.Rem_Time_Expired = PS.Set
        or else Telemetry.Shutdown_Imminent = PS.Set
        or else Telemetry.Fully_Discharged = PS.Set;
      Ref_Volt : constant PS.Quantity :=
        (if Telemetry.Battery_Config_mV.Known then Telemetry.Battery_Config_mV
         else Telemetry.Battery_Voltage_mV);
   begin
      --  Mains vs On_Battery state.
      if Telemetry.AC_Present = PS.Clear then
         S.State := PS.On_Battery;
      elsif Telemetry.AC_Present = PS.Set then
         S.State := PS.Online;
      elsif Telemetry.Discharging = PS.Set then
         S.State := PS.On_Battery;
      elsif Telemetry.Charging = PS.Set or else Telemetry.Fully_Charged = PS.Set then
         S.State := PS.Online;
      else
         S.State := PS.Unknown;
      end if;

      --  Conditions.
      if Any_Low_Set then
         S.Condition.Low := PS.Set;
      elsif Any_Low_Known then
         S.Condition.Low := PS.Clear;
      end if;
      S.Condition.Replace  := Telemetry.Need_Replacement;
      S.Condition.Overload := Telemetry.Overload;

      --  Charge (per mille, 0 .. 1000).
      if Telemetry.Remaining_Capacity.Known then
         if Telemetry.Mode = Units_Percent then
            S.Charge := Per_Mille_From_Percent (Integer_64 (Telemetry.Remaining_Capacity.Value));
         elsif Telemetry.Full_Charge_Capacity.Known
           and then Telemetry.Full_Charge_Capacity.Value > 0
         then
            declare
               Scaled : constant Unsigned_64 :=
                 Unsigned_64 (Telemetry.Remaining_Capacity.Value) * PS.Whole
                 / Unsigned_64 (Telemetry.Full_Charge_Capacity.Value);
            begin
               S.Charge :=
                 (Known => True,
                  Value => PS.Per_Mille_Value (Unsigned_64'Min (PS.Whole, Scaled)));
            end;
         elsif Telemetry.Remaining_Capacity.Value <= 100 then
            S.Charge := Per_Mille_From_Percent (Integer_64 (Telemetry.Remaining_Capacity.Value));
         end if;
      end if;

      --  Energy (mWh) when reported in mWh or mAh with nominal/live voltage.
      if Telemetry.Mode = Units_mWh then
         S.Energy_Now    := Telemetry.Remaining_Capacity;
         S.Energy_Full   := Telemetry.Full_Charge_Capacity;
         S.Energy_Design := Telemetry.Design_Capacity;
      elsif Telemetry.Mode = Units_mAh then
         S.Energy_Now    := mAh_To_mWh (Telemetry.Remaining_Capacity, Ref_Volt);
         S.Energy_Full   := mAh_To_mWh (Telemetry.Full_Charge_Capacity, Ref_Volt);
         S.Energy_Design := mAh_To_mWh (Telemetry.Design_Capacity, Ref_Volt);
      end if;

      --  Runtime estimate.
      if Telemetry.Run_Time_To_Empty_S.Known
        and then (S.State = PS.On_Battery or else Telemetry.Run_Time_To_Empty_S.Value > 0)
      then
         S.Left := (Kind => PS.To_Empty, Seconds => Telemetry.Run_Time_To_Empty_S.Value);
      elsif Telemetry.Charging = PS.Set
        and then Telemetry.Avg_Time_To_Full_S.Known
        and then Telemetry.Avg_Time_To_Full_S.Value > 0
      then
         S.Left := (Kind => PS.To_Full, Seconds => Telemetry.Avg_Time_To_Full_S.Value);
      end if;

      --  Voltages, load, and active power rate.
      S.Voltage        := Telemetry.Battery_Voltage_mV;
      S.Load           := Telemetry.Percent_Load;
      S.Input_Voltage  := Telemetry.Input_Voltage_mV;
      S.Output_Voltage := Telemetry.Output_Voltage_mV;

      if Telemetry.Active_Power_mW.Known then
         S.Rate := Telemetry.Active_Power_mW;
      elsif Telemetry.Config_Power_mW.Known and then Telemetry.Percent_Load.Known then
         declare
            Est : constant Unsigned_64 :=
              Unsigned_64 (Telemetry.Config_Power_mW.Value)
              * Unsigned_64 (Telemetry.Percent_Load.Value) / PS.Whole;
         begin
            if Est <= Unsigned_64 (PS.Maximum_Quantity) then
               S.Rate := PS.Known_Quantity (PS.Quantity_Value (Est));
            end if;
         end;
      end if;

      return S;
   end To_Power_Source;

end USB_UPS_HID;
