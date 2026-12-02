pragma Ada_2022;
with Interfaces;
package body HID_I2C_Wire with SPARK_Mode is
   use type Interfaces.Unsigned_8;
   use type D.Register_Number;
   Reset_Opcode : constant D.Byte := 16#01#;
   Set_Report_Opcode : constant D.Byte := 16#03#;
   Power_Opcode : constant D.Byte := 16#08#;
   Feature_Report_Type : constant D.Byte := 16#30#;
   Extended_ID_Marker : constant D.Byte := 16#0F#;
   Awake_Value : constant D.Byte := 0;
   Sleep_Value : constant D.Byte := 1;
   Byte_Radix : constant D.Register_Number := 256;
   function Select_Register (Number : D.Register_Number) return Register_Selector is
     ([D.Byte (Number mod Byte_Radix), D.Byte (Number / Byte_Radix)]);
   function Encode_Control (Number : D.Register_Number; Kind : Control)
     return Control_Message is
      Selector : constant Register_Selector := Select_Register (Number);
   begin
      return [Selector (0), Selector (1),
        (if Kind = Sleep then Sleep_Value else Awake_Value),
        (if Kind = Reset then Reset_Opcode else Power_Opcode)];
   end Encode_Control;
   procedure Encode_Set_Feature
     (Command_Register, Data_Register : D.Register_Number;
      Request : Feature_Request;
      Buffer  : out Set_Feature_Buffer;
      Length  : out Natural)
   is
      Cmd_Reg  : constant Register_Selector := Select_Register (Command_Register);
      Data_Reg : constant Register_Selector := Select_Register (Data_Register);
      ID_Low   : constant D.Byte :=
        (if Request.Report_ID < Extended_ID_Marker then Request.Report_ID else Extended_ID_Marker);
      Data_Len : constant Natural := 2 + (if Request.Report_ID /= 0 then 1 else 0) + Request.Length;
      Pos      : Natural;
   begin
      Buffer := [others => 0];
      Pos := 1; Buffer (Pos) := Cmd_Reg (0);
      Pos := 2; Buffer (Pos) := Cmd_Reg (1);
      Pos := 3; Buffer (Pos) := Feature_Report_Type or ID_Low;
      Pos := 4; Buffer (Pos) := Set_Report_Opcode;
      if Request.Report_ID >= Extended_ID_Marker then
         Pos := Pos + 1; Buffer (Pos) := Request.Report_ID;
      end if;
      Pos := Pos + 1; Buffer (Pos) := Data_Reg (0);
      Pos := Pos + 1; Buffer (Pos) := Data_Reg (1);
      Pos := Pos + 1; Buffer (Pos) := D.Byte (Data_Len mod 256);
      Pos := Pos + 1; Buffer (Pos) := D.Byte (Data_Len / 256);
      if Request.Report_ID /= 0 then
         Pos := Pos + 1; Buffer (Pos) := Request.Report_ID;
      end if;
      for I in 1 .. Request.Length loop
         pragma Loop_Invariant (Pos = (if Request.Report_ID >= Extended_ID_Marker then 10
                                       elsif Request.Report_ID /= 0 then 9 else 8) + I - 1);
         Pos := Pos + 1;
         Buffer (Pos) := Request.Payload (I);
      end loop;
      Length := Pos;
   end Encode_Set_Feature;
   function Buffer_Capacity (Data : D.Bytes) return D.Byte_Count is
   begin
      if Data'Last < Data'First then return 0;
      elsif Data'Last - Data'First >= Natural (D.Byte_Count'Last) - 1 then
         return D.Byte_Count'Last;
      else return D.Byte_Count (Data'Last - Data'First + 1);
      end if;
   end Buffer_Capacity;
   function Inspect_Input (Data : D.Bytes; Maximum_Input : D.Byte_Count;
      Reset_Pending : Boolean) return Frame_Result is
      Result : Frame_Result;
      Length : D.Byte_Count;
      Wire_Radix : constant Positive := 256;
   begin
      if Maximum_Input < D.Length_Prefix_Bytes then
         Result.Status := Invalid_Maximum; return Result;
      end if;
      --  Compare bounds rather than converting 'Length to Natural: a legal
      --  array indexed0..Natural'Last has Natural'Last+1 elements.
      if Data'Last <= Data'First then return Result; end if;
      Length := D.Byte_Count (Data (Data'First)) +
        D.Byte_Count (Data (Data'First + 1)) * D.Byte_Count (Wire_Radix);
      Result.Declared_Length := Length;
      if Length = 0 then
         Result.Status := (if Reset_Pending then Reset_Completed else Unexpected_Reset);
      elsif Length < D.Length_Prefix_Bytes then Result.Status := Invalid_Length;
      elsif Length > Maximum_Input then Result.Status := Exceeds_Maximum;
      elsif Natural (Length) - 1 > Data'Last - Data'First then Result.Status := Truncated;
      elsif Length = D.Length_Prefix_Bytes then Result.Status := Empty_Frame;
      else
         Result.Payload_Length := Length - D.Length_Prefix_Bytes;
         Result.Status := Input_Report;
      end if;
      return Result;
   end Inspect_Input;
end HID_I2C_Wire;
