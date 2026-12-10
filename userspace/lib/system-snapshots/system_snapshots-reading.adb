------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Objects.Views;
with CCL.Typed_Values;

package body System_Snapshots.Reading is
   package Views renames CCL.Objects.Views;

   LF : constant Character := ASCII.LF;
   Decimal_Base : constant := 10;
   Maximum_Digits : constant := 3;

   --  Large value buffer kept at package level (not on the stack).
   Object : Views.Snapshot;

   function Trimmed_Last (Text : String) return Natural is
      Last : Natural := Text'Last;
   begin
      while Last >= Text'First and then Text (Last) in LF | ASCII.CR loop
         Last := Last - 1;
      end loop;
      return Last;
   end Trimmed_Last;

   procedure Parse_Current (Text : String; N : out Kept_Snapshot; Valid : out Boolean) is
      Last : constant Natural := Trimmed_Last (Text);
      Value : Natural := 0;
   begin
      N := Image_Snapshot;
      Valid := Last >= Text'First and then Last - Text'First + 1 <= Maximum_Digits
        and then (for all C of Text (Text'First .. Last) => C in '0' .. '9')
        and then (Text (Text'First) /= '0' or else Last = Text'First);
      if not Valid then
         return;
      end if;
      for C of Text (Text'First .. Last) loop
         Value := Value * Decimal_Base + (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      Valid := Value <= Maximum_Snapshots;
      if Valid then
         N := Kept_Snapshot (Value);
      end if;
   end Parse_Current;

   procedure Read_Optional_Digest
     (Text : String; Present : out Boolean; Item : out Digest; Valid : out Boolean)
   is
   begin
      Present := False;
      Item := Zero_Digest;
      if Text'Length = 0 then
         Valid := True;
         return;
      end if;
      From_Hex (Text, Item, Valid);
      Present := Valid;
   end Read_Optional_Digest;

   procedure Parse
     (Text : String; Expected : Snapshot_Number; S : out Snapshot_Value; Valid : out Boolean)
   is
      Last : constant Natural := Trimmed_Last (Text);
      Checked : CCL.Typed_Values.Check_Result;
   begin
      S := (others => <>);
      Valid := False;
      if Last < Text'First then
         return;
      end if;
      CCL.Typed_Values.Capture_Value (Schema, Root_Name, Text (Text'First .. Last), Object, Checked);
      if not Checked.Success then
         return;
      end if;
      declare
         Root : constant Views.Cursor := Views.Root (Object);
         Number : constant Unsigned_64 := Views.Scalar (Object, Views.Field (Object, Root, Number_Field)).First;
         Previous : constant Unsigned_64 := Views.Scalar (Object, Views.Field (Object, Root, Previous_Field)).First;
         Created : constant Unsigned_64 := Views.Scalar (Object, Views.Field (Object, Root, Created_At_Field)).First;
         Label_Txt : constant String := Views.Text (Object, Views.Field (Object, Root, Label_Field));
         Origin_Choice : constant Natural := Views.Alternative (Object, Views.Field (Object, Root, Origin_Field));
         Starred_Flag : constant Boolean := Views.Scalar (Object, Views.Field (Object, Root, Starred_Field)).First = 1;
         Pins : constant Views.Cursor := Views.Field (Object, Root, Pins_Field);
         Pin_Total : constant Unsigned_64 := Unsigned_64 (Views.Length (Object, Pins));
         Settings : constant Views.Cursor := Views.Field (Object, Root, Settings_Field);
         Setting_Count_Val : constant Unsigned_64 := Unsigned_64 (Views.Length (Object, Settings));
         DB_Txt : constant String := Views.Text (Object, Views.Field (Object, Root, Config_DB_Field));
         Vault_Txt : constant String := Views.Text (Object, Views.Field (Object, Root, Secrets_Vault_Field));
         Digest_OK : Boolean;
      begin
         if Number /= Unsigned_64 (Expected)
           or else Previous >= Number
           or else Pin_Total > Maximum_Pins
           or else Setting_Count_Val > Maximum_Settings
           or else not Valid_Text_Field (Label_Txt, Maximum_Label_Bytes)
           or else Origin_Choice not in 1 .. Snapshot_Origin'Pos (Snapshot_Origin'Last) + 1
         then
            return;
         end if;
         S.Number := Expected;
         S.Previous := Snapshot_Number (Previous);
         S.Created_At := Created;
         S.Label_Length := Label_Txt'Length;
         if Label_Txt'Length > 0 then
            S.Label (1 .. Label_Txt'Length) := Label_Txt;
         end if;
         S.Origin := Snapshot_Origin'Val (Origin_Choice - 1);
         S.Starred := Starred_Flag;

         for I in 1 .. Natural (Pin_Total) loop
            declare
               Element : constant Views.Cursor := Views.Element (Object, Pins, I);
               Service : constant String := Views.Text (Object, Views.Field (Object, Element, Pin_Service_Field));
               Program : constant String := Views.Text (Object, Views.Field (Object, Element, Pin_Executable_Field));
            begin
               if not Valid_Service_Name (Service) or else Pin_Of (S, Service) /= 0 then
                  return;
               end if;
               S.Count := S.Count + 1;
               S.Pins (S.Count).Length := Service'Length;
               S.Pins (S.Count).Service (1 .. Service'Length) := Service;
               From_Hex (Program, S.Pins (S.Count).Program, Digest_OK);
               if not Digest_OK then
                  return;
               end if;
            end;
         end loop;

         for I in 1 .. Natural (Setting_Count_Val) loop
            declare
               Element : constant Views.Cursor := Views.Element (Object, Settings, I);
               Key : constant String := Views.Text (Object, Views.Field (Object, Element, Setting_Key_Field));
               Val : constant String := Views.Text (Object, Views.Field (Object, Element, Setting_Value_Field));
            begin
               if not Valid_Setting_Key (Key)
                 or else not Valid_Text_Field (Val, Maximum_Value_Bytes)
                 or else Setting_Of (S, Key) /= 0
               then
                  return;
               end if;
               S.Setting_Total := S.Setting_Total + 1;
               S.Settings (S.Setting_Total).Key_Length := Key'Length;
               S.Settings (S.Setting_Total).Key (1 .. Key'Length) := Key;
               S.Settings (S.Setting_Total).Value_Length := Val'Length;
               if Val'Length > 0 then
                  S.Settings (S.Setting_Total).Value (1 .. Val'Length) := Val;
               end if;
            end;
         end loop;

         Read_Optional_Digest (DB_Txt, S.Has_Config_DB, S.Config_DB, Digest_OK);
         if not Digest_OK then
            return;
         end if;
         Read_Optional_Digest (Vault_Txt, S.Has_Secrets_Vault, S.Secrets_Vault, Digest_OK);
         if not Digest_OK then
            return;
         end if;
      end;
      Valid := True;
   end Parse;

   procedure Parse_Declarative
     (Text : String; D : out Declarative_Value; Valid : out Boolean)
   is
      Last : constant Natural := Trimmed_Last (Text);
      Checked : CCL.Typed_Values.Check_Result;
   begin
      D := (others => <>);
      Valid := False;
      if Last < Text'First then
         return;
      end if;
      CCL.Typed_Values.Capture_Value
        (Declarative_Schema, Declarative_Root_Name, Text (Text'First .. Last), Object, Checked);
      if not Checked.Success then
         return;
      end if;
      declare
         Root : constant Views.Cursor := Views.Root (Object);
         Label_Txt : constant String := Views.Text (Object, Views.Field (Object, Root, Decl_Label_Field));
         Created : constant Unsigned_64 := Views.Scalar (Object, Views.Field (Object, Root, Decl_Created_At_Field)).First;
         Pins : constant Views.Cursor := Views.Field (Object, Root, Decl_Pins_Field);
         Pin_Total : constant Unsigned_64 := Unsigned_64 (Views.Length (Object, Pins));
         Settings : constant Views.Cursor := Views.Field (Object, Root, Decl_Settings_Field);
         Setting_Count_Val : constant Unsigned_64 := Unsigned_64 (Views.Length (Object, Settings));
         Digest_OK : Boolean;
      begin
         if Pin_Total > Maximum_Pins
           or else Setting_Count_Val > Maximum_Settings
           or else not Valid_Text_Field (Label_Txt, Maximum_Label_Bytes)
         then
            return;
         end if;
         D.Created_At := Created;
         D.Label_Length := Label_Txt'Length;
         if Label_Txt'Length > 0 then
            D.Label (1 .. Label_Txt'Length) := Label_Txt;
         end if;
         for I in 1 .. Natural (Pin_Total) loop
            declare
               Element : constant Views.Cursor := Views.Element (Object, Pins, I);
               Service : constant String := Views.Text (Object, Views.Field (Object, Element, Pin_Service_Field));
               Program : constant String := Views.Text (Object, Views.Field (Object, Element, Pin_Executable_Field));
            begin
               if not Valid_Service_Name (Service) or else Pin_Of (D, Service) /= 0 then
                  return;
               end if;
               D.Count := D.Count + 1;
               D.Pins (D.Count).Length := Service'Length;
               D.Pins (D.Count).Service (1 .. Service'Length) := Service;
               From_Hex (Program, D.Pins (D.Count).Program, Digest_OK);
               if not Digest_OK then
                  return;
               end if;
            end;
         end loop;
         for I in 1 .. Natural (Setting_Count_Val) loop
            declare
               Element : constant Views.Cursor := Views.Element (Object, Settings, I);
               Key : constant String := Views.Text (Object, Views.Field (Object, Element, Setting_Key_Field));
               Val : constant String := Views.Text (Object, Views.Field (Object, Element, Setting_Value_Field));
            begin
               if not Valid_Setting_Key (Key)
                 or else not Valid_Text_Field (Val, Maximum_Value_Bytes)
                 or else Setting_Of (D, Key) /= 0
               then
                  return;
               end if;
               D.Setting_Total := D.Setting_Total + 1;
               D.Settings (D.Setting_Total).Key_Length := Key'Length;
               D.Settings (D.Setting_Total).Key (1 .. Key'Length) := Key;
               D.Settings (D.Setting_Total).Value_Length := Val'Length;
               if Val'Length > 0 then
                  D.Settings (D.Setting_Total).Value (1 .. Val'Length) := Val;
               end if;
            end;
         end loop;
      end;
      Valid := True;
   end Parse_Declarative;

   function Current_Text (N : Kept_Snapshot) return String is
      Image : constant String := Snapshot_Number'Image (N);
   begin
      return Image (Image'First + 1 .. Image'Last) & LF;
   end Current_Text;

end System_Snapshots.Reading;
