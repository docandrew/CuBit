------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body System_Snapshots is

   Digits_Hex : constant String := "0123456789abcdef";
   Quote      : constant Character := '"';
   LF         : constant Character := ASCII.LF;

   function Hex (Item : Digest) return String is
      Out_Text : String (1 .. Hex_Length);
      B : Unsigned_8;
   begin
      for I in Digest_Index loop
         B := Item (I);
         Out_Text (2 * I - 1) := Digits_Hex (Natural (B / 16) + 1);
         Out_Text (2 * I) := Digits_Hex (Natural (B mod 16) + 1);
      end loop;
      return Out_Text;
   end Hex;

   function Nibble (C : Character; Value : out Unsigned_8) return Boolean is
   begin
      if C in '0' .. '9' then
         Value := Unsigned_8 (Character'Pos (C) - Character'Pos ('0'));
         return True;
      elsif C in 'a' .. 'f' then
         Value := Unsigned_8 (Character'Pos (C) - Character'Pos ('a') + 10);
         return True;
      else
         Value := 0;
         return False;
      end if;
   end Nibble;

   procedure From_Hex (Text : String; Item : out Digest; Valid : out Boolean) is
      Hi, Lo : Unsigned_8;
   begin
      Item := Zero_Digest;
      Valid := False;
      if Text'Length /= Hex_Length then
         return;
      end if;
      for I in Digest_Index loop
         if not Nibble (Text (Text'First + 2 * (I - 1)), Hi)
           or else not Nibble (Text (Text'First + 2 * (I - 1) + 1), Lo)
         then
            Item := Zero_Digest;
            return;
         end if;
         Item (I) := Hi * 16 + Lo;
      end loop;
      Valid := True;
   end From_Hex;

   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Value'Image;
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Origin_Name (O : Snapshot_Origin) return String is
     (case O is
         when Image             => "Snapshot_Origin.Image",
         when Local_Build       => "Snapshot_Origin.Local_Build",
         when Remote_Push       => "Snapshot_Origin.Remote_Push",
         when Recorded          => "Snapshot_Origin.Recorded",
         when Rollback          => "Snapshot_Origin.Rollback",
         when Service_Revert => "Snapshot_Origin.Service_Revert",
         when Declarative    => "Snapshot_Origin.Declarative");

   function Origin_Label (O : Snapshot_Origin) return String is
     (case O is
         when Image             => "factory-image",
         when Local_Build       => "local-build",
         when Remote_Push       => "remote-push",
         when Recorded          => "recorded",
         when Rollback          => "rollback",
         when Service_Revert => "service-revert",
         when Declarative    => "declarative");

   function Valid_Text_Field (Text : String; Max_Length : Positive) return Boolean is
   begin
      if Text'Length > Max_Length then
         return False;
      end if;
      for C of Text loop
         if C < ' ' or else C > '~' or else C = Quote or else C = '\' then
            return False;
         end if;
      end loop;
      return True;
   end Valid_Text_Field;

   function Valid_Service_Name (Text : String) return Boolean is
     (Text'Length in 1 .. Maximum_Service_Name_Bytes
      and then Text (Text'First) /= '.'
      and then (for all C of Text => C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' | '_'));

   function Valid_Setting_Key (Text : String) return Boolean is
     (Text'Length in 1 .. Maximum_Key_Bytes
      and then Text (Text'First) /= '.'
      and then (for all C of Text => C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' | '_'));

   procedure Set_Label (S : in out Snapshot_Value; Text : String) is
      Len : Natural := 0;
   begin
      S.Label := [others => ' '];
      for C of Text loop
         exit when Len = Maximum_Label_Bytes;
         if C >= ' ' and then C <= '~' and then C /= Quote and then C /= '\' then
            Len := Len + 1;
            S.Label (Len) := C;
         end if;
      end loop;
      S.Label_Length := Len;
   end Set_Label;

   function Label_Text (S : Snapshot_Value) return String is
     (S.Label (1 .. S.Label_Length));

   function Pin_Of (S : Snapshot_Value; Service : String) return Natural is
   begin
      for I in 1 .. S.Count loop
         if S.Pins (I).Length = Service'Length
           and then S.Pins (I).Service (1 .. S.Pins (I).Length) = Service
         then
            return I;
         end if;
      end loop;
      return 0;
   end Pin_Of;

   function Pin_Of (D : Declarative_Value; Service : String) return Natural is
   begin
      for I in 1 .. D.Count loop
         if D.Pins (I).Length = Service'Length
           and then D.Pins (I).Service (1 .. D.Pins (I).Length) = Service
         then
            return I;
         end if;
      end loop;
      return 0;
   end Pin_Of;

   function Setting_Of (S : Snapshot_Value; Key : String) return Natural is
   begin
      for I in 1 .. S.Setting_Total loop
         if S.Settings (I).Key_Length = Key'Length
           and then S.Settings (I).Key (1 .. S.Settings (I).Key_Length) = Key
         then
            return I;
         end if;
      end loop;
      return 0;
   end Setting_Of;

   function Setting_Of (D : Declarative_Value; Key : String) return Natural is
   begin
      for I in 1 .. D.Setting_Total loop
         if D.Settings (I).Key_Length = Key'Length
           and then D.Settings (I).Key (1 .. D.Settings (I).Key_Length) = Key
         then
            return I;
         end if;
      end loop;
      return 0;
   end Setting_Of;

   procedure Put_Pin (S : in out Snapshot_Value; Service : String; Program : Digest; Added : out Boolean) is
      At_Pin : constant Natural := Pin_Of (S, Service);
   begin
      Added := False;
      if not Valid_Service_Name (Service) then
         return;
      end if;
      if At_Pin /= 0 then
         S.Pins (At_Pin).Program := Program;
         Added := True;
         return;
      end if;
      if S.Count = Maximum_Pins then
         return;
      end if;
      S.Count := S.Count + 1;
      S.Pins (S.Count).Service := [others => ' '];
      S.Pins (S.Count).Length := Service'Length;
      S.Pins (S.Count).Service (1 .. Service'Length) := Service;
      S.Pins (S.Count).Program := Program;
      Added := True;
   end Put_Pin;

   procedure Remove_Pin (S : in out Snapshot_Value; Service : String; Removed : out Boolean) is
      At_Pin : constant Natural := Pin_Of (S, Service);
   begin
      Removed := False;
      if At_Pin = 0 then
         return;
      end if;
      for I in At_Pin .. S.Count - 1 loop
         S.Pins (I) := S.Pins (I + 1);
      end loop;
      S.Pins (S.Count) := (others => <>);
      S.Count := S.Count - 1;
      Removed := True;
   end Remove_Pin;

   procedure Put_Setting (S : in out Snapshot_Value; Key, Value : String; Added : out Boolean) is
      At_Key : constant Natural := Setting_Of (S, Key);
   begin
      Added := False;
      if not Valid_Setting_Key (Key) or else not Valid_Text_Field (Value, Maximum_Value_Bytes) then
         return;
      end if;
      if At_Key /= 0 then
         S.Settings (At_Key).Value := [others => ' '];
         S.Settings (At_Key).Value_Length := Value'Length;
         S.Settings (At_Key).Value (1 .. Value'Length) := Value;
         Added := True;
         return;
      end if;
      if S.Setting_Total = Maximum_Settings then
         return;
      end if;
      S.Setting_Total := S.Setting_Total + 1;
      S.Settings (S.Setting_Total) := (others => <>);
      S.Settings (S.Setting_Total).Key_Length := Key'Length;
      S.Settings (S.Setting_Total).Key (1 .. Key'Length) := Key;
      S.Settings (S.Setting_Total).Value_Length := Value'Length;
      S.Settings (S.Setting_Total).Value (1 .. Value'Length) := Value;
      Added := True;
   end Put_Setting;

   function Format_Pins (Pins : Pin_Array; Count : Pin_Count; Multiline : Boolean) return String is
      function Pins_From (I : Positive) return String is
      begin
         if I > Count then
            return "";
         end if;
         declare
            Sep : constant String :=
              (if Multiline then (if I > 1 then LF & "    " else "")
               else (if I > 1 then " " else ""));
            Item : constant String :=
              Sep & "(Service_Pin service => " & Quote &
              Pins (I).Service (1 .. Pins (I).Length) & Quote &
              " executable => " & Quote & Hex (Pins (I).Program) & Quote & ")";
         begin
            return Item & Pins_From (I + 1);
         end;
      end Pins_From;
   begin
      if Count = 0 then
         return "(list-of Service_Pin)";
      elsif Multiline then
         return "[" & LF & "    " & Pins_From (1) & "]";
      else
         return "[" & Pins_From (1) & "]";
      end if;
   end Format_Pins;

   function Format_Settings (Items : Setting_Array; Count : Setting_Count; Multiline : Boolean) return String is
      function Items_From (I : Positive) return String is
      begin
         if I > Count then
            return "";
         end if;
         declare
            Sep : constant String :=
              (if Multiline then (if I > 1 then LF & "    " else "")
               else (if I > 1 then " " else ""));
            Item : constant String :=
              Sep & "(Config_Setting key => " & Quote &
              Items (I).Key (1 .. Items (I).Key_Length) & Quote &
              " value => " & Quote &
              Items (I).Value (1 .. Items (I).Value_Length) & Quote & ")";
         begin
            return Item & Items_From (I + 1);
         end;
      end Items_From;
   begin
      if Count = 0 then
         return "(list-of Config_Setting)";
      elsif Multiline then
         return "[" & LF & "    " & Items_From (1) & "]";
      else
         return "[" & Items_From (1) & "]";
      end if;
   end Format_Settings;

   function Record_Text (S : Snapshot_Value) return String is
      DB_Text : constant String := (if S.Has_Config_DB then Hex (S.Config_DB) else "");
      Vault_Text : constant String := (if S.Has_Secrets_Vault then Hex (S.Secrets_Vault) else "");
   begin
      return "(System_Snapshot number => " & Decimal (Unsigned_64 (S.Number))
        & " previous => " & Decimal (Unsigned_64 (S.Previous))
        & " created_at => " & Decimal (S.Created_At)
        & " label => " & Quote & S.Label (1 .. S.Label_Length) & Quote
        & " origin => " & Origin_Name (S.Origin)
        & " starred => " & (if S.Starred then "true" else "false")
        & " pins => " & Format_Pins (S.Pins, S.Count, Multiline => False)
        & " settings => " & Format_Settings (S.Settings, S.Setting_Total, Multiline => False)
        & " config_db => " & Quote & DB_Text & Quote
        & " secrets_vault => " & Quote & Vault_Text & Quote & ")";
   end Record_Text;

   function To_Declarative (S : Snapshot_Value) return Declarative_Value is
   begin
      return
        (Created_At    => S.Created_At,
         Label         => S.Label,
         Label_Length  => S.Label_Length,
         Count         => S.Count,
         Pins          => S.Pins,
         Setting_Total => S.Setting_Total,
         Settings      => S.Settings);
   end To_Declarative;

   function Export_Declarative (D : Declarative_Value) return String is
   begin
      return "(Declarative_System" & LF
        & "  label => " & Quote & D.Label (1 .. D.Label_Length) & Quote & LF
        & "  created_at => " & Decimal (D.Created_At) & LF
        & "  pins => " & Format_Pins (D.Pins, D.Count, Multiline => True) & LF
        & "  settings => " & Format_Settings (D.Settings, D.Setting_Total, Multiline => True) & ")" & LF;
   end Export_Declarative;

   function Export_Declarative (S : Snapshot_Value) return String is
     (Export_Declarative (To_Declarative (S)));

   function From_Declarative
     (D : Declarative_Value; Number, Previous : Snapshot_Number; Now : Unsigned_64) return Snapshot_Value
   is
   begin
      return
        (Number            => Number,
         Previous          => Previous,
         Created_At        => (if Now /= 0 then Now else D.Created_At),
         Label             => D.Label,
         Label_Length      => D.Label_Length,
         Origin            => Declarative,
         Starred           => False,
         Count             => D.Count,
         Pins              => D.Pins,
         Setting_Total     => D.Setting_Total,
         Settings          => D.Settings,
         Has_Config_DB     => False,
         Config_DB         => Zero_Digest,
         Has_Secrets_Vault => False,
         Secrets_Vault     => Zero_Digest);
   end From_Declarative;

   function Revert_Service
     (Current, Target : Snapshot_Value; Service : String;
      New_Number : Snapshot_Number; Now : Unsigned_64) return Snapshot_Value
   is
      Result : Snapshot_Value := Current;
      In_Target : constant Natural := Pin_Of (Target, Service);
      OK : Boolean;
   begin
      Result.Number := New_Number;
      Result.Previous := Current.Number;
      Result.Created_At := Now;
      Result.Origin := Service_Revert;
      Result.Starred := False;
      Set_Label (Result, "Reverted " & Service & " to snapshot #" & Decimal (Unsigned_64 (Target.Number)));
      if In_Target = 0 then
         Remove_Pin (Result, Service, OK);
      else
         Put_Pin (Result, Service, Target.Pins (In_Target).Program, OK);
      end if;
      return Result;
   end Revert_Service;

end System_Snapshots;
