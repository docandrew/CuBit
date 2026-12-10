------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body System_Snapshots.Diff is

   LF : constant Character := ASCII.LF;
   Short_Hex : constant := 12;

   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Value'Image;
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Short (D : Digest) return String is
      Full : constant String := Hex (D);
   begin
      return Full (1 .. Short_Hex);
   end Short;

   function Compare (From, To : Snapshot_Value) return Snapshot_Diff is
      Result : Snapshot_Diff :=
        (From_Number => From.Number, To_Number => To.Number, others => <>);
   begin
      --  Services added or updated in To.
      for I in 1 .. To.Count loop
         declare
            Name : constant String := To.Pins (I).Service (1 .. To.Pins (I).Length);
            Before : constant Natural := Pin_Of (From, Name);
         begin
            if Before = 0 then
               Result.Service_Count := Result.Service_Count + 1;
               Result.Services (Result.Service_Count) :=
                 (Kind        => Added,
                  Service     => To.Pins (I).Service,
                  Length      => To.Pins (I).Length,
                  Old_Program => Zero_Digest,
                  New_Program => To.Pins (I).Program);
            elsif From.Pins (Before).Program /= To.Pins (I).Program then
               Result.Service_Count := Result.Service_Count + 1;
               Result.Services (Result.Service_Count) :=
                 (Kind        => Updated,
                  Service     => To.Pins (I).Service,
                  Length      => To.Pins (I).Length,
                  Old_Program => From.Pins (Before).Program,
                  New_Program => To.Pins (I).Program);
            end if;
         end;
      end loop;

      --  Services removed in To (restored to base image).
      for I in 1 .. From.Count loop
         declare
            Name : constant String := From.Pins (I).Service (1 .. From.Pins (I).Length);
         begin
            if Pin_Of (To, Name) = 0 then
               Result.Service_Count := Result.Service_Count + 1;
               Result.Services (Result.Service_Count) :=
                 (Kind        => Removed,
                  Service     => From.Pins (I).Service,
                  Length      => From.Pins (I).Length,
                  Old_Program => From.Pins (I).Program,
                  New_Program => Zero_Digest);
            end if;
         end;
      end loop;

      --  Declarative non-secret config settings added or updated in To.
      for I in 1 .. To.Setting_Total loop
         declare
            Key : constant String := To.Settings (I).Key (1 .. To.Settings (I).Key_Length);
            Before : constant Natural := Setting_Of (From, Key);
         begin
            if Before = 0 then
               Result.Setting_Count := Result.Setting_Count + 1;
               Result.Settings (Result.Setting_Count) :=
                 (Kind       => Added,
                  Key        => To.Settings (I).Key,
                  Key_Length => To.Settings (I).Key_Length,
                  Old_Value  => [others => ' '],
                  Old_Length => 0,
                  New_Value  => To.Settings (I).Value,
                  New_Length => To.Settings (I).Value_Length);
            elsif From.Settings (Before).Value_Length /= To.Settings (I).Value_Length
              or else From.Settings (Before).Value (1 .. From.Settings (Before).Value_Length)
                      /= To.Settings (I).Value (1 .. To.Settings (I).Value_Length)
            then
               Result.Setting_Count := Result.Setting_Count + 1;
               Result.Settings (Result.Setting_Count) :=
                 (Kind       => Updated,
                  Key        => To.Settings (I).Key,
                  Key_Length => To.Settings (I).Key_Length,
                  Old_Value  => From.Settings (Before).Value,
                  Old_Length => From.Settings (Before).Value_Length,
                  New_Value  => To.Settings (I).Value,
                  New_Length => To.Settings (I).Value_Length);
            end if;
         end;
      end loop;

      --  Declarative config settings removed in To.
      for I in 1 .. From.Setting_Total loop
         declare
            Key : constant String := From.Settings (I).Key (1 .. From.Settings (I).Key_Length);
         begin
            if Setting_Of (To, Key) = 0 then
               Result.Setting_Count := Result.Setting_Count + 1;
               Result.Settings (Result.Setting_Count) :=
                 (Kind       => Removed,
                  Key        => From.Settings (I).Key,
                  Key_Length => From.Settings (I).Key_Length,
                  Old_Value  => From.Settings (I).Value,
                  Old_Length => From.Settings (I).Value_Length,
                  New_Value  => [others => ' '],
                  New_Length => 0);
            end if;
         end;
      end loop;

      Result.Config_DB_Changed :=
        (From.Has_Config_DB /= To.Has_Config_DB)
        or else (From.Has_Config_DB and then From.Config_DB /= To.Config_DB);
      Result.Secrets_Vault_Changed :=
        (From.Has_Secrets_Vault /= To.Has_Secrets_Vault)
        or else (From.Has_Secrets_Vault and then From.Secrets_Vault /= To.Secrets_Vault);
      return Result;
   end Compare;

   function Format_Diff (D : Snapshot_Diff) return String is
      Header : constant String :=
        "Snapshot #" & Decimal (Unsigned_64 (D.From_Number))
        & " -> #" & Decimal (Unsigned_64 (D.To_Number)) & ":";

      function Service_Lines (I : Positive) return String is
      begin
         if I > D.Service_Count then
            return "";
         end if;
         declare
            C : Service_Change renames D.Services (I);
            Name : constant String := C.Service (1 .. C.Length);
            Line : constant String :=
              (case C.Kind is
                  when Added   => "  + service " & Name & " (base image -> " & Short (C.New_Program) & ")",
                  when Updated => "  ~ service " & Name & " (" & Short (C.Old_Program)
                                  & " -> " & Short (C.New_Program) & ")",
                  when Removed => "  - service " & Name & " (" & Short (C.Old_Program) & " -> base image)");
         begin
            return LF & Line & Service_Lines (I + 1);
         end;
      end Service_Lines;

      function Setting_Lines (I : Positive) return String is
      begin
         if I > D.Setting_Count then
            return "";
         end if;
         declare
            C : Setting_Change renames D.Settings (I);
            Key : constant String := C.Key (1 .. C.Key_Length);
            Old_V : constant String := C.Old_Value (1 .. C.Old_Length);
            New_V : constant String := C.New_Value (1 .. C.New_Length);
            Line : constant String :=
              (case C.Kind is
                  when Added   => "  + config  " & Key & " = """ & New_V & """",
                  when Updated => "  ~ config  " & Key & ": """ & Old_V & """ -> """ & New_V & """",
                  when Removed => "  - config  " & Key & " (was """ & Old_V & """)");
         begin
            return LF & Line & Setting_Lines (I + 1);
         end;
      end Setting_Lines;

      DB_Line : constant String :=
        (if D.Config_DB_Changed then LF & "  ~ config-db local SQLite snapshot updated" else "");
      Vault_Line : constant String :=
        (if D.Secrets_Vault_Changed then LF & "  ~ secrets-vault local encrypted backup updated (never exported)" else "");
   begin
      if Is_Empty (D) then
         return Header & LF & "  (no changes)";
      end if;
      return Header & Service_Lines (1) & Setting_Lines (1) & DB_Line & Vault_Line;
   end Format_Diff;

   function Summary_Line (S : Snapshot_Value; Is_Current : Boolean) return String is
      Star : constant String := (if S.Starred then " *" else "");
      Mark : constant String := (if Is_Current then " [ACTIVE]" else "");
      Name : constant String :=
        (if S.Label_Length > 0 then " """ & S.Label (1 .. S.Label_Length) & """" else "");
   begin
      return "#" & Decimal (Unsigned_64 (S.Number)) & Star & Mark & Name
        & " (" & Origin_Label (S.Origin)
        & ", " & Decimal (Unsigned_64 (S.Count)) & " pin" & (if S.Count = 1 then "" else "s")
        & ", " & Decimal (Unsigned_64 (S.Setting_Total)) & " setting" & (if S.Setting_Total = 1 then "" else "s")
        & (if S.Has_Config_DB then ", config-db" else "")
        & (if S.Has_Secrets_Vault then ", local-vault" else "")
        & ")";
   end Summary_Line;

end System_Snapshots.Diff;
