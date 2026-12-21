with CuBit.UI.Symbols;

package body CuBit.UI.Taskbar is
   use type B.Compact_Mode, DP.Taskbar_Kind, DP.Surface_Name, DP.Taskbar_Request, B.Kind, Codec.Decode_Status;

   function Snapshot (Surface : DP.Live_Surface_Name; Name : String; Badge : B.Badge)
     return DP.Taskbar_Request
   is
      R : DP.Taskbar_Request := (Surface => Surface, others => <>);
   begin
      if Name'Length = 0 then return R; end if;
      R.Length := Name'Length;
      R.Name (1 .. R.Length) := Name;
      R.Anchor := B.Anchor'Pos (Badge.Position);
      R.Fill := Badge.Fill and 16#FFFFFF#;
      R.Ink := Badge.Ink and 16#FFFFFF#;
      case Badge.Form is
         when B.None => null;
         when B.Count => R.Kind := DP.Unread; R.Value := Badge.Value; R.Limit := Badge.Limit;
         when B.Percentage =>
            R.Kind := (if Badge.Known then DP.Percent else DP.Unknown_Percent);
            R.Value := (if Badge.Known then Badge.Level else 0);
            R.Omit := Badge.Compact = B.Omit;
         when B.Dot => R.Kind := DP.Dot;
         when B.Symbol => R.Kind := DP.Symbol; R.Value := Character'Pos (Badge.Mark);
      end case;
      return R;
   end Snapshot;

   function Mark (R : DP.Taskbar_Request) return B.Badge is
      M : B.Badge;
   begin
      case R.Kind is
         when DP.Bare => M := B.No_Badge;
         when DP.Unread => M := (Form => B.Count, Value => R.Value, Limit => R.Limit, others => <>);
         when DP.Percent | DP.Unknown_Percent =>
            M := (Form => B.Percentage, Level => R.Value, Known => R.Kind = DP.Percent,
                  Compact => (if R.Omit then B.Omit else B.Beside), others => <>);
         when DP.Symbol => M := (Form => B.Symbol, Mark => Character'Val (R.Value), others => <>);
         when DP.Dot => M := (Form => B.Dot, others => <>);
      end case;
      M.Position := B.Anchor'Val (R.Anchor);
      M.Fill := R.Fill;
      M.Ink := R.Ink;
      return M;
   end Mark;

   function Window (Items : Tray; Index : Slot) return DP.Surface_Name is
     (if Items.List (Index).Owner = 0 then 0 else Items.List (Index).Data.Surface);

   procedure Remove (Items : in out Tray; Surface : DP.Surface_Name; Changed : out Boolean) is
   begin
      Changed := False;
      for I in Slot loop
         if Surface /= 0 and then Window (Items, I) = Surface then
            Items.List (I).Owner := 0;
            Changed := True;
            return;
         end if;
      end loop;
   end Remove;

   procedure Publish
     (Items : in out Tray; Item : DP.Taskbar_Request; Owner : Interfaces.Unsigned_64;
      Result : out DP.Status_Code; Changed : out Boolean)
   is
      Target : Natural := 0;
      Index : Codec.Pack_Icon_Count;
      Found : Boolean;
      Status : Codec.Decode_Status;
   begin
      Changed := False;
      Result := DP.Invalid_Request;
      if not DP.Valid_Taskbar (Item) or else Owner = 0 then return; end if;
      for I in Slot loop
         if Window (Items, I) = Item.Surface then
            if Items.List (I).Owner /= Owner then Result := DP.Denied; return; end if;
            Target := I;
            exit;
         elsif Items.List (I).Owner = Owner and then Item.Length > 0 then
            Result := DP.Resources_Exhausted;
            return;
         elsif Items.List (I).Owner = 0 and then Target = 0 then
            Target := I;
         end if;
      end loop;
      if Item.Length = 0 then
         Remove (Items, Item.Surface, Changed);
         Result := DP.Success;
         return;
      end if;
      if Target = 0 then Result := DP.Resources_Exhausted; return; end if;
      if not Items.Pack.Valid then
         Codec.Inspect_Pack (Symbols.Bytes, Items.Pack, Status);
         if Status /= Codec.OK then Result := DP.Bad_State; return; end if;
      end if;
      Codec.Find_Pack_Icon_By_Name
        (Symbols.Bytes, Items.Pack, Item.Name (1 .. Item.Length), Found, Index);
      if not Found then return; end if;
      declare
         S : Indicator renames Items.List (Target);
      begin
         Result := DP.Success;
         if S.Owner = Owner and then S.Data = Item then return; end if;
         if S.Cached /= Index then
            --  Decode before replacing the previous valid icon.
            declare
               Next : Icons.Icon_Object (Edge);
            begin
               Icons.Load_From_Pack_Index (Next, Symbols.Bytes, Items.Pack, Index, Status);
               if Status /= Codec.OK then Result := DP.Bad_State; return; end if;
               S.Icon := Next;
               S.Cached := Index;
            end;
         end if;
         S.Owner := Owner;
         S.Data := Item;
         S.Mark := Mark (Item);
         Changed := True;
      end;
   end Publish;

   function Width (Items : Tray; Index : Slot) return Natural is
     (if Items.List (Index).Owner = 0 then 0 else
        Edge + B.Extra_Width (Items.List (Index).Mark, Edge));

   function Description (Items : Tray; Index : Slot) return String is
      S : Indicator renames Items.List (Index);
   begin
      if S.Owner = 0 then return ""; end if;
      return S.Data.Name (1 .. S.Data.Length) &
        (case S.Data.Kind is
            when DP.Unread => (if S.Data.Value = 0 then "" else S.Data.Value'Image),
            when DP.Percent => S.Data.Value'Image & "%",
            when DP.Unknown_Percent => " --%",
            when DP.Symbol => " " & Character'Val (S.Data.Value),
            when DP.Dot => " (active)",
            when DP.Bare => "");
   end Description;

   procedure Draw
     (Items : in out Tray; Index : Slot; C : Canvas; X, Y : Natural; Side_Ink : Color)
   is
      S : Indicator renames Items.List (Index);
      Badge : B.Badge := S.Mark;
   begin
      if S.Owner = 0 then return; end if;
      if Badge.Form = B.Percentage then Badge.Side_Ink := Side_Ink; end if;
      Icons.Draw_Icon (C, (X, Y, Width (Items, Index), Edge), S.Icon, Badge => Badge);
   end Draw;
end CuBit.UI.Taskbar;
