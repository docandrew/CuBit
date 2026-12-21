with Interfaces; use Interfaces;
with CuBit.UI.Symbols;
with CuBit.UI_Metrics;

package body CCL_Icon_View is
   use type Codec.Decode_Status;
   use type B.Kind;
   use type CCL.Host_Values.Value_Kind;
   package Icons renames CuBit.UI.Icons;

   procedure Apply
     (Item : in out Model; Op : CCL.UI_Icons.Operation;
      Argument : CCL.Host_Values.Value; Accepted : out Boolean)
   is
      use CCL.UI_Icons;
      Next : Settings := Item.Current;
      N : constant Integer_64 :=
        (if Argument.Kind = CCL.Host_Values.Integer_Value then Argument.Integer else 0);
      Text : constant String :=
        (if Argument.Kind = CCL.Host_Values.Text_Value then
           Argument.Content.Data (1 .. Argument.Content.Length) else "");
      Status : Codec.Decode_Status;
      Found : Boolean;
      --  Style belongs to the slot and survives a change of badge kind.
      procedure Set_Mark (Mark : B.Badge) is
      begin
         Next.Mark := Mark;
         Next.Mark.Position := Item.Current.Mark.Position;
         Next.Mark.Fill := Item.Current.Mark.Fill;
         Next.Mark.Ink := Item.Current.Mark.Ink;
      end Set_Mark;
   begin
      Accepted := False;
      if Argument.Kind /= Argument_Kind (Op) or else
        (Op not in Set_Icon | Clear_Icon and then Next.Index = 0)
      then
         return;
      end if;
      case Op is
         when Set_Icon =>
            if Text'Length not in 1 .. Codec.Pack_Name_Max then return; end if;
            if not Item.Pack.Valid then
               Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Item.Pack, Status);
               if Status /= Codec.OK then return; end if;
            end if;
            Codec.Find_Pack_Icon_By_Name (CuBit.UI.Symbols.Bytes, Item.Pack, Text, Found, Next.Index);
            if not Found then return; end if;
            if Next.Index /= Item.Current.Index then
               Next := (Index => Next.Index, others => <>);
            end if;
         when Clear_Icon =>
            Next := (others => <>);
         when Set_Size =>
            if N not in Integer_64 (Icon_Edge'First) .. Integer_64 (Icon_Edge'Last) then return; end if;
            Next.Edge := Natural (N);
         when Set_Count =>
            if N not in 0 .. Integer_64 (Natural'Last) then return; end if;
            Set_Mark ((Form => B.Count, Value => Natural (N), Limit => Next.Limit, others => <>));
         when Set_Percent | Unknown_Percent =>
            if N not in 0 .. 100 then return; end if;
            Set_Mark ((Form => B.Percentage, Level => Natural (N), Known => Op = Set_Percent,
                       Compact => Next.Compact, others => <>));
         when Set_Symbol =>
            if Text'Length /= 1 or else Text (Text'First) not in '!' .. '~' then return; end if;
            Set_Mark ((Form => B.Symbol, Mark => Text (Text'First), others => <>));
         when Show_Dot => Set_Mark ((Form => B.Dot, others => <>));
         when Clear_Badge => Set_Mark (B.No_Badge);
         when Set_Position =>
            if Text = "top-left" then Next.Mark.Position := B.Top_Left;
            elsif Text = "top-right" then Next.Mark.Position := B.Top_Right;
            elsif Text = "bottom-left" then Next.Mark.Position := B.Bottom_Left;
            elsif Text = "bottom-right" then Next.Mark.Position := B.Bottom_Right;
            elsif Text = "center" then Next.Mark.Position := B.Center;
            else return;
            end if;
         when Set_Compact =>
            if Text = "beside" then Next.Compact := B.Beside;
            elsif Text = "omit" then Next.Compact := B.Omit;
            else return;
            end if;
            if Next.Mark.Form = B.Percentage then Next.Mark.Compact := Next.Compact; end if;
         when Set_Limit =>
            if N not in 1 .. 99 then return; end if;
            Next.Limit := Natural (N);
            if Next.Mark.Form = B.Count then Next.Mark.Limit := Next.Limit; end if;
         when Set_Effect =>
            if Text = "none" then Next.Effect.Mode := FX.None;
            elsif Text = "outline" then Next.Effect.Mode := FX.Outline;
            elsif Text = "aura" then Next.Effect.Mode := FX.Aura;
            elsif Text = "shadow" then Next.Effect.Mode := FX.Shadow;
            else return;
            end if;
         when Set_Effect_Ink =>
            if N not in 0 .. 16#FF_FFFF# then return; end if;
            Next.Effect.Ink := CuBit.UI.Color (N);
         when Set_Effect_Opacity =>
            if N not in 0 .. 255 then return; end if;
            Next.Effect.Opacity := Unsigned_8 (N);
         when Set_Ribbon =>
            if not R.Valid (Text) then return; end if;
            Next.Legend := [others => ' '];
            Next.Length := Text'Length;
            Next.Legend (1 .. Next.Length) := Text;
         when Set_Ribbon_Fill =>
            if N not in 0 .. 16#FF_FFFF# then return; end if;
            Next.Ribbon_Fill := CuBit.UI.Color (N);
         when Set_Ribbon_Position =>
            if Text = "top" then Next.Placement := R.Top;
            elsif Text = "middle" then Next.Placement := R.Middle;
            elsif Text = "bottom" then Next.Placement := R.Bottom;
            else return;
            end if;
         when Clear_Ribbon =>
            Next.Length := 0;
            Next.Legend := [others => ' '];
         when Set_Fill | Set_Ink | Set_Side_Ink =>
            if N not in 0 .. 16#FF_FFFF# then return; end if;
            if Op = Set_Fill then Next.Mark.Fill := CuBit.UI.Color (N);
            elsif Op = Set_Ink then Next.Mark.Ink := CuBit.UI.Color (N);
            else
               Next.Side_Ink := CuBit.UI.Color (N);
               Next.Custom_Ink := True;
            end if;
      end case;
      Accepted := True;
      if Item.Current /= Next then
         Item.Current := Next;
         Item.Dirty := True;
      end if;
   end Apply;

   function Padding (Item : Model) return Natural is
     (Natural'Max (CuBit.UI_Metrics.Space_M, FX.Padding (Item.Current.Edge, Item.Current.Effect.Mode)));

   function Width (Item : Model) return Natural is
     (if Item.Current.Index = 0 then 0 else
        2 * Padding (Item) + Item.Current.Edge + B.Extra_Width (Item.Current.Mark, Item.Current.Edge));

   procedure Draw
     (Item : in out Model; C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect; Colors : CuBit.UI.Theme)
   is
      State : Settings renames Item.Current;
      Mark : B.Badge := State.Mark;
      Status : Codec.Decode_Status;
   begin
      Item.Dirty := False;
      if State.Index = 0 or else Bounds.w < Width (Item) or else Bounds.h < State.Edge
        or else CuBit.UI.Is_Empty (CuBit.UI.Clamp_Rect (C, Bounds))
      then
         return;
      end if;
      if Item.Cached /= State.Index then
         Icons.Load_From_Pack_Index (Item.Icon, CuBit.UI.Symbols.Bytes, Item.Pack, State.Index, Status);
         if Status /= Codec.OK then
            Item.Cached := 0;
            return;
         end if;
         Item.Cached := State.Index;
      end if;
      if Mark.Form = B.Percentage then
         Mark.Side_Ink := (if State.Custom_Ink then State.Side_Ink else Colors.text);
      end if;
      FX.Draw_Icon
        (CuBit.UI.With_Clip (C, Bounds),
         (Bounds.x + Padding (Item), Bounds.y + (Bounds.h - State.Edge) / 2,
          State.Edge + B.Extra_Width (Mark, State.Edge), State.Edge),
         Item.Icon, Item.Selection, State.Effect, Badge => Mark,
         Ribbon => R.Make (State.Legend (1 .. State.Length), State.Ribbon_Fill, State.Placement));
   end Draw;
end CCL_Icon_View;
