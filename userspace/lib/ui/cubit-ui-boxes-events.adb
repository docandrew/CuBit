------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI.Editor;
with CuBit.UI.Multiline_Edits;
with CuBit.UI.Tables;

package body CuBit.UI.Boxes.Events is
   package K   renames CuBit.Keys;
   package Ed  renames CuBit.UI.Editor;
   package MEd renames CuBit.UI.Multiline_Edits;
   package Inp renames CuBit.UI.Input;
   use type K.Key;
   use type CuBit.UI.Focus.Focus_Kind;
   use type BR.Text_Input_Access;
   use type BR.Text_Input_Lookup_Fn;
   use type BR.Multiline_Input_Access;
   use type BR.Multiline_Input_Lookup_Fn;
   use type BR.Table_Layout_Access;
   use type BR.Table_Layout_Lookup_Fn;

   procedure Encode_UTF8
     (Codepoint : Unsigned_32;
      Buf       : out String;
      Len       : out Natural)
   is
   begin
      Buf := [others => ' '];
      Len := 0;
      if Codepoint < 16#20# or else Codepoint = 16#7F# then
         return;
      elsif Codepoint <= 16#7F# then
         Buf (Buf'First) := Character'Val (Natural (Codepoint));
         Len := 1;
      elsif Codepoint <= 16#7FF# and then Buf'Length >= 2 then
         Buf (Buf'First)     := Character'Val (16#C0# + Natural (Shift_Right (Codepoint, 6)));
         Buf (Buf'First + 1) := Character'Val (16#80# + Natural (Codepoint and 16#3F#));
         Len := 2;
      elsif Codepoint <= 16#FFFF# and then Buf'Length >= 3 then
         if Codepoint in 16#D800# .. 16#DFFF# then
            return;
         end if;
         Buf (Buf'First)     := Character'Val (16#E0# + Natural (Shift_Right (Codepoint, 12)));
         Buf (Buf'First + 1) := Character'Val (16#80# + Natural (Shift_Right (Codepoint, 6) and 16#3F#));
         Buf (Buf'First + 2) := Character'Val (16#80# + Natural (Codepoint and 16#3F#));
         Len := 3;
      elsif Codepoint <= 16#10FFFF# and then Buf'Length >= 4 then
         Buf (Buf'First)     := Character'Val (16#F0# + Natural (Shift_Right (Codepoint, 18)));
         Buf (Buf'First + 1) := Character'Val (16#80# + Natural (Shift_Right (Codepoint, 12) and 16#3F#));
         Buf (Buf'First + 2) := Character'Val (16#80# + Natural (Shift_Right (Codepoint, 6) and 16#3F#));
         Buf (Buf'First + 3) := Character'Val (16#80# + Natural (Codepoint and 16#3F#));
         Len := 4;
      end if;
   end Encode_UTF8;

   procedure Handle_Single_Line_Key
     (State  : in out Ed.Edit_State;
      Key    : K.Key;
      Mods   : K.Modifier_Set;
      Hooks  : Event_Hooks;
      ID     : Ctl.Control_ID;
      Result : in out Event_Result)
   is
      Ctrl  : constant Boolean := Mods (K.Ctrl);
      Shift : constant Boolean := Mods (K.Shift);
      Chg   : Boolean := False;
   begin
      if Ctrl then
         case Key is
            when K.A =>
               Ed.Select_All (State);
               Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                          Target_ID => ID, Row_Index => 0);
               return;
            when K.C =>
               if Hooks.Clipboard_Copy /= null then
                  declare
                     Sel : constant String := Ed.Selected_Text (State);
                  begin
                     if Sel'Length > 0 then
                        Hooks.Clipboard_Copy (Sel);
                     else
                        Hooks.Clipboard_Copy (Ed.Content (State));
                     end if;
                  end;
               end if;
               Result := (Consumed => True, Needs_Repaint => False, Kind => Semantic_None,
                          Target_ID => ID, Row_Index => 0);
               return;
            when K.X =>
               if Hooks.Clipboard_Copy /= null then
                  declare
                     Sel : constant String := Ed.Selected_Text (State);
                  begin
                     if Sel'Length > 0 then
                        Hooks.Clipboard_Copy (Sel);
                        Ed.Backspace (State, Chg);
                     end if;
                  end;
               end if;
               Result := (Consumed => True, Needs_Repaint => Chg,
                          Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                          Target_ID => ID, Row_Index => 0);
               return;
            when K.V =>
               if Hooks.Clipboard_Paste /= null then
                  declare
                     Buf : String (1 .. 1_024) := [others => ' '];
                     Len : Natural := 0;
                  begin
                     Hooks.Clipboard_Paste (Buf, Len);
                     if Len > 0 then
                        --  Strip newlines for single-line fields.
                        for I in 1 .. Len loop
                           if Buf (I) = ASCII.LF or else Buf (I) = ASCII.CR then
                              Buf (I) := ' ';
                           end if;
                        end loop;
                        Ed.Insert (State, Buf (1 .. Len), Chg);
                     end if;
                  end;
               end if;
               Result := (Consumed => True, Needs_Repaint => Chg,
                          Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                          Target_ID => ID, Row_Index => 0);
               return;
            when others =>
               return;
         end case;
      end if;

      case Key is
         when K.Backspace =>
            Ed.Backspace (State, Chg);
            Result := (Consumed => True, Needs_Repaint => Chg,
                       Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                       Target_ID => ID, Row_Index => 0);
         when K.Delete =>
            Ed.Delete_Forward (State, Chg);
            Result := (Consumed => True, Needs_Repaint => Chg,
                       Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                       Target_ID => ID, Row_Index => 0);
         when K.Left =>
            Ed.Move (State, Ed.Move_Left, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Right =>
            Ed.Move (State, Ed.Move_Right, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Home =>
            Ed.Move (State, Ed.Move_Start, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.End_Key =>
            Ed.Move (State, Ed.Move_End, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Enter | K.Keypad_Enter =>
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_Submitted,
                       Target_ID => ID, Row_Index => 0);
         when K.A .. K.Z | K.Digit_0 .. K.Digit_9 | K.Space
            | K.Minus .. K.Intl_Yen | K.Keypad_0 .. K.Keypad_Decimal
            | K.Keypad_Divide .. K.Keypad_Equals =>
            --  Suppress single-key app shortcuts while typing into a text input.
            Result := (Consumed => True, Needs_Repaint => False, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when others =>
            null;
      end case;
   end Handle_Single_Line_Key;

   procedure Handle_Multiline_Key
     (State  : in out MEd.Edit_State;
      Key    : K.Key;
      Mods   : K.Modifier_Set;
      Hooks  : Event_Hooks;
      ID     : Ctl.Control_ID;
      Result : in out Event_Result)
   is
      Ctrl  : constant Boolean := Mods (K.Ctrl);
      Shift : constant Boolean := Mods (K.Shift);
      Chg   : Boolean := False;
   begin
      if Ctrl then
         case Key is
            when K.A =>
               MEd.Select_All (State);
               Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                          Target_ID => ID, Row_Index => 0);
               return;
            when K.C =>
               if Hooks.Clipboard_Copy /= null then
                  declare
                     Sel : constant String := MEd.Selected_Text (State);
                  begin
                     if Sel'Length > 0 then
                        Hooks.Clipboard_Copy (Sel);
                     else
                        Hooks.Clipboard_Copy (MEd.Content (State));
                     end if;
                  end;
               end if;
               Result := (Consumed => True, Needs_Repaint => False, Kind => Semantic_None,
                          Target_ID => ID, Row_Index => 0);
               return;
            when K.X =>
               if Hooks.Clipboard_Copy /= null then
                  declare
                     Sel : constant String := MEd.Selected_Text (State);
                  begin
                     if Sel'Length > 0 then
                        Hooks.Clipboard_Copy (Sel);
                        MEd.Backspace (State, Chg);
                     end if;
                  end;
               end if;
               Result := (Consumed => True, Needs_Repaint => Chg,
                          Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                          Target_ID => ID, Row_Index => 0);
               return;
            when K.V =>
               if Hooks.Clipboard_Paste /= null then
                  declare
                     Buf : String (1 .. 2_048) := [others => ' '];
                     Len : Natural := 0;
                  begin
                     Hooks.Clipboard_Paste (Buf, Len);
                     if Len > 0 then
                        MEd.Insert (State, Buf (1 .. Len), Chg);
                     end if;
                  end;
               end if;
               Result := (Consumed => True, Needs_Repaint => Chg,
                          Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                          Target_ID => ID, Row_Index => 0);
               return;
            when K.Enter | K.Keypad_Enter =>
               Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_Submitted,
                          Target_ID => ID, Row_Index => 0);
               return;
            when others =>
               return;
         end case;
      end if;

      case Key is
         when K.Backspace =>
            MEd.Backspace (State, Chg);
            Result := (Consumed => True, Needs_Repaint => Chg,
                       Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                       Target_ID => ID, Row_Index => 0);
         when K.Delete =>
            MEd.Delete_Forward (State, Chg);
            Result := (Consumed => True, Needs_Repaint => Chg,
                       Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                       Target_ID => ID, Row_Index => 0);
         when K.Left =>
            MEd.Move (State, MEd.Store.Move_Left, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Right =>
            MEd.Move (State, MEd.Store.Move_Right, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Up =>
            MEd.Move_Vertical (State, Down => False, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Down =>
            MEd.Move_Vertical (State, Down => True, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Home =>
            MEd.Move (State, MEd.Store.Move_Start, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.End_Key =>
            MEd.Move (State, MEd.Store.Move_End, Extend_Selection => Shift);
            Result := (Consumed => True, Needs_Repaint => True, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when K.Enter | K.Keypad_Enter =>
            MEd.Insert_Newline (State, Chg);
            Result := (Consumed => True, Needs_Repaint => Chg,
                       Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                       Target_ID => ID, Row_Index => 0);
         when K.A .. K.Z | K.Digit_0 .. K.Digit_9 | K.Space
            | K.Minus .. K.Intl_Yen | K.Keypad_0 .. K.Keypad_Decimal
            | K.Keypad_Divide .. K.Keypad_Equals =>
            Result := (Consumed => True, Needs_Repaint => False, Kind => Semantic_None,
                       Target_ID => ID, Row_Index => 0);
         when others =>
            null;
      end case;
   end Handle_Multiline_Key;

   procedure Process_Event
     (T      : Tree;
      Map    : in out Ctl.Control_Map;
      Focus  : in out CuBit.UI.Focus.Focus_State;
      Event  : CuBit.UI.Input.Input_Event;
      Hooks  : Event_Hooks;
      Result : out Event_Result)
   is
      Old_Focus : constant Ctl.Control_ID := Focus.Focused;
   begin
      Result := (others => <>);

      if Event.kind = Inp.INPUT_POINTER_DOWN then
         declare
            PX     : constant Natural := Inp.Pointer_X (Event);
            PY     : constant Natural := Inp.Pointer_Y (Event);
            Hit_ID : constant Ctl.Control_ID := Ctl.Hit (Map, PX, PY);
         begin
            if Hit_ID /= Ctl.NO_CONTROL then
               CuBit.UI.Focus.Set (Focus, Hit_ID);
               if Focus.Focused = Hit_ID then
                  if CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Text_Input
                    and then Hooks.Extras.Text_Inputs /= null
                  then
                     declare
                        Ptr : constant BR.Text_Input_Access := Hooks.Extras.Text_Inputs (Hit_ID);
                        Box : constant Rect := Ctl.Bounds (Map, Hit_ID);
                     begin
                        if Ptr /= null and then not Is_Empty (Box) then
                           declare
                              Txt : constant String := Ed.Content (Ptr.all);
                              Rel : constant Natural := Saturating_Sub (PX, Box.x + 8);
                              Off : constant Natural := UI_Text_Position_At (Txt, Rel);
                              Pos : constant Ed.Text_Position :=
                                Ed.Text_Position (Natural'Min (Txt'Length + 1, Off + 1));
                           begin
                              Ed.Place_Cursor (Ptr.all, Pos, Extend_Selection => False);
                           end;
                        end if;
                     end;
                     Result := (Consumed => True, Needs_Repaint => True,
                                Kind => Semantic_Focus_Changed, Target_ID => Hit_ID, Row_Index => 0);
                     return;
                  elsif CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Multiline_Input
                    and then Hooks.Extras.Multiline_Inputs /= null
                  then
                     declare
                        Ptr : constant BR.Multiline_Input_Access := Hooks.Extras.Multiline_Inputs (Hit_ID);
                        Box : constant Rect := Ctl.Bounds (Map, Hit_ID);
                     begin
                        if Ptr /= null and then not Is_Empty (Box) then
                           MEd.Place_Cursor
                             (Ptr.all, MEd.Position_At (Box, Ptr.all, PX, PY),
                              Extend_Selection => False);
                        end if;
                     end;
                     Result := (Consumed => True, Needs_Repaint => True,
                                Kind => Semantic_Focus_Changed, Target_ID => Hit_ID, Row_Index => 0);
                     return;
                  elsif CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Table then
                     declare
                        Row : constant Natural := BR.Table_Row_At (T, Widget_Id (Hit_ID), PX, PY);
                     begin
                        if Row > 0 then
                           Result := (Consumed => True, Needs_Repaint => True,
                                      Kind => Semantic_Selection_Changed,
                                      Target_ID => Hit_ID, Row_Index => Row);
                           return;
                        end if;
                     end;
                  end if;
               end if;
               if Focus.Focused /= Old_Focus then
                  Result.Needs_Repaint := True;
               end if;
            elsif CuBit.UI.Focus.Has_Text_Focus (Focus) then
               CuBit.UI.Focus.Clear (Focus);
               Result := (Consumed => False, Needs_Repaint => True,
                          Kind => Semantic_Focus_Changed, Target_ID => Ctl.NO_CONTROL, Row_Index => 0);
            end if;
         end;

      elsif Event.kind = Inp.INPUT_POINTER_UP then
         --  Check if a Boxes Table_View sortable header was clicked.
         declare
            PX     : constant Natural := Inp.Pointer_X (Event);
            PY     : constant Natural := Inp.Pointer_Y (Event);
            Hit_ID : constant Ctl.Control_ID := Ctl.Hit (Map, PX, PY);
         begin
            if Hit_ID /= Ctl.NO_CONTROL and then Hooks.Extras.Table_Layouts /= null then
               for N in 1 .. T.Used loop
                  if T.Nodes (N).Kind = Table_View and then not T.Nodes (N).Clipped_Out
                    and then T.Nodes (N).Id /= No_Id
                  then
                     declare
                        TID : constant Ctl.Control_ID := Ctl.Control_ID (T.Nodes (N).Id);
                        Base : constant CuBit.UI.Tables.Column_ID_Base :=
                          CuBit.UI.Tables.Column_ID_Base
                            (Natural'Max (1, Natural'Min (Natural (CuBit.UI.Tables.Column_ID_Base'Last),
                              (if T.Nodes (N).Table_Header_Id /= No_Id
                               then T.Nodes (N).Table_Header_Id
                               else T.Nodes (N).Id + 2))));
                        Lay : constant BR.Table_Layout_Access := Hooks.Extras.Table_Layouts (TID);
                        Chg : Boolean := False;
                     begin
                        if Lay /= null then
                           CuBit.UI.Tables.Handle_Header_Release (Lay.all, Map, Base, Hit_ID, Chg);
                           if Chg then
                              Result := (Consumed => True, Needs_Repaint => True,
                                         Kind => Semantic_Sort_Changed,
                                         Target_ID => TID, Row_Index => 0);
                              return;
                           end if;
                        end if;
                     end;
                  end if;
               end loop;
            end if;
         end;

      elsif Event.kind = Inp.INPUT_TEXT then
         if CuBit.UI.Focus.Has_Text_Focus (Focus) then
            declare
               CP  : constant Unsigned_32 := Unsigned_32 (Event.payload0 and 16#FFFF_FFFF#);
               Buf : String (1 .. 4);
               Len : Natural;
               Chg : Boolean := False;
               FID : constant Ctl.Control_ID := Focus.Focused;
            begin
               Encode_UTF8 (CP, Buf, Len);
               if Len > 0 then
                  if CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Text_Input
                    and then Hooks.Extras.Text_Inputs /= null
                  then
                     declare
                        Ptr : constant BR.Text_Input_Access := Hooks.Extras.Text_Inputs (FID);
                     begin
                        if Ptr /= null then
                           Ed.Insert (Ptr.all, Buf (1 .. Len), Chg);
                        end if;
                     end;
                  elsif CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Multiline_Input
                    and then Hooks.Extras.Multiline_Inputs /= null
                  then
                     declare
                        Ptr : constant BR.Multiline_Input_Access := Hooks.Extras.Multiline_Inputs (FID);
                     begin
                        if Ptr /= null then
                           MEd.Insert (Ptr.all, Buf (1 .. Len), Chg);
                        end if;
                     end;
                  end if;
               end if;
               Result := (Consumed => True, Needs_Repaint => Chg,
                          Kind => (if Chg then Semantic_Text_Changed else Semantic_None),
                          Target_ID => FID, Row_Index => 0);
            end;
         end if;

      elsif Event.kind = Inp.INPUT_KEY_DOWN then
         declare
            Key  : constant K.Key := Inp.Key_Of (Event);
            Mods : constant K.Modifier_Set := Inp.Modifiers_Of (Event);
            FID  : constant Ctl.Control_ID := Focus.Focused;
         begin
            --  Tab / Shift+Tab cycles focus deterministically in layout order.
            if Key = K.Tab and then not Mods (K.Ctrl) and then not Mods (K.Alt) then
               CuBit.UI.Focus.Move (Focus, Forward => not Mods (K.Shift));
               Result := (Consumed => True, Needs_Repaint => True,
                          Kind => Semantic_Focus_Changed,
                          Target_ID => Focus.Focused, Row_Index => 0);
               return;
            end if;

            --  Escape unfocuses active text inputs without closing the window.
            if Key = K.Escape and then CuBit.UI.Focus.Has_Text_Focus (Focus) then
               CuBit.UI.Focus.Clear (Focus);
               Result := (Consumed => True, Needs_Repaint => True,
                          Kind => Semantic_Focus_Changed,
                          Target_ID => Ctl.NO_CONTROL, Row_Index => 0);
               return;
            end if;

            --  Route editing & clipboard chords to focused text input.
            if CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Text_Input
              and then FID /= Ctl.NO_CONTROL and then Hooks.Extras.Text_Inputs /= null
            then
               declare
                  Ptr : constant BR.Text_Input_Access := Hooks.Extras.Text_Inputs (FID);
               begin
                  if Ptr /= null then
                     Handle_Single_Line_Key (Ptr.all, Key, Mods, Hooks, FID, Result);
                     return;
                  end if;
               end;
            elsif CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Multiline_Input
              and then FID /= Ctl.NO_CONTROL and then Hooks.Extras.Multiline_Inputs /= null
            then
               declare
                  Ptr : constant BR.Multiline_Input_Access := Hooks.Extras.Multiline_Inputs (FID);
               begin
                  if Ptr /= null then
                     Handle_Multiline_Key (Ptr.all, Key, Mods, Hooks, FID, Result);
                     return;
                  end if;
               end;
            elsif FID /= Ctl.NO_CONTROL
              and then CuBit.UI.Focus.Focused_Kind (Focus) = CuBit.UI.Focus.Focusable_Control
              and then (Key = K.Enter or else Key = K.Keypad_Enter or else Key = K.Space)
              and then not Mods (K.Ctrl) and then not Mods (K.Alt)
            then
               Ctl.Activate (Map, FID);
               Result := (Consumed => True, Needs_Repaint => True,
                          Kind => Semantic_Activated, Target_ID => FID, Row_Index => 0);
               return;
            end if;
         end;

      elsif Event.kind = Inp.INPUT_POINTER_WHEEL then
         --  Scroll wheel over a Multiline_Input scrolls its viewport directly.
         declare
            PX     : constant Natural := Inp.Pointer_X (Event);
            PY     : constant Natural := Inp.Pointer_Y (Event);
            Notch  : constant Integer := Inp.Pointer_Wheel_Delta (Event);
            Target : constant Widget_Id := Scroll_Target (T, PX, PY);
         begin
            if Target /= No_Id and then Notch /= 0
              and then Hooks.Extras.Multiline_Inputs /= null
            then
               declare
                  Ptr : constant BR.Multiline_Input_Access :=
                    Hooks.Extras.Multiline_Inputs (Ctl.Control_ID (Target));
               begin
                  if Ptr /= null then
                     declare
                        Step : constant Integer := (-Notch) * 3 * CuBit.UI_Metrics.Line_Height;
                        Next : constant Integer := Integer (Ptr.Scroll_Y) + Step;
                     begin
                        Ptr.Scroll_Y := (if Next > 0 then Natural (Next) else 0);
                        Result := (Consumed => True, Needs_Repaint => True,
                                   Kind => Semantic_None,
                                   Target_ID => Ctl.Control_ID (Target), Row_Index => 0);
                     end;
                  end if;
               end;
            end if;
         end;
      end if;
   end Process_Event;
end CuBit.UI.Boxes.Events;
