-- Bounded, non-editable native combo box. Draw after surrounding content so
-- the popup is on top. Rebuild registrations after state or layout changes.
with CuBit.UI.Controls;
with CuBit.UI.Tooltips;
with CuBit.UI_Metrics;
package CuBit.UI.Combo_Boxes is
   Max_Choices : constant := 64;
   Default_Height : constant Positive := CuBit.UI_Metrics.Control_Height;
   type Text is access constant String;
   type Choice is record
      Caption : Text := null;
      Enabled : Boolean := True;
   end record;
   type Choice_List is array (Positive range 1 .. Max_Choices) of Choice;
   type Model is record
      Choices : Choice_List;
      Count : Natural range 0 .. Max_Choices := 0;
   end record;
   type Combo_State is private;
   subtype ID_Base is Positive range 1 .. Natural'Last - Max_Choices - 2;
   -- Reserve Base .. Base+66: field, choices, popup shield, popup scrollbar.
   function Choice_ID (Base : ID_Base; Index : Positive)
      return Controls.Control_ID with Pre => Index <= Max_Choices;
   function Scrollbar_ID (Base : ID_Base) return Controls.Control_ID;
   function Is_Combo_Control (Base : ID_Base; Target : Controls.Control_ID)
      return Boolean;
   function Selection (State : Combo_State) return Natural;
   function Is_Open (State : Combo_State) return Boolean;
   procedure Set_Selection (State : in out Combo_State; Definition : Model;
                            Index : Natural);
   -- Update selection after a background model rebuild without closing an
   -- open dropdown popup.
   procedure Sync_Selection (State : in out Combo_State; Definition : Model;
                             Index : Natural);
   procedure Dismiss (State : in out Combo_State);
   --  Width needed for a closed combo field to display its widest choice
   --  without truncation (UI-065.5), at least Min_Width.
   function Preferred_Width
     (Definition : Model; Min_Width : Natural := 0) return Natural;
   procedure Draw
     (C : Canvas; Map : in out Controls.Control_Map; State : Combo_State;
      Definition : Model; Base : ID_Base; Bounds : Rect; Colors : Theme;
      Focused : Boolean := False; Enabled : Boolean := True;
      Row_Height : Positive := Default_Height; Visible_Rows : Positive := 8;
      Tips : access Tooltips.Tip_Table := null);
   -- Where Draw puts the open list (empty while closed) for a field at
   -- Bounds on a canvas Canvas_Height high (and optionally Canvas_Width wide
   -- for auto-widening and right-edge flipping): damage before drawing, as
   -- Menus.Popup_Bounds.
   function Popup_Bounds
     (State : Combo_State; Definition : Model; Bounds : Rect; Canvas_Height : Natural;
      Row_Height : Positive := Default_Height; Visible_Rows : Positive := 8;
      Canvas_Width : Natural := 0) return Rect;
   type Key is (Toggle, Up, Down, Home, End_Key, Commit, Cancel, Tab_Key,
                Type_Character);
   -- Route focused input: Alt+Down/F4 -> Toggle, Enter/Space -> Commit,
   -- Escape -> Cancel. Closed arrows commit; open arrows only preview.
   -- Tab dismisses without consuming focus traversal. Letters cycle matches.
   procedure Handle_Key
     (State : in out Combo_State; Definition : Model; Event : Key;
      Changed, Handled : out Boolean; Letter : Character := ' ';
      Enabled : Boolean := True);
   -- Same retained routing contract as Menus: outside presses go here BEFORE
   -- App pointer dispatch and are consumed while open; other events follow
   -- Controls.Dispatch_Pointer/App.Apply_Pointer_Event. Target is current Hit.
   procedure Handle_Pointer
     (State : in out Combo_State; Definition : Model;
      Map : in out Controls.Control_Map; Base : ID_Base;
      Target : Controls.Control_ID; Action : Controls.Pointer_Action;
      Changed, Handled : out Boolean; Enabled : Boolean := True);
   -- A wheel step moves the popup highlight/visible page without committing.
   procedure Handle_Wheel
     (State : in out Combo_State; Definition : Model; Wheel_Delta : Integer;
      Handled : out Boolean; Enabled : Boolean := True);
private
   type Combo_State is record
      Selected, Highlighted : Natural range 0 .. Max_Choices := 0;
      Scroll_Top : Natural range 0 .. Max_Choices := 0;
      Opened, Hot, Dragging : Boolean := False;
   end record;
end CuBit.UI.Combo_Boxes;
