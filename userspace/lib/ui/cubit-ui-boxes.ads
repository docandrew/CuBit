------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Layout containers (UI-033): rows, columns, grids, scroll panes, splits,
--  and chrome-bearing containers (toolbars, sections, panels, cards, modals)
--  that size themselves from their content, nest, and share out a window's
--  space by resize policy, so an app never places a widget at a pixel
--  rectangle.
--
--  @description
--  An app describes its window as a tree each time it needs the geometry
--  (drawing, hit testing): containers (Begin_App_Shell, Begin_Toolbar,
--  Begin_Section, Begin_Panel, Begin_Card, Begin_Modal, Begin_Scroll,
--  Begin_Split, Begin_Row, Begin_Column, Begin_Grid .. End_Box) and leaves
--  (labels, wrapping labels, buttons, tabs, badges, key-value rows,
--  checkboxes, separators, status bars, blocks for anything the app draws
--  itself, glue, gaps). Every leaf reports a minimum and a preferred size
--  from its content, text measured with the real UI font
--  (CuBit.UI.UI_Text_Width); each axis has a policy, Fixed, Preferred or
--  Expanding, with a stretch factor (Box_Distribution). Containers report
--  their own minimum and preferred size upward. Arrange then lays the tree
--  out in two passes, as Haiku's Layout Kit, Qt and CSS do for
--  height-for-width: widths first (top-down from the window's width), then
--  heights, which a wrapping label knows only once its width is known.
--
--  Scroll_Box containers measure their inner content naturally, reserve a
--  vertical scrollbar and reflow wrapping text automatically only when
--  content overflows the viewport, translate descendant coordinates by the
--  clamped scroll offset, and clip pointer hit testing to the viewport.
--
--  Spacing and margins come from CuBit.UI_Metrics. Widgets are found by
--  their Id (the app's own numbering, e.g. a control enumeration's 'Pos):
--  Bounds and Hit, never pixel constants, so tests address widgets by
--  identity too. For automatic Machined Alloy rendering and CuBit.UI.Controls
--  wiring, pair this package with CuBit.UI.Boxes.Render.
--
--  Proved (Box_Distribution, level 2): within a box no two children
--  overlap, each gets at least its minimum, a non-expanding child at most
--  its preferred size, and they stay inside the box whenever the minimums
--  fit; otherwise Fits is False and the window's Minimum_Size is what
--  avoids it. Tested (tests/ui-layout): the tree passes, wrapping, grids,
--  scroll panes, splits, chrome insets, and modal auto-sizing.
--
--  A tree holds Capacity nodes and Text_Capacity characters of label text,
--  both chosen by the app from its content (Text_Needed helps); adding past
--  either is refused and reported by Overflowed, never a silent cut.
------------------------------------------------------------------------------
with Box_Distribution;
with CuBit.Keys;
with CuBit.Locale;
with CuBit.UI_Metrics;

package CuBit.UI.Boxes is
   package BD renames Box_Distribution;
   subtype Extent is BD.Extent;
   subtype Size_Hint is BD.Size_Hint;
   subtype Policy is BD.Policy;
   Fixed     : constant Policy := BD.Fixed;
   Preferred : constant Policy := BD.Preferred;
   Expanding : constant Policy := BD.Expanding;

   function Fixed_Hint (Length : Extent) return Size_Hint is
     (BD.Fixed_Hint (Length));
   function Expand_Hint
     (Minimum : Extent := 0; Preferred : Extent := 0;
      Stretch : BD.Stretch_Factor := 1) return Size_Hint is
     ((Minimum => Minimum, Preferred => Natural'Max (Minimum, Preferred),
       Kind => Expanding, Stretch => Stretch));

   --  Named ceilings on one tree.
   MAXIMUM_NODES : constant := 4_096;
   MAXIMUM_TEXT  : constant := 65_536;
   subtype Node_Count is Natural range 0 .. MAXIMUM_NODES;
   subtype Text_Count is Natural range 0 .. MAXIMUM_TEXT;

   --  An app's name for a widget; No_Id names none.
   subtype Widget_Id is Natural;
   No_Id : constant Widget_Id := 0;

   --  Code_Text: the monospace face (Code_Text_Width), e.g. a pairing code.
   type Text_Style is (Body_Text, Muted_Text, Heading_Text, Code_Text);

   --  Where a child sits across its container when it does not fill it.
   type Alignment is (Align_Start, Align_Center, Align_End);

   --  Visual chrome drawn around a container by CuBit.UI.Boxes.Render.
   type Chrome_Kind is
     (No_Chrome,
      Toolbar_Chrome,
      Panel_Chrome,
      Sunken_Chrome,
      Section_Chrome,
      Status_Chrome,
      Modal_Chrome,
      Card_Chrome);

   --  Semantic badge and button tones (parallel to CuBit.UI.Widgets / Keycaps).
   type Badge_Tone is (Badge_Neutral, Badge_Good, Badge_Danger);
   type Button_Tone is (Button_Normal, Button_Accent, Button_Danger, Button_Quiet);

   --  A wrapping label is never narrower than this (or its longest word,
   --  or its whole text if shorter): about a dozen words per line.
   Wrap_Minimum_Width : constant := 12 * CuBit.UI_Metrics.Base_Em;
   --  ... and prefers lines no longer than this (a comfortable measure,
   --  about 60 characters), wider only when the window gives it room.
   Wrap_Preferred_Width : constant := 36 * CuBit.UI_Metrics.Base_Em;
   --  A button: its label with its insets (BUTTON_TEXT_INSET, a tab's
   --  TAB_TEXT_LEFT and TAB_TEXT_INSET) and Space_XS of air each side,
   --  never narrower than Button_Minimum_Width; one control high.
   Button_Minimum_Width : constant := 4 * CuBit.UI_Metrics.Base_Em;
   --  Vertical scrollbar track width reserved automatically by Scroll_Box.
   Scrollbar_Track_Width : constant Extent := CuBit.UI_Metrics.Glyph_Box + 2;
   --  Standard hit target for CuBit.UI.Context_Help.Button (30x30).
   Context_Help_Target_Size : constant Extent := 30;

   --  How a container grows along an axis: as its children say (it expands
   --  when one of them does), never past its preferred size (a sidebar of
   --  filling buttons), or always (a page that takes what the window has).
   type Growth is (From_Content, Shrink_Wrap, Fill);

   type Size is record
      Width, Height : Natural := 0;
   end record;

   type Tree (Capacity : Node_Count; Text_Capacity : Text_Count) is private;

   --  Writing direction for automatic horizontal RTL mirroring of Row_Box
   --  containers and cross-axis start/end alignment (default: Direction_LTR).
   procedure Set_Direction (T : in out Tree; Dir : CuBit.Locale.Writing_Direction);
   function Direction_Of (T : Tree) return CuBit.Locale.Writing_Direction;

   --  Start describing a new layout (an empty tree).
   procedure Clear (T : in out Tree);

   --  Pure layout containers. A row lays its children left to right, a column
   --  top to bottom, a grid fills Columns columns row by row. Spacing is
   --  between children (a grid: between columns; Row_Spacing between its
   --  rows); Margin around them all. Align places children that do not fill
   --  the cross axis. Every Begin_* is closed by one End_Box.
   procedure Begin_Row
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_M; Margin : Extent := 0;
      Align : Alignment := Align_Center;
      Width_Growth, Height_Growth : Growth := From_Content);
   procedure Begin_Column
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_S; Margin : Extent := 0;
      Align : Alignment := Align_Start;
      Width_Growth, Height_Growth : Growth := From_Content);
   procedure Begin_Grid
     (T : in out Tree; Columns : Positive; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_L;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_XS; Margin : Extent := 0;
      Width_Growth, Height_Growth : Growth := From_Content);

   --  Semantic Machined Alloy chrome containers: layout + visual chrome +
   --  canonical CuBit.UI_Metrics insets as one unit. Every Begin_* is closed
   --  by End_Box.
   procedure Begin_App_Shell
     (T : in out Tree; Id : Widget_Id := No_Id;
      Margin : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_S);
   procedure Begin_Toolbar
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Pad_X : Extent := CuBit.UI_Metrics.Space_M;
      Pad_Y : Extent := CuBit.UI_Metrics.Space_S + 1);
   procedure Begin_Section
     (T : in out Tree; Title : String; Id : Widget_Id := No_Id;
      Padding : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Width_Growth : Growth := Fill; Height_Growth : Growth := From_Content);
   procedure Begin_Panel
     (T : in out Tree; Id : Widget_Id := No_Id;
      Sunken : Boolean := False;
      Padding : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Width_Growth : Growth := Fill; Height_Growth : Growth := From_Content);
   procedure Begin_Card
     (T : in out Tree; Id : Widget_Id := No_Id;
      Selected : Boolean := False;
      Padding : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Width_Growth : Growth := Fill; Height_Growth : Growth := From_Content);
   procedure Begin_Modal
     (T : in out Tree; Title : String; Id : Widget_Id := No_Id;
      Danger : Boolean := False;
      Padding : Extent := CuBit.UI_Metrics.Space_L;
      Spacing : Extent := CuBit.UI_Metrics.Space_M;
      Min_Width : Extent := 320);

   --  Auto-scrolling vertical container: lays children out at natural height,
   --  automatically reserves a scrollbar and reflows wrapping text only when
   --  content exceeds the viewport, shifts child bounds by the clamped scroll
   --  offset, and clips Hit() to the viewport.
   procedure Begin_Scroll
     (T : in out Tree; Id : Widget_Id;
      Scroll_Y : Natural := 0;
      Min_Height : Extent := 4 * CuBit.UI_Metrics.Default_Row_Height;
      Padding : Extent := CuBit.UI_Metrics.Space_S;
      Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Sunken : Boolean := False;
      Width_Growth : Growth := Fill; Height_Growth : Growth := Fill);

   --  Two-child resizable split container (Vertical => True places children
   --  side by side with a vertical divider; False stacks them top/bottom).
   procedure Begin_Split
     (T : in out Tree; Id : Widget_Id;
      Position : Natural;
      Vertical : Boolean := True;
      Min_First : Extent := 120;
      Min_Second : Extent := 120;
      Divider_Size : Extent := 6;
      Width_Growth : Growth := Fill; Height_Growth : Growth := Fill);

   --  Height-for-width wrapping horizontal container: packs children left-to-
   --  right (or right-to-left in RTL) and wraps onto new lines cleanly when
   --  available width is narrower than the row's preferred width. Ideal for
   --  radio button groups, chip clusters, and responsive action bars.
   procedure Begin_Flow_Row
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_M;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Margin : Extent := 0;
      Align : Alignment := Align_Center;
      Trailing : Boolean := False;
      Width_Growth : Growth := Fill;
      Height_Growth : Growth := From_Content);

   --  Responsive action bar (right-aligned Flow_Row by default) for modal
   --  footers and explicit Apply/Revert strips.
   procedure Begin_Action_Bar
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Trailing : Boolean := True);

   --  Machined Alloy two-column Precision Form: automatically computes one
   --  shared label-column spine across all direct Form_Row children so every
   --  control aligns cleanly without magic pixel offsets or label truncation.
   procedure Begin_Form
     (T : in out Tree; Id : Widget_Id := No_Id;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Label_Gap : Extent := CuBit.UI_Metrics.Space_L;
      Min_Label_Width : Extent := 0;
      Margin : Extent := 0;
      Width_Growth : Growth := Fill;
      Height_Growth : Growth := From_Content);

   --  One labeled row inside a Form: places Label in the shared left column
   --  and lays its child controls (plus optional Add_Context_Help) horizontally
   --  in the right column.
   procedure Begin_Form_Row
     (T : in out Tree; Label : String;
      Id : Widget_Id := No_Id;
      Label_Style : Text_Style := Body_Text;
      Spacing : Extent := CuBit.UI_Metrics.Space_S);

   procedure End_Box (T : in out Tree);

   --  Leaves.
   --  One line of text. Fill => True lets it expand and elide cleanly inside
   --  narrow rows rather than forcing the container wider than its window.
   procedure Add_Label
     (T : in out Tree; Text : String; Style : Text_Style := Body_Text;
      Id : Widget_Id := No_Id; Fill : Boolean := False);
   --  Text that wraps at spaces to the width it is given (a word longer
   --  than a line breaks between characters); as tall as its lines.
   procedure Add_Wrapping_Label
     (T : in out Tree; Text : String; Style : Text_Style := Body_Text; Id : Widget_Id := No_Id);
   --  A push button sized from its label (plus optional Shortcut keycap width).
   --  Fill: as wide as its column allows (sidebar tabs), otherwise its own width.
   procedure Add_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Hint_Width : Extent := 0);
   --  A tab (Draw_Tab) sized from its label, as wide as its column allows.
   procedure Add_Tab (T : in out Tree; Label : String; Id : Widget_Id);
   --  Machined status chip sized from its text (matches Widgets.Badge_Width).
   procedure Add_Badge
     (T : in out Tree; Text : String; Tone : Badge_Tone := Badge_Neutral;
      Id : Widget_Id := No_Id);
   --  Aligned key/value inspection row (Key_Width => 0 uses proportional split).
   procedure Add_Key_Value
     (T : in out Tree; Key, Value : String;
      Key_Width : Extent := 0; Muted : Boolean := False;
      Id : Widget_Id := No_Id);
   --  Checkbox and radio button with auto-sized caption.
   procedure Add_Checkbox
     (T : in out Tree; Label : String; Checked : Boolean; Id : Widget_Id;
      Enabled : Boolean := True);
   procedure Add_Radio
     (T : in out Tree; Label : String; Selected : Boolean; Id : Widget_Id;
      Enabled : Boolean := True);
   --  Unified 3D-beveled value spinner (uses consecutive IDs: Id = down, Id + 1 = up).
   procedure Add_Spinner
     (T : in out Tree; Value_Text : String; Id : Widget_Id;
      Can_Down : Boolean := True; Can_Up : Boolean := True;
      Enabled : Boolean := True;
      Width : Extent := 148;
      Accessible_Name : String := "");
   --  Horizontal slider for continuous or stepped numeric values.
   procedure Add_Slider
     (T : in out Tree; Value, Min_Value, Max_Value : Natural; Id : Widget_Id;
      Enabled : Boolean := True;
      Min_Width : Extent := 120; Pref_Width : Extent := 180;
      Fill : Boolean := False;
      Accessible_Name : String := "");
   --  Single-line text input field.
   procedure Add_Text_Field
     (T : in out Tree; Text : String; Id : Widget_Id;
      Enabled : Boolean := True;
      Min_Width : Extent := 120; Pref_Width : Extent := 220;
      Fill : Boolean := True;
      Accessible_Name : String := "");
   --  3D-beveled segmented selector; Options is pipe-separated (e.g. "Fill|Fit|Center")
   --  and reserves consecutive IDs First_Id .. First_Id + Count - 1.
   procedure Add_Segmented
     (T : in out Tree; Options : String; Selected_Index : Natural; First_Id : Widget_Id;
      Enabled : Boolean := True);
   --  UI-066.2: 3D-beveled LED toggle button (retained click dispatch).
   procedure Add_Toggle_Button
     (T : in out Tree; Label : String; Active : Boolean; Id : Widget_Id;
      Fill : Boolean := False;
      Enabled : Boolean := True;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Hint_Width : Extent := 0);
   --  UI-066.2: Declarative horizontal tab strip; Tabs is pipe-separated
   --  (e.g. "Tasks|Library|Playground") reserving First_Id .. First_Id + Count - 1.
   procedure Add_Tab_Strip
     (T : in out Tree; Tabs : String; Selected_Index : Natural; First_Id : Widget_Id;
      Enabled : Boolean := True;
      Fill : Boolean := True);
   --  UI-066.2: First-class single-line text input bound to CuBit.UI.Editor.Edit_State
   --  via Render_Extras.Text_Inputs, with gray placeholder and automatic focus/editing.
   procedure Add_Text_Input
     (T : in out Tree; Placeholder : String; Id : Widget_Id;
      Enabled : Boolean := True;
      Min_Width : Extent := 120; Pref_Width : Extent := 220;
      Fill : Boolean := True;
      Accessible_Name : String := "");
   --  UI-066.2: First-class word-wrapping multi-line text input bound to
   --  CuBit.UI.Multiline_Edits.Edit_State via Render_Extras.Multiline_Inputs.
   procedure Add_Multiline_Input
     (T : in out Tree; Placeholder : String; Id : Widget_Id;
      Min_Height : Extent := 72; Pref_Height : Extent := 110;
      Enabled : Boolean := True;
      Fill_Height : Boolean := True;
      Accessible_Name : String := "");
   --  UI-066.2: First-class virtualized/scrollable table wrapping CuBit.UI.Tables
   --  via Render_Extras.Tables (sortable headers, draggable dividers, wheel scroll).
   procedure Add_Table
     (T : in out Tree; Id : Widget_Id;
      Row_Count : Natural;
      Selected_Row : Natural := 0;
      Scroll_Row : Natural := 0;
      Row_Height : Extent := CuBit.UI_Metrics.Default_Row_Height;
      Min_Height : Extent := 120;
      Header_Base_Id : Widget_Id := No_Id;
      Scrollbar_Id : Widget_Id := No_Id;
      Fill : Boolean := True);
   --  3D-beveled button carrying a cached CVIF icon slot (rendered via Boxes.Render).
   procedure Add_Icon_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Icon_Slot : Natural;
      Icon_Size : Positive := 16;
      Use_Tint : Boolean := False;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Hint_Width : Extent := 0;
      Accessible_Name : String := "");
   --  Non-interactive cached CVIF icon slot (optionally reserving Extra_Width for a side badge).
   procedure Add_Icon
     (T : in out Tree; Icon_Slot : Natural; Edge : Positive := 24;
      Id : Widget_Id := No_Id;
      Extra_Width : Extent := 0);
   --  Standard blue more-info contextual help bubble (30x30 target). Empty Text is a no-op.
   procedure Add_Context_Help
     (T : in out Tree; Id : Widget_Id;
      Title : String; Text : String);
   --  Etched rule: horizontal in columns/scrolls, vertical in rows/toolbars.
   procedure Add_Separator (T : in out Tree; Id : Widget_Id := No_Id);
   --  Canonical bottom status bar slot (Compact_Row_Height, expanding width).
   procedure Add_Status_Bar (T : in out Tree; Id : Widget_Id);
   --  Anything the app draws itself (a list, a preview, a diagram), with
   --  its own size hints. Scrolls: it scrolls its content (a list, a text
   --  field), so the mouse wheel over it is its (Scroll_Target).
   procedure Add_Block
     (T : in out Tree; Id : Widget_Id; Width, Height : Size_Hint; Scrolls : Boolean := False)
     with Pre => BD.Valid (Width) and then BD.Valid (Height);
   --  Empty space that takes what is left along its container's axis.
   procedure Add_Glue (T : in out Tree; Stretch : BD.Stretch_Factor := 1);
   --  Empty space of one fixed length along both axes.
   procedure Add_Gap (T : in out Tree; Length : Extent);

   --  Characters of label text a tree for these labels needs.
   function Text_Needed (Lengths : Natural) return Text_Count is
     (Natural'Min (Lengths, MAXIMUM_TEXT));

   --  A node or character was refused (capacity), or a Begin_* was not
   --  closed; the layout is then incomplete.
   function Overflowed (T : Tree) return Boolean;

   --  The whole tree's minimum and preferred size (the root's, margins
   --  included). Minimum height is measured at the minimum width, where
   --  text wraps the most; preferred height at the preferred width.
   procedure Measure (T : in out Tree; Minimum, Natural_Size : out Size);

   --  Lay the tree out in Bounds.
   procedure Arrange (T : in out Tree; Bounds : Rect);
   --  Measure T, center it inside Parent (clamped to fit with outer Margin),
   --  and lay it out in Modal_Box.
   procedure Arrange_Modal
     (T : in out Tree; Parent : Rect; Modal_Box : out Rect;
      Margin : Extent := CuBit.UI_Metrics.Space_L);
   --  Every box's children fitted at their minimums or better.
   function Fits (T : Tree) return Boolean;

   --  The arranged rectangle of the first widget named Id (empty: none or
   --  scrolled out of view).
   function Bounds (T : Tree; Id : Widget_Id) return Rect;
   --  Inner content rectangle of a container named Id (excluding chrome insets).
   function Content_Bounds (T : Tree; Id : Widget_Id) return Rect;
   --  Scroll metrics of a Scroll_Box named Id after Arrange.
   procedure Scroll_Info
     (T : Tree; Id : Widget_Id;
      Viewport, Scrollbar : out Rect;
      Content_Height, Max_Scroll, Clamped_Scroll : out Natural;
      Needs_Scrollbar : out Boolean);
   --  Divider metrics of a Split_Box named Id after Arrange.
   procedure Split_Info
     (T : Tree; Id : Widget_Id;
      Divider : out Rect;
      Origin, Position, Min_Pos, Max_Pos : out Natural;
      Vertical : out Boolean);

   --  The named interactive leaf (button, checkbox, card, or block) under X, Y;
   --  No_Id when none or clipped outside an enclosing Scroll_Box.
   function Hit (T : Tree; X, Y : Natural) return Widget_Id;
   --  UI-035: the innermost Scroll_Box or scrolling Block under X, Y, which
   --  takes the mouse wheel there (no click into it first); No_Id when none.
   function Scroll_Target (T : Tree; X, Y : Natural) return Widget_Id;

   --  Every named widget and its arranged rectangle, in the order added
   --  (publishing a layout for tests and tools).
   generic
      with procedure Visit (Id : Widget_Id; Box : Rect);
   procedure Visit_Named (T : Tree);

   --  The lines a wrapping label of Text breaks into at Width: each line's
   --  first and last index in Text (exposed for tests and for drawing).
   generic
      with procedure Line (First, Last : Natural);
   procedure Wrap (Text : String; Style : Text_Style; Width : Natural);
   function Text_Width (Text : String; Style : Text_Style) return Natural;
   function Line_Count (Text : String; Style : Text_Style; Width : Natural) return Natural;
   --  The widest word of Text (the least width it wraps to whole words).
   function Longest_Word (Text : String; Style : Text_Style) return Natural;

   --  Draw every label (each wrapped line at its place) and button of the
   --  arranged tree.
   generic
      with procedure Draw_Text (X, Y : Natural; Text : String; Style : Text_Style; Id : Widget_Id);
      with procedure Draw_Button (R : Rect; Label : String; Id : Widget_Id);
   procedure Draw (T : Tree);

private
   subtype Node_Ref is Node_Count;
   No_Node : constant Node_Ref := 0;

   type Node_Kind is
     (Row_Box, Column_Box, Grid_Box, Scroll_Box, Split_Box,
      Flow_Row_Box, Form_Box, Form_Row_Box,
      Glue, Gap, Block, Label, Wrapping_Label, Button,
      Badge, Key_Value, Checkbox, Radio, Separator, Status_Bar,
      Spinner, Slider, Text_Field, Segmented, Icon_Button, Icon, Context_Help,
      Toggle_Button, Tab_Strip, Text_Input, Multiline_Input, Table_View);
   --  (A tab is a Button node: drawn by the app through Draw_Button's Id.)
   subtype Container_Kind is Node_Kind range Row_Box .. Form_Row_Box;

   type Node is record
      Kind : Node_Kind := Block;
      Id : Widget_Id := No_Id;
      Parent, First_Child, Last_Child, Next : Node_Ref := No_Node;
      Children : Node_Count := 0;
      Spacing, Row_Spacing : Extent := 0;
      Pad_Left, Pad_Top, Pad_Right, Pad_Bottom : Extent := 0;
      Columns : Positive := 1;
      Align : Alignment := Align_Start;
      Width_Growth, Height_Growth : Growth := From_Content;
      Chrome : Chrome_Kind := No_Chrome;
      Scrolls : Boolean := False;
      Style : Text_Style := Body_Text;
      --  Text payload: label/title/key; Text2 holds Value for Key_Value.
      Text_First : Positive := 1;
      Text_Last : Natural := 0;
      Text2_First : Positive := 1;
      Text2_Last : Natural := 0;
      --  Leaf & chrome attributes.
      Badge_Style : Badge_Tone := Badge_Neutral;
      Btn_Tone : Button_Tone := Button_Normal;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Key_Width : Extent := 0;
      Min_Width_Floor : Extent := 0;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Checked : Boolean := False;
      Activated : Boolean := False;
      Danger : Boolean := False;
      Fill_Text : Boolean := False;
      Trailing : Boolean := False;
      Use_Tint : Boolean := False;
      Icon_Slot : Natural := 0;
      Icon_Size : Positive := 16;
      Val_Min : Natural := 0;
      Val_Max : Natural := 100;
      Val_Current : Natural := 0;
      Step_Dir : Integer range -1 .. 1 := 0;
      --  Scroll_Box state.
      Scroll_Y : Natural := 0;
      Min_Scroll_H : Extent := 0;
      Content_H : Natural := 0;
      Clamped_Scroll : Natural := 0;
      Needs_Bar : Boolean := False;
      --  Split_Box state.
      Split_Vertical : Boolean := True;
      Split_Pos : Natural := 0;
      Split_Min : Extent := 0;
      Split_Max : Extent := 0;
      Split_Min_Second : Extent := 0;
      Split_Divider : Extent := 6;
      Split_Origin : Natural := 0;
      --  Table_View auxiliary IDs and row metrics.
      Table_Header_Id : Widget_Id := No_Id;
      Table_Scroll_Id : Widget_Id := No_Id;
      Table_Row_H     : Extent := CuBit.UI_Metrics.Default_Row_Height;
      --  Measured hints, arranged rectangle, and auxiliary viewport/divider rect.
      Width, Height : Size_Hint;
      Box : Rect;
      Aux_Box : Rect;    --  Scroll_Box: scrollbar rect; Split_Box: divider rect
      View_Box : Rect;   --  Scroll_Box: clipped inner viewport rect
      Signed_Y : Integer := 0;
      Clipped_Out : Boolean := False;
   end record;
   type Node_Array is array (Node_Ref range <>) of Node;

   type Tree (Capacity : Node_Count; Text_Capacity : Text_Count) is record
      Nodes : Node_Array (1 .. Capacity);
      Used : Node_Count := 0;
      Text : String (1 .. Text_Capacity);
      Text_Used : Text_Count := 0;
      --  The innermost open container.
      Open : Node_Ref := No_Node;
      Refused : Boolean := False;
      Short : Boolean := False;
      Direction : CuBit.Locale.Writing_Direction := CuBit.Locale.Direction_LTR;
   end record;
end CuBit.UI.Boxes;
