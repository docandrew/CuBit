------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Message dialogs: the window-modal alert, confirm and prompt every app
--  shows the same way (a web page's alert(), confirm() and prompt() in the
--  browser; "Discard changes?" anywhere).
--
--  @description
--  A titled box centred over the window with the message (UTF-8,
--  word-wrapped, its own line breaks kept), a one-line field for a prompt,
--  and its buttons with
--  their keycaps: "OK [Enter]" alone for an alert, "OK [Enter]" and
--  "Cancel [Esc]" for a confirm or a prompt (Standard_Keys.Accept_Default
--  and Cancel).
--
--  Modal: while it is open the app routes every key, text and pointer
--  event here first, and the dialog takes them all. The focus is trapped:
--  Tab and Shift+Tab move it round the field and the buttons, never out.
--  Enter answers Accepted (the default button) wherever the focus is,
--  Space presses the focused button, Escape answers Cancelled (an alert has
--  one answer, so Escape accepts it). A click on a button answers it; a
--  press anywhere else, inside the box or out, is taken and does nothing.
--  The prompt's field edits as every toolkit field does (CuBit.UI.Editor).
--
--  No allocation, callbacks or IPC.
------------------------------------------------------------------------------
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.Keys;
with CuBit.UI_Metrics;

package CuBit.UI.Message_Dialogs is
   type Dialog_Kind is (Alert, Confirm, Prompt);
   type Answer is (No_Answer, Accepted, Cancelled);
   --  What has the keyboard focus.
   type Focus is (Field_Focus, Accept_Focus, Cancel_Focus);

   --  The message kept (bytes, whole characters) and the lines shown; a
   --  longer one ends in "...".
   MAXIMUM_MESSAGE : constant := 2_048;
   MAXIMUM_TITLE : constant := 96;
   MAXIMUM_LINES : constant := 12;
   --  Geometry (logical pixels, from the em).
   WIDTH : constant := 28 * CuBit.UI_Metrics.Base_Em;
   PADDING : constant := CuBit.UI_Metrics.Space_L;
   BUTTON_GAP : constant := CuBit.UI_Metrics.Space_M;
   BUTTON_HEIGHT : constant := CuBit.UI_Metrics.Control_Height;
   TITLE_HEIGHT : constant := CuBit.UI_Metrics.Header_Height;

   type Dialog is private;

   --  Open it. Title and Message may be any UTF-8; Default_Text is a
   --  prompt's initial answer (selected, so typing replaces it).
   procedure Open (D : out Dialog; Kind : Dialog_Kind; Title, Message : String; Default_Text : String := "");
   procedure Close (D : in out Dialog);
   function Is_Open (D : Dialog) return Boolean;
   function Kind_Of (D : Dialog) return Dialog_Kind;
   function Focused (D : Dialog) return Focus;
   --  The title and the message as kept, and the message's wrapped lines' count at the
   --  last Layout; a prompt's answer.
   function Title (D : Dialog) return String;
   function Message (D : Dialog) return String;
   function Line_Count (D : Dialog) return Natural;
   function Response (D : Dialog) return String;

   --  A key went down while it is open: always taken. Result is the answer
   --  it gave, or No_Answer.
   procedure Handle_Key (D : in out Dialog; Pressed : CuBit.Keys.Chord; Result : out Answer);
   --  Typed text (a prompt's field; ignored otherwise).
   procedure Handle_Text (D : in out Dialog; Text : String);
   --  A pointer event at X, Y while it is open: always taken. A release on
   --  the button the press went down on answers.
   procedure Handle_Pointer
     (D : in out Dialog; Action : CuBit.UI.Controls.Pointer_Action; X, Y : Natural; Result : out Answer);

   --  Where it goes in Window (centred), with its message wrapped there:
   --  Draw does it, and an app that routes the pointer before the first
   --  Draw calls it.
   procedure Layout (D : in out Dialog; Window : Rect);
   --  What it covers (repaint it when it opens, changes or closes).
   function Area (D : Dialog) return Rect;
   --  Draw it over everything else, laid out in Window. Hot_X, Hot_Y: the
   --  pointer, for the buttons' hover face.
   procedure Draw (C : Canvas; D : in out Dialog; Window : Rect; Colors : Theme; Hot_X, Hot_Y : Natural);
private
   type Line_Span is record
      First, Last : Natural := 0;
   end record;
   type Line_Table is array (1 .. MAXIMUM_LINES) of Line_Span;
   type Press is (No_Press, Accept_Press, Cancel_Press);

   type Dialog is record
      Open_Now : Boolean := False;
      Kind : Dialog_Kind := Alert;
      Title : String (1 .. MAXIMUM_TITLE) := [others => ' '];
      Title_Length : Natural range 0 .. MAXIMUM_TITLE := 0;
      Text : String (1 .. MAXIMUM_MESSAGE) := [others => ' '];
      Text_Length : Natural range 0 .. MAXIMUM_MESSAGE := 0;
      Field : CuBit.UI.Editor.Edit_State;
      Focus_On : Focus := Accept_Focus;
      Pressed : Press := No_Press;
      --  Layout's.
      Lines : Line_Table;
      Lines_Shown : Natural range 0 .. MAXIMUM_LINES := 0;
      Cut : Boolean := False;
      Box, Field_Box, Accept_Box, Cancel_Box : Rect := (others => 0);
   end record;
end CuBit.UI.Message_Dialogs;
