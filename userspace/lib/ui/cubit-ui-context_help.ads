--  CuBit contextual help. Share one Cache and the window's ordinary
--  tooltip table and message dialog across any number of bubble buttons.
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;

package CuBit.UI.Context_Help is
   Icon_Size : constant := 20;
   Target_Size : constant := 30;
   type Cache is limited private;

   --  Register and paint a quiet button. Pass Activate on a keyboard
   --  activation for this ID. A release over the pressed button or Activate
   --  opens Dialog, which the window routes and paints as a normal modal.
   --  Empty Text omits the button. Summary overrides the first-line preview.
   procedure Button
     (C : Canvas; St : in out State.UI_State; Map : in out Controls.Control_Map;
      Tips : in out Tooltips.Tip_Table; Dialog : in out Message_Dialogs.Dialog;
      Art : in out Cache; ID : Controls.Control_ID; Bounds : Rect; Colors : Theme;
      Text : String; Title : String := "More information"; Summary : String := "";
      Activate : Boolean := False);

   function Preview (Text : String) return String;
private
   type Cache is limited record
      Bubble : Icons.Icon_Object (Icon_Size);
   end record;
end CuBit.UI.Context_Help;
