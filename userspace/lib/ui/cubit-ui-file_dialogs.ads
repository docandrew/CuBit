with CuBit.File_Selection;
with CuBit.UI.Editor;
with CuBit.UI.State;

--  Reusable, UX-wide application-modal Open / Save / Unsaved-Changes dialog.
--  The caller supplies places, folders, and files and performs I/O after
--  Submit / Enter_Folder / Go_Up / Select_Place; this widget never enumerates
--  or grants filesystem authority on its own.
package CuBit.UI.File_Dialogs is
   type Dialog_Mode is
     (Open_File, Open_Folder, Open_File_Or_Folder, Save_File, Save_New_File, Unsaved_Changes);
   type Selection_Mode is (Single_Selection, Multi_Selection);
   type Dialog_Action is
     (No_Action, Submit, Submit_Folder, Save_Changes, Discard_Changes, Cancelled,
      Enter_Folder, Go_Up, Select_Place);
   type Event_Kind is
     (No_Event, Text_Input, Backspace, Delete, Left, Right, Home, End_Key,
      Select_All, Up, Down, Page_Up, Page_Down, Enter, Escape, Tab,
      Pointer_Down, Pointer_Drag, Pointer_Move, Pointer_Up, Double_Click,
      Wheel_Up, Wheel_Down);
   type Dialog_Event is record
      Kind : Event_Kind := No_Event;
      Character_Value : Character := ' ';
      X, Y : Natural := 0;
      Shift, Control : Boolean := False;
   end record;

   --  Optional Places sidebar entries (e.g. Documents, Work, Room, System).
   Maximum_Places : constant := 8;
   Maximum_Place_Label : constant := 32;
   subtype Place_Count is Natural range 0 .. Maximum_Places;
   subtype Place_Label_Length is Natural range 0 .. Maximum_Place_Label;
   type Place_Item is record
      Text : String (1 .. Maximum_Place_Label) := [others => ' '];
      Length : Place_Label_Length := 0;
   end record;
   type Place_Array is array (Positive range 1 .. Maximum_Places) of Place_Item;
   type Place_List is record
      Items : Place_Array := [others => <>];
      Count : Place_Count := 0;
   end record;
   procedure Append_Place (Places : in out Place_List; Label : String);

   --  Optional file extension filter (e.g. Make_Filter ("Audio files", ".mp3,.flac,.wav,.ogg")).
   --  When active in browser mode, the dialog displays a filter dropdown with an
   --  "All files (*)" override so the user can always view unfiltered contents.
   Maximum_Filter_Label : constant := 48;
   Maximum_Extensions   : constant := 128;
   type File_Filter is record
      Label      : String (1 .. Maximum_Filter_Label) := [others => ' '];
      Label_Len  : Natural range 0 .. Maximum_Filter_Label := 0;
      Extensions : String (1 .. Maximum_Extensions) := [others => ' '];
      Ext_Len    : Natural range 0 .. Maximum_Extensions := 0;
   end record;
   No_Filter : constant File_Filter := (others => <>);
   function Make_Filter (Label, Extensions : String) return File_Filter;
   function Matches_Filter (Name : String; Filter : File_Filter) return Boolean;

   type Dialog_State is private;
   --  Title, Kind (the type column) and Empty (the empty list's line)
   --  name what the application keeps there; "" keeps the default wording.
   MAXIMUM_CAPTION : constant := 64;
   procedure Show
     (State : out Dialog_State; Mode : Dialog_Mode;
      Files : CuBit.File_Selection.File_List; Location : String;
      Suggested_Name : String := "";
      Title : String := ""; Kind : String := ""; Empty : String := "";
      Selection : Selection_Mode := Single_Selection;
      Filter : File_Filter := No_Filter);
   --  Configure single vs multi-file selection on an open dialog.
   procedure Set_Selection_Mode (State : in out Dialog_State; Selection : Selection_Mode);
   --  Configure or clear the active extension filter (Show_All overrides to All files).
   procedure Set_Filter
     (State : in out Dialog_State; Filter : File_Filter; Show_All : Boolean := False);
   --  Fill the entire window surface (skipping modal outer bevel & inner titlebar)
   --  when hosted inside a dedicated standalone OS window (e.g. file-picker.app).
   procedure Set_Full_Window (State : in out Dialog_State; Enabled : Boolean);
   --  Display an immediate "Loading folder..." indicator in the file table while
   --  an asynchronous directory listing is in flight (cleared by Set_Directory).
   procedure Set_Loading
     (State : in out Dialog_State; Loading : Boolean; Location : String := "");
   --  Populate or refresh the Places sidebar (activates the full browser layout).
   procedure Set_Places
     (State : in out Dialog_State; Places : Place_List; Active_Place : Place_Count := 0);
   --  Refresh the displayed folder & file listing in place without closing the
   --  dialog (preserving any typed Save As filename).
   procedure Set_Directory
     (State : in out Dialog_State; Location : String;
      Folders : CuBit.File_Selection.File_List;
      Files : CuBit.File_Selection.File_List;
      Can_Go_Up : Boolean := False;
      Active_Place : Place_Count := 0);
   --  Returns a decision only; the caller owns saving and deferred opening.
   procedure Confirm_Unsaved (State : out Dialog_State; Filename : String);
   function Is_Open (State : Dialog_State) return Boolean;
   function Mode (State : Dialog_State) return Dialog_Mode;
   function Selection (State : Dialog_State) return Selection_Mode;
   function Showing_All_Files (State : Dialog_State) return Boolean;
   function Visible_File_Count (State : Dialog_State) return Natural;
   function Filename (State : Dialog_State) return String;
   function Selected_File_Count (State : Dialog_State) return Natural;
   function Selected_File_Name (State : Dialog_State; Index : Positive) return String;
   function Selected_Folder (State : Dialog_State) return String;
   function Selected_Place (State : Dialog_State) return Natural;
   function Bounds (Width, Height : Natural) return Rect;
   function Bounds (State : Dialog_State; Width, Height : Natural) return Rect;
   procedure Close (State : in out Dialog_State);
   procedure Set_Error (State : in out Dialog_State; Message : String);
   procedure Handle
     (State : in out Dialog_State; Event : Dialog_Event;
      Width, Height : Natural; Action : out Dialog_Action);
   procedure Draw (C : Canvas; State : Dialog_State; Colors : Theme);
   --  Copy and paste (docs/clipboard.md): Process runs on the name field
   --  (a clipboard chord from the caller's clipboard), which takes focus.
   generic
      with procedure Process (Field : in out CuBit.UI.Editor.Edit_State; Changed : out Boolean);
   procedure Edit_Name (State : in out Dialog_State);
private
   subtype Decision is Dialog_Action range Save_Changes .. Cancelled;
   type Focus_Target is
     (File_List, Name_Field, Filter_Combo, Accept_Button, Cancel_Button);
   type Press_Target is
     (No_Press, Filter_Press, Filter_Choice_Press, Accept_Press,
      Cancel_Press, Name_Press, Up_Press, Place_Press);
   type File_Selection_Mask is
     array (Positive range 1 .. CuBit.File_Selection.Maximum_Files) of Boolean with Pack;
   subtype Visible_File_Index is Natural range 0 .. CuBit.File_Selection.Maximum_Files;
   type Visible_File_Map is
     array (Positive range 1 .. CuBit.File_Selection.Maximum_Files) of Visible_File_Index
     with Component_Size => 16;
   type Dialog_State is record
      Visible : Boolean := False;
      Browser : Boolean := False;
      Full_Window : Boolean := False;
      Loading : Boolean := False;
      Operation : Dialog_Mode := Open_File;
      Sel_Mode : Selection_Mode := Single_Selection;
      Filter : File_Filter := No_Filter;
      Show_All_Files : Boolean := False;
      Filter_Open : Boolean := False;
      Filter_Highlight : Positive range 1 .. 2 := 1;
      Folders : CuBit.File_Selection.File_List;
      Files : CuBit.File_Selection.File_List;
      Visible_Files : Visible_File_Map;
      Visible_File_Count : Visible_File_Index := 0;
      Selected_Files : File_Selection_Mask := [others => False];
      Selected_File_Count : Natural := 0;
      Anchor_Visible : Natural := 0;
      Places : Place_List;
      Active_Place : Place_Count := 0;
      Chosen_Place : Place_Count := 0;
      Can_Go_Up : Boolean := False;
      --  1 .. Folders.Count = folders; Folders.Count + 1 .. Total = files; 0 = none.
      Selected : Natural := 0;
      First_Row : Natural := 1;
      Name : CuBit.UI.Editor.Edit_State;
      Location_Text : String (1 .. 256) := [others => ' '];
      Location_Length : Natural range 0 .. 256 := 0;
      Error_Text : String (1 .. 128) := [others => ' '];
      Error_Length : Natural range 0 .. 128 := 0;
      Title_Text, Kind_Text, Empty_Text : String (1 .. MAXIMUM_CAPTION) := [others => ' '];
      Title_Length, Kind_Length, Empty_Length : Natural range 0 .. MAXIMUM_CAPTION := 0;
      Focus : Focus_Target := File_List;
      Press : Press_Target := No_Press;
      Pressed_Place : Place_Count := 0;
      Hover_X, Hover_Y : Natural := 0;
      Hover_Valid : Boolean := False;
      Decision_Focus : Decision := Save_Changes;
      Decision_Press : Dialog_Action := No_Action;
      Scroll_State : CuBit.UI.State.UI_State;
   end record;
end CuBit.UI.File_Dialogs;
