--  Hosted tests for the desktop Apps menu model (Desktop_Launch) and its
--  typed settings: entries are CCL Launch_Entry values, checked when the
--  configuration compiles (CCL.Configurations, CCL.Typed_Settings) and read
--  back only in their canonical form.
with Ada.Command_Line;
with Interfaces; use Interfaces;
with Ada.Text_IO; use Ada.Text_IO;
with CCL.Configurations;
with CCL.Interfaces.Desktop_Launch;
with Desktop_Icons;
with Desktop_Launch; use Desktop_Launch;
with Desktop_Launch_Menus;

procedure Desktop_Launch_Test is
   use type Desktop_Icons.Icon_ID;
   use type CCL.Configurations.Diagnostic_Code;
   use type CCL.Interfaces.Desktop_Launch.App_Category;
   Failures : Natural := 0;

   procedure Check (OK : Boolean; Name : String) is
   begin
      Put_Line ((if OK then "PASS " else "FAIL ") & Name);
      if not OK then Failures := Failures + 1; end if;
   end Check;

   --  A one-setting profile, compiled: the stored (canonical) value, or "".
   function Stored (Value : String; Key : String := "desktop.launch.10-x") return String is
      Result : CCL.Configurations.Compilation_Result;
   begin
      CCL.Configurations.Compile ("(system-config v1 (setting """ & Key & """ " & Value & "))", Result);
      if not Result.Success then
         Put_Line ("  refused: " & CCL.Configurations.Diagnostic_Name (Result.Diagnostic) & " "
                   & Result.Typed_Message (1 .. Result.Typed_Message_Length));
         return "";
      end if;
      return Result.Plan.Settings (1).Value.Data (1 .. Result.Plan.Settings (1).Value.Length);
   end Stored;

   function Decodes (Source : String; Item : out Entry_Info) return Boolean is
      OK : Boolean;
   begin
      Decode (Source, Item, OK);
      return OK;
   end Decodes;

   Item : Entry_Info;
   Items : Menu;
   Ladybird : constant String :=
     Stored ("(Launch_Entry label => ""Ladybird"" action => (Launch_Action.Program ""ladybird-browser.app"") " &
             "icon => (Launch_Icon ""Ladybird"") category => App_Category.Web " &
             "color => (App_Color.RGB (RGB_Color red => 106 green => 57 blue => 219)))");
begin
   Check (Ladybird = "(Launch_Entry label => ""Ladybird"" action => (Launch_Action.Program ""ladybird-browser.app"") "
                  & "icon => (Launch_Icon name => ""Ladybird"") category => App_Category.Web single_instance => false "
                  & "color => (App_Color.RGB (RGB_Color red => 106 green => 57 blue => 219)))",
          "a typed entry compiles to its canonical form: " & Ladybird);
   Check (Decodes (Ladybird, Item) and then Label_Of (Item) = "Ladybird" and then Program_Of (Item) = "ladybird-browser.app"
          and then Item.Kind = Launch_Program and then Item.Icon = Desktop_Icons.Ladybird
          and then Item.Group = CCL.Interfaces.Desktop_Launch.Web and then not Item.Single_Instance
          and then Item.Color = (Declared => True, Value => 16#6A39DB#),
          "the desktop reads it back, colour included");
   declare
      Doom : constant String :=
        Stored ("(Launch_Entry ""DOOM"" (Launch_Action.Program ""doom.elf"") (Launch_Icon ""Doom"") App_Category.Games true)");
   begin
      Check (Decodes (Doom, Item) and then Item.Single_Instance and then Item.Icon = Desktop_Icons.Doom
             and then Item.Group = CCL.Interfaces.Desktop_Launch.Games, "positional fields, single instance");
   end;
   declare
      Settings : constant String :=
        Stored ("(Launch_Entry label => ""Settings"" action => Launch_Action.Settings icon => (Launch_Icon ""Settings""))");
      Remote : constant String :=
        Stored ("(Launch_Entry label => ""Remote Access"" action => Launch_Action.Remote_Access icon => (Launch_Icon ""Console"") category => App_Category.Development)");
      Calculator : constant String :=
        Stored ("(Launch_Entry ""Calculator"" (Launch_Action.Program ""calculator.app"") (Launch_Icon ""Calculator""))");
   begin
      Check (Decodes (Settings, Item) and then Item.Kind = Internal_Settings
             and then Item.Group = CCL.Interfaces.Desktop_Launch.Tools and then Item.Icon = Desktop_Icons.Settings
             and then not Item.Color.Declared,
             "defaults: Tools, the theme accent; internal settings");
      Check (Decodes (Remote, Item) and then Item.Kind = Internal_Remote_Access
             and then Label_Of (Item) = "Remote Access"
             and then Item.Group = CCL.Interfaces.Desktop_Launch.Development
             and then Item.Icon = Desktop_Icons.Console,
             "remote access launch action compiles and decodes");
      --  Any atlas icon, past the 16 an enumeration could hold.
      Check (Decodes (Calculator, Item) and then Item.Icon = Desktop_Icons.Calculator,
             "an icon named by the atlas: " & Calculator);
      Check (Desktop_Icons.Icon_ID'Range_Length > 16
             and then (for all Icon in Desktop_Icons.Icon_ID =>
                         Decodes (Stored ("(Launch_Entry ""X"" Launch_Action.Settings (Launch_Icon """
                                          & Desktop_Icons.Name_Of (Icon) & """))"), Item)
                         and then Item.Icon = Icon),
             "every atlas icon is a launch icon");
   end;
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => (Launch_Icon ""Calculatr""))") = "",
          "an icon the atlas does not hold is refused");
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => (Launch_Icon ""calculator""))") = "",
          "icon names are exact");
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => ""Files"")") = "",
          "a bare string is not a Launch_Icon");
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings)") = "",
          "a missing icon is refused");
   Check (not Decodes ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => (Launch_Icon name => ""Nope"") "
                       & "category => App_Category.Tools single_instance => false color => App_Color.Theme_Accent)", Item),
          "a canonical entry naming no atlas icon is refused by the reader");
   --  Refused when compiling.
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => (Launch_Icon ""Files"") "
                  & "category => App_Category.Toys)") = "",
          "an undeclared category is refused");
   Check (Stored ("(Launch_Entry label => ""X"")") = "", "a missing action is refused");
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => (Launch_Icon ""Files"") colour => 3)") = "",
          "an unknown field is refused");
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => (Launch_Icon ""Files"") color => 3)") = "",
          "a colour that is not an App_Color is refused");
   Check (Stored ("(Launch_Entry label => ""X"" action => Launch_Action.Settings icon => (Launch_Icon ""Files"") " &
                  "color => (App_Color.RGB (RGB_Color red => 256 green => 0 blue => 0)))") = "",
          "a colour channel above 255 is refused");
   Check (Stored ("""(launch v1 (label \""X\"") (internal settings))""") = "",
          "the old string form is refused");
   Check (Stored ("42") = "", "a number is refused");
   --  Refused when reading: anything but the canonical form.
   Check (not Decodes ("(Launch_Entry label => ""Ladybird"" action => (Launch_Action.Program ""ladybird-browser.app""))", Item),
          "a non-canonical spelling is refused by the reader");
   Check (not Decodes ("(launch v1 (label ""Ladybird"") (program ""ladybird-browser.app"") (icon files))", Item),
          "the old format is refused by the reader");
   Check (not Decodes (Stored ("(Launch_Entry label => ""X"" action => (Launch_Action.Program ""a/b.app"") "
                                    & "icon => (Launch_Icon ""Files""))"), Item),
          "a path as program is refused");
   Check (not Decodes (Stored ("(Launch_Entry label => """ & [1 .. 40 => 'x'] & """ action => Launch_Action.Settings "
                               & "icon => (Launch_Icon ""Files""))"),
                       Item), "an overlong label is refused");
   Check (not Decodes ("", Item), "an empty value is refused");
   --  Untyped settings are unchanged.
   Check (Stored ("""UTC""", "clock.time-zone") = "UTC", "untyped settings still store their text");

   Items := Defaults;
   Check (Items.Count = 8 and then Label_Of (Items.Entries (1)) = "CCL Workbench"
          and then Items.Entries (7).Kind = Launch_Program
          and then Program_Of (Items.Entries (7)) = "settings.app", "built-in list");
   Check (Items.Entries (4).Group = CCL.Interfaces.Desktop_Launch.Web, "built-in entries have categories");
   Check (Items.Entries (4).Icon = Desktop_Icons.Ladybird, "Ladybird has its own icon in the Web category");
   Check ((for all I in 1 .. Items.Count => Items.Entries (I).Color.Declared), "built-in entries have colours");
   --  The two-level menu over the built-in list: System (Devices, Settings,
   --  Config Inspector), Development (Workbench), Web (Ladybird), Games (DOOM,
   --  SameBoy), Tools (Files).
   declare
      package LM renames Desktop_Launch_Menus;
      S : LM.Menu_State;
      Result : LM.Choice;
      Chosen : Natural;
      Changed : Boolean;
      use type LM.Choice;
   begin
      Check (LM.Category_Name (CCL.Interfaces.Desktop_Launch.Media) = "Multimedia",
             "the Media category is displayed as Multimedia");
      Check (LM.Rows (Items) = 5 and then LM.Category_Name (LM.Category_Of (Items, 3)) = "Web",
             "categories with entries, in declared order");
      Check (LM.Items (Items, 1) = 3 and then Label_Of (Items.Entries (LM.Entry_Of (Items, 1, 2))) = "Settings",
             "a category's entries in key order");
      LM.Reset (S);
      LM.Press (S, Items, LM.Down, Result, Chosen);
      LM.Press (S, Items, LM.Down, Result, Chosen);
      LM.Press (S, Items, LM.Right, Result, Chosen);
      Check (S.In_Submenu and then S.Open = 3 and then S.Item = 1, "Down, Down, Right opens Web");
      LM.Press (S, Items, LM.Enter, Result, Chosen);
      Check (Result = LM.Launch and then Label_Of (Items.Entries (Chosen)) = "Ladybird", "Enter launches Ladybird");
      LM.Press (S, Items, LM.Left, Result, Chosen);
      Check (not S.In_Submenu and then S.Open = 0, "Left closes the submenu");
      LM.Press (S, Items, LM.Up, Result, Chosen);
      LM.Press (S, Items, LM.Up, Result, Chosen);
      LM.Press (S, Items, LM.Up, Result, Chosen);
      Check (S.Row = LM.Shut_Down_Row (Items), "Up wraps to Shut Down...");
      LM.Press (S, Items, LM.Up, Result, Chosen);
      Check (S.Row = LM.Restart_Row (Items), "Up from Shut Down... moves to enabled Restart...");
      LM.Press (S, Items, LM.Enter, Result, Chosen);
      Check (Result = LM.Restart, "Enter on Restart... chooses it");
      LM.Press (S, Items, LM.Up, Result, Chosen);
      Check (S.Row = 5, "Up from Restart... moves to the last category");
      LM.Press (S, Items, LM.Down, Result, Chosen);
      LM.Press (S, Items, LM.Down, Result, Chosen);
      LM.Press (S, Items, LM.Enter, Result, Chosen);
      Check (Result = LM.Shut_Down, "Enter on Shut Down... chooses it");
      LM.Press (S, Items, LM.Down, Result, Chosen);
      Check (S.Row = 1, "Down from Shut Down... wraps to the first category");
      LM.Press (S, Items, LM.Escape, Result, Chosen);
      Check (Result = LM.Close, "Escape at the top closes the menu");
      LM.Reset (S);
      LM.Hover_Row (S, Items, 4);
      Check (S.Open = 4 and then not S.In_Submenu, "hovering Games opens it at once");
      LM.Hover_Row (S, Items, LM.Shut_Down_Row (Items));
      Check (S.Open = 0, "hovering Shut Down... closes the submenu");
      LM.Hover_Row (S, Items, 4);
      LM.Hover_Item (S, 2);
      LM.Press (S, Items, LM.Enter, Result, Chosen);
      Check (Result = LM.Launch and then Label_Of (Items.Entries (Chosen)) = "SameBoy", "hover then Enter");
      declare
         Row, Index : Natural;
      begin
         LM.Locate (Items, 2, Row, Index);
         Check (Row = 4 and then Index = 1, "DOOM is Games' first entry");
      end;
      LM.Click_Row (S, Items, LM.Shut_Down_Row (Items), Result);
      Check (Result = LM.Shut_Down, "a click on Shut Down... chooses it");
      LM.Click_Row (S, Items, LM.Restart_Row (Items), Result);
      Check (Result = LM.Restart and then LM.Restart_Enabled, "Restart... is enabled: a click chooses it");
   end;
   --  No fixed entry limit: dynamically grow well past the old 32-entry cap.
   declare
      Big : Menu;
      E   : Entry_Info;
   begin
      Check (Decodes (Ladybird, E), "decode template for unbounded menu test");
      for K in 1 .. 100 loop
         Append (Big, E);
      end loop;
      Check (Big.Count = 100 and then Program_Of (Big.Entries (100)) = "ladybird-browser.app",
             "Desktop_Launch.Menu grows dynamically past 32 entries (100 entries)");
      --  Menu swap used by Desktop_Launch_Refresh.Take: Replace transfers
      --  ownership from the staged menu and frees the previous menu cleanly.
      Replace (Items, Big);
      Check (Items.Count = 100 and then Big.Count = 0 and then Big.Entries = null,
             "Desktop_Launch.Replace transfers staged entries and empties source");
      Clear (Big);
      Check (Big.Count = 0 and then Big.Entries = null, "Clear frees dynamic menu");
   end;
   Clear (Items);
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Desktop_Launch_Test;
