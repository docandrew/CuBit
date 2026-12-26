with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.File_Selection; use CuBit.File_Selection;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.File_Dialogs; use CuBit.UI.File_Dialogs;
with CCL_Workspace; use CCL_Workspace;

procedure Main is
   Files, Before : CuBit.File_Selection.File_List;
   Result : Storage_Result;
   Text : Source_Buffer;
   Length : Source_Length;
   Name : File_Name;
   Accepted : Boolean;
   Dialog : Dialog_State;
   Action : Dialog_Action;
   type Surface is array (0 .. 399, 0 .. 899) of Color;
   Buffer : aliased Surface := [others => [others => 16#526272#]];
   C : constant Canvas := (Buffer'Address, 900, 400, 3600, others => <>);
   Output : Ada.Text_IO.File_Type;

   procedure Key (Kind : Event_Kind; Shift : Boolean := False) is
   begin
      Handle (Dialog, (Kind => Kind, Shift => Shift, others => <>), 900, 400, Action);
   end Key;
   procedure Type_Name (S : String) is
   begin
      Key (Select_All);
      for Ch of S loop
         Handle (Dialog, (Kind => Text_Input, Character_Value => Ch, others => <>),
           900, 400, Action);
      end loop;
   end Type_Name;
   procedure Click (X, Y : Natural) is
   begin
      Handle (Dialog, (Kind => Pointer_Down, X => X, Y => Y, others => <>), 900, 400, Action);
      Handle (Dialog, (Kind => Pointer_Up, X => X, Y => Y, others => <>), 900, 400, Action);
   end Click;
begin
   Confirm_Unsaved (Dialog, "edited.ccl");
   pragma Assert (Is_Open (Dialog) and Mode (Dialog) = Unsaved_Changes);
   Key (Enter);
   pragma Assert (Action = Save_Changes and not Is_Open (Dialog));
   Confirm_Unsaved (Dialog, "edited.ccl");
   Key (Tab); Key (Enter);
   pragma Assert (Action = Discard_Changes and not Is_Open (Dialog));
   Confirm_Unsaved (Dialog, "edited.ccl");
   Key (Tab, Shift => True); Key (Enter);
   pragma Assert (Action = Cancelled and not Is_Open (Dialog));
   Confirm_Unsaved (Dialog, "edited.ccl");
   Key (Escape);
   pragma Assert (Action = Cancelled and not Is_Open (Dialog));
   Confirm_Unsaved (Dialog, "edited.ccl");
   Handle (Dialog, (Kind => Pointer_Down, X => 540, Y => 270, others => <>), 900, 400, Action);
   Handle (Dialog, (Kind => Pointer_Up, X => 10, Y => 10, others => <>), 900, 400, Action);
   pragma Assert (Action = No_Action and Is_Open (Dialog));
   Click (540, 270);
   pragma Assert (Action = Discard_Changes and not Is_Open (Dialog));
   Confirm_Unsaved (Dialog, "");
   Draw (C, Dialog, CuBit_Alloy_Dark);
   declare
      Small : constant Canvas := (Buffer'Address, 320, 280, 3600, others => <>);
   begin
      Draw (Small, Dialog, CuBit_Alloy_Dark);
   end;
   Key (Escape);
   pragma Assert (Valid_Leaf ("clock.ccl"));
   pragma Assert (not Valid_Leaf ("../secrets.ccl"));
   pragma Assert (not Valid_Leaf ("@nvme:0/private.ccl"));
   pragma Assert (not Valid_Leaf ("/clock.ccl"));
   pragma Assert (not Valid_Leaf ("a\b.ccl"));
   pragma Assert (not Valid_Leaf (""));
   pragma Assert (not Valid_Source_Name ("clock.ccl.pending"));
   declare
      Offset_Name : constant String (9 .. 17) := "clock.ccl";
   begin
      pragma Assert (Valid_Source_Name (Offset_Name));
   end;
   List_Files (Files, Result);
   pragma Assert (Result = Succeeded and Files.Count = 2);
   Before := Files;
   Save_New ("../bad.ccl", "bad", Result);
   pragma Assert (Result = Invalid_Name);
   Save_New ("broken.ccl", String'(1 => Character'Val (255)), Result);
   pragma Assert (Result = Invalid_Source);
   List_Files (Files, Result);
   pragma Assert (Files = Before);
   Save_New ("test.ccl", "(+ 20 22)", Result);
   pragma Assert (Result = Succeeded);
   Save_New ("test.ccl", "overwrite", Result);
   pragma Assert (Result = Conflict);
   Load ("test.ccl", Text, Length, Result);
   pragma Assert (Result = Succeeded and Text (1 .. Length) = "(+ 20 22)");
   Load ("missing.ccl", Text, Length, Result);
   pragma Assert (Result = Not_Found and Length = 0);
   Save_New ("empty.ccl", "", Result);
   pragma Assert (Result = Succeeded);
   Load ("empty.ccl", Text, Length, Result);
   pragma Assert (Result = Succeeded and Length = 0);
   Save_New ("maximum.ccl", String'(1 .. Maximum_Source_Bytes => 'x'), Result);
   pragma Assert (Result = Succeeded);
   Load ("maximum.ccl", Text, Length, Result);
   pragma Assert (Result = Succeeded and Length = Maximum_Source_Bytes);
   Save_New ("too-large.ccl", String'(1 .. Maximum_Source_Bytes + 1 => 'x'), Result);
   pragma Assert (Result = Invalid_Source);

   List_Files (Files, Result);
   Show (Dialog, Open_File, Files, Location);
   pragma Assert (Is_Open (Dialog) and Filename (Dialog) = "hello.ccl");
   Key (Down);
   pragma Assert (Filename (Dialog) = "arithmetic.ccl");
   Key (Enter);
   pragma Assert (Action = Submit and Is_Open (Dialog)); -- Caller owns completion.
   Set_Error (Dialog, "Backend unavailable; source is unchanged");
   Key (Escape);
   pragma Assert (Action = Cancelled and not Is_Open (Dialog));
   Suggest_Name (Name, Result);
   pragma Assert (Result = Succeeded);
   Show (Dialog, Save_New_File, Files, Location, Value (Name));
   Type_Name ("my-clock.ccl");
   pragma Assert (Filename (Dialog) = "my-clock.ccl");
   Key (Left);
   Key (Backspace);
   pragma Assert (Filename (Dialog) = "my-clock.cl");
   Key (Escape);
   Show (Dialog, Save_New_File, Files, Location, "new.ccl");
   Key (Tab); Key (Tab); Key (Enter);
   pragma Assert (Action = Cancelled and not Is_Open (Dialog));
   Show (Dialog, Save_New_File, Files, Location, "new.ccl");
   Type_Name ("../secret.ccl");
   Key (Enter);
   pragma Assert (Action = No_Action and Is_Open (Dialog));
   Type_Name (String'(1 .. Maximum_Name_Length + 10 => 'a'));
   pragma Assert (Filename (Dialog)'Length = Maximum_Name_Length);
   Key (Escape);
   --  Modal button activation requires press and release on the same button.
   Show (Dialog, Open_File, Files, Location);
   Handle (Dialog, (Kind => Pointer_Down, X => 565, Y => 355, others => <>), 900, 400, Action);
   Handle (Dialog, (Kind => Pointer_Up, X => 10, Y => 10, others => <>), 900, 400, Action);
   pragma Assert (Action = No_Action and Is_Open (Dialog));
   Click (565, 355);
   pragma Assert (Action = Submit);
   Click (680, 355);
   pragma Assert (Action = Cancelled);
   --  A full list scrolls and retains a single selection across page movement.
   Files := (others => <>);
   for I in 1 .. Maximum_Files loop
      Append (Files, "file" & Integer'Image (I) & ".ccl", Accepted);
      pragma Assert (Accepted);
   end loop;
   Before := Files;
   Append (Files, "overflow.ccl", Accepted);
   pragma Assert (not Accepted and Files = Before);
   Show (Dialog, Open_File, Files, Location);
   for I in 1 .. 300 loop Key (Page_Down); end loop;
   pragma Assert (Filename (Dialog) = "file" & Integer'Image (Maximum_Files) & ".ccl");
   for I in 1 .. 300 loop Key (Page_Up); end loop;
   pragma Assert (Filename (Dialog) = "file 1.ccl");
   --  Scrollbar thumb drag then first visible row must select a later file.
   Handle (Dialog, (Kind => Pointer_Down, X => 730, Y => 132, others => <>), 900, 400, Action);
   Handle (Dialog, (Kind => Pointer_Drag, X => 730, Y => 225, others => <>), 900, 400, Action);
   Handle (Dialog, (Kind => Pointer_Up, X => 730, Y => 225, others => <>), 900, 400, Action);
   Click (200, 118);
   pragma Assert (Filename (Dialog) /= "file 1.ccl");
   Key (Escape);
   --  Check the mock's bounded storage capacity and failure without overwrite.
   for I in 1 .. Maximum_Files loop
      Save_New ("fill" & Integer'Image (I) & ".ccl", "1", Result);
      exit when Result = Limit_Reached;
      pragma Assert (Result = Succeeded);
   end loop;
   pragma Assert (Result = Limit_Reached);
   Load ("test.ccl", Text, Length, Result);
   pragma Assert (Result = Succeeded and Text (1 .. Length) = "(+ 20 22)");
   --  Optional visual capture of the same reusable widget used by Workbench.
   Buffer := [others => [others => 16#526272#]];
   Show (Dialog, Save_New_File, Files, Location, "clock.ccl");
   Draw (C, Dialog, CuBit_Alloy);
   for Y in Buffer'Range (1) loop
      for X in Buffer'Range (2) loop
         if not Point_In_Rect (X, Y, Bounds (900, 400)) then
            pragma Assert (Buffer (Y, X) = 16#526272#);
         end if;
      end loop;
   end loop;
   if Ada.Command_Line.Argument_Count = 1 then
      Ada.Text_IO.Create (Output, Ada.Text_IO.Out_File, Ada.Command_Line.Argument (1));
      Ada.Text_IO.Put_Line (Output, "P3");
      Ada.Text_IO.Put_Line (Output, "900 400");
      Ada.Text_IO.Put_Line (Output, "255");
      for Y in Buffer'Range (1) loop
         for X in Buffer'Range (2) loop
            Ada.Text_IO.Put_Line (Output,
              Unsigned_32'Image (Shift_Right (Buffer (Y, X), 16) and 255) &
              Unsigned_32'Image (Shift_Right (Buffer (Y, X), 8) and 255) &
              Unsigned_32'Image (Buffer (Y, X) and 255));
         end loop;
      end loop;
      Ada.Text_IO.Close (Output);
   end if;
   --  UX-wide browser-mode Open/Save picker checks (Places, Folders, Up, Save_File).
   declare
      Places : Place_List;
      Folders, Dir_Files : CuBit.File_Selection.File_List;
      Frame_Box : Rect;
   begin
      Append_Place (Places, "Documents");
      Append_Place (Places, "Work");
      Append (Folders, "notes", Accepted);
      pragma Assert (Accepted);
      Append (Dir_Files, "readme.md", Accepted);
      pragma Assert (Accepted);
      Append (Dir_Files, "todo.txt", Accepted);
      pragma Assert (Accepted);

      Show (Dialog, Open_File, Dir_Files, "@system/Documents/", Title => "Open File");
      Set_Places (Dialog, Places, Active_Place => 1);
      Set_Directory (Dialog, "@system/Documents/", Folders, Dir_Files,
                     Can_Go_Up => True, Active_Place => 1);
      pragma Assert (Is_Open (Dialog) and Mode (Dialog) = Open_File);

      --  Row 1 is folder "notes": Enter yields Enter_Folder (does not close).
      Key (Enter);
      pragma Assert (Action = Enter_Folder and Selected_Folder (Dialog) = "notes" and Is_Open (Dialog));

      --  Moving down to file "readme.md" populates Filename and Enter submits.
      Key (Down);
      pragma Assert (Filename (Dialog) = "readme.md");
      Key (Enter);
      pragma Assert (Action = Submit and Filename (Dialog) = "readme.md");

      --  Clicking the Up button triggers Go_Up; clicking second Place triggers Select_Place.
      Frame_Box := Bounds (Dialog, 900, 400);
      Click (Frame_Box.x + 180, Frame_Box.y + 46);
      pragma Assert (Action = Go_Up);
      Click (Frame_Box.x + 30, Frame_Box.y + 78);
      pragma Assert (Action = Select_Place and Selected_Place (Dialog) = 2);

      --  Browser Save_File keeps suggested filename across Set_Directory and draws inside Bounds.
      Show (Dialog, Save_File, Dir_Files, "@system/Documents/",
            Suggested_Name => "draft.txt", Title => "Save File As");
      Set_Places (Dialog, Places, Active_Place => 1);
      Set_Directory (Dialog, "@system/work/", Folders, Dir_Files,
                     Can_Go_Up => True, Active_Place => 2);
      pragma Assert (Mode (Dialog) = Save_File and Filename (Dialog) = "draft.txt");

      Buffer := [others => [others => 16#526272#]];
      Draw (C, Dialog, CuBit_Alloy);
      Frame_Box := Bounds (Dialog, 900, 400);
      for Y in Buffer'Range (1) loop
         for X in Buffer'Range (2) loop
            if not Point_In_Rect (X, Y, Frame_Box) then
               pragma Assert (Buffer (Y, X) = 16#526272#);
            end if;
         end loop;
      end loop;
      Key (Escape);
      pragma Assert (Action = Cancelled and not Is_Open (Dialog));

      --  Unified Open_File_Or_Folder: single-file pick, Ctrl/Shift multi-select,
      --  double-click file vs folder, and explicit Open Folder button.
      declare
         Audio_Files : CuBit.File_Selection.File_List;
         Btn_Y, Row_X, Row_Top : Natural;
      begin
         Append (Audio_Files, "01 track.mp3", Accepted); pragma Assert (Accepted);
         Append (Audio_Files, "02 track.mp3", Accepted); pragma Assert (Accepted);
         Append (Audio_Files, "03 track.mp3", Accepted); pragma Assert (Accepted);

         Show (Dialog, Open_File_Or_Folder, Audio_Files, "@vmhost/Band/",
               Title => "Open Music File(s) or Folder",
               Selection => Multi_Selection);
         Set_Places (Dialog, Places, Active_Place => 1);
         Set_Directory (Dialog, "@vmhost/Band/", Folders, Audio_Files,
                        Can_Go_Up => True, Active_Place => 1);
         pragma Assert (Mode (Dialog) = Open_File_Or_Folder
                        and then Selected_File_Count (Dialog) = 0
                        and then Filename (Dialog) = "");

         --  With nothing selected, Enter opens the current folder.
         Key (Enter);
         pragma Assert (Action = Submit_Folder and then Selected_Folder (Dialog) = "");

         --  Down selects folder row 1 ("notes"); Enter navigates into it.
         Key (Down);
         pragma Assert (Selected_Folder (Dialog) = "notes"
                        and then Selected_File_Count (Dialog) = 0);
         Key (Enter);
         pragma Assert (Action = Enter_Folder and then Selected_Folder (Dialog) = "notes");

         --  Down to file row 2 ("01 track.mp3"): single file selected -> Enter submits file.
         Key (Down);
         pragma Assert (Selected_File_Count (Dialog) = 1
                        and then Selected_File_Name (Dialog, 1) = "01 track.mp3"
                        and then Filename (Dialog) = "01 track.mp3");
         Key (Enter);
         pragma Assert (Action = Submit and then Selected_File_Count (Dialog) = 1);

         --  Ctrl+Click file row 4 ("03 track.mp3") adds second file to multi-selection.
         Frame_Box := Bounds (Dialog, 900, 400);
         Row_X := Frame_Box.x + 220;
         Row_Top := Frame_Box.y + 105;
         Handle (Dialog, (Kind => Pointer_Down, X => Row_X, Y => Row_Top + 3 * 24,
                          Control => True, others => <>), 900, 400, Action);
         Handle (Dialog, (Kind => Pointer_Up, X => Row_X, Y => Row_Top + 3 * 24,
                          Control => True, others => <>), 900, 400, Action);
         pragma Assert (Selected_File_Count (Dialog) = 2
                        and then Selected_File_Name (Dialog, 1) = "01 track.mp3"
                        and then Selected_File_Name (Dialog, 2) = "03 track.mp3"
                        and then Filename (Dialog) = "");
         Key (Enter);
         pragma Assert (Action = Submit and then Selected_File_Count (Dialog) = 2);

         --  Shift+Click from file row 2 ("01 track.mp3") to row 4 ("03 track.mp3") selects all 3.
         Click (Row_X, Row_Top + 1 * 24);
         pragma Assert (Selected_File_Count (Dialog) = 1);
         Handle (Dialog, (Kind => Pointer_Down, X => Row_X, Y => Row_Top + 3 * 24,
                          Shift => True, others => <>), 900, 400, Action);
         Handle (Dialog, (Kind => Pointer_Up, X => Row_X, Y => Row_Top + 3 * 24,
                          Shift => True, others => <>), 900, 400, Action);
         pragma Assert (Selected_File_Count (Dialog) = 3
                        and then Selected_File_Name (Dialog, 2) = "02 track.mp3");

         --  Draw multi-select state cleanly inside Bounds.
         Buffer := [others => [others => 16#526272#]];
         Draw (C, Dialog, CuBit_Alloy);
         for Y in Buffer'Range (1) loop
            for X in Buffer'Range (2) loop
               if not Point_In_Rect (X, Y, Frame_Box) then
                  pragma Assert (Buffer (Y, X) = 16#526272#);
               end if;
            end loop;
         end loop;

         --  Selecting a folder row switches primary button to "Open Folder";
         --  Tab to Accept_Button and Enter submits that folder cleanly.
         Click (Row_X, Row_Top); -- row 1 = folder "notes"
         pragma Assert (Selected_Folder (Dialog) = "notes"
                        and then Selected_File_Count (Dialog) = 0);
         Key (Tab); -- Name_Field
         Key (Tab); -- Accept_Button ("Open Folder")
         Key (Enter);
         pragma Assert (Action = Submit_Folder and then Selected_Folder (Dialog) = "notes");
         pragma Unreferenced (Btn_Y);

         --  Double-clicking a single file resets multi-select to that 1 file and submits.
         Handle (Dialog, (Kind => Double_Click, X => Row_X, Y => Row_Top + 2 * 24,
                          others => <>), 900, 400, Action);
         pragma Assert (Action = Submit
                        and then Selected_File_Count (Dialog) = 1
                        and then Selected_File_Name (Dialog, 1) = "02 track.mp3");

         Key (Escape);
         pragma Assert (Action = Cancelled and not Is_Open (Dialog));

         --  Single_Selection mode prevents Ctrl/Shift multi-selection.
         Show (Dialog, Open_File_Or_Folder, Audio_Files, "@vmhost/Band/",
               Title => "Single Pick", Selection => Single_Selection);
         Set_Places (Dialog, Places, Active_Place => 1);
         Set_Directory (Dialog, "@vmhost/Band/", Folders, Audio_Files,
                        Can_Go_Up => True, Active_Place => 1);
         pragma Assert (Selection (Dialog) = Single_Selection);
         Click (Row_X, Row_Top + 1 * 24);
         Handle (Dialog, (Kind => Pointer_Down, X => Row_X, Y => Row_Top + 3 * 24,
                          Control => True, others => <>), 900, 400, Action);
         Handle (Dialog, (Kind => Pointer_Up, X => Row_X, Y => Row_Top + 3 * 24,
                          Control => True, others => <>), 900, 400, Action);
         pragma Assert (Selected_File_Count (Dialog) = 1
                        and then Selected_File_Name (Dialog, 1) = "03 track.mp3");
         Key (Escape);

         --  Extension filter + All Files override (hides non-matching files, keeps folders).
         declare
            Mixed : CuBit.File_Selection.File_List;
            Audio_Filter : constant File_Filter :=
              Make_Filter ("Audio (*.mp3, *.flac)", ".mp3,.flac");
         begin
            pragma Assert (Matches_Filter ("song.MP3", Audio_Filter));
            pragma Assert (Matches_Filter ("track.flac", Audio_Filter));
            pragma Assert (not Matches_Filter ("cover.jpg", Audio_Filter));
            pragma Assert (not Matches_Filter ("notmp3", Audio_Filter));

            Append (Mixed, "01 intro.mp3", Accepted); pragma Assert (Accepted);
            Append (Mixed, "02 finale.FLAC", Accepted); pragma Assert (Accepted);
            Append (Mixed, "cover.jpg", Accepted); pragma Assert (Accepted);
            Append (Mixed, "notes.txt", Accepted); pragma Assert (Accepted);

            Show (Dialog, Open_File_Or_Folder, Mixed, "@vmhost/Album/",
                  Title => "Filtered Open",
                  Selection => Multi_Selection,
                  Filter => Audio_Filter);
            Set_Places (Dialog, Places, Active_Place => 1);
            Set_Directory (Dialog, "@vmhost/Album/", Folders, Mixed,
                           Can_Go_Up => True, Active_Place => 1);
            pragma Assert (not Showing_All_Files (Dialog)
                           and then Visible_File_Count (Dialog) = 2);

            --  Tab to Filter_Combo (File_List -> Name_Field -> Filter_Combo), open popup,
            --  render popup strictly inside Bounds, then select "All files (*)".
            Key (Tab); -- Name_Field
            Key (Tab); -- Filter_Combo
            Key (Enter); -- opens popup
            Buffer := [others => [others => 16#526272#]];
            Draw (C, Dialog, CuBit_Alloy);
            Frame_Box := Bounds (Dialog, 900, 400);
            for Y in Buffer'Range (1) loop
               for X in Buffer'Range (2) loop
                  if not Point_In_Rect (X, Y, Frame_Box) then
                     pragma Assert (Buffer (Y, X) = 16#526272#);
                  end if;
               end loop;
            end loop;
            --  Escape closes popup without closing dialog.
            Key (Escape);
            pragma Assert (Is_Open (Dialog) and then not Showing_All_Files (Dialog));

            --  Down on focused closed Filter_Combo switches to All files (*) immediately.
            Key (Down);
            pragma Assert (Showing_All_Files (Dialog)
                           and then Visible_File_Count (Dialog) = 4);

            --  Selecting cover.jpg and switching back to Audio filter clears hidden selection.
            Click (Row_X, Row_Top + 3 * 24); -- row 1=folder, 2=mp3, 3=flac, 4=cover.jpg
            pragma Assert (Selected_File_Count (Dialog) = 1
                           and then Selected_File_Name (Dialog, 1) = "cover.jpg");
            Key (Tab); -- Name_Field
            Key (Tab); -- Filter_Combo
            Key (Up);  -- back to Audio filter
            pragma Assert (not Showing_All_Files (Dialog)
                           and then Visible_File_Count (Dialog) = 2
                           and then Selected_File_Count (Dialog) = 0);

            --  Standalone Powerbox full-window mode fills (0, 0, W, H) with no inner titlebar.
            Set_Full_Window (Dialog, True);
            Frame_Box := Bounds (Dialog, 680, 450);
            pragma Assert (Frame_Box.x = 0 and then Frame_Box.y = 0
                           and then Frame_Box.w = 680 and then Frame_Box.h = 450);
            Buffer := [others => [others => 16#526272#]];
            Draw (C, Dialog, CuBit_Alloy);
            pragma Assert (Buffer (0, 0) = CuBit_Alloy.face);

            Key (Escape);
            pragma Assert (Action = Cancelled and not Is_Open (Dialog));
         end;
      end;
   end;
   Ada.Text_IO.Put_Line ("File dialog and Linux mock workspace tests PASS");
end Main;
