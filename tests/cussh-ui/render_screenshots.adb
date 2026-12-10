------------------------------------------------------------------------------
--  CuBit CuSSH Linux-Hosted UI Test & Screenshot Renderer
--
--  Renders CuSSH's real 3D-beveled CuBit.UI widgets (Tab_Strips, Toolbar,
--  Badge, Left Connections Drawer, Splits, Terminal, Right Per-Session
--  CuSSH_SFTP_Pane built on CuBit.UI.Tables with SFTP metadata, Popup_Menus,
--  Group_Box/Text_Field/Checkbox/Button/Keycaps) to an off-screen 1360x780
--  Canvas and writes PPM screenshots converted to PNG.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI; use CuBit.UI;
with CuBit.UI_Metrics;
with CuBit.UI.Controls;
with CuBit.UI.Drawers;
with CuBit.UI.Editor;
with CuBit.UI.Icons;
with CuBit.UI.Keycaps;
with CuBit.UI.Popup_Menus;
with CuBit.UI.Splits;
with CuBit.UI.State;
with CuBit.UI.Tab_Strips;
with CuBit.UI.Terminal;
with CuBit.UI.Widgets;
with CuSSH_SFTP_Client;
with CuSSH_SFTP_Pane;
with VT_Screen;

procedure Render_Screenshots is
   package M       renames CuBit.UI_Metrics;
   package Ed      renames CuBit.UI.Editor;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package Keycaps renames CuBit.UI.Keycaps;
   package Strips  renames CuBit.UI.Tab_Strips;
   package Splits  renames CuBit.UI.Splits;
   package Drawers renames CuBit.UI.Drawers;
   package Popups  renames CuBit.UI.Popup_Menus;
   package Widgets renames CuBit.UI.Widgets;
   package Term    renames CuBit.UI.Terminal;

   use type CuBit.UI.Controls.Control_ID;
   use type Ed.Sensitivity;

   W : constant Natural := 1360;
   H : constant Natural := 780;

   type Pixel_Array is array (0 .. W * H - 1) of Unsigned_32;
   type Pixel_Access is access Pixel_Array;
   Pixels : constant Pixel_Access := new Pixel_Array'(others => 0);

   function Make_Canvas return Canvas is
   begin
      return
        (addr               => Pixels (0)'Address,
         width              => W,
         height             => H,
         pitch              => W * 4,
         densityNumerator   => 1,
         densityDenominator => 1,
         originX            => 0,
         originY            => 0,
         clipEnabled        => True,
         clip               => (0, 0, W, H),
         inputClipEnabled   => False,
         inputClip          => (0, 0, 0, 0));
   end Make_Canvas;

   procedure Write_PPM (Filename : String) is
      use Ada.Streams;
      package SIO renames Ada.Streams.Stream_IO;
      F      : SIO.File_Type;
      Header : constant String := "P6" & ASCII.LF & "1360 780" & ASCII.LF & "255" & ASCII.LF;
      Row    : Stream_Element_Array (1 .. Stream_Element_Offset (W * 3));
      HBytes : Stream_Element_Array (1 .. Stream_Element_Offset (Header'Length));
   begin
      SIO.Create (F, SIO.Out_File, Filename);
      for I in Header'Range loop
         HBytes (Stream_Element_Offset (I - Header'First + 1)) :=
           Stream_Element (Character'Pos (Header (I)));
      end loop;
      SIO.Write (F, HBytes);
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P : constant Unsigned_32 := Pixels (Y * W + X);
               O : constant Stream_Element_Offset := Stream_Element_Offset (X * 3);
            begin
               Row (O + 1) := Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row (O + 2) := Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row (O + 3) := Stream_Element (P and 16#FF#);
            end;
         end loop;
         SIO.Write (F, Row);
      end loop;
      SIO.Close (F);
      Put_Line ("Wrote " & Filename);
   end Write_PPM;

   UI         : CuBit.UI.State.UI_State;
   Controls   : CuBit.UI.Controls.Control_Map;
   S1         : VT_Screen.Screen;
   Drawer     : Drawers.Drawer_State;
   DList      : Drawers.Shortcut_List;
   Files_Pane : CuSSH_SFTP_Pane.Pane_State;
   Entries    : constant CuSSH_SFTP_Client.Dir_Array_Access := new CuSSH_SFTP_Client.Dir_Entry_Array;
   Entry_Cnt  : Natural := 0;
   Weights    : Splits.Weights := [1 => 610, 2 => 520, others => 0];
   Popup_M    : Popups.Model;
   Popup_S    : Popups.Popup_State;
   Host_Ed    : Ed.Edit_State;
   Port_Ed    : Ed.Edit_State;
   User_Ed    : Ed.Edit_State;
   Pass_Ed    : Ed.Edit_State;

   procedure Add_Entry
     (Name   : String;
      Is_Dir : Boolean;
      Size   : Unsigned_64;
      Perms  : Unsigned_32;
      Mtime  : Unsigned_32)
   is
   begin
      Entry_Cnt := Entry_Cnt + 1;
      declare
         E : CuSSH_SFTP_Client.Dir_Entry renames Entries (Entry_Cnt);
      begin
         E := (others => <>);
         E.Name (1 .. Name'Length) := Name;
         E.Name_Len := Name'Length;
         E.Is_Dir := Is_Dir;
         E.Size := Size;
         E.Permissions := Perms;
         E.Mtime := Mtime;
      end;
   end Add_Entry;

   procedure Populate_Terminals is
      E  : constant Character := ASCII.ESC;
      NL : constant String := ASCII.CR & ASCII.LF;
   begin
      VT_Screen.Initialize (S1, 66, 36);
      VT_Screen.Write_String (S1, E & "]7;file://build-box/home/doc/git/cubit" & E & "\");
      VT_Screen.Write_String (S1, E & "[1;36mCuSSH 1.0" & E & "[0m | " &
        E & "[32mML-KEM-768+P256 (FIPS 203)" & E & "[0m | " &
        E & "[32mECDSA-P384" & E & "[0m | " &
        E & "[32mAES-256-GCM" & E & "[0m" & NL);
      VT_Screen.Write_String (S1, E & "[90mMultiplexed SSH-2: PTY shell + per-session SFTP v3 + tmux -CC" & E & "[0m" & NL & NL);
      VT_Screen.Write_String (S1, E & "[1;34mdoc@build-box" & E & "[0m:" & E & "[1;33m~/git/cubit" & E & "[0m$ jj status" & NL);
      VT_Screen.Write_String (S1, "Working copy changes:" & NL);
      VT_Screen.Write_String (S1, E & "[32mA " & E & "[0muserspace/lib/ssh/ssh_wire.adb" & NL);
      VT_Screen.Write_String (S1, E & "[32mA " & E & "[0muserspace/lib/ssh/ssh_kex.adb" & NL);
      VT_Screen.Write_String (S1, E & "[32mA " & E & "[0muserspace/lib/ssh/ssh_sftp.adb" & NL);
      VT_Screen.Write_String (S1, E & "[32mA " & E & "[0muserspace/apps/cussh/cussh_sftp_pane.adb" & NL);
      VT_Screen.Write_String (S1, E & "[33mM " & E & "[0muserspace/services/netstack/tcp_engine.adb" & NL);
      VT_Screen.Write_String (S1, E & "[33mM " & E & "[0muserspace/services/secrets/main.adb" & NL & NL);

      VT_Screen.Write_String (S1, E & "[1;34mdoc@build-box" & E & "[0m:" & E & "[1;33m~/git/cubit" & E & "[0m$ ./tests/terminal/build/main --bench" & NL);
      VT_Screen.Write_String (S1, E & "[1;32mPASS" & E & "[0m: VT500 jump-table + AVX2 scanner (0 unproved VCs)" & NL);
      VT_Screen.Write_String (S1, "  dense_ascii : " & E & "[1;36m751 MiB/s" & E & "[0m" & NL);
      VT_Screen.Write_String (S1, "  sgr_heavy   : " & E & "[1;36m530 MiB/s" & E & "[0m" & NL);
      VT_Screen.Write_String (S1, "  scrolling   : " & E & "[1;36m783 MiB/s" & E & "[0m" & NL & NL);

      VT_Screen.Write_String (S1, E & "[1;34mdoc@build-box" & E & "[0m:" & E & "[1;33m~/git/cubit" & E & "[0m$ python3 tests/ssh/run_sshd_interop.py" & NL);
      VT_Screen.Write_String (S1, "=== OpenSSH 10.5p1 interop (" & E & "[1;35mPQC-MLKEM768-P256" & E & "[0m) ===" & NL);
      VT_Screen.Write_String (S1, "  [SSH] KEX=KEX_MLKEM768_P256_SHA256 HK=HK_ECDSA_P384" & NL);
      VT_Screen.Write_String (S1, "  [SSH] Multiplexed PTY Shell + SFTP v3 open" & NL);
      VT_Screen.Write_String (S1, "  [SFTP] OPENDIR+READDIR+WRITE+STAT verified" & NL);
      VT_Screen.Write_String (S1, E & "[1;32mPASS (PQC-MLKEM768-P256)" & E & "[0m" & NL & NL);
      VT_Screen.Write_String (S1, E & "[1;34mdoc@build-box" & E & "[0m:" & E & "[1;33m~/git/cubit" & E & "[0m$ ");
   end Populate_Terminals;

   procedure Populate_Drawer_And_SFTP is
   begin
      --  Left Drawer: Global Connections & Active Sessions ONLY!
      Drawer.Open := True;
      Drawer.Width := 210;
      Drawers.Clear (DList);
      Drawers.Add_Section (DList, "CONNECTIONS");
      Drawers.Add_Shortcut (DList, "New SSH Connection...", Icons.Network, 1);
      Drawers.Add_Shortcut (DList, "QEMU Host (10.0.2.2)", Icons.Drive, 2);
      Drawers.Add_Shortcut (DList, "doc@build-box.lan", Icons.Drive, 3, Pinned => True);
      Drawers.Add_Shortcut (DList, "ops@prod-01.corp", Icons.Drive, 4);
      Drawers.Add_Shortcut (DList, "dev@arm-runner", Icons.Drive, 5);
      Drawers.Add_Section (DList, "ACTIVE SESSIONS");
      Drawers.Add_Shortcut (DList, "doc@build-box (PQC)", Icons.Drive, 10, Pinned => True);
      Drawers.Add_Shortcut (DList, "ops@prod-01 (P-384)", Icons.Drive, 11);

      --  Per-Session Right-Side SFTP Files Pane (CuBit.UI.Tables + metadata)
      CuSSH_SFTP_Pane.Initialize (Files_Pane);
      Files_Pane.Selected := 7;  --  Highlight AGENTS.md
      Files_Pane.Hovered := 3;   --  Hover userspace/
      --  Epoch timestamps around 2026-12-04 23:59 UTC (~1796428740)
      Add_Entry ("coordination", True,  0,        8#755#, 1_796_428_700);
      Add_Entry ("docs",         True,  0,        8#755#, 1_796_390_400);
      Add_Entry ("kernel",       True,  0,        8#755#, 1_796_428_740);
      Add_Entry ("tests",        True,  0,        8#755#, 1_796_428_500);
      Add_Entry ("userspace",    True,  0,        8#755#, 1_796_428_680);
      Add_Entry ("AGENTS.md",    False, 2_418,    8#644#, 1_796_422_100);
      Add_Entry ("README.md",    False, 11_840,   8#644#, 1_795_900_200);
      Add_Entry ("cussh.app",    False, 10_138_528, 8#755#, 1_796_428_740);
      Add_Entry ("flake.lock",   False, 19_412,   8#644#, 1_796_110_000);
      Add_Entry ("flake.nix",    False, 14_920,   8#644#, 1_796_110_000);
      Add_Entry ("init.ccl",     False, 4_810,    8#644#, 1_796_250_000);
      Add_Entry ("system.ccl",   False, 8_192,    8#644#, 1_796_428_600);
   end Populate_Drawer_And_SFTP;

   procedure Draw_Scene (Show_Popup : Boolean; Show_Modal : Boolean) is
      Colors    : constant Theme := Current_Theme;
      C         : constant Canvas := Make_Canvas;
      Damage    : constant Rect := (0, 0, W, H);
      Bg_UI     : CuBit.UI.State.UI_State;
      Y         : Natural := 0;
      Strip_R   : Rect;
      Bar_R     : Rect;
      Body_H    : Natural;
      Drawer_R  : Rect;
      Work_R    : Rect;
      Edge_R    : Rect;
      Pane_Rs   : Splits.Rect_Table;
      Div_Rs    : Splits.Rect_Table;
      Status_R  : Rect;
      Res       : Widget_Result;
      TB_H      : constant Natural := M.Control_Height + 10;
      Stat_H    : constant Natural := M.Row_Height + 6;
   begin
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Controls);
      Bg_UI := UI;
      if Show_Modal then
         Bg_UI.pointer.enabled := False;
      end if;
      Fill_Rect (C, (0, 0, W, H), Colors.panel);

      --  1. Top Tab Strip
      Strip_R := (0, Y, W, Strips.ROW_HEIGHT);
      Strips.Draw_Strip (C, Strip_R, Colors);
      Strips.Draw_Tab (C, Strip_R, 2, 1, Colors, "doc@build-box · ~/git/cubit",
                       Selected => True, Hot => False, Close => Strips.Close_Shown);
      Strips.Draw_Tab (C, Strip_R, 2, 2, Colors, "ops@prod-01 · /var/log",
                       Selected => False, Hot => False, Close => Strips.Close_Hidden);
      Strips.Draw_New_Tab (C, Strip_R, 2, Colors, Enabled => True, Hot => False, Pressed => False);
      Y := Y + Strips.ROW_HEIGHT;

      --  2. 3D Beveled Toolbar + PQC Crypto Badge
      Bar_R := (0, Y, W, TB_H);
      Widgets.Toolbar (C, Bar_R, Colors);
      declare
         BX     : Natural := 8;
         BY     : constant Natural := Y + 5;
         BH     : constant Natural := M.Control_Height;
         W_Conn : constant Natural := Widgets.Button_Width ("Connect") + 8;
         W_Spl  : constant Natural := Widgets.Button_Width ("Split Pane") + 8;
         W_Hst  : constant Natural := Widgets.Button_Width ("Hosts") + 8;
         W_Fil  : constant Natural := Widgets.Button_Width ("Session Files") + 8;
         Bdg    : constant String  := "ML-KEM-768+P256 · AES-256-GCM · tmux-CC";
         Bdg_W  : constant Natural := UI_Text_Width (Bdg) + 20;
      begin
         Widgets.Button (C, Bg_UI, Controls, 10, (BX, BY, W_Conn, BH), Damage, Colors, "Connect", Res, retainedInput => True);
         BX := BX + W_Conn + 6;
         Widgets.Button (C, Bg_UI, Controls, 11, (BX, BY, W_Spl, BH), Damage, Colors, "Split Pane", Res, retainedInput => True);
         BX := BX + W_Spl + 6;
         Widgets.Button (C, Bg_UI, Controls, 12, (BX, BY, W_Hst, BH), Damage, Colors, "Hosts", Res, retainedInput => True);
         BX := BX + W_Hst + 6;
         Widgets.Button (C, Bg_UI, Controls, 13, (BX, BY, W_Fil, BH), Damage, Colors, "Session Files", Res, retainedInput => True);
         Widgets.Badge (C, (W - Bdg_W - 8, BY + 1, Bdg_W, BH - 2), Colors, Bdg, Widgets.Badge_Good);
      end;
      Y := Y + TB_H;

      --  3. Left Connections Drawer + Active Session Workspace (Terminal | Per-Session SFTP Table)
      Body_H := H - Y - Stat_H;
      declare
         Body_Area : constant Rect := (0, Y, W, Body_H);
      begin
         Drawers.Layout (Drawer, Body_Area, Drawer_R, Work_R, Edge_R);
         Drawers.Draw (C, Controls, Drawer_R, Edge_R, DList, 8, 4, Colors, 21, False);

         Splits.Track (Controls, Work_R, 2, Weights, 180, 30, Pane_Rs, Div_Rs);
         Term.Draw
           (C, Pane_Rs (1), Colors, S1, Focused => (not Show_Modal),
            Selection => (Active => Show_Popup, Start_Row => 4, Start_Col => 2,
                          End_Row => 4, End_Col => 31));
         CuSSH_SFTP_Pane.Draw
           (Files_Pane, C, UI, Controls,
            Box         => Pane_Rs (2),
            Damage      => Damage,
            Colors      => Colors,
            Header_Base => 70,
            Current_Dir => "/home/doc/git/cubit",
            Entries     => Entries,
            Entry_Count => Entry_Cnt,
            Ready       => True,
            Hover_X     => 0,
            Hover_Y     => 0,
            Hover_Valid => False);
         Splits.Draw_Dividers (C, Controls, 2, Div_Rs, Colors, 30, 0, 0, False);
      end;

      --  4. Bottom 3D Status Bar with Raised Keycaps
      Status_R := (0, Y + Body_H, W, Stat_H);
      Draw_Status_Bar
        (C, Status_R, Colors,
         "Connected · ML-KEM-768+P256 · AES-256-GCM · Auto-push armed (1 file in CuBit Text)", "");
      declare
         Chord_New : constant Keys.Chord :=
           (Pressed => Keys.N, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]);
         Chord_Spl : constant Keys.Chord :=
           (Pressed => Keys.T, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]);
         Chord_Fil : constant Keys.Chord :=
           (Pressed => Keys.B, Modifiers => [Keys.Ctrl => True, others => False]);
         W3 : constant Natural := Keycaps.Plain_Label_Width ("Session Files", Chord_Fil);
         W2 : constant Natural := Keycaps.Plain_Label_Width ("Split", Chord_Spl);
         W1 : constant Natural := Keycaps.Plain_Label_Width ("Connect", Chord_New);
         KY : constant Natural := Status_R.y + (Stat_H - Keycaps.Height) / 2;
      begin
         Keycaps.Draw_Plain_Label (C, W - W3 - 10, KY, "Session Files", Chord_Fil, Colors);
         Keycaps.Draw_Plain_Label (C, W - W3 - W2 - 24, KY, "Split", Chord_Spl, Colors);
         Keycaps.Draw_Plain_Label (C, W - W3 - W2 - W1 - 38, KY, "Connect", Chord_New, Colors, Keycaps.Accent);
      end;

      --  5. Optional Right-Click SFTP STAT Context Popup Menu
      if Show_Popup then
         Popups.Clear (Popup_M);
         Popups.Add (Popup_M, Popups.ROOT, "Edit ssh_wire.adb in CuBit Text (Auto-Push)", 1,
                     Has_Icon => True, Picture => Icons.Document_File);
         Popups.Add (Popup_M, Popups.ROOT, "Download ssh_wire.adb to Documents", 2,
                     Has_Icon => True, Picture => Icons.Copy);
         Popups.Add_Separator (Popup_M, Popups.ROOT);
         Popups.Add (Popup_M, Popups.ROOT, "Copy Selection", 3,
                     Hint => (Pressed => Keys.C, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]),
                     Has_Icon => True, Picture => Icons.Copy);
         Popups.Add (Popup_M, Popups.ROOT, "Paste", 4,
                     Hint => (Pressed => Keys.V, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]),
                     Has_Icon => True, Picture => Icons.Paste);
         Popups.Add_Separator (Popup_M, Popups.ROOT);
         Popups.Add (Popup_M, Popups.ROOT, "Split Shell Pane", 5,
                     Hint => (Pressed => Keys.T, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]),
                     Has_Icon => True, Picture => Icons.Add_Pane);
         Popups.Add (Popup_M, Popups.ROOT, "Refresh Session Files", 6,
                     Has_Icon => True, Picture => Icons.Refresh);
         Popups.Open (Popup_S, Popup_M, 390, 200, (0, 0, W, H));
         Popups.Draw (C, Controls, Popup_S, Popup_M, Colors, 40);
      end if;

      --  6. Optional 3D Beveled Native Connect Modal (Draw_Pane + Draw_Text_Edit_Field + Keycaps)
      if Show_Modal then
         declare
            Title_H : constant Natural := M.Row_Height + 6;
            Pad     : constant Natural := 14;
            Row_Gap : constant Natural := 8;
            Field_H : constant Natural := M.Control_Height;
            Row_H   : constant Natural := Field_H + Row_Gap;
            Sub_H   : constant Natural := UI_Text_Height + 10;
            EChord  : constant Keys.Chord := (Pressed => Keys.Enter, Modifiers => Keys.No_Modifiers);
            XChord  : constant Keys.Chord := (Pressed => Keys.Escape, Modifiers => Keys.No_Modifiers);
            W_OK    : constant Natural := Widgets.Button_Width ("Connect", EChord) + 12;
            W_Can   : constant Natural := Widgets.Button_Width ("Cancel", XChord) + 12;
            Btn_H   : constant Natural := M.Control_Height + 2;
            Lbl_W   : constant Natural := Natural'Max (96, UI_Text_Width ("Username:") + 14);
            MW      : constant Natural := 540;
            MH      : constant Natural := Title_H + Pad + Sub_H + Row_H * 5 + 10 + Btn_H + Pad;
            MX      : constant Natural := (W - MW) / 2;
            MY      : constant Natural := (H - MH) / 3;
            Box     : constant Rect := (MX, MY, MW, MH);
            Inner_X : constant Natural := Box.x + Pad;
            Inner_W : constant Natural := Box.w - Pad * 2;
            Field_W : constant Natural := Inner_W - Lbl_W;
            MY_Cur  : Natural := Box.y + Title_H + Pad;
         begin
            CuBit.UI.Controls.Add_Surface (Controls, 57, Damage);
            Fill_Rect (C, (Box.x + 3, Box.y + 3, Box.w, Box.h), Colors.darkShadow);
            Draw_Pane (C, Box, Colors, "New SSH Connection");

            Draw_UI_Text_Transparent
              (With_Clip (C, Box), Inner_X, MY_Cur,
               "FIPS 140-3 · Post-Quantum ML-KEM-768 + AES-256-GCM", Colors.muted);
            MY_Cur := MY_Cur + Sub_H;

            Widgets.Label (C, (Inner_X, MY_Cur + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Host / IP:");
            CuBit.UI.Controls.Add (Controls, 50, (Inner_X + Lbl_W, MY_Cur, Field_W, Field_H), Damage, cursor => Pointer_Text);
            Draw_Text_Edit_Field
              (C, (Inner_X + Lbl_W, MY_Cur, Field_W, Field_H), Colors,
               Ed.Content (Host_Ed), Ed.Cursor (Host_Ed) - 1,
               Ed.Selection_First (Host_Ed) - 1, Ed.Selection_Last (Host_Ed) - 1,
               focused => True, hot => False);
            MY_Cur := MY_Cur + Row_H;

            Widgets.Label (C, (Inner_X, MY_Cur + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Port:");
            CuBit.UI.Controls.Add (Controls, 51, (Inner_X + Lbl_W, MY_Cur, 110, Field_H), Damage, cursor => Pointer_Text);
            Draw_Text_Edit_Field
              (C, (Inner_X + Lbl_W, MY_Cur, 110, Field_H), Colors,
               Ed.Content (Port_Ed), Ed.Cursor (Port_Ed) - 1,
               Ed.Selection_First (Port_Ed) - 1, Ed.Selection_Last (Port_Ed) - 1,
               focused => False, hot => False);
            MY_Cur := MY_Cur + Row_H;

            Widgets.Label (C, (Inner_X, MY_Cur + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Username:");
            CuBit.UI.Controls.Add (Controls, 52, (Inner_X + Lbl_W, MY_Cur, Field_W, Field_H), Damage, cursor => Pointer_Text);
            Draw_Text_Edit_Field
              (C, (Inner_X + Lbl_W, MY_Cur, Field_W, Field_H), Colors,
               Ed.Content (User_Ed), Ed.Cursor (User_Ed) - 1,
               Ed.Selection_First (User_Ed) - 1, Ed.Selection_Last (User_Ed) - 1,
               focused => False, hot => False);
            MY_Cur := MY_Cur + Row_H;

            Widgets.Label (C, (Inner_X, MY_Cur + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Password:");
            CuBit.UI.Controls.Add (Controls, 53, (Inner_X + Lbl_W, MY_Cur, Field_W, Field_H), Damage, cursor => Pointer_Text);
            Draw_Text_Edit_Field
              (C, (Inner_X + Lbl_W, MY_Cur, Field_W, Field_H), Colors,
               Ed.Content (Pass_Ed), Ed.Cursor (Pass_Ed) - 1,
               Ed.Selection_First (Pass_Ed) - 1, Ed.Selection_Last (Pass_Ed) - 1,
               focused => False, hot => False, masked => True, mask => Per_Character);
            MY_Cur := MY_Cur + Row_H;

            CuBit.UI.Controls.Add (Controls, 54, (Inner_X + Lbl_W, MY_Cur, Field_W, Field_H), Damage);
            Draw_Checkbox (C, (Inner_X + Lbl_W, MY_Cur + (Field_H - 18) / 2, 18, 18), Colors,
                           checked => True, hot => False, active => False);
            Widgets.Label (C, (Inner_X + Lbl_W + 26, MY_Cur + (Field_H - UI_Text_Height) / 2, Field_W - 28, Field_H), Colors,
                           "Persistent remote session (stock tmux -CC)");
            MY_Cur := MY_Cur + Row_H + 10;

            Widgets.Button (C, UI, Controls, 56,
                            (Inner_X + Inner_W - W_OK - W_Can - 8, MY_Cur, W_Can, Btn_H),
                            Damage, Colors, "Cancel", Res, retainedInput => True, hint => XChord);
            Widgets.Button (C, UI, Controls, 55,
                            (Inner_X + Inner_W - W_OK, MY_Cur, W_OK, Btn_H),
                            Damage, Colors, "Connect", Res, retainedInput => True, hint => EChord, shade => Keycaps.Accent);
         end;
      end if;
      CuBit.UI.State.Finish_Frame (UI);
   end Draw_Scene;

   procedure Run_UX_Tests is
      Acc     : Boolean;
      Chg     : Boolean;
      Handled : Boolean;
      Hit_ID  : CuBit.UI.Controls.Control_ID;
      Btn_Box : Rect;
      Mod_Box : Rect;
   begin
      --  1. Default system theme check (CuBit_Alloy light theme, NOT hardcoded Mirage!)
      if Current_Theme.panel /= CuBit_Alloy.panel or else Current_Theme.panel = Mirage.panel then
         raise Program_Error with "Default Current_Theme must match CuBit_Alloy system theme";
      end if;

      --  2. Native CuBit.UI.Editor tests: typing, arrows, word jump, selection, Backspace/Delete, Sensitive wipe
      Ed.Initialize (Host_Ed, "10.0.2.2", Acc, Ed.Ordinary);
      if not Acc or else Ed.Content (Host_Ed) /= "10.0.2.2" then
         raise Program_Error with "Host_Ed initialize failed";
      end if;
      Ed.Move (Host_Ed, Ed.Move_Start);
      Ed.Move (Host_Ed, Ed.Move_Word_Right, Extend_Selection => True);
      Ed.Backspace (Host_Ed, Chg);
      if not Chg or else Ed.Content (Host_Ed) /= ".0.2.2" then
         raise Program_Error with "Word select + Backspace failed: got " & Ed.Content (Host_Ed);
      end if;
      Ed.Insert (Host_Ed, "192", Chg);
      if not Chg or else Ed.Content (Host_Ed) /= "192.0.2.2" then
         raise Program_Error with "Insert at caret failed: got " & Ed.Content (Host_Ed);
      end if;
      Ed.Select_All (Host_Ed);
      if Ed.Selected_Text (Host_Ed) /= "192.0.2.2" then
         raise Program_Error with "Select_All failed";
      end if;
      Ed.Initialize (Host_Ed, "build-box.lan", Acc, Ed.Ordinary);
      Ed.Place_Cursor (Host_Ed, Ed.Text_Position (UI_Text_Position_At ("build-box.lan", UI_Text_Width ("build-")) + 1));
      if Ed.Cursor (Host_Ed) /= 7 then
         raise Program_Error with "UI_Text_Position_At caret placement failed:" & Ed.Cursor (Host_Ed)'Image;
      end if;
      --  Select "box" for visual verification in screenshot
      Ed.Move (Host_Ed, Ed.Move_Word_Right, Extend_Selection => True);

      Ed.Initialize (Port_Ed, "22", Acc, Ed.Ordinary);
      Ed.Initialize (User_Ed, "doc", Acc, Ed.Ordinary);
      Ed.Initialize (Pass_Ed, "pqc-secret-99", Acc, Ed.Sensitive);
      if Ed.Kind_Of (Pass_Ed) /= Ed.Sensitive or else Ed.Length (Pass_Ed) /= 13 then
         raise Program_Error with "Pass_Ed Sensitive setup failed";
      end if;

      --  3. Multi-frame Control_Map validity + retained toolbar button press/drag-cancel/release-activate
      Draw_Scene (Show_Popup => False, Show_Modal => False);
      Draw_Scene (Show_Popup => False, Show_Modal => False);
      if not CuBit.UI.Controls.Is_Valid (Controls) then
         raise Program_Error with "Control_Map became invalid across consecutive frames";
      end if;
      Btn_Box := CuBit.UI.Controls.Bounds (Controls, 10);
      if CuBit.UI.Is_Empty (Btn_Box) then
         raise Program_Error with "Toolbar Connect button (ID 10) missing from Control_Map";
      end if;

      --  Press inside Connect button, drag outside, release -> must NOT activate!
      CuBit.UI.Controls.Dispatch_Pointer (Controls, 10, CuBit.UI.Controls.Pointer_Press, Btn_Box.x + 4, Btn_Box.y + 4, Chg, Handled);
      if not Handled or else not CuBit.UI.Controls.Is_Active (Controls, 10) then
         raise Program_Error with "Retained Connect button did not enter active state on press";
      end if;
      CuBit.UI.Controls.Dispatch_Pointer (Controls, 10, CuBit.UI.Controls.Pointer_Release, Btn_Box.x + 400, Btn_Box.y + 200, Chg, Handled);
      if CuBit.UI.Controls.Take_Activated (Controls, 10) then
         raise Program_Error with "Drag-off release falsely activated Connect button";
      end if;

      --  Press inside Connect button, release inside -> MUST activate!
      CuBit.UI.Controls.Dispatch_Pointer (Controls, 10, CuBit.UI.Controls.Pointer_Press, Btn_Box.x + 4, Btn_Box.y + 4, Chg, Handled);
      CuBit.UI.Controls.Dispatch_Pointer (Controls, 10, CuBit.UI.Controls.Pointer_Release, Btn_Box.x + 6, Btn_Box.y + 6, Chg, Handled);
      if not CuBit.UI.Controls.Take_Activated (Controls, 10) then
         raise Program_Error with "Release inside Connect button did not activate";
      end if;

      --  4. Modal hit isolation: background toolbar click hits modal shield (57), NOT toolbar Connect (10);
      --     modal Connect button (55) activates cleanly across frames and text fields carry Pointer_Text cursor!
      Draw_Scene (Show_Popup => False, Show_Modal => True);
      if not CuBit.UI.Controls.Is_Valid (Controls) then
         raise Program_Error with "Control_Map invalid with modal open";
      end if;
      Hit_ID := CuBit.UI.Controls.Hit (Controls, Btn_Box.x + 4, Btn_Box.y + 4);
      if Hit_ID /= 57 then
         raise Program_Error with "Modal shield failed to block background button; hit=" & Hit_ID'Image;
      end if;
      if CuBit.UI.Controls.Cursor (Controls, 50) /= Pointer_Text then
         raise Program_Error with "Modal Host text field missing Pointer_Text I-beam cursor";
      end if;
      Mod_Box := CuBit.UI.Controls.Bounds (Controls, 55);
      CuBit.UI.Controls.Dispatch_Pointer (Controls, 55, CuBit.UI.Controls.Pointer_Press, Mod_Box.x + 4, Mod_Box.y + 4, Chg, Handled);
      --  Simulate intermediate repaint while held (must preserve retained active state!)
      Draw_Scene (Show_Popup => False, Show_Modal => True);
      if not CuBit.UI.Controls.Is_Active (Controls, 55) then
         raise Program_Error with "Modal Connect button lost retained active state across repaint";
      end if;
      CuBit.UI.Controls.Dispatch_Pointer (Controls, 55, CuBit.UI.Controls.Pointer_Release, Mod_Box.x + 4, Mod_Box.y + 4, Chg, Handled);
      if not CuBit.UI.Controls.Take_Activated (Controls, 55) then
         raise Program_Error with "Modal Connect button did not activate on release";
      end if;

      --  5. Sensitive password wipe check
      Ed.Wipe (Pass_Ed);
      if Ed.Length (Pass_Ed) /= 0 or else Ed.Kind_Of (Pass_Ed) /= Ed.Sensitive then
         raise Program_Error with "Pass_Ed Wipe failed";
      end if;
      --  Re-populate Pass_Ed for screenshot rendering
      Ed.Initialize (Pass_Ed, "pqc-secret-99", Acc, Ed.Sensitive);
      Put_Line ("PASS: All CuSSH Linux-hosted UX interaction tests passed!");
   end Run_UX_Tests;

   Out_Dir : constant String :=
     (if Ada.Command_Line.Argument_Count >= 1
      then Ada.Command_Line.Argument (1)
      else "tests/cussh-ui/build");
begin
   Populate_Terminals;
   Populate_Drawer_And_SFTP;
   Run_UX_Tests;

   --  Render in default CuBit desktop system theme (CuBit_Alloy)
   Set_Theme (CuBit_Alloy);
   Draw_Scene (Show_Popup => False, Show_Modal => False);
   Write_PPM (Out_Dir & "/cussh-workspace.ppm");

   Draw_Scene (Show_Popup => True, Show_Modal => False);
   Write_PPM (Out_Dir & "/cussh-context-menu.ppm");

   Draw_Scene (Show_Popup => False, Show_Modal => True);
   Write_PPM (Out_Dir & "/cussh-connect-modal.ppm");

   --  Also verify live theme switch to CuBit_Alloy_Dark
   Set_Theme (CuBit_Alloy_Dark);
   Draw_Scene (Show_Popup => False, Show_Modal => True);
   Write_PPM (Out_Dir & "/cussh-connect-modal-dark.ppm");

   Put_Line ("PASS: Rendered 4 updated CuSSH hosted UI screenshots (CuBit_Alloy + CuBit_Alloy_Dark)");
end Render_Screenshots;
