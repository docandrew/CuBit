------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native CuBit Amp — WinAmp-inspired Music Player & Internet Radio
--  (music.app, APP-010.11): streams live lossless Ogg-FLAC Internet Radio over
--  tls.svc, decodes & resamples to 48 kHz S16LE in a background thread, feeds
--  mixer.svc smoothly every 2 ms via a dedicated audio thread (zero underruns),
--  drives a 30 Hz live LCD & 16-band spectrum ONLY while playing (0% idle CPU),
--  and publishes com.cubit-os.music.now-playing.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Audio;
with CuBit.Audio_Codecs;
with CuBit.Console_Route;
with CuBit.Filesystem.Client;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Handles.Startup;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Settings;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.File_Browser;
with CuBit.UI.Input;
with CuBit.UI.State;
with Music_CCL;
with Music_Model;
with Music_Stream;
with Music_View;
with Startup;

procedure Main is
   use ASCII;
   package MM renames Music_Model;
   package MV renames Music_View;
   package AC renames CuBit.Audio_Codecs;
   package MS renames Music_Stream;
   package FB renames CuBit.UI.File_Browser;
   package FS renames CuBit.Filesystems;
   package FSC renames CuBit.Filesystem.Client;
   package H  renames CuBit.Handles;
   package Stations_Setting renames Startup.Settings.Music_App_Stations;
   use type CuBit.Streams.StreamId, MV.Host_Action, MM.Play_Status,
            MS.Stream_State, CuBit.UI.App.Open_Result, CuBit.Audio.StreamHandle,
            CuBit.Settings.Outcome, FB.Byte_Array_Ptr,
            FSC.Outcome_Kind;

   INITIAL_WIDTH  : constant Positive := MV.FULL_WIDTH;
   INITIAL_HEIGHT : constant Positive := MV.FULL_HEIGHT;
   MIN_WIDTH      : constant Positive := 760;
   MIN_HEIGHT     : constant Positive := MV.MINI_HEIGHT;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("music-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased MV.View_State;

   Now_Playing_Outlet    : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Audio_Stream          : CuBit.Audio.StreamHandle := CuBit.Audio.NULL_STREAM;
   Pending_Action        : MV.Host_Action := MV.Action_None;
   Last_Tick_Ms          : Unsigned_64 := 0;
   Active_Stream_URL     : AC.Text_128;
   Active_Stream_Running : Boolean := False;
   Last_Net_State        : MS.Stream_State := MS.State_Idle;
   Is_Mini_Window        : Boolean := False;
   Saved_Full_Width      : Positive := MV.FULL_WIDTH;
   Saved_Full_Height     : Positive := MV.FULL_HEIGHT;
   FS_Endpoint           : H.Endpoint := H.No_Endpoint;

   Default_Asset_Path : constant String := "@system/Assets/cubit-radio/1/stations.ccl";

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   procedure Save_Stations_To_Config is
      Buf    : String (1 .. CuBit.Settings.Maximum_Text);
      Len    : Natural := 0;
      Ignore : CuBit.Settings.Change_Outcome;
      pragma Warnings (Off, Ignore);
   begin
      MM.Format_Stations_CCL (View.Model, Buf, Len);
      if Len > 0 and then Len <= CuBit.Settings.Maximum_Text then
         Stations_Setting.Write (CuBit.Settings.To_Text (Buf (1 .. Len)), Ignore);
      end if;
   end Save_Stations_To_Config;

   procedure Load_Default_Asset_Stations (Loaded : out Natural) is
      Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      LoanOK    : Boolean := False;
      Open_Rep  : FS.Open_Reply;
      Outcome   : FSC.Outcome_Kind := FSC.Service_Unavailable;
      Close_Out : FSC.Outcome_Kind := FSC.Service_Unavailable;
      Bytes_Rd  : Unsigned_64 := 0;
      Buf       : String (1 .. 8_192) := [others => ' '];
      Total     : Natural := 0;
   begin
      Loaded := 0;
      if not H.Valid (FS_Endpoint) then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (2, Loan, LoanOK);
      if not LoanOK then
         return;
      end if;
      FSC.Open_File
        (Target      => FS_Endpoint,
         Path        => Default_Asset_Path,
         Options     => FS.OPEN_READ_ONLY,
         Loan        => Loan,
         Reply       => Open_Rep,
         Outcome     => Outcome,
         Deadline_Ms => 2_000);
      if Outcome /= FSC.Done then
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;
      FSC.Read_At
        (Target      => FS_Endpoint,
         Handle      => Open_Rep.Handle,
         Offset      => 0,
         Count       => Unsigned_64 (Buf'Length),
         Loan        => Loan,
         Bytes_Read  => Bytes_Rd,
         Outcome     => Outcome,
         Deadline_Ms => 2_000);
      if Outcome = FSC.Done then
         Total := Natural (Unsigned_64'Min (Unsigned_64 (Buf'Length), Bytes_Rd));
         if Total > 0 then
            declare
               RView : constant String (1 .. Total) with Import, Address => Loan.Base;
            begin
               Buf (1 .. Total) := RView;
            end;
         end if;
      end if;
      FSC.Close_File
        (Target      => FS_Endpoint,
         Handle      => Open_Rep.Handle,
         Outcome     => Close_Out,
         Deadline_Ms => 1_000);
      pragma Unreferenced (Close_Out);
      CuBit.Memory_Loans.Close (Loan);

      if Total > 0 then
         MM.Parse_Stations_CCL (View.Model, Buf (1 .. Total), Replace => True, Loaded_Count => Loaded);
      end if;
   end Load_Default_Asset_Stations;

   procedure Load_Stations_On_Startup is
      R   : constant Stations_Setting.Reading := Stations_Setting.Read;
      Cnt : Natural := 0;
   begin
      if R.Kind = CuBit.Settings.Present then
         MM.Parse_Stations_CCL
           (View.Model, CuBit.Settings.Image (R.Item), Replace => True, Loaded_Count => Cnt);
         if Cnt > 0 then
            MV.Set_Status (View, "Loaded" & Natural'Image (Cnt) & " radio stations from Config");
            return;
         end if;
      end if;

      Load_Default_Asset_Stations (Cnt);
      if Cnt > 0 then
         MV.Set_Status (View, "Loaded" & Natural'Image (Cnt) & " default stations from Assets/cubit-radio");
      end if;
   end Load_Stations_On_Startup;

   procedure Publish_Now_Playing is
      Buf : String (1 .. 512);
      Len : Natural := 0;
   begin
      if Now_Playing_Outlet = CuBit.Streams.NO_STREAM then return; end if;
      Music_CCL.Format_Now_Playing_Outlet (View.Model, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Now_Playing_Outlet, Buf (1 .. Len) & LF);
      end if;
   end Publish_Now_Playing;

   procedure Sync_DSP_State is
   begin
      MS.Sync_DSP
        (View.Model.EQ, View.Model.Volume_Pct, View.Model.Muted, View.Model.Balance);
   end Sync_DSP_State;

   procedure Sync_Playback is
   begin
      Sync_DSP_State;
      if MM.Has_Active (View.Model)
        and then View.Model.Tracks (View.Model.Active_Track).Is_Stream
      then
         declare
            T   : MM.Track_Entry renames View.Model.Tracks (View.Model.Active_Track);
            URL : constant String := AC.Image (T.Location);
         begin
            if View.Model.Status = MM.State_Playing then
               if not Active_Stream_Running or else URL /= AC.Image (Active_Stream_URL) then
                  AC.Set_Text (Active_Stream_URL, URL);
                  Active_Stream_Running := True;
                  View.Model.Stream_Live := False;
                  MS.Tune_Live_URL (URL);
                  MV.Set_Status (View, "Connecting to " & AC.Image (T.Artist) & "...");
               else
                  MS.Set_Paused (False);
               end if;
            elsif View.Model.Status = MM.State_Paused then
               if Active_Stream_Running then
                  MS.Set_Paused (True);
               end if;
            else
               if Active_Stream_Running then
                  MS.Stop_Playback;
                  Active_Stream_Running := False;
               end if;
               View.Model.Stream_Live := False;
               AC.Set_Text (Active_Stream_URL, "");
            end if;
         end;
      else
         if Active_Stream_Running then
            MS.Stop_Playback;
            Active_Stream_Running := False;
         end if;
         View.Model.Stream_Live := False;
         AC.Set_Text (Active_Stream_URL, "");
      end if;
   end Sync_Playback;

   procedure Sync_Window_Size is
      Want_Mini : constant Boolean :=
        not View.Model.Show_EQ and then not View.Model.Show_Playlist;
      OK        : Boolean := False;
      pragma Warnings (Off, OK);
   begin
      if Want_Mini and then not Is_Mini_Window then
         Saved_Full_Width  := Positive'Max (MIN_WIDTH, CuBit.UI.App.Width (Win));
         Saved_Full_Height := Positive'Max (520, CuBit.UI.App.Height (Win));
         Is_Mini_Window := True;
         CuBit.UI.App.Request_Size
           (Win, MV.MINI_WIDTH, MV.MINI_HEIGHT, MIN_WIDTH, MIN_HEIGHT, OK);
      elsif not Want_Mini and then Is_Mini_Window then
         Is_Mini_Window := False;
         CuBit.UI.App.Request_Size
           (Win, Saved_Full_Width, Saved_Full_Height, MIN_WIDTH, MIN_HEIGHT, OK);
      end if;
   end Sync_Window_Size;

   procedure Execute_Action (Act : MV.Host_Action) is
   begin
      case Act is
         when MV.Action_None =>
            null;
         when MV.Action_Now_Playing_Changed =>
            Sync_Playback;
            Publish_Now_Playing;
         when MV.Action_Layout_Changed =>
            Sync_Window_Size;
         when MV.Action_Stations_Changed =>
            Save_Stations_To_Config;
            Sync_Playback;
            Publish_Now_Playing;
         when MV.Action_Import_Stations =>
            FB.Open
              (Title          => "Import Radio Stations",
               Default_Folder => "@home/Music/",
               Kind_Label     => "Playlist",
               Empty_Label    => "No .ccl, .m3u, or .pls station files in this folder.");
         when MV.Action_Reset_Stations =>
            declare
               Cnt : Natural := 0;
            begin
               Load_Default_Asset_Stations (Cnt);
               if Cnt > 0 then
                  Save_Stations_To_Config;
                  MV.Set_Status (View, "Restored" & Natural'Image (Cnt) & " default stations & saved to Config");
               else
                  MV.Set_Status (View, "Default station asset not found");
               end if;
            end;
         when MV.Action_Export_M3U =>
            declare
               Buf : String (1 .. 2048);
               Len : Natural := 0;
            begin
               MM.Export_M3U (View.Model, Buf, Len);
               MV.Set_Status (View, "Exported #EXTM3U playlist (" & Trim_Nat (Len) & " bytes)");
               Publish_Now_Playing;
            end;
         when MV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : MV.Host_Action := MV.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      MV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      if FB.Is_Open then
         FB.Draw (C, Colors);
      end if;
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= MV.Action_None then
         Pending_Action := Act;
      end if;
      Sync_DSP_State;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - T0);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Act     : MV.Host_Action := MV.Action_None;
      Handled : Boolean := False;
      Changed : Boolean := False;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         declare
            CW : constant Natural := CuBit.UI.App.Width (Win_Arg);
            CH : constant Natural := CuBit.UI.App.Height (Win_Arg);
         begin
            --  If the user manually drag-resized out of Mini Mode, keep
            --  Is_Mini_Window accurate so toggling EQ/PL later still resizes.
            if Is_Mini_Window and then CH > MV.MINI_HEIGHT + 40 then
               Is_Mini_Window := False;
               Saved_Full_Width  := Positive'Max (MIN_WIDTH, CW);
               Saved_Full_Height := Positive'Max (520, CH);
            elsif not Is_Mini_Window and then CH > MV.MINI_HEIGHT + 40 then
               Saved_Full_Width  := Positive'Max (MIN_WIDTH, CW);
               Saved_Full_Height := Positive'Max (520, CH);
            end if;
         end;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      elsif MV.Has_Open_Help (View) then
         if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
            MV.Handle_Help_Key (View, CuBit.UI.Input.Chord_Of (Event), Handled);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                           | CuBit.UI.App.INPUT_POINTER_DOWN
                           | CuBit.UI.App.INPUT_POINTER_UP
         then
            declare
               PA : constant CuBit.UI.Controls.Pointer_Action :=
                 (case Event.kind is
                     when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                     when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                     when others                          => CuBit.UI.Controls.Pointer_Move);
            begin
               MV.Handle_Help_Pointer
                 (View, PA, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Handled);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end;
         end if;
         return;
      elsif FB.Is_Open then
         FB.Handle_Input
           (Event, CuBit.UI.App.Width (Win_Arg), CuBit.UI.App.Height (Win_Arg), Handled);
         if Handled then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         MV.Dismiss_Tooltip (View, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
         end if;
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            MV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then Changed := True; end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            MV.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Handled, Act);
            if Handled then Changed := True; end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         MV.Dismiss_Tooltip (View, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
         end if;
         declare
            X  : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y  : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            DY : constant Integer := CuBit.UI.Input.Pointer_Wheel_Delta (Event);
         begin
            MV.Handle_Wheel (View, X, Y, DY, Handled);
            if Handled then Changed := True; end if;
         end;
      elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                        | CuBit.UI.App.INPUT_POINTER_DOWN
                        | CuBit.UI.App.INPUT_POINTER_UP
      then
         declare
            X   : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y   : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, X, Y);
            PA  : constant CuBit.UI.Controls.Pointer_Action :=
              (case Event.kind is
                  when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                  when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                  when others                          => CuBit.UI.Controls.Pointer_Move);
         begin
            if Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               MV.Update_Tooltip_Pointer (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            else
               MV.Dismiss_Tooltip (View, Tip_Dmg);
            end if;
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
            end if;
            MV.Handle_Pointer (View, Controls, Hit, PA, Handled, Act);
            if Handled
              or else (Event.kind in CuBit.UI.App.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_POINTER_UP
                       and then CuBit.UI.Is_Empty (Dirty))
            then
               Changed := True;
            end if;
         end;
      end if;

      if Act = MV.Action_Close then
         Running := False;
         return;
      elsif Act /= MV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Sync_DSP_State;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due : constant Unsigned_64 := MV.Next_Tooltip_Deadline (View);
      Play_Due : Unsigned_64 := 0;
   begin
      if Pending_Action /= MV.Action_None then
         return 1;
      end if;
      if View.Model.Status = MM.State_Playing then
         Play_Due := (if Last_Tick_Ms = 0 then Now + 33 else Last_Tick_Ms + 33);
      end if;
      if Play_Due = 0 then
         return Tip_Due;
      elsif Tip_Due = 0 then
         return Play_Due;
      else
         return Unsigned_64'Min (Play_Due, Tip_Due);
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      DeltaM  : Positive := 33;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      MV.Tick_Tooltip (View, Now, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
      end if;
      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;

      if View.Model.Status = MM.State_Playing then
         if Last_Tick_Ms /= 0 and then Now > Last_Tick_Ms then
            DeltaM := Positive (Unsigned_64'Min (100, Now - Last_Tick_Ms));
         end if;
         Last_Tick_Ms := Now;

         Sync_DSP_State;

         declare
            Spec        : AC.Spectrum_State;
            St          : MS.Stream_State;
            Buf_Ms      : Natural;
            Underruns   : Unsigned_32;
            Has_Meta    : Boolean;
            Art, Tit    : AC.Text_64;
            Err_Msg     : AC.Text_64;
         begin
            MS.Poll_Status (Spec, St, Buf_Ms, Underruns, Has_Meta, Art, Tit, Err_Msg);
            View.Model.Spectrum    := Spec;
            View.Model.Stream_Live := (St = MS.State_Live);

            if Has_Meta then
               MM.Apply_Stream_Metadata (View.Model, AC.Image (Art), AC.Image (Tit));
               Publish_Now_Playing;
            end if;

            if St = MS.State_Live then
               View.Model.Position_Ms := View.Model.Position_Ms + DeltaM;
            end if;

            if St /= Last_Net_State or else Has_Meta or else St = MS.State_Buffering then
               Last_Net_State := St;
               case St is
                  when MS.State_Connecting =>
                     if MM.Has_Active (View.Model) then
                        MV.Set_Status (View, "Connecting via TLS to " & AC.Image (View.Model.Tracks (View.Model.Active_Track).Album) & "...");
                     else
                        MV.Set_Status (View, "Connecting via TLS...");
                     end if;
                  when MS.State_Buffering =>
                     declare
                        Fmt_S : constant String :=
                          (if MM.Has_Active (View.Model)
                           then AC.Format_Tag (View.Model.Tracks (View.Model.Active_Track).Format)
                           else "Audio");
                     begin
                        MV.Set_Status
                          (View, "Buffering live " & Fmt_S & " (" & Trim_Nat (Buf_Ms) & " ms)...");
                     end;
                  when MS.State_Live =>
                     MV.Clear_Stream_Error (View);
                     MV.Clear_Status (View);
                  when MS.State_Error =>
                     MV.Set_Stream_Error (View, "Stream error: " & AC.Image (Err_Msg));
                  when MS.State_Paused | MS.State_Idle =>
                     null;
               end case;
            end if;
            pragma Unreferenced (Underruns);
         end;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      else
         Last_Tick_Ms := 0;
      end if;
   end On_Deadline;

   procedure On_Activity
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Loaded      : FB.Loaded_File;
      Got_File    : Boolean := False;
      Dlg_Updated : Boolean := False;
   begin
      FB.Poll_Activity (Loaded, Got_File, Dlg_Updated);
      if Got_File and then Loaded.Ok and then Loaded.Data /= null and then Loaded.Length > 0 then
         declare
            Text : String (1 .. Loaded.Length);
            Added_Cnt : Natural := 0;
         begin
            for I in 1 .. Loaded.Length loop
               Text (I) := Character'Val (Loaded.Data.all (I));
            end loop;
            MM.Import_Stations_Text (View.Model, Text, Added_Cnt);
            if Added_Cnt > 0 then
               Save_Stations_To_Config;
               MV.Set_Status
                 (View, "Imported" & Natural'Image (Added_Cnt) & " stations from "
                  & Loaded.Name (1 .. Loaded.Name_Len) & " & saved to Config");
            else
               MV.Set_Status (View, "No new https:// stations found in " & Loaded.Name (1 .. Loaded.Name_Len));
            end if;
         end;
         FB.Free_Bytes (Loaded.Data);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      elsif Dlg_Updated then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Activity;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      On_Activity   => On_Activity,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Mixer_EP     : constant H.Endpoint := Unwrap_Endpoint (Startup.Mixer);
   TLS_EP       : constant H.Endpoint := Unwrap_Endpoint (Startup.Tls);
   FS_EP        : constant H.Endpoint := Unwrap_Endpoint (Startup.Filesystem);
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("music-app: starting CuBit Amp" & LF);
   CuBit.Logging.Announce ("music-app: started", Announced, Startup.Logstore);

   MV.Initialize (View, Seed_Demo => False);
   FS_Endpoint := FS_EP;
   FB.Start (FS_EP);
   Load_Stations_On_Startup;
   if H.Valid (Mixer_EP) then
      CuBit.Audio.Bind (Mixer_EP);
      Audio_Stream := CuBit.Audio.open (48000, 2, CuBit.Audio.DIRECTION_OUTPUT);
      View.Model.Mixer_Online := (Audio_Stream /= CuBit.Audio.NULL_STREAM);
   end if;

   MS.Start (TLS_EP, Audio_Stream);
   Sync_DSP_State;

   Now_Playing_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.music.now-playing");
   Publish_Now_Playing;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title            => "CuBit Amp - Music Player",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("music-app: failed to open window" & LF);
      MS.Stop_All;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   MS.Stop_All;
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
