------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuSSH native CuBit desktop platform entrypoint.
--
--  @description
--  Initializes SPARKTLS.RBG (FIPS 140-3 HMAC-DRBG + software integrity test),
--  opens a native resizable CuBit.UI.App window, and pumps non-blocking
--  netstack TCP channels, multiplexed FIPS/PQC SSH-2 + SFTP v3 sessions,
--  optional stock `tmux -CC` control mode, and automatic CuBit Text push-back.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Keys;
with CuBit.Launch_Arguments;
with CuBit.Launching;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with SPARKTLS.RBG;
with CuSSH_View;
with Startup;

procedure Main is
   use type CuBit.UI.Clipboard.Outcome;
   use type CuBit.Launching.Launch_Result;

   PRIMARY_BUTTON   : constant Unsigned_64 := 1;
   SECONDARY_BUTTON : constant Unsigned_64 := 2;
   CODE_POINT_MASK  : constant Unsigned_64 := 16#FFFF_FFFF#;
   RESYNC_MOD_SHIFT : constant := 32;

   INITIAL_WIDTH  : constant := 1024;
   INITIAL_HEIGHT : constant := 680;
   MINIMUM_WIDTH  : constant := 640;
   MINIMUM_HEIGHT : constant := 420;

   Win       : CuBit.UI.App.Window;
   UI        : CuBit.UI.State.UI_State;
   Controls  : CuBit.UI.Controls.Control_Map;
   App       : CuSSH_View.App_State;
   Buttons   : Unsigned_64 := 0;
   Modifiers : Unsigned_64 := 0;
   RBG_Ready : Boolean := False;
   Opened    : Boolean := False;

   procedure Flush_Outboxes (Dirty : in out Rect) is
      Clip_Res  : CuBit.UI.Clipboard.Outcome;
      Paste_Buf : String (1 .. 4096);
      Paste_Len : Natural := 0;
      Paste_Knd : CuBit.UI.Clipboard.Sensitivity;
      Chg       : Boolean := False;
   begin
      if App.Copy_Pending then
         App.Copy_Pending := False;
         CuBit.UI.Clipboard.Copy_Text
           (CuBit.UI.App.Surface_ID (Win),
            App.Copy_Out (1 .. App.Copy_Len),
            CuBit.UI.Clipboard.Ordinary,
            Clip_Res);
      end if;

      if App.Paste_Req then
         App.Paste_Req := False;
         CuBit.UI.Clipboard.Paste_Text
           (CuBit.UI.App.Surface_ID (Win),
            CuBit.UI.Clipboard.Ordinary,
            Paste_Buf, Paste_Len, Paste_Knd, Clip_Res);
         if Clip_Res = CuBit.UI.Clipboard.Done and then Paste_Len > 0 then
            CuSSH_View.Deliver_Paste (App, Paste_Buf (1 .. Paste_Len), Chg);
            if Chg then
               Dirty := CuBit.UI.App.Full_Rect (Win);
            end if;
         end if;
      end if;

      if App.Launch_Text_Pending then
         App.Launch_Text_Pending := False;
         if Startup.Launch.Present then
            declare
               B       : CuBit.Launch_Arguments.Builder;
               B_Len   : CuBit.Launch_Arguments.Present_Length;
               Acc     : Boolean := False;
               Started : CuBit.Launching.Child;
               Outcome : CuBit.Launching.Launch_Result;
               Failure : CuBit.Launch_Arguments.Launch_Failure;
            begin
               debugPrint
                 ("cussh: launching text.app "
                  & App.Launch_Text_Path (1 .. App.Launch_Text_Len) & ASCII.LF);
               CuBit.Launch_Arguments.Start (B);
               CuBit.Launch_Arguments.Add_Argument (B, "text.app", Acc);
               if Acc and then App.Launch_Text_Len > 0 then
                  CuBit.Launch_Arguments.Add_Argument
                    (B, App.Launch_Text_Path (1 .. App.Launch_Text_Len), Acc);
               end if;
               if Acc then
                  CuBit.Launch_Arguments.Finish (B, B_Len, Acc);
               end if;
               if Acc then
                  CuBit.Launching.Launch
                    (CuBit.Launching.Using (Startup.Launch),
                     "text.app", B.Data (1 .. B_Len), [], Started, Outcome, Failure);
               else
                  CuBit.Launching.Launch
                    (CuBit.Launching.Using (Startup.Launch),
                     "text.app", [], [], Started, Outcome, Failure);
               end if;
               pragma Unreferenced (Started, Outcome, Failure);
            end;
         end if;
      end if;

      if App.Launch_Win_Pending then
         App.Launch_Win_Pending := False;
         if Startup.Launch.Present then
            declare
               B       : CuBit.Launch_Arguments.Builder;
               B_Len   : CuBit.Launch_Arguments.Present_Length;
               Acc     : Boolean := False;
               Started : CuBit.Launching.Child;
               Outcome : CuBit.Launching.Launch_Result;
               Failure : CuBit.Launch_Arguments.Launch_Failure;
            begin
               debugPrint
                 ("cussh: launching new window"
                  & (if App.Launch_Win_Len > 0
                     then " " & App.Launch_Win_Spec (1 .. App.Launch_Win_Len)
                     else "")
                  & ASCII.LF);
               CuBit.Launch_Arguments.Start (B);
               CuBit.Launch_Arguments.Add_Argument (B, "cussh.app", Acc);
               if Acc and then App.Launch_Win_Len > 0 then
                  CuBit.Launch_Arguments.Add_Argument
                    (B, App.Launch_Win_Spec (1 .. App.Launch_Win_Len), Acc);
                  if Acc and then App.Launch_Win_CWD_Len > 0 then
                     CuBit.Launch_Arguments.Add_Argument
                       (B, App.Launch_Win_CWD (1 .. App.Launch_Win_CWD_Len), Acc);
                  end if;
               end if;
               if Acc then
                  CuBit.Launch_Arguments.Finish (B, B_Len, Acc);
               end if;
               if Acc then
                  CuBit.Launching.Launch
                    (CuBit.Launching.Using (Startup.Launch),
                     "cussh.app", B.Data (1 .. B_Len), [], Started, Outcome, Failure);
               else
                  CuBit.Launching.Launch
                    (CuBit.Launching.Using (Startup.Launch),
                     "cussh.app", [], [], Started, Outcome, Failure);
               end if;
               pragma Unreferenced (Started, Outcome, Failure);
            end;
         end if;
      end if;
   end Flush_Outboxes;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
      C : constant Canvas := CuBit.UI.App.Canvas (Win, Damage);
   begin
      CuSSH_View.Render (App, C, UI, Controls, Damage);
   end Render;

   procedure Handle_Event
     (Win     : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out Rect;
      Running : in out Boolean)
   is
      Chg : Boolean := False;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.Input.INPUT_CONFIGURE then
         CuSSH_View.Resize (App, CuBit.UI.App.Width (Win), CuBit.UI.App.Height (Win));
         Dirty := CuBit.UI.App.Full_Rect (Win);
         return;
      elsif Event.kind = CuBit.UI.Input.INPUT_RESYNC then
         Modifiers := Shift_Right (Event.payload1, RESYNC_MOD_SHIFT);
         return;
      elsif Event.kind = CuBit.UI.Input.INPUT_KEY_DOWN then
         Modifiers := Event.payload1 and CuBit.UI.Input.KEY_MODIFIERS_MASK;
         declare
            Chord : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
            Shift : constant Boolean := Chord.Modifiers (CuBit.Keys.Shift);
            Ctrl  : constant Boolean := Chord.Modifiers (CuBit.Keys.Ctrl);
            Alt   : constant Boolean := Chord.Modifiers (CuBit.Keys.Alt);
         begin
            CuSSH_View.On_Key (App, Chord.Pressed, 0, Shift, Ctrl, Alt, Chg);
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_KEY_UP then
         Modifiers := Event.payload1 and CuBit.UI.Input.KEY_MODIFIERS_MASK;
         declare
            Chord : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            CuSSH_View.On_Key_Up (App, Chord.Pressed, Chord.Modifiers (CuBit.Keys.Alt), Chg);
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_TEXT then
         declare
            Mods : constant CuBit.Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
            CP   : constant Unsigned_32 := Unsigned_32 (Event.payload0 and CODE_POINT_MASK);
         begin
            if not Mods (CuBit.Keys.Ctrl) and then not Mods (CuBit.Keys.Alt) then
               CuSSH_View.On_Text (App, CP, Chg);
            end if;
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN
        or else Event.kind = CuBit.UI.Input.INPUT_POINTER_UP
        or else Event.kind = CuBit.UI.Input.INPUT_POINTER_MOVE
      then
         declare
            Held : constant Unsigned_64 := Event.payload1;
            X    : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y    : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Sec_Changed : constant Boolean :=
              (Held and SECONDARY_BUTTON) /= (Buttons and SECONDARY_BUTTON);
         begin
            if Sec_Changed then
               CuSSH_View.On_Pointer
                 (App, Controls,
                  (if (Held and SECONDARY_BUTTON) /= 0
                   then CuBit.UI.Controls.Pointer_Press
                   else CuBit.UI.Controls.Pointer_Release),
                  X, Y, Secondary => True, Dirty_Flag => Chg);
            else
               declare
                  Act : constant CuBit.UI.Controls.Pointer_Action :=
                    (if Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN
                       or else ((Held and PRIMARY_BUTTON) /= 0 and then (Buttons and PRIMARY_BUTTON) = 0)
                     then CuBit.UI.Controls.Pointer_Press
                     elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_UP
                       or else ((Held and PRIMARY_BUTTON) = 0 and then (Buttons and PRIMARY_BUTTON) /= 0)
                     then CuBit.UI.Controls.Pointer_Release
                     else CuBit.UI.Controls.Pointer_Move);
               begin
                  CuSSH_View.On_Pointer (App, Controls, Act, X, Y, Secondary => False, Dirty_Flag => Chg);
               end;
            end if;
            Buttons := Held;
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_WHEEL then
         CuSSH_View.On_Wheel
           (App,
            CuBit.UI.Input.Pointer_Wheel_Delta (Event),
            CuBit.UI.Input.Pointer_X (Event),
            CuBit.UI.Input.Pointer_Y (Event),
            Chg);
      end if;

      if Chg then
         Dirty := CuBit.UI.App.Full_Rect (Win);
      end if;
      Flush_Outboxes (Dirty);

      --  Pump network/SSH right away after user keystrokes for lowest latency!
      declare
         P_Chg : Boolean := False;
      begin
         CuSSH_View.Pump (App, CuBit.Monotonic.Milliseconds, P_Chg);
         if P_Chg then
            Dirty := CuBit.UI.App.Full_Rect (Win);
         end if;
      end;
      if App.Quit_Flag then
         Running := False;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due : constant Unsigned_64 := CuSSH_View.Next_Tooltip_Deadline (App);
      Net_Due : constant Unsigned_64 :=
        (if CuSSH_View.Any_Active_Session (App) then Now_Ms + 16 else 0);
   begin
      if Net_Due > 0 and then Tip_Due > 0 then
         return Unsigned_64'Min (Net_Due, Tip_Due);
      elsif Net_Due > 0 then
         return Net_Due;
      else
         return Tip_Due;
      end if;
   end Next_Deadline;

   procedure Tick
     (Win     : in out CuBit.UI.App.Window;
      Dirty   : in out Rect;
      Running : in out Boolean)
   is
      Chg : Boolean := False;
   begin
      CuSSH_View.Pump (App, CuBit.Monotonic.Milliseconds, Chg);
      if Chg then
         Dirty := CuBit.UI.App.Full_Rect (Win);
      end if;
      Flush_Outboxes (Dirty);
      if App.Quit_Flag then
         Running := False;
      end if;
   end Tick;

   procedure Run is new CuBit.UI.App.Run
     (UI, Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => Tick,
      Activity_Wait => True,
      On_Activity   => Tick);

begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("cussh: starting" & ASCII.LF);
   if Startup.Logstore.Present then
      CuBit.Logging.Announce ("cussh: started", Opened, Startup.Logstore.Value);
   end if;

   SPARKTLS.RBG.Init (RBG_Ready);
   if not RBG_Ready then
      debugPrint ("cussh: WARNING FIPS DRBG/integrity self-test failed" & ASCII.LF);
   end if;

   CuSSH_View.Initialize
     (App,
      Has_Net     => Startup.Network.Present,
      Net_EP      => (if Startup.Network.Present then Startup.Network.Value else CuBit.Handles.No_Endpoint),
      Has_FS      => Startup.Filesystem.Present,
      FS_EP       => (if Startup.Filesystem.Present then Startup.Filesystem.Value else CuBit.Handles.No_Endpoint),
      Has_HWKey   => Startup.Hwkey.Present,
      HWKey_EP    => (if Startup.Hwkey.Present then Startup.Hwkey.Value else CuBit.Handles.No_Endpoint),
      Has_Procmgr => Startup.Procmgr.Present,
      Procmgr_EP  => (if Startup.Procmgr.Present
                      then CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value)
                      else CuBit.Handles.No_Endpoint));

   declare
      Arg_Count : constant Natural := Ada.Command_Line.Argument_Count;
      Term_Only : Boolean := False;
      Win_W     : Natural := INITIAL_WIDTH;
      Win_H     : Natural := INITIAL_HEIGHT;
      Title_Buf : String (1 .. 96) := [others => ' '];
      Title_Len : Natural := 5;
   begin
      Title_Buf (1 .. 5) := "CuSSH";
      if Arg_Count >= 1 and then Ada.Command_Line.Argument (1)'Length > 0 then
         declare
            Arg1 : constant String := Ada.Command_Line.Argument (1);
            Arg2 : constant String :=
              (if Arg_Count >= 2 then Ada.Command_Line.Argument (2) else "");
         begin
            if Arg1'Length > 5 and then Arg1 (Arg1'First .. Arg1'First + 4) = "term:" then
               Term_Only := True;
               Win_W := 820;
               Win_H := 540;
               declare
                  Lbl : constant String := "CuSSH — " & Arg1 (Arg1'First + 5 .. Arg1'Last);
                  N   : constant Natural := Natural'Min (Lbl'Length, Title_Buf'Length);
               begin
                  Title_Buf (1 .. N) := Lbl (Lbl'First .. Lbl'First + N - 1);
                  Title_Len := N;
               end;
            end if;
            CuSSH_View.Open_From_Target_Arg (App, Arg1, Arg2);
         end;
      end if;
      pragma Unreferenced (Term_Only);

      declare
         Open_Outcome : CuBit.UI.App.Open_Result;
      begin
         CuBit.UI.App.Open
           (Win, Win_W, Win_H,
            CuBit.Desktop_Protocol.Feature_Bits
              ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
                CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Maximizable |
                CuBit.Desktop_Protocol.Closeable | CuBit.Desktop_Protocol.Graceful_Close => True,
                others => False]),
            Open_Outcome,
            title            => Title_Buf (1 .. Title_Len),
            protected_frames => True,
            minimum_width    => MINIMUM_WIDTH,
            minimum_height   => MINIMUM_HEIGHT);
         Opened := Open_Outcome in CuBit.UI.App.Opened;
      end;
   end;

   if Opened then
      CuSSH_View.Resize (App, CuBit.UI.App.Width (Win), CuBit.UI.App.Height (Win));
      debugPrint ("cussh: native window ready" & ASCII.LF);
      Run (Win);
      CuBit.UI.App.Close (Win);
   end if;

   CuSSH_View.Shutdown (App);
   debugPrint ("cussh: closed" & ASCII.LF);
end Main;
