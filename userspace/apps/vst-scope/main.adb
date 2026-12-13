------------------------------------------------------------------------------
--  CuBit Live 3D Beveled VST Oscilloscope & Stereo VU Probe (vst-scope.app)
--
--  Works BOTH as a fan-out tap ((filter.out) |> scope.in) AND inline
--  pass-through ((osc.out) |> filter.in |> scope.in |> mixer.in) with zero
--  audio impact: a dedicated RT audio thread passes blocks through in <10 us
--  while snapshotting triggered waveform frames for the 3D CuBit.UI window.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.IPC;
with CCL.IPC.Audio_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Futex_Locks;
with CuBit.Handles.Devices;
with CuBit.Keys;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.State;
with CuBit.UI.Widgets;
with Startup;
with VST_Audio_Ring;
with VST_Node;

procedure Main is
   package Keys renames CuBit.Keys;
   package KC   renames CuBit.UI.Keycaps;
   package W    renames CuBit.UI.Widgets;

   use type Keys.Key;

   --  Scope capture ring (1024 stereo frames = ~21 ms @ 48 kHz for clean
   --  rising-edge zero-crossing trigger across 50 Hz .. 4000 Hz waveforms!).
   Scope_Len : constant := 1024;
   type Scope_Array is array (0 .. Scope_Len - 1) of Integer_16;

   --  Lock-free scope capture: Audio_Thread (SCHED-001 RT) writes samples and
   --  publishes atomic Ring_Write / Peak / Blocks_Seen without EVER touching
   --  Scope_Lock (which only guards Probe_Label between UI and control thread).
   Scope_Lock   : CuBit.Futex_Locks.Mutex;
   Ring_L       : Scope_Array := [others => 0] with Volatile;
   Ring_R       : Scope_Array := [others => 0] with Volatile;
   Ring_Write   : Natural := 0 with Atomic;
   Peak_L       : Natural := 0 with Atomic;   --  0 .. 100 %
   Peak_R       : Natural := 0 with Atomic;   --  0 .. 100 %
   Blocks_Seen  : Unsigned_64 := 0 with Atomic;
   Probe_Label  : String (1 .. 64) := [others => ' '];
   Probe_Len    : Natural := 0;

   --  UI controls & state
   CTL_FREEZE   : constant CuBit.UI.Controls.Control_ID := 1;
   CTL_TRIGGER  : constant CuBit.UI.Controls.Control_ID := 2;
   CTL_ZOOM_OUT : constant CuBit.UI.Controls.Control_ID := 3;
   CTL_ZOOM_IN  : constant CuBit.UI.Controls.Control_ID := 4;

   Frozen       : Boolean := False;
   Triggered    : Boolean := True;
   Show_Samples : Positive := 512;   --  128 / 256 / 512 samples across screen
   Freeze_L     : Scope_Array := [others => 0];
   Freeze_R     : Scope_Array := [others => 0];
   Next_Tick_Ms : Unsigned_64 := 0;

   Win          : CuBit.UI.App.Window;
   UI           : CuBit.UI.State.UI_State;
   Controls     : CuBit.UI.Controls.Control_Map;

   function U64_Img (V : Unsigned_64) return String is
      Buf : String (1 .. 20);
      Pos : Natural := Buf'Last;
      N   : Unsigned_64 := V;
   begin
      if N = 0 then return "0"; end if;
      while N > 0 loop
         Buf (Pos) := Character'Val (Character'Pos ('0') + Natural (N mod 10));
         N := N / 10;
         Pos := Pos - 1;
      end loop;
      return Buf (Pos + 1 .. Buf'Last);
   end U64_Img;

   ---------------------------------------------------------------------------
   --  Real-time Audio Pass-Through + Scope Capture Thread
   ---------------------------------------------------------------------------
   procedure Audio_Thread (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Block : VST_Audio_Ring.Audio_Block;
      Taken : Boolean;
      Max_L, Max_R : Integer;
      Abs_S : Integer;
   begin
      if Startup.Scheduling.Present then
         declare
            Ignore_RT : constant Unsigned_64 := CuBit.Handles.Devices.Reserve_Realtime
              (Period_Us => 5_000, Budget_Us => 400, Flags => 0,
               Authority => Startup.Scheduling.Value);
            pragma Unreferenced (Ignore_RT);
         begin
            null;
         end;
      end if;
      loop
         exit when VST_Node.Shutting_Down;
         VST_Node.Read_Inlet (Block, Taken, Timeout_Us => 15_000);
         if Taken then
            --  Zero-delay pass-through FIRST so inline splicing adds ~0 jitter.
            VST_Node.Write_Outlet (Block);

            Max_L := 0;
            Max_R := 0;
            declare
               W_Pos : Natural := Ring_Write;
            begin
               for F in 0 .. VST_Audio_Ring.Block_Frames - 1 loop
                  declare
                     SL : constant Integer_16 := Block.Samples (F * 2);
                     SR : constant Integer_16 := Block.Samples (F * 2 + 1);
                  begin
                     Ring_L (W_Pos) := SL;
                     Ring_R (W_Pos) := SR;
                     W_Pos := (W_Pos + 1) mod Scope_Len;
                     Abs_S := (if SL = Integer_16'First then 32767 else abs Integer (SL));
                     if Abs_S > Max_L then Max_L := Abs_S; end if;
                     Abs_S := (if SR = Integer_16'First then 32767 else abs Integer (SR));
                     if Abs_S > Max_R then Max_R := Abs_S; end if;
                  end;
               end loop;
               Ring_Write := W_Pos;
               Peak_L := Natural'Min (100, (Max_L * 100) / 32_767);
               Peak_R := Natural'Min (100, (Max_R * 100) / 32_767);
               Blocks_Seen := Blocks_Seen + 1;
            end;
         end if;
      end loop;
   end Audio_Thread;

   ---------------------------------------------------------------------------
   --  CCL.IPC Operations: set-label, status
   ---------------------------------------------------------------------------
   procedure On_Op
     (Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
   begin
      CuBit.Futex_Locks.Lock (Scope_Lock);
      if Ordinal = 1 then
         declare
            L : constant Natural := Natural'Min (Probe_Label'Length, Request.Text_Length);
         begin
            Probe_Label := [others => ' '];
            if L > 0 then
               Probe_Label (1 .. L) := Request.Text_Arg (1 .. L);
            end if;
            Probe_Len := L;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("label=" & Probe_Label (1 .. L));
         end;
      elsif Ordinal = 2 then
         Reply := CCL.IPC.Wire.Ok_Text_Reply
           ("scope blocks=" & U64_Img (Blocks_Seen) &
            " peak_l=" & U64_Img (Unsigned_64 (Peak_L)) & "%" &
            " peak_r=" & U64_Img (Unsigned_64 (Peak_R)) & "%" &
            " in=" & (if VST_Node.Inlet_Connected then "on" else "off") &
            " out=" & U64_Img (Unsigned_64 (VST_Node.Outlet_Consumer_Count)));
      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
      CuBit.Futex_Locks.Unlock (Scope_Lock);
   end On_Op;

   ---------------------------------------------------------------------------
   --  3D Beveled CuBit UI Oscilloscope Renderer
   ---------------------------------------------------------------------------
   procedure Draw_Trace
     (C       : Canvas;
      Area    : Rect;
      Samples : Scope_Array;
      Start   : Natural;
      Count   : Positive;
      Col     : Color)
   is
      Mid_Y  : constant Integer := Integer (Area.y) + Integer (Area.h) / 2;
      Amp    : constant Integer := Integer'Max (1, Integer (Area.h) / 2 - 6);
      Prev_Y : Integer := Mid_Y;
      Y_Now  : Integer;
      Y_Lo, Y_Hi : Integer;
   begin
      if Area.w < 4 or else Area.h < 8 then
         return;
      end if;
      for Px in 0 .. Area.w - 1 loop
         declare
            Idx : constant Natural := (Start + (Px * Count) / Area.w) mod Scope_Len;
            S   : constant Integer := Integer (Samples (Idx));
         begin
            Y_Now := Mid_Y - (S * Amp) / 32_768;
            if Y_Now < Integer (Area.y) + 2 then
               Y_Now := Integer (Area.y) + 2;
            elsif Y_Now > Integer (Area.y + Area.h) - 3 then
               Y_Now := Integer (Area.y + Area.h) - 3;
            end if;
            if Px = 0 then
               Prev_Y := Y_Now;
            end if;
            Y_Lo := Integer'Min (Prev_Y, Y_Now);
            Y_Hi := Integer'Max (Prev_Y, Y_Now);
            CuBit.UI.Fill_Rect
              (C,
               (x => Area.x + Px,
                y => Natural (Y_Lo),
                w => 2,
                h => Natural (Y_Hi - Y_Lo + 2)),
               Col);
            Prev_Y := Y_Now;
         end;
      end loop;
   end Draw_Trace;

   procedure Render (W_Win : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      C       : constant Canvas := CuBit.UI.App.Canvas (W_Win);
      Full    : constant Rect := CuBit.UI.App.Full_Rect (W_Win);
      Colors  : constant Theme := CuBit.UI.Current_Theme;
      Bar_H   : constant Natural := 34;
      Meter_H : constant Natural := 54;
      Res     : Widget_Result;
      Snap_L, Snap_R : Scope_Array;
      Wr_Pos  : Natural;
      P_L, P_R : Natural;
      B_Seen  : Unsigned_64;
      Lbl     : String (1 .. 64);
      Lbl_Len : Natural;
      Trig_At : Natural := 0;
      Scope_Outer : Rect;
      Scope_Inner : Rect;
      Toolbar_R   : Rect;
      Meter_Outer : Rect;
      Meter_Inner : Rect;
      X_Cur   : Natural;
      Space_Chord : constant Keys.Chord :=
        (Modifiers => Keys.No_Modifiers, Pressed => Keys.Space);
   begin
      CuBit.UI.Fill_Rect (C, Full, Colors.panel);

      --  Lock-free waveform snapshot (zero contention with RT Audio_Thread)
      Wr_Pos := Ring_Write;
      for K in Scope_Array'Range loop
         Snap_L (K) := Ring_L (K);
         Snap_R (K) := Ring_R (K);
      end loop;
      P_L := Peak_L;
      P_R := Peak_R;
      B_Seen := Blocks_Seen;

      CuBit.Futex_Locks.Lock (Scope_Lock);
      Lbl := Probe_Label;
      Lbl_Len := Probe_Len;
      CuBit.Futex_Locks.Unlock (Scope_Lock);

      if Frozen then
         Snap_L := Freeze_L;
         Snap_R := Freeze_R;
      else
         Freeze_L := Snap_L;
         Freeze_R := Snap_R;
      end if;

      --  1. Top 3D Beveled Toolbar
      Toolbar_R := (x => 0, y => 0, w => Full.w, h => Bar_H);
      W.Toolbar (C, Toolbar_R, Colors);

      X_Cur := 8;
      declare
         Btn_W : constant Natural := W.Button_Width ((if Frozen then "Resume" else "Freeze"), Space_Chord);
      begin
         W.Button (C, UI, Controls, CTL_FREEZE,
                   (x => X_Cur, y => 5, w => Btn_W, h => 24), Damage, Colors,
                   (if Frozen then "Resume" else "Freeze"), Res,
                   hint => Space_Chord, shade => KC.Neutral);
         if Res.activated then
            Frozen := not Frozen;
         end if;
         X_Cur := X_Cur + Btn_W + 6;
      end;

      W.Button (C, UI, Controls, CTL_TRIGGER,
                (x => X_Cur, y => 5, w => 86, h => 24), Damage, Colors,
                (if Triggered then "Trig: ON" else "Trig: OFF"), Res);
      if Res.activated then
         Triggered := not Triggered;
      end if;
      X_Cur := X_Cur + 92;

      W.Button (C, UI, Controls, CTL_ZOOM_IN,
                (x => X_Cur, y => 5, w => 48, h => 24), Damage, Colors, "Z+", Res);
      if Res.activated and then Show_Samples > 128 then
         Show_Samples := Show_Samples / 2;
      end if;
      X_Cur := X_Cur + 52;

      W.Button (C, UI, Controls, CTL_ZOOM_OUT,
                (x => X_Cur, y => 5, w => 48, h => 24), Damage, Colors, "Z-", Res);
      if Res.activated and then Show_Samples < 512 then
         Show_Samples := Show_Samples * 2;
      end if;
      X_Cur := X_Cur + 58;

      if Full.w > X_Cur + 120 then
         declare
            Status_Txt : constant String :=
              (if Lbl_Len > 0 then Lbl (1 .. Lbl_Len) & " | " else "") &
              (if VST_Node.Inlet_Connected then "LIVE" else "WAITING") &
              "  blks=" & U64_Img (B_Seen);
         begin
            W.Badge (C, (x => X_Cur, y => 6, w => Full.w - X_Cur - 8, h => 22), Colors,
                     Status_Txt,
                     (if VST_Node.Inlet_Connected then W.Badge_Good else W.Badge_Neutral));
         end;
      end if;

      --  2. Recessed 3D Oscilloscope Panel
      if Full.h > Bar_H + Meter_H + 20 then
         Scope_Outer := (x => 8, y => Bar_H + 8, w => Full.w - 16,
                         h => Full.h - Bar_H - Meter_H - 16);
         W.Panel (C, Scope_Outer, Colors, Scope_Inner, padding => 4);

         --  Deep phosphor screen background + graticule
         CuBit.UI.Fill_Rect (C, Scope_Inner, 16#0C131C#);
         for Row in 1 .. 3 loop
            CuBit.UI.Fill_Rect
              (C, (x => Scope_Inner.x,
                   y => Scope_Inner.y + (Scope_Inner.h * Row) / 4,
                   w => Scope_Inner.w, h => 1),
               (if Row = 2 then 16#26384B# else 16#172330#));
         end loop;
         for Col in 1 .. 7 loop
            CuBit.UI.Fill_Rect
              (C, (x => Scope_Inner.x + (Scope_Inner.w * Col) / 8,
                   y => Scope_Inner.y, w => 1, h => Scope_Inner.h),
               16#172330#);
         end loop;

         --  Rising-edge zero-crossing trigger so periodic waves hold rock-steady
         Trig_At := (Wr_Pos + Scope_Len - Show_Samples) mod Scope_Len;
         if Triggered and then not Frozen then
            declare
               Search_Start : constant Natural := (Wr_Pos + Scope_Len - Show_Samples - 320) mod Scope_Len;
            begin
               for Off in 1 .. 319 loop
                  declare
                     P0 : constant Natural := (Search_Start + Off - 1) mod Scope_Len;
                     P1 : constant Natural := (Search_Start + Off) mod Scope_Len;
                  begin
                     if Snap_L (P0) <= 0 and then Snap_L (P1) > 0 then
                        Trig_At := P1;
                        exit;
                     end if;
                  end;
               end loop;
            end;
         end if;

         --  Right channel (emerald) then Left channel (cyan)
         Draw_Trace (C, Scope_Inner, Snap_R, Trig_At, Show_Samples, 16#4BE0A8#);
         Draw_Trace (C, Scope_Inner, Snap_L, Trig_At, Show_Samples, 16#5CC8FF#);
      end if;

      --  3. Bottom 3D Beveled Stereo VU Meters
      if Full.h > Bar_H + Meter_H then
         Meter_Outer := (x => 8, y => Full.h - Meter_H, w => Full.w - 16, h => Meter_H - 6);
         W.Panel (C, Meter_Outer, Colors, Meter_Inner, padding => 6);
         if Meter_Inner.w > 96 and then Meter_Inner.h >= 34 then
            declare
               Label_W : constant Natural := 18;
               Pct_W   : constant Natural := 42;
               Bar_X   : constant Natural := Meter_Inner.x + Label_W;
               Bar_W   : constant Natural := Meter_Inner.w - Label_W - Pct_W - 8;
               Pct_X   : constant Natural := Bar_X + Bar_W + 6;
            begin
               W.Label (C, (x => Meter_Inner.x, y => Meter_Inner.y, w => Label_W, h => 16), Colors, "L");
               CuBit.UI.Draw_Progress_Bar
                 (C, (x => Bar_X, y => Meter_Inner.y + 1, w => Bar_W, h => 14),
                  Colors, 0, 100, P_L);
               W.Label (C, (x => Pct_X, y => Meter_Inner.y, w => Pct_W, h => 16),
                        Colors, U64_Img (Unsigned_64 (P_L)) & "%", muted => True);

               W.Label (C, (x => Meter_Inner.x, y => Meter_Inner.y + 19, w => Label_W, h => 16), Colors, "R");
               CuBit.UI.Draw_Progress_Bar
                 (C, (x => Bar_X, y => Meter_Inner.y + 20, w => Bar_W, h => 14),
                  Colors, 0, 100, P_R);
               W.Label (C, (x => Pct_X, y => Meter_Inner.y + 19, w => Pct_W, h => 16),
                        Colors, U64_Img (Unsigned_64 (P_R)) & "%", muted => True);
            end;
         end if;
      end if;
   end Render;

   procedure Handle_Event
     (W_Win   : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
      elsif Event.kind = CuBit.UI.Input.INPUT_KEY_DOWN then
         declare
            K : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
         begin
            if K = Keys.Space then
               Frozen := not Frozen;
               Dirty := CuBit.UI.App.Full_Rect (W_Win);
            elsif K = Keys.Escape then
               Running := False;
            end if;
         end;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
   begin
      if Next_Tick_Ms = 0 then
         Next_Tick_Ms := CuBit.Monotonic.Milliseconds + 33;
      end if;
      return Next_Tick_Ms;
   end Next_Deadline;

   procedure On_Deadline
     (W_Win   : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
   begin
      Next_Tick_Ms := CuBit.Monotonic.Milliseconds + 33;
      if VST_Node.Shutting_Down then
         Running := False;
      elsif not Frozen then
         Dirty := CuBit.UI.App.Full_Rect (W_Win);
      end if;
   end On_Deadline;

   procedure Run_App is new CuBit.UI.App.Run
     (UI, Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Srv     : CCL.IPC.Server.Instance;
   Role_Id : CCL.IPC.Role_Index;
   Op_Ord  : CCL.IPC.Op_Ordinal;
   Added   : Boolean;
   Started : Boolean;
   Th_Ok   : Boolean;
   Open_Res : CuBit.UI.App.Open_Result;
   pragma Unreferenced (Op_Ord, Added);
begin
   CuBit.Console_Route.Route_Named ("logstore");

   CCL.IPC.Server.Initialize (Srv);
   CCL.IPC.Server.Add_Role
     (Srv, CCL.IPC.Audio_Contract.PLUGIN_ROLE_BADGE, CCL.IPC.Standard,
      CCL.IPC.Audio_Contract.SCOPE_DESCRIPTOR, Role_Id, Added);
   if Added then
      CCL.IPC.Server.Add_Operation
        (Srv, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 64, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
          Result_Binding => <>), Op_Ord, Added);
      CCL.IPC.Server.Add_Operation
        (Srv, Role_Id,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 256,
          Result_Binding => <>), Op_Ord, Added);
   end if;

   VST_Node.Start (Srv, On_Op'Unrestricted_Access, Startup.Launcher, Started);
   if not Started then
      return;
   end if;

   CuBit.Threads.Start (Audio_Thread'Unrestricted_Access, 0, Th_Ok);
   if not Th_Ok then
      return;
   end if;

   CuBit.UI.App.Open
     (Win, 540, 320,
      CuBit.Desktop_Protocol.Feature_Bits
        ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
          CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Closeable |
          CuBit.Desktop_Protocol.Graceful_Close => True,
          others => False]),
      Open_Res, title => "VST Scope", protected_frames => True,
      minimum_width => 380, minimum_height => 220, preferred_size => True);

   if Open_Res in CuBit.UI.App.Opened then
      debugPrint ("vst-scope: native window ready" & ASCII.LF);
      Run_App (Win);
      CuBit.UI.App.Close (Win);
   end if;
end Main;
