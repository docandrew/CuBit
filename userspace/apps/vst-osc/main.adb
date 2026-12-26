------------------------------------------------------------------------------
--  CuBit Isolated VST Oscillator Plugin (vst-osc.app)
--
--  Zero ambient authority: only requests Startup.Launcher.
--  Exposes self-describing CCL.IPC Operations:
--    1: set-wave  ("sine" | "saw" | "square" | "triangle" | "chord")
--    2: set-freq  (20 .. 4000 Hz)
--    3: set-note  ("C4", "A4", "F#3", "Bb2", ...)
--    4: set-arp   ("off" | "up" | "down" | "synthwave")
--    5: set-gain  (0 .. 100 %)
--    6: status    ()
--  And Outlet "out" : Stream<AudioBlock_48k> (Ring.Realtime, Multiple_Consumers).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.IPC;
with CCL.IPC.Audio_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CuBit.Benchmark_Clock;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Foundation.Runtime;
with CuBit.Futex_Locks;
with CuBit.Monotonic;
with CuBit.Waits;
with Startup;
with USB_MIDI_Ring;
with VST_Audio_Ring;
with VST_DSP;
with VST_Node;

procedure Main is
   State_Lock : CuBit.Futex_Locks.Mutex;
   Osc        : VST_DSP.Osc_State;

   --  Equal-temperament semitone frequencies for octave 4 (C4 .. B4).
   type Note_Freqs is array (0 .. 11) of Float;
   Oct4_Hz : constant Note_Freqs :=
     [261.6256, 277.1826, 293.6648, 311.1270, 329.6276, 349.2282,
      369.9944, 391.9954, 415.3047, 440.0000, 466.1638, 493.8833];

   function Parse_Note_Hz (Text : String; Hz : out Float) return Boolean is
      Semi   : Integer := -1;
      Idx    : Integer := Text'First;
      Octave : Integer := 4;
      F      : Float;
   begin
      Hz := 440.0;
      if Text'Length < 2 or else Text'Length > 4 then
         return False;
      end if;
      case Text (Idx) is
         when 'C' | 'c' => Semi := 0;
         when 'D' | 'd' => Semi := 2;
         when 'E' | 'e' => Semi := 4;
         when 'F' | 'f' => Semi := 5;
         when 'G' | 'g' => Semi := 7;
         when 'A' | 'a' => Semi := 9;
         when 'B' | 'b' => Semi := 11;
         when others    => return False;
      end case;
      Idx := Idx + 1;

      if Idx <= Text'Last then
         if Text (Idx) = '#' then
            Semi := Semi + 1;
            Idx := Idx + 1;
         elsif Text (Idx) = 'b' then
            Semi := Semi - 1;
            Idx := Idx + 1;
         end if;
      end if;

      if Idx /= Text'Last or else Text (Idx) not in '0' .. '8' then
         return False;
      end if;
      Octave := Character'Pos (Text (Idx)) - Character'Pos ('0');

      while Semi < 0 loop
         Semi := Semi + 12;
         Octave := Octave - 1;
      end loop;
      while Semi >= 12 loop
         Semi := Semi - 12;
         Octave := Octave + 1;
      end loop;

      F := Oct4_Hz (Semi);
      while Octave < 4 loop
         F := F * 0.5;
         Octave := Octave + 1;
      end loop;
      while Octave > 4 loop
         F := F * 2.0;
         Octave := Octave - 1;
      end loop;
      Hz := F;
      return True;
   end Parse_Note_Hz;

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

   procedure On_Op
     (Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      Arg_Str : constant String :=
        Request.Text_Arg (1 .. Request.Text_Length);
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      if Ordinal = 1 then
         --  set-wave
         if Arg_Str = "sine" then
            Osc.Wave := VST_DSP.Wave_Sine;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("wave=sine");
         elsif Arg_Str = "saw" then
            Osc.Wave := VST_DSP.Wave_Saw;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("wave=saw");
         elsif Arg_Str = "square" then
            Osc.Wave := VST_DSP.Wave_Square;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("wave=square");
         elsif Arg_Str = "triangle" then
            Osc.Wave := VST_DSP.Wave_Triangle;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("wave=triangle");
         elsif Arg_Str = "chord" then
            Osc.Wave := VST_DSP.Wave_Chord;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("wave=chord");
         else
            Reply := CCL.IPC.Wire.Invalid_Request_Reply
              ("wave must be sine|saw|square|triangle|chord");
         end if;

      elsif Ordinal = 2 then
         --  set-freq
         declare
            F : constant Integer_64 :=
              Integer_64'Max (20, Integer_64'Min (4_000, Request.Integer_Arg));
         begin
            Osc.Base_Freq_Hz := Float (F);
            Osc.MIDI_Mode := False;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("freq=" & U64_Img (Unsigned_64 (F)) & "Hz");
         end;

      elsif Ordinal = 3 then
         --  set-note
         declare
            Hz : Float;
         begin
            if Parse_Note_Hz (Arg_Str, Hz) then
               Osc.Base_Freq_Hz := Hz;
               Osc.Arp := VST_DSP.Arp_Off;
               Osc.MIDI_Mode := False;
               Reply := CCL.IPC.Wire.Ok_Text_Reply
                 ("note=" & Arg_Str & " (" & U64_Img (Unsigned_64 (Natural (Hz))) & "Hz)");
            else
               Reply := CCL.IPC.Wire.Invalid_Request_Reply ("invalid note (try C4, A4, F#3, Bb2)");
            end if;
         end;

      elsif Ordinal = 4 then
         --  set-arp
         if Arg_Str = "off" then
            Osc.Arp := VST_DSP.Arp_Off;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("arp=off");
         elsif Arg_Str = "up" then
            Osc.Arp := VST_DSP.Arp_Up;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("arp=up");
         elsif Arg_Str = "down" then
            Osc.Arp := VST_DSP.Arp_Down;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("arp=down");
         elsif Arg_Str = "synthwave" then
            Osc.Arp := VST_DSP.Arp_Synthwave;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("arp=synthwave");
         else
            Reply := CCL.IPC.Wire.Invalid_Request_Reply ("arp must be off|up|down|synthwave");
         end if;

      elsif Ordinal = 5 then
         --  set-gain
         declare
            G : constant Integer_64 :=
              Integer_64'Max (0, Integer_64'Min (100, Request.Integer_Arg));
         begin
            Osc.Gain := Float (G) / 100.0;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("gain=" & U64_Img (Unsigned_64 (G)) & "%");
         end;

      elsif Ordinal = 6 then
         --  status
         Reply := CCL.IPC.Wire.Ok_Text_Reply
           ("osc wave=" & VST_DSP.Wave_Kind'Image (Osc.Wave) &
            " freq=" & U64_Img (Unsigned_64 (Natural (Osc.Base_Freq_Hz))) & "Hz" &
            " arp=" & VST_DSP.Arp_Mode'Image (Osc.Arp) &
            " midi=" & (if VST_Node.MIDI_Inlet_Connected then "on" else "off") &
            "(v=" & U64_Img (Unsigned_64 (VST_DSP.MIDI_Active_Voices (Osc))) & ")" &
            " consumers=" & U64_Img (Unsigned_64 (VST_Node.Outlet_Consumer_Count)));
      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
      CuBit.Futex_Locks.Unlock (State_Lock);
   end On_Op;

   --  Clock-locked 48 kHz block pacer:
   --    * Idle (0% CPU) when no consumers are attached.
   --    * When a hardware sink (mixer.svc) is downstream, VST_Node backpressure
   --      locks vst-osc directly to the exact HDA hardware sample clock (zero
   --      drift, zero overruns, zero partial-period silence holes).
   --    * When only an unthrottled tap (e.g. standalone scope) is attached, a
   --      microsecond Sleep_Until ceiling (~50 kHz, +5% headroom over 48 kHz)
   --      keeps playback smooth without fighting HDA's clock.
   Start_Us    : Unsigned_64 := 0;
   Blocks_Sent : Unsigned_64 := 0;

   procedure Init_Osc (OK : out Boolean) is
      Srv     : CCL.IPC.Server.Instance;
      Role_Id : CCL.IPC.Role_Index;
      Op_Ord  : CCL.IPC.Op_Ordinal;
      Added   : Boolean;
      Started : Boolean;
      RT_OK   : Boolean;
   begin
      OK := False;
      CCL.IPC.Server.Initialize (Srv);
      CCL.IPC.Server.Add_Role
        (Srv, CCL.IPC.Audio_Contract.PLUGIN_ROLE_BADGE, CCL.IPC.Standard,
         CCL.IPC.Audio_Contract.OSC_DESCRIPTOR, Role_Id, Added);
      if Added then
         --  1: set-wave
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
             Arg_Text_Limit => 32, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  2: set-freq
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
             Arg_Text_Limit => 0, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  3: set-note
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
             Arg_Text_Limit => 16, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  4: set-arp
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
             Arg_Text_Limit => 32, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  5: set-gain
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
             Arg_Text_Limit => 0, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  6: status
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
             Arg_Text_Limit => 0, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 256,
             Result_Binding => <>), Op_Ord, Added);
      end if;

      VST_Node.Start
        (Srv, On_Op'Unrestricted_Access, Startup.Launcher, Started,
         Audio_Inlet_Port => 0,
         MIDI_Inlet_Port  => 1);
      if not Started then
         return;
      end if;

      if Startup.Scheduling.Present then
         CuBit.Foundation.Runtime.Reserve_Realtime
           (Period_Us => 5_000,
            Budget_Us => 600,
            Authority => Startup.Scheduling.Value,
            OK        => RT_OK);
      end if;

      OK := True;
   end Init_Osc;

   procedure Step_Osc
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now);
      Block         : VST_Audio_Ring.Audio_Block;
      Backpressured : Boolean := False;
      Now_Rd        : CuBit.Monotonic.Reading;
      Now_Us        : Unsigned_64;
      Target_Us     : Unsigned_64;
   begin
      if VST_Node.Shutting_Down then
         Done := True;
         return;
      end if;

      --  Always drain live MIDI_Event inlet so note/gate state stays current
      --  even before an audio consumer connects.
      declare
         MIDI_Ev : USB_MIDI_Ring.MIDI_Event;
         Got_Ev  : Boolean;
      begin
         loop
            VST_Node.Read_MIDI_Event (MIDI_Ev, Got_Ev);
            exit when not Got_Ev;
            CuBit.Futex_Locks.Lock (State_Lock);
            VST_DSP.Apply_MIDI_Event (Osc, MIDI_Ev);
            CuBit.Futex_Locks.Unlock (State_Lock);
         end loop;
      end;

      if VST_Node.Outlet_Consumer_Count = 0 then
         Start_Us := 0;
         Blocks_Sent := 0;
         CuBit.Waits.Sleep_For (5);
      else
         --  Wait for downstream ring space BEFORE rendering so Produced_TSC
         --  measures fresh audio latency rather than idle wait time.
         VST_Node.Wait_Outlet_Ready (Max_Wait_Us => 25_000, Backpressured => Backpressured);
         if VST_Node.Shutting_Down then
            Done := True;
            return;
         end if;

         --  Drain any MIDI events that arrived while waiting on downstream
         --  backpressure so keypresses take effect on this exact 1.33 ms block.
         declare
            MIDI_Ev : USB_MIDI_Ring.MIDI_Event;
            Got_Ev  : Boolean;
         begin
            loop
               VST_Node.Read_MIDI_Event (MIDI_Ev, Got_Ev);
               exit when not Got_Ev;
               CuBit.Futex_Locks.Lock (State_Lock);
               VST_DSP.Apply_MIDI_Event (Osc, MIDI_Ev);
               CuBit.Futex_Locks.Unlock (State_Lock);
            end loop;
         end;

         CuBit.Futex_Locks.Lock (State_Lock);
         VST_DSP.Render_Osc
           (State        => Osc,
            Produced_TSC => CuBit.Benchmark_Clock.Read_Counter,
            Generation   => VST_Node.Active_Generation,
            Block        => Block);
         CuBit.Futex_Locks.Unlock (State_Lock);

         VST_Node.Write_Outlet (Block);

         if Backpressured then
            --  Downstream HDA clock is pacing us directly; reset standalone
            --  TSC pacer so the two clocks never fight.
            Start_Us := 0;
            Blocks_Sent := 0;
         else
            Now_Rd := CuBit.Monotonic.Read;
            Now_Us := (if Now_Rd.Available then Now_Rd.Microseconds
                       else CuBit.Monotonic.Milliseconds * 1_000);
            if Start_Us = 0 then
               Start_Us := Now_Us;
               Blocks_Sent := 0;
            end if;
            Blocks_Sent := Blocks_Sent + 1;
            Target_Us := Start_Us + (Blocks_Sent * 3_800) / 3;
            if Now_Us > Target_Us + 50_000 then
               Start_Us := Now_Us;
               Blocks_Sent := 0;
            elsif Target_Us > Now_Us then
               CuBit.Waits.Sleep_Until (CuBit.Waits.Microseconds (Target_Us));
            end if;
         end if;
      end if;

      if VST_Node.Shutting_Down then
         Done := True;
      end if;
   end Step_Osc;

   package Osc_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => True,
      Skip_Activity_Wait        => True,
      Init                      => Init_Osc,
      Step                      => Step_Osc,
      Quiesce                   => VST_Node.Stop);
begin
   Osc_App.Run;
end Main;
