------------------------------------------------------------------------------
--  CuBit Isolated VST State-Variable Filter Plugin (vst-filter.app)
--
--  Zero ambient authority: only requests Startup.Launcher.
--  3-line RT audio loop: Read_Inlet -> Process_Filter -> Write_Outlet.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.IPC;
with CCL.IPC.Audio_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Foundation.Runtime;
with CuBit.Futex_Locks;
with Startup;
with USB_MIDI_Ring;
with VST_Audio_Ring;
with VST_DSP;
with VST_Node;

procedure Main is
   State_Lock : CuBit.Futex_Locks.Mutex;
   Filt       : VST_DSP.Filter_State;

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
      Arg_Str : constant String := Request.Text_Arg (1 .. Request.Text_Length);
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      if Ordinal = 1 then
         --  set-mode
         if Arg_Str = "lowpass" then
            Filt.Mode := VST_DSP.Mode_LowPass;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("mode=lowpass");
         elsif Arg_Str = "bandpass" then
            Filt.Mode := VST_DSP.Mode_BandPass;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("mode=bandpass");
         elsif Arg_Str = "highpass" then
            Filt.Mode := VST_DSP.Mode_HighPass;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("mode=highpass");
         elsif Arg_Str = "notch" then
            Filt.Mode := VST_DSP.Mode_Notch;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("mode=notch");
         else
            Reply := CCL.IPC.Wire.Invalid_Request_Reply ("mode must be lowpass|bandpass|highpass|notch");
         end if;
      elsif Ordinal = 2 then
         --  set-cutoff
         declare
            C : constant Integer_64 :=
              Integer_64'Max (40, Integer_64'Min (18_000, Request.Integer_Arg));
         begin
            Filt.Cutoff_Hz := Float (C);
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("cutoff=" & U64_Img (Unsigned_64 (C)) & "Hz");
         end;
      elsif Ordinal = 3 then
         --  set-resonance
         declare
            R : constant Integer_64 :=
              Integer_64'Max (0, Integer_64'Min (95, Request.Integer_Arg));
         begin
            Filt.Resonance := Float (R) / 100.0;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("resonance=" & U64_Img (Unsigned_64 (R)) & "%");
         end;
      elsif Ordinal = 4 then
         --  set-lfo
         declare
            L : constant Integer_64 :=
              Integer_64'Max (0, Integer_64'Min (100, Request.Integer_Arg));
         begin
            Filt.LFO_Depth := Float (L) / 100.0;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("lfo=" & U64_Img (Unsigned_64 (L)) & "%");
         end;
      elsif Ordinal = 5 then
         --  set-bypass
         Filt.Bypass := Request.Boolean_Arg;
         Reply := CCL.IPC.Wire.Ok_Text_Reply
           (if Filt.Bypass then "bypass=true" else "bypass=false");
      elsif Ordinal = 6 then
         --  status
         Reply := CCL.IPC.Wire.Ok_Text_Reply
           ("filter mode=" & VST_DSP.Filter_Mode'Image (Filt.Mode) &
            " cutoff=" & U64_Img (Unsigned_64 (Natural (Filt.Cutoff_Hz))) & "Hz" &
            " res=" & U64_Img (Unsigned_64 (Natural (Filt.Resonance * 100.0))) & "%" &
            " lfo=" & U64_Img (Unsigned_64 (Natural (Filt.LFO_Depth * 100.0))) & "%" &
            " in=" & (if VST_Node.Inlet_Connected then "on" else "off") &
            " midi=" & (if VST_Node.MIDI_Inlet_Connected then "on" else "off") &
            " out=" & U64_Img (Unsigned_64 (VST_Node.Outlet_Consumer_Count)));
      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
      CuBit.Futex_Locks.Unlock (State_Lock);
   end On_Op;

   procedure Init_Filter (OK : out Boolean) is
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
         CCL.IPC.Audio_Contract.FILTER_DESCRIPTOR, Role_Id, Added);
      if Added then
         --  1: set-mode
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
             Arg_Text_Limit => 32, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  2: set-cutoff
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
             Arg_Text_Limit => 0, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  3: set-resonance
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
             Arg_Text_Limit => 0, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  4: set-lfo
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
             Arg_Text_Limit => 0, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  5: set-bypass
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Boolean_Payload,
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
         Audio_Inlet_Port => 1,
         MIDI_Inlet_Port  => 2);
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
   end Init_Filter;

   procedure Step_Filter
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now);
      Block : VST_Audio_Ring.Audio_Block;
      Taken : Boolean;
   begin
      if VST_Node.Shutting_Down then
         Done := True;
         return;
      end if;

      declare
         MIDI_Ev : USB_MIDI_Ring.MIDI_Event;
         Got_Ev  : Boolean;
      begin
         loop
            VST_Node.Read_MIDI_Event (MIDI_Ev, Got_Ev);
            exit when not Got_Ev;
            CuBit.Futex_Locks.Lock (State_Lock);
            VST_DSP.Apply_MIDI_CC_Filter (Filt, MIDI_Ev);
            CuBit.Futex_Locks.Unlock (State_Lock);
         end loop;
      end;

      VST_Node.Read_Inlet (Block, Taken, Timeout_Us => 10_000);
      if VST_Node.Shutting_Down then
         Done := True;
         return;
      end if;

      if Taken then
         CuBit.Futex_Locks.Lock (State_Lock);
         VST_DSP.Process_Filter (Filt, Block);
         CuBit.Futex_Locks.Unlock (State_Lock);
         VST_Node.Write_Outlet (Block);
      end if;
   end Step_Filter;

   package Filter_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => True,
      Skip_Activity_Wait        => True,
      Init                      => Init_Filter,
      Step                      => Step_Filter,
      Quiesce                   => VST_Node.Stop);
begin
   Filter_App.Run;
end Main;
