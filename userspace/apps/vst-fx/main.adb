------------------------------------------------------------------------------
--  CuBit Isolated VST Multi-FX Plugin (vst-fx.app)
--
--  Zero ambient authority: only requests Startup.Launcher.
--  Stereo Ping-Pong Delay + Warm Soft-Clip Overdrive + Lo-Fi Bitcrusher.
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
with VST_Audio_Ring;
with VST_DSP;
with VST_Node;

procedure Main is
   State_Lock : CuBit.Futex_Locks.Mutex;
   FX         : VST_DSP.FX_State;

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
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      if Ordinal = 1 then
         --  set-delay (10 .. 600 ms)
         declare
            D : constant Integer_64 :=
              Integer_64'Max (10, Integer_64'Min (600, Request.Integer_Arg));
         begin
            FX.Delay_Ms := Float (D);
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("delay=" & U64_Img (Unsigned_64 (D)) & "ms");
         end;
      elsif Ordinal = 2 then
         --  set-feedback (0 .. 88 %)
         declare
            F : constant Integer_64 :=
              Integer_64'Max (0, Integer_64'Min (88, Request.Integer_Arg));
         begin
            FX.Feedback := Float (F) / 100.0;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("feedback=" & U64_Img (Unsigned_64 (F)) & "%");
         end;
      elsif Ordinal = 3 then
         --  set-drive (0 .. 100 %)
         declare
            V : constant Integer_64 :=
              Integer_64'Max (0, Integer_64'Min (100, Request.Integer_Arg));
         begin
            FX.Drive := Float (V) / 100.0;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("drive=" & U64_Img (Unsigned_64 (V)) & "%");
         end;
      elsif Ordinal = 4 then
         --  set-crush (0 .. 100 %)
         declare
            C : constant Integer_64 :=
              Integer_64'Max (0, Integer_64'Min (100, Request.Integer_Arg));
         begin
            FX.Crush := Float (C) / 100.0;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("crush=" & U64_Img (Unsigned_64 (C)) & "%");
         end;
      elsif Ordinal = 5 then
         --  set-mix (0 .. 100 %)
         declare
            M : constant Integer_64 :=
              Integer_64'Max (0, Integer_64'Min (100, Request.Integer_Arg));
         begin
            FX.Mix := Float (M) / 100.0;
            Reply := CCL.IPC.Wire.Ok_Text_Reply ("mix=" & U64_Img (Unsigned_64 (M)) & "%");
         end;
      elsif Ordinal = 6 then
         --  set-bypass
         FX.Bypass := Request.Boolean_Arg;
         Reply := CCL.IPC.Wire.Ok_Text_Reply
           (if FX.Bypass then "bypass=true" else "bypass=false");
      elsif Ordinal = 7 then
         --  status
         Reply := CCL.IPC.Wire.Ok_Text_Reply
           ("fx delay=" & U64_Img (Unsigned_64 (Natural (FX.Delay_Ms))) & "ms" &
            " fb=" & U64_Img (Unsigned_64 (Natural (FX.Feedback * 100.0))) & "%" &
            " drive=" & U64_Img (Unsigned_64 (Natural (FX.Drive * 100.0))) & "%" &
            " crush=" & U64_Img (Unsigned_64 (Natural (FX.Crush * 100.0))) & "%" &
            " mix=" & U64_Img (Unsigned_64 (Natural (FX.Mix * 100.0))) & "%" &
            " in=" & (if VST_Node.Inlet_Connected then "on" else "off") &
            " out=" & U64_Img (Unsigned_64 (VST_Node.Outlet_Consumer_Count)));
      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
      CuBit.Futex_Locks.Unlock (State_Lock);
   end On_Op;

   procedure Init_FX (OK : out Boolean) is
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
         CCL.IPC.Audio_Contract.FX_DESCRIPTOR, Role_Id, Added);
      if Added then
         for I in 1 .. 5 loop
            CCL.IPC.Server.Add_Operation
              (Srv, Role_Id,
               (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
                Arg_Text_Limit => 0, Arg_Binding => <>,
                Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
                Result_Binding => <>), Op_Ord, Added);
         end loop;
         --  6: set-bypass
         CCL.IPC.Server.Add_Operation
           (Srv, Role_Id,
            (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Boolean_Payload,
             Arg_Text_Limit => 0, Arg_Binding => <>,
             Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
             Result_Binding => <>), Op_Ord, Added);
         --  7: status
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

      if Startup.Scheduling.Present then
         CuBit.Foundation.Runtime.Reserve_Realtime
           (Period_Us => 5_000,
            Budget_Us => 600,
            Authority => Startup.Scheduling.Value,
            OK        => RT_OK);
      end if;

      OK := True;
   end Init_FX;

   procedure Step_FX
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

      VST_Node.Read_Inlet (Block, Taken, Timeout_Us => 10_000);
      if VST_Node.Shutting_Down then
         Done := True;
         return;
      end if;

      if Taken then
         CuBit.Futex_Locks.Lock (State_Lock);
         VST_DSP.Process_FX (FX, Block);
         CuBit.Futex_Locks.Unlock (State_Lock);
         VST_Node.Write_Outlet (Block);
      end if;
   end Step_FX;

   package FX_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => True,
      Skip_Activity_Wait        => True,
      Init                      => Init_FX,
      Step                      => Step_FX,
      Quiesce                   => VST_Node.Stop);
begin
   FX_App.Run;
end Main;
