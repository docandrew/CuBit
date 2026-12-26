------------------------------------------------------------------------------
--  CuBit Transparent CCL.IPC Audio Node Runtime (Peer-to-Peer, Zero Snooping)
--
--  Provides UNIX-simple Read_Inlet / Write_Outlet / Start primitives for any
--  isolated VST plugin process:
--    * Mints a badged callable CAP_ENDPOINT for Self_Recv and registers it
--      with Startup.Launcher (CCL_IPC_REGISTER_NODE).
--    * Serves CCL.IPC DESCRIBE + INVOKE + peer-to-peer SPLICE handshakes
--      (PREPARE_OUTLET, CONNECT_INLET, ATTACH_RING, UNSPLICE) on a background
--      control thread without ever blocking the real-time audio loop.
--    * Uses Memory_Objects.Adopt on peer-created rings and Notifications.Wake
--      Ended detection so consumer or producer death cleans up cleanly with
--      zero faults, zero leaks, and seamless live re-splicing.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.IPC;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CuBit.Handles;
with USB_MIDI_Ring;
with VST_Audio_Ring;

package VST_Node is

   Max_Fanout : constant := 4;

   type Invoke_Callback is access procedure
     (Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope);

   --  Start the node's background control-plane thread and register its
   --  callable CAP_ENDPOINT with Launcher (Startup.Launcher).
   --  Audio_Inlet_Port / MIDI_Inlet_Port name the descriptor port indices
   --  (0 = disabled) so multi-port plugins (e.g. vst-osc Port 1 = midi,
   --  vst-filter Port 1 = audio / Port 2 = midi) work transparently.
   procedure Start
     (Server           : CCL.IPC.Server.Instance;
      On_Op            : not null Invoke_Callback;
      Launcher         : CuBit.Handles.Endpoint;
      Started          : out Boolean;
      Audio_Inlet_Port : Natural := 1;
      MIDI_Inlet_Port  : Natural := 0);

   --  True once the node has been asked to shut down.
   function Shutting_Down return Boolean;

   --  Signal the node to stop and wake Data_Wait so Control_Thread and any
   --  blocked audio loops exit promptly (safe to invoke from Quiesce).
   procedure Stop;

   --  Wait up to Timeout_Us microseconds for the next block on Inlet 1, then
   --  take it into Block. Returns Taken => False on timeout or disconnected.
   procedure Read_Inlet
     (Block      : out VST_Audio_Ring.Audio_Block;
      Taken      : out Boolean;
      Timeout_Us : Unsigned_64 := 5_000);

   --  Push Block to all currently attached Outlet 1 fanout consumers (up to
   --  Max_Fanout) and wake each consumer's Data_Waker directly. Automatically
   --  respects each downstream ring's Target_Depth watermark so producers lock
   --  to the hardware sink's real clock without overruns. Any consumer whose
   --  Wake returns Ended is automatically retired, unadopted, and freed.
   procedure Write_Outlet
     (Block : VST_Audio_Ring.Audio_Block);

   --  Wait (in 500 us microsecond steps, without holding locks) while any
   --  attached outlet consumer is at or above its ring Target_Depth watermark.
   --  Backpressured is True if the caller actually had to wait on downstream.
   procedure Wait_Outlet_Ready
     (Max_Wait_Us   : Unsigned_64 := 25_000;
      Backpressured : out Boolean);

   --  Non-blocking drain of one queued MIDI_Event from the MIDI inlet ring
   --  (if MIDI_Inlet_Port /= 0 and connected).
   procedure Read_MIDI_Event
     (Event : out USB_MIDI_Ring.MIDI_Event;
      Taken : out Boolean);

   --  Live telemetry helpers for plugin (status) operations.
   function Inlet_Connected return Boolean;
   function MIDI_Inlet_Connected return Boolean;
   function Inlet_Generation return Unsigned_64;
   function Outlet_Consumer_Count return Natural;
   function Active_Generation return Unsigned_64;

end VST_Node;
