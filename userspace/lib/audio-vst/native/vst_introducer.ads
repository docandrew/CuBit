------------------------------------------------------------------------------
--  CuBit Zero-Snooping Peer-to-Peer CCL.IPC Stream Introducer
--
--  Shared by ccl-console.app and bench-audio-ccl.app:
--    * Spawn_Node: launches an isolated CCL.IPC child via CuBit.Launching and
--      receives its callable CAP_ENDPOINT via CCL_IPC_REGISTER_NODE.
--    * Splice_Endpoints: performs the 2-step zero-snooping introduction:
--        1. CCL_IPC_PREPARE_OUTLET -> Producer mints a port-scoped Outlet_EP
--        2. CCL_IPC_CONNECT_INLET  -> Moves Outlet_EP into Consumer, which
--           then negotiates its own private CAP_MEMORY ring directly with
--           Producer via CCL_IPC_ATTACH_RING.
--      The introducer NEVER creates, holds, or maps the data ring.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Launching;

package VST_Introducer is

   --  Ensure the background CCL_IPC_REGISTER_NODE listener thread is running.
   procedure Ensure_Started (OK : out Boolean);

   --  Launch Program via Process_Manager, wait for its CCL_IPC_REGISTER_NODE
   --  handshake, and return its callable CAP_ENDPOINT and Child handle.
   procedure Spawn_Node
     (Launcher : CuBit.Launching.Launcher;
      Program  : String;
      Target   : out CuBit.Handles.Endpoint;
      Spawned  : out CuBit.Launching.Child;
      OK       : out Boolean);

   --  Zero-snooping peer-to-peer stream introduction between any two callable
   --  CCL.IPC endpoints (whether launched children or system services like mixer.svc).
   procedure Splice_Endpoints
     (Producer_EP : CuBit.Handles.Endpoint;
      Outlet_Port : Positive;
      Consumer_EP : CuBit.Handles.Endpoint;
      Inlet_Port  : Positive;
      Generation  : Unsigned_64;
      Channel_Key : Unsigned_64 := 0;
      OK          : out Boolean);

   --  Retire a spliced Inlet (Direction = 0) or Outlet (Direction = 1).
   procedure Unsplice_Endpoint
     (Target_EP  : CuBit.Handles.Endpoint;
      Direction  : Unsigned_64;
      Port       : Positive;
      Generation : Unsigned_64 := 0);

end VST_Introducer;
