with Interfaces; use Interfaces;
with CuBit.Messages;
with CuBit.Handles;

-- The driver's channel to its supervisor, devmgr (CAP-002). Its endpoint is
-- the startup capability "device-manager"; devmgr never calls or submits to
-- intel-gpu (16#0A21# control commands are pulled via Watch/Take/Answer), so
-- intel-gpu calls devmgr synchronously without cycles (IPC rev 2).
-- Driver-only: this unit names the driver's own startup table.
package Intel_GPU_Supervisor is
   subtype Message is CuBit.Messages.Message;
   subtype MessageTag is CuBit.Messages.MessageTag;

   function Endpoint return CuBit.Handles.Endpoint;

   -- Single synchronous call (no BUSY retry), stripping IPC flags from Msg.tag.
   function Call_Once (Msg : in out Message; Deadline : Unsigned_64) return Boolean;

   -- Synchronous call retrying on explicit startup-busy (16#F002#) up to Timeout_Ms.
   -- On True, Msg holds the reply with IPC flags stripped from Msg.tag.
   function Call (Msg : in out Message; Timeout_Ms : Unsigned_64 := 30_000) return Boolean;

   -- Synchronous Call_Accepting retrying on 16#F002# up to Timeout_Ms, accepting
   -- a carried Device_Memory region (closing any other carried handle).
   function Call_Region
     (Msg        : in out Message;
      Region     : out CuBit.Handles.Device_Memory;
      Timeout_Ms : Unsigned_64 := 30_000) return Boolean;
end Intel_GPU_Supervisor;
