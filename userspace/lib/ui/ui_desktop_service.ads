------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The desktop endpoint of a UI program (CAP-002): its "desktop" startup
--  entry (manifest: request-service desktop read-write desktop), looked up
--  once. The null handle when the program has none.
------------------------------------------------------------------------------
with CuBit.Handles;

package UI_Desktop_Service is
   Binding : constant String := "desktop";
   function Endpoint return CuBit.Handles.Endpoint;
   --  HOTSWAP-001.4: Refresh the process's desktop endpoint from procmgr
   --  over the badged introducer after a desktop.svc or GPU hot-swap.
   procedure Reconnect (Reconnected : out Boolean);
end UI_Desktop_Service;
