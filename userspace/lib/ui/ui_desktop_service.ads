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

   --  COMP-001.3: Runtime Headless <-> GUI promotion (Attach_UI / Demote_GUI).
   --  Attach installs a desktop endpoint transferred via OP_ATTACH_UI;
   --  Detach closes a dynamically attached desktop endpoint from CSPACE so
   --  the demoted process holds zero desktop authority.
   procedure Attach (EP : CuBit.Handles.Endpoint);
   procedure Detach;
   function Dynamically_Attached return Boolean;
end UI_Desktop_Service;
