with Interfaces;
with Desktop_Async_Worker;
with Desktop_Launch;

package Desktop_Launch_Refresh is
   Worker_Wake_Badge : constant Interfaces.Unsigned_64 :=
     Desktop_Async_Worker.Worker_Wake_Badge;

   --  Initialize once at startup; yields incremental Config_Service reads on
   --  Desktop_Async_Worker Lane 2 so menu refresh never stalls the compositor
   --  or starves Lane 0/Lane 1 work.
   procedure Initialize;
   procedure Request;
   --  Non-blocking main-loop hook (all Config IPC runs on Desktop_Async_Worker).
   procedure Pump (Sequence : in out Interfaces.Unsigned_64);
   procedure Quarantine;
   function Can_Take (Visible : Boolean) return Boolean;
   function Has_Ready return Boolean;
   procedure Take (Visible : Boolean; Items : out Desktop_Launch.Menu; Updated : out Boolean);
   procedure Stop;
end Desktop_Launch_Refresh;
