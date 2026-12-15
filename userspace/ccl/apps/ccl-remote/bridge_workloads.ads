------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Declarative workload supervisor (launch/health/restart inside Trust Zones)
--  and reboot-persistent Blueprint storage in config.svc (BRIDGE-002 M2).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Bridge_Policy;

package Bridge_Workloads is
   package BP renames Bridge_Policy;

   type Restart_Policy is (Restart_Never, Restart_On_Failure, Restart_Always);

   function Parse_Restart_Policy (S : String) return Restart_Policy;
   function Policy_Name (P : Restart_Policy) return String;

   --  Launch a signed workload binary inside an active non-System Trust Zone
   --  and register it with the Bridge supervisor.
   procedure Launch_Workload
     (Domain_Word : Unsigned_64;
      Zone_Label  : String;
      Program     : String;
      Policy      : Restart_Policy;
      Workload_Id : out Unsigned_32;
      Pid_Word    : out Unsigned_64;
      OK          : out Boolean);

   --  Stop a supervised workload by numeric Id (or all workloads in a Zone).
   procedure Stop_Workload (Workload_Id : Unsigned_32; Found : out Boolean);
   procedure Stop_Zone_Workloads (Domain_Word : Unsigned_64);

   --  Non-blocking supervision tick: poll child exits and honor restart policy.
   procedure Pump;

   --  Append JSON array items (without surrounding [ ]) of supervised workloads
   --  visible to the caller under SPARK-proved Bridge_Policy scoping.
   procedure Append_Workloads_JSON
     (Buf        : in out String;
      Len        : in out Natural;
      Vis        : BP.Visibility_Mode;
      Viewer_Dom : Unsigned_64);

   --  Persist / delete / list declarative Zone+Workload Blueprint entries in
   --  config.svc (`bridge.blueprint.zone.<slug>`) for reboot persistence.
   procedure Persist_Zone_Blueprint
     (Label       : String;
      Color_Hex   : String;
      Net_Mode    : String;
      Shielded    : Boolean;
      Headless    : Boolean;
      Ephemeral   : Boolean;
      Allow_Write : Boolean;
      Require_HW  : Boolean;
      Port_First  : Unsigned_16;
      Port_Last   : Unsigned_16;
      Workload    : String;
      Policy      : Restart_Policy;
      Saved       : out Boolean);

   procedure Remove_Zone_Blueprint (Label : String; Removed : out Boolean);

   procedure Append_Persisted_JSON
     (Buf : in out String;
      Len : in out Natural);

   --  Reconcile persisted `bridge.blueprint.zone.*` entries from config.svc
   --  once on boot (re-spawning zones and re-launching declared workloads).
   procedure Reconcile_On_Boot;

end Bridge_Workloads;
