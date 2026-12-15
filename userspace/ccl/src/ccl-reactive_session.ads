------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared reactive cell policy and diamond-safe DAG propagation planner over
--  CCL.Sessions — used identically by both the native CCL Console
--  (ccl_console_view) and CuBit Bridge (ccl-remote / Remote_Host).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CCL.DAG_Scheduler;
with CCL.Sessions;

package CCL.Reactive_Session with SPARK_Mode => On is

   --  Single canonical DAG scheduler instantiation for CCL.Sessions history.
   package DAG is new CCL.DAG_Scheduler
     (Maximum_Nodes => CCL.Sessions.Maximum_History,
      Maximum_Edges => CCL.Sessions.Maximum_History * CCL.Sessions.Maximum_Cell_Dependencies);

   type Changed_Flags is array (CCL.Sessions.History_Index) of Boolean;

   --  Shared auto-live reactive policy for a newly submitted cell.
   type Auto_Live_Spec is record
      Live         : Boolean := False;
      Event_Driven : Boolean := False;
      Interval_Ms  : Interfaces.Unsigned_64 := 0;
   end record;

   --  Canonical policy shared by CCL Console and CuBit Bridge:
   --    * Watch_FS_Path / Watch_Stream -> event-driven (Interval_Ms = 0)
   --    * Watch_Logs / Watch_Processes -> live (2000 ms fallback when local,
   --      or event-driven when topology/log notifications drive it)
   --    * Has_Live_Parent -> event-driven DAG propagation (Interval_Ms = 0)
   --    * Pure static expressions -> static until explicit :watch [s]
   function Classify_Auto_Live
     (Watch           : CCL.Sessions.Watch_Kind;
      Has_Live_Parent : Boolean) return Auto_Live_Spec;

   --  Canonical watch-kind identifier for UI & wire payloads.
   function Watch_Name (W : CCL.Sessions.Watch_Kind) return String;

   --  True when Source is a shared Prelude help command (:prelude, :aliases,
   --  :help, or help, ignoring leading/trailing whitespace).
   function Is_Prelude_Help_Command (Source : String) return Boolean;

   --  Build forward dependency edges for all live (non-deleted) cells in S
   --  and plan diamond-safe topological downstream propagation from Changed.
   procedure Build_And_Plan_Downstream
     (S           : CCL.Sessions.Session;
      Graph       : in out DAG.Graph;
      Changed     : Changed_Flags;
      Order       : out DAG.Node_List;
      Order_Count : out DAG.Node_Count)
   with Pre => Order'First = 1 and then Order'Length >= CCL.Sessions.Maximum_History;

   --  True iff Entry_Value references at least one upstream cell currently
   --  marked True in Changed (supports value-equality early cut-off).
   function Has_Changed_Upstream
     (S           : CCL.Sessions.Session;
      Entry_Value : CCL.Sessions.Submission;
      Changed     : Changed_Flags) return Boolean;

end CCL.Reactive_Session;
