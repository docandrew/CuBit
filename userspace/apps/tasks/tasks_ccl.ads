------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC command dispatcher and typed CCL snapshot outlet encoder for
--  Task Manager (tasks.app, APP-001.11).
--
--  @description
--  Exposes clean CCL operations for CLI/console tools:
--    list, inspect, filter, zone, category, sort, preset, select, pause,
--    freeze-zone, thaw-zone
--  and produces a self-describing CCL record for the `com.cubit-os.tasks.snapshot`
--  broadcast outlet.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Tasks_Model;

package Tasks_CCL is
   package M renames Tasks_Model;

   type RPC_Op is
     (Op_List,
      Op_Inspect,
      Op_Filter,
      Op_Zone,
      Op_Category,
      Op_Sort,
      Op_Preset,
      Op_Select,
      Op_Pause,
      Op_Freeze_Zone,
      Op_Thaw_Zone,
      Op_Unknown);

   --  Side-effect requested by an RPC that requires native IPC authority.
   type Authority_Action is (Action_None, Action_Freeze_Zone, Action_Thaw_Zone);

   Max_Reply_Bytes : constant := 4_096;

   type RPC_Reply is record
      OK          : Boolean := False;
      Changed_UI  : Boolean := False;
      Action      : Authority_Action := Action_None;
      Target_Zone : Unsigned_64 := 0;
      Body_Text   : String (1 .. Max_Reply_Bytes) := [others => ' '];
      Body_Len    : Natural range 0 .. Max_Reply_Bytes := 0;
   end record;

   function Reply_String (R : RPC_Reply) return String is
     (R.Body_Text (1 .. R.Body_Len));

   function Parse_Op (Name : String) return RPC_Op;

   --  Dispatch a named CCL RPC operation with optional argument text.
   procedure Dispatch
     (Model : in out M.Model_State;
      Op    : RPC_Op;
      Arg   : String;
      Reply : out RPC_Reply);

   --  Convenience: parse and dispatch a single-line CLI command like:
   --    "tasks.filter desktop" or "tasks.sort memory desc" or "tasks.list"
   procedure Execute_Command
     (Model   : in out M.Model_State;
      Command : String;
      Reply   : out RPC_Reply);

   --  Encode a compact CCL snapshot record for the com.cubit-os.tasks.snapshot outlet.
   procedure Format_Snapshot_Record
     (Model  : M.Model_State;
      Buffer : out String;
      Length : out Natural);

end Tasks_CCL;
