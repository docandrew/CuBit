------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC command dispatcher and typed event/status outlet encoder for
--  Clock (clock.app, APP-010.1).
------------------------------------------------------------------------------
pragma Ada_2022;
with Clock_Model;

package Clock_CCL is
   package M renames Clock_Model;

   type RPC_Op is
     (Op_Now,
      Op_World_List,
      Op_World_Add,
      Op_Timer_List,
      Op_Timer_Add,
      Op_Timer_Start,
      Op_Timer_Pause,
      Op_Timer_Reset,
      Op_Stopwatch_Status,
      Op_Stopwatch_Toggle,
      Op_Stopwatch_Lap,
      Op_Stopwatch_Reset,
      Op_Alarm_List,
      Op_Alarm_Add,
      Op_Alarm_Toggle,
      Op_Format_24h,
      Op_Unknown);

   Max_Reply_Bytes : constant := 4_096;

   type RPC_Reply is record
      OK         : Boolean := False;
      Changed_UI : Boolean := False;
      Body_Text  : String (1 .. Max_Reply_Bytes) := [others => ' '];
      Body_Len   : Natural range 0 .. Max_Reply_Bytes := 0;
   end record;

   function Reply_String (R : RPC_Reply) return String is
     (R.Body_Text (1 .. R.Body_Len));

   function Parse_Op (Name : String) return RPC_Op;

   procedure Dispatch
     (Model : in out M.Model_State;
      Op    : RPC_Op;
      Arg   : String;
      Reply : out RPC_Reply);

   procedure Execute_Command
     (Model   : in out M.Model_State;
      Command : String;
      Reply   : out RPC_Reply);

   --  Encode a CCL event/status record for com.cubit-os.clock.events outlet.
   procedure Format_Event_Record
     (Model  : M.Model_State;
      Event  : M.Triggered_Event;
      Buffer : out String;
      Length : out Natural);

end Clock_CCL;
