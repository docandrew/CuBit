------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC command dispatcher and typed com.cubit-os.notes.todos /
--  com.cubit-os.notes.events outlet encoders for Notes (notes.app, APP-010.2).
------------------------------------------------------------------------------
pragma Ada_2022;
with Notes_Model;

package Notes_CCL is
   package M renames Notes_Model;

   type RPC_Op is
     (Op_List,
      Op_Search,
      Op_Get,
      Op_Create,
      Op_Append,
      Op_Todos,
      Op_Toggle_Todo,
      Op_Delete,
      Op_From_Template,
      Op_Clear_Checked,
      Op_Unknown);

   Max_Reply_Bytes : constant := 4_096;

   type RPC_Reply is record
      OK          : Boolean := False;
      Changed_UI  : Boolean := False;
      Todos_Dirty : Boolean := False;
      Body_Text   : String (1 .. Max_Reply_Bytes) := [others => ' '];
      Body_Len    : Natural range 0 .. Max_Reply_Bytes := 0;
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

   --  Encode all recognized checkboxes across notes for com.cubit-os.notes.todos
   --  (consumed by calendar.app and alerts.svc!).
   procedure Format_Todos_Outlet
     (Model  : M.Model_State;
      Buffer : out String;
      Length : out Natural);

end Notes_CCL;
