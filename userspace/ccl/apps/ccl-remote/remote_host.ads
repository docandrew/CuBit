------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The remote session's CCL environment: the shared interpreter over the
--  read-only interfaces this process's manifest was granted (logs.recent,
--  logs.between, logs.minimum, proc.list, config.get/keys, files.home/enter/up/list,
--  images, clock; display.capture with the display-capture grant). It is
--  the Diagnose principal: nothing here writes.
--
--  @description
--  One persistent session for the paired host, so its definitions and kept
--  values last across requests, as in a console. Evaluation is bounded by
--  fuel; a host call blocks on its service (no peer calls back: IPC DAG).
--  logs.set-minimum is published with the logs interface but refused here
--  even when log-control is present: changing what logstore keeps is not
--  diagnosis.
------------------------------------------------------------------------------
pragma Ada_2022;

package Remote_Host is
   procedure Initialize (Success : out Boolean);
   --  Restrict session CCL bindings (files.* and display.capture) to match
   --  the active mTLS Compositor Consent Card checkboxes.
   procedure Set_Session_Grants (Allow_Files : Boolean; Allow_Capture : Boolean);
   --  Evaluate Source: its result as the console shows it ("Type: value"),
   --  or the diagnostic, is kept whole (on the heap, as long as it is)
   --  until the next evaluation, and read in parts (Remote_Wire's
   --  Read_Result).
   procedure Evaluate (Source : String; Succeeded : out Boolean);
   --  Re-evaluate addressable cell %Cell_ID in place via CCL.Sessions
   --  (without appending a new history entry). Changed is True iff the
   --  typed outcome differs from its previous value (value-equality cut-off).
   procedure Reevaluate_Cell
     (Cell_ID   : Positive;
      Succeeded : out Boolean;
      Changed   : out Boolean);
   --  Metadata of the most recent Evaluate or Reevaluate_Cell submission.
   function Last_Cell_ID return Natural;
   function Last_Watch_Kind return String;
   function Last_Effectful return Boolean;
   function Last_Dep_Count return Natural;
   function Last_Dep (Index : Positive) return Positive;
   --  The kept result's length, and up to Count of its characters from
   --  Offset (0-based; "" at or past its end).
   function Result_Length return Natural;
   function Result_Part (Offset, Count : Natural) return String;
end Remote_Host;
