-------------------------------------------------------------------------------
--  CuBitOS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Process lifecycle & control Calls on CAP_PROCESS (IPC revision 2, E3):
--  replacing the retired control syscall (127) and mailbox-delivered exit/fault/
--  control notices with explicit Calls and badged notifications.
--
--  @description
--  Operations on a CAP_PROCESS handle (16#1301# .. 16#1305#):
--   * Send_Control_Label (16#1301#):
--       words(0) = Target process identity word
--       words(1) = Control kind (1 = Stop, 2 = Interrupt, 3 = Reload)
--       Caller's CAP_PROCESS handle must cover Target with RIGHT_WRITE, OR
--       Caller must be Target's live kernel parent (calling on Self_Process).
--       Reply words(0) = Outcome word.
--   * Take_Control_Label (16#1302#):
--       Non-blocking pop of one pending control message for Caller.
--       Reply words(0) = 1 if Found, 0 if Empty;
--             words(1) = Control kind;
--             words(2) = Sender process identity word.
--   * Bind_Control_Notification_Label (16#1303#):
--       words(0) = CAP_NOTIFICATION_OBJECT Wake handle (RIGHT_WRITE), or 0
--                  to unbind. Signalled whenever a control arrives for Caller
--                  (and immediately if one is already pending).
--   * Bind_Reports_Notification_Label (16#1304#):
--       words(0) = CAP_NOTIFICATION_OBJECT Wake handle (RIGHT_WRITE), or 0
--                  to unbind. Signalled whenever an exit or fault report is
--                  posted for Caller (and immediately if one is unread).
--   * Take_Next_Report_Label (16#1305#):
--       Non-blocking pop of the next unread exit or fault report for Caller.
--       Reply tag.label = EVENT_CHILD_EXIT / EVENT_CAP_FAULT /
--       EVENT_PROCESS_FAULT (and tag.length = 3 or 4, words(0..3) = payload)
--       when found; tag.label = 0, tag.length = 0 when empty.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Process_Event_ABI with
   SPARK_Mode => On,
   Pure
is
   Send_Control_Label              : constant := 16#1301#;
   Take_Control_Label              : constant := 16#1302#;
   Bind_Control_Notification_Label : constant := 16#1303#;
   Bind_Reports_Notification_Label : constant := 16#1304#;
   Take_Next_Report_Label          : constant := 16#1305#;

   type Outcome is
     (Ok,
      Refused,
      Busy,
      Target_Gone,
      Bad_Notification);
   for Outcome use
     (Ok               => 0,
      Refused          => 1,
      Busy             => 2,
      Target_Gone      => 3,
      Bad_Notification => 4);

   function Outcome_Word (O : Outcome) return Unsigned_64 is
     (Unsigned_64 (Outcome'Enum_Rep (O)));

   function To_Outcome (W : Unsigned_64) return Outcome is
     (case W is
        when 0 => Ok,
        when 2 => Busy,
        when 3 => Target_Gone,
        when 4 => Bad_Notification,
        when others => Refused);
end Process_Event_ABI;
