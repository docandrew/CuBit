------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Shut Down... and Restart... from the Apps menu (PWR-003): one confirmation
--  (Cancel / Shut Down or Restart, Enter = confirm, Escape = Cancel), then the
--  typed request to power.svc as Desktop, through Desktop's own requester badge
--  (CuBit.Power_Requests, catalog role power-desktop, startup plan only).
--  power.svc answers at once; Desktop then says "Shutting down..." or
--  "Restarting..." until procmgr stops it with the rest. Cancel sends nothing.
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Power_Requests;

package Desktop_Shutdown is
   type Phase is
     (Closed,         --  no dialog
      Confirming,     --  the confirmation is up
      Shutting_Down,  --  power.svc accepted: the system is stopping / restarting
      Refused);       --  power.svc refused, or could not be asked (Note says why)

   type Mode is (Shut_Down, Restart);

   type Step_Status is (Step_Done, Step_Active, Step_Pending);
   subtype Step_Index is Positive range 1 .. 4;

   function Current return Phase;
   function Current_Mode return Mode;
   function Current_Stage return CuBit.Power_Requests.Stop_Stage;
   function Note return String;

   --  The menu's Shut Down... or Restart...: open the confirmation dialog.
   procedure Ask;
   procedure Ask_Restart;
   --  Escape or Cancel: nothing is sent.
   procedure Cancel;
   --  Enter or Confirm: send Power_Off or Restart to power.svc (bounded:
   --  power.svc answers at once within Answer_Budget_Milliseconds).
   --  Begin_Confirm transitions the modal to Shutting_Down immediately so the
   --  compositor can present one confirmation frame before Dispatch_Pending_Request
   --  submits the IPC to power.svc (since fast shutdown stops desktop.svc in ms).
   procedure Begin_Confirm;
   function Has_Pending_Request return Boolean;
   function Started_At_Ms return Interfaces.Unsigned_64;
   procedure Dispatch_Pending_Request (Changed : out Boolean);
   procedure Confirm;
   --  Dismiss a refusal.
   procedure Dismiss;

   --  Poll power.svc for live shutdown/restart stage and elapsed time while
   --  Current = Shutting_Down. Non-blocking / bounded to 200 ms.
   procedure Poll_Status (Now_Ms : Interfaces.Unsigned_64; Changed : out Boolean);
   function Next_Poll_Ms return Interfaces.Unsigned_64;

   function Progress_Percent return Natural;
   function Step_Label (Idx : Step_Index) return String;
   function Step_State (Idx : Step_Index) return Step_Status;
   function Elapsed_Text return String;

   function Title_Text return String;
   function Progress_Title_Text return String;
   function Refused_Title_Text return String;
   function Confirm_Text return String;
   function Progress_Text return String;

   Body_Text   : constant String := "Apps are asked to close; unsaved work is kept as a recovery copy.";
   Cancel_Text : constant String := "Cancel";
end Desktop_Shutdown;
