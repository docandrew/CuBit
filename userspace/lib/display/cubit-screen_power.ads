------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK declarative display power, screensaver, and KVM-resilient wake
--  state machine plus canonical config.svc codecs (`power.display.policy`
--  and `power.display.action`).
--
--  Design invariants:
--    * Strong distinct Ada types for physical/time/protocol domains
--      (Monotonic_Millis, Timeout_Seconds, Pointer_Delta_Pixels, Retry_Count,
--      Trigger_Sequence).
--    * Zero heap allocation, Pure, SPARK_Mode.
--    * Waking input (first keypress, button click, or wheel step from
--      Screensaver / Blanked / Waking) is swallowed so it never leaks into an
--      application underneath.
--    * KVM-resilient wake: Blanked -> Waking issues Power_On; if an output
--      fails to relight (HPD bounce, SCDC/FRL mismatch, KVM EDID hiccup),
--      Record_Power_Result immediately escalates to Power_Retrain and arms
--      bounded periodic retries before cleanly falling back to Active so the
--      compositor never wedges if the KVM is still switched away.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Screen_Power with SPARK_Mode, Pure is
   --  Distinct domain types (enforced by compiler & SPARK).
   type Monotonic_Millis     is new Unsigned_64;
   type Timeout_Seconds      is new Natural range 0 .. 86_400;
   type Pointer_Delta_Pixels is new Natural range 0 .. 65_535;
   type Retry_Count          is new Natural range 0 .. 8;
   type Inhibit_Depth        is new Natural range 0 .. 64;
   type Trigger_Sequence     is new Unsigned_32;

   No_Deadline : constant Monotonic_Millis := Monotonic_Millis'Last;
   Never       : constant Timeout_Seconds  := 0;

   Default_Saver_Delay      : constant Timeout_Seconds      := 300;   --  5 min
   Default_Blank_Delay      : constant Timeout_Seconds      := 600;   --  10 min
   Default_Motion_Threshold : constant Pointer_Delta_Pixels := 6;

   --  Grace window after an explicit "Preview Screensaver" or "Blank Now"
   --  button click so releasing the button or slight mouse settle does not
   --  immediately cancel the action.
   Trigger_Grace_Ms       : constant Monotonic_Millis := 1_000;
   --  Bounded KVM wake retry cadence (max 4 retries over ~6 s).
   Wake_Retry_Interval_Ms : constant Monotonic_Millis := 1_500;
   Max_Wake_Retries       : constant Retry_Count      := 4;

   function To_Millis (Seconds : Timeout_Seconds) return Monotonic_Millis is
     (Monotonic_Millis (Seconds) * 1_000);

   function Saturating_Add (Base, Delta_Ms : Monotonic_Millis) return Monotonic_Millis is
     (if Base > Monotonic_Millis'Last - Delta_Ms
      then Monotonic_Millis'Last
      else Base + Delta_Ms);

   type Screensaver_Kind is
     (Saver_Off,
      Saver_Blank,
      Saver_Clock,
      Saver_Starfield,
      Saver_Emblem);

   type Power_Phase is
     (Phase_Active,
      Phase_Screensaver,
      Phase_Blanked,
      Phase_Waking);

   type Wake_Reason is
     (Wake_None,
      Wake_Keyboard,
      Wake_Pointer_Button,
      Wake_Pointer_Motion,
      Wake_Pointer_Wheel,
      Wake_External_Trigger,
      Wake_Output_Hotplug,
      Wake_Policy_Disabled);

   type Output_Power_Command is
     (Cmd_None,
      Cmd_Power_Off,
      Cmd_Power_On,
      Cmd_Power_Retrain);

   type Trigger_Kind is
     (Trigger_None,
      Trigger_Preview,
      Trigger_Blank_Now,
      Trigger_Retrain_Now,
      Trigger_Wake);

   type Input_Event_Kind is
     (Input_Key_Press,
      Input_Key_Release,
      Input_Pointer_Button,
      Input_Pointer_Motion,
      Input_Pointer_Wheel);

   type Policy is record
      Saver               : Screensaver_Kind     := Saver_Starfield;
      Saver_Delay         : Timeout_Seconds      := Default_Saver_Delay;
      Blank_Delay         : Timeout_Seconds      := Default_Blank_Delay;
      Retrain_On_KVM_Wake : Boolean              := True;
      Motion_Threshold    : Pointer_Delta_Pixels := Default_Motion_Threshold;
   end record;

   Default_Policy : constant Policy := (others => <>);

   type Trigger_Request is record
      Sequence : Trigger_Sequence := 0;
      Kind     : Trigger_Kind     := Trigger_None;
   end record;

   type State is record
      Phase              : Power_Phase      := Phase_Active;
      Last_Input_Ms      : Monotonic_Millis := 0;
      Phase_Entered_Ms   : Monotonic_Millis := 0;
      Grace_Until_Ms     : Monotonic_Millis := 0;
      Inhibit_Count      : Inhibit_Depth    := 0;
      Wake_Attempts      : Retry_Count      := 0;
      Next_Wake_Retry_Ms : Monotonic_Millis := 0;
      Last_Wake          : Wake_Reason      := Wake_None;
      Preview_Active     : Boolean          := False;
      Hardware_Blanked   : Boolean          := False;
      Software_Blank_Painted : Boolean      := False;
      Last_Trigger_Seq   : Trigger_Sequence := 0;
      Blank_Cycles       : Unsigned_64      := 0;
      Wake_Retrains      : Unsigned_64      := 0;
   end record;

   function Invariant (S : State) return Boolean is
     ((if S.Phase /= Phase_Screensaver then not S.Preview_Active) and then
      (if S.Phase /= Phase_Waking then S.Wake_Attempts = 0 and then S.Next_Wake_Retry_Ms = 0) and then
      (if S.Phase = Phase_Active then not S.Hardware_Blanked and then not S.Software_Blank_Painted));

   function Effective_Saver (Item : Policy; Preview : Boolean) return Screensaver_Kind is
     (if Item.Saver /= Saver_Off then Item.Saver
      elsif Preview then Saver_Emblem
      else Saver_Off);

   function Should_Render_Screensaver (S : State) return Boolean is
     (S.Phase = Phase_Screensaver);

   function Should_Render_Black (S : State) return Boolean is
     (S.Phase = Phase_Blanked or else S.Phase = Phase_Waking);

   function Should_Pause_Flips (S : State) return Boolean is
     (S.Phase = Phase_Blanked and then
      (S.Hardware_Blanked or else S.Software_Blank_Painted));

   function Cursor_Hidden (S : State) return Boolean is
     (S.Phase /= Phase_Active);

   procedure Init
     (S      : out State;
      Now_Ms : Monotonic_Millis)
     with Post => Invariant (S) and then S.Phase = Phase_Active and then
                  S.Last_Input_Ms = Now_Ms and then S.Phase_Entered_Ms = Now_Ms;

   procedure Add_Inhibit (S : in out State)
     with Pre  => Invariant (S),
          Post => Invariant (S) and then
                  (if S'Old.Inhibit_Count < Inhibit_Depth'Last
                   then S.Inhibit_Count = S'Old.Inhibit_Count + 1
                   else S.Inhibit_Count = Inhibit_Depth'Last);

   procedure Release_Inhibit (S : in out State)
     with Pre  => Invariant (S),
          Post => Invariant (S) and then
                  (if S'Old.Inhibit_Count > 0
                   then S.Inhibit_Count = S'Old.Inhibit_Count - 1
                   else S.Inhibit_Count = 0);

   --  Process one user input event.
   --  Swallow = True means desktop.svc MUST NOT forward this event to any app
   --  (physical modifier/button tracking still updates before this check).
   procedure Observe_Input
     (S       : in out State;
      Cfg     : Policy;
      Kind    : Input_Event_Kind;
      Delta_P : Pointer_Delta_Pixels;
      Now_Ms  : Monotonic_Millis;
      Swallow : out Boolean;
      Command : out Output_Power_Command)
     with Pre  => Invariant (S),
          Post => Invariant (S) and then
                  (if S'Old.Phase = Phase_Active then
                      not Swallow and then Command = Cmd_None and then
                      S.Phase = Phase_Active);

   --  Advance idle / blank / KVM wake-retry timers at Now_Ms.
   procedure Tick
     (S       : in out State;
      Cfg     : Policy;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
     with Pre  => Invariant (S),
          Post => Invariant (S);

   --  Record the outcome of executing Command across outputs.
   --  If Power_On failed on a KVM display and Cfg.Retrain_On_KVM_Wake is set,
   --  Follow_Up immediately returns Cmd_Power_Retrain.
   procedure Record_Power_Result
     (S                    : in out State;
      Cfg                  : Policy;
      Applied              : Output_Power_Command;
      All_Succeeded        : Boolean;
      Any_Hardware_Blanked : Boolean;
      Now_Ms               : Monotonic_Millis;
      Follow_Up            : out Output_Power_Command)
     with Pre  => Invariant (S),
          Post => Invariant (S);

   --  Note that one software-black frame has been presented while Blanked on
   --  hardware without DPMS support (so subsequent flips can pause cleanly).
   procedure Note_Software_Blank_Painted (S : in out State)
     with Pre  => Invariant (S),
          Post => Invariant (S);

   --  Apply a live policy update (e.g. from settings.app via config.svc).
   --  If the user disabled screensaver/blank while currently in that phase,
   --  cleanly return to Active (issuing wake if hardware-blanked).
   procedure Apply_Policy_Change
     (S       : in out State;
      Cfg     : Policy;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
     with Pre  => Invariant (S),
          Post => Invariant (S);

   --  Apply an explicit one-shot trigger (Preview, Blank Now, Retrain, Wake).
   procedure Apply_Trigger
     (S       : in out State;
      Cfg     : Policy;
      Req     : Trigger_Request;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
     with Pre  => Invariant (S),
          Post => Invariant (S);

   --  Notify the state machine that a display output reconnected (e.g., KVM
   --  switched back while Waking or Blanked).
   procedure Note_Output_Reconnected
     (S       : in out State;
      Now_Ms  : Monotonic_Millis;
      Command : out Output_Power_Command)
     with Pre  => Invariant (S),
          Post => Invariant (S);

   --  Next monotonic deadline for waitForActivity, or No_Deadline when idle
   --  timers do not need a wakeup.
   function Next_Deadline_Ms
     (S      : State;
      Cfg    : Policy;
      Now_Ms : Monotonic_Millis) return Monotonic_Millis
     with Pre => Invariant (S);

   ---------------------------------------------------------------------------
   --  Canonical ASCII config.svc codecs
   --    power.display.policy:
   --      "v1 saver=<kind> saver_s=<N> blank_s=<N> kvm_retrain=<0|1>"
   --    power.display.action:
   --      "v1 <seq> <preview|blank|retrain|wake>"
   ---------------------------------------------------------------------------
   Max_Encoded_Length : constant := 128;
   subtype Encoded_Buffer is String (1 .. Max_Encoded_Length);

   function Saver_Tag (Kind : Screensaver_Kind) return String;
   function Saver_Label (Kind : Screensaver_Kind) return String;
   function Trigger_Tag (Kind : Trigger_Kind) return String;

   procedure Encode_Policy
     (Item   : Policy;
      Buffer : out Encoded_Buffer;
      Last   : out Natural)
     with Post => Last in 1 .. Max_Encoded_Length;

   procedure Decode_Policy
     (Source : String;
      Item   : out Policy;
      Valid  : out Boolean);

   procedure Encode_Trigger
     (Item   : Trigger_Request;
      Buffer : out Encoded_Buffer;
      Last   : out Natural)
     with Post => Last in 1 .. Max_Encoded_Length;

   procedure Decode_Trigger
     (Source : String;
      Item   : out Trigger_Request;
      Valid  : out Boolean);
end CuBit.Screen_Power;
