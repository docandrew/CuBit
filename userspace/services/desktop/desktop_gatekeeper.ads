------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Compositor-owned Trust Gatekeeper & System Switch Confirmation modal
--  (TRUST-001.2 / TRUST-001.4).
--
--  @description
--  Renders themed 3D beveled security dialogs with CuBit.UI.Trust_Chain_View
--  provenance cards, live OS-to-User Reverse-TOTP verification strip, raised
--  shortcut keycaps, focus rings, dynamic height resizing on [D] Technical
--  Details toggle, and full keyboard/pointer navigation.
--
--  App launch admissibility is strictly governed by the SPARK-proved
--  CuBit_Gatekeeper_Policy (Tampered/Revoked/Malformed are hard-blocked with
--  no override; third-party publishers are strictly capped to apps only).
------------------------------------------------------------------------------
pragma Ada_2022;

with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Trust_Chain_View;
with CuBit_Gatekeeper_Policy;

package Desktop_Gatekeeper is

   package UI   renames CuBit.UI;
   package TCV  renames CuBit.UI.Trust_Chain_View;
   package GK   renames CuBit_Gatekeeper_Policy;

   type Modal_Kind is (Kind_None, Kind_App_Gatekeeper, Kind_System_Switch);

   type Action is
     (Act_None,
      Act_Cancel,
      Act_Run_Sandboxed,
      Act_Trust_This_App,
      Act_Lookup_Publisher,
      Act_Confirm_Switch);

   Max_Buttons : constant := 5;
   subtype Button_Index is Positive range 1 .. Max_Buttons;

   type Button_Kind is
     (Btn_Toggle_Details,
      Btn_Cancel,
      Btn_Run_Sandboxed,
      Btn_Trust_App,
      Btn_Lookup_Publisher,
      Btn_Confirm_Switch);

   type Button_Slot is record
      Kind  : Button_Kind := Btn_Cancel;
      Key   : CuBit.Keys.Key := CuBit.Keys.Escape;
      Label : String (1 .. 36) := [others => ' '];
      Len   : Natural := 0;
   end record;

   type Button_Array is array (Button_Index) of Button_Slot;

   type State is record
      Kind           : Modal_Kind := Kind_None;
      Failure        : GK.Verification_Failure := GK.Fail_Tampered;
      Options        : GK.Gatekeeper_Options := (others => <>);
      Lookup_URL     : String (1 .. GK.Max_URL_Length) := [others => ' '];
      Lookup_URL_Len : GK.URL_Length := 0;
      Title          : String (1 .. 80) := [others => ' '];
      Title_Len      : Natural := 0;
      Subtitle       : String (1 .. 140) := [others => ' '];
      Subtitle_Len   : Natural := 0;
      App_Name       : String (1 .. 80) := [others => ' '];
      App_Name_Len   : Natural := 0;
      App_ID         : String (1 .. 96) := [others => ' '];
      App_ID_Len     : Natural := 0;
      Switch_Tag     : Natural := 0;
      Chain          : TCV.Chain_Model;
      Show_Details   : Boolean := False;
      Buttons        : Button_Array;
      Button_Count   : Natural range 0 .. Max_Buttons := 0;
      Focused        : Natural range 0 .. Max_Buttons := 0;
      Hovered        : Natural range 0 .. Max_Buttons := 0;
      Pressing       : Natural range 0 .. Max_Buttons := 0;
   end record;

   function Is_Open (S : State) return Boolean is (S.Kind /= Kind_None);

   procedure Close (S : in out State);

   --  Open the Untrusted / Blocked App Gatekeeper modal.
   --  Policy decisions come strictly from SPARK-proved CuBit_Gatekeeper_Policy.
   procedure Open_App_Gatekeeper
     (S                      : out State;
      Failure                : GK.Verification_Failure;
      App_Title              : String;
      App_ID                 : String;
      Policy_Allows_Unsigned : Boolean := True;
      Publisher_Name         : String := "";
      Fingerprint            : String := "";
      Technical              : String := "");

   --  Open the System Upgrade / Snapshot Switch confirmation modal protected
   --  by the live OS-to-User Reverse-TOTP Verification Seal.
   procedure Open_System_Switch
     (S          : out State;
      Title      : String;
      Subtitle   : String;
      Chain      : TCV.Chain_Model;
      Switch_Tag : Natural := 0);

   function Modal_Rect (S : State; Screen : UI.Rect) return UI.Rect;

   function Button_Rect
     (S      : State;
      Screen : UI.Rect;
      Index  : Button_Index) return UI.Rect;

   procedure Handle_Key
     (S        : in out State;
      Key      : CuBit.Keys.Key;
      Changed  : out Boolean;
      Resolved : out Action);

   procedure Handle_Pointer
     (S        : in out State;
      Screen   : UI.Rect;
      X, Y     : Natural;
      Pressed  : Boolean;
      Released : Boolean;
      Changed  : out Boolean;
      Resolved : out Action);

   procedure Draw
     (S              : State;
      C              : UI.Canvas;
      Screen         : UI.Rect;
      Colors         : UI.Theme;
      OS_Code_Text   : String;
      OS_Paired      : Boolean;
      OS_Seconds_Rem : Natural);

end Desktop_Gatekeeper;
