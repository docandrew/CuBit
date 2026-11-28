------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK desktop keyboard security and focus-release policy (UI-045, UI-049)
--
--  @description
--  Tracks two distinct CuBit.Key_State boards for a desktop seat:
--    1. Physical: true physical keyboard state (distinct left/right Shift,
--       Ctrl, Alt and Super keys; E0 2A / E0 36 fake shifts filtered out
--       before any modifier or repeat state is updated).
--    2. Surface_Held: only the keys actually delivered as Key_Pressed to the
--       currently focused surface (Surface_Owner).
--
--  Atomic focus transitions and menu/overlay opens drain every key held in
--  Surface_Held into a bounded Release_List (proved sound, complete and
--  duplicate-free) so no key can remain stuck on either surface.
--
--  Secure_Attention (Ctrl+Alt+Del, with either Ctrl, either Alt, and Delete
--  or Keypad_Decimal) is never delivered to an app regardless of origin:
--  hardware origin triggers the trusted response; non-hardware origin is
--  swallowed as refused.
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Keys;
with CuBit.Key_State;

package Desktop_Key_Policy with SPARK_Mode, Pure is
   package Keys renames CuBit.Keys;
   package KS renames CuBit.Key_State;
   use type Interfaces.Unsigned_8, Interfaces.Unsigned_64, Keys.Key, KS.Board;

   subtype Surface_ID is Interfaces.Unsigned_64;
   NO_SURFACE : constant Surface_ID := 0;

   --  PS/2 set-1 E0 2A / E0 36 "fake shifts" wrapped around navigation keys
   --  by legacy keyboards. Must be ignored before modifier or repeat tracking.
   FAKE_LEFT_SHIFT  : constant Keys.Set1_Code := 16#2A#;
   FAKE_RIGHT_SHIFT : constant Keys.Set1_Code := 16#36#;

   function Is_Fake_Shift (Code : Keys.Set1_Code; Extended : Boolean) return Boolean is
     (Extended and then Code in FAKE_LEFT_SHIFT | FAKE_RIGHT_SHIFT);

   --  Bounded list of keys to release on focus loss or overlay takeover.
   MAX_RELEASES : constant Natural := Keys.Key'Pos (Keys.Key'Last);
   subtype Release_Count is Natural range 0 .. MAX_RELEASES;
   subtype Release_Index is Positive range 1 .. MAX_RELEASES;
   type Release_List is array (Release_Index) of Keys.Key;

   type State is record
      Physical      : KS.Board := KS.Empty_Board;
      Surface_Owner : Surface_ID := NO_SURFACE;
      Surface_Held  : KS.Board := KS.Empty_Board;
   end record;

   function Empty_State return State is
     ((Physical      => KS.Empty_Board,
       Surface_Owner => NO_SURFACE,
       Surface_Held  => KS.Empty_Board));

   function Shift_Down (S : State) return Boolean is
     (KS.Modifiers (S.Physical) (Keys.Shift));
   function Ctrl_Down (S : State) return Boolean is
     (KS.Modifiers (S.Physical) (Keys.Ctrl));
   function Alt_Down (S : State) return Boolean is
     (KS.Modifiers (S.Physical) (Keys.Alt));
   function Super_Down (S : State) return Boolean is
     (KS.Modifiers (S.Physical) (Keys.Super));

   function Surface_Held_Count (S : State) return Natural is
     (KS.Held_Count (S.Surface_Held));
   function Physical_Held_Count (S : State) return Natural is
     (KS.Held_Count (S.Physical));

   --  Record a physical Set-1 transition (make/break code without bit 7,
   --  E0 extended flag, Released flag). Fake shifts leave State untouched
   --  and return Ignored = True, Decoded = Unknown.
   procedure Record_Physical
     (S        : in out State;
      Code     : Keys.Set1_Code;
      Extended : Boolean;
      Released : Boolean;
      Decoded  : out Keys.Key;
      Ignored  : out Boolean)
   with Post =>
     S.Surface_Owner = S'Old.Surface_Owner
     and then S.Surface_Held = S'Old.Surface_Held
     and then (if Is_Fake_Shift (Code, Extended) then
                 Ignored and then Decoded = Keys.Unknown
                 and then S.Physical = S'Old.Physical
               else
                 not Ignored and then Decoded = Keys.From_Set1 (Code, Extended)
                 and then (if Decoded = Keys.Unknown then
                             S.Physical = S'Old.Physical
                           else
                             KS.Held (S.Physical, Decoded) = not Released));

   --  Secure Attention classification (UI-045):
   --    Not_Attention   : ordinary key (not Ctrl+Alt+Del)
   --    Trigger_Trusted : hardware-origin Ctrl+Alt+Del press -> trusted action
   --    Swallow_Refused : non-hardware Ctrl+Alt+Del press -> consume & log refused
   --    Swallow_Release : Ctrl+Alt+Del release -> consume, never deliver to app
   type Attention_Action is
     (Not_Attention, Trigger_Trusted, Swallow_Refused, Swallow_Release);

   function Is_Attention_Chord (S : State; K : Keys.Key) return Boolean is
     (Ctrl_Down (S) and then Alt_Down (S)
      and then K in Keys.Delete | Keys.Keypad_Decimal);

   function Classify_Secure_Attention
     (S               : State;
      K               : Keys.Key;
      Released        : Boolean;
      Hardware_Origin : Boolean) return Attention_Action
   is
     (if not Is_Attention_Chord (S, K) then Not_Attention
      elsif Released then Swallow_Release
      elsif Hardware_Origin then Trigger_Trusted
      else Swallow_Refused)
   with Post =>
     (if Is_Attention_Chord (S, K) then
        Classify_Secure_Attention'Result /= Not_Attention)
     and then (if Classify_Secure_Attention'Result = Trigger_Trusted then
                 Hardware_Origin and then not Released);

   --  Record a key press or release that was delivered to Surface.
   procedure Record_Surface_Key
     (S        : in out State;
      Surface  : Surface_ID;
      K        : Keys.Key;
      Released : Boolean)
   with Post =>
     S.Physical = S'Old.Physical
     and then S.Surface_Owner = S'Old.Surface_Owner
     and then (if Surface /= NO_SURFACE and then Surface = S.Surface_Owner
                 and then K /= Keys.Unknown
               then KS.Held (S.Surface_Held, K) = not Released
               else S.Surface_Held = S'Old.Surface_Held);

   --  Atomic focus transition (Class C / Class D paths 1 & 3):
   --  Drains every key held by S'Old.Surface_Owner into Releases (1 .. Count)
   --  when Emit_To_Old is True and S'Old.Surface_Owner /= NO_SURFACE, clears
   --  Surface_Held, and installs New_Surface as Surface_Owner.
   procedure Switch_Focus
     (S           : in out State;
      New_Surface : Surface_ID;
      Emit_To_Old : Boolean;
      Old_Surface : out Surface_ID;
      Releases    : out Release_List;
      Count       : out Release_Count)
   with Post =>
     S.Physical = S'Old.Physical
     and then S.Surface_Owner = New_Surface
     and then (if New_Surface = S'Old.Surface_Owner then
                 Old_Surface = NO_SURFACE and then Count = 0
                 and then S.Surface_Held = S'Old.Surface_Held
               else
                 (for all K in Keys.Key => not KS.Held (S.Surface_Held, K))
                 and then (if Emit_To_Old and then S'Old.Surface_Owner /= NO_SURFACE then
                             Old_Surface = S'Old.Surface_Owner
                             and then (for all K in Keys.Known_Key =>
                                         (if KS.Held (S'Old.Surface_Held, K) then
                                            (for some I in 1 .. Count => Releases (I) = K)))
                           else
                             Old_Surface = NO_SURFACE and then Count = 0))
     and then (for all I in 1 .. Count =>
                 Releases (I) in Keys.Known_Key
                 and then KS.Held (S'Old.Surface_Held, Releases (I)))
     and then (for all I in 1 .. Count =>
                 (for all J in 1 .. Count =>
                    (if I /= J then Releases (I) /= Releases (J))));

   --  Drain every key currently held by S.Surface_Owner without changing
   --  Surface_Owner (Class D path 2: Desktop menu, overlay, or Secure_Attention).
   procedure Release_Surface_Keys
     (S        : in out State;
      Owner    : out Surface_ID;
      Releases : out Release_List;
      Count    : out Release_Count)
   with Post =>
     S.Physical = S'Old.Physical
     and then S.Surface_Owner = S'Old.Surface_Owner
     and then (for all K in Keys.Key => not KS.Held (S.Surface_Held, K))
     and then (if S'Old.Surface_Owner /= NO_SURFACE then
                 Owner = S'Old.Surface_Owner
                 and then (for all K in Keys.Known_Key =>
                             (if KS.Held (S'Old.Surface_Held, K) then
                                (for some I in 1 .. Count => Releases (I) = K)))
               else
                 Owner = NO_SURFACE and then Count = 0)
     and then (for all I in 1 .. Count =>
                 Releases (I) in Keys.Known_Key
                 and then KS.Held (S'Old.Surface_Held, Releases (I)))
     and then (for all I in 1 .. Count =>
                 (for all J in 1 .. Count =>
                    (if I /= J then Releases (I) /= Releases (J))));

   --  Input discontinuity or Desktop restart (Class D path 4):
   --  forgets all physical and surface-held keys.
   procedure Reset_All (S : in out State)
   with Post =>
     (for all K in Keys.Key => not KS.Held (S.Physical, K))
     and then (for all K in Keys.Key => not KS.Held (S.Surface_Held, K))
     and then S.Surface_Owner = S'Old.Surface_Owner;
end Desktop_Key_Policy;
