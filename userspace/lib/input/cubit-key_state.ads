------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Held-key state and per-frame snapshots over CuBit.Keys (UI-049): one
--  physical-key tracker for games, emulators, VMs, and compositor input.
--
--  @description
--  Board tracks which physical keys (CuBit.Keys.Key) are currently held and
--  when each went down and up. Auto-repeat presses are ignored while a key is
--  already held (a repeat for a key whose initial press was lost still holds
--  it). Release_All clears every held key when input may have been lost (input
--  resynchronization or focus loss), so no key sticks.
--
--  Modifiers collapses the distinct Left/Right physical modifier keys held in
--  a Board or Snapshot into CuBit.Keys.Modifier_Set: releasing Left_Shift
--  while Right_Shift stays held keeps Shift active.
--
--  Take_Snapshot gives a frame its view: what is down now, and what went down
--  or up since the last snapshot, so a tap shorter than one frame still counts
--  once.
--
--  Pure SPARK (level 2, tests/ui-keys): depends only on Interfaces and
--  CuBit.Keys; zero allocation.
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Keys;

package CuBit.Key_State with SPARK_Mode, Pure is
   package Keys renames CuBit.Keys;
   use type Keys.Key;

   --  Microseconds on the caller's monotonic clock.
   type Timestamp is new Interfaces.Unsigned_64;

   KEY_COUNT : constant := Keys.Key'Pos (Keys.Key'Last) + 1;
   subtype Held_Key_Count is Natural range 0 .. KEY_COUNT;

   type Key_Set is array (Keys.Key) of Boolean;
   No_Keys : constant Key_Set := [others => False];
   type Key_Times is array (Keys.Key) of Timestamp;

   type Board is private;
   function Empty_Board return Board
     with Post => (for all K in Keys.Key => not Held (Empty_Board'Result, K));

   function Held (B : Board; K : Keys.Key) return Boolean;
   --  How many physical keys are held now (rollover in use).
   function Held_Count (B : Board) return Held_Key_Count
     with Post => (Held_Count'Result = 0) = (for all K in Keys.Key => not Held (B, K));

   --  Logical modifier state derived from distinct Left/Right physical keys.
   function Modifiers (B : Board) return Keys.Modifier_Set is
     ([Keys.Shift => Held (B, Keys.Left_Shift) or else Held (B, Keys.Right_Shift),
       Keys.Ctrl  => Held (B, Keys.Left_Control) or else Held (B, Keys.Right_Control),
       Keys.Alt   => Held (B, Keys.Left_Alt) or else Held (B, Keys.Right_Alt),
       Keys.Super => Held (B, Keys.Left_Super) or else Held (B, Keys.Right_Super)]);

   --  Record a key press (Repeat: auto-repeat from Desktop, ignored if already
   --  held) or release. Unknown is ignored.
   procedure Press (B : in out Board; K : Keys.Key; Repeat : Boolean; At_Time : Timestamp)
     with Post =>
       (if K = Keys.Unknown then B = B'Old
        else Held (B, K)
             and then (for all J in Keys.Key =>
                         (if J /= K then Held (B, J) = Held (B'Old, J))));

   procedure Release (B : in out Board; K : Keys.Key; At_Time : Timestamp)
     with Post =>
       not Held (B, K)
       and then (for all J in Keys.Key =>
                   (if J /= K then Held (B, J) = Held (B'Old, J)));

   --  Release every held key at At_Time (input lost or focus gone).
   procedure Release_All (B : in out Board; At_Time : Timestamp)
     with Post => (for all K in Keys.Key => not Held (B, K));

   type Snapshot is record
      Down     : Key_Set := No_Keys;          --  held at the snapshot
      Pressed  : Key_Set := No_Keys;          --  went down since the last snapshot
      Released : Key_Set := No_Keys;          --  went up since the last snapshot
      Down_At  : Key_Times := [others => 0];  --  last press of each key
      Up_At    : Key_Times := [others => 0];  --  last release of each key
   end record;

   --  Take the frame's view and clear the since-last-snapshot edge sets.
   procedure Take_Snapshot (B : in out Board; Into : out Snapshot)
     with Post =>
       (for all K in Keys.Key =>
          Into.Down (K) = Held (B, K) and then Held (B, K) = Held (B'Old, K));

   function Is_Down (S : Snapshot; K : Keys.Key) return Boolean is (S.Down (K));
   --  Down now, or tapped (down and up) since the last snapshot.
   function Active (S : Snapshot; K : Keys.Key) return Boolean is
     (S.Down (K) or else S.Pressed (K));
   function Was_Pressed (S : Snapshot; K : Keys.Key) return Boolean is (S.Pressed (K));
   function Was_Released (S : Snapshot; K : Keys.Key) return Boolean is (S.Released (K));

   function Modifiers (S : Snapshot) return Keys.Modifier_Set is
     ([Keys.Shift => S.Down (Keys.Left_Shift) or else S.Down (Keys.Right_Shift),
       Keys.Ctrl  => S.Down (Keys.Left_Control) or else S.Down (Keys.Right_Control),
       Keys.Alt   => S.Down (Keys.Left_Alt) or else S.Down (Keys.Right_Alt),
       Keys.Super => S.Down (Keys.Left_Super) or else S.Down (Keys.Right_Super)]);

private
   type Board is record
      Down, Pressed, Released : Key_Set := No_Keys;
      Down_At, Up_At          : Key_Times := [others => 0];
   end record;

   function Empty_Board return Board is ((others => <>));
   function Held (B : Board; K : Keys.Key) return Boolean is (B.Down (K));
end CuBit.Key_State;
