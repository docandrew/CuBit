------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK Display Scenes and KVM-safe window home-recall state.
--
--  A Display Scene is keyed by the sorted set of connected monitor EDID
--  identities (canonical VVV-PPPP-SSSSSSSS keys matching
--  Desktop_Display_Mode_Settings.Member_For). Each scene records:
--    - Topology: Extend (independent multi-monitor desktop) or Mirror
--      (hardware-mirrored single logical desktop),
--    - Per-monitor logical arrangement (X, Y), primary flag, and UI scale.
--
--  Window_Home tracks windows temporarily displaced when a monitor disappears
--  (cable unplug, KVM switch, or switching Extend -> Mirror):
--    - The original home monitor and monitor-local coordinates are preserved
--      across temporary fallback and never overwritten by secondary fallbacks.
--    - Any explicit user move/resize/drag clears the displaced flag so the
--      user's new placement wins.
--    - When the home monitor returns, untouched displaced windows restore to
--      their exact home display and local position.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Display_Layouts;
with CuBit.Output_Modes;

package CuBit.Display_Scenes with SPARK_Mode, Pure is
   package DL renames CuBit.Display_Layouts;
   package OM renames CuBit.Output_Modes;

   Monitor_Key_Length : constant := 17;  --  VVV-PPPP-SSSSSSSS
   subtype Monitor_Key_Index is Positive range 1 .. Monitor_Key_Length;
   subtype Monitor_Key is String (Monitor_Key_Index);

   Unknown_Monitor : constant Monitor_Key := "???-0000-00000000";

   --  Canonical VVV-PPPP-SSSSSSSS identity matching Desktop_Display_Mode_Settings.
   function Make_Monitor_Key (Monitor : OM.Monitor_Identity) return Monitor_Key;

   --  Fallback key for an output without EDID (e.g. virtual or fallback slot).
   function Slot_Monitor_Key (Slot : Natural) return Monitor_Key
     with Pre => Slot <= 9;

   Max_Scene_Outputs : constant := 4;
   subtype Scene_Output_Count is Natural range 0 .. Max_Scene_Outputs;
   subtype Scene_Output_Index is Positive range 1 .. Max_Scene_Outputs;
   type Monitor_Key_Array is array (Scene_Output_Index) of Monitor_Key;

   --  Sorted '+'-joined monitor keys (4 * 17 + 3 = 71 chars max).
   Max_Scene_Key_Length : constant := Max_Scene_Outputs * Monitor_Key_Length + (Max_Scene_Outputs - 1);
   subtype Scene_Key_Length is Natural range 0 .. Max_Scene_Key_Length;
   type Scene_Key is record
      Data : String (1 .. Max_Scene_Key_Length) := [others => ' '];
      Len  : Scene_Key_Length := 0;
   end record;

   function Empty_Scene_Key return Scene_Key is ((Data => [others => ' '], Len => 0));

   function Key_Text (Item : Scene_Key) return String is
     (Item.Data (1 .. Item.Len));

   function Same_Key (Left, Right : Scene_Key) return Boolean is
     (Left.Len = Right.Len and then
      (for all I in 1 .. Left.Len => Left.Data (I) = Right.Data (I)));

   --  Deterministically sorts Keys (1 .. Count) and joins them with '+'.
   function Make_Scene_Key
     (Keys  : Monitor_Key_Array;
      Count : Scene_Output_Count) return Scene_Key
     with Post =>
       (if Count = 0 then Make_Scene_Key'Result.Len = 0
        else Make_Scene_Key'Result.Len =
               Count * Monitor_Key_Length + (Count - 1));

   type Topology_Kind is (Extend, Mirror);

   subtype Coord_Value is Integer range -32_768 .. 32_767;
   subtype Scale_Num_Value is Positive range 1 .. 8;
   subtype Scale_Den_Value is Positive range 1 .. 4;

   type Output_Placement is record
      Key       : Monitor_Key     := Unknown_Monitor;
      X         : Coord_Value     := 0;
      Y         : Coord_Value     := 0;
      Primary   : Boolean         := False;
      Scale_Num : Scale_Num_Value := 1;
      Scale_Den : Scale_Den_Value := 1;
   end record;

   type Placement_Array is array (Scene_Output_Index) of Output_Placement;

   subtype Timestamp_Year   is Natural range 0 .. 9_999;
   subtype Timestamp_Month  is Positive range 1 .. 12;
   subtype Timestamp_Day    is Positive range 1 .. 31;
   subtype Timestamp_Hour   is Natural range 0 .. 23;
   subtype Timestamp_Minute is Natural range 0 .. 59;

   type Scene_Timestamp is record
      Valid  : Boolean          := False;
      Year   : Timestamp_Year   := 0;
      Month  : Timestamp_Month  := 1;
      Day    : Timestamp_Day    := 1;
      Hour   : Timestamp_Hour   := 0;
      Minute : Timestamp_Minute := 0;
   end record;

   No_Timestamp : constant Scene_Timestamp := (others => <>);

   --  Human-readable "YYYY-MM-DD HH:MM" (16 chars) when Valid, or "" otherwise.
   function Format_Timestamp (Item : Scene_Timestamp) return String
     with Post =>
       (if Item.Valid then Format_Timestamp'Result'Length = 16
        else Format_Timestamp'Result'Length = 0);

   type Scene is record
      Topology : Topology_Kind      := Extend;
      Count    : Scene_Output_Count := 0;
      Outputs  : Placement_Array    := [others => <>];
      Saved_At : Scene_Timestamp    := No_Timestamp;
   end record;

   function Find_Output
     (Item : Scene;
      Key  : Monitor_Key) return Scene_Output_Count
     with Post =>
       (if Find_Output'Result /= 0 then
          Find_Output'Result <= Item.Count and then
          Item.Outputs (Find_Output'Result).Key = Key);

   --  Canonical ASCII config.svc codec for `desktop.display.scene.<scene_key>`:
   --    "v1 extend 2 VVV-PPPP-SSSSSSSS,0,0,1,1/1;VVV-PPPP-SSSSSSSS,1920,0,0,1/1"
   Max_Encoded_Length : constant := 256;
   subtype Encoded_Buffer is String (1 .. Max_Encoded_Length);

   procedure Encode
     (Item   : Scene;
      Buffer : out Encoded_Buffer;
      Last   : out Natural)
     with Post => Last <= Max_Encoded_Length;

   procedure Decode
     (Source : String;
      Item   : out Scene;
      Valid  : out Boolean);

   ---------------------------------------------------------------------------
   --  Bounded in-memory Display Scene store (LRU-style eviction, zero heap).
   ---------------------------------------------------------------------------
   Max_Stored_Scenes : constant := 16;
   subtype Store_Count is Natural range 0 .. Max_Stored_Scenes;
   subtype Store_Index is Positive range 1 .. Max_Stored_Scenes;

   type Store_Slot is record
      Used  : Boolean   := False;
      Key   : Scene_Key := (Data => [others => ' '], Len => 0);
      Value : Scene;
   end record;

   type Store_Array is array (Store_Index) of Store_Slot;

   type Scene_Store is record
      Count : Store_Count := 0;
      Slots : Store_Array := [others => <>];
   end record;

   procedure Save
     (Table : in out Scene_Store;
      Key   : Scene_Key;
      Value : Scene)
     with Pre => Key.Len > 0,
          Post => Table.Count in 1 .. Max_Stored_Scenes;

   procedure Lookup
     (Table : Scene_Store;
      Key   : Scene_Key;
      Value : out Scene;
      Found : out Boolean);

   procedure Delete
     (Table : in out Scene_Store;
      Key   : Scene_Key);

   ---------------------------------------------------------------------------
   --  KVM-safe window home recall state (one per top-level window).
   ---------------------------------------------------------------------------
   type Window_Home is record
      Displaced     : Boolean            := False;
      Home_Key      : Monitor_Key        := Unknown_Monitor;
      Home_Screen   : DL.Viewport_Index  := 1;
      Local_X       : Coord_Value        := 0;
      Local_Y       : Coord_Value        := 0;
      Was_Maximized : Boolean            := False;
   end record;

   --  Record original home when a window's display disappears. If the window
   --  was already displaced by an earlier disconnect, its original home is
   --  preserved untouched.
   procedure Note_Displaced
     (State     : in out Window_Home;
      Display   : Monitor_Key;
      Screen    : DL.Viewport_Index;
      Local_X   : Coord_Value;
      Local_Y   : Coord_Value;
      Maximized : Boolean)
     with Post =>
       State.Displaced and then
       (if State'Old.Displaced then State = State'Old
        else State.Home_Key = Display and then
             State.Home_Screen = Screen and then
             State.Local_X = Local_X and then
             State.Local_Y = Local_Y and then
             State.Was_Maximized = Maximized);

   --  Clear remembered home when the user explicitly moves/drags the window.
   procedure Note_User_Moved (State : in out Window_Home)
     with Post => not State.Displaced;

   --  True when a displaced window belongs on a returning display.
   function Should_Restore
     (State            : Window_Home;
      Returning_Key    : Monitor_Key;
      Returning_Screen : DL.Viewport_Index) return Boolean
   is
     (State.Displaced and then
      ((State.Home_Key /= Unknown_Monitor and then State.Home_Key = Returning_Key)
       or else (State.Home_Key = Unknown_Monitor and then State.Home_Screen = Returning_Screen)));

   procedure Mark_Restored (State : in out Window_Home)
     with Post => not State.Displaced;

   ---------------------------------------------------------------------------
   --  Declarative display state reconciliation (Desired vs. Observed -> Drift).
   --
   --  Both desktop.svc (scene topology / layout / mode reload) and display.svc
   --  (secondary output lifecycle) keep a desired state, a modified flag, and
   --  an observed snapshot. These pure functions return the single next atomic
   --  action to converge observed state toward desired state, or wait/no-op.
   ---------------------------------------------------------------------------
   type Desired_State is record
      Has_Scene : Boolean       := False;
      Key       : Scene_Key     := (Data => [others => ' '], Len => 0);
      Topology  : Topology_Kind := Extend;
      Modified  : Boolean       := False;
   end record;

   type Observed_State is record
      Key                   : Scene_Key := (Data => [others => ' '], Len => 0);
      Busy                  : Boolean   := False;
      Secondary_Connected   : Boolean   := False;
      Secondary_Active      : Boolean   := False;
      Secondary_Mirrored    : Boolean   := False;
      Secondary_Powered_Off : Boolean   := False;
      Compositor_Has_Two    : Boolean   := False;
      Mode_Change_Pending   : Boolean   := False;
   end record;

   type Reconcile_Action is
     (Converged,
      Wait_Until_Ready,
      Load_Scene,
      Switch_To_Mirror,
      Switch_To_Extend,
      Reload_Outputs);

   function Reconcile
     (Desired  : Desired_State;
      Observed : Observed_State) return Reconcile_Action
     with Post =>
       (if Observed.Busy then Reconcile'Result = Wait_Until_Ready
        elsif Observed.Key.Len > 0
          and then (not Desired.Has_Scene or else not Same_Key (Desired.Key, Observed.Key))
        then Reconcile'Result = Load_Scene
        elsif Observed.Secondary_Connected
          and then Desired.Has_Scene
          and then Desired.Topology = Mirror
          and then Observed.Secondary_Active
        then Reconcile'Result = Switch_To_Mirror
        elsif Observed.Secondary_Connected
          and then Desired.Has_Scene
          and then Desired.Topology = Extend
          and then not Observed.Secondary_Active
          and then not Observed.Secondary_Powered_Off
        then Reconcile'Result = Switch_To_Extend
        elsif Observed.Secondary_Active /= Observed.Compositor_Has_Two
          or else Observed.Mode_Change_Pending
        then Reconcile'Result = Reload_Outputs
        else Reconcile'Result = Converged);

   type Secondary_Desired is record
      Lit    : Boolean := False;
      Width  : Natural := 0;
      Height : Natural := 0;
   end record;

   type Secondary_Observed is record
      Ready   : Boolean := False;
      Faulted : Boolean := False;
      Width   : Natural := 0;
      Height  : Natural := 0;
   end record;

   type Secondary_Action is (No_Change, Teardown, Bring_Up, Rebuild);

   function Reconcile_Secondary
     (Desired  : Secondary_Desired;
      Observed : Secondary_Observed) return Secondary_Action
   is
     (if not Desired.Lit then
        (if Observed.Ready or else Observed.Faulted then Teardown else No_Change)
      elsif not Observed.Ready then
        (if Observed.Faulted then Rebuild else Bring_Up)
      elsif Observed.Faulted
        or else Observed.Width /= Desired.Width
        or else Observed.Height /= Desired.Height
      then Rebuild
      else No_Change);
end CuBit.Display_Scenes;
