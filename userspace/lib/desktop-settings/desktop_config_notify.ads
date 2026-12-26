------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Lightweight IPC protocol labels and pure codecs shared between desktop.svc
--  and standalone settings.app:
--    - Notify_Config_Changed_Label (16#0890#): zero-data wake telling
--      desktop.svc to re-read persisted config.svc settings immediately.
--    - Get_Display_Layout_Label (16#0891#): read-only query of the compositor's
--      live display topology (active geometries, primary, mirror state, and
--      connected monitor EDID keys) for the Settings > Display arrangement stage.
--    - Get_Output_Modes_Label (16#0892#): per-output EDID/admitted mode list.
--    - Set_Output_Mode_Label (16#0893#): request mode change (10 s trial).
--    - Mode_Trial_Decision_Label (16#0894#): Keep / Revert active mode trial.
--
--  Carries no write authority: config.svc remains the sole enforcer of Trust
--  Domain and manifest ACLs.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Desktop_Protocol;
with CuBit.Display_Geometry;
with CuBit.Display_Layouts;
with CuBit.Display_Scenes;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;

package Desktop_Config_Notify with SPARK_Mode, Pure is
   use type Interfaces.Unsigned_32;
   package DG renames CuBit.Display_Geometry;
   package DL renames CuBit.Display_Layouts;
   package DS renames CuBit.Display_Scenes;
   package OD renames CuBit.Output_Discovery;
   package OM renames CuBit.Output_Modes;

   --  Dedicated 16#0890#..16#0894# range, disjoint from CuBit.Desktop_Protocol
   --  (16#0800#..16#0854#), Publication (16#0860#..16#0863#), Clipboard
   --  (16#0870#..16#0871#), and Display_Capture (16#0880#..16#0881#).
   Notify_Config_Changed_Label : constant Interfaces.Unsigned_32 := 16#0890#;
   Get_Display_Layout_Label    : constant Interfaces.Unsigned_32 := 16#0891#;
   Get_Output_Modes_Label      : constant Interfaces.Unsigned_32 := 16#0892#;
   Set_Output_Mode_Label       : constant Interfaces.Unsigned_32 := 16#0893#;
   Mode_Trial_Decision_Label   : constant Interfaces.Unsigned_32 := 16#0894#;

   pragma Compile_Time_Error
     (Notify_Config_Changed_Label
        <= CuBit.Desktop_Protocol.Operation'Enum_Rep
             (CuBit.Desktop_Protocol.Operation'Last),
      "Desktop_Config_Notify IPC labels collide with CuBit.Desktop_Protocol");

   type Wire_Words is array (0 .. 3) of Interfaces.Unsigned_64;

   --  Selector word (request.words(0)) for Get_Display_Layout_Label:
   --    0            -> Summary header (active/connected counts, primary, flags)
   --    1 .. 4       -> Active output geometry snapshot for index I
   --    16#101#..104 -> Connected monitor EDID key for index I
   Query_Summary_Selector : constant Interfaces.Unsigned_64 := 0;
   Query_Key_Base         : constant Interfaces.Unsigned_64 := 16#100#;

   type Display_Summary is record
      Active_Count    : DS.Scene_Output_Count := 0;
      Connected_Count : DS.Scene_Output_Count := 0;
      Primary_Index   : DS.Scene_Output_Count := 0;
      Primary_Display : DL.Named_Display_ID   := 1;
      Mirror_Active   : Boolean               := False;
      Has_Secondary   : Boolean               := False;
      Auto_Scale      : Boolean               := True;
   end record;

   type Output_Geometry_Snapshot is record
      Display    : DL.Named_Display_ID := 1;
      Geometry   : DG.Output           := (Width => 1, Height => 1, others => <>);
      Is_Primary : Boolean             := False;
   end record;

   function Encode_Summary (Info : Display_Summary) return Wire_Words;
   procedure Decode_Summary
     (Words : Wire_Words;
      Info  : out Display_Summary;
      Valid : out Boolean);

   function Encode_Output_Geometry (Item : Output_Geometry_Snapshot) return Wire_Words;
   procedure Decode_Output_Geometry
     (Words : Wire_Words;
      Item  : out Output_Geometry_Snapshot;
      Valid : out Boolean);

   function Encode_Monitor_Key (Key : DS.Monitor_Key) return Wire_Words;
   procedure Decode_Monitor_Key
     (Words : Wire_Words;
      Key   : out DS.Monitor_Key;
      Valid : out Boolean);

   ---------------------------------------------------------------------------
   --  Per-output hardware modes (CuBit.Output_Modes) and 10s trial revert
   --  control (DISP-005 / DISP-016).
   ---------------------------------------------------------------------------
   type Output_Slot is (Primary_Output, Secondary_Output);
   for Output_Slot use (Primary_Output => 0, Secondary_Output => 1);

   type Mode_Trial_Status is
     (Trial_Idle,
      Trial_Switching,
      Trial_Asking,
      Trial_Kept,
      Trial_Refused,
      Trial_Reverted,
      Trial_Timed_Out,
      Trial_Session_Only);
   for Mode_Trial_Status use
     (Trial_Idle         => 0,
      Trial_Switching    => 1,
      Trial_Asking       => 2,
      Trial_Kept         => 3,
      Trial_Refused      => 4,
      Trial_Reverted     => 5,
      Trial_Timed_Out    => 6,
      Trial_Session_Only => 7);

   type Mode_Trial_Action is (Keep_Mode, Revert_Mode);
   for Mode_Trial_Action use (Keep_Mode => 0, Revert_Mode => 1);

   subtype Trial_Countdown is Natural range 0 .. 15;

   --  Query words for Get_Output_Modes_Label:
   --    words(0) = Output_Slot'Enum_Rep (Target)
   --    words(1) = 0 for Output_Modes_Summary, or 1 .. Mode_Count for Listing I.
   Query_Modes_Summary : constant Interfaces.Unsigned_64 := 0;

   type Output_Modes_Summary is record
      Mode_Count    : OM.Mode_Count     := 0;
      Current_Row   : OM.Mode_Count     := 0;
      Saved_Row     : OM.Mode_Count     := 0;
      Saved_Auto    : Boolean           := True;
      Identified    : Boolean           := False;
      Modeset_Auto  : Boolean           := False;
      Trial_Status  : Mode_Trial_Status := Trial_Idle;
      Trial_Seconds : Trial_Countdown   := 0;
   end record;

   function Encode_Modes_Summary (Info : Output_Modes_Summary) return Wire_Words;
   procedure Decode_Modes_Summary
     (Words : Wire_Words;
      Info  : out Output_Modes_Summary;
      Valid : out Boolean);

   type Output_Mode_Command is record
      Target  : Output_Slot     := Primary_Output;
      Auto    : Boolean         := True;
      Request : OM.Mode_Request := (OM.Best_Rate, (1, 1));
   end record;

   function Encode_Mode_Command (Cmd : Output_Mode_Command) return Wire_Words;
   procedure Decode_Mode_Command
     (Words : Wire_Words;
      Cmd   : out Output_Mode_Command;
      Valid : out Boolean);
end Desktop_Config_Notify;
