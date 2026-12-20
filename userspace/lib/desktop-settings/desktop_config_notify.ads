------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Lightweight IPC protocol labels and pure codecs shared between desktop.svc
--  and standalone settings.app:
--    - Notify_Config_Changed_Label (16#0852#): zero-data wake telling
--      desktop.svc to re-read persisted config.svc settings immediately.
--    - Get_Display_Layout_Label (16#0853#): read-only query of the compositor's
--      live display topology (active geometries, primary, mirror state, and
--      connected monitor EDID keys) for the Settings > Display arrangement stage.
--
--  Carries no write authority: config.svc remains the sole enforcer of Trust
--  Domain and manifest ACLs.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Display_Geometry;
with CuBit.Display_Layouts;
with CuBit.Display_Scenes;

package Desktop_Config_Notify with SPARK_Mode, Pure is
   package DG renames CuBit.Display_Geometry;
   package DL renames CuBit.Display_Layouts;
   package DS renames CuBit.Display_Scenes;

   --  Adjacent to CuBit.Desktop_Protocol.Get_Appearance (16#0850#) and
   --  Post_Notification (16#0851#).
   Notify_Config_Changed_Label : constant Interfaces.Unsigned_32 := 16#0852#;
   Get_Display_Layout_Label    : constant Interfaces.Unsigned_32 := 16#0853#;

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
end Desktop_Config_Notify;
