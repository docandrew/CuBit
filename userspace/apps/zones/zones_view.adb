------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view implementation for zones.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Keycaps;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Zones_View is
   use ASCII;
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package I       renames CuBit.UI.Icons;
   package KC      renames CuBit.UI.Keycaps;
   package MD      renames CuBit.UI.Message_Dialogs;
   package Metrics renames CuBit.UI_Metrics;
   package SL      renames CuBit.UI.Status_Lines;

   use type Codec.Decode_Status, DCA.Wire_Principal_Kind;

   --  Aliased menu bar & segmented control captions.
   M_ZONES_LBL    : aliased constant String := "Zones";
   M_VIEW_LBL     : aliased constant String := "View";
   M_MAP_LBL      : aliased constant String := "Map";
   MI_NEW_LBL     : aliased constant String := "New Zone...";
   MI_PAUSE_LBL   : aliased constant String := "Pause Zone";
   MI_RESUME_LBL  : aliased constant String := "Resume Zone";
   MI_REMOVE_LBL  : aliased constant String := "Remove Zone...";
   MI_COPY_LBL    : aliased constant String := "Copy Declarative Config";
   MI_REFRESH_LBL : aliased constant String := "Refresh Zones";
   MI_CLOSE_LBL   : aliased constant String := "Close";
   MI_MAP_LBL     : aliased constant String := "Zone Map";
   MI_LIST_LBL    : aliased constant String := "Zones List";
   MI_CONFIG_LBL  : aliased constant String := "Declarative Config";
   MI_VENN_LBL    : aliased constant String := "Show Boundaries";
   MI_AUDIT_LBL   : aliased constant String := "Live Audit Log";
   MI_DETAILS_LBL : aliased constant String := "Technical Details...";
   MI_ZIN_LBL     : aliased constant String := "Zoom In";
   MI_ZOUT_LBL    : aliased constant String := "Zoom Out";
   MI_FIT_LBL     : aliased constant String := "Fit to Window";
   MI_TIDY_LBL    : aliased constant String := "Tidy Layout";
   SEG_MAP_LBL    : aliased constant String := "Map";
   SEG_LIST_LBL   : aliased constant String := "List";
   SEG_CFG_LBL    : aliased constant String := "Config";

   Slot_Action_Base : constant Natural := 1;
   Slot_Detail_Base : constant Natural := 20;

   function Action_Slot (K : Action_Icon_Kind) return Natural is
     (Slot_Action_Base + Action_Icon_Kind'Pos (K));

   function Detail_Slot (K : Zone_Icon_Kind) return Natural is
     (Slot_Detail_Base + Zone_Icon_Kind'Pos (K));

   type View_Access is access all View_State;
   Current_View_Ptr : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View_Ptr = null then
         return null;
      end if;
      if Slot >= Slot_Action_Base
        and then Slot < Slot_Action_Base + Action_Icon_Kind'Pos (Action_Icon_Kind'Last) + 1
      then
         declare
            K : constant Action_Icon_Kind := Action_Icon_Kind'Val (Slot - Slot_Action_Base);
         begin
            return Current_View_Ptr.Action_Icons (K)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Detail_Base
        and then Slot < Slot_Detail_Base + Zone_Icon_Kind'Pos (Zone_Icon_Kind'Last) + 1
      then
         declare
            K : constant Zone_Icon_Kind := Zone_Icon_Kind'Val (Slot - Slot_Detail_Base);
         begin
            return Current_View_Ptr.Detail_Icons (K)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   procedure Initialize (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_Action (Slot : Action_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Action_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Action_Icons (Slot));
            end if;
         end if;
      end Load_Action;

      procedure Load_Zone_Set (Slot : Zone_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Small_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Small_Icons (Slot));
            end if;
            I.Load_From_Pack_Name
              (V.Map_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Map_Icons (Slot));
            end if;
            I.Load_From_Pack_Name
              (V.Detail_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Detail_Icons (Slot));
            end if;
         end if;
      end Load_Zone_Set;
   begin
      if V.Initialized then
         return;
      end if;
      V.Initialized := True;
      Tips.Clear (V.Tip_Table);
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_Action (AI_New_Zone, "zones");
      Load_Action (AI_Refresh,  "sync");
      Load_Action (AI_Audit,    "log-stream");
      Load_Action (AI_Details,  "policy");
      Load_Action (AI_Copy,     "clipboard");
      Load_Action (AI_Pause,    "stalled");
      Load_Action (AI_Resume,   "ready");
      Load_Action (AI_Remove,   "stop");

      Load_Zone_Set (ZI_System,   "system");
      Load_Zone_Set (ZI_Paused,   "stalled");
      Load_Zone_Set (ZI_Offline,  "lock");
      Load_Zone_Set (ZI_Shielded, "secure");
      Load_Zone_Set (ZI_Key,      "key");
      Load_Zone_Set (ZI_Web,      "web");
   end Initialize;

   function Zone_Label_Of (V : View_State; Idx : M.Zone_Index) return String is
   begin
      if V.Zones (Idx).Label_Len > 0 then
         return V.Zones (Idx).Label (1 .. V.Zones (Idx).Label_Len);
      end if;
      return "Zone #" & M.Format_Natural (Natural (V.Zones (Idx).Domain_Word and 16#FFFF#));
   end Zone_Label_Of;

   function Zone_Icon_Of (Z : M.Zone_Record) return Zone_Icon_Kind is
     (if M.Is_System_Zone (Z) then ZI_System
      elsif M.Is_Frozen (Z) then ZI_Paused
      elsif not M.Allows_Net (Z) then ZI_Offline
      elsif M.Is_Shielded (Z) then ZI_Shielded
      elsif Z.Auth_Level > 0 then ZI_Key
      else ZI_Web);

   function Node_Icon_For_Zone (Z : M.Zone_Record) return NG.Node_Icon is
     (if M.Is_System_Zone (Z) then NG.Icon_Process
      elsif M.Is_Frozen (Z) then NG.Icon_Frozen
      elsif not M.Allows_Net (Z) then NG.Icon_Lock
      elsif M.Is_Shielded (Z) then NG.Icon_Shield
      elsif Z.Auth_Level > 0 then NG.Icon_Key
      else NG.Icon_Globe);

   function Zone_Slug (Lbl : String) return String is
      Buf : String (1 .. 24) := [others => ' '];
      Len : Natural := 0;
   begin
      for Ch of Lbl loop
         exit when Len >= Buf'Length;
         if Ch in 'a' .. 'z' | '0' .. '9' then
            Len := Len + 1;
            Buf (Len) := Ch;
         elsif Ch in 'A' .. 'Z' then
            Len := Len + 1;
            Buf (Len) := Character'Val (Character'Pos (Ch) + 32);
         elsif Ch in ' ' | '-' | '_' and then Len > 0 and then Buf (Len) /= '-' then
            Len := Len + 1;
            Buf (Len) := '-';
         end if;
      end loop;
      if Len = 0 then
         return "zone";
      end if;
      return Buf (1 .. Len);
   end Zone_Slug;

   function Role_Bit_Count (Mask : Unsigned_32) return Natural is
      N : Natural := 0;
      Val : Unsigned_32 := Mask;
   begin
      for Bit in 0 .. 31 loop
         if (Val and 1) /= 0 then
            N := N + 1;
         end if;
         Val := Shift_Right (Val, 1);
      end loop;
      return N;
   end Role_Bit_Count;

   function CCL_Principal_Enum (Code : Unsigned_8) return String is
     (case Code is
         when 1 => "Zone_Principal.Machine_Owner",
         when 2 => "Zone_Principal.Admin_User",
         when 3 => "Zone_Principal.Standard_User",
         when 4 => "Zone_Principal.Autonomous_Agent",
         when 5 => "Zone_Principal.Ephemeral_Guest",
         when others => "Zone_Principal.Standard_User");

   function CCL_Auth_Enum (Code : Unsigned_8) return String is
     (case Code is
         when 1 => "Zone_Auth.Password",
         when 2 => "Zone_Auth.Hardware_Key",
         when 3 => "Zone_Auth.Federated_MFA",
         when others => "Zone_Auth.None");

   function CCL_Network_Expr (Z : M.Zone_Record) return String is
      NL : constant String := [1 => LF];
   begin
      if not M.Allows_Net (Z) then
         return "(Zone_Net" & NL & "      profile => None, lan => false)";
      elsif not M.Allows_LAN (Z) then
         return "(Zone_Net" & NL & "      profile => Public_Web, lan => false)";
      else
         return "(Zone_Net" & NL & "      profile => Standard, lan => true)";
      end if;
   end CCL_Network_Expr;

   function Escape_CCL_String (S : String) return String is
      Out_Buf : String (1 .. S'Length * 2) := [others => ' '];
      N       : Natural := 0;
   begin
      for Ch of S loop
         if Ch = '"' or else Ch = '\' then
            N := N + 1;
            Out_Buf (N) := '\';
         end if;
         if Ch in ' ' .. '~' then
            N := N + 1;
            Out_Buf (N) := Ch;
         end if;
      end loop;
      return Out_Buf (1 .. N);
   end Escape_CCL_String;

   function Format_Zone_CCL (V : View_State; Idx : M.Zone_Index) return String is
      Z       : M.Zone_Record renames V.Zones (Idx);
      Lbl     : constant String := Zone_Label_Of (V, Idx);
      Esc_Lbl : constant String := Escape_CCL_String (Lbl);
      Slug    : constant String := Zone_Slug (Lbl);
      R       : constant Natural := Natural (Shift_Right (Z.Accent_RGB, 16) and 16#FF#);
      G       : constant Natural := Natural (Shift_Right (Z.Accent_RGB, 8) and 16#FF#);
      B_Col   : constant Natural := Natural (Z.Accent_RGB and 16#FF#);
      Root    : constant String :=
        Escape_CCL_String
          ((if Z.Storage_Root_Len > 0
            then Z.Storage_Root (1 .. Z.Storage_Root_Len)
            else "@system/zones/" & Slug));
      NL      : constant String := [1 => LF];
   begin
      return
        "(setting ""trust.zone." & Slug & """" & NL &
        "  (Trust_Zone" & NL &
        "    label      => """ & Esc_Lbl & """" & NL &
        "    principal  => " & CCL_Principal_Enum (Z.Principal_Kind) & NL &
        "    rank       => " & M.Format_Natural (Natural (Z.Rank)) & NL &
        "    subdomains => " & M.Format_Natural (Natural (Z.Subdomain_Budget)) & NL &
        "    shielded   => " & (if M.Is_Shielded (Z) then "true" else "false") & NL &
        "    color      => (RGB " & M.Format_Natural (R) & " " &
                            M.Format_Natural (G) & " " & M.Format_Natural (B_Col) & ")" & NL &
        "    network    => " & CCL_Network_Expr (Z) & NL &
        "    storage    => (Zone_Storage" & NL &
        "      root      => """ & Root & """" & NL &
        "      ephemeral => " & (if M.Is_Ephemeral (Z) then "true" else "false") & ")" & NL &
        "    unlock     => (Zone_Unlock" & NL &
        "      auth => " & CCL_Auth_Enum (Z.Auth_Level) & ")))";
   end Format_Zone_CCL;

   procedure Set_Notice (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Notice'Length);
   begin
      V.Notice_Len := N;
      if N > 0 then
         V.Notice (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   procedure Fit_Canvas_To_World (V : in out View_State; Bounds : CuBit.UI.Rect) is
      Min_X : Integer := Integer'Last;
      Min_Y : Integer := Integer'Last;
      Max_X : Integer := Integer'First;
      Max_Y : Integer := Integer'First;
      Any   : Boolean := False;

      procedure Expand (X0, Y0, X1, Y1 : Integer) is
      begin
         if not Any then
            Min_X := X0; Min_Y := Y0; Max_X := X1; Max_Y := Y1; Any := True;
         else
            if X0 < Min_X then Min_X := X0; end if;
            if Y0 < Min_Y then Min_Y := Y0; end if;
            if X1 > Max_X then Max_X := X1; end if;
            if Y1 > Max_Y then Max_Y := Y1; end if;
         end if;
      end Expand;
   begin
      for I in 1 .. V.Zone_Count loop
         if V.Node_Pos (I).Placed then
            Expand (Integer (V.Node_Pos (I).X), Integer (V.Node_Pos (I).Y),
                    Integer (V.Node_Pos (I).X) + Integer (V.Node_Pos (I).W),
                    Integer (V.Node_Pos (I).Y) + Integer (V.Node_Pos (I).H));
         end if;
      end loop;
      if V.Show_Venn then
         for K in M.Boundary_Kind loop
            if V.Venn_Bounds (K).Active then
               Expand (Integer (V.Venn_Bounds (K).Min_X), Integer (V.Venn_Bounds (K).Min_Y) - 20,
                       Integer (V.Venn_Bounds (K).Max_X), Integer (V.Venn_Bounds (K).Max_Y));
            end if;
         end loop;
      end if;
      if Any and then Bounds.w > 40 and then Bounds.h > 40 then
         NG.Fit_Bounds (V.Graph_View, Bounds, Min_X, Min_Y, Max_X, Max_Y, Padding => 24);
      end if;
   end Fit_Canvas_To_World;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Def     : Menus.Model;
      Sel_OK  : constant Boolean := Selected_Zone_Valid (V);
      Can_Mut : constant Boolean :=
        V.Has_Control and then Sel_OK and then not M.Is_System_Zone (V.Zones (V.Selected_Idx));
      Frozen  : constant Boolean := Sel_OK and then M.Is_Frozen (V.Zones (V.Selected_Idx));
      In_Map  : constant Boolean := V.Current_View = Floorplan_View;
      N       : Natural := 0;

      procedure Add
        (Parent : Positive; Caption : Menus.Text; Cmd : Natural;
         Mnem   : Character; Hint : Keys.Chord := Keys.No_Chord; Shade : KC.Tone := KC.Neutral;
         En     : Boolean := True; Chk : Boolean := False)
      is
      begin
         N := N + 1;
         Def.Items (N) :=
           (Parent => Parent, Caption => Caption, Hint => Hint, Shade => Shade,
            Mnemonic => Mnem, Command => Cmd, Enabled => En, Checked => Chk, others => <>);
      end Add;

      procedure Sep (Parent : Positive) is
      begin
         N := N + 1;
         Def.Items (N) := (Parent => Parent, Separator => True, others => <>);
      end Sep;
   begin
      Def.Menu_Count := 3;
      Def.Menus (1) := (Caption => M_ZONES_LBL'Unrestricted_Access, Mnemonic => 'Z');
      Def.Menus (2) := (Caption => M_VIEW_LBL'Unrestricted_Access,  Mnemonic => 'V');
      Def.Menus (3) := (Caption => M_MAP_LBL'Unrestricted_Access,   Mnemonic => 'M');

      Add (1, MI_NEW_LBL'Unrestricted_Access, CMD_NEW_ROOM, 'N', Keys."+" (Keys.N), KC.Accent, En => V.Has_Control);
      Sep (1);
      Add (1, (if Frozen then MI_RESUME_LBL'Unrestricted_Access else MI_PAUSE_LBL'Unrestricted_Access),
           CMD_PAUSE_RESUME, 'P', Keys."+" (Keys.P), En => Can_Mut);
      Add (1, MI_REMOVE_LBL'Unrestricted_Access, CMD_REMOVE_ROOM, 'R', Keys."+" (Keys.Delete), KC.Danger, En => Can_Mut);
      Sep (1);
      Add (1, MI_COPY_LBL'Unrestricted_Access, CMD_COPY_CONFIG, 'C', Keys."+" (Keys.Ctrl, Keys.C), En => Sel_OK);
      Add (1, MI_REFRESH_LBL'Unrestricted_Access, CMD_REFRESH, 'F', Keys."+" (Keys.F5));
      Sep (1);
      Add (1, MI_CLOSE_LBL'Unrestricted_Access, CMD_CLOSE_APP, 'X', Keys."+" (Keys.Escape));

      Add (2, MI_MAP_LBL'Unrestricted_Access, CMD_VIEW_MAP, 'M', Keys."+" (Keys.F), Chk => V.Current_View = Floorplan_View);
      Add (2, MI_LIST_LBL'Unrestricted_Access, CMD_VIEW_LIST, 'L', Keys."+" (Keys.T), Chk => V.Current_View = Tree_View);
      Add (2, MI_CONFIG_LBL'Unrestricted_Access, CMD_VIEW_CONFIG, 'C', Keys."+" (Keys.C), Chk => V.Current_View = CCL_View);
      Sep (2);
      Add (2, MI_VENN_LBL'Unrestricted_Access, CMD_TOGGLE_VENN, 'B', En => In_Map, Chk => V.Show_Venn);
      Add (2, MI_AUDIT_LBL'Unrestricted_Access, CMD_TOGGLE_AUDIT, 'A', Keys."+" (Keys.A), Chk => V.Audit_Open);
      Sep (2);
      Add (2, MI_DETAILS_LBL'Unrestricted_Access, CMD_VIEW_DETAILS, 'D', Keys."+" (Keys.D), En => Sel_OK);

      Add (3, MI_ZIN_LBL'Unrestricted_Access, CMD_ZOOM_IN, 'I', Keys."+" (Keys.Equals), En => In_Map);
      Add (3, MI_ZOUT_LBL'Unrestricted_Access, CMD_ZOOM_OUT, 'O', Keys."+" (Keys.Minus), En => In_Map);
      Add (3, MI_FIT_LBL'Unrestricted_Access, CMD_ZOOM_FIT, 'F', Keys."+" (Keys.Digit_0), En => In_Map);
      Sep (3);
      Add (3, MI_TIDY_LBL'Unrestricted_Access, CMD_TIDY_MAP, 'T', En => In_Map);

      Def.Item_Count := N;
      return Def;
   end Build_Menu_Model;

   procedure Put_UI (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG : CuBit.UI.Color) is
   begin
      CuBit.UI.Draw_UI_Text_Transparent
        (CuBit.UI.With_Clip (C, (X, Y, W, CuBit.UI.UI_Text_Height)),
         X, Y, CuBit.UI.Fit_UI_Text (Text, W), FG);
   end Put_UI;

   procedure Put_Code (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG : CuBit.UI.Color) is
   begin
      CuBit.UI.Draw_Code_Text_Transparent
        (CuBit.UI.With_Clip (C, (X, Y, W, CuBit.UI.Code_Text_Height)),
         X, Y, CuBit.UI.Fit_Code_Text (Text, W), FG);
   end Put_Code;

   procedure Draw_Node_Canvas
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Bounds : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Light     : constant Boolean := not CuBit.UI.Is_Dark_Theme (Colors);
      Canvas_BG : constant CuBit.UI.Color :=
        (if Light then CuBit.UI.Blend (Colors.field, Colors.panel, 180)
         else CuBit.UI.Blend (Colors.field, Colors.darkShadow, 180));
      Grid_Dot  : constant CuBit.UI.Color :=
        CuBit.UI.Blend (Colors.edge, Canvas_BG, (if Light then 190 else 110));
      Major_Dot : constant CuBit.UI.Color := (if Light then 16#B4C4D8# else 16#35475E#);
      Text_H    : constant Natural := CuBit.UI.UI_Text_Height;

      procedure Draw_One_Boundary
        (K        : M.Boundary_Kind;
         Accent   : CuBit.UI.Color;
         Style    : NG.Boundary_Style;
         Label    : String)
      is
         BB : M.Boundary_Box renames V.Venn_Bounds (K);
      begin
         if BB.Active and then BB.Max_X > BB.Min_X and then BB.Max_Y > BB.Min_Y then
            NG.Draw_Boundary_Region
              (C        => C,
               Bounds   => Bounds,
               V        => V.Graph_View,
               World_X  => Integer (BB.Min_X),
               World_Y  => Integer (BB.Min_Y),
               World_W  => Positive (Integer (BB.Max_X) - Integer (BB.Min_X)),
               World_H  => Positive (Integer (BB.Max_Y) - Integer (BB.Min_Y)),
               Accent   => Accent,
               Style    => Style,
               Label    => Label,
               Subtitle => "",
               Colors   => Colors);
         end if;
      end Draw_One_Boundary;
   begin
      if V.Auto_Fit_Pending then
         Fit_Canvas_To_World (V, Bounds);
         V.Auto_Fit_Pending := False;
      end if;

      NG.Draw_Background (C, Bounds, V.Graph_View, Canvas_BG, Grid_Dot, Major_Dot);

      if V.Show_Venn then
         Draw_One_Boundary (M.Kind_Core,      16#475569#, NG.Boundary_Membrane, "System Core");
         Draw_One_Boundary (M.Kind_Internet,  16#2563EB#, NG.Boundary_Venn,     "Internet");
         Draw_One_Boundary (M.Kind_Protected, 16#16A34A#, NG.Boundary_Venn,     "Protected (Key)");
         Draw_One_Boundary (M.Kind_Offline,   16#DC2626#, NG.Boundary_Membrane, "Offline");
      end if;

      --  Bezier wires for non-System parent -> child links.
      for I_Idx in 1 .. V.Zone_Count loop
         if V.Node_Pos (I_Idx).Placed and then V.Zones (I_Idx).Parent_Word /= 0 then
            for P in 1 .. V.Zone_Count loop
               if P /= I_Idx and then V.Node_Pos (P).Placed
                 and then not M.Is_System_Zone (V.Zones (P))
                 and then V.Zones (P).Domain_Word = V.Zones (I_Idx).Parent_Word
               then
                  NG.Draw_Bezier_Wire
                    (C, Bounds,
                     NG.World_To_Screen_X (V.Graph_View, Bounds, Integer (V.Node_Pos (P).X) + Integer (V.Node_Pos (P).W)),
                     NG.World_To_Screen_Y (V.Graph_View, Bounds, Integer (V.Node_Pos (P).Y) + Integer (V.Node_Pos (P).H) / 2),
                     NG.World_To_Screen_X (V.Graph_View, Bounds, Integer (V.Node_Pos (I_Idx).X)),
                     NG.World_To_Screen_Y (V.Graph_View, Bounds, Integer (V.Node_Pos (I_Idx).Y) + Integer (V.Node_Pos (I_Idx).H) / 2),
                     CuBit.UI.Color (V.Zones (I_Idx).Accent_RGB),
                     Hot => I_Idx = V.Selected_Idx or else P = V.Selected_Idx, Show_Ports => True);
                  exit;
               end if;
            end loop;
         end if;
      end loop;

      --  Render every zone card with its cached CuBit Isometric icon.
      for K in 1 .. V.Order_Count loop
         declare
            Z_Idx  : constant M.Zone_Index := V.Order (K);
            Z      : M.Zone_Record renames V.Zones (Z_Idx);
            Pos    : M.Node_Position renames V.Node_Pos (Z_Idx);
            Frozen : constant Boolean := M.Is_Frozen (Z);
            Accent : constant CuBit.UI.Color :=
              (if Frozen then Colors.muted else CuBit.UI.Color (Z.Accent_RGB));
            ZI     : constant Zone_Icon_Kind := Zone_Icon_Of (Z);
            Met    : NG.Node_Metrics;
         begin
            if Pos.Placed then
               NG.Draw_Node_Container
                 (C, Bounds, V.Graph_View, Integer (Pos.X), Integer (Pos.Y), Pos.W, Pos.H,
                  (if Frozen then NG.Tone_Frozen else NG.Tone_Neutral),
                  Node_Icon_For_Zone (Z), "",
                  Zone_Label_Of (V, Z_Idx), M.Room_Tag (Z), Colors,
                  Selected        => Z_Idx = V.Selected_Idx,
                  Hovered         => V.Active_Modal = No_Modal and then
                                     V.Hot_Ctl = CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1),
                  Metrics         => Met,
                  Accent_Override => Accent,
                  Custom_Icon     => V.Map_Icons (ZI)'Unchecked_Access);
               if Met.Visible then
                  CuBit.UI.Controls.Add
                    (Map, CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1), Met.Frame, Bounds);
                  declare
                     NC     : constant CuBit.UI.Canvas := Met.Node_Canvas;
                     Body_R : constant CuBit.UI.Rect := Met.Body_Area;
                     Chip_X : Natural := Body_R.x + 2;
                     Chip_Y : Natural := Body_R.y + 4;
                     Pct    : constant Natural :=
                       Natural'Min
                         (100,
                          (if Z.Memory_KiB = 0 then 0
                           else Natural'Max (8, Natural (((Z.Memory_KiB / 1_024) * 100) / 512))));
                     Bar_Y  : constant Natural :=
                       (if Body_R.h > 26 then Body_R.y + Body_R.h - 24 else Body_R.y + 4);
                  begin
                     if Body_R.w > 40 and then Body_R.h > 36 then
                        if Z.Proc_Count = 0 then
                           Put_UI (NC, Body_R.x + 4, Body_R.y + 6, Body_R.w - 8,
                                   (if Frozen then "Paused"
                                    elsif not M.Allows_Net (Z) then "Offline - ready"
                                    elsif M.Is_Ephemeral (Z) then "Clears on exit"
                                    else "Ready"), Colors.muted);
                        else
                           declare
                              Shown_Chips : Natural := 0;
                           begin
                              for P in 1 .. Z.Proc_Count loop
                                 exit when Shown_Chips >= 3;
                                 declare
                                    P_Name : constant String := Z.Procs (P).Name (1 .. Z.Procs (P).Name_Len);
                                    CW     : constant Natural :=
                                      Natural'Min (CuBit.UI.UI_Text_Width (P_Name) + 12, Body_R.w - 8);
                                    CH     : constant Natural := Text_H + 2;
                                 begin
                                    if P_Name /= "Idle" then
                                       if Chip_X + CW > Body_R.x + Body_R.w - 4 then
                                          Chip_X := Body_R.x + 2;
                                          Chip_Y := Chip_Y + CH + 4;
                                       end if;
                                       exit when Chip_Y + CH + 26 > Body_R.y + Body_R.h;
                                       CuBit.UI.Draw_Raised_Box (NC, (Chip_X, Chip_Y, CW, CH), Colors);
                                       Put_UI (NC, Chip_X + 5, Chip_Y + 1, CW - 10, P_Name, Colors.text);
                                       Chip_X := Chip_X + CW + 4;
                                       Shown_Chips := Shown_Chips + 1;
                                    end if;
                                 end;
                              end loop;
                              if Shown_Chips = 0 then
                                 Put_UI (NC, Body_R.x + 4, Body_R.y + 6, Body_R.w - 8,
                                         "Core services active", Colors.muted);
                              end if;
                           end;
                        end if;
                        Put_UI (NC, Body_R.x + 4, Bar_Y - 16, Body_R.w - 8,
                                M.Format_Natural (Z.Process_Count)
                                & (if Z.Process_Count = 1 then " app" else " apps")
                                & " · " & M.Format_MiB (Z.Memory_KiB),
                                Colors.muted);
                        CuBit.UI.Draw_Sunken_Bar
                          (NC, (Body_R.x + 4, Bar_Y + 2, Body_R.w - 20, 10),
                           Colors, Pct, Accent, stroked => True);
                     end if;
                  end;
               end if;
            end if;
         end;
      end loop;
   end Draw_Node_Canvas;

   procedure Draw_Zones_Sidebar
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      List_R : CuBit.UI.Rect;
      Leg_R  : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Row_H   : constant Natural := 28;
      Vis_N   : constant Positive := Positive'Max (1, (if List_R.h > 8 then (List_R.h - 8) / Row_H else 1));
      Need_SB : constant Boolean := V.Order_Count > Vis_N;
      SB_W    : constant Natural := (if Need_SB then 16 else 0);
      Max_Top : constant Natural := (if V.Order_Count > Vis_N then V.Order_Count - Vis_N else 0);
      Inner_W : constant Natural := (if List_R.w > 4 + SB_W then List_R.w - 4 - SB_W else 0);
      Clip    : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Clip (C, (List_R.x + 2, List_R.y + 2, Inner_W, (if List_R.h > 4 then List_R.h - 4 else 0)));
      Row_Y   : Natural := List_R.y + 4;
      Res     : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
   begin
      CuBit.UI.Draw_Sunken_Box (C, List_R, Colors.field, Colors);
      if V.Rooms_Scroll > Max_Top then
         V.Rooms_Scroll := Max_Top;
      end if;
      if Need_SB then
         CuBit.UI.Widgets.Vertical_Scrollbar
           (C, UI_St, Map, CTL_SCROLL_ROOMS,
            (List_R.x + List_R.w - 2 - SB_W, List_R.y + 2, SB_W, List_R.h - 4),
            List_R, Colors, 0, Max_Top, V.Rooms_Scroll, Res,
            pageSize => Vis_N, wheelArea => List_R);
      end if;

      for K in V.Rooms_Scroll + 1 .. V.Order_Count loop
         exit when Row_Y + Row_H > List_R.y + List_R.h - 2;
         declare
            Z_Idx     : constant M.Zone_Index := V.Order (K);
            Z         : M.Zone_Record renames V.Zones (Z_Idx);
            Indent    : constant Natural := Natural'Min (2, V.Depths (K)) * 12;
            Row_R     : constant CuBit.UI.Rect :=
              (List_R.x + 3, Row_Y, (if Inner_W > 2 then Inner_W - 2 else 0), Row_H - 2);
            CID       : constant CuBit.UI.Controls.Control_ID :=
              CTL_TREE_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1);
            Is_Sel    : constant Boolean := Z_Idx = V.Selected_Idx;
            Frozen    : constant Boolean := M.Is_Frozen (Z);
            FG        : constant CuBit.UI.Color :=
              (if Is_Sel then Colors.selectionText
               elsif Frozen then Colors.muted
               else Colors.text);
            Sw_Col    : constant CuBit.UI.Color :=
              (if Frozen then Colors.muted else CuBit.UI.Color (Z.Accent_RGB));
            ZI        : constant Zone_Icon_Kind := Zone_Icon_Of (Z);
            Count_Txt : constant String := M.Format_Natural (Z.Process_Count);
            Count_W   : constant Natural :=
              (if Z.Process_Count > 0 then CuBit.UI.UI_Text_Width (Count_Txt) + 10 else 4);
            Icon_X    : constant Natural := Row_R.x + 10 + Indent;
            Label_X   : constant Natural := Icon_X + 20;
         begin
            CuBit.UI.Controls.Add (Map, CID, Row_R, List_R);
            if Is_Sel then
               CuBit.UI.Fill_Rect (Clip, Row_R, Colors.selection);
            elsif V.Active_Modal = No_Modal and then CuBit.UI.State.Region_Hit (UI_St, Row_R) then
               CuBit.UI.Fill_Rect (Clip, Row_R, Colors.panel);
            end if;
            --  Vertical color rail showing the user's chosen zone accent color.
            CuBit.UI.Fill_Rect (Clip, (Row_R.x + 3 + Indent, Row_R.y + 4, 4, Row_R.h - 8), Sw_Col);
            I.Draw_Icon (Clip, (Icon_X, Row_R.y + 5, 16, 16), V.Small_Icons (ZI),
                         Enabled => not Frozen, Use_Tint => False);
            Put_UI (Clip, Label_X, Row_R.y + 4,
                    (if Row_R.x + Row_R.w > Label_X + Count_W + 4
                     then (Row_R.x + Row_R.w) - Label_X - Count_W - 4 else 24),
                    Zone_Label_Of (V, Z_Idx), FG);
            if Z.Process_Count > 0 then
               CuBit.UI.Draw_UI_Text_Transparent
                 (Clip, Row_R.x + Row_R.w - CuBit.UI.UI_Text_Width (Count_Txt) - 6,
                  Row_R.y + 4, Count_Txt, (if Is_Sel then FG else Colors.muted));
            end if;
         end;
         Row_Y := Row_Y + Row_H;
      end loop;

      --  Boundaries Legend
      declare
         LY : Natural := Leg_R.y + 2;
         procedure Draw_Key_Item (Col : CuBit.UI.Color; Solid : Boolean; Name : String) is
         begin
            if LY + 17 <= Leg_R.y + Leg_R.h then
               if Solid then
                  CuBit.UI.Fill_Rect (C, (Leg_R.x + 2, LY + 3, 12, 10), Col);
                  CuBit.UI.Stroke_Rect (C, (Leg_R.x + 2, LY + 3, 12, 10), Colors.highlight, Colors.darkShadow);
               else
                  CuBit.UI.Stroke_Rect (C, (Leg_R.x + 2, LY + 3, 12, 10), Col, Col);
                  CuBit.UI.Fill_Rect (C, (Leg_R.x + 4, LY + 5, 8, 6), Colors.panel);
               end if;
               Put_UI (C, Leg_R.x + 19, LY, (if Leg_R.w > 22 then Leg_R.w - 22 else 0), Name, Colors.muted);
               LY := LY + 19;
            end if;
         end Draw_Key_Item;
      begin
         Draw_Key_Item (16#2563EB#, False, "Internet");
         Draw_Key_Item (16#16A34A#, False, "Protected (Key)");
         Draw_Key_Item (16#DC2626#, True,  "Offline");
         Draw_Key_Item (16#475569#, True,  "System Core");
      end;
   end Draw_Zones_Sidebar;

   procedure Draw_Zones_Table
     (V       : in out View_State;
      C       : CuBit.UI.Canvas;
      UI_St   : in out CuBit.UI.State.UI_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Outer_R : CuBit.UI.Rect;
      Colors  : CuBit.UI.Theme)
   is
      Dark     : constant Boolean := CuBit.UI.Is_Dark_Theme (Colors);
      Hdr_H    : constant Natural := Metrics.Compact_Row_Height;
      Row_H    : constant Natural := 28;
      Hdr_R    : constant CuBit.UI.Rect := (Outer_R.x + 2, Outer_R.y + 2, Outer_R.w - 4, Hdr_H);
      List_Y   : constant Natural := Hdr_R.y + Hdr_R.h;
      List_H   : constant Natural := (if Outer_R.y + Outer_R.h > List_Y + 2 then Outer_R.y + Outer_R.h - List_Y - 2 else 0);
      Vis_N    : constant Positive := Positive'Max (1, List_H / Row_H);
      Need_SB  : constant Boolean := V.Order_Count > Vis_N;
      SB_W     : constant Natural := (if Need_SB then 16 else 0);
      Max_Top  : constant Natural := (if V.Order_Count > Vis_N then V.Order_Count - Vis_N else 0);
      Inner_W  : constant Natural := (if Hdr_R.w > SB_W then Hdr_R.w - SB_W else 0);
      Compact  : constant Boolean := Inner_W < 450;
      Col_Zone : constant Natural := (if Compact then (Inner_W * 38) / 100 else (Inner_W * 26) / 100);
      Col_Acc  : constant Natural := (if Compact then 0 else (Inner_W * 30) / 100);
      Col_Net  : constant Natural := (if Compact then (Inner_W * 36) / 100 else (Inner_W * 22) / 100);
      Col_Ram  : constant Natural :=
        (if Inner_W > Col_Zone + Col_Acc + Col_Net then Inner_W - Col_Zone - Col_Acc - Col_Net else 48);
      X_Zone   : constant Natural := Hdr_R.x;
      X_Acc    : constant Natural := X_Zone + Col_Zone;
      X_Net    : constant Natural := X_Acc + Col_Acc;
      X_Ram    : constant Natural := X_Net + Col_Net;
      Hdr_Top  : constant CuBit.UI.Color :=
        CuBit.UI.Blend (Colors.highlight, Colors.panel, (if Dark then 22 else 115));
      Hdr_Bot  : constant CuBit.UI.Color :=
        CuBit.UI.Blend (Colors.shadow, Colors.panel, (if Dark then 28 else 22));
      Text_H   : constant Natural := CuBit.UI.UI_Text_Height;
      Clip     : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, Outer_R);
      Row_Clip : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, (Hdr_R.x, List_Y, Inner_W, List_H));
      TY       : Natural := List_Y;
      Res      : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
   begin
      CuBit.UI.Draw_Sunken_Box (C, Outer_R, Colors.field, Colors);
      if V.Tree_Scroll > Max_Top then
         V.Tree_Scroll := Max_Top;
      end if;
      CuBit.UI.Fill_Vertical_Gradient (Clip, Hdr_R, Hdr_Top, Hdr_Bot);
      CuBit.UI.Fill_Rect (Clip, (Hdr_R.x, Hdr_R.y + Hdr_R.h - 1, Hdr_R.w, 1), Colors.edge);
      Put_UI (Clip, X_Zone + 8, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Zone > 12 then Col_Zone - 12 else 0), "Zone", Colors.text);
      if not Compact then
         Put_UI (Clip, X_Acc + 8, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Acc > 12 then Col_Acc - 12 else 0), "Access", Colors.text);
      end if;
      Put_UI (Clip, X_Net + 8, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Net > 12 then Col_Net - 12 else 0), "Network", Colors.text);
      declare
         Ram_Hdr : constant String := (if Compact then "RAM" else "Apps / RAM");
         RW : constant Natural := CuBit.UI.UI_Text_Width (Ram_Hdr);
         RX : constant Natural := (if Col_Ram > RW + 12 then X_Ram + Col_Ram - RW - 8 else X_Ram + 4);
      begin
         Put_UI (Clip, RX, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Ram > 8 then Col_Ram - 8 else 0), Ram_Hdr, Colors.text);
      end;

      if Need_SB then
         CuBit.UI.Widgets.Vertical_Scrollbar
           (C, UI_St, Map, CTL_SCROLL_TREE,
            (Hdr_R.x + Inner_W, List_Y, SB_W, List_H),
            Outer_R, Colors, 0, Max_Top, V.Tree_Scroll, Res,
            pageSize => Vis_N, wheelArea => (Hdr_R.x, List_Y, Hdr_R.w, List_H));
      end if;

      for K in V.Tree_Scroll + 1 .. V.Order_Count loop
         exit when TY + Row_H > List_Y + List_H;
         declare
            Z_Idx  : constant M.Zone_Index := V.Order (K);
            Z      : M.Zone_Record renames V.Zones (Z_Idx);
            RR     : constant CuBit.UI.Rect := (Hdr_R.x, TY, Inner_W, Row_H);
            Is_Sel : constant Boolean := Z_Idx = V.Selected_Idx;
            Is_Hot : constant Boolean := V.Active_Modal = No_Modal and then CuBit.UI.State.Region_Hit (UI_St, RR);
            BG     : constant CuBit.UI.Color :=
              (if Is_Sel then Colors.selection
               elsif Is_Hot then Colors.edge
               elsif K mod 2 = 0 then Colors.panel
               else Colors.field);
            FG     : constant CuBit.UI.Color := (if Is_Sel then Colors.selectionText else Colors.text);
            Text_Y : constant Natural := RR.y + (Row_H - Text_H) / 2;
            ZI     : constant Zone_Icon_Kind := Zone_Icon_Of (Z);
            Ram_S  : constant String :=
              (if Compact then M.Format_MiB (Z.Memory_KiB)
               else M.Format_Natural (Z.Process_Count) & " · " & M.Format_MiB (Z.Memory_KiB));
            Net_S  : constant String :=
              (if not Compact then M.Network_Summary (Z)
               elsif not M.Allows_Net (Z) then "Offline"
               elsif not M.Allows_LAN (Z) then "Web only"
               else "Full network");
            Ram_W  : constant Natural := CuBit.UI.UI_Text_Width (Ram_S);
            Ram_X  : constant Natural := (if Col_Ram > Ram_W + 12 then X_Ram + Col_Ram - Ram_W - 8 else X_Ram + 4);
         begin
            CuBit.UI.Controls.Add (Map, CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1), RR, Outer_R);
            CuBit.UI.Fill_Rect (Row_Clip, RR, BG);
            CuBit.UI.Fill_Rect (Row_Clip, (RR.x, RR.y + RR.h - 1, RR.w, 1), Colors.edge);
            CuBit.UI.Fill_Rect (Row_Clip, (X_Zone + 4, RR.y + 5, 4, RR.h - 10),
                                (if M.Is_Frozen (Z) then Colors.muted else CuBit.UI.Color (Z.Accent_RGB)));
            I.Draw_Icon (Row_Clip, (X_Zone + 11, RR.y + 6, 16, 16), V.Small_Icons (ZI),
                         Enabled => not M.Is_Frozen (Z), Use_Tint => False);
            Put_UI (Row_Clip, X_Zone + 31, Text_Y, (if Col_Zone > 35 then Col_Zone - 35 else 0), Zone_Label_Of (V, Z_Idx), FG);
            if not Compact then
               Put_UI (Row_Clip, X_Acc + 8, Text_Y, (if Col_Acc > 14 then Col_Acc - 14 else 0), M.Access_Summary (Z), FG);
            end if;
            Put_UI (Row_Clip, X_Net + 8, Text_Y, (if Col_Net > 14 then Col_Net - 14 else 0), Net_S, FG);
            Put_UI (Row_Clip, Ram_X, Text_Y, (if Col_Ram > 8 then Col_Ram - 8 else 0), Ram_S, FG);
         end;
         TY := TY + Row_H;
      end loop;
   end Draw_Zones_Table;

   procedure Draw_CCL_Code
     (V       : in out View_State;
      C       : CuBit.UI.Canvas;
      UI_St   : in out CuBit.UI.State.UI_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Outer_R : CuBit.UI.Rect;
      Colors  : CuBit.UI.Theme)
   is
      Code_H    : constant Natural := CuBit.UI.Code_Text_Height;
      Line_Step : constant Natural := Code_H + 3;
      Code_Top  : constant Natural := Outer_R.y + 6;
      Area_H    : constant Natural := (if Outer_R.h > 12 then Outer_R.h - 12 else 0);
      Res       : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
   begin
      CuBit.UI.Draw_Sunken_Box (C, Outer_R, Colors.field, Colors);
      if not Selected_Zone_Valid (V) then
         Put_UI (C, Outer_R.x + 10, Code_Top, (if Outer_R.w > 20 then Outer_R.w - 20 else 0),
                 "Select a zone to inspect its declarative config.", Colors.muted);
         return;
      end if;

      declare
         CCL_Text  : constant String := Format_Zone_CCL (V, V.Selected_Idx);
         Total_L   : Natural := 1;
         Vis_L     : constant Positive := Positive'Max (1, Area_H / Line_Step);
         Need_SB   : Boolean;
         SB_W      : Natural;
         Max_Top   : Natural;
         Inner_W   : Natural;
         Line_End  : Natural;
         CY        : Natural := Code_Top;
         Code_Clip : CuBit.UI.Canvas;
      begin
         --  Soft-wrap lines that exceed the visible code column width so code never truncates.
         declare
            Char_W    : constant Positive := Positive'Max (1, CuBit.UI.Code_Text_Width ("M"));
            Code_W    : constant Natural := (if Outer_R.w > 22 then Outer_R.w - 22 else 80);
            Max_Cols  : constant Positive := Positive'Max (12, Code_W / Char_W);
            Max_Lines : constant := 64;
            type Slice_Rec is record
               First, Last : Natural := 0;
            end record;
            Lines     : array (1 .. Max_Lines) of Slice_Rec;
            Line_Cnt  : Natural := 0;
            P         : Positive := CCL_Text'First;
         begin
            while P <= CCL_Text'Last and then Line_Cnt < Max_Lines loop
               Line_End := P;
               while Line_End <= CCL_Text'Last and then CCL_Text (Line_End) /= LF loop
                  Line_End := Line_End + 1;
               end loop;
               declare
                  Seg_First : Positive := P;
                  Seg_Last  : constant Natural := (if Line_End > P then Line_End - 1 else P - 1);
               begin
                  if Seg_Last < Seg_First then
                     Line_Cnt := Line_Cnt + 1;
                     Lines (Line_Cnt) := (First => 1, Last => 0);
                  else
                     while Seg_First <= Seg_Last and then Line_Cnt < Max_Lines loop
                        declare
                           Chunk_End : Natural := Natural'Min (Seg_Last, Seg_First + Max_Cols - 1);
                        begin
                           if Chunk_End < Seg_Last then
                              for Back in reverse Seg_First .. Chunk_End loop
                                 if CCL_Text (Back) = ' ' then
                                    Chunk_End := Back;
                                    exit;
                                 end if;
                              end loop;
                           end if;
                           Line_Cnt := Line_Cnt + 1;
                           Lines (Line_Cnt) := (First => Seg_First, Last => Chunk_End);
                           Seg_First := Chunk_End + 1;
                        end;
                     end loop;
                  end if;
               end;
               exit when Line_End >= CCL_Text'Last;
               P := Line_End + 1;
            end loop;

            Total_L := Positive'Max (1, Line_Cnt);
            Need_SB := Total_L > Vis_L;
            SB_W := (if Need_SB then 16 else 0);
            Max_Top := (if Total_L > Vis_L then Total_L - Vis_L else 0);
            if V.CCL_Scroll > Max_Top then
               V.CCL_Scroll := Max_Top;
            end if;
            Inner_W := (if Outer_R.w > 6 + SB_W then Outer_R.w - 6 - SB_W else 0);
            if Need_SB then
               CuBit.UI.Widgets.Vertical_Scrollbar
                 (C, UI_St, Map, CTL_SCROLL_CCL,
                  (Outer_R.x + Outer_R.w - 2 - SB_W, Outer_R.y + 2, SB_W, Outer_R.h - 4),
                  Outer_R, Colors, 0, Max_Top, V.CCL_Scroll, Res,
                  pageSize => Vis_L, wheelArea => Outer_R);
            end if;
            Code_Clip := CuBit.UI.With_Clip (C, (Outer_R.x + 2, Code_Top, Inner_W, Area_H));
            for Idx in V.CCL_Scroll + 1 .. Line_Cnt loop
               exit when CY + Code_H > Code_Top + Area_H;
               if Lines (Idx).Last >= Lines (Idx).First then
                  CuBit.UI.Draw_Code_Text_Transparent
                    (Code_Clip, Outer_R.x + 10, CY,
                     CCL_Text (Lines (Idx).First .. Lines (Idx).Last),
                     Colors.text);
               end if;
               CY := CY + Line_Step;
            end loop;
         end;
      end;
   end Draw_CCL_Code;

   procedure Draw_Procs_Well
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Well_R : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Text_H   : constant Natural := CuBit.UI.UI_Text_Height;
      Row_Step : constant Natural := Text_H + 3;
      Res      : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
   begin
      if Well_R.w < 24 or else Well_R.h < 20 then
         return;
      end if;
      CuBit.UI.Draw_Sunken_Box (C, Well_R, Colors.field, Colors);
      if not Selected_Zone_Valid (V) then
         return;
      end if;

      declare
         Z       : M.Zone_Record renames V.Zones (V.Selected_Idx);
         Vis_P   : constant Positive := Positive'Max (1, (if Well_R.h > 8 then (Well_R.h - 8) / Row_Step else 1));
         Need_SB : constant Boolean := Well_R.h >= 28 and then Z.Proc_Count > Vis_P;
         SB_W    : constant Natural := (if Need_SB then 16 else 0);
         Max_Top : constant Natural := (if Z.Proc_Count > Vis_P then Z.Proc_Count - Vis_P else 0);
         Inner_W : constant Natural := (if Well_R.w > 4 + SB_W then Well_R.w - 4 - SB_W else 0);
         W_Clip  : constant CuBit.UI.Canvas :=
           CuBit.UI.With_Clip (C, (Well_R.x + 2, Well_R.y + 2, Inner_W, (if Well_R.h > 4 then Well_R.h - 4 else 0)));
         PY      : Natural := Well_R.y + 5;
      begin
         if V.Procs_Scroll > Max_Top then
            V.Procs_Scroll := Max_Top;
         end if;
         if Need_SB then
            CuBit.UI.Widgets.Vertical_Scrollbar
              (C, UI_St, Map, CTL_SCROLL_PROCS,
               (Well_R.x + Well_R.w - 2 - SB_W, Well_R.y + 2, SB_W, Well_R.h - 4),
               Well_R, Colors, 0, Max_Top, V.Procs_Scroll, Res,
               pageSize => Vis_P, wheelArea => Well_R);
         end if;
         if Z.Proc_Count = 0 then
            Put_UI (W_Clip, Well_R.x + 8, PY, (if Inner_W > 12 then Inner_W - 12 else 0),
                    "No apps open in this zone.", Colors.muted);
         else
            for P in V.Procs_Scroll + 1 .. Z.Proc_Count loop
               exit when PY + Text_H > Well_R.y + Well_R.h - 2;
               Put_UI (W_Clip, Well_R.x + 8, PY, (if Inner_W > 12 then Inner_W - 12 else 0),
                       Z.Procs (P).Name (1 .. Z.Procs (P).Name_Len) & "  (" & M.Format_MiB (Z.Procs (P).Mem_KiB) & ")",
                       Colors.text);
               PY := PY + Row_Step;
            end loop;
         end if;
      end;
   end Draw_Procs_Well;

   procedure Draw_Audit_Well
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Log_R  : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Row_Step : constant Natural := CuBit.UI.Code_Text_Height + 2;
      Matched  : Natural := 0;
      Vis_A    : Positive;
      Need_SB  : Boolean;
      SB_W     : Natural;
      Max_Top  : Natural;
      Inner_W  : Natural;
      Seen     : Natural := 0;
      AY       : Natural := Log_R.y + 4;
      Clip     : CuBit.UI.Canvas;
      Res      : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
   begin
      if Log_R.w < 24 or else Log_R.h < 20 then
         return;
      end if;
      CuBit.UI.Draw_Sunken_Box (C, Log_R, Colors.field, Colors);
      if V.Has_Log_Observer then
         for Idx in 1 .. V.Audit_Count loop
            if not V.Audit_Trust_Only or else V.Audit_Rows (Idx).Is_Trust then
               Matched := Matched + 1;
            end if;
         end loop;
      end if;
      Vis_A := Positive'Max (1, (if Log_R.h > 8 then (Log_R.h - 8) / Row_Step else 1));
      Need_SB := Matched > Vis_A;
      SB_W := (if Need_SB then 16 else 0);
      Max_Top := (if Matched > Vis_A then Matched - Vis_A else 0);
      if V.Audit_Scroll > Max_Top then
         V.Audit_Scroll := Max_Top;
      end if;
      Inner_W := (if Log_R.w > 4 + SB_W then Log_R.w - 4 - SB_W else 0);
      if Need_SB then
         CuBit.UI.Widgets.Vertical_Scrollbar
           (C, UI_St, Map, CTL_SCROLL_AUDIT,
            (Log_R.x + Log_R.w - 2 - SB_W, Log_R.y + 2, SB_W, Log_R.h - 4),
            Log_R, Colors, 0, Max_Top, V.Audit_Scroll, Res,
            pageSize => Vis_A, wheelArea => Log_R);
      end if;
      Clip := CuBit.UI.With_Clip (C, (Log_R.x + 2, Log_R.y + 2, Inner_W, (if Log_R.h > 4 then Log_R.h - 4 else 0)));
      if not V.Has_Log_Observer or else Matched = 0 then
         Put_UI (Clip, Log_R.x + 8, AY, (if Inner_W > 12 then Inner_W - 12 else 0),
                 (if not V.Has_Log_Observer then "Audit log is not enabled in this zone."
                  else "Waiting for audit entries..."), Colors.muted);
      else
         for Idx in reverse 1 .. V.Audit_Count loop
            if not V.Audit_Trust_Only or else V.Audit_Rows (Idx).Is_Trust then
               if Seen >= V.Audit_Scroll then
                  exit when AY + CuBit.UI.Code_Text_Height > Log_R.y + Log_R.h - 2;
                  Put_Code (Clip, Log_R.x + 6, AY, (if Inner_W > 12 then Inner_W - 12 else 0),
                            V.Audit_Rows (Idx).Text (1 .. V.Audit_Rows (Idx).Text_Len),
                            (if V.Audit_Rows (Idx).Severity >= 3 then Colors.danger else Colors.text));
                  AY := AY + Row_Step;
               end if;
               Seen := Seen + 1;
            end if;
         end loop;
      end if;
   end Draw_Audit_Well;

   procedure Render_Details_Modal
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full_R : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      T     : B.Tree renames V.Modal_Tree;
      Mod_R : CuBit.UI.Rect;
      Extras : constant BR.Render_Extras :=
        (Icons            => Lookup_Icon'Access,
         Badges           => null,
         Tips             => V.Tip_Table'Unchecked_Access,
         Dialog           => V.Help_Dialog'Unchecked_Access,
         Help_Art         => V.Help_Art'Unchecked_Access,
         Full_Bounds      => Full_R,
         Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
   begin
      B.Clear (T);
      B.Begin_Modal
        (T,
         "Technical Details — " & (if Selected_Zone_Valid (V) then Zone_Label_Of (V, V.Selected_Idx) else "Zone"),
         Min_Width => 580, Spacing => Metrics.Space_S);
         if Selected_Zone_Valid (V) then
            declare
               Z        : M.Zone_Record renames V.Zones (V.Selected_Idx);
               Root_Str : constant String :=
                 (if Z.Storage_Root_Len > 0 then Z.Storage_Root (1 .. Z.Storage_Root_Len) else "(none)");
               procedure Row (K, Val : String) is
               begin
                  B.Begin_Form_Row (T, K, Label_Style => B.Muted_Text);
                     B.Add_Wrapping_Label (T, Val, B.Body_Text);
                  B.End_Box (T);
               end Row;
            begin
               B.Begin_Form (T);
                  Row ("WHO",   M.Principal_Label (Z.Principal_Kind) & " (" & M.Auth_Label (Z.Auth_Level) & ")");
                  Row ("WHERE", Root_Str & "  [Depth " & M.Format_Natural (Natural (Z.Depth)) & "]");
                  Row ("WHEN",  (if M.Is_Frozen (Z) then "Paused" else "Active") & " · "
                                & (if M.Is_Ephemeral (Z) then "Ephemeral" else "Persistent"));
                  Row ("WHAT",  M.Network_Label (Z) & " · " &
                                M.Format_Natural (Role_Bit_Count (Z.Allowed_Roles_Mask)) & " brokers");
                  Row ("WHY",   (if Z.Basis_Len > 0 then Z.Basis (1 .. Z.Basis_Len)
                                 else "Subdomain budget: " & M.Format_Natural (Natural (Z.Subdomain_Budget))));
               B.End_Box (T);

               B.Begin_Panel (T, Sunken => True, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
                  B.Add_Label (T, "Filesystem Ceiling, Aliases & Policy", B.Heading_Text);
                  B.Add_Wrapping_Label
                    (T, (if Z.FS_Summary_Len > 0 then Z.FS_Summary (1 .. Z.FS_Summary_Len)
                         else "Standard zone ceiling"), B.Code_Text);
                  B.Add_Wrapping_Label (T, "Aliases: @home=" & Root_Str & "  @system=boot volume", B.Code_Text);
                  B.Add_Wrapping_Label
                    (T, (if V.Policy_Len > 0 then V.Policy_Text (1 .. V.Policy_Len) else "Policy: Default")
                        & " · Control: " & (if V.Has_Control then "domain-control" else "read-only"),
                     B.Muted_Text);
               B.End_Box (T);
            end;
         end if;

         B.Begin_Action_Bar (T);
            BR.Add_Icon_Button
              (T, "Audit Log", CTL_DETAILS_AUDIT,
               Icon_Slot => Action_Slot (AI_Audit),
               Icon_Size => 16,
               Shortcut  => Keys."+" (Keys.A));
            B.Add_Glue (T);
            BR.Add_Button (T, "Close", CTL_DETAILS_CLOSE,
                           Tone => B.Button_Accent, Shortcut => Keys."+" (Keys.Escape));
         B.End_Box (T);
      B.End_Box (T);

      B.Arrange_Modal (T, Full_R, Mod_R);
      Current_View_Ptr := V'Unchecked_Access;
      BR.Draw (C, UI_St, Map, T, Colors, Mod_R, Retained_Input => True, Extras => Extras);
      Current_View_Ptr := null;
   end Render_Details_Modal;

   procedure Render_New_Zone_Modal
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full_R : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      T       : B.Tree renames V.Modal_Tree;
      Mod_R   : CuBit.UI.Rect;
      Field_R : CuBit.UI.Rect;
      Can_Sub : constant Boolean :=
        Selected_Zone_Valid (V) and then not M.Is_System_Zone (V.Zones (V.Selected_Idx))
        and then V.Zones (V.Selected_Idx).Subdomain_Budget > 0;
      Extras  : constant BR.Render_Extras :=
        (Icons            => Lookup_Icon'Access,
         Badges           => null,
         Tips             => V.Tip_Table'Unchecked_Access,
         Dialog           => V.Help_Dialog'Unchecked_Access,
         Help_Art         => V.Help_Art'Unchecked_Access,
         Full_Bounds      => Full_R,
         Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
   begin
      B.Clear (T);
      B.Begin_Modal (T, "Create a New Zone", Min_Width => 560, Spacing => Metrics.Space_S);
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Preset");
               B.Begin_Flow_Row (T, Spacing => Metrics.Space_M);
                  for T_I in 1 .. Natural'Min (V.Template_Count, 4) loop
                     B.Add_Radio
                       (T, V.Templates (T_I).Label (1 .. V.Templates (T_I).Label_Len),
                        V.Modal_Tmpl_Idx = T_I,
                        CTL_TMPL_FIRST + CuBit.UI.Controls.Control_ID (T_I));
                  end loop;
                  B.Add_Radio (T, "Custom", V.Modal_Tmpl_Idx = 0, CTL_TMPL_FIRST);
               B.End_Box (T);
            B.End_Box (T);

            B.Begin_Form_Row (T, "Zone name");
               B.Add_Block (T, CTL_MODAL_NAME,
                            B.Expand_Hint (Minimum => 200, Preferred => 360),
                            B.Fixed_Hint (Metrics.Default_Input_Height));
            B.End_Box (T);

            B.Begin_Form_Row (T, "Role");
               B.Begin_Flow_Row (T, Spacing => Metrics.Space_M);
                  B.Add_Radio (T, "User",  V.Modal_Principal in DCA.Principal_Standard_User | DCA.Principal_Machine_Owner, CTL_MODAL_ROLE_USR);
                  B.Add_Radio (T, "Admin", V.Modal_Principal = DCA.Principal_Admin_User,       CTL_MODAL_ROLE_ADM);
                  B.Add_Radio (T, "Agent", V.Modal_Principal = DCA.Principal_Autonomous_Agent, CTL_MODAL_ROLE_AGT);
                  B.Add_Radio (T, "Guest", V.Modal_Principal = DCA.Principal_Ephemeral_Guest,  CTL_MODAL_ROLE_GST);
               B.End_Box (T);
            B.End_Box (T);

            B.Begin_Form_Row (T, "Color");
               B.Add_Block (T, MODAL_WHEEL_ID,
                            B.Expand_Hint (Minimum => 220, Preferred => 360),
                            B.Fixed_Hint (114));
            B.End_Box (T);

            B.Begin_Form_Row (T, "Network");
               B.Begin_Flow_Row (T, Spacing => Metrics.Space_M);
                  B.Add_Radio (T, "Offline", V.Modal_Net_Mode = 0, CTL_MODAL_NET_OFF);
                  B.Add_Radio (T, "Web only", V.Modal_Net_Mode = 1, CTL_MODAL_NET_WEB);
                  B.Add_Radio (T, "Full network", V.Modal_Net_Mode = 2, CTL_MODAL_NET_LAN);
               B.End_Box (T);
            B.End_Box (T);

            if V.Modal_Net_Mode /= 0 then
               B.Begin_Form_Row (T, "Listen port");
                  B.Add_Block (T, CTL_MODAL_PORT,
                               B.Expand_Hint (Minimum => 200, Preferred => 360),
                               B.Fixed_Hint (Metrics.Default_Input_Height));
               B.End_Box (T);
            end if;

            B.Begin_Form_Row (T, "Isolation");
               B.Begin_Column (T, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                  B.Begin_Flow_Row (T, Spacing => Metrics.Space_S);
                     B.Add_Checkbox (T, "Hardware-shielded zone", V.Modal_Shielded, CTL_MODAL_SHIELD);
                     B.Add_Context_Help
                       (T, CTL_HELP_ISOLATION,
                        Title => "Zone Isolation Options",
                        Text  => "Controls hardware shielding, storage, and unlock policy." & LF
                                 & "Hardware-shielded zones isolate memory/IOMMU boundaries. "
                                 & "Security-key zones require a FIDO2/hardware key to unlock. "
                                 & "Ephemeral zones wipe temporary files when closed.");
                  B.End_Box (T);
                  B.Begin_Flow_Row (T, Spacing => Metrics.Space_M);
                     B.Add_Checkbox (T, "Require security key", V.Modal_HWKey, CTL_MODAL_HWKEY);
                     B.Add_Checkbox (T, "Clear files on close", V.Modal_Ephemeral, CTL_MODAL_EPHEM);
                  B.End_Box (T);
                  B.Begin_Flow_Row (T, Spacing => Metrics.Space_M);
                     B.Add_Checkbox (T, "Headless (no desktop)", V.Modal_Headless, CTL_MODAL_HEADLESS);
                     B.Add_Checkbox (T, "Read-only storage", V.Modal_Read_Only, CTL_MODAL_READONLY);
                  B.End_Box (T);
               B.End_Box (T);
            B.End_Box (T);

            B.Begin_Form_Row (T, "Hierarchy");
               B.Add_Checkbox
                 (T,
                  (if Can_Sub then "Place inside " & Zone_Label_Of (V, V.Selected_Idx)
                   else "Top-level zone"),
                  V.Modal_Subdomain, CTL_MODAL_SUBDOM, Enabled => Can_Sub);
            B.End_Box (T);

            if V.Modal_Subdomain and then Can_Sub then
               B.Begin_Form_Row (T, "Sub-folder");
                  B.Add_Block (T, CTL_MODAL_SUBPATH,
                               B.Expand_Hint (Minimum => 200, Preferred => 360),
                               B.Fixed_Hint (Metrics.Default_Input_Height));
               B.End_Box (T);
            end if;
         B.End_Box (T);

         B.Begin_Action_Bar (T);
            B.Add_Glue (T);
            BR.Add_Button (T, "Cancel", CTL_MODAL_CANCEL, Shortcut => Keys."+" (Keys.Escape));
            BR.Add_Button (T, "Create Zone", CTL_MODAL_CREATE,
                           Tone => B.Button_Accent, Shortcut => Keys."+" (Keys.Enter));
         B.End_Box (T);
      B.End_Box (T);

      B.Arrange_Modal (T, Full_R, Mod_R);
      Current_View_Ptr := V'Unchecked_Access;
      BR.Draw (C, UI_St, Map, T, Colors, Mod_R, Retained_Input => True, Extras => Extras);
      Current_View_Ptr := null;

      Field_R := B.Bounds (T, CTL_MODAL_NAME);
      CuBit.UI.Controls.Add (Map, CTL_MODAL_NAME, Field_R, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field_R, Colors, Name_Edits.Content (V.Modal_Name),
         Name_Edits.Cursor (V.Modal_Name) - 1,
         Name_Edits.Selection_First (V.Modal_Name) - 1,
         Name_Edits.Selection_Last (V.Modal_Name) - 1,
         focused => V.Modal_Focus = Focus_Name, hot => False,
         placeholder => "e.g. Work or Research");
      V.Last_Wheel_R := B.Bounds (T, MODAL_WHEEL_ID);
      CW.Draw (C, V.Last_Wheel_R, Colors, V.Modal_Hue, V.Modal_Sat, V.Modal_Val);
      if V.Modal_Net_Mode /= 0 then
         Field_R := B.Bounds (T, CTL_MODAL_PORT);
         CuBit.UI.Controls.Add (Map, CTL_MODAL_PORT, Field_R, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field_R, Colors, Port_Edits.Content (V.Modal_Port),
            Port_Edits.Cursor (V.Modal_Port) - 1,
            Port_Edits.Selection_First (V.Modal_Port) - 1,
            Port_Edits.Selection_Last (V.Modal_Port) - 1,
            focused => V.Modal_Focus = Focus_Port, hot => False,
            placeholder => "Optional: 8080 or 8000-8090");
      end if;
      if V.Modal_Subdomain and then Can_Sub then
         Field_R := B.Bounds (T, CTL_MODAL_SUBPATH);
         CuBit.UI.Controls.Add (Map, CTL_MODAL_SUBPATH, Field_R, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field_R, Colors, Subpath_Edits.Content (V.Modal_Subpath),
            Subpath_Edits.Cursor (V.Modal_Subpath) - 1,
            Subpath_Edits.Selection_First (V.Modal_Subpath) - 1,
            Subpath_Edits.Selection_Last (V.Modal_Subpath) - 1,
            focused => V.Modal_Focus = Focus_Subpath, hot => False,
            placeholder => "Optional: Shared/Team");
      end if;
   end Render_New_Zone_Modal;

   procedure Render_Wipe_Modal
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full_R : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      T     : B.Tree renames V.Modal_Tree;
      Mod_R : CuBit.UI.Rect;
      Lbl   : constant String :=
        (if V.Wipe_Target_Len > 0 then V.Wipe_Target_Label (1 .. V.Wipe_Target_Len) else "Zone");
   begin
      B.Clear (T);
      B.Begin_Modal (T, "Remove Zone?", Danger => True, Min_Width => 420);
         B.Add_Wrapping_Label (T, "Close and remove """ & Lbl & """?");
         B.Add_Wrapping_Label (T, "All apps running inside this zone will be terminated.", B.Muted_Text);
         B.Begin_Action_Bar (T);
            B.Add_Glue (T);
            BR.Add_Button (T, "Cancel", CTL_WIPE_CANCEL, Shortcut => Keys."+" (Keys.Escape));
            BR.Add_Button (T, "Remove Zone", CTL_WIPE_CONFIRM,
                           Tone => B.Button_Danger, Shortcut => Keys."+" (Keys.Enter));
         B.End_Box (T);
      B.End_Box (T);
      B.Arrange_Modal (T, Full_R, Mod_R);
      BR.Draw (C, UI_St, Map, T, Colors, Mod_R, Retained_Input => True);
   end Render_Wipe_Modal;

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full_R : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      T         : B.Tree renames V.Main_Tree;
      Sel_OK    : constant Boolean := Selected_Zone_Valid (V);
      Narrow    : constant Boolean := Full_R.w < 920;
      Short     : constant Boolean := Full_R.h < 600;
      Left_W    : constant Natural := (if Narrow then 172 else 208);
      Right_W   : constant Natural := (if Narrow then 274 else 286);
      Seg_W     : constant Natural :=
        Natural'Max
          (172,
           CuBit.UI.UI_Text_Width ("Map") + CuBit.UI.UI_Text_Width ("List") +
           CuBit.UI.UI_Text_Width ("Config") + 74);
      Mid_Title : constant String :=
        (case V.Current_View is
            when Floorplan_View => "Zone Map",
            when Tree_View      => "Zones Overview",
            when CCL_View       => "Declarative Config");
      Menu_R    : CuBit.UI.Rect;
      Seg_R     : CuBit.UI.Rect;
      Center_R  : CuBit.UI.Rect;
      Modal_On  : constant Boolean := V.Active_Modal /= No_Modal or else MD.Is_Open (V.Help_Dialog);
   begin
      if not V.Initialized then
         Initialize (V);
      end if;

      CuBit.UI.Controls.Clear (Map);
      Tips.Clear (V.Tip_Table);
      CuBit.UI.Fill_Rect (C, Full_R, Colors.face);

      --  1. Build declarative Boxes layout tree for the whole window.
      B.Clear (T);
      B.Begin_Column (T, Spacing => 0, Width_Growth => B.Fill, Height_Growth => B.Fill);
         B.Add_Block (T, LYT_MENUBAR, B.Expand_Hint (Minimum => 200), B.Fixed_Hint (Metrics.Menu_Bar_Height));

         B.Begin_App_Shell (T, Margin => Metrics.Space_S, Spacing => Metrics.Space_S);

            --  Top Toolbar: 4 clear labeled CuBit Isometric actions + Map/List/Config + Help.
            B.Begin_Toolbar (T);
               BR.Add_Icon_Button
                 (T, "New Zone", CTL_NEW_ZONE,
                  Icon_Slot => Action_Slot (AI_New_Zone),
                  Icon_Size => 16,
                  Enabled   => V.Has_Control);
               BR.Add_Icon_Button
                 (T, "Refresh", CTL_REFRESH,
                  Icon_Slot => Action_Slot (AI_Refresh),
                  Icon_Size => 16);
               BR.Add_Icon_Button
                 (T, "Audit", CTL_AUDIT_TOGGLE,
                  Icon_Slot => Action_Slot (AI_Audit),
                  Icon_Size => 16,
                  Selected  => V.Audit_Open);
               BR.Add_Icon_Button
                 (T, "Details", CTL_VIEW_DETAILS,
                  Icon_Slot => Action_Slot (AI_Details),
                  Icon_Size => 16,
                  Enabled   => Sel_OK);
               B.Add_Glue (T);
               B.Add_Block (T, LYT_SEG_CTRL, B.Fixed_Hint (Seg_W), B.Fixed_Hint (Metrics.Default_Button_Height));
               B.Add_Context_Help
                 (T, CTL_HELP_ZONES,
                  Title => "Trust Zones",
                  Text  => "Visualizes and manages CuBit isolated Trust Domains." & LF
                           & "Drag zones on the Map to rearrange, drag empty canvas to pan, "
                           & "and scroll or use the zoom controls to inspect isolation boundaries.");
            B.End_Box (T);

            --  3-Pane Main Workspace: Left Zones Sidebar | Center Canvas/List/Config | Right Inspector.
            B.Begin_Row (T, Spacing => Metrics.Space_S, Width_Growth => B.Fill, Height_Growth => B.Fill);
               --  Left Pane: Zones Hierarchy + Boundaries Legend.
               B.Begin_Column (T, Spacing => Metrics.Space_S, Width_Growth => B.Shrink_Wrap, Height_Growth => B.Fill);
                  B.Begin_Section (T, "Zones", Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                                   Height_Growth => B.Fill);
                     B.Add_Block (T, LYT_ZONES_LIST,
                                  B.Fixed_Hint (Left_W - 18),
                                  B.Expand_Hint (Minimum => 100));
                     B.Begin_Row (T, Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Label (T, "Boundaries", B.Heading_Text, Fill => True);
                        B.Add_Context_Help
                          (T, CTL_HELP_BOUNDS,
                           Title => "Isolation Boundaries",
                           Text  => "Dashed Venn regions overlap; solid membranes enforce strict separation." & LF
                                    & "A zone inside both Internet and Protected requires a key while online. "
                                    & "Offline and System Core zones sit inside solid isolation membranes.");
                     B.End_Box (T);
                     B.Add_Block (T, LYT_BOUNDS_LEGEND,
                                  B.Fixed_Hint (Left_W - 18),
                                  B.Fixed_Hint (78));
                  B.End_Box (T);
               B.End_Box (T);

               --  Center Pane: Zone Map / Zones Overview / Declarative Config.
               B.Begin_Section (T, Mid_Title, Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                                Width_Growth => B.Fill, Height_Growth => B.Fill);
                  if V.Current_View = Floorplan_View then
                     B.Begin_Flow_Row (T, Spacing => Metrics.Space_S);
                        B.Add_Spinner
                          (T, M.Format_Natural (Natural (V.Graph_View.Zoom)) & "%",
                           CTL_ZOOM_OUT,
                           Can_Down        => V.Graph_View.Zoom > NG.Zoom_Percent'First,
                           Can_Up          => V.Graph_View.Zoom < NG.Zoom_Percent'Last,
                           Width           => 88,
                           Accessible_Name => "Map zoom percent");
                        B.Add_Button (T, "Fit", CTL_ZOOM_FIT);
                        B.Add_Button (T, "Tidy", CTL_TIDY);
                        B.Add_Checkbox (T, "Boundaries", V.Show_Venn, CTL_TOGGLE_VENN);
                     B.End_Box (T);
                  elsif V.Current_View = CCL_View then
                     B.Begin_Row (T, Spacing => Metrics.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Label
                          (T,
                           (if Sel_OK then "trust.zone." & Zone_Slug (Zone_Label_Of (V, V.Selected_Idx))
                            else "No zone selected"),
                           B.Code_Text, Fill => True);
                        BR.Add_Icon_Button
                          (T, "Copy", CTL_COPY_CCL_HDR,
                           Icon_Slot => Action_Slot (AI_Copy),
                           Icon_Size => 16,
                           Enabled   => Sel_OK);
                        B.Add_Context_Help
                          (T, CTL_HELP_CLI,
                           Title => "CCL Console Commands",
                           Text  => "Manage Trust Zones from the console REPL." & LF
                                    & "zones | zone ""Home"" | zone-export ""Home""" & LF
                                    & "zone-create ""Ingress"" web shielded | zone-wipe");
                     B.End_Box (T);
                  end if;
                  B.Add_Block
                    (T, LYT_CENTER_BODY,
                     B.Expand_Hint (Minimum => 180),
                     B.Expand_Hint (Minimum => 120));
               B.End_Box (T);

               --  Right Pane: Selected Zone Inspector (CuBit Isometric Header + Precision Form + Actions).
               B.Begin_Column (T, Spacing => 0, Width_Growth => B.Shrink_Wrap, Height_Growth => B.Fill);
                  B.Begin_Section (T, "Inspector", Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                                   Height_Growth => B.Fill);
                     if Sel_OK then
                        declare
                           Z       : M.Zone_Record renames V.Zones (V.Selected_Idx);
                           Frozen  : constant Boolean := M.Is_Frozen (Z);
                           Is_Sys  : constant Boolean := M.Is_System_Zone (Z);
                           Can_Mut : constant Boolean := V.Has_Control and then not Is_Sys;
                           ZI      : constant Zone_Icon_Kind := Zone_Icon_Of (Z);
                           B_Text  : constant String :=
                             (if Frozen then "Paused"
                              elsif Is_Sys then "System Core"
                              elsif M.Is_Shielded (Z) then "Active · Shielded"
                              else "Active");

                           procedure Form_Pair (K, Val : String) is
                           begin
                              B.Begin_Form_Row (T, K, Label_Style => B.Muted_Text);
                                 B.Add_Wrapping_Label (T, Val, B.Body_Text);
                              B.End_Box (T);
                           end Form_Pair;
                        begin
                           B.Begin_Row (T, Spacing => Metrics.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                              B.Add_Icon (T, Detail_Slot (ZI), Edge => 32);
                              B.Begin_Column (T, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                                 B.Add_Wrapping_Label (T, Zone_Label_Of (V, V.Selected_Idx), B.Heading_Text);
                                 if Frozen then
                                    B.Add_Badge (T, B_Text, B.Badge_Danger);
                                 else
                                    B.Add_Label (T, B_Text, B.Muted_Text);
                                 end if;
                              B.End_Box (T);
                           B.End_Box (T);
                           B.Add_Separator (T);

                           B.Begin_Form (T);
                              if not Is_Sys then
                                 Form_Pair ("Role", M.Principal_Label (Z.Principal_Kind));
                              end if;
                              Form_Pair ("Access",  M.Access_Summary (Z));
                              Form_Pair ("Network", M.Network_Summary (Z));
                              Form_Pair ("Storage", M.Storage_Summary (Z));
                              Form_Pair ("Memory",  M.Format_MiB (Z.Memory_KiB));
                           B.End_Box (T);

                           B.Add_Block (T, LYT_MEM_BAR, B.Fixed_Hint (Right_W - 20), B.Fixed_Hint (10));
                           B.Add_Label (T, "Running Apps (" & M.Format_Natural (Z.Process_Count) & ")", B.Muted_Text);
                           B.Add_Block (T, LYT_PROCS_LIST,
                                        B.Fixed_Hint (Right_W - 20),
                                        B.Expand_Hint (Minimum => (if Short then 14 else 48)));

                           B.Begin_Flow_Row (T, Spacing => Metrics.Space_XS);
                              BR.Add_Icon_Button
                                (T, (if Frozen then "Resume" else "Pause"), CTL_PAUSE_RESUME,
                                 Icon_Slot => Action_Slot (if Frozen then AI_Resume else AI_Pause),
                                 Icon_Size => 16,
                                 Enabled   => Can_Mut);
                              BR.Add_Icon_Button
                                (T, "Copy", CTL_COPY_CCL,
                                 Icon_Slot => Action_Slot (AI_Copy),
                                 Icon_Size => 16);
                              BR.Add_Icon_Button
                                (T, "Remove", CTL_WIPE_ZONE,
                                 Icon_Slot => Action_Slot (AI_Remove),
                                 Icon_Size => 16,
                                 Tone      => B.Button_Danger,
                                 Enabled   => Can_Mut);
                           B.End_Box (T);
                        end;
                     else
                        B.Add_Block (T, LYT_PROCS_LIST, B.Fixed_Hint (Right_W - 20), B.Fixed_Hint (24));
                        B.Add_Label (T, "Select a zone to inspect.", B.Muted_Text);
                     end if;
                  B.End_Box (T);
               B.End_Box (T);
            B.End_Box (T);

            --  Optional Collapsible Audit Log Drawer.
            if V.Audit_Open then
               B.Begin_Section (T, "Audit Log", Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
                  B.Begin_Row (T, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Label (T, "Live trust & service events", B.Muted_Text, Fill => True);
                     B.Add_Button
                       (T, (if V.Audit_Trust_Only then "Filter: Trust" else "Filter: All"),
                        CTL_AUDIT_FILTER);
                  B.End_Box (T);
                  B.Add_Block (T, LYT_AUDIT_LOG,
                               B.Expand_Hint (Minimum => 200),
                               B.Fixed_Hint ((if Short then 40 else 84)));
               B.End_Box (T);
            end if;

            --  Quiet Status Bar.
            B.Add_Status_Bar (T, LYT_STATUS_BAR);
         B.End_Box (T);
      B.End_Box (T);

      B.Arrange (T, Full_R);

      --  2. Render Boxes tree (using idle input state while a modal is open).
      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tip_Table'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Full_R,
            Activate_Help_ID => (if V.Active_Modal = No_Modal then V.Activate_Help_ID
                                 else CuBit.UI.Controls.NO_CONTROL),
            others           => <>);
         Idle_St : CuBit.UI.State.UI_State;
      begin
         Current_View_Ptr := V'Unchecked_Access;
         if Modal_On then
            BR.Draw (C, Idle_St, Map, T, Colors, Full_R, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, T, Colors, Full_R, Retained_Input => True, Extras => Extras);
         end if;
         Current_View_Ptr := null;
         if V.Active_Modal = No_Modal then
            V.Activate_Help_ID := CuBit.UI.Controls.NO_CONTROL;
         end if;
      end;

      --  3. Draw Segmented Control in Toolbar placeholder.
      Seg_R := B.Bounds (T, LYT_SEG_CTRL);
      declare
         Seg_Labels   : constant CuBit.UI.Widgets.Tab_Title_List :=
           [SEG_MAP_LBL'Unrestricted_Access, SEG_LIST_LBL'Unrestricted_Access, SEG_CFG_LBL'Unrestricted_Access];
         View_Idx     : Natural := View_Mode'Pos (V.Current_View);
         View_Changed : Boolean := False;
      begin
         if not CuBit.UI.Is_Empty (Seg_R) then
            CuBit.UI.Widgets.Segmented_Control
              (C, UI_St, Map, CTL_VIEW_FLOORPLAN, Seg_R, Full_R, Colors,
               Seg_Labels, View_Idx, View_Changed);
            Tips.Set (V.Tip_Table, CTL_VIEW_FLOORPLAN, "Zone Map", Hint => Keys."+" (Keys.F));
            Tips.Set (V.Tip_Table, CTL_VIEW_TREE, "Zones List", Hint => Keys."+" (Keys.T));
            Tips.Set (V.Tip_Table, CTL_VIEW_CCL, "Declarative Config", Hint => Keys."+" (Keys.C));
            if not Modal_On and then View_Changed and then View_Idx <= View_Mode'Pos (View_Mode'Last) then
               V.Current_View := View_Mode'Val (View_Idx);
            end if;
         end if;
      end;

      --  4. Draw Left Sidebar (Zones List + Boundaries Legend).
      Draw_Zones_Sidebar
        (V, C, UI_St, Map, B.Bounds (T, LYT_ZONES_LIST), B.Bounds (T, LYT_BOUNDS_LEGEND), Colors);

      --  5. Draw Center Pane body (Zone Map / Zones Table / Declarative Config).
      Center_R := B.Bounds (T, LYT_CENTER_BODY);
      if not CuBit.UI.Is_Empty (Center_R) then
         if V.Current_View = Floorplan_View then
            CuBit.UI.Draw_Sunken_Box (C, Center_R, Colors.field, Colors);
            V.Last_Canvas_R :=
              (Center_R.x + 2, Center_R.y + 2,
               (if Center_R.w > 4 then Center_R.w - 4 else 1),
               (if Center_R.h > 4 then Center_R.h - 4 else 1));
            Draw_Node_Canvas (V, CuBit.UI.With_Clip (C, V.Last_Canvas_R), Map, V.Last_Canvas_R, Colors);
         elsif V.Current_View = Tree_View then
            Draw_Zones_Table (V, C, UI_St, Map, Center_R, Colors);
         else
            Draw_CCL_Code (V, C, UI_St, Map, Center_R, Colors);
         end if;
      end if;

      --  6. Draw Inspector Memory Bar & Running Apps Well.
      if Sel_OK then
         declare
            Z       : M.Zone_Record renames V.Zones (V.Selected_Idx);
            Frozen  : constant Boolean := M.Is_Frozen (Z);
            Mem_Pct : constant Natural :=
              Natural'Min
                (100,
                 (if Z.Memory_KiB = 0 then 0
                  else Natural'Max (8, Natural (((Z.Memory_KiB / 1_024) * 100) / 512))));
            Bar_R   : constant CuBit.UI.Rect := B.Bounds (T, LYT_MEM_BAR);
         begin
            if not CuBit.UI.Is_Empty (Bar_R) then
               CuBit.UI.Draw_Sunken_Bar
                 (C, Bar_R, Colors, Mem_Pct,
                  (if Frozen then Colors.muted else CuBit.UI.Color (Z.Accent_RGB)),
                  stroked => True);
            end if;
            Draw_Procs_Well (V, C, UI_St, Map, B.Bounds (T, LYT_PROCS_LIST), Colors);
         end;
      end if;

      --  7. Draw Audit Drawer well if open.
      if V.Audit_Open then
         Draw_Audit_Well (V, C, UI_St, Map, B.Bounds (T, LYT_AUDIT_LOG), Colors);
      end if;

      --  8. Quiet Status Bar with raised keycaps.
      declare
         Hints : SL.Line;
         Lead  : constant String := (if V.Notice_Len > 0 then V.Notice (1 .. V.Notice_Len) else "");
         Right : constant String :=
           M.Format_Natural (V.Zone_Count) & (if V.Zone_Count = 1 then " zone" else " zones");
      begin
         SL.Clear (Hints);
         if V.Has_Control then
            SL.Add_Hint (Hints, Keys."+" (Keys.N), "New");
         end if;
         SL.Add_Hint (Hints, Keys."+" (Keys.A), "Audit");
         SL.Add_Hint (Hints, Keys."+" (Keys.D), "Details");
         SL.Add_Hint (Hints, Keys."+" (Keys.F5), "Refresh");
         SL.Draw (C, B.Bounds (T, LYT_STATUS_BAR), Colors, Lead, Hints, Right);
      end;

      --  9. Menubar & Dropdown Popups (drawn after content so popups win hits).
      Menu_R := B.Bounds (T, LYT_MENUBAR);
      declare
         Def : constant Menus.Model := Build_Menu_Model (V);
         PW  : constant Positive := Positive'Max (230, Menus.Required_Width (Def));
      begin
         Menus.Draw (C, Map, V.Menu_St, Def, MENU_ID_BASE, Menu_R, Colors, Popup_Width => PW);
      end;

      --  10. Active Modal Overlay (clears background hit-map so modal owns input exclusively).
      if V.Active_Modal /= No_Modal then
         CuBit.UI.Controls.Clear (Map);
      end if;
      if V.Active_Modal = New_Zone_Modal then
         Render_New_Zone_Modal (V, C, UI_St, Map, Full_R, Colors);
         V.Activate_Help_ID := CuBit.UI.Controls.NO_CONTROL;
      elsif V.Active_Modal = Wipe_Confirm_Modal then
         Render_Wipe_Modal (V, C, UI_St, Map, Full_R, Colors);
      elsif V.Active_Modal = Details_Modal then
         Render_Details_Modal (V, C, UI_St, Map, Full_R, Colors);
      end if;

      --  11. Contextual Help Dialog or Hover Tooltips.
      if MD.Is_Open (V.Help_Dialog) then
         MD.Draw (C, V.Help_Dialog, Full_R, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         Tips.Draw (C, V.Tip_St, V.Tip_Table, Full_R, Colors);
      end if;
   end Render;

end Zones_View;
