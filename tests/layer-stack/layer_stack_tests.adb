------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted regression tests for Phase 2 generalized compositor layer stack:
--  total z-order, fail-closed admission allowlist, declarative anchor math,
--  exclusive-edge work area clamping, input pass-through/region hit testing,
--  focus policy, and wire protocol round-trip/rejection checks.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Compositor_Layer_Stack;
with Compositor_Layer_Policy;
with CuBit.Desktop_Protocol;

procedure Layer_Stack_Tests is
   package CLS renames Compositor_Layer_Stack;
   package CLP renames Compositor_Layer_Policy;
   package DP  renames CuBit.Desktop_Protocol;

   use type CLS.Surface_Role, CLS.Admission_Decision, CLS.Rect;
   use type DP.Status_Code, DP.Layer_Role, DP.Layer_Anchor, DP.Layer_Exclusive_Edge,
            DP.Layer_Input_Mode, DP.Layer_Focus_Policy, DP.Layer_Alpha_Mode,
            DP.Surface_Name, DP.Rectangle;

   Failures : Natural := 0;

   procedure Check (Name : String; Condition : Boolean) is
   begin
      if Condition then
         Put_Line ("PASS " & Name);
      else
         Put_Line ("FAIL " & Name);
         Failures := Failures + 1;
      end if;
   end Check;

   --  1. Total Z-order invariants
   procedure Test_Z_Order is
   begin
      Check ("z-order: bottom < window < shell < overlay < popup < ime < assistive",
             CLS.Z_Rank (CLS.Bottom_Layer) < CLS.Z_Rank (CLS.Window_Layer)
             and then CLS.Z_Rank (CLS.Window_Layer) < CLS.Z_Rank (CLS.Shell_Layer)
             and then CLS.Z_Rank (CLS.Shell_Layer) < CLS.Z_Rank (CLS.App_Overlay_Layer)
             and then CLS.Z_Rank (CLS.App_Overlay_Layer) < CLS.Z_Rank (CLS.Shell_Popup_Layer)
             and then CLS.Z_Rank (CLS.Shell_Popup_Layer) < CLS.Z_Rank (CLS.Input_Method_Layer)
             and then CLS.Z_Rank (CLS.Input_Method_Layer) < CLS.Z_Rank (CLS.Assistive_Overlay_Layer));

      --  App overlays are ALWAYS suppressed during lockscreen, trusted modals, or Super+Shift+O
      Check ("visibility: overlay hidden when locked",
             not CLS.Layer_Visible (CLS.App_Overlay_Layer, Locked => True, Trusted_Modal_Open => False,
                                    Overlays_Suppressed => False, Admitted => True));
      Check ("visibility: overlay hidden under trusted modal",
             not CLS.Layer_Visible (CLS.App_Overlay_Layer, Locked => False, Trusted_Modal_Open => True,
                                    Overlays_Suppressed => False, Admitted => True));
      Check ("visibility: overlay hidden when Super+Shift+O suppressed",
             not CLS.Layer_Visible (CLS.App_Overlay_Layer, Locked => False, Trusted_Modal_Open => False,
                                    Overlays_Suppressed => True, Admitted => True));
      Check ("visibility: overlay hidden when unadmitted",
             not CLS.Layer_Visible (CLS.App_Overlay_Layer, Locked => False, Trusted_Modal_Open => False,
                                    Overlays_Suppressed => False, Admitted => False));
      Check ("visibility: admitted overlay visible during normal session",
             CLS.Layer_Visible (CLS.App_Overlay_Layer, Locked => False, Trusted_Modal_Open => False,
                                Overlays_Suppressed => False, Admitted => True));
      Check ("visibility: admitted OSK remains visible on lockscreen",
             CLS.Layer_Visible (CLS.Input_Method_Layer, Locked => True, Trusted_Modal_Open => True,
                                Overlays_Suppressed => True, Admitted => True));
   end Test_Z_Order;

   --  2. Fail-closed admission allowlist
   procedure Test_Admission_Allowlist is
      P : CLP.Policy := CLP.Default_Policy;
      Added : Boolean;
   begin
      --  Default policy admits ZERO external overlays, IME, or assistive providers
      Check ("admission: default denies App_Overlay",
             CLP.Evaluate (P, CLS.App_Overlay_Layer, False, True, "com.discord.client", True)
             = CLS.Deny_Not_Allowlisted);
      Check ("admission: default denies Input_Method",
             CLP.Evaluate (P, CLS.Input_Method_Layer, True, True, "com.cubit.osk", True)
             = CLS.Deny_Not_Allowlisted);
      Check ("admission: default denies Assistive_Overlay",
             CLP.Evaluate (P, CLS.Assistive_Overlay_Layer, True, True, "com.cubit.screenreader", True)
             = CLS.Deny_Not_Allowlisted);
      Check ("admission: Window_Layer always admitted",
             CLP.Evaluate (P, CLS.Window_Layer, False, False, "", True) = CLS.Admit);
      Check ("admission: Shell_Layer requires System_Domain",
             CLP.Evaluate (P, CLS.Shell_Layer, False, True, "com.evil.app", True) = CLS.Deny_Domain
             and then CLP.Evaluate (P, CLS.Shell_Layer, True, True, "com.cubit.desktop", True) = CLS.Admit);

      --  Load allowlist from config string; verify exact-match only (no wildcards)
      CLP.Load_Overlay_Allowlist (P, "com.discord.client, com.cubit.fps-hud; *.evil.org");
      Check ("admission: allowlisted Discord admitted for App_Overlay",
             CLP.Evaluate (P, CLS.App_Overlay_Layer, False, True, "com.discord.client", True) = CLS.Admit);
      Check ("admission: allowlisted overlay still denied for Input_Method",
             CLP.Evaluate (P, CLS.Input_Method_Layer, False, True, "com.discord.client", True)
             = CLS.Deny_Not_Allowlisted);
      Check ("admission: undescribed process always denied even with matching string",
             CLP.Evaluate (P, CLS.App_Overlay_Layer, False, False, "com.discord.client", True)
             = CLS.Deny_Unidentified);
      Check ("admission: wildcard token ignored (fail-closed)",
             not CLP.Is_Overlay_Allowed (P, "*.evil.org")
             and then not CLP.Is_Overlay_Allowed (P, "a.evil.org"));

      --  Structural guard: App_Overlay cannot request Exclusive_Edge
      Check ("structural: App_Overlay cannot claim Exclusive_Edge",
             not CLS.Valid_Config (CLS.App_Overlay_Layer, CLS.Anchor_Top_Left, CLS.Edge_Top, 40,
                                   CLS.Focus_Never, False));
      --  Structural guard: Input_Method MUST use Focus_Never
      Check ("structural: Input_Method must be Focus_Never",
             not CLS.Valid_Config (CLS.Input_Method_Layer, CLS.Anchor_Bottom, CLS.Edge_Bottom, 280,
                                   CLS.Focus_Normal, False)
             and then CLS.Valid_Config (CLS.Input_Method_Layer, CLS.Anchor_Bottom, CLS.Edge_Bottom, 280,
                                        CLS.Focus_Never, False));

      --  Single user-chosen Input_Method and Assistive providers + revoke
      CLP.Set_Input_Method_Provider (P, "  com.cubit.osk  ");
      CLP.Set_Assistive_Provider (P, "com.cubit.screenreader");
      Check ("admission: OSK admitted only as Input_Method",
             CLP.Evaluate (P, CLS.Input_Method_Layer, False, True, "com.cubit.osk", True) = CLS.Admit
             and then CLP.Evaluate (P, CLS.App_Overlay_Layer, False, True, "com.cubit.osk", True)
                      = CLS.Deny_Not_Allowlisted);
      CLP.Revoke_Overlay (P, "com.discord.client");
      Check ("admission: revoked overlay denied immediately",
             CLP.Evaluate (P, CLS.App_Overlay_Layer, False, True, "com.discord.client", True)
             = CLS.Deny_Not_Allowlisted);
      CLP.Admit_Overlay (P, "com.cubit.pip", Added);
      Check ("admission: Admit_Overlay adds exact identity",
             Added and then CLP.Is_Overlay_Allowed (P, "com.cubit.pip"));
   end Test_Admission_Allowlist;

   --  3. Declarative placement & exclusive edge
   procedure Test_Placement_And_Exclusive_Edge is
      Screen_4K : constant CLS.Rect := (0, 0, 1920, 1040); --  4K @ 2x logical work area
      Win_Rect  : constant CLS.Rect := (200, 120, 800, 600);
      R         : CLS.Rect;
      Work      : CLS.Rect;
   begin
      R := CLS.Place_Layer (Screen_4K, CLS.Empty_Rect, False, CLS.Anchor_Top_Right, (0, 16, 20, 0), 260, 140);
      Check ("place: Top_Right with margins", R = (1640, 16, 260, 140));

      R := CLS.Place_Layer (Screen_4K, CLS.Empty_Rect, False, CLS.Anchor_Bottom, (0, 0, 0, 0), 1920, 280);
      Check ("place: Bottom OSK bar", R = (0, 760, 1920, 280));

      R := CLS.Place_Layer (Screen_4K, Win_Rect, True, CLS.Anchor_Attach_Window, (12, 36, 0, 0), 220, 100);
      Check ("place: Attach_Window tracks parent window", R = (212, 156, 220, 100));

      --  Oversized exclusive edge cannot collapse work area below Minimum_Work_Area
      Work := CLS.Subtract_Exclusive_Edge (Screen_4K, CLS.Edge_Bottom, 1000);
      Check ("exclusive-edge: retains Minimum_Work_Area floor",
             Work = (0, 0, 1920, CLS.Minimum_Work_Area));
   end Test_Placement_And_Exclusive_Edge;

   --  4. Input routing & focus policy
   procedure Test_Input_Routing is
      HUD     : constant CLS.Rect := (1640, 16, 260, 140);
      Regions : CLS.Input_Region_Array := CLS.Empty_Regions;
   begin
      Regions (1) := (210, 10, 40, 28); --  mute button corner inside HUD
      Check ("input: Pass_Through never hits",
             not CLS.Point_Hits_Layer (HUD, CLS.Input_Pass_Through, Regions, 1, 1660, 30));
      Check ("input: Regions hits inside declared button",
             CLS.Point_Hits_Layer (HUD, CLS.Input_Regions, Regions, 1, 1860, 30));
      Check ("input: Regions passes through outside declared button",
             not CLS.Point_Hits_Layer (HUD, CLS.Input_Regions, Regions, 1, 1660, 30));
      Check ("focus: Focus_Never does not steal focus",
             not CLS.Should_Focus_On_Click (CLS.Focus_Never)
             and then CLS.Should_Focus_On_Click (CLS.Focus_On_Demand));
   end Test_Input_Routing;

   --  5. Wire protocol encode/decode round-trip & malformed rejection
   procedure Test_Protocol is
      Req : constant DP.Layer_Config_Request :=
        (Surface => 42, Role => DP.Layer_App_Overlay, Anchor => DP.Anchor_Top_Left,
         Exclusive_Edge => DP.Edge_None, Exclusive_Thickness => 0,
         Input_Mode => DP.Input_Regions, Focus_Policy => DP.Focus_Never,
         Alpha_Mode => DP.Alpha_Straight,
         Margin_Left => 16, Margin_Top => 12, Margin_Right => 0, Margin_Bottom => 0,
         Attach_Surface => 0);
      Wire : constant DP.Wire_Message := DP.Encode_Layer_Config (Req);
      Dec  : constant DP.Layer_Config_Decoding := DP.Decode_Layer_Config (Wire);
      Bad_Wire : DP.Wire_Message := Wire;

      Reg_Req  : constant DP.Input_Region_Request :=
        (Surface => 42, Index => 0, Count => 1, Area => (210, 10, 40, 28));
      Reg_Wire : constant DP.Wire_Message := DP.Encode_Input_Region (Reg_Req);
      Reg_Dec  : constant DP.Input_Region_Decoding := DP.Decode_Input_Region (Reg_Wire);

      Res_Wire : constant DP.Wire_Message :=
        DP.Encode_Layer_Config_Result ((DP.Success, (16, 12, 260, 140), 7));
      Res_Dec  : constant DP.Layer_Config_Result := DP.Decode_Layer_Config_Result (Res_Wire);
   begin
      Check ("wire: Configure_Layer round-trip",
             Dec.Valid
             and then Dec.Value.Surface = 42
             and then Dec.Value.Role = DP.Layer_App_Overlay
             and then Dec.Value.Anchor = DP.Anchor_Top_Left
             and then Dec.Value.Input_Mode = DP.Input_Regions
             and then Dec.Value.Focus_Policy = DP.Focus_Never
             and then Dec.Value.Alpha_Mode = DP.Alpha_Straight
             and then Dec.Value.Margin_Left = 16
             and then Dec.Value.Margin_Top = 12);

      --  Non-zero reserved upper bits MUST be rejected
      Bad_Wire.Words (1) := Bad_Wire.Words (1) or Shift_Left (Unsigned_64'(1), 32);
      Check ("wire: Configure_Layer rejects non-zero reserved bits",
             not DP.Decode_Layer_Config (Bad_Wire).Valid);

      Check ("wire: Configure_Layer_Result round-trip",
             Res_Dec.Status = DP.Success
             and then Res_Dec.Area = (16, 12, 260, 140)
             and then Res_Dec.Serial = 7);

      Check ("wire: Set_Input_Regions round-trip",
             Reg_Dec.Valid
             and then Reg_Dec.Value.Surface = 42
             and then Reg_Dec.Value.Index = 0
             and then Reg_Dec.Value.Count = 1
             and then Reg_Dec.Value.Area = (210, 10, 40, 28));
   end Test_Protocol;

begin
   Test_Z_Order;
   Test_Admission_Allowlist;
   Test_Placement_And_Exclusive_Edge;
   Test_Input_Routing;
   Test_Protocol;
   if Failures = 0 then
      Put_Line ("layer-stack: all passed");
   else
      Put_Line ("layer-stack: FAILED" & Natural'Image (Failures));
      raise Program_Error;
   end if;
end Layer_Stack_Tests;
