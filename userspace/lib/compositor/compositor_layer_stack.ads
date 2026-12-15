------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK compositor layer stack: fixed total z-order, declarative anchor
--  placement, exclusive-edge work-area calculation, input-region hit-testing,
--  and fail-closed admission policy for overlay/IME/assistive surfaces.
------------------------------------------------------------------------------
pragma Ada_2022;

package Compositor_Layer_Stack with SPARK_Mode, Pure is
   subtype Coordinate is Natural range 0 .. 65_535;
   subtype Extent is Natural range 0 .. 65_535;
   subtype Margin_Distance is Natural range 0 .. 4_096;
   subtype Exclusive_Thickness is Natural range 0 .. 1_024;

   --  Minimum logical work-area size retained even if Shell/Input_Method
   --  layers declare large exclusive edges, preventing work-area collapse.
   Minimum_Work_Area : constant := 240;

   type Rect is record
      X, Y : Coordinate := 0;
      W, H : Extent := 0;
   end record;

   Empty_Rect : constant Rect := (0, 0, 0, 0);

   function Is_Empty (R : Rect) return Boolean is
     (R.W = 0 or else R.H = 0);

   --  Total z-order for external client surfaces (bottom to top).
   --  Internal Desktop Trusted_Modal and Lock_Screen layers are NOT members
   --  of this IPC-accessible enum and always sit strictly above App_Overlay.
   type Surface_Role is
     (Window_Layer,
      Bottom_Layer,
      Shell_Layer,
      App_Overlay_Layer,
      Shell_Popup_Layer,
      Input_Method_Layer,
      Assistive_Overlay_Layer);

   for Surface_Role use
     (Window_Layer            => 0,
      Bottom_Layer            => 1,
      Shell_Layer             => 2,
      App_Overlay_Layer       => 3,
      Shell_Popup_Layer       => 4,
      Input_Method_Layer      => 5,
      Assistive_Overlay_Layer => 6);

   --  Explicit stacking rank (higher draws on top).
   function Z_Rank (Role : Surface_Role) return Natural is
     (case Role is
         when Bottom_Layer            => 1,
         when Window_Layer            => 2,
         when Shell_Layer             => 3,
         when App_Overlay_Layer       => 4,
         when Shell_Popup_Layer       => 5,
         when Input_Method_Layer      => 6,
         when Assistive_Overlay_Layer => 7);

   --  Whether a role may ever reserve an exclusive edge (shrinking window
   --  work area). App overlays can NEVER steal screen work area.
   function Allows_Exclusive_Edge (Role : Surface_Role) return Boolean is
     (Role in Shell_Layer | Input_Method_Layer);

   --  Whether a role is automatically suppressed while a trusted modal
   --  (Shutdown, Seat Greeter, OS Seal, Authority, Agent Consent) or the
   --  user's overlay kill-switch is active.
   function Suppressed_By_Trusted_UI (Role : Surface_Role) return Boolean is
     (Role in Bottom_Layer | App_Overlay_Layer);

   function Layer_Visible
     (Role                : Surface_Role;
      Locked              : Boolean;
      Trusted_Modal_Open  : Boolean;
      Overlays_Suppressed : Boolean;
      Admitted            : Boolean) return Boolean
   is
     (if Role = Window_Layer then not Locked
      elsif not Admitted then False
      elsif Locked then Role in Input_Method_Layer | Assistive_Overlay_Layer
      elsif Suppressed_By_Trusted_UI (Role) then
        not Trusted_Modal_Open and then not Overlays_Suppressed
      else True)
     with Post =>
       (if Role = App_Overlay_Layer and then (Locked or Trusted_Modal_Open or Overlays_Suppressed or not Admitted)
        then not Layer_Visible'Result);

   --  Declarative placement relative to the output/work area or an attached
   --  parent window, avoiding raw screen coordinates across HiDPI/hotplug.
   type Anchor_Kind is
     (Anchor_Free,
      Anchor_Top_Left,
      Anchor_Top,
      Anchor_Top_Right,
      Anchor_Left,
      Anchor_Center,
      Anchor_Right,
      Anchor_Bottom_Left,
      Anchor_Bottom,
      Anchor_Bottom_Right,
      Anchor_Attach_Window);

   for Anchor_Kind use
     (Anchor_Free          => 0,
      Anchor_Top_Left      => 1,
      Anchor_Top           => 2,
      Anchor_Top_Right     => 3,
      Anchor_Left          => 4,
      Anchor_Center        => 5,
      Anchor_Right         => 6,
      Anchor_Bottom_Left   => 7,
      Anchor_Bottom        => 8,
      Anchor_Bottom_Right  => 9,
      Anchor_Attach_Window => 10);

   type Margins is record
      Left, Top, Right, Bottom : Margin_Distance := 0;
   end record;

   Zero_Margins : constant Margins := (0, 0, 0, 0);

   type Exclusive_Edge is
     (Edge_None, Edge_Top, Edge_Bottom, Edge_Left, Edge_Right);

   for Exclusive_Edge use
     (Edge_None   => 0,
      Edge_Top    => 1,
      Edge_Bottom => 2,
      Edge_Left   => 3,
      Edge_Right  => 4);

   type Input_Mode is
     (Input_Interactive, Input_Pass_Through, Input_Regions);

   for Input_Mode use
     (Input_Interactive  => 0,
      Input_Pass_Through => 1,
      Input_Regions      => 2);

   type Focus_Policy is
     (Focus_Normal, Focus_Never, Focus_On_Demand);

   for Focus_Policy use
     (Focus_Normal    => 0,
      Focus_Never     => 1,
      Focus_On_Demand => 2);

   type Alpha_Mode is (Alpha_Opaque, Alpha_Straight);

   for Alpha_Mode use
     (Alpha_Opaque   => 0,
      Alpha_Straight => 1);

   Max_Input_Regions : constant := 8;
   subtype Region_Count is Natural range 0 .. Max_Input_Regions;
   subtype Region_Index is Positive range 1 .. Max_Input_Regions;
   type Input_Region_Array is array (Region_Index) of Rect;

   Empty_Regions : constant Input_Region_Array := [others => (0, 0, 0, 0)];

   --  Role-level structural validation before admission checks.
   function Valid_Config
     (Role            : Surface_Role;
      Anchor          : Anchor_Kind;
      Edge            : Exclusive_Edge;
      Thickness       : Exclusive_Thickness;
      Focus           : Focus_Policy;
      Has_Attach_ID   : Boolean) return Boolean
   is
     ((if Edge /= Edge_None then Allows_Exclusive_Edge (Role) and then Thickness > 0
       else Thickness = 0)
      and then (if Anchor = Anchor_Attach_Window then Has_Attach_ID else not Has_Attach_ID)
      and then (if Role = Input_Method_Layer then Focus = Focus_Never else True)
      and then (if Role = Assistive_Overlay_Layer then Focus = Focus_Never else True));

   --  Admission check: fail-closed unless caller's role is standard Window,
   --  System_Domain for Shell/Shell_Popup, or explicitly allowlisted for the
   --  requested privileged role with an authenticated manifest identity.
   type Admission_Decision is (Admit, Deny_Unidentified, Deny_Not_Allowlisted, Deny_Domain, Deny_Invalid);

   function Evaluate_Admission
     (Role              : Surface_Role;
      Is_System_Domain  : Boolean;
      Has_Identity      : Boolean;
      Allow_Overlay     : Boolean;
      Allow_Input_Meth  : Boolean;
      Allow_Assistive   : Boolean;
      Config_Valid      : Boolean) return Admission_Decision
   is
     (if not Config_Valid then Deny_Invalid
      elsif Role = Window_Layer then Admit
      elsif Role in Shell_Layer | Shell_Popup_Layer then
        (if Is_System_Domain then Admit else Deny_Domain)
      elsif not Has_Identity then Deny_Unidentified
      elsif Role in Bottom_Layer | App_Overlay_Layer then
        (if Allow_Overlay then Admit else Deny_Not_Allowlisted)
      elsif Role = Input_Method_Layer then
        (if Allow_Input_Meth then Admit else Deny_Not_Allowlisted)
      else
        (if Allow_Assistive then Admit else Deny_Not_Allowlisted))
     with Post =>
       (if not Config_Valid then Evaluate_Admission'Result = Deny_Invalid)
       and then (if Role in Bottom_Layer | App_Overlay_Layer and then (not Has_Identity or not Allow_Overlay)
                 then Evaluate_Admission'Result /= Admit)
       and then (if Role = Input_Method_Layer and then (not Has_Identity or not Allow_Input_Meth)
                 then Evaluate_Admission'Result /= Admit)
       and then (if Role = Assistive_Overlay_Layer and then (not Has_Identity or not Allow_Assistive)
                 then Evaluate_Admission'Result /= Admit)
       and then (if Role in Shell_Layer | Shell_Popup_Layer and then not Is_System_Domain
                 then Evaluate_Admission'Result /= Admit);

   --  Shrink Work_Area by an admitted exclusive edge while always retaining
   --  at least Minimum_Work_Area (when Work_Area itself is at least that big).
   function Subtract_Exclusive_Edge
     (Area      : Rect;
      Edge      : Exclusive_Edge;
      Thickness : Exclusive_Thickness) return Rect
     with
       Pre =>
         Natural (Area.X) + Natural (Area.W) <= Natural (Coordinate'Last)
         and then Natural (Area.Y) + Natural (Area.H) <= Natural (Coordinate'Last),
       Post =>
         Subtract_Exclusive_Edge'Result.X >= Area.X
         and then Subtract_Exclusive_Edge'Result.Y >= Area.Y
         and then Natural (Subtract_Exclusive_Edge'Result.X) + Natural (Subtract_Exclusive_Edge'Result.W)
                  <= Natural (Area.X) + Natural (Area.W)
         and then Natural (Subtract_Exclusive_Edge'Result.Y) + Natural (Subtract_Exclusive_Edge'Result.H)
                  <= Natural (Area.Y) + Natural (Area.H);

   --  Compute a layer's logical screen rectangle from its declarative anchor
   --  and margins. Guaranteed to fit within Bounds.
   function Place_Layer
     (Bounds       : Rect;
      Attached     : Rect;
      Has_Attached : Boolean;
      Anchor       : Anchor_Kind;
      Margin       : Margins;
      Req_W, Req_H : Extent) return Rect
     with
       Pre =>
         Natural (Bounds.X) + Natural (Bounds.W) <= Natural (Coordinate'Last)
         and then Natural (Bounds.Y) + Natural (Bounds.H) <= Natural (Coordinate'Last)
         and then Natural (Attached.X) + Natural (Attached.W) <= Natural (Coordinate'Last)
         and then Natural (Attached.Y) + Natural (Attached.H) <= Natural (Coordinate'Last),
       Post =>
         (Is_Empty (Place_Layer'Result)
          or else (Place_Layer'Result.X >= Bounds.X
                   and then Place_Layer'Result.Y >= Bounds.Y
                   and then Natural (Place_Layer'Result.X) + Natural (Place_Layer'Result.W)
                            <= Natural (Bounds.X) + Natural (Bounds.W)
                   and then Natural (Place_Layer'Result.Y) + Natural (Place_Layer'Result.H)
                            <= Natural (Bounds.Y) + Natural (Bounds.H)));

   --  Whether pointer coordinate (PX, PY) hits a surface given its bounds,
   --  Input_Mode, and optional local interactive hit regions.
   function Point_Hits_Layer
     (Bounds       : Rect;
      Mode         : Input_Mode;
      Regions      : Input_Region_Array;
      Count        : Region_Count;
      PX, PY       : Coordinate) return Boolean
     with
       Post =>
         (if Is_Empty (Bounds) or else Mode = Input_Pass_Through
          then not Point_Hits_Layer'Result);

   --  Whether clicking a surface should transfer keyboard focus to it.
   function Should_Focus_On_Click (Policy : Focus_Policy) return Boolean is
     (Policy /= Focus_Never);
end Compositor_Layer_Stack;
