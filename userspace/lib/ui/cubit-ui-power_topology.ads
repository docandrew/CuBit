------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Native CuBit.UI interactive power-topology widget: 3D beveled source/host
--  cards connected by color-coded directional power-flow buses, with mouse
--  hit-testing, retained control registration, and arrow-key navigation.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Controls;
with CuBit.UI.Icons;

package CuBit.UI.Power_Topology is

   Maximum_Nodes : constant := 16;
   Maximum_Edges : constant := 32;
   Text_Capacity : constant := 48;

   subtype Node_Count is Natural range 0 .. Maximum_Nodes;
   subtype Node_Index is Positive range 1 .. Maximum_Nodes;
   subtype Edge_Count is Natural range 0 .. Maximum_Edges;
   subtype Edge_Index is Positive range 1 .. Maximum_Edges;
   subtype Column_Index is Positive range 1 .. 4;
   subtype Text_Length is Natural range 0 .. Text_Capacity;

   type Node_Kind is
     (Utility_Mains,
      Generator,
      Transfer_Switch,
      UPS,
      PDU,
      AC_Adapter,
      PSU,
      Internal_Battery,
      External_Battery,
      Host);

   type Icon_Object_Access is access all CuBit.UI.Icons.Icon_Object;
   type Node_Icon_Lookup is access function (Kind : Node_Kind) return Icon_Object_Access;

   type Flow_State is
     (Online,
      Charging,
      On_Battery,
      Critical,
      Offline,
      Stale,
      Unknown);

   type Label_Text is record
      Length : Text_Length := 0;
      Data   : String (1 .. Text_Capacity) := [others => ' '];
   end record;

   function Make_Text (Value : String) return Label_Text;
   function Image (Value : Label_Text) return String is
     (Value.Data (1 .. Value.Length));

   type Topology_Node is record
      Kind          : Node_Kind := Host;
      State         : Flow_State := Unknown;
      Column        : Column_Index := 1;
      Source_Index  : Natural := 0;
      Title         : Label_Text;
      Subtitle      : Label_Text;
      Has_Meter     : Boolean := False;
      Meter_Percent : Natural range 0 .. 100 := 0;
      Meter_Label   : Label_Text;
   end record;

   type Topology_Edge is record
      From  : Node_Index := 1;
      To    : Node_Index := 1;
      State : Flow_State := Unknown;
   end record;

   type Node_Array is array (Node_Index) of Topology_Node;
   type Edge_Array is array (Edge_Index) of Topology_Edge;
   type Node_Rects is array (Node_Index) of CuBit.UI.Rect;

   type Topology_Graph is record
      Nodes      : Node_Array;
      Node_Total : Node_Count := 0;
      Edges      : Edge_Array;
      Edge_Total : Edge_Count := 0;
   end record;

   procedure Clear (Graph : out Topology_Graph);

   procedure Add_Node
     (Graph : in out Topology_Graph;
      Node  : Topology_Node;
      Index : out Natural);

   procedure Add_Edge
     (Graph : in out Topology_Graph;
      From  : Node_Index;
      To    : Node_Index;
      State : Flow_State);

   function Kind_Label (Kind : Node_Kind) return String;
   function State_Label (State : Flow_State) return String;

   procedure Compute_Layout
     (Graph  : Topology_Graph;
      Bounds : CuBit.UI.Rect;
      Rects  : out Node_Rects);

   procedure Draw
     (C        : CuBit.UI.Canvas;
      Bounds   : CuBit.UI.Rect;
      Colors   : CuBit.UI.Theme;
      Graph    : Topology_Graph;
      Selected : Natural;
      Hovered  : Natural;
      Focused  : Boolean;
      Rects    : out Node_Rects;
      Icons    : Node_Icon_Lookup := null);

   procedure Register_Controls
     (Controls : in out CuBit.UI.Controls.Control_Map;
      Base_Id  : CuBit.UI.Controls.Control_ID;
      Bounds   : CuBit.UI.Rect;
      Graph    : Topology_Graph;
      Rects    : Node_Rects);

   function Hit_Node
     (Graph : Topology_Graph;
      Rects : Node_Rects;
      X, Y  : Natural) return Natural;

   function Next_Node
     (Graph     : Topology_Graph;
      Rects     : Node_Rects;
      Current   : Natural;
      Direction : CuBit.UI.Arrow_Direction) return Natural;

end CuBit.UI.Power_Topology;
