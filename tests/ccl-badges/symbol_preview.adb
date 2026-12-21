--  Hosted drawing example. This paints sample data and never talks to hardware.
with Ada.Command_Line;
with Ada.Streams; use Ada.Streams;
with Ada.Streams.Stream_IO;
with Interfaces; use Interfaces;
with CuBit.CVIF.Codec;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Node_Graphs;
with CuBit.UI.State;
with CuBit.UI.Symbols;

procedure Symbol_Preview is
   package IO renames Ada.Streams.Stream_IO;
   package Codec renames CuBit.CVIF.Codec;
   package I renames CuBit.UI.Icons;
   package G renames CuBit.UI.Node_Graphs;
   use type Codec.Decode_Status;
   Width : constant := 820;
   Height : constant := 374;
   Pixels : aliased array (0 .. Width * Height - 1) of Color := [others => 0];
   C : constant Canvas := (addr => Pixels'Address, width => Width, height => Height,
                           pitch => Width * 4, others => <>);
   All_Pixels : constant Rect := (0, 0, Width, Height);
   T : constant Theme := CuBit_Alloy;
   D : constant Theme := CuBit_Alloy_Dark;
   St : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Pack : Codec.Pack_View;
   Status : Codec.Decode_Status;
   type Symbol is (Reader, Fingerprint, Card, Lock, Door, Key);
   type Set_Of_Icons is array (Symbol) of I.Icon_Object (48);
   Art : Set_Of_Icons;
   Table : constant Rect := (16, 68, Width - 32, 134);
   Columns : constant Table_Column_Layout := (50, 360, 8);
   Region : constant Table_Regions := Layout_Table (Table);
   Graph : constant Rect := (0, 218, Width, Height - 218);
   V : constant G.Viewport := (others => <>);
   M : array (1 .. 3) of G.Node_Metrics;

   procedure Load (Item : Symbol; Name : String) is
      Found : Boolean;
   begin
      I.Load_From_Pack_Name (Art (Item), CuBit.UI.Symbols.Bytes, Pack, Name, Found, Status);
      pragma Assert (Found and Status = Codec.OK);
   end Load;

   procedure Action (Id : Positive; Item : Symbol; Label : String) is
      Result : Widget_Result;
   begin
      I.Icon_Button (C, St, Controls, Id, (16 + 199 * (Id - 1), 14, 191, 40),
                     All_Pixels, T, Art (Item), Result, Label, 24, Use_Tint => False);
   end Action;

   procedure Row (N : Natural; Item : Symbol; Name, Detail : String) is
      H : constant Natural := Region.Rows.h / 3;
      R : constant Rect := (Region.Rows.x, Region.Rows.y + N*H, Region.Rows.w, H);
   begin
      Draw_Table_Row (C, R, T, False, False, "", Name, Detail, Columns);
      I.Draw_Icon (C, (R.x + 11, R.y + (H - 20)/2, 20, 20), Art (Item));
   end Row;

   procedure Node
     (N : Positive; Item : Symbol; Tone : G.Node_Tone; Glyph : G.Node_Icon;
      Title, Detail : String)
   is
      B : Rect;
   begin
      G.Draw_Node_Container (C, Graph, V, 22 + (N-1)*280, 28, 216, 100, Tone,
                             Glyph, "", Title, "", D, Metrics => M (N));
      pragma Assert (M (N).Visible);
      B := M (N).Body_Area;
      I.Draw_Icon (M (N).Node_Canvas, (B.x + 2, B.y + (B.h-40)/2, 40, 40), Art (Item));
      Draw_UI_Text_Transparent (M (N).Node_Canvas, B.x + 52, B.y + (B.h-20)/2, Detail, D.text);
   end Node;
   F : IO.File_Type;
   RGB : Stream_Element_Array (1 .. Width * Height * 3);
   Pos : Stream_Element_Offset := 1;
begin
   Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
   pragma Assert (Status = Codec.OK);
   Load (Reader, "fp-reader");
   Load (Fingerprint, "fingerprint");
   Load (Card, "access-card");
   Load (Lock, "lock");
   Load (Door, "door-open");
   Load (Key, "key");
   Fill_Rect (C, All_Pixels, T.panel);
   CuBit.UI.Controls.Clear (Controls);
   CuBit.UI.State.Begin_Frame (St);
   Action (1, Fingerprint, "Verify fingerprint");
   Action (2, Card, "Read card");
   Action (3, Key, "Issue key");
   Action (4, Lock, "Lock door");
   CuBit.UI.State.Finish_Frame (St);
   Draw_Table_Viewport (C, Table, T);
   Draw_Table_Header (C, Region.Header, T, "", "Device", "Status", Columns);
   Row (0, Reader, "Fingerprint reader", "Online");
   Row (1, Card, "Card reader", "Waiting for card");
   Row (2, Lock, "Workshop door", "Locked");
   G.Draw_Background (C, Graph, V, D.desktop, D.panel, D.edge);
   Node (1, Reader, G.Tone_Input, G.Icon_Input, "Input", "Reader 01");
   Node (2, Fingerprint, G.Tone_Stream, G.Icon_Process, "Verification", "Match print");
   Node (3, Door, G.Tone_Live, G.Icon_Lock, "Action", "Unlock door");
   for N in 1 .. 2 loop
      G.Draw_Bezier_Wire (C, Graph, M (N).Out_Port_X, M (N).Out_Port_Y,
                          M (N+1).In_Port_X, M (N+1).In_Port_Y, D.good);
   end loop;
   for P of Pixels loop
      RGB (Pos) := Stream_Element (Shift_Right (P, 16) and 255);
      RGB (Pos+1) := Stream_Element (Shift_Right (P, 8) and 255);
      RGB (Pos+2) := Stream_Element (P and 255);
      Pos := Pos+3;
   end loop;
   IO.Create (F, IO.Out_File, Ada.Command_Line.Argument (1));
   String'Write (IO.Stream (F), "P6" & ASCII.LF & Width'Image & Height'Image & ASCII.LF & "255" & ASCII.LF);
   IO.Write (F, RGB);
   IO.Close (F);
end Symbol_Preview;
