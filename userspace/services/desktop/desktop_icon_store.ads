with Interfaces;
with CuBit.CVIF.Codec;
with CuBit.QOI;
with Desktop_Icons;
--  Desktop's native CVIF v1 vector icon store (docs/cvif.md, docs/assets.md):
--  reads Assets/cubit-icons/<version>/applications.cvif once at startup,
--  validates the sorted pack with SPARK-proved CuBit.CVIF.Codec, and
--  rasterizes every Desktop_Icons.Icon_ID at every cached edge into one
--  CuAlloc block (Desktop_Icon_Store.Atlas_Memory). Until Loaded (or if
--  missing/malformed/OOM) every icon draws the built-in Fallback glyph.
package Desktop_Icon_Store with SPARK_Mode, Abstract_State => State,
  Initializes => State
is
   package CC renames CuBit.CVIF.Codec;
   use type Interfaces.Unsigned_32;

   subtype Edge_Index is Desktop_Icons.Edge_Index;
   Atlas_Width  : constant := Desktop_Icons.ATLAS_WIDTH;
   Atlas_Height : constant := Desktop_Icons.ATLAS_HEIGHT;
   Atlas_Pixels : constant := Atlas_Width * Atlas_Height;
   Max_Pack_File_Bytes : constant := 131_072;

   subtype Coordinate is Natural range 0 .. Desktop_Icons.MAX_EDGE - 1;
   subtype Edge_Pixels is Positive range 1 .. Desktop_Icons.MAX_EDGE;

   function Layout_Fits return Boolean is
     (for all E in Edge_Index =>
        Desktop_Icons.Edges (E) <= Desktop_Icons.MAX_EDGE and then
        Desktop_Icons.Columns (E) + Desktop_Icons.Edges (E) <= Atlas_Width);
   pragma Assert (Layout_Fits);

   type Status is (Not_Loaded, Loading, Loaded, Unavailable);
   function Current return Status with Global => State;

   --  The built-in "icon unavailable" glyph at Edge pixels: a light square
   --  with a dark frame, crossed in red. Computed, not stored.
   Glyph_Clear  : constant := 16#0000_0000#;
   Glyph_Frame  : constant := 16#FF5A_5A5A#;
   Glyph_Fill   : constant := 16#FFF2_F2F2#;
   Glyph_Cross  : constant := 16#FFC0_392B#;
   Glyph_Margin : constant := 2;
   function Fallback (Edge : Edge_Pixels; X, Y : Coordinate) return Interfaces.Unsigned_32 is
     (if X < Glyph_Margin or else Y < Glyph_Margin or else
         X + Glyph_Margin >= Edge or else Y + Glyph_Margin >= Edge
      then Glyph_Clear
      elsif X = Glyph_Margin or else Y = Glyph_Margin or else
            X + Glyph_Margin + 1 = Edge or else Y + Glyph_Margin + 1 = Edge
      then Glyph_Frame
      elsif X = Y or else X + Y + 1 = Edge then Glyph_Cross
      else Glyph_Fill);

   function Pixel (Icon : Desktop_Icons.Icon_ID; Edge : Edge_Index; X, Y : Coordinate)
     return Interfaces.Unsigned_32
     with Global => State,
          Pre  => X < Desktop_Icons.Edges (Edge) and then Y < Desktop_Icons.Edges (Edge),
          Post => (if Current /= Loaded then
                     Pixel'Result = Fallback (Desktop_Icons.Edges (Edge), X, Y));

   type Load_Result is record
      Loaded       : Boolean          := False;
      Error        : CC.Decode_Status := CC.OK;
      Missing_Icon : Boolean          := False;
      No_Memory    : Boolean          := False;
      Icon_Count   : Natural          := 0;
   end record;

   procedure Begin_Load
     with Global => (In_Out => State),
          Pre  => Current = Not_Loaded,
          Post => Current in Loading | Unavailable;

   procedure Feed (Input : CuBit.QOI.Byte_Array)
     with Global => (In_Out => State),
          Pre  => Current = Loading,
          Post => Current = Loading;

   function Wants_More return Boolean
     with Global => State, Pre => Current = Loading;

   procedure End_Load (Read_Failed : Boolean; Result : out Load_Result)
     with Global => (In_Out => State),
          Pre  => Current in Loading | Unavailable,
          Post => Current = (if Result.Loaded then Loaded else Unavailable);
end Desktop_Icon_Store;
