with Interfaces;
--  Audited pointer bridge: the application icon raster cache's pixels, one
--  block from CuAlloc (userspace/allocator). Populated once at startup by
--  decoding Assets/cubit-icons/<ver>/applications.cvif and rasterizing each
--  CVIF vector icon natively at every cached edge.
private package Desktop_Icon_Store.Atlas_Memory with SPARK_Mode,
  Abstract_State => (Block with Part_Of => Desktop_Icon_Store.State),
  Initializes => Block
is
   subtype Atlas_Index is Natural range 0 .. Atlas_Pixels - 1;

   function Reserved return Boolean with Global => Block;
   procedure Reserve (Done : out Boolean)
     with Global => (In_Out => Block), Post => Done = Reserved;
   procedure Write (Index : Atlas_Index; Pixel : Interfaces.Unsigned_32)
     with Global => (In_Out => Block),
          Pre    => Reserved,
          Post   => Reserved;
   function Read (Index : Atlas_Index) return Interfaces.Unsigned_32
     with Global => Block;
end Desktop_Icon_Store.Atlas_Memory;
