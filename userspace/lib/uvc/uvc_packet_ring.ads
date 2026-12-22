------------------------------------------------------------------------------
--  CuBit Pure-SPARK Zero-Copy UVC Isochronous Packet Ring
--
--  Shared-memory single-producer (xhci.drv) / single-consumer (camera.svc)
--  ring of USB Video Class Isochronous IN packets (up to 3072 B each for
--  High-Speed 3x1024 B/microframe bursts), built on SPARK-proved
--  CuBit.Slot_Rings.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Slot_Rings;

package UVC_Packet_Ring with
   SPARK_Mode => On
is
   Slot_Bits        : constant := 5;               --  32 slots
   Slot_Count       : constant := 2 ** Slot_Bits;
   Max_Packet_Bytes : constant := 3_072;           --  HS 3 x 1024 B/microframe

   Ring_Magic   : constant Unsigned_32 := 16#5556_4352#;  --  "UVCR"
   Ring_Version : constant Unsigned_32 := 1;

   subtype Packet_Length is Natural range 0 .. Max_Packet_Bytes;
   type Packet_Payload is array (0 .. Max_Packet_Bytes - 1) of Unsigned_8
     with Convention => C;

   type Video_Packet is record
      Sequence   : Unsigned_64 := 0;
      Generation : Unsigned_64 := 0;
      Length     : Unsigned_32 := 0;
      Flags      : Unsigned_32 := 0;
      Data       : Packet_Payload := [others => 0];
   end record
     with Convention => C;

   package Packet_Rings is new CuBit.Slot_Rings
     (Element   => Video_Packet,
      Slot_Bits => Slot_Bits);

   type Ring_Header is record
      Magic      : Unsigned_32 := 0;
      Version    : Unsigned_32 := 0;
      Produced   : Unsigned_32 := 0;
      Consumed   : Unsigned_32 := 0;
      Generation : Unsigned_64 := 0;
      Active     : Unsigned_32 := 0;
      Overruns   : Unsigned_32 := 0;
      Reserved_1 : Unsigned_64 := 0;
      Reserved_2 : Unsigned_64 := 0;
      Reserved_3 : Unsigned_64 := 0;
      Reserved_4 : Unsigned_64 := 0;
   end record
     with Convention => C, Size => 64 * 8;

   type Shared_Ring is record
      Header : Ring_Header;
      Slots  : Packet_Rings.Ring;
   end record
     with Convention => C;

   --  32 slots * 3096 bytes + 64 bytes header = 99,136 bytes -> 25 pages (102,400 B).
   Ring_Pages : constant := 25;
   Ring_Bytes : constant := Ring_Pages * 4_096;
   pragma Compile_Time_Error
     (Shared_Ring'Size / 8 > Ring_Bytes,
      "UVC_Packet_Ring.Shared_Ring must fit within Ring_Pages");

   procedure Initialize_Header
     (Header     : out Ring_Header;
      Generation : Unsigned_64)
   with Post =>
     Header.Magic = Ring_Magic
     and then Header.Version = Ring_Version
     and then Header.Produced = 0
     and then Header.Consumed = 0
     and then Header.Generation = Generation
     and then Header.Active = 1
     and then Header.Overruns = 0;

   procedure Mark_Inactive (Ring : in out Shared_Ring)
   with Post => Ring.Header.Active = 0;

   function Is_Active (Ring : Shared_Ring) return Boolean;

   procedure Try_Push
     (State  : in out Packet_Rings.Producer;
      Ring   : in out Shared_Ring;
      Packet : Video_Packet;
      Pushed : out Boolean);

   procedure Try_Take
     (State  : in out Packet_Rings.Consumer;
      Ring   : in out Shared_Ring;
      Packet : out Video_Packet;
      Taken  : out Boolean);

   --  Safe extraction of packet byte length bounded to Max_Packet_Bytes.
   function Safe_Length (Packet : Video_Packet) return Packet_Length is
     (if Packet.Length > Unsigned_32 (Max_Packet_Bytes)
      then Max_Packet_Bytes
      else Packet_Length (Packet.Length));
end UVC_Packet_Ring;
