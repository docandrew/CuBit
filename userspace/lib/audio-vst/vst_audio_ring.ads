------------------------------------------------------------------------------
--  CuBit Real-Time Zero-Copy VST Audio Slot Ring
--
--  Fixed-slot shared-memory ring of 64-frame (1.33 ms @ 48 kHz) stereo S16LE
--  audio blocks built directly on SPARK-proved CuBit.Slot_Rings. Fits inside
--  2 pages (8 KiB) of CAP_MEMORY shared directly between adjacent VST plugin
--  processes, with zero host involvement on the audio data plane.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Slot_Rings;

package VST_Audio_Ring with
   SPARK_Mode => On
is
   Sample_Rate_Hz : constant := 48_000;
   Channels       : constant := 2;
   Block_Frames   : constant := 64;        --  1.333 ms per RT audio block
   Block_Samples  : constant := Block_Frames * Channels;

   Slot_Bits      : constant := 5;         --  32 slots = 42.7 ms capacity
   Slot_Count     : constant := 2 ** Slot_Bits;

   --  End-to-end backpressure target watermarks (in 64-frame / 1.33 ms blocks):
   --    * With SCHED-001 real-time reservations on all VST audio threads,
   --      plugin-to-plugin rings stay tight (2 blocks = 2.67 ms per hop),
   --      while mixer.svc keeps 6 blocks (8.0 ms; 4 pulled per 5.33 ms HDA
   --      period + 2 blocks cushion) and primes at 4 blocks (5.33 ms).
   Default_Plugin_Depth   : constant Unsigned_64 := 2;
   Mixer_Sink_Depth       : constant Unsigned_64 := 6;
   Mixer_Prebuffer_Blocks : constant Natural := 4;

   Ring_Magic     : constant Unsigned_32 := 16#5653_5452#;  --  "VSTR"
   Ring_Version   : constant Unsigned_32 := 1;

   Flag_Active    : constant Unsigned_32 := 1;
   Flag_Impulse   : constant Unsigned_32 := 2;

   type Stereo_Samples is array (0 .. Block_Samples - 1) of Integer_16
     with Convention => C;

   type Audio_Block is record
      Sequence     : Unsigned_64 := 0;
      Produced_TSC : Unsigned_64 := 0;
      Generation   : Unsigned_64 := 0;
      Frame_Count  : Unsigned_32 := Block_Frames;
      Flags        : Unsigned_32 := 0;
      Samples      : Stereo_Samples := [others => 0];
   end record
     with Convention => C;

   package Block_Rings is new CuBit.Slot_Rings
     (Element   => Audio_Block,
      Slot_Bits => Slot_Bits);

   type Ring_Header is record
      Magic        : Unsigned_32 := 0;
      Version      : Unsigned_32 := 0;
      Produced     : Unsigned_32 := 0;
      Consumed     : Unsigned_32 := 0;
      Generation   : Unsigned_64 := 0;
      Active       : Unsigned_32 := 0;
      Overruns     : Unsigned_32 := 0;
      Target_Depth : Unsigned_64 := 0;
      Reserved_1   : Unsigned_64 := 0;
      Reserved_2   : Unsigned_64 := 0;
      Reserved_3   : Unsigned_64 := 0;
   end record
     with Convention => C, Size => 64 * 8;

   type Shared_Ring is record
      Header : Ring_Header;
      Slots  : Block_Rings.Ring;
   end record
     with Convention => C;

   Ring_Pages : constant := 4;
   Ring_Bytes : constant := Ring_Pages * 4_096;
   pragma Compile_Time_Error
     (Shared_Ring'Size / 8 > Ring_Bytes,
      "VST_Audio_Ring.Shared_Ring must fit within Ring_Pages");

   --  Initialize a freshly mapped Shared_Ring header before splicing.
   procedure Initialize_Header
     (Header       : out Ring_Header;
      Generation   : Unsigned_64;
      Target_Depth : Unsigned_64 := Default_Plugin_Depth)
   with Post => Header.Magic = Ring_Magic
                and then Header.Version = Ring_Version
                and then Header.Produced = 0
                and then Header.Consumed = 0
                and then Header.Generation = Generation
                and then Header.Active = 1
                and then Header.Overruns = 0
                and then Header.Target_Depth = Target_Depth;

   --  Refresh producer's view of peer Consumed and return how many blocks are
   --  currently queued in Ring (0 .. Slot_Count) for clock-locked backpressure.
   procedure Peek_Queued
     (State  : in out Block_Rings.Producer;
      Ring   : Shared_Ring;
      Queued : out Natural)
   with Post => Queued <= Slot_Count;

   --  Consumer-side graceful retirement: marks Ring.Header.Active := 0 with
   --  release semantics before unmapping so the upstream producer immediately
   --  detects live rewires/disconnects and retires its dead outlet slot.
   procedure Mark_Inactive (Ring : in out Shared_Ring)
   with Post => Ring.Header.Active = 0;

   --  Producer-side liveness check (acquire semantics): False once the
   --  consumer has called Mark_Inactive before retiring/unmapping the ring.
   function Is_Active (Ring : Shared_Ring) return Boolean;

   --  Refresh consumer's view of peer Produced and return how many blocks are
   --  currently available to read (0 .. Slot_Count) for pre-buffer priming.
   procedure Peek_Available
     (State     : in out Block_Rings.Consumer;
      Ring      : Shared_Ring;
      Available : out Natural)
   with Post => Available <= Slot_Count;

   --  Pure SPARK producer step over a Shared_Ring: refreshes peer Consumed
   --  index defensively, writes Block into Next_Slot if space exists, and
   --  advances Header.Produced. Returns False on overrun (ring full).
   procedure Try_Push
     (State   : in out Block_Rings.Producer;
      Ring    : in out Shared_Ring;
      Block   : Audio_Block;
      Pushed  : out Boolean);

   --  Pure SPARK consumer step over a Shared_Ring: refreshes peer Produced
   --  index defensively, copies the oldest Audio_Block out if available, and
   --  advances Header.Consumed.
   procedure Try_Take
     (State  : in out Block_Rings.Consumer;
      Ring   : in out Shared_Ring;
      Block  : out Audio_Block;
      Taken  : out Boolean);

end VST_Audio_Ring;
