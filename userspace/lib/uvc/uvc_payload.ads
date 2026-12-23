------------------------------------------------------------------------------
--  CuBit Pure-SPARK UVC 1.1 / 1.5 Payload Header & Frame Assembler
--
--  Parses USB Video Class Isochronous payload headers (UVC 1.5 Sec. 2.4.3.3),
--  tracks FID toggles, EOF markers, optional PTS/SCR fields, and ERR flags,
--  and assembles complete video frames into a caller-owned bounded byte buffer
--  with zero risk of heap or buffer overflow on corrupt/truncated USB packets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with UVC_Types; use UVC_Types;

package UVC_Payload with
   SPARK_Mode => On,
   Pure
is
   --  bmHeaderInfo bit masks (UVC 1.5 Table 2-6)
   Flag_FID : constant Unsigned_8 := 16#01#;
   Flag_EOF : constant Unsigned_8 := 16#02#;
   Flag_PTS : constant Unsigned_8 := 16#04#;
   Flag_SCR : constant Unsigned_8 := 16#08#;
   Flag_RES : constant Unsigned_8 := 16#10#;
   Flag_STI : constant Unsigned_8 := 16#20#;
   Flag_ERR : constant Unsigned_8 := 16#40#;
   Flag_EOH : constant Unsigned_8 := 16#80#;

   type Payload_Header is record
      Valid          : Boolean := False;
      Header_Length  : Natural := 0;
      FID            : Boolean := False;
      EOF            : Boolean := False;
      Has_PTS        : Boolean := False;
      Has_SCR        : Boolean := False;
      Still_Image    : Boolean := False;
      Error_Flag     : Boolean := False;
      End_Of_Header  : Boolean := False;
      PTS            : PTS_Ticks := 0;
      SCR_STC        : SCR_STC_Ticks := 0;
      SCR_SOF        : SCR_SOF_Token := 0;
      Payload_Offset : Natural := 0;
      Payload_Length : Natural := 0;
   end record;

   --  Parse a single USB Isochronous IN packet's UVC payload header.
   --  Rejects truncated packets (< 2 bytes, header length > Packet'Length,
   --  or PTS/SCR flags claiming bytes beyond bHeaderLength).
   procedure Parse_Header
     (Packet : Byte_Array;
      Header : out Payload_Header)
   with Post =>
     (if Header.Valid then
        Header.Header_Length >= 2
        and then Header.Header_Length <= Packet'Length
        and then Header.Payload_Offset = Header.Header_Length
        and then Header.Payload_Length = Packet'Length - Header.Header_Length
        and then Header.Payload_Offset + Header.Payload_Length = Packet'Length
      else
        Header.Payload_Length = 0);

   type Assembler_Outcome is
     (Need_More_Packets,
      Frame_Ready,
      Frame_Dropped_Error,
      Frame_Dropped_Overflow,
      Packet_Malformed);

   type Frame_Assembler is record
      Has_FID        : Boolean := False;
      Active_FID     : Boolean := False;
      Bytes_Written  : Natural := 0;
      Error_Seen     : Boolean := False;
      Overflow_Seen  : Boolean := False;
      Last_PTS       : PTS_Ticks := 0;
      Has_PTS        : Boolean := False;
      Frames_Emitted : Frame_Sequence := 0;
      Frames_Dropped : Frame_Sequence := 0;
      Packets_Total  : Payload_Sequence := 0;
   end record;

   procedure Reset (State : out Frame_Assembler)
   with Post =>
     not State.Has_FID
     and then State.Bytes_Written = 0
     and then not State.Error_Seen
     and then not State.Overflow_Seen;

   --  Feed one raw Isochronous IN packet into the bounded frame assembler.
   --  When Outcome = Frame_Ready, Frame_Buf (Frame_Buf'First .. Frame_Buf'First + Ready_Bytes - 1)
   --  contains one complete frame (for FID-toggle completion, the incoming
   --  packet's payload is copied into Next_Overflow / or caller handles
   --  immediate completion on EOF; specifically:
   --    * On EOF: incoming payload is appended to Frame_Buf, Frame_Ready is
   --      returned with Ready_Bytes = total frame size, and Bytes_Written resets
   --      to 0 ready for the next frame.
   --    * On FID toggle with accumulated bytes > 0: the PREVIOUS frame in
   --      Frame_Buf (0 .. Ready_Bytes - 1) is finalized and returned as
   --      Frame_Ready, while the caller should re-invoke or pass Carry_Buf to
   --      preserve the first packet of the new frame.
   --  For zero-copy simplicity, Push_Packet takes an optional Carry_Buf of at
   --  least Packet'Length bytes (or caller calls Push_Packet_With_Carry) so
   --  no packet is ever lost on FID toggle!
   procedure Push_Packet
     (State       : in out Frame_Assembler;
      Packet      : Byte_Array;
      Frame_Buf   : in out Byte_Array;
      Carry_Buf   : out Byte_Array;
      Carry_Len   : out Natural;
      Ready_Bytes : out Natural;
      Outcome     : out Assembler_Outcome)
   with Pre  => Frame_Buf'Length > 0
                and then Frame_Buf'First = 0
                and then Carry_Buf'First = 0
                and then Carry_Buf'Length >= Packet'Length
                and then State.Bytes_Written <= Frame_Buf'Length,
        Post => State.Bytes_Written <= Frame_Buf'Length
                and then Ready_Bytes <= Frame_Buf'Length
                and then Carry_Len <= Carry_Buf'Length
                and then (if Outcome = Frame_Ready then Ready_Bytes > 0 else Ready_Bytes = 0);

   --  Begin the next frame using any carried-over first-packet bytes returned
   --  by a FID-toggle Frame_Ready event (call after consuming Frame_Buf).
   procedure Apply_Carry
     (State     : in out Frame_Assembler;
      Carry_Buf : Byte_Array;
      Carry_Len : Natural;
      Frame_Buf : in out Byte_Array)
   with Pre  => Frame_Buf'Length > 0
                and then Frame_Buf'First = 0
                and then Carry_Buf'First = 0
                and then Carry_Len <= Carry_Buf'Length
                and then State.Bytes_Written = 0,
        Post => State.Bytes_Written <= Frame_Buf'Length;

   --  Check whether an assembled MJPEG frame starts with JPEG SOI (0xFF 0xD8)
   --  and contains an EOI marker (0xFF 0xD9) within Data (0 .. Length - 1).
   function Has_Valid_MJPEG_Bounds
     (Data   : Byte_Array;
      Length : Natural) return Boolean
   with Pre => Data'First = 0 and then Length <= Data'Length;

end UVC_Payload;
