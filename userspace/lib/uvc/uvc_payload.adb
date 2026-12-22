------------------------------------------------------------------------------
--  CuBit Pure-SPARK UVC 1.1 / 1.5 Payload Header & Frame Assembler Body
------------------------------------------------------------------------------
pragma Ada_2022;

package body UVC_Payload with
   SPARK_Mode => On
is
   function Read_U16_LE (Buf : Byte_Array; Pos : Natural) return Unsigned_16 is
     (Unsigned_16 (Buf (Pos)) or Shift_Left (Unsigned_16 (Buf (Pos + 1)), 8))
   with Pre => Pos >= Buf'First and then Pos < Buf'Last;

   function Read_U32_LE (Buf : Byte_Array; Pos : Natural) return Unsigned_32 is
     (Unsigned_32 (Buf (Pos))
      or Shift_Left (Unsigned_32 (Buf (Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (Pos + 3)), 24))
   with Pre => Pos >= Buf'First and then Buf'Last >= 3 and then Pos <= Buf'Last - 3;

   procedure Parse_Header
     (Packet : Byte_Array;
      Header : out Payload_Header)
   is
      H_Len : Natural;
      Info  : Unsigned_8;
      Min_L : Natural := 2;
      Cursor : Natural;
   begin
      Header := (others => <>);
      if Packet'Length < 2 then
         return;
      end if;

      H_Len := Natural (Packet (Packet'First));
      Info := Packet (Packet'First + 1);

      if H_Len < 2 or else H_Len > Packet'Length then
         return;
      end if;

      if (Info and Flag_PTS) /= 0 then
         Min_L := Min_L + 4;
      end if;
      if (Info and Flag_SCR) /= 0 then
         Min_L := Min_L + 6;
      end if;

      if H_Len < Min_L then
         return;
      end if;

      Header.Valid := True;
      Header.Header_Length := H_Len;
      Header.FID := (Info and Flag_FID) /= 0;
      Header.EOF := (Info and Flag_EOF) /= 0;
      Header.Has_PTS := (Info and Flag_PTS) /= 0;
      Header.Has_SCR := (Info and Flag_SCR) /= 0;
      Header.Still_Image := (Info and Flag_STI) /= 0;
      Header.Error_Flag := (Info and Flag_ERR) /= 0;
      Header.End_Of_Header := (Info and Flag_EOH) /= 0;

      Cursor := Packet'First + 2;
      if Header.Has_PTS then
         Header.PTS := PTS_Ticks (Read_U32_LE (Packet, Cursor));
         Cursor := Cursor + 4;
      end if;
      if Header.Has_SCR then
         Header.SCR_STC := SCR_STC_Ticks (Read_U32_LE (Packet, Cursor));
         Header.SCR_SOF := SCR_SOF_Token (Read_U16_LE (Packet, Cursor + 4) and 16#07FF#);
      end if;

      Header.Payload_Offset := H_Len;
      Header.Payload_Length := Packet'Length - H_Len;
   end Parse_Header;

   procedure Reset (State : out Frame_Assembler) is
   begin
      State := (others => <>);
   end Reset;

   procedure Copy_Range
     (Src      : Byte_Array;
      Src_Pos  : Natural;
      Dst      : in out Byte_Array;
      Dst_Pos  : Natural;
      Count    : Natural)
   with Pre =>
     (if Count > 0 then
        Src_Pos >= Src'First
        and then Src_Pos <= Src'Last
        and then Count <= Src'Last - Src_Pos + 1
        and then Dst_Pos >= Dst'First
        and then Dst_Pos <= Dst'Last
        and then Count <= Dst'Last - Dst_Pos + 1)
   is
   begin
      if Count = 0 then
         return;
      end if;
      for I in 0 .. Count - 1 loop
         Dst (Dst_Pos + I) := Src (Src_Pos + I);
      end loop;
   end Copy_Range;

   procedure Push_Packet
     (State       : in out Frame_Assembler;
      Packet      : Byte_Array;
      Frame_Buf   : in out Byte_Array;
      Carry_Buf   : out Byte_Array;
      Carry_Len   : out Natural;
      Ready_Bytes : out Natural;
      Outcome     : out Assembler_Outcome)
   is
      Hdr : Payload_Header;
   begin
      Carry_Buf := [others => 0];
      Carry_Len := 0;
      Ready_Bytes := 0;
      Outcome := Need_More_Packets;

      if State.Packets_Total < Payload_Sequence'Last then
         State.Packets_Total := State.Packets_Total + 1;
      end if;

      Parse_Header (Packet, Hdr);
      if not Hdr.Valid then
         Outcome := Packet_Malformed;
         return;
      end if;

      --  FID toggle while accumulating a previous frame: finalize previous frame
      --  and preserve this packet's payload in Carry_Buf for the next frame.
      if State.Has_FID and then Hdr.FID /= State.Active_FID then
         declare
            Prev_Bytes    : constant Natural := State.Bytes_Written;
            Prev_Error    : constant Boolean := State.Error_Seen;
            Prev_Overflow : constant Boolean := State.Overflow_Seen;
         begin
            State.Active_FID := Hdr.FID;
            State.Bytes_Written := 0;
            State.Error_Seen := Hdr.Error_Flag;
            State.Overflow_Seen := False;
            State.Has_PTS := Hdr.Has_PTS;
            if Hdr.Has_PTS then
               State.Last_PTS := Hdr.PTS;
            end if;

            if Prev_Bytes > 0 then
               --  Save incoming payload into Carry_Buf before returning the completed previous frame.
               if not Hdr.Error_Flag and then Hdr.Payload_Length > 0 then
                  Copy_Range
                    (Src     => Packet,
                     Src_Pos => Packet'First + Hdr.Payload_Offset,
                     Dst     => Carry_Buf,
                     Dst_Pos => 0,
                     Count   => Hdr.Payload_Length);
                  Carry_Len := Hdr.Payload_Length;
               end if;

               if Prev_Error then
                  if State.Frames_Dropped < Frame_Sequence'Last then
                     State.Frames_Dropped := State.Frames_Dropped + 1;
                  end if;
                  Outcome := Frame_Dropped_Error;
                  return;
               elsif Prev_Overflow then
                  if State.Frames_Dropped < Frame_Sequence'Last then
                     State.Frames_Dropped := State.Frames_Dropped + 1;
                  end if;
                  Outcome := Frame_Dropped_Overflow;
                  return;
               else
                  if State.Frames_Emitted < Frame_Sequence'Last then
                     State.Frames_Emitted := State.Frames_Emitted + 1;
                  end if;
                  Ready_Bytes := Prev_Bytes;
                  Outcome := Frame_Ready;
                  return;
               end if;
            end if;
         end;
      else
         if not State.Has_FID then
            State.Has_FID := True;
            State.Active_FID := Hdr.FID;
         end if;
         if Hdr.Has_PTS then
            State.Has_PTS := True;
            State.Last_PTS := Hdr.PTS;
         end if;
         if Hdr.Error_Flag then
            State.Error_Seen := True;
         end if;
      end if;

      --  Append payload bytes for the active frame (strictly bounded).
      if not State.Error_Seen and then not State.Overflow_Seen and then Hdr.Payload_Length > 0 then
         if Hdr.Payload_Length <= Frame_Buf'Length - State.Bytes_Written then
            Copy_Range
              (Src     => Packet,
               Src_Pos => Packet'First + Hdr.Payload_Offset,
               Dst     => Frame_Buf,
               Dst_Pos => State.Bytes_Written,
               Count   => Hdr.Payload_Length);
            State.Bytes_Written := State.Bytes_Written + Hdr.Payload_Length;
         else
            State.Overflow_Seen := True;
         end if;
      end if;

      --  Explicit EOF flag completes the current frame immediately.
      if Hdr.EOF then
         declare
            Done_Bytes    : constant Natural := State.Bytes_Written;
            Done_Error    : constant Boolean := State.Error_Seen;
            Done_Overflow : constant Boolean := State.Overflow_Seen;
         begin
            State.Bytes_Written := 0;
            State.Error_Seen := False;
            State.Overflow_Seen := False;

            if Done_Error then
               if State.Frames_Dropped < Frame_Sequence'Last then
                  State.Frames_Dropped := State.Frames_Dropped + 1;
               end if;
               Outcome := Frame_Dropped_Error;
            elsif Done_Overflow then
               if State.Frames_Dropped < Frame_Sequence'Last then
                  State.Frames_Dropped := State.Frames_Dropped + 1;
               end if;
               Outcome := Frame_Dropped_Overflow;
            elsif Done_Bytes > 0 then
               if State.Frames_Emitted < Frame_Sequence'Last then
                  State.Frames_Emitted := State.Frames_Emitted + 1;
               end if;
               Ready_Bytes := Done_Bytes;
               Outcome := Frame_Ready;
            end if;
         end;
      end if;
   end Push_Packet;

   procedure Apply_Carry
     (State     : in out Frame_Assembler;
      Carry_Buf : Byte_Array;
      Carry_Len : Natural;
      Frame_Buf : in out Byte_Array)
   is
   begin
      if Carry_Len = 0 or else State.Error_Seen then
         return;
      end if;
      if Carry_Len <= Frame_Buf'Length then
         Copy_Range
           (Src     => Carry_Buf,
            Src_Pos => 0,
            Dst     => Frame_Buf,
            Dst_Pos => 0,
            Count   => Carry_Len);
         State.Bytes_Written := Carry_Len;
      else
         State.Overflow_Seen := True;
      end if;
   end Apply_Carry;

   function Has_Valid_MJPEG_Bounds
     (Data   : Byte_Array;
      Length : Natural) return Boolean
   is
   begin
      if Length < 4 then
         return False;
      end if;
      if Data (0) /= 16#FF# or else Data (1) /= 16#D8# then
         return False;
      end if;
      --  Fast path: standard cameras end directly with 0xFF 0xD9 (possibly with trailing 0x00 padding).
      for I in reverse 2 .. Length - 2 loop
         if Data (I) = 16#FF# and then Data (I + 1) = 16#D9# then
            return True;
         end if;
      end loop;
      return False;
   end Has_Valid_MJPEG_Bounds;

end UVC_Payload;
