------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Datagrams through a CuBit.Channel_Rings byte ring (connected UDP
--  channels; docs/netstack-redesign.md, "Async channels"). A record is a
--  4-byte header (payload length, kind; little endian) and the payload,
--  padded to a multiple of 4. Positions stay 4-byte aligned (checked where
--  a header is read or written), so a header never straddles the end of
--  the ring, and a record never wraps: when it
--  does not fit before the end, a pad record fills the end and the record
--  starts the ring. The pad and the record are published together.
--
--  The peer writes the records a consumer reads, so every header is
--  checked: a malformed one (unknown kind, a record running past the end
--  or past what was produced) is not consumed and is reported.
--
--  Proved (tests/channel-rings): every access stays in the ring and the
--  caller's buffers; the indices stay valid; a datagram is put whole or not
--  at all; a take never returns more than the caller's buffer and reports
--  truncation; Reserve's and Peek's payload lies in the ring and what
--  Publish and Release move is what the ring holds; Put writes the header
--  and payload bytes intact without modifying ring bytes outside the
--  committed record (including across end-of-ring pad-and-wrap); and
--  Lemma_Put_Take_Intact proves end-to-end datagram payload preservation
--  across wrap-around and 32-bit index wrap.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use type Interfaces.Unsigned_8;
with CuBit.Channel_Rings; use CuBit.Channel_Rings;

package CuBit.Datagram_Rings with Pure, SPARK_Mode is

   Header_Bytes : constant := 4;
   Maximum_Payload : constant := 65_535;
   Kind_Data : constant := 0;
   Kind_Pad  : constant := 1;

   subtype Payload_Length is Natural range 0 .. Maximum_Payload;

   --  The ring bytes a record of Length payload bytes takes.
   function Record_Bytes (Length : Payload_Length) return Positive is
     (Header_Bytes + (Length + 3) / 4 * 4);

   function Header_Length_At (Ring : Bytes; Pos : Natural) return Payload_Length is
     (Natural (Ring (Pos)) + 256 * Natural (Ring (Pos + 1)))
   with
     Ghost,
     Pre => Ring'First = 0 and then Pos < Natural'Last - 3 and then Pos + 3 <= Ring'Last;

   function Header_Kind_At (Ring : Bytes; Pos : Natural) return Natural is
     (Natural (Ring (Pos + 2)))
   with
     Ghost,
     Pre => Ring'First = 0 and then Pos < Natural'Last - 3 and then Pos + 3 <= Ring'Last;

   type Put_Result is (Put, No_Room, Too_Large);

   procedure Put
     (P : in out Producer; Ring : in out Bytes; Data : Bytes;
      Result : out Put_Result)
   with
     Pre  => Valid (P) and then
             Ring'First = 0 and then Ring'Last = P.Size - 1 and then
             Data'Length <= Maximum_Payload and then Data'Last < Natural'Last,
     Post => Valid (P) and then P.Size = P'Old.Size and then
             (if Result /= Put then P = P'Old) and then
             (if Record_Bytes (Data'Length) <= P.Size and then
                 Position (P'Old.Produced, P.Size) mod 4 = 0 and then
                 (Natural'Min (Space (P'Old), P.Size - Position (P'Old.Produced, P.Size))
                    >= Record_Bytes (Data'Length)
                  or else (Space (P'Old) >= P.Size - Position (P'Old.Produced, P.Size) and then
                           P.Size - Position (P'Old.Produced, P.Size) >= Header_Bytes and then
                           Space (P'Old) - (P.Size - Position (P'Old.Produced, P.Size))
                             >= Record_Bytes (Data'Length)))
              then Result = Put) and then
             (if Result = Put then
                P.Fill > P'Old.Fill and then
                Position (P'Old.Produced, P.Size) mod 4 = 0 and then
                (if Natural'Min (Space (P'Old), P.Size - Position (P'Old.Produced, P.Size))
                    >= Record_Bytes (Data'Length)
                 then
                    P.Fill = P'Old.Fill + Record_Bytes (Data'Length) and then
                    P.Produced = P'Old.Produced + Index (Record_Bytes (Data'Length)) and then
                    Header_Kind_At (Ring, Position (P'Old.Produced, P.Size)) = Kind_Data and then
                    Header_Length_At (Ring, Position (P'Old.Produced, P.Size)) = Data'Length and then
                    (for all K in 0 .. Data'Length - 1 =>
                       Ring (Position (P'Old.Produced, P.Size) + Header_Bytes + K) =
                         Data (Data'First + K))
                 else
                    P.Size - Position (P'Old.Produced, P.Size) >= Header_Bytes and then
                    P.Fill = P'Old.Fill + (P.Size - Position (P'Old.Produced, P.Size))
                             + Record_Bytes (Data'Length) and then
                    P.Produced = P'Old.Produced
                      + Index ((P.Size - Position (P'Old.Produced, P.Size))
                               + Record_Bytes (Data'Length)) and then
                    Header_Kind_At (Ring, Position (P'Old.Produced, P.Size)) = Kind_Pad and then
                    Header_Length_At (Ring, Position (P'Old.Produced, P.Size))
                      + Header_Bytes = P.Size - Position (P'Old.Produced, P.Size) and then
                    Header_Kind_At (Ring, 0) = Kind_Data and then
                    Header_Length_At (Ring, 0) = Data'Length and then
                    (for all K in 0 .. Data'Length - 1 =>
                       Ring (Header_Bytes + K) = Data (Data'First + K))));

   type Take_Result is (Taken, Empty, Malformed);

   --  The oldest datagram into Into (as much as fits: Truncated if not
   --  all of it). Length is the bytes copied.
   procedure Take
     (C : in out Consumer; Ring : Bytes; Into : in out Bytes;
      Length : out Natural; Truncated : out Boolean;
      Result : out Take_Result)
   with
     Pre  => Valid (C) and then
             Ring'First = 0 and then Ring'Last = C.Size - 1 and then
             Into'Last < Natural'Last,
     Post => Valid (C) and then C.Size = C'Old.Size and then
             Length <= Into'Length and then
             (if Result /= Taken then Length = 0 and then not Truncated) and then
             (if Position (C'Old.Consumed, C.Size) mod 4 = 0 and then
                 C'Old.Available >= Header_Bytes and then
                 C.Size - Position (C'Old.Consumed, C.Size) >= Header_Bytes
              then
                 (if Header_Kind_At (Ring, Position (C'Old.Consumed, C.Size)) = Kind_Data and then
                     Record_Bytes (Header_Length_At (Ring, Position (C'Old.Consumed, C.Size)))
                       <= Natural'Min (C'Old.Available, C.Size - Position (C'Old.Consumed, C.Size))
                  then
                     Result = Taken and then
                     Length = Natural'Min
                       (Header_Length_At (Ring, Position (C'Old.Consumed, C.Size)), Into'Length)
                     and then
                     Truncated =
                       (Header_Length_At (Ring, Position (C'Old.Consumed, C.Size)) > Into'Length)
                  elsif Header_Kind_At (Ring, Position (C'Old.Consumed, C.Size)) = Kind_Pad and then
                        Header_Length_At (Ring, Position (C'Old.Consumed, C.Size)) + Header_Bytes
                          = C.Size - Position (C'Old.Consumed, C.Size) and then
                        C'Old.Available >= C.Size - Position (C'Old.Consumed, C.Size) + Header_Bytes and then
                        Header_Kind_At (Ring, 0) = Kind_Data and then
                        Record_Bytes (Header_Length_At (Ring, 0))
                          <= C'Old.Available - (C.Size - Position (C'Old.Consumed, C.Size))
                  then
                     Result = Taken and then
                     Length = Natural'Min (Header_Length_At (Ring, 0), Into'Length) and then
                     Truncated = (Header_Length_At (Ring, 0) > Into'Length))) and then
             (if Result = Taken and then
                 Position (C'Old.Consumed, C.Size) <= C.Size - Header_Bytes and then
                 Header_Kind_At (Ring, Position (C'Old.Consumed, C.Size)) = Kind_Data
              then
                 Length <= C.Size - Position (C'Old.Consumed, C.Size) - Header_Bytes and then
                 (for all K in 0 .. Length - 1 =>
                    Into (Into'First + K) =
                      Ring (Position (C'Old.Consumed, C.Size) + Header_Bytes + K))) and then
             (if Result = Taken and then
                 Position (C'Old.Consumed, C.Size) <= C.Size - Header_Bytes and then
                 Header_Kind_At (Ring, Position (C'Old.Consumed, C.Size)) = Kind_Pad
              then
                 Length <= C.Size - Header_Bytes and then
                 (for all K in 0 .. Length - 1 =>
                    Into (Into'First + K) = Ring (Header_Bytes + K)));

   --  In place, without a staging copy (sendmsg's and recvmsg's vectors are
   --  copied straight to and from the ring): Reserve finds room for a record
   --  of Length payload bytes and writes its header (and a pad before it
   --  when it would not fit before the end), Publish commits it; nothing is
   --  visible to the peer until then. Peek finds the oldest record, skipping
   --  a pad, and Release consumes it.
   type Reservation is record
      Payload_At : Natural := 0;   --  where the payload goes in the ring
      Length     : Payload_Length := 0;
      Bytes      : Natural := 0;   --  what Publish commits (pad included)
   end record;

   procedure Reserve
     (P : Producer; Ring : in out Bytes; Length : Payload_Length;
      Item : out Reservation; Result : out Put_Result)
   with
     Pre  => Valid (P) and then
             Ring'First = 0 and then Ring'Last = P.Size - 1,
     Post => (if Result = Put then
                Item.Length = Length and then
                Item.Payload_At + Length <= P.Size and then
                Item.Bytes in 1 .. Space (P));

   procedure Publish (P : in out Producer; Item : Reservation)
   with
     Pre  => Valid (P) and then Item.Bytes in 1 .. Space (P),
     Post => Valid (P) and then P.Size = P'Old.Size and then P.Fill > P'Old.Fill;

   type Record_View is record
      Payload_At : Natural := 0;
      Length     : Payload_Length := 0;
      Bytes      : Natural := 0;   --  what Release consumes
   end record;

   procedure Peek
     (C : in out Consumer; Ring : Bytes; Item : out Record_View;
      Result : out Take_Result)
   with
     Pre  => Valid (C) and then
             Ring'First = 0 and then Ring'Last = C.Size - 1,
     Post => Valid (C) and then C.Size = C'Old.Size and then
             (if Result = Taken then
                Item.Payload_At + Item.Length <= C.Size and then
                Item.Bytes in 1 .. C.Available);

   procedure Release (C : in out Consumer; Item : Record_View)
   with
     Pre  => Valid (C) and then Item.Bytes in 1 .. C.Available,
     Post => Valid (C) and then C.Size = C'Old.Size;

   --  Whether Reserve of a record of Length payload bytes would find room
   --  (poll's POLLOUT for a datagram channel).
   function Room_For (P : Producer; Length : Payload_Length) return Boolean
   with Pre => Valid (P);

   --  End-to-end datagram payload-preservation theorem across both end-of-ring
   --  pad-and-wrap and 32-bit index wrap-around: Put followed by
   --  Accept_Produced and Take delivers every payload byte intact (and reports
   --  exact truncation when Into_In is shorter than Data).
   procedure Lemma_Put_Take_Intact
     (Size       : Ring_Size;
      Origin     : Index;
      Ring_In    : Bytes;
      Data       : Bytes;
      Into_In    : Bytes;
      Byte_Index : Natural;
      Length     : out Natural;
      Truncated  : out Boolean;
      Out_Byte   : out Interfaces.Unsigned_8)
   with
     Ghost, Global => null,
     Pre  => Ring_In'First = 0 and then Ring_In'Last = Size - 1 and then
             Position (Origin, Size) mod 4 = 0 and then
             Data'Length <= Maximum_Payload and then
             Record_Bytes (Data'Length) <= Size and then
             (Position (Origin, Size) <= Size - Record_Bytes (Data'Length)
              or else (Size - Position (Origin, Size) >= Header_Bytes
                       and then Position (Origin, Size) >= Record_Bytes (Data'Length))) and then
             Data'Last < Natural'Last and then Into_In'Last < Natural'Last,
     Post => Length = Natural'Min (Data'Length, Into_In'Length) and then
             Truncated = (Data'Length > Into_In'Length) and then
             (if Byte_Index < Length then Out_Byte = Data (Data'First + Byte_Index));

end CuBit.Datagram_Rings;
