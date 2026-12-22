------------------------------------------------------------------------------
--  CuBit Pure-SPARK MJPEG ITU-T T.81 Annex K Huffman Table (DHT) Injector
--
--  Many built-in laptop UVC webcams (including IMC Networks 13D3:54BF) emit
--  Motion-JPEG frames that omit the standard Define Huffman Table (DHT 0xFFC4)
--  segment to save USB bandwidth. This bounded, zero-overflow SPARK unit
--  inspects an MJPEG frame's JPEG marker chain before SOS (0xFFDA) and, when
--  no DHT segment is present, injects the standard 420-byte ITU-T T.81 Annex K
--  Huffman tables immediately before SOS so CuBit.Image.JPEG.Decode decodes
--  every frame cleanly.
------------------------------------------------------------------------------
pragma Ada_2022;
with UVC_Types; use UVC_Types;

package UVC_MJPEG_DHT with
   SPARK_Mode => On,
   Pure
is
   --  2-byte marker (0xFF 0xC4) + 2-byte length (0x01A2 = 418) +
   --  DC Lum (29 B) + DC Chrom (29 B) + AC Lum (179 B) + AC Chrom (179 B).
   Standard_DHT_Bytes : constant := 420;

   --  Walk JPEG marker segments from SOI (0xFFD8) up to SOS (0xFFDA).
   --  Sets Valid = True iff a structurally well-formed marker chain reaches
   --  SOS within Data (0 .. Length - 1), reporting whether a DHT (0xFFC4)
   --  segment was seen before SOS and the exact byte offset of the SOS marker.
   procedure Inspect_MJPEG
     (Data       : Byte_Array;
      Length     : Natural;
      Has_DHT    : out Boolean;
      SOS_Offset : out Natural;
      Valid      : out Boolean)
   with Pre  => Data'First = 0 and then Length <= Data'Length,
        Post =>
          (if Valid then
             Length >= 4
             and then SOS_Offset >= 2
             and then SOS_Offset <= Length - 2
           else
             SOS_Offset = 0);

   --  Normalize an MJPEG frame into Dst (0 .. Dst_Len - 1):
   --    * If DHT is already present: copies Src (0 .. Src_Len - 1) verbatim
   --      with Injected = False.
   --    * If DHT is omitted: injects the 420-byte ITU-T T.81 Annex K DHT
   --      segment directly before SOS with Injected = True.
   --    * Rejects malformed/truncated frames or undersized Dst cleanly (OK = False).
   procedure Normalize_MJPEG
     (Src      : Byte_Array;
      Src_Len  : Natural;
      Dst      : out Byte_Array;
      Dst_Len  : out Natural;
      Injected : out Boolean;
      OK       : out Boolean)
   with Pre  => Src'First = 0
                and then Src_Len <= Src'Length
                and then Dst'First = 0,
        Post =>
          Dst_Len <= Dst'Length
          and then (if OK then
                      (if Injected then Dst_Len = Src_Len + Standard_DHT_Bytes
                       else Dst_Len = Src_Len)
                    else
                      Dst_Len = 0 and then not Injected);

end UVC_MJPEG_DHT;
