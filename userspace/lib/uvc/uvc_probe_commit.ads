------------------------------------------------------------------------------
--  CuBit Pure-SPARK UVC 1.0 / 1.1 / 1.5 Probe & Commit Control Codec
--
--  Encodes and decodes VS_PROBE_CONTROL / VS_COMMIT_CONTROL structures:
--    - UVC 1.0: 26 bytes
--    - UVC 1.1: 34 bytes
--    - UVC 1.5: 48 bytes
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with UVC_Types; use UVC_Types;

package UVC_Probe_Commit with
   SPARK_Mode => On,
   Pure
is
   Size_UVC_1_0 : constant := 26;
   Size_UVC_1_1 : constant := 34;
   Size_UVC_1_5 : constant := 48;

   subtype Control_Length_Bytes is Natural range Size_UVC_1_0 .. Size_UVC_1_5;
   subtype Control_Wire_Buffer is Byte_Array (0 .. Size_UVC_1_5 - 1);

   --  bmHint bits (UVC 1.5 Table 4-75)
   Hint_Frame_Interval : constant Unsigned_16 := 16#0001#;
   Hint_Key_Frame_Rate : constant Unsigned_16 := 16#0002#;
   Hint_P_Frame_Rate   : constant Unsigned_16 := 16#0004#;
   Hint_Comp_Quality   : constant Unsigned_16 := 16#0008#;
   Hint_Comp_Window    : constant Unsigned_16 := 16#0010#;

   type Stream_Control is record
      --  UVC 1.0 fields (bytes 0 .. 25)
      Hint                      : Unsigned_16 := Hint_Frame_Interval;
      Format                    : Format_Index := 1;
      Frame                     : Frame_Index := 1;
      Frame_Interval            : Frame_Interval_100ns := Default_Interval_30fps;
      Key_Frame_Rate            : Unsigned_16 := 0;
      P_Frame_Rate              : Unsigned_16 := 0;
      Comp_Quality              : Unsigned_16 := 0;
      Comp_Window_Size          : Unsigned_16 := 0;
      Delay_Ms                  : Unsigned_16 := 0;
      Max_Video_Frame_Size      : Max_Frame_Bytes := 0;
      Max_Payload_Transfer_Size : Max_Payload_Bytes := 0;
      --  UVC 1.1 fields (bytes 26 .. 33)
      Clock_Frequency_Hz        : Unsigned_32 := 0;
      Framing_Info              : Unsigned_8 := 0;
      Preferred_Version         : Unsigned_8 := 0;
      Min_Version               : Unsigned_8 := 0;
      Max_Version               : Unsigned_8 := 0;
      --  UVC 1.5 fields (bytes 34 .. 47)
      Usage                     : Unsigned_8 := 0;
      Bit_Depth_Luma            : Unsigned_8 := 0;
      Settings                  : Unsigned_8 := 0;
      Max_Number_Of_Ref_Frames  : Unsigned_8 := 0;
      Rate_Control_Modes        : Unsigned_16 := 0;
      Layout_Per_Stream_Lo      : Unsigned_32 := 0;
      Layout_Per_Stream_Hi      : Unsigned_32 := 0;
   end record;

   function Control_Length (Version : UVC_Version) return Control_Length_Bytes is
     (case Version is
         when UVC_1_0               => Size_UVC_1_0,
         when UVC_1_1 | UVC_Unknown => Size_UVC_1_1,
         when UVC_1_5               => Size_UVC_1_5);

   --  Build an initial Probe request for a chosen format/frame/interval.
   function Make_Probe_Request
     (Format   : Valid_Format_Index;
      Frame    : Valid_Frame_Index;
      Interval : Frame_Interval_100ns := Default_Interval_30fps)
      return Stream_Control
   is
     ((Hint           => Hint_Frame_Interval,
       Format         => Format,
       Frame          => Frame,
       Frame_Interval => Interval,
       others         => <>));

   --  Encode Stream_Control into Buffer (0 .. Length - 1).
   procedure Encode
     (Control : Stream_Control;
      Version : UVC_Version;
      Buffer  : out Control_Wire_Buffer;
      Length  : out Control_Length_Bytes)
   with Post => Length = Control_Length (Version);

   --  Decode a Probe/Commit response of 26, 34, or 48 bytes (or any buffer >= 26 bytes).
   procedure Decode
     (Data    : Byte_Array;
      Control : out Stream_Control;
      OK      : out Boolean)
   with Post => (if Data'Length < Size_UVC_1_0 then not OK else OK);

   --  UVC control wValue encoding: (Control_Selector << 8).
   function Control_WValue (Selector : VS_Control_Selector) return Unsigned_16 is
     (Shift_Left (Unsigned_16 (VS_Control_Selector'Enum_Rep (Selector)), 8));

end UVC_Probe_Commit;
