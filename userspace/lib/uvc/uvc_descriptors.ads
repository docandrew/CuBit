------------------------------------------------------------------------------
--  CuBit Pure-SPARK UVC 1.0 / 1.1 / 1.5 Configuration Descriptor Parser
--
--  Bounded parser for USB Video Class (Class 0x0E) VideoControl (0x01) and
--  VideoStreaming (0x02) class-specific descriptors, format/frame modes
--  (YUY2, NV12, MJPEG), and Isochronous IN alternate settings.
------------------------------------------------------------------------------
pragma Ada_2022;
with UVC_Types; use UVC_Types;

package UVC_Descriptors with
   SPARK_Mode => On,
   Pure
is
   Max_Descriptor_Bytes : constant := 4096;
   Max_Formats          : constant := 8;
   Max_Frames           : constant := 24;
   Max_Alt_Settings     : constant := 16;

   subtype Format_Slot is Positive range 1 .. Max_Formats;
   subtype Format_Count is Natural range 0 .. Max_Formats;

   subtype Frame_Slot is Positive range 1 .. Max_Frames;
   subtype Frame_Count is Natural range 0 .. Max_Frames;

   subtype Alt_Slot is Positive range 1 .. Max_Alt_Settings;
   subtype Alt_Count is Natural range 0 .. Max_Alt_Settings;

   type Format_Descriptor is record
      Present       : Boolean := False;
      Index         : Format_Index := 0;
      Pixel_Fmt     : Pixel_Format := Format_Unknown;
      Bits_Per_Px   : Natural range 0 .. 64 := 0;
      Default_Frame : Frame_Index := 0;
   end record;

   type Frame_Descriptor is record
      Present          : Boolean := False;
      Parent_Format    : Format_Index := 0;
      Index            : Frame_Index := 0;
      Pixel_Fmt        : Pixel_Format := Format_Unknown;
      Width            : Frame_Width := 0;
      Height           : Frame_Height := 0;
      Max_Frame_Size   : Max_Frame_Bytes := 0;
      Default_Interval : Frame_Interval_100ns := Default_Interval_30fps;
   end record;

   type Alt_Setting_Descriptor is record
      Present      : Boolean := False;
      Interface_No : Interface_Number := 0;
      Alt          : Alternate_Setting := 0;
      Endpoint     : Endpoint_Address := 0;
      Packet_Bytes : Single_Packet_Bytes := 0;
      Max_Burst    : High_Speed_Burst := 0;
      ESIT_Bytes   : Packet_Bytes_Per_Interval := 0;
      Interval     : USB_Interval := 1;
   end record;

   type Format_Array is array (Format_Slot) of Format_Descriptor;
   type Frame_Array  is array (Frame_Slot) of Frame_Descriptor;
   type Alt_Array    is array (Alt_Slot) of Alt_Setting_Descriptor;

   type Camera_Topology is record
      Present             : Boolean := False;
      Version             : UVC_Version := UVC_Unknown;
      Control_Interface   : Interface_Number := 0;
      Streaming_Interface : Interface_Number := 0;
      Streaming_Endpoint  : Endpoint_Address := 0;
      Format_Total        : Format_Count := 0;
      Formats             : Format_Array := [others => <>];
      Frame_Total         : Frame_Count := 0;
      Frames              : Frame_Array := [others => <>];
      Alt_Total           : Alt_Count := 0;
      Alts                : Alt_Array := [others => <>];
   end record;

   type Parse_Status is (Parsed_OK, No_UVC_Device, Malformed_Descriptor);

   --  Decode a raw USB Configuration Descriptor (<= 4096 bytes) into a
   --  Camera_Topology. Never fails on unknown class-specific subtypes; rejects
   --  structurally truncated/zero-length descriptors cleanly.
   procedure Parse_Configuration
     (Data     : Byte_Array;
      Topology : out Camera_Topology;
      Status   : out Parse_Status)
   with Post =>
     (if Status = Parsed_OK then
        Topology.Present
        and then Topology.Alt_Total > 0
      else
        not Topology.Present);

   --  Choose the best supported frame mode within (Max_W, Max_H, Max_Bytes).
   --  Prefers YUY2 (zero-CPU-overhead uncompressed) or MJPEG closest to the
   --  requested target resolution (default 640x480).
   procedure Select_Best_Mode
     (Topology   : Camera_Topology;
      Prefer_W   : Active_Width;
      Prefer_H   : Active_Height;
      Max_W      : Active_Width;
      Max_H      : Active_Height;
      Max_Bytes  : Max_Frame_Bytes;
      Prefer_Raw : Boolean := True;
      Selected   : out Frame_Descriptor;
      Found      : out Boolean)
   with Post =>
     (if Found then
        Selected.Present
        and then Selected.Parent_Format in Valid_Format_Index
        and then Selected.Index in Valid_Frame_Index
        and then Selected.Width in 1 .. Max_W
        and then Selected.Height in 1 .. Max_H
        and then Selected.Pixel_Fmt /= Format_Unknown);

   --  Choose the lowest-bandwidth VideoStreaming Isoch IN alternate setting
   --  whose ESIT_Bytes >= Needed_Bytes (or the highest-bandwidth setting if
   --  Needed_Bytes exceeds every available alternate setting).
   procedure Select_Alt_Setting
     (Topology     : Camera_Topology;
      Needed_Bytes : Max_Payload_Bytes;
      Selected     : out Alt_Setting_Descriptor;
      Found        : out Boolean)
   with Post =>
     (if Found then
        Selected.Present
        and then Selected.Alt /= 0
        and then Selected.Endpoint /= 0
        and then Selected.Packet_Bytes in 1 .. 1024
        and then Selected.ESIT_Bytes >= 1);

end UVC_Descriptors;
