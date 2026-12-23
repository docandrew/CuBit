------------------------------------------------------------------------------
--  CuBit Pure-SPARK UVC 1.0 / 1.1 / 1.5 Configuration Descriptor Parser Body
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body UVC_Descriptors with
   SPARK_Mode => On
is
   subtype GUID_Bytes is Byte_Array (0 .. 15);

   --  UVC Uncompressed Format GUIDs (Microsoft / USB-IF Media Subtype GUIDs)
   --  YUY2: 32595559-0000-0010-8000-00AA00389B71
   GUID_YUY2 : constant GUID_Bytes :=
     [16#59#, 16#55#, 16#59#, 16#32#, 16#00#, 16#00#, 16#10#, 16#00#,
      16#80#, 16#00#, 16#00#, 16#AA#, 16#00#, 16#38#, 16#9B#, 16#71#];

   --  NV12: 3231564E-0000-0010-8000-00AA00389B71
   GUID_NV12 : constant GUID_Bytes :=
     [16#4E#, 16#56#, 16#31#, 16#32#, 16#00#, 16#00#, 16#10#, 16#00#,
      16#80#, 16#00#, 16#00#, 16#AA#, 16#00#, 16#38#, 16#9B#, 16#71#];

   function Read_U16_LE (Buf : Byte_Array; Pos : Natural) return Unsigned_16 is
     (Unsigned_16 (Buf (Pos)) or Shift_Left (Unsigned_16 (Buf (Pos + 1)), 8))
   with Pre => Pos >= Buf'First and then Pos < Buf'Last;

   function Read_U32_LE (Buf : Byte_Array; Pos : Natural) return Unsigned_32 is
     (Unsigned_32 (Buf (Pos))
      or Shift_Left (Unsigned_32 (Buf (Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (Pos + 3)), 24))
   with Pre => Pos >= Buf'First and then Buf'Last >= 3 and then Pos <= Buf'Last - 3;

   function Match_GUID (Buf : Byte_Array; Pos : Natural; Target : GUID_Bytes) return Boolean
   with Pre => Pos >= Buf'First and then Buf'Last >= 15 and then Pos <= Buf'Last - 15
   is
   begin
      for I in GUID_Bytes'Range loop
         if Buf (Pos + I) /= Target (I) then
            return False;
         end if;
      end loop;
      return True;
   end Match_GUID;

   function Decode_UVC_Version (BCD : Unsigned_16) return UVC_Version is
   begin
      if BCD >= 16#0150# then
         return UVC_1_5;
      elsif BCD >= 16#0110# then
         return UVC_1_1;
      elsif BCD >= 16#0100# then
         return UVC_1_0;
      else
         return UVC_Unknown;
      end if;
   end Decode_UVC_Version;

   function Clamp_Interval (Raw : Unsigned_32) return Frame_Interval_100ns is
   begin
      if Raw = 0 then
         return Default_Interval_30fps;
      elsif Raw > Unsigned_32 (Frame_Interval_100ns'Last) then
         return Frame_Interval_100ns'Last;
      else
         return Frame_Interval_100ns (Raw);
      end if;
   end Clamp_Interval;

   function Clamp_Frame_Bytes (Raw : Unsigned_32) return Max_Frame_Bytes is
   begin
      if Raw > Unsigned_32 (Max_Frame_Bytes'Last) then
         return Max_Frame_Bytes'Last;
      else
         return Max_Frame_Bytes (Raw);
      end if;
   end Clamp_Frame_Bytes;

   procedure Parse_Configuration
     (Data     : Byte_Array;
      Topology : out Camera_Topology;
      Status   : out Parse_Status)
   is
      type Section_Kind is (Sec_Other, Sec_VC, Sec_VS);

      Cur_Section       : Section_Kind := Sec_Other;
      Cur_If_No         : Interface_Number := 0;
      Cur_Alt           : Alternate_Setting := 0;
      Has_VC            : Boolean := False;
      Has_VS            : Boolean := False;
      Cur_Fmt_Index     : Format_Index := 0;
      Cur_Fmt_Pixel     : Pixel_Format := Format_Unknown;
      Out_Top           : Camera_Topology;
   begin
      Topology := (others => <>);
      Status := Malformed_Descriptor;

      if Data'Length < 9 or else Data'Length > Max_Descriptor_Bytes then
         return;
      end if;

      declare
         Frame    : constant Byte_Array (0 .. Data'Length - 1) := Data;
         Total_L  : constant Natural := Natural (Read_U16_LE (Frame, 2));
         Pos      : Natural := 0;
      begin
         if Frame (0) < 9 or else Frame (1) /= 2 or else Total_L /= Frame'Length then
            return;
         end if;

         Pos := Natural (Frame (0));

         while Pos < Frame'Length loop
            pragma Loop_Invariant (Pos <= Frame'Length);
            pragma Loop_Invariant (Out_Top.Format_Total <= Max_Formats);
            pragma Loop_Invariant (Out_Top.Frame_Total <= Max_Frames);
            pragma Loop_Invariant (Out_Top.Alt_Total <= Max_Alt_Settings);

            if Frame'Length - Pos < 2 then
               return;
            end if;

            declare
               Desc_Len  : constant Natural := Natural (Frame (Pos));
               Desc_Type : constant Unsigned_8 := Frame (Pos + 1);
            begin
               if Desc_Len < 2 or else Desc_Len > Frame'Length - Pos then
                  return;
               end if;

               case Desc_Type is
                  when 16#04# =>
                     --  Standard Interface Descriptor
                     if Desc_Len < 9 then
                        return;
                     end if;
                     declare
                        If_No    : constant Interface_Number := Interface_Number (Frame (Pos + 2));
                        Alt_No   : constant Alternate_Setting := Alternate_Setting (Frame (Pos + 3));
                        If_Class : constant Unsigned_8 := Frame (Pos + 5);
                        If_Sub   : constant Unsigned_8 := Frame (Pos + 6);
                     begin
                        Cur_If_No := If_No;
                        Cur_Alt := Alt_No;
                        if If_Class = USB_Class_Video and then If_Sub = USB_Subclass_VideoControl then
                           Cur_Section := Sec_VC;
                           if not Has_VC then
                              Has_VC := True;
                              Out_Top.Control_Interface := If_No;
                           end if;
                        elsif If_Class = USB_Class_Video and then If_Sub = USB_Subclass_VideoStreaming then
                           Cur_Section := Sec_VS;
                           if not Has_VS then
                              Has_VS := True;
                              Out_Top.Streaming_Interface := If_No;
                           elsif Out_Top.Streaming_Interface /= If_No then
                              --  Focus on the primary VideoStreaming interface
                              Cur_Section := Sec_Other;
                           end if;
                        else
                           Cur_Section := Sec_Other;
                        end if;
                     end;

                  when CS_Interface_Descriptor =>
                     if Desc_Len >= 3 then
                        declare
                           Subtype_Code : constant Unsigned_8 := Frame (Pos + 2);
                        begin
                           if Cur_Section = Sec_VC and then Subtype_Code = VC_Header_Subtype then
                              --  VC_HEADER: bcdUVC at +3..+4, bInCollection at +11, baInterfaceNr(1) at +12
                              if Desc_Len >= 12 then
                                 Out_Top.Version := Decode_UVC_Version (Read_U16_LE (Frame, Pos + 3));
                                 if Desc_Len >= 13 and then Frame (Pos + 11) >= 1 and then not Has_VS then
                                    Out_Top.Streaming_Interface := Interface_Number (Frame (Pos + 12));
                                 end if;
                              end if;
                           elsif Cur_Section = Sec_VS then
                              if Subtype_Code = VS_Input_Header_Subtype and then Desc_Len >= 13 then
                                 --  VS_INPUT_HEADER: bEndpointAddress at +6
                                 if Out_Top.Streaming_Endpoint = 0 then
                                    Out_Top.Streaming_Endpoint := Endpoint_Address (Frame (Pos + 6));
                                 end if;
                              elsif Subtype_Code = VS_Format_Uncompressed and then Desc_Len >= 27 then
                                 --  VS_FORMAT_UNCOMPRESSED:
                                 --    +3: bFormatIndex, +5..+20: guidFormat, +21: bBitsPerPixel, +22: bDefaultFrameIndex
                                 declare
                                    F_Idx : constant Format_Index := Format_Index (Frame (Pos + 3));
                                    BPP   : constant Natural := Natural'Min (64, Natural (Frame (Pos + 21)));
                                    Def_F : constant Frame_Index := Frame_Index (Frame (Pos + 22));
                                    Pix   : Pixel_Format := Format_Unknown;
                                 begin
                                    if Match_GUID (Frame, Pos + 5, GUID_YUY2) then
                                       Pix := Format_YUY2;
                                    elsif Match_GUID (Frame, Pos + 5, GUID_NV12) then
                                       Pix := Format_NV12;
                                    end if;
                                    Cur_Fmt_Index := F_Idx;
                                    Cur_Fmt_Pixel := Pix;
                                    if F_Idx in Valid_Format_Index and then Out_Top.Format_Total < Max_Formats then
                                       Out_Top.Format_Total := Out_Top.Format_Total + 1;
                                       Out_Top.Formats (Out_Top.Format_Total) :=
                                         (Present       => True,
                                          Index         => F_Idx,
                                          Pixel_Fmt     => Pix,
                                          Bits_Per_Px   => BPP,
                                          Default_Frame => Def_F);
                                    end if;
                                 end;
                              elsif Subtype_Code = VS_Format_MJPEG and then Desc_Len >= 11 then
                                 --  VS_FORMAT_MJPEG: +3: bFormatIndex, +6: bDefaultFrameIndex
                                 declare
                                    F_Idx : constant Format_Index := Format_Index (Frame (Pos + 3));
                                    Def_F : constant Frame_Index := Frame_Index (Frame (Pos + 6));
                                 begin
                                    Cur_Fmt_Index := F_Idx;
                                    Cur_Fmt_Pixel := Format_MJPEG;
                                    if F_Idx in Valid_Format_Index and then Out_Top.Format_Total < Max_Formats then
                                       Out_Top.Format_Total := Out_Top.Format_Total + 1;
                                       Out_Top.Formats (Out_Top.Format_Total) :=
                                         (Present       => True,
                                          Index         => F_Idx,
                                          Pixel_Fmt     => Format_MJPEG,
                                          Bits_Per_Px   => 0,
                                          Default_Frame => Def_F);
                                    end if;
                                 end;
                              elsif (Subtype_Code = VS_Frame_Uncompressed
                                     or else Subtype_Code = VS_Frame_MJPEG)
                                and then Desc_Len >= 26
                              then
                                 --  VS_FRAME_UNCOMPRESSED / VS_FRAME_MJPEG common header:
                                 --    +3: bFrameIndex, +5..+6: wWidth, +7..+8: wHeight,
                                 --    +17..+20: dwMaxVideoFrameBufferSize,
                                 --    +21..+24: dwDefaultFrameInterval
                                 declare
                                    Fr_Idx : constant Frame_Index := Frame_Index (Frame (Pos + 3));
                                    Raw_W  : constant Natural := Natural (Read_U16_LE (Frame, Pos + 5));
                                    Raw_H  : constant Natural := Natural (Read_U16_LE (Frame, Pos + 7));
                                    Raw_Sz : constant Unsigned_32 := Read_U32_LE (Frame, Pos + 17);
                                    Raw_Iv : constant Unsigned_32 := Read_U32_LE (Frame, Pos + 21);
                                    Fmt_P  : constant Pixel_Format :=
                                      (if Subtype_Code = VS_Frame_MJPEG then Format_MJPEG else Cur_Fmt_Pixel);
                                 begin
                                    if Cur_Fmt_Index in Valid_Format_Index
                                      and then Fr_Idx in Valid_Frame_Index
                                      and then Raw_W in 1 .. Natural (Frame_Width'Last)
                                      and then Raw_H in 1 .. Natural (Frame_Height'Last)
                                      and then Out_Top.Frame_Total < Max_Frames
                                    then
                                       Out_Top.Frame_Total := Out_Top.Frame_Total + 1;
                                       Out_Top.Frames (Out_Top.Frame_Total) :=
                                         (Present          => True,
                                          Parent_Format    => Cur_Fmt_Index,
                                          Index            => Fr_Idx,
                                          Pixel_Fmt        => Fmt_P,
                                          Width            => Frame_Width (Raw_W),
                                          Height           => Frame_Height (Raw_H),
                                          Max_Frame_Size   => Clamp_Frame_Bytes (Raw_Sz),
                                          Default_Interval => Clamp_Interval (Raw_Iv));
                                    end if;
                                 end;
                              end if;
                           end if;
                        end;
                     end if;

                  when 16#05# =>
                     --  Standard Endpoint Descriptor: capture VideoStreaming Isoch IN alt settings
                     if Desc_Len < 7 then
                        return;
                     end if;
                     if Cur_Section = Sec_VS and then Cur_Alt /= 0 then
                        declare
                           Addr    : constant Unsigned_8 := Frame (Pos + 2);
                           Attrs   : constant Unsigned_8 := Frame (Pos + 3);
                           Raw_Pkt : constant Natural := Natural (Read_U16_LE (Frame, Pos + 4));
                           Pkt     : constant Natural := Raw_Pkt mod 2048;
                           Burst   : constant Natural := (Raw_Pkt / 2048) mod 4;
                           Iv      : constant USB_Interval := USB_Interval (Frame (Pos + 6));
                        begin
                           --  Isochronous (bits 1:0 = 1) IN (bit 7 = 1), valid EP number & packet size
                           if (Attrs and 16#03#) = 1
                             and then (Addr and 16#80#) /= 0
                             and then (Addr and 16#70#) = 0
                             and then (Addr and 16#0F#) /= 0
                             and then Pkt in 1 .. 1024
                             and then Burst <= 2
                             and then Out_Top.Alt_Total < Max_Alt_Settings
                           then
                              declare
                                 ESIT : constant Packet_Bytes_Per_Interval :=
                                   Packet_Bytes_Per_Interval ((Burst + 1) * Pkt);
                              begin
                                 Out_Top.Alt_Total := Out_Top.Alt_Total + 1;
                                 Out_Top.Alts (Out_Top.Alt_Total) :=
                                   (Present      => True,
                                    Interface_No => Cur_If_No,
                                    Alt          => Cur_Alt,
                                    Endpoint     => Endpoint_Address (Addr),
                                    Packet_Bytes => Pkt,
                                    Max_Burst    => High_Speed_Burst (Burst),
                                    ESIT_Bytes   => ESIT,
                                    Interval     => (if Iv = 0 then 1 else Iv));
                                 if Out_Top.Streaming_Endpoint = 0 then
                                    Out_Top.Streaming_Endpoint := Endpoint_Address (Addr);
                                 end if;
                              end;
                           end if;
                        end;
                     end if;

                  when 16#02# =>
                     --  A nested Configuration descriptor is malformed.
                     return;

                  when others =>
                     null;
               end case;

               Pos := Pos + Desc_Len;
            end;
         end loop;
      end;

      if Has_VC and then Has_VS and then Out_Top.Alt_Total > 0 then
         Out_Top.Present := True;
         if Out_Top.Version = UVC_Unknown then
            Out_Top.Version := UVC_1_1;
         end if;
         Topology := Out_Top;
         Status := Parsed_OK;
      else
         Topology := (others => <>);
         Status := No_UVC_Device;
      end if;
   end Parse_Configuration;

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
   is
      Best_Score : Unsigned_64 := Unsigned_64'Last;
   begin
      Selected := (others => <>);
      Found := False;
      if not Topology.Present or else Topology.Frame_Total = 0 then
         return;
      end if;

      for I in 1 .. Topology.Frame_Total loop
         pragma Loop_Invariant
           (if Found then
              Selected.Present
              and then Selected.Parent_Format in Valid_Format_Index
              and then Selected.Index in Valid_Frame_Index
              and then Selected.Width in 1 .. Max_W
              and then Selected.Height in 1 .. Max_H
              and then Selected.Pixel_Fmt /= Format_Unknown);
         declare
            F : constant Frame_Descriptor := Topology.Frames (I);
         begin
            if F.Present
              and then F.Parent_Format in Valid_Format_Index
              and then F.Index in Valid_Frame_Index
              and then F.Pixel_Fmt in Format_YUY2 | Format_NV12 | Format_MJPEG
              and then F.Width in 1 .. Max_W
              and then F.Height in 1 .. Max_H
              and then (F.Max_Frame_Size = 0 or else F.Max_Frame_Size <= Max_Bytes)
            then
               declare
                  DW : constant Unsigned_64 :=
                    (if F.Width >= Prefer_W then Unsigned_64 (F.Width - Prefer_W)
                     else Unsigned_64 (Prefer_W - F.Width));
                  DH : constant Unsigned_64 :=
                    (if F.Height >= Prefer_H then Unsigned_64 (F.Height - Prefer_H)
                     else Unsigned_64 (Prefer_H - F.Height));
                  Fmt_Penalty : Unsigned_64 := 0;
                  Score       : Unsigned_64;
               begin
                  if Prefer_Raw then
                     if F.Pixel_Fmt = Format_YUY2 then
                        Fmt_Penalty := 0;
                     elsif F.Pixel_Fmt = Format_MJPEG then
                        Fmt_Penalty := 1_000;
                     else
                        Fmt_Penalty := 2_000;
                     end if;
                  else
                     if F.Pixel_Fmt = Format_MJPEG then
                        Fmt_Penalty := 0;
                     elsif F.Pixel_Fmt = Format_YUY2 then
                        Fmt_Penalty := 1_000;
                     else
                        Fmt_Penalty := 2_000;
                     end if;
                  end if;
                  Score := (DW + DH) * 10 + Fmt_Penalty;
                  if not Found or else Score < Best_Score then
                     Selected := F;
                     Best_Score := Score;
                     Found := True;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Select_Best_Mode;

   procedure Select_Alt_Setting
     (Topology     : Camera_Topology;
      Needed_Bytes : Max_Payload_Bytes;
      Selected     : out Alt_Setting_Descriptor;
      Found        : out Boolean)
   is
      Have_Match   : Boolean := False;
      Best_Match   : Alt_Setting_Descriptor := (others => <>);
      Have_Max     : Boolean := False;
      Max_Alt      : Alt_Setting_Descriptor := (others => <>);
   begin
      Selected := (others => <>);
      Found := False;
      if not Topology.Present or else Topology.Alt_Total = 0 then
         return;
      end if;

      for I in 1 .. Topology.Alt_Total loop
         pragma Loop_Invariant
           (if Have_Match then
              Best_Match.Present
              and then Best_Match.Alt /= 0
              and then Best_Match.Endpoint /= 0
              and then Best_Match.Packet_Bytes in 1 .. 1024
              and then Best_Match.ESIT_Bytes >= 1);
         pragma Loop_Invariant
           (if Have_Max then
              Max_Alt.Present
              and then Max_Alt.Alt /= 0
              and then Max_Alt.Endpoint /= 0
              and then Max_Alt.Packet_Bytes in 1 .. 1024
              and then Max_Alt.ESIT_Bytes >= 1);
         declare
            A : constant Alt_Setting_Descriptor := Topology.Alts (I);
         begin
            if A.Present
              and then A.Alt /= 0
              and then A.Endpoint /= 0
              and then A.Packet_Bytes in 1 .. 1024
              and then A.ESIT_Bytes >= 1
            then
               if Natural (A.ESIT_Bytes) >= Natural (Needed_Bytes) then
                  if not Have_Match or else A.ESIT_Bytes < Best_Match.ESIT_Bytes then
                     Best_Match := A;
                     Have_Match := True;
                  end if;
               end if;
               if not Have_Max or else A.ESIT_Bytes > Max_Alt.ESIT_Bytes then
                  Max_Alt := A;
                  Have_Max := True;
               end if;
            end if;
         end;
      end loop;

      if Have_Match then
         Selected := Best_Match;
         Found := True;
      elsif Have_Max then
         Selected := Max_Alt;
         Found := True;
      end if;
   end Select_Alt_Setting;

end UVC_Descriptors;
