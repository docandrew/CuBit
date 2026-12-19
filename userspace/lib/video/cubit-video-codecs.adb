------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Ada FFI bindings implementation for `cubit-video-codecs` (`rav1d` AV1 +
--  `rusty_h264-decoder` H.264).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces.C;

package body CuBit.Video.Codecs is
   use type Interfaces.Unsigned_32;
   use type Interfaces.C.int;
   use type System.Address;

   CAP_H264 : constant Interfaces.Unsigned_32 := 1;
   CAP_AV1  : constant Interfaces.Unsigned_32 := 2;

   function C_Codecs_Caps return Interfaces.Unsigned_32
     with Import, Convention => C, External_Name => "cubit_video_codecs_caps";

   function C_Decode_H264
     (Data       : System.Address;
      Len        : Interfaces.C.size_t;
      Out_ARGB   : System.Address;
      Max_Pixels : Interfaces.C.size_t;
      Out_W      : access Interfaces.Unsigned_32;
      Out_H      : access Interfaces.Unsigned_32) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_video_decode_h264";

   function C_Decode_AV1
     (Data       : System.Address;
      Len        : Interfaces.C.size_t;
      Out_ARGB   : System.Address;
      Max_Pixels : Interfaces.C.size_t;
      Out_W      : access Interfaces.Unsigned_32;
      Out_H      : access Interfaces.Unsigned_32) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_video_decode_av1";

   function C_H264_Open return System.Address
     with Import, Convention => C, External_Name => "cubit_h264_open";

   function C_H264_Decode_AU
     (Ctx        : System.Address;
      Data       : System.Address;
      Len        : Interfaces.C.size_t;
      Out_ARGB   : System.Address;
      Max_Pixels : Interfaces.C.size_t;
      Out_W      : access Interfaces.Unsigned_32;
      Out_H      : access Interfaces.Unsigned_32) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_h264_decode_au";

   procedure C_H264_Close (Ctx : System.Address)
     with Import, Convention => C, External_Name => "cubit_h264_close";

   function C_AV1_Open return System.Address
     with Import, Convention => C, External_Name => "cubit_av1_open";

   function C_AV1_Open_MT
     (N_Threads       : Interfaces.Unsigned_32;
      Max_Frame_Delay : Interfaces.Unsigned_32) return System.Address
     with Import, Convention => C, External_Name => "cubit_av1_open_mt";

   function C_AV1_Send_TU
     (Ctx  : System.Address;
      Data : System.Address;
      Len  : Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_av1_send_tu";

   function C_AV1_Decode_TU
     (Ctx        : System.Address;
      Data       : System.Address;
      Len        : Interfaces.C.size_t;
      Out_ARGB   : System.Address;
      Max_Pixels : Interfaces.C.size_t;
      Out_W      : access Interfaces.Unsigned_32;
      Out_H      : access Interfaces.Unsigned_32) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_av1_decode_tu";

   function C_AV1_Drain
     (Ctx        : System.Address;
      Out_ARGB   : System.Address;
      Max_Pixels : Interfaces.C.size_t;
      Out_W      : access Interfaces.Unsigned_32;
      Out_H      : access Interfaces.Unsigned_32) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_av1_drain";

   procedure C_AV1_Flush (Ctx : System.Address)
     with Import, Convention => C, External_Name => "cubit_av1_flush";

   procedure C_AV1_Close (Ctx : System.Address)
     with Import, Convention => C, External_Name => "cubit_av1_close";

   function Has_H264_Decoder return Boolean is
     ((C_Codecs_Caps and CAP_H264) /= 0);

   function Has_AV1_Decoder return Boolean is
     ((C_Codecs_Caps and CAP_AV1) /= 0);

   procedure Decode_H264_AnnexB
     (Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      W  : aliased Interfaces.Unsigned_32 := 0;
      H  : aliased Interfaces.Unsigned_32 := 0;
      RC : Interfaces.C.int;
   begin
      Width  := 0;
      Height := 0;
      Ok     := False;
      if Data'Length = 0 or else Out_Pixels'Length = 0 then
         return;
      end if;
      RC := C_Decode_H264
        (Data (Data'First)'Address,
         Interfaces.C.size_t (Data'Length),
         Out_Pixels (Out_Pixels'First)'Address,
         Interfaces.C.size_t (Out_Pixels'Length),
         W'Access,
         H'Access);
      if RC = 0 and then W > 0 and then H > 0 then
         Width  := Natural (W);
         Height := Natural (H);
         Ok     := True;
      end if;
   end Decode_H264_AnnexB;

   procedure Decode_AV1_Temporal_Unit
     (Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      W  : aliased Interfaces.Unsigned_32 := 0;
      H  : aliased Interfaces.Unsigned_32 := 0;
      RC : Interfaces.C.int;
   begin
      Width  := 0;
      Height := 0;
      Ok     := False;
      if Data'Length = 0 or else Out_Pixels'Length = 0 then
         return;
      end if;
      RC := C_Decode_AV1
        (Data (Data'First)'Address,
         Interfaces.C.size_t (Data'Length),
         Out_Pixels (Out_Pixels'First)'Address,
         Interfaces.C.size_t (Out_Pixels'Length),
         W'Access,
         H'Access);
      if RC = 0 and then W > 0 and then H > 0 then
         Width  := Natural (W);
         Height := Natural (H);
         Ok     := True;
      end if;
   end Decode_AV1_Temporal_Unit;

   procedure Open (Dec : in out H264_Decoder; Ok : out Boolean) is
   begin
      Close (Dec);
      Dec.Handle := C_H264_Open;
      Ok := (Dec.Handle /= System.Null_Address);
   end Open;

   procedure Decode_AU
     (Dec        : in out H264_Decoder;
      Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      W  : aliased Interfaces.Unsigned_32 := 0;
      H  : aliased Interfaces.Unsigned_32 := 0;
      RC : Interfaces.C.int;
   begin
      Width  := 0;
      Height := 0;
      Ok     := False;
      if Dec.Handle = System.Null_Address or else Data'Length = 0 or else Out_Pixels'Length = 0 then
         return;
      end if;
      RC := C_H264_Decode_AU
        (Dec.Handle,
         Data (Data'First)'Address,
         Interfaces.C.size_t (Data'Length),
         Out_Pixels (Out_Pixels'First)'Address,
         Interfaces.C.size_t (Out_Pixels'Length),
         W'Access,
         H'Access);
      if RC = 0 and then W > 0 and then H > 0 then
         Width  := Natural (W);
         Height := Natural (H);
         Ok     := True;
      end if;
   end Decode_AU;

   procedure Close (Dec : in out H264_Decoder) is
   begin
      if Dec.Handle /= System.Null_Address then
         C_H264_Close (Dec.Handle);
         Dec.Handle := System.Null_Address;
      end if;
   end Close;

   procedure Open (Dec : in out AV1_Decoder; Ok : out Boolean) is
   begin
      Close (Dec);
      Dec.Handle := C_AV1_Open;
      Ok := (Dec.Handle /= System.Null_Address);
   end Open;

   procedure Open_MT
     (Dec             : in out AV1_Decoder;
      Threads         : Natural := 0;
      Max_Frame_Delay : Natural := 0;
      Ok              : out Boolean)
   is
   begin
      Close (Dec);
      Dec.Handle := C_AV1_Open_MT
        (Interfaces.Unsigned_32 (Threads), Interfaces.Unsigned_32 (Max_Frame_Delay));
      Ok := (Dec.Handle /= System.Null_Address);
   end Open_MT;

   function Send_TU
     (Dec  : in out AV1_Decoder;
      Data : Byte_Array) return Send_Status
   is
      RC : Interfaces.C.int;
   begin
      if Dec.Handle = System.Null_Address or else Data'Length = 0 then
         return Send_Error;
      end if;
      RC := C_AV1_Send_TU (Dec.Handle, Data (Data'First)'Address, Interfaces.C.size_t (Data'Length));
      if RC = 0 then
         return Send_Ok;
      elsif RC = 1 then
         return Send_Drain_First;
      else
         return Send_Error;
      end if;
   end Send_TU;

   procedure Decode_TU
     (Dec        : in out AV1_Decoder;
      Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      W  : aliased Interfaces.Unsigned_32 := 0;
      H  : aliased Interfaces.Unsigned_32 := 0;
      RC : Interfaces.C.int;
   begin
      Width  := 0;
      Height := 0;
      Ok     := False;
      if Dec.Handle = System.Null_Address or else Data'Length = 0 or else Out_Pixels'Length = 0 then
         return;
      end if;
      RC := C_AV1_Decode_TU
        (Dec.Handle,
         Data (Data'First)'Address,
         Interfaces.C.size_t (Data'Length),
         Out_Pixels (Out_Pixels'First)'Address,
         Interfaces.C.size_t (Out_Pixels'Length),
         W'Access,
         H'Access);
      if RC = 0 and then W > 0 and then H > 0 then
         Width  := Natural (W);
         Height := Natural (H);
         Ok     := True;
      end if;
   end Decode_TU;

   procedure Drain
     (Dec        : in out AV1_Decoder;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      W  : aliased Interfaces.Unsigned_32 := 0;
      H  : aliased Interfaces.Unsigned_32 := 0;
      RC : Interfaces.C.int;
   begin
      Width  := 0;
      Height := 0;
      Ok     := False;
      if Dec.Handle = System.Null_Address or else Out_Pixels'Length = 0 then
         return;
      end if;
      RC := C_AV1_Drain
        (Dec.Handle,
         Out_Pixels (Out_Pixels'First)'Address,
         Interfaces.C.size_t (Out_Pixels'Length),
         W'Access,
         H'Access);
      if RC = 0 and then W > 0 and then H > 0 then
         Width  := Natural (W);
         Height := Natural (H);
         Ok     := True;
      end if;
   end Drain;

   procedure Flush (Dec : in out AV1_Decoder) is
   begin
      if Dec.Handle /= System.Null_Address then
         C_AV1_Flush (Dec.Handle);
      end if;
   end Flush;

   procedure Close (Dec : in out AV1_Decoder) is
   begin
      if Dec.Handle /= System.Null_Address then
         C_AV1_Close (Dec.Handle);
         Dec.Handle := System.Null_Address;
      end if;
   end Close;
end CuBit.Video.Codecs;
