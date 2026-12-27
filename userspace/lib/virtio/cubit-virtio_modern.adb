------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System; use System;
with CuBit.Barriers;

package body CuBit.Virtio_Modern is

   --  VirtIO 1.0 PCI common configuration offsets (4.1.4.3).
   DEVICE_FEATURE_SELECT : constant Integer_Address := 16#00#;
   DEVICE_FEATURE        : constant Integer_Address := 16#04#;
   DRIVER_FEATURE_SELECT : constant Integer_Address := 16#08#;
   DRIVER_FEATURE        : constant Integer_Address := 16#0C#;
   MSIX_CONFIG           : constant Integer_Address := 16#10#;
   REG_DEVICE_STATUS     : constant Integer_Address := 16#14#;
   QUEUE_SELECT          : constant Integer_Address := 16#16#;
   QUEUE_SIZE_REG        : constant Integer_Address := 16#18#;
   QUEUE_MSIX_VECTOR     : constant Integer_Address := 16#1A#;
   QUEUE_ENABLE          : constant Integer_Address := 16#1C#;
   QUEUE_NOTIFY_OFF      : constant Integer_Address := 16#1E#;
   QUEUE_DESC            : constant Integer_Address := 16#20#;
   QUEUE_DRIVER          : constant Integer_Address := 16#28#;
   QUEUE_DEVICE          : constant Integer_Address := 16#30#;
   COMMON_SIZE           : constant Unsigned_64     := 16#38#;
   NOTIFY_WRITE          : constant Unsigned_64     := 2;
   RESET_POLLS           : constant                 := 1_000_000;

   function Addr (T : Transport; Offset : Integer_Address) return Address is
     (To_Address (T.Base + Offset));

   function R8 (T : Transport; Offset : Integer_Address) return Unsigned_8 is
     (CuBit.Barriers.MMIO_Read8 (Addr (T, Offset)));

   procedure W8 (T : Transport; Offset : Integer_Address; Value : Unsigned_8) is
   begin
      CuBit.Barriers.MMIO_Write8 (Addr (T, Offset), Value);
   end W8;

   function R16 (T : Transport; Offset : Integer_Address) return Unsigned_16 is
     (CuBit.Barriers.MMIO_Read16 (Addr (T, Offset)));

   procedure W16 (T : Transport; Offset : Integer_Address; Value : Unsigned_16) is
   begin
      CuBit.Barriers.MMIO_Write16 (Addr (T, Offset), Value);
   end W16;

   function R32 (T : Transport; Offset : Integer_Address) return Unsigned_32 is
     (CuBit.Barriers.MMIO_Read32 (Addr (T, Offset)));

   procedure W32 (T : Transport; Offset : Integer_Address; Value : Unsigned_32) is
   begin
      CuBit.Barriers.MMIO_Write32 (Addr (T, Offset), Value);
   end W32;

   --  64-bit fields written as two 32-bit writes, low first (VirtIO 1.0 4.1.3.1).
   procedure W64 (T : Transport; Offset : Integer_Address; Value : Unsigned_64) is
   begin
      W32 (T, Offset, Unsigned_32 (Value and 16#FFFF_FFFF#));
      W32 (T, Offset + 4, Unsigned_32 (Shift_Right (Value, 32)));
   end W64;

   function Fits (Mapped, Offset, Length : Unsigned_64) return Boolean is
     (Offset <= Mapped and then Length <= Mapped - Offset);

   procedure Bind
     (T                : out Transport;
      Base_Address     : Unsigned_64;
      Max_Mapped_Bytes : Unsigned_64;
      Common           : Unsigned_64;
      Device           : Unsigned_64;
      Notify           : Unsigned_64;
      Multiplier       : Unsigned_64;
      Mapped           : Unsigned_64;
      Min_Device_Bytes : Unsigned_64;
      OK               : out Boolean)
   is
   begin
      T := (others => <>);
      OK :=
        Mapped > 0
        and then Mapped <= Max_Mapped_Bytes
        and then Fits (Mapped, Common, COMMON_SIZE)
        and then Fits (Mapped, Device, Min_Device_Bytes)
        and then Fits (Mapped, Notify, NOTIFY_WRITE)
        and then Common mod 4 = 0
        and then Notify mod 2 = 0
        and then Multiplier mod 2 = 0
        and then Multiplier <= Mapped;

      if OK then
         T.Bound             := True;
         T.Base              := Integer_Address (Base_Address);
         T.Common_At         := Integer_Address (Common);
         T.Device_At         := Integer_Address (Device);
         T.Notify_At         := Integer_Address (Notify);
         T.Notify_Multiplier := Multiplier;
         T.Mapped_Bytes      := Mapped;
      end if;
   end Bind;

   procedure Reset (T : Transport) is
   begin
      if not T.Bound then
         return;
      end if;
      W8 (T, T.Common_At + REG_DEVICE_STATUS, Unsigned_8 (Status_Reset));
      for Poll in 1 .. RESET_POLLS loop
         exit when R8 (T, T.Common_At + REG_DEVICE_STATUS) = Unsigned_8 (Status_Reset);
      end loop;
   end Reset;

   procedure Negotiate
     (T        : Transport;
      Required : Feature_Bits;
      Optional : Feature_Bits;
      Accepted : out Feature_Bits;
      OK       : out Boolean)
   is
      Must    : constant Feature_Bits := Required or F_Version_1;
      Want    : constant Feature_Bits := Optional or F_Access_Platform;
      Low_F   : Unsigned_32;
      High_F  : Unsigned_32;
      Offered : Feature_Bits;
      Chosen  : Feature_Bits;
      Status  : Device_Status := Status_Acknowledge;
   begin
      Accepted := 0;
      OK := False;
      if not T.Bound then
         return;
      end if;

      Reset (T);
      W8 (T, T.Common_At + REG_DEVICE_STATUS, Unsigned_8 (Status));
      Status := Status or Status_Driver;
      W8 (T, T.Common_At + REG_DEVICE_STATUS, Unsigned_8 (Status));

      W32 (T, T.Common_At + DEVICE_FEATURE_SELECT, 0);
      Low_F := R32 (T, T.Common_At + DEVICE_FEATURE);
      W32 (T, T.Common_At + DEVICE_FEATURE_SELECT, 1);
      High_F := R32 (T, T.Common_At + DEVICE_FEATURE);
      Offered := Feature_Bits (Unsigned_64 (Low_F) or Shift_Left (Unsigned_64 (High_F), 32));

      if (Offered and Must) /= Must then
         return;
      end if;

      Chosen := Must or (Offered and Want);
      W32 (T, T.Common_At + DRIVER_FEATURE_SELECT, 0);
      W32 (T, T.Common_At + DRIVER_FEATURE, Unsigned_32 (Unsigned_64 (Chosen) and 16#FFFF_FFFF#));
      W32 (T, T.Common_At + DRIVER_FEATURE_SELECT, 1);
      W32 (T, T.Common_At + DRIVER_FEATURE, Unsigned_32 (Shift_Right (Unsigned_64 (Chosen), 32)));

      Status := Status or Status_Features_OK;
      W8 (T, T.Common_At + REG_DEVICE_STATUS, Unsigned_8 (Status));
      if (Device_Status (R8 (T, T.Common_At + REG_DEVICE_STATUS)) and Status_Features_OK) = 0 then
         return;
      end if;

      Accepted := Chosen;
      OK := True;
   end Negotiate;

   function Queue_Limit (T : Transport; Index : Queue_Index) return Unsigned_16 is
   begin
      if not T.Bound then
         return 0;
      end if;
      W16 (T, T.Common_At + QUEUE_SELECT, Unsigned_16 (Index));
      return R16 (T, T.Common_At + QUEUE_SIZE_REG);
   end Queue_Limit;

   procedure Setup_Queue
     (T           : in out Transport;
      Index       : Queue_Index;
      Size        : Ring_Capacity;
      Desc_Phys   : Unsigned_64;
      Driver_Phys : Unsigned_64;
      Device_Phys : Unsigned_64;
      Vector      : MSIX_Vector;
      OK          : out Boolean)
   is
      Notify_Offset : Unsigned_16;
      Offset        : Unsigned_64;
   begin
      OK := False;
      if not T.Bound or else not Is_Power_Of_Two (Size) then
         return;
      end if;
      W16 (T, T.Common_At + QUEUE_SELECT, Unsigned_16 (Index));
      if R16 (T, T.Common_At + QUEUE_SIZE_REG) < Unsigned_16 (Size) then
         return;
      end if;
      W16 (T, T.Common_At + QUEUE_SIZE_REG, Unsigned_16 (Size));
      W16 (T, T.Common_At + QUEUE_MSIX_VECTOR, Unsigned_16 (Vector));
      if Vector /= No_Vector
        and then MSIX_Vector (R16 (T, T.Common_At + QUEUE_MSIX_VECTOR)) /= Vector
      then
         return;
      end if;
      W64 (T, T.Common_At + QUEUE_DESC, Desc_Phys);
      W64 (T, T.Common_At + QUEUE_DRIVER, Driver_Phys);
      W64 (T, T.Common_At + QUEUE_DEVICE, Device_Phys);

      Notify_Offset := R16 (T, T.Common_At + QUEUE_NOTIFY_OFF);
      Offset := Unsigned_64 (T.Notify_At) + Unsigned_64 (Notify_Offset) * T.Notify_Multiplier;
      if not Fits (T.Mapped_Bytes, Offset, NOTIFY_WRITE) then
         return;
      end if;
      T.Notify_Address (Index) := Integer_Address (Offset);
      T.Notify_Ready (Index) := True;
      W16 (T, T.Common_At + QUEUE_ENABLE, 1);
      OK := True;
   end Setup_Queue;

   procedure Set_Config_Vector
     (T      : Transport;
      Vector : MSIX_Vector;
      OK     : out Boolean)
   is
   begin
      OK := False;
      if not T.Bound then
         return;
      end if;
      W16 (T, T.Common_At + MSIX_CONFIG, Unsigned_16 (Vector));
      if Vector = No_Vector then
         OK := True;
      else
         OK := MSIX_Vector (R16 (T, T.Common_At + MSIX_CONFIG)) = Vector;
      end if;
   end Set_Config_Vector;

   procedure Start (T : Transport) is
   begin
      if not T.Bound then
         return;
      end if;
      W8 (T, T.Common_At + REG_DEVICE_STATUS,
          R8 (T, T.Common_At + REG_DEVICE_STATUS) or Unsigned_8 (Status_Driver_OK));
   end Start;

   procedure Fail (T : Transport) is
   begin
      if not T.Bound then
         return;
      end if;
      W8 (T, T.Common_At + REG_DEVICE_STATUS,
          R8 (T, T.Common_At + REG_DEVICE_STATUS) or Unsigned_8 (Status_Failed));
   end Fail;

   procedure Notify (T : Transport; Index : Queue_Index) is
   begin
      if T.Bound and then T.Notify_Ready (Index) then
         CuBit.Barriers.Write_Barrier;
         W16 (T, T.Notify_Address (Index), Unsigned_16 (Index));
      end if;
   end Notify;

   function Device_Fits
     (T : Transport; Offset, Length : Unsigned_64) return Boolean
   is
   begin
      if not T.Bound then
         return False;
      end if;
      if Offset > T.Mapped_Bytes - Unsigned_64 (T.Device_At) then
         return False;
      end if;
      return Fits (T.Mapped_Bytes, Unsigned_64 (T.Device_At) + Offset, Length);
   end Device_Fits;

   function Device_Byte (T : Transport; Offset : Unsigned_64) return Unsigned_8 is
   begin
      if not Device_Fits (T, Offset, 1) then
         return 0;
      end if;
      return R8 (T, T.Device_At + Integer_Address (Offset));
   end Device_Byte;

   function Device_U16 (T : Transport; Offset : Unsigned_64) return Unsigned_16 is
      B0, B1 : Unsigned_8;
   begin
      if not Device_Fits (T, Offset, 2) then
         return 0;
      end if;
      --  Bytewise little-endian read handles arbitrary device config offsets safely.
      B0 := R8 (T, T.Device_At + Integer_Address (Offset));
      B1 := R8 (T, T.Device_At + Integer_Address (Offset + 1));
      return Unsigned_16 (B0) or Shift_Left (Unsigned_16 (B1), 8);
   end Device_U16;

   function Device_U32 (T : Transport; Offset : Unsigned_64) return Unsigned_32 is
      Lo, Hi : Unsigned_16;
   begin
      if not Device_Fits (T, Offset, 4) then
         return 0;
      end if;
      Lo := Device_U16 (T, Offset);
      Hi := Device_U16 (T, Offset + 2);
      return Unsigned_32 (Lo) or Shift_Left (Unsigned_32 (Hi), 16);
   end Device_U32;

end CuBit.Virtio_Modern;
