------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Firmware_Tables;

package body UEFI is

   use type System.Address;

   --  Low-level ABI trampolines in efi_crt0.{asm,S}
   function EFI_Call1 (Fn : System.Address; A1 : Unsigned_64) return EFI_Status
     with Import, Convention => C, External_Name => "efi_call1";
   function EFI_Call2 (Fn : System.Address; A1, A2 : Unsigned_64) return EFI_Status
     with Import, Convention => C, External_Name => "efi_call2";
   function EFI_Call3 (Fn : System.Address; A1, A2, A3 : Unsigned_64) return EFI_Status
     with Import, Convention => C, External_Name => "efi_call3";
   function EFI_Call4 (Fn : System.Address; A1, A2, A3, A4 : Unsigned_64) return EFI_Status
     with Import, Convention => C, External_Name => "efi_call4";
   function EFI_Call5 (Fn : System.Address; A1, A2, A3, A4, A5 : Unsigned_64) return EFI_Status
     with Import, Convention => C, External_Name => "efi_call5";
   procedure Serial_Putc (Ch : Unsigned_8)
     with Import, Convention => C, External_Name => "serial_putc";

   function Addr_To_U64 (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (To_Integer (A)));

   function U64_To_Addr (V : Unsigned_64) return System.Address is
     (To_Address (Integer_Address (V)));

   function Read_U8 (Base : System.Address; Offset : Storage_Offset) return Unsigned_8 is
      Val : Unsigned_8 with Import, Address => Base + Offset;
   begin
      return Val;
   end Read_U8;

   function Read_U16 (Base : System.Address; Offset : Storage_Offset) return Unsigned_16 is
      Val : Unsigned_16 with Import, Address => Base + Offset;
   begin
      return Val;
   end Read_U16;

   function Read_U32 (Base : System.Address; Offset : Storage_Offset) return Unsigned_32 is
      Val : Unsigned_32 with Import, Address => Base + Offset;
   begin
      return Val;
   end Read_U32;

   function Read_U64 (Base : System.Address; Offset : Storage_Offset) return Unsigned_64 is
      Val : Unsigned_64 with Import, Address => Base + Offset;
   begin
      return Val;
   end Read_U64;

   function Read_Ptr (Base : System.Address; Offset : Storage_Offset) return System.Address is
      Val : System.Address with Import, Address => Base + Offset;
   begin
      return Val;
   end Read_Ptr;

   --  UEFI 2.10 64-bit table offsets
   ST_ConIn_Off           : constant Storage_Offset := 48;
   ST_ConOut_Off          : constant Storage_Offset := 64;
   ST_RuntimeServices_Off : constant Storage_Offset := 88;
   ST_BootServices_Off    : constant Storage_Offset := 96;
   ST_NumTables_Off       : constant Storage_Offset := 104;
   ST_ConfigTable_Off     : constant Storage_Offset := 112;

   ConIn_ReadKeyStroke_Off : constant Storage_Offset := 8;
   ConOut_OutputString_Off : constant Storage_Offset := 8;

   BS_AllocatePages_Off    : constant Storage_Offset := 40;
   BS_FreePages_Off        : constant Storage_Offset := 48;
   BS_GetMemoryMap_Off     : constant Storage_Offset := 56;
   BS_FreePool_Off         : constant Storage_Offset := 72;
   BS_HandleProtocol_Off   : constant Storage_Offset := 152;
   BS_ExitBootServices_Off : constant Storage_Offset := 232;
   BS_Stall_Off            : constant Storage_Offset := 248;
   BS_SetWatchdogTimer_Off : constant Storage_Offset := 256;
   BS_LocateProtocol_Off   : constant Storage_Offset := 320;

   Allocate_Max_Address : constant Unsigned_64 := 1;
   Allocate_Address     : constant Unsigned_64 := 2;
   Efi_Loader_Code      : constant Unsigned_64 := 1;
   Efi_Loader_Data      : constant Unsigned_64 := 2;

   RT_GetVariable_Off      : constant Storage_Offset := 72;
   RT_SetVariable_Off      : constant Storage_Offset := 88;
   RT_ResetSystem_Off      : constant Storage_Offset := 104;
   --  NV (0x1) | BS (0x2) — Boot-Services-Only Non-Volatile (inaccessible after ExitBootServices)
   EFI_Attr_NV_BS          : constant Unsigned_64 := 16#0000_0003#;
   --  NV (0x1) | BS (0x2) | RT (0x4)
   EFI_Attr_NV_BS_RT       : constant Unsigned_64 := 16#0000_0007#;
   --  NV (0x1) | BS (0x2) | RT (0x4) | TIME_BASED_AUTHENTICATED_WRITE_ACCESS (0x20)
   EFI_Attr_Auth_Write     : constant Unsigned_64 := 16#0000_0027#;
   --  EFI_Attr_Auth_Write | EFI_VARIABLE_APPEND_WRITE (0x40)
   EFI_Attr_Auth_Append    : constant Unsigned_64 := 16#0000_0067#;
   EFI_OsInd_Boot_To_FW_UI : constant Unsigned_64 := 16#0000_0000_0000_0001#;
   Efi_Reset_Warm          : constant Unsigned_64 := 1;
   Efi_Reset_Shutdown      : constant Unsigned_64 := 2;

   LoadedImage_DeviceHandle_Off : constant Storage_Offset := 24;
   SFS_OpenVolume_Off           : constant Storage_Offset := 8;
   File_Open_Off                : constant Storage_Offset := 8;
   File_Close_Off               : constant Storage_Offset := 16;
   File_Delete_Off              : constant Storage_Offset := 24;
   File_Read_Off                : constant Storage_Offset := 32;
   File_Write_Off               : constant Storage_Offset := 40;
   File_GetInfo_Off             : constant Storage_Offset := 64;
   File_Flush_Off               : constant Storage_Offset := 80;
   EFI_File_Mode_Read           : constant Unsigned_64 := 1;
   EFI_File_Mode_Write          : constant Unsigned_64 := 2;
   EFI_File_Mode_Create         : constant Unsigned_64 := 16#8000_0000_0000_0000#;

   TCG2_HashLogExtendEvent_Off  : constant Storage_Offset := 16;

   GOP_QueryMode_Off       : constant Storage_Offset := 0;
   GOP_SetMode_Off         : constant Storage_Offset := 8;
   GOP_Mode_Ptr_Off        : constant Storage_Offset := 24;
   GOP_Mode_MaxMode_Off    : constant Storage_Offset := 0;
   GOP_Mode_Index_Off      : constant Storage_Offset := 4;
   GOP_Mode_Info_Ptr_Off   : constant Storage_Offset := 8;
   GOP_Mode_FBBase_Off     : constant Storage_Offset := 24;
   GOP_Mode_FBSize_Off     : constant Storage_Offset := 32;
   GOP_Info_Width_Off      : constant Storage_Offset := 4;
   GOP_Info_Height_Off     : constant Storage_Offset := 8;
   GOP_Info_PixelFmt_Off   : constant Storage_Offset := 12;
   GOP_Info_ScanLine_Off   : constant Storage_Offset := 32;

   Pixel_BGRX_8888         : constant Unsigned_32 := 1;
   Efi_Conventional_Memory : constant Unsigned_32 := 7;

   --  Standard UEFI Protocol / Table GUIDs
   Loaded_Image_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#5B1B31A1#, Data2 => 16#9562#, Data3 => 16#11D2#,
      Data4 => [16#8E#, 16#3F#, 16#00#, 16#A0#, 16#C9#, 16#69#, 16#72#, 16#3B#]);

   Simple_FS_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#964E5B22#, Data2 => 16#6459#, Data3 => 16#11D2#,
      Data4 => [16#8E#, 16#39#, 16#00#, 16#A0#, 16#C9#, 16#69#, 16#72#, 16#3B#]);

   File_Info_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#09576E92#, Data2 => 16#6D3F#, Data3 => 16#11D2#,
      Data4 => [16#8E#, 16#39#, 16#00#, 16#A0#, 16#C9#, 16#69#, 16#72#, 16#3B#]);

   --  CuBit Owner GUID: c0b17001-5ec0-4b00-9a1e-c0b1705ec001
   CuBit_Owner_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#C0B17001#, Data2 => 16#5EC0#, Data3 => 16#4B00#,
      Data4 => [16#9A#, 16#1E#, 16#C0#, 16#B1#, 16#70#, 16#5E#, 16#C0#, 16#01#]);

   GOP_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#9042A9DE#, Data2 => 16#23DC#, Data3 => 16#4A38#,
      Data4 => [16#96#, 16#FB#, 16#7A#, 16#DE#, 16#D0#, 16#80#, 16#51#, 16#6A#]);

   ACPI_20_GUID : constant EFI_GUID :=
     (Data1 => 16#8868E871#, Data2 => 16#E4F1#, Data3 => 16#11D3#,
      Data4 => [16#BC#, 16#22#, 16#00#, 16#80#, 16#C7#, 16#3C#, 16#88#, 16#81#]);

   ACPI_10_GUID : constant EFI_GUID :=
     (Data1 => 16#EB9D2D30#, Data2 => 16#2D88#, Data3 => 16#11D3#,
      Data4 => [16#9A#, 16#16#, 16#00#, 16#90#, 16#27#, 16#3F#, 16#C1#, 16#4D#]);

   Global_Variable_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#8BE4DF61#, Data2 => 16#93CA#, Data3 => 16#11D2#,
      Data4 => [16#AA#, 16#0D#, 16#00#, 16#E0#, 16#98#, 16#03#, 16#2B#, 16#8C#]);

   Image_Security_DB_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#D719B2CB#, Data2 => 16#3D3A#, Data3 => 16#4596#,
      Data4 => [16#A3#, 16#BC#, 16#DA#, 16#D0#, 16#0E#, 16#67#, 16#65#, 16#6F#]);

   TCG2_Protocol_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#607F766C#, Data2 => 16#7455#, Data3 => 16#42BE#,
      Data4 => [16#93#, 16#0B#, 16#E4#, 16#D7#, 16#6D#, 16#B2#, 16#72#, 16#0F#]);

   --  Saved UEFI handles
   G_Image  : EFI_Handle := System.Null_Address;
   G_ST     : System.Address := System.Null_Address;
   G_BS     : System.Address := System.Null_Address;
   G_RT     : System.Address := System.Null_Address;
   G_ConIn         : System.Address := System.Null_Address;
   G_ConOut        : System.Address := System.Null_Address;
   G_Console_Muted : Boolean := False;

   --  Static memory map scratch buffer (64 KiB, zero dynamic allocation)
   Mem_Map_Bytes : constant := 65536;
   type Mem_Map_Buffer is array (0 .. Mem_Map_Bytes - 1) of Unsigned_8 with Alignment => 16;
   G_Mem_Map : aliased Mem_Map_Buffer := [others => 0];

   --  Last diagnostic error message from file/allocation helpers
   G_Last_Err     : String (1 .. 160) := [others => ' '];
   G_Last_Err_Len : Natural := 0;

   procedure Reset_Last_Error is
   begin
      G_Last_Err_Len := 0;
   end Reset_Last_Error;

   procedure Append_Err (S : String) is
   begin
      for C of S loop
         exit when G_Last_Err_Len >= G_Last_Err'Last;
         G_Last_Err_Len := G_Last_Err_Len + 1;
         G_Last_Err (G_Last_Err_Len) := C;
      end loop;
   end Append_Err;

   procedure Append_Err_Hex (Value : Unsigned_64) is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
      Buf : String (1 .. 16);
      V   : Unsigned_64 := Value;
      First : Natural := 16;
   begin
      for I in reverse 1 .. 16 loop
         Buf (I) := Hex (Natural (V and 16#F#) + 1);
         if (V and 16#F#) /= 0 then
            First := I;
         end if;
         V := Shift_Right (V, 4);
      end loop;
      Append_Err ("0x");
      Append_Err (Buf (First .. 16));
   end Append_Err_Hex;

   procedure Get_Last_Error
     (Buf : out String;
      Len : out Natural)
   is
      N : constant Natural := Natural'Min (G_Last_Err_Len, Buf'Length);
   begin
      Buf := [others => ' '];
      for I in 1 .. N loop
         Buf (Buf'First + I - 1) := G_Last_Err (I);
      end loop;
      Len := N;
   end Get_Last_Error;

   function GUID_Equal (Addr : System.Address; Target : EFI_GUID) return Boolean is
   begin
      if Read_U32 (Addr, 0) /= Target.Data1
        or else Read_U16 (Addr, 4) /= Target.Data2
        or else Read_U16 (Addr, 6) /= Target.Data3
      then
         return False;
      end if;
      for I in 0 .. 7 loop
         if Read_U8 (Addr, Storage_Offset (8 + I)) /= Target.Data4 (I) then
            return False;
         end if;
      end loop;
      return True;
   end GUID_Equal;

   procedure Initialize (Image : EFI_Handle; Sys_Table : System.Address) is
   begin
      G_Image := Image;
      G_ST := Sys_Table;
      if Sys_Table /= System.Null_Address then
         G_ConIn  := Read_Ptr (Sys_Table, ST_ConIn_Off);
         G_ConOut := Read_Ptr (Sys_Table, ST_ConOut_Off);
         G_RT     := Read_Ptr (Sys_Table, ST_RuntimeServices_Off);
         G_BS     := Read_Ptr (Sys_Table, ST_BootServices_Off);
      end if;
   end Initialize;

   procedure Set_Console_Muted (Muted : Boolean) is
   begin
      G_Console_Muted := Muted;
   end Set_Console_Muted;

   procedure Put (Text : String) is
      type UTF16_Buf is array (0 .. 128) of Unsigned_16 with Convention => C;
      Buf : aliased UTF16_Buf;
      Pos : Natural := Text'First;
      Len : Natural;
      Fn  : System.Address;
      Ign : EFI_Status;
      pragma Unreferenced (Ign);
   begin
      if G_Console_Muted then
         for C of Text loop
            if C = ASCII.LF then
               Serial_Putc (13);
               Serial_Putc (10);
            else
               Serial_Putc (Unsigned_8 (Character'Pos (C)));
            end if;
         end loop;
         return;
      end if;
      if G_ConOut = System.Null_Address then
         return;
      end if;
      Fn := Read_Ptr (G_ConOut, ConOut_OutputString_Off);
      while Pos <= Text'Last loop
         Len := 0;
         while Pos <= Text'Last and then Len < 126 loop
            if Text (Pos) = ASCII.LF then
               Buf (Len) := 13;
               Len := Len + 1;
               Buf (Len) := 10;
               Len := Len + 1;
            else
               Buf (Len) := Unsigned_16 (Character'Pos (Text (Pos)));
               Len := Len + 1;
            end if;
            Pos := Pos + 1;
         end loop;
         Buf (Len) := 0;
         Ign := EFI_Call2 (Fn, Addr_To_U64 (G_ConOut), Addr_To_U64 (Buf'Address));
      end loop;
   end Put;

   procedure Put_Line (Text : String) is
   begin
      Put (Text);
      Put (ASCII.LF & "");
   end Put_Line;

   procedure Put_U64 (Value : Unsigned_64) is
      Buf : String (1 .. 20);
      Idx : Natural := 20;
      V   : Unsigned_64 := Value;
   begin
      if V = 0 then
         Put ("0");
         return;
      end if;
      while V > 0 and then Idx >= 1 loop
         Buf (Idx) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
         V := V / 10;
         if V > 0 then
            Idx := Idx - 1;
         end if;
      end loop;
      Put (Buf (Idx .. 20));
   end Put_U64;

   procedure Put_Hex64 (Value : Unsigned_64) is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
      Buf : String (1 .. 18);
      V   : Unsigned_64 := Value;
   begin
      Buf (1) := '0';
      Buf (2) := 'x';
      for I in reverse 3 .. 18 loop
         Buf (I) := Hex (Natural (V and 16#F#) + 1);
         V := Shift_Right (V, 4);
      end loop;
      Put (Buf);
   end Put_Hex64;

   procedure Disable_Watchdog is
      Fn  : System.Address;
      Ign : EFI_Status;
      pragma Unreferenced (Ign);
   begin
      if G_BS = System.Null_Address then
         return;
      end if;
      Fn := Read_Ptr (G_BS, BS_SetWatchdogTimer_Off);
      Ign := EFI_Call4 (Fn, 0, 0, 0, 0);
   end Disable_Watchdog;

   procedure Read_GOP_Current (GOP_Ptr : System.Address; Info : out GOP_Info) is
      Mode_Ptr : constant System.Address := Read_Ptr (GOP_Ptr, GOP_Mode_Ptr_Off);
   begin
      Info := (others => <>);
      if Mode_Ptr = System.Null_Address then
         return;
      end if;
      declare
         Info_Ptr : constant System.Address := Read_Ptr (Mode_Ptr, GOP_Mode_Info_Ptr_Off);
      begin
         if Info_Ptr = System.Null_Address then
            return;
         end if;
         Info.Present          := True;
         Info.Max_Mode         := Read_U32 (Mode_Ptr, GOP_Mode_MaxMode_Off);
         Info.Mode_Index       := Read_U32 (Mode_Ptr, GOP_Mode_Index_Off);
         Info.Framebuffer_Base := Read_U64 (Mode_Ptr, GOP_Mode_FBBase_Off);
         Info.Framebuffer_Size := Read_U64 (Mode_Ptr, GOP_Mode_FBSize_Off);
         Info.Width            := Read_U32 (Info_Ptr, GOP_Info_Width_Off);
         Info.Height           := Read_U32 (Info_Ptr, GOP_Info_Height_Off);
         Info.Pixel_Format     := Read_U32 (Info_Ptr, GOP_Info_PixelFmt_Off);
         Info.Pixels_Per_Scan  := Read_U32 (Info_Ptr, GOP_Info_ScanLine_Off);
      end;
   end Read_GOP_Current;

   procedure Query_GOP (Info : out GOP_Info) is
      Locate_Fn : System.Address;
      GOP_Ptr   : aliased System.Address := System.Null_Address;
      St        : EFI_Status;
   begin
      Info := (others => <>);
      if G_BS = System.Null_Address then
         return;
      end if;
      Locate_Fn := Read_Ptr (G_BS, BS_LocateProtocol_Off);
      St := EFI_Call3
        (Locate_Fn,
         Addr_To_U64 (GOP_GUID'Address),
         0,
         Addr_To_U64 (GOP_Ptr'Address));
      if St = EFI_Success and then GOP_Ptr /= System.Null_Address then
         Read_GOP_Current (GOP_Ptr, Info);
      end if;
   end Query_GOP;

   procedure Select_GOP_Mode (Info : out GOP_Info) is
      Locate_Fn : System.Address;
      GOP_Ptr   : aliased System.Address := System.Null_Address;
      St        : EFI_Status;
   begin
      Info := (others => <>);
      if G_BS = System.Null_Address then
         return;
      end if;
      Locate_Fn := Read_Ptr (G_BS, BS_LocateProtocol_Off);
      St := EFI_Call3
        (Locate_Fn,
         Addr_To_U64 (GOP_GUID'Address),
         0,
         Addr_To_U64 (GOP_Ptr'Address));
      if St /= EFI_Success or else GOP_Ptr = System.Null_Address then
         return;
      end if;

      Read_GOP_Current (GOP_Ptr, Info);
      --  Keep current mode if it is already BGRX_8888 and at least 1024x768
      if Info.Present and then Info.Pixel_Format = Pixel_BGRX_8888
        and then Info.Width >= 1024 and then Info.Height >= 768
        and then Info.Framebuffer_Base /= 0
      then
         return;
      end if;

      --  Otherwise search for the highest-resolution BGRX_8888 mode >= 1024x768
      declare
         Query_Fn    : constant System.Address := Read_Ptr (GOP_Ptr, GOP_QueryMode_Off);
         Set_Fn      : constant System.Address := Read_Ptr (GOP_Ptr, GOP_SetMode_Off);
         Free_Fn     : constant System.Address := Read_Ptr (G_BS, BS_FreePool_Off);
         Best_Mode   : Unsigned_32 := Info.Mode_Index;
         Best_Pixels : Unsigned_64 := 0;
         Found       : Boolean := False;
      begin
         for M in Unsigned_32 range 0 .. (if Info.Max_Mode > 0 then Info.Max_Mode - 1 else 0) loop
            declare
               Info_Size : aliased Unsigned_64 := 0;
               M_Info    : aliased System.Address := System.Null_Address;
               Q_St      : EFI_Status;
            begin
               Q_St := EFI_Call4
                 (Query_Fn,
                  Addr_To_U64 (GOP_Ptr),
                  Unsigned_64 (M),
                  Addr_To_U64 (Info_Size'Address),
                  Addr_To_U64 (M_Info'Address));
               if Q_St = EFI_Success and then M_Info /= System.Null_Address then
                  declare
                     W      : constant Unsigned_32 := Read_U32 (M_Info, GOP_Info_Width_Off);
                     H      : constant Unsigned_32 := Read_U32 (M_Info, GOP_Info_Height_Off);
                     Fmt    : constant Unsigned_32 := Read_U32 (M_Info, GOP_Info_PixelFmt_Off);
                     Pixels : constant Unsigned_64 := Unsigned_64 (W) * Unsigned_64 (H);
                     Ign    : EFI_Status;
                     pragma Unreferenced (Ign);
                  begin
                     if Fmt = Pixel_BGRX_8888 and then W >= 1024 and then H >= 768
                       and then Pixels > Best_Pixels
                     then
                        Best_Mode := M;
                        Best_Pixels := Pixels;
                        Found := True;
                     end if;
                     Ign := EFI_Call1 (Free_Fn, Addr_To_U64 (M_Info));
                  end;
               end if;
            end;
         end loop;
         if Found then
            declare
               S_St : constant EFI_Status :=
                 EFI_Call2 (Set_Fn, Addr_To_U64 (GOP_Ptr), Unsigned_64 (Best_Mode));
               pragma Unreferenced (S_St);
            begin
               Read_GOP_Current (GOP_Ptr, Info);
            end;
         end if;
      end;
   end Select_GOP_Mode;

   procedure Set_GOP_Mode
     (Target_Width  : Unsigned_32;
      Target_Height : Unsigned_32;
      Info          : in out GOP_Info)
   is
      Locate_Fn : System.Address;
      GOP_Ptr   : aliased System.Address := System.Null_Address;
      St        : EFI_Status;
   begin
      if G_BS = System.Null_Address or else Target_Width = 0 or else Target_Height = 0 then
         return;
      end if;
      Locate_Fn := Read_Ptr (G_BS, BS_LocateProtocol_Off);
      St := EFI_Call3
        (Locate_Fn,
         Addr_To_U64 (GOP_GUID'Address),
         0,
         Addr_To_U64 (GOP_Ptr'Address));
      if St /= EFI_Success or else GOP_Ptr = System.Null_Address then
         return;
      end if;

      Read_GOP_Current (GOP_Ptr, Info);
      if Info.Present and then Info.Pixel_Format = Pixel_BGRX_8888
        and then Info.Width = Target_Width and then Info.Height = Target_Height
      then
         return;
      end if;

      declare
         Query_Fn : constant System.Address := Read_Ptr (GOP_Ptr, GOP_QueryMode_Off);
         Set_Fn   : constant System.Address := Read_Ptr (GOP_Ptr, GOP_SetMode_Off);
         Free_Fn  : constant System.Address := Read_Ptr (G_BS, BS_FreePool_Off);
      begin
         for M in Unsigned_32 range 0 .. (if Info.Max_Mode > 0 then Info.Max_Mode - 1 else 0) loop
            declare
               Info_Size : aliased Unsigned_64 := 0;
               M_Info    : aliased System.Address := System.Null_Address;
               Q_St      : EFI_Status;
            begin
               Q_St := EFI_Call4
                 (Query_Fn,
                  Addr_To_U64 (GOP_Ptr),
                  Unsigned_64 (M),
                  Addr_To_U64 (Info_Size'Address),
                  Addr_To_U64 (M_Info'Address));
               if Q_St = EFI_Success and then M_Info /= System.Null_Address then
                  declare
                     W   : constant Unsigned_32 := Read_U32 (M_Info, GOP_Info_Width_Off);
                     H   : constant Unsigned_32 := Read_U32 (M_Info, GOP_Info_Height_Off);
                     Fmt : constant Unsigned_32 := Read_U32 (M_Info, GOP_Info_PixelFmt_Off);
                     Ign : EFI_Status;
                     pragma Unreferenced (Ign);
                  begin
                     Ign := EFI_Call1 (Free_Fn, Addr_To_U64 (M_Info));
                     if Fmt = Pixel_BGRX_8888 and then W = Target_Width and then H = Target_Height then
                        declare
                           S_St : constant EFI_Status :=
                             EFI_Call2 (Set_Fn, Addr_To_U64 (GOP_Ptr), Unsigned_64 (M));
                           pragma Unreferenced (S_St);
                        begin
                           Read_GOP_Current (GOP_Ptr, Info);
                        end;
                        return;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end;
   end Set_GOP_Mode;

   procedure Query_Memory_Map (Summary : out Memory_Summary) is
      Get_MM_Fn : System.Address;
      Map_Size  : aliased Unsigned_64 := Mem_Map_Bytes;
      Map_Key   : aliased Unsigned_64 := 0;
      Desc_Size : aliased Unsigned_64 := 0;
      Desc_Ver  : aliased Unsigned_32 := 0;
      St        : EFI_Status;
   begin
      Summary := (others => <>);
      if G_BS = System.Null_Address then
         return;
      end if;
      Get_MM_Fn := Read_Ptr (G_BS, BS_GetMemoryMap_Off);
      St := EFI_Call5
        (Get_MM_Fn,
         Addr_To_U64 (Map_Size'Address),
         Addr_To_U64 (G_Mem_Map'Address),
         Addr_To_U64 (Map_Key'Address),
         Addr_To_U64 (Desc_Size'Address),
         Addr_To_U64 (Desc_Ver'Address));
      if St /= EFI_Success or else Desc_Size < 40 or else Desc_Size > Map_Size then
         return;
      end if;

      Summary.OK := True;
      Summary.Descriptor_Size := Desc_Size;
      Summary.Descriptor_Count := Map_Size / Desc_Size;

      declare
         Offset : Unsigned_64 := 0;
         Pages  : Unsigned_64 := 0;
         Base   : constant System.Address := G_Mem_Map'Address;
      begin
         while Offset + Desc_Size <= Map_Size loop
            declare
               M_Type : constant Unsigned_32 := Read_U32 (Base, Storage_Offset (Offset));
               N_Page : constant Unsigned_64 := Read_U64 (Base, Storage_Offset (Offset + 24));
            begin
               if M_Type = Efi_Conventional_Memory then
                  Pages := Pages + N_Page;
               end if;
            end;
            Offset := Offset + Desc_Size;
         end loop;
         Summary.Usable_Pages := Pages;
         Summary.Usable_MiB := (Pages * 4096) / (1024 * 1024);
      end;
   end Query_Memory_Map;

   procedure Find_ACPI_RSDP (RSDP : out CuBit_Boot_Info.RSDP_Info) is
      Count : Unsigned_64;
      Table : System.Address;
      V1_Ptr : System.Address := System.Null_Address;
      V2_Ptr : System.Address := System.Null_Address;
   begin
      RSDP := (others => <>);
      if G_ST = System.Null_Address then
         return;
      end if;
      Count := Read_U64 (G_ST, ST_NumTables_Off);
      Table := Read_Ptr (G_ST, ST_ConfigTable_Off);
      if Table = System.Null_Address or else Count = 0 or else Count > 1024 then
         return;
      end if;

      for I in Unsigned_64 range 0 .. Count - 1 loop
         declare
            Entry_Addr : constant System.Address := Table + Storage_Offset (I * 24);
         begin
            if GUID_Equal (Entry_Addr, ACPI_20_GUID) then
               V2_Ptr := Read_Ptr (Entry_Addr, 16);
               exit;
            elsif GUID_Equal (Entry_Addr, ACPI_10_GUID) then
               V1_Ptr := Read_Ptr (Entry_Addr, 16);
            end if;
         end;
      end loop;

      if V2_Ptr /= System.Null_Address then
         declare
            Rev : constant Unsigned_8 := Read_U8 (V2_Ptr, 15);
            Len : constant Unsigned_32 := Read_U32 (V2_Ptr, 20);
         begin
            if Rev >= 2 and then Len >= 36 and then Len <= CuBit_Boot_Info.Max_RSDP_Bytes then
               RSDP.Present := True;
               RSDP.Is_V2   := True;
               RSDP.Length  := Natural (Len);
               for I in 0 .. Natural (Len) - 1 loop
                  RSDP.Data (I) := Read_U8 (V2_Ptr, Storage_Offset (I));
               end loop;
               return;
            end if;
         end;
      end if;

      if V1_Ptr /= System.Null_Address then
         RSDP.Present := True;
         RSDP.Is_V2   := False;
         RSDP.Length  := 20;
         for I in 0 .. 19 loop
            RSDP.Data (I) := Read_U8 (V1_Ptr, Storage_Offset (I));
         end loop;
      end if;
   end Find_ACPI_RSDP;

   procedure Query_BGRT
     (RSDP : CuBit_Boot_Info.RSDP_Info;
      Info : out BGRT_Info)
   is
      BGRT_Sig   : constant Unsigned_32 := 16#5452_4742#; --  "BGRT" little-endian
      Table_Addr : Unsigned_64 := 0;
      Entry_Size : Unsigned_64 := 4;

      function Read_RSDP_U32 (Off : Natural) return Unsigned_32 is
        (Unsigned_32 (RSDP.Data (Off))
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 1)), 8)
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 2)), 16)
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 3)), 24));

      function Read_RSDP_U64 (Off : Natural) return Unsigned_64 is
        (Unsigned_64 (Read_RSDP_U32 (Off))
         or Shift_Left (Unsigned_64 (Read_RSDP_U32 (Off + 4)), 32));
   begin
      Info := (others => <>);
      if not RSDP.Present then
         return;
      end if;

      if RSDP.Is_V2 and then RSDP.Length >= 32 then
         Table_Addr := Read_RSDP_U64 (24); --  XsdtAddress
         Entry_Size := 8;
      elsif RSDP.Length >= 20 then
         Table_Addr := Unsigned_64 (Read_RSDP_U32 (16)); --  RsdtAddress
         Entry_Size := 4;
      end if;

      if Table_Addr = 0 then
         return;
      end if;

      declare
         SDT_Base : constant System.Address := U64_To_Addr (Table_Addr);
         SDT_Len  : constant Unsigned_32 := Read_U32 (SDT_Base, 4);
         Offset   : Unsigned_64 := 36;
      begin
         if SDT_Len < 36 or else SDT_Len > 65536 then
            return;
         end if;
         while Offset + Entry_Size <= Unsigned_64 (SDT_Len) loop
            declare
               Ptr : constant Unsigned_64 :=
                 (if Entry_Size = 8
                  then Read_U64 (SDT_Base, Storage_Offset (Offset))
                  else Unsigned_64 (Read_U32 (SDT_Base, Storage_Offset (Offset))));
            begin
               if Ptr /= 0 then
                  declare
                     TBase : constant System.Address := U64_To_Addr (Ptr);
                     Sig   : constant Unsigned_32 := Read_U32 (TBase, 0);
                     TLen  : constant Unsigned_32 := Read_U32 (TBase, 4);
                  begin
                     if Sig = BGRT_Sig and then TLen >= 56 then
                        declare
                           Ver    : constant Unsigned_16 := Read_U16 (TBase, 36);
                           Status : constant Unsigned_8  := Read_U8  (TBase, 38);
                           Img_Ty : constant Unsigned_8  := Read_U8  (TBase, 39);
                        begin
                           if Ver = 1 and then Img_Ty = 0 then
                              Info.Present       := True;
                              Info.Displayed     := (Status and 1) /= 0;
                              Info.Image_Address := Read_U64 (TBase, 40);
                              Info.Offset_X      := Read_U32 (TBase, 48);
                              Info.Offset_Y      := Read_U32 (TBase, 52);
                              return;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
            Offset := Offset + Entry_Size;
         end loop;
      end;
   end Query_BGRT;

   procedure Query_SPCR_PL011
     (RSDP      : CuBit_Boot_Info.RSDP_Info;
      Phys_Base : out Unsigned_64;
      Found     : out Boolean)
   is
      SPCR_Sig   : constant Unsigned_32 := 16#5243_5053#; --  "SPCR" little-endian
      Table_Addr : Unsigned_64 := 0;
      Entry_Size : Unsigned_64 := 4;

      function Read_RSDP_U32 (Off : Natural) return Unsigned_32 is
        (Unsigned_32 (RSDP.Data (Off))
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 1)), 8)
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 2)), 16)
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 3)), 24));

      function Read_RSDP_U64 (Off : Natural) return Unsigned_64 is
        (Unsigned_64 (Read_RSDP_U32 (Off))
         or Shift_Left (Unsigned_64 (Read_RSDP_U32 (Off + 4)), 32));
   begin
      Phys_Base := 0;
      Found     := False;
      if not RSDP.Present then
         return;
      end if;

      if RSDP.Is_V2 and then RSDP.Length >= 32 then
         Table_Addr := Read_RSDP_U64 (24); --  XsdtAddress
         Entry_Size := 8;
      elsif RSDP.Length >= 20 then
         Table_Addr := Unsigned_64 (Read_RSDP_U32 (16)); --  RsdtAddress
         Entry_Size := 4;
      end if;

      if Table_Addr = 0 then
         return;
      end if;

      declare
         SDT_Base : constant System.Address := U64_To_Addr (Table_Addr);
         SDT_Len  : constant Unsigned_32 := Read_U32 (SDT_Base, 4);
         Offset   : Unsigned_64 := 36;
      begin
         if SDT_Len < 36 or else SDT_Len > 65536 then
            return;
         end if;
         while Offset + Entry_Size <= Unsigned_64 (SDT_Len) loop
            declare
               Ptr : constant Unsigned_64 :=
                 (if Entry_Size = 8
                  then Read_U64 (SDT_Base, Storage_Offset (Offset))
                  else Unsigned_64 (Read_U32 (SDT_Base, Storage_Offset (Offset))));
            begin
               if Ptr /= 0 then
                  declare
                     TBase : constant System.Address := U64_To_Addr (Ptr);
                     Sig   : constant Unsigned_32 := Read_U32 (TBase, 0);
                     TLen  : constant Unsigned_32 := Read_U32 (TBase, 4);
                  begin
                     if Sig = SPCR_Sig and then TLen >= 52 then
                        declare
                           If_Type  : constant Unsigned_8  := Read_U8  (TBase, 36);
                           Space_ID : constant Unsigned_8  := Read_U8  (TBase, 40);
                           --  BaseAddress.Address is at offset 44 (4-byte aligned,
                           --  assemble from two 32-bit reads to stay alignment-safe).
                           Addr_Lo  : constant Unsigned_32 := Read_U32 (TBase, 44);
                           Addr_Hi  : constant Unsigned_32 := Read_U32 (TBase, 48);
                           Addr     : constant Unsigned_64 :=
                             Unsigned_64 (Addr_Lo) or Shift_Left (Unsigned_64 (Addr_Hi), 32);
                        begin
                           --  0x03 = ARM PL011, 0x0D = SBSA 32-bit, 0x0E = SBSA Generic
                           if Space_ID = 0 and then Addr /= 0
                             and then If_Type in 16#03# | 16#0D# | 16#0E#
                           then
                              Phys_Base := Addr;
                              Found     := True;
                              return;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
            Offset := Offset + Entry_Size;
         end loop;
      end;
   end Query_SPCR_PL011;

   --  EDKII_IOMMU_PROTOCOL GUID: 4E939DE9-D948-4B0F-88ED-E6E1CE517C1E
   EDKII_IOMMU_GUID : aliased constant EFI_GUID :=
     (Data1 => 16#4E93_9DE9#,
      Data2 => 16#D948#,
      Data3 => 16#4B0F#,
      Data4 => (16#88#, 16#ED#, 16#E6#, 16#E1#, 16#CE#, 16#51#, 16#7C#, 16#1E#));

   procedure Discover_DMAR
     (RSDP        : CuBit_Boot_Info.RSDP_Info;
      Plan        : out Boot_Policy.PreBoot_DRHD_Plan;
      FW_IOMMU_Up : out Boolean)
   is
      DMAR_Sig   : constant Unsigned_32 := 16#5241_4D44#; --  "DMAR" little-endian
      Table_Addr : Unsigned_64 := 0;
      Entry_Size : Unsigned_64 := 4;
      IOMMU_Ptr  : aliased System.Address := System.Null_Address;
      St         : EFI_Status;

      function Read_RSDP_U32 (Off : Natural) return Unsigned_32 is
        (Unsigned_32 (RSDP.Data (Off))
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 1)), 8)
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 2)), 16)
         or Shift_Left (Unsigned_32 (RSDP.Data (Off + 3)), 24));

      function Read_RSDP_U64 (Off : Natural) return Unsigned_64 is
        (Unsigned_64 (Read_RSDP_U32 (Off))
         or Shift_Left (Unsigned_64 (Read_RSDP_U32 (Off + 4)), 32));
   begin
      Plan        := (others => <>);
      FW_IOMMU_Up := False;

      --  Check if UEFI firmware installed EDKII_IOMMU_PROTOCOL (informational)
      if G_BS /= System.Null_Address then
         St := EFI_Call3
           (Read_Ptr (G_BS, BS_LocateProtocol_Off),
            Addr_To_U64 (EDKII_IOMMU_GUID'Address),
            0,
            Addr_To_U64 (IOMMU_Ptr'Address));
         if St = EFI_Success and then IOMMU_Ptr /= System.Null_Address then
            FW_IOMMU_Up := True;
         end if;
      end if;

      if not RSDP.Present then
         return;
      end if;

      if RSDP.Is_V2 and then RSDP.Length >= 32 then
         Table_Addr := Read_RSDP_U64 (24); --  XsdtAddress
         Entry_Size := 8;
      elsif RSDP.Length >= 20 then
         Table_Addr := Unsigned_64 (Read_RSDP_U32 (16)); --  RsdtAddress
         Entry_Size := 4;
      end if;

      if Table_Addr = 0 then
         return;
      end if;

      declare
         SDT_Base : constant System.Address := U64_To_Addr (Table_Addr);
         SDT_Len  : constant Unsigned_32 := Read_U32 (SDT_Base, 4);
         Offset   : Unsigned_64 := 36;
      begin
         if SDT_Len < 36 or else SDT_Len > 65536 then
            return;
         end if;
         while Offset + Entry_Size <= Unsigned_64 (SDT_Len) loop
            declare
               Ptr : constant Unsigned_64 :=
                 (if Entry_Size = 8
                  then Read_U64 (SDT_Base, Storage_Offset (Offset))
                  else Unsigned_64 (Read_U32 (SDT_Base, Storage_Offset (Offset))));
            begin
               if Ptr /= 0 then
                  declare
                     TBase : constant System.Address := U64_To_Addr (Ptr);
                     Sig   : constant Unsigned_32 := Read_U32 (TBase, 0);
                     TLen  : constant Unsigned_32 := Read_U32 (TBase, 4);
                  begin
                     if Sig = DMAR_Sig and then TLen >= 48 and then TLen <= 4096 then
                        declare
                           Copy : Firmware_Tables.Bytes (1 .. Natural (TLen));
                        begin
                           for I in 0 .. Natural (TLen) - 1 loop
                              Copy (I + 1) := Read_U8 (TBase, Storage_Offset (I));
                           end loop;
                           Boot_Policy.Extract_PreBoot_DRHDs (Copy, Plan);
                           return;
                        end;
                     end if;
                  end;
               end if;
            end;
            Offset := Offset + Entry_Size;
         end loop;
      end;
   end Discover_DMAR;

   procedure Engage_PreBoot_VTD
     (Plan            : Boot_Policy.PreBoot_DRHD_Plan;
      Deny_Root_Page  : Unsigned_64;
      IGD_Root_Page   : Unsigned_64;
      IGD_Bus0_Page   : Unsigned_64;
      Protected_Units : out Natural)
   is
      CAP_Reg       : constant Storage_Offset := 16#08#;
      ECAP_Reg      : constant Storage_Offset := 16#10#;
      GCMD_Reg      : constant Storage_Offset := 16#18#;
      GSTS_Reg      : constant Storage_Offset := 16#1C#;
      RTADDR_Reg    : constant Storage_Offset := 16#20#;
      CCMD_Reg      : constant Storage_Offset := 16#28#;
      FSTS_Reg      : constant Storage_Offset := 16#34#;
      FECTL_Reg     : constant Storage_Offset := 16#38#;

      GCMD_TE       : constant Unsigned_32 := Shift_Left (1, 31);
      GCMD_SRTP     : constant Unsigned_32 := Shift_Left (1, 30);
      GCMD_WBF      : constant Unsigned_32 := Shift_Left (1, 27);
      GCMD_QIE      : constant Unsigned_32 := Shift_Left (1, 26);
      GCMD_IRE      : constant Unsigned_32 := Shift_Left (1, 25);
      Persist_Mask  : constant Unsigned_32 := 16#96FF_FFFF#;

      CAP_RWBF      : constant Unsigned_64 := Shift_Left (1, 4);
      ECAP_PT       : constant Unsigned_64 := Shift_Left (1, 6);
      CCMD_ICC      : constant Unsigned_64 := Shift_Left (1, 63);
      CCMD_Global   : constant Unsigned_64 := Shift_Left (1, 61);
      IOTLB_IVT     : constant Unsigned_64 := Shift_Left (1, 63);
      IOTLB_Global  : constant Unsigned_64 := Shift_Left (1, 60);
      IOTLB_DR      : constant Unsigned_64 := Shift_Left (1, 49);
      IOTLB_DW      : constant Unsigned_64 := Shift_Left (1, 48);
      FECTL_IM      : constant Unsigned_32 := Shift_Left (1, 31);

      Poll_Limit    : constant := 2_000_000;

      function MMIO_Read_32 (Base : Unsigned_64; Off : Storage_Offset) return Unsigned_32 is
         V : Unsigned_32 with Import, Volatile, Address => U64_To_Addr (Base) + Off;
      begin
         return V;
      end MMIO_Read_32;

      procedure MMIO_Write_32 (Base : Unsigned_64; Off : Storage_Offset; Val : Unsigned_32) is
         V : Unsigned_32 with Import, Volatile, Address => U64_To_Addr (Base) + Off;
      begin
         V := Val;
      end MMIO_Write_32;

      function MMIO_Read_64 (Base : Unsigned_64; Off : Storage_Offset) return Unsigned_64 is
         V : Unsigned_64 with Import, Volatile, Address => U64_To_Addr (Base) + Off;
      begin
         return V;
      end MMIO_Read_64;

      procedure MMIO_Write_64 (Base : Unsigned_64; Off : Storage_Offset; Val : Unsigned_64) is
         V : Unsigned_64 with Import, Volatile, Address => U64_To_Addr (Base) + Off;
      begin
         V := Val;
      end MMIO_Write_64;

      function Wait_GSTS (Base : Unsigned_64; Bit : Unsigned_32; Want_Set : Boolean) return Boolean is
      begin
         for I in 1 .. Poll_Limit loop
            declare
               Cur : constant Boolean := (MMIO_Read_32 (Base, GSTS_Reg) and Bit) /= 0;
            begin
               if Cur = Want_Set then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end Wait_GSTS;

      function Wait_Clear_64 (Base : Unsigned_64; Off : Storage_Offset; Bit : Unsigned_64) return Boolean is
      begin
         for I in 1 .. Poll_Limit loop
            if (MMIO_Read_64 (Base, Off) and Bit) = 0 then
               return True;
            end if;
         end loop;
         return False;
      end Wait_Clear_64;

      IGD_Prepared : Boolean := False;
   begin
      Protected_Units := 0;
      if not Plan.Valid or else Plan.Count = 0 or else Deny_Root_Page = 0 then
         return;
      end if;

      for U in 1 .. Plan.Count loop
         declare
            Base   : constant Unsigned_64 := Plan.Units (U).Register_Base;
            Status : constant Unsigned_32 := MMIO_Read_32 (Base, GSTS_Reg);
            Cap    : constant Unsigned_64 := MMIO_Read_64 (Base, CAP_Reg);
            ECap   : constant Unsigned_64 := MMIO_Read_64 (Base, ECAP_Reg);
            IRO    : constant Unsigned_64 := Shift_Right (ECap, 8) and 16#3FF#;
            IOTLB_Off : constant Storage_Offset := Storage_Offset (IRO * 16 + 8);
            Root_Use  : Unsigned_64 := Deny_Root_Page;
            SAGAW  : constant Unsigned_64 := Shift_Right (Cap, 8) and 16#1F#;
            AW     : Unsigned_64 := 0;
            OK     : Boolean := True;
         begin
            --  If firmware already enabled VT-d translation, preserve it.
            if (Status and GCMD_TE) /= 0 then
               Protected_Units := Protected_Units + 1;
            elsif (Status and GCMD_IRE) /= 0 then
               --  Do not disturb firmware interrupt remapping (matches kernel DMA_Remapping).
               null;
            else
               --  Disable firmware queued invalidation if left enabled.
               if (Status and GCMD_QIE) /= 0 then
                  MMIO_Write_32 (Base, GCMD_Reg, (Status and Persist_Mask) and (not GCMD_QIE));
                  OK := Wait_GSTS (Base, GCMD_QIE, False);
               end if;

               --  For INCLUDE_PCI_ALL units supporting Pass-Through, pass-through
               --  integrated graphics (00:02.0) so GOP scanout stays uninterrupted
               --  while blocking 100% of other PCIe/Thunderbolt/NVMe/USB DMA.
               if OK and then Plan.Units (U).Include_All
                 and then (ECap and ECAP_PT) /= 0
                 and then IGD_Root_Page /= 0 and then IGD_Bus0_Page /= 0
               then
                  if (SAGAW and 2#00100#) /= 0 then
                     AW := 2; --  4-level 48-bit
                  elsif (SAGAW and 2#00010#) /= 0 then
                     AW := 1; --  3-level 39-bit
                  end if;
                  if AW /= 0 then
                     if not IGD_Prepared then
                        --  Bus 0, Dev 2, Func 0 -> context entry index 16 (offset 256)
                        MMIO_Write_64 (IGD_Bus0_Page, 16 * 16,     16#09#); --  P=1, T=10b (Pass-Through)
                        MMIO_Write_64 (IGD_Bus0_Page, 16 * 16 + 8, AW or Shift_Left (1, 8)); --  AW | DID=1
                        --  Root entry 0 -> Bus 0 context table
                        MMIO_Write_64 (IGD_Root_Page, 0, (IGD_Bus0_Page and (not 16#FFF#)) or 1);
                        MMIO_Write_64 (IGD_Root_Page, 8, 0);
                        IGD_Prepared := True;
                     end if;
                     Root_Use := IGD_Root_Page;
                  end if;
               end if;

               --  Flush write buffers if required by CAP.RWBF.
               if OK and then (Cap and CAP_RWBF) /= 0 then
                  MMIO_Write_32 (Base, GCMD_Reg, (MMIO_Read_32 (Base, GSTS_Reg) and Persist_Mask) or GCMD_WBF);
                  OK := Wait_GSTS (Base, GCMD_WBF, False);
               end if;

               --  Mask fault interrupts and clear pending fault status before TE.
               if OK then
                  MMIO_Write_32 (Base, FECTL_Reg, MMIO_Read_32 (Base, FECTL_Reg) or FECTL_IM);
                  MMIO_Write_32 (Base, FSTS_Reg, 16#7F#);
                  MMIO_Write_64 (Base, RTADDR_Reg, Root_Use);
                  MMIO_Write_32 (Base, GCMD_Reg, (MMIO_Read_32 (Base, GSTS_Reg) and Persist_Mask) or GCMD_SRTP);
                  OK := Wait_GSTS (Base, GCMD_SRTP, True);
               end if;

               if OK then
                  MMIO_Write_64 (Base, CCMD_Reg, CCMD_ICC or CCMD_Global);
                  OK := Wait_Clear_64 (Base, CCMD_Reg, CCMD_ICC);
               end if;

               if OK and then IRO > 0 and then IRO < 256 then
                  MMIO_Write_64 (Base, IOTLB_Off, IOTLB_IVT or IOTLB_Global or IOTLB_DR or IOTLB_DW);
                  OK := Wait_Clear_64 (Base, IOTLB_Off, IOTLB_IVT);
               end if;

               if OK then
                  MMIO_Write_32 (Base, GCMD_Reg, (MMIO_Read_32 (Base, GSTS_Reg) and Persist_Mask) or GCMD_TE);
                  OK := Wait_GSTS (Base, GCMD_TE, True);
               end if;

               if OK then
                  Protected_Units := Protected_Units + 1;
               end if;
            end if;
         end;
      end loop;
   end Engage_PreBoot_VTD;

   procedure Allocate_Low_Pages_Kind
     (Mem_Kind : Unsigned_64;
      Pages    : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean)
   is
      Alloc_Fn : System.Address;
      Target   : aliased Unsigned_64 := Max_Addr;
      St       : EFI_Status;
   begin
      Addr := 0;
      OK := False;
      if G_BS = System.Null_Address or else Pages = 0 then
         return;
      end if;
      Alloc_Fn := Read_Ptr (G_BS, BS_AllocatePages_Off);
      St := EFI_Call4
        (Alloc_Fn,
         Allocate_Max_Address,
         Mem_Kind,
         Pages,
         Addr_To_U64 (Target'Address));
      if St = EFI_Success then
         Addr := Target;
         OK := True;
      end if;
   end Allocate_Low_Pages_Kind;

   procedure Allocate_Low_Pages
     (Pages    : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean)
   is
   begin
      Allocate_Low_Pages_Kind (Efi_Loader_Data, Pages, Max_Addr, Addr, OK);
   end Allocate_Low_Pages;

   procedure Allocate_Range_Pages_Kind
     (Mem_Kind : Unsigned_64;
      Pages    : Unsigned_64;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean)
   is
      Bytes      : Unsigned_64;
      Max_End    : Unsigned_64;
      Alloc_Fn   : System.Address;
      Get_MM_Fn  : System.Address;
      Target     : aliased Unsigned_64 := Max_Addr;
      St         : EFI_Status := 1;
      First_St   : EFI_Status := 0;
      First_Addr : Unsigned_64 := 0;
      Map_Size   : aliased Unsigned_64 := Mem_Map_Bytes;
      Map_Key    : aliased Unsigned_64 := 0;
      Desc_Size  : aliased Unsigned_64 := 0;
      Desc_Ver   : aliased Unsigned_32 := 0;
      Lo_Conv    : Unsigned_64 := Unsigned_64'Last;
      Hi_Conv    : Unsigned_64 := 0;
      Best_Addr  : Unsigned_64 := 0;
      Found_Best : Boolean := False;
   begin
      Addr := 0;
      OK := False;
      Reset_Last_Error;
      if G_BS = System.Null_Address or else Pages = 0
        or else Pages > Unsigned_64'Last / 4096
        or else Max_Addr < Min_Addr
      then
         Append_Err ("alloc-range: invalid args");
         return;
      end if;

      Bytes := Pages * 4096;
      Max_End := (if Max_Addr <= Unsigned_64'Last - 4096 then Max_Addr + 4096 else Unsigned_64'Last);
      Alloc_Fn := Read_Ptr (G_BS, BS_AllocatePages_Off);

      --  Fast path: AllocateMaxAddress(Max_Addr)
      St := EFI_Call4
        (Alloc_Fn,
         Allocate_Max_Address,
         Mem_Kind,
         Pages,
         Addr_To_U64 (Target'Address));
      First_St := St;
      if St = EFI_Success then
         First_Addr := Target;
         if Target >= Min_Addr and then Target <= Max_End - Bytes then
            Addr := Target;
            OK := True;
            return;
         end if;
         Free_Pages (Target, Pages);
      end if;

      --  Fallback: inspect GetMemoryMap for an EfiConventionalMemory run
      --  overlapping [Min_Addr, Max_End) and allocate it with AllocateAddress.
      Get_MM_Fn := Read_Ptr (G_BS, BS_GetMemoryMap_Off);
      Map_Size := Mem_Map_Bytes;
      St := EFI_Call5
        (Get_MM_Fn,
         Addr_To_U64 (Map_Size'Address),
         Addr_To_U64 (G_Mem_Map'Address),
         Addr_To_U64 (Map_Key'Address),
         Addr_To_U64 (Desc_Size'Address),
         Addr_To_U64 (Desc_Ver'Address));

      if St = EFI_Success and then Desc_Size >= 40 and then Desc_Size <= Map_Size then
         declare
            Offset : Unsigned_64 := 0;
            Base   : constant System.Address := G_Mem_Map'Address;
         begin
            while Offset + Desc_Size <= Map_Size loop
               declare
                  M_Type : constant Unsigned_32 := Read_U32 (Base, Storage_Offset (Offset));
                  Phys   : constant Unsigned_64 := Read_U64 (Base, Storage_Offset (Offset + 8));
                  N_Page : constant Unsigned_64 := Read_U64 (Base, Storage_Offset (Offset + 24));
               begin
                  if M_Type = Efi_Conventional_Memory and then N_Page > 0
                    and then N_Page <= (Unsigned_64'Last - Phys) / 4096
                  then
                     declare
                        Reg_End : constant Unsigned_64 := Phys + N_Page * 4096;
                        Cl_Lo   : Unsigned_64 := Unsigned_64'Max (Phys, Min_Addr);
                        Cl_Hi   : constant Unsigned_64 := Unsigned_64'Min (Reg_End, Max_End);
                     begin
                        if Phys < Lo_Conv then
                           Lo_Conv := Phys;
                        end if;
                        if Reg_End > Hi_Conv then
                           Hi_Conv := Reg_End;
                        end if;
                        --  Round Cl_Lo up to 4 KiB page boundary
                        if (Cl_Lo and 16#FFF#) /= 0 then
                           if Cl_Lo <= Unsigned_64'Last - 4096 then
                              Cl_Lo := (Cl_Lo + 4095) and (not Unsigned_64'(16#FFF#));
                           else
                              Cl_Lo := Cl_Hi;
                           end if;
                        end if;
                        if Cl_Hi > Cl_Lo and then Cl_Hi - Cl_Lo >= Bytes then
                           declare
                              Cand : constant Unsigned_64 :=
                                (Cl_Hi - Bytes) and (not Unsigned_64'(16#FFF#));
                           begin
                              if Cand >= Cl_Lo and then (not Found_Best or else Cand > Best_Addr) then
                                 Best_Addr := Cand;
                                 Found_Best := True;
                              end if;
                           end;
                        end if;
                     end;
                  end if;
               end;
               Offset := Offset + Desc_Size;
            end loop;
         end;

         if Found_Best then
            Target := Best_Addr;
            St := EFI_Call4
              (Alloc_Fn,
               Allocate_Address,
               Mem_Kind,
               Pages,
               Addr_To_U64 (Target'Address));
            if St = EFI_Success then
               Addr := Target;
               OK := True;
               return;
            end if;
         end if;
      end if;

      Append_Err ("alloc pages=");
      Append_Err_Hex (Pages);
      Append_Err (" st1=");
      Append_Err_Hex (First_St);
      Append_Err (" a1=");
      Append_Err_Hex (First_Addr);
      Append_Err (" st2=");
      Append_Err_Hex (St);
      if Hi_Conv > 0 then
         Append_Err (" conv=");
         Append_Err_Hex (Lo_Conv);
         Append_Err ("..");
         Append_Err_Hex (Hi_Conv);
      end if;
   end Allocate_Range_Pages_Kind;

   procedure Allocate_Range_Pages
     (Pages    : Unsigned_64;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean)
   is
   begin
      Allocate_Range_Pages_Kind (Efi_Loader_Data, Pages, Min_Addr, Max_Addr, Addr, OK);
   end Allocate_Range_Pages;

   procedure Allocate_Low_Code_Pages
     (Pages    : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean)
   is
   begin
      Allocate_Low_Pages_Kind (Efi_Loader_Code, Pages, Max_Addr, Addr, OK);
   end Allocate_Low_Code_Pages;

   procedure Allocate_Range_Code_Pages
     (Pages    : Unsigned_64;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean)
   is
   begin
      Allocate_Range_Pages_Kind (Efi_Loader_Code, Pages, Min_Addr, Max_Addr, Addr, OK);
   end Allocate_Range_Code_Pages;

   procedure Allocate_Low_Reserved_Pages
     (Pages    : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean)
   is
   begin
      Allocate_Low_Pages_Kind (0, Pages, Max_Addr, Addr, OK); --  EfiReservedMemoryType
   end Allocate_Low_Reserved_Pages;

   procedure Free_Pages (Addr : Unsigned_64; Pages : Unsigned_64) is
      Free_Fn : System.Address;
      Ign     : EFI_Status;
      pragma Unreferenced (Ign);
   begin
      if G_BS = System.Null_Address or else Addr = 0 or else Pages = 0 then
         return;
      end if;
      Free_Fn := Read_Ptr (G_BS, BS_FreePages_Off);
      Ign := EFI_Call2 (Free_Fn, Addr, Pages);
   end Free_Pages;

   procedure Open_ESP_Root (Root_Dir : out System.Address; OK : out Boolean) is
      Handle_Proto_Fn : System.Address;
      Loaded_Image    : aliased System.Address := System.Null_Address;
      Device_Handle   : System.Address := System.Null_Address;
      SFS_Proto       : aliased System.Address := System.Null_Address;
      Root_Out        : aliased System.Address := System.Null_Address;
      St              : EFI_Status;
   begin
      Root_Dir := System.Null_Address;
      OK := False;
      if G_BS = System.Null_Address or else G_Image = System.Null_Address then
         return;
      end if;
      Handle_Proto_Fn := Read_Ptr (G_BS, BS_HandleProtocol_Off);
      St := EFI_Call3
        (Handle_Proto_Fn,
         Addr_To_U64 (G_Image),
         Addr_To_U64 (Loaded_Image_GUID'Address),
         Addr_To_U64 (Loaded_Image'Address));
      if St /= EFI_Success or else Loaded_Image = System.Null_Address then
         return;
      end if;
      Device_Handle := Read_Ptr (Loaded_Image, LoadedImage_DeviceHandle_Off);
      St := EFI_Call3
        (Handle_Proto_Fn,
         Addr_To_U64 (Device_Handle),
         Addr_To_U64 (Simple_FS_GUID'Address),
         Addr_To_U64 (SFS_Proto'Address));
      if St /= EFI_Success or else SFS_Proto = System.Null_Address then
         return;
      end if;
      St := EFI_Call2
        (Read_Ptr (SFS_Proto, SFS_OpenVolume_Off),
         Addr_To_U64 (SFS_Proto),
         Addr_To_U64 (Root_Out'Address));
      if St = EFI_Success and then Root_Out /= System.Null_Address then
         Root_Dir := Root_Out;
         OK := True;
      end if;
   end Open_ESP_Root;

   procedure Close_File (Handle : System.Address) is
      Ign : EFI_Status;
      pragma Unreferenced (Ign);
   begin
      if Handle /= System.Null_Address then
         Ign := EFI_Call1 (Read_Ptr (Handle, File_Close_Off), Addr_To_U64 (Handle));
      end if;
   end Close_File;

   procedure Read_Global_Bool_Var (Name : String; Known : out Boolean; Val : out Boolean) is
      type Name_UTF16 is array (0 .. 31) of Unsigned_16 with Convention => C;
      WName     : aliased Name_UTF16 := [others => 0];
      Data_Size : aliased Unsigned_64 := 1;
      Byte_Val  : aliased Unsigned_8 := 0;
      St        : EFI_Status;
   begin
      Known := False;
      Val := False;
      if G_RT = System.Null_Address or else Name'Length = 0 or else Name'Length > 30 then
         return;
      end if;
      for I in 0 .. Name'Length - 1 loop
         WName (I) := Unsigned_16 (Character'Pos (Name (Name'First + I)));
      end loop;
      WName (Name'Length) := 0;
      St := EFI_Call5
        (Read_Ptr (G_RT, RT_GetVariable_Off),
         Addr_To_U64 (WName'Address),
         Addr_To_U64 (Global_Variable_GUID'Address),
         0,
         Addr_To_U64 (Data_Size'Address),
         Addr_To_U64 (Byte_Val'Address));
      if St = EFI_Success and then Data_Size >= 1 then
         Known := True;
         Val := Byte_Val /= 0;
      end if;
   end Read_Global_Bool_Var;

   procedure Query_Secure_Boot (Info : out Secure_Boot_Info) is
   begin
      Info := (others => <>);
      Read_Global_Bool_Var ("SecureBoot", Info.Secure_Boot_Known, Info.Secure_Boot_On);
      Read_Global_Bool_Var ("SetupMode", Info.Setup_Mode_Known, Info.Setup_Mode_On);
   end Query_Secure_Boot;

   procedure Enroll_Secure_Boot_Variable
     (Name        : String;
      Is_Image_DB : Boolean;
      Data_Addr   : Unsigned_64;
      Data_Len    : Unsigned_64;
      OK          : out Boolean;
      Append      : Boolean := False)
   is
      type Name_UTF16 is array (0 .. 31) of Unsigned_16 with Convention => C;
      WName     : aliased Name_UTF16 := [others => 0];
      GUID_Addr : constant System.Address :=
        (if Is_Image_DB then Image_Security_DB_GUID'Address else Global_Variable_GUID'Address);
      Attrs     : constant Unsigned_64 :=
        (if Append then EFI_Attr_Auth_Append else EFI_Attr_Auth_Write);
      St        : EFI_Status;
   begin
      OK := False;
      if G_RT = System.Null_Address or else Name'Length = 0 or else Name'Length > 30
        or else Data_Len = 0
      then
         return;
      end if;
      for I in 0 .. Name'Length - 1 loop
         WName (I) := Unsigned_16 (Character'Pos (Name (Name'First + I)));
      end loop;
      WName (Name'Length) := 0;
      St := EFI_Call5
        (Read_Ptr (G_RT, RT_SetVariable_Off),
         Addr_To_U64 (WName'Address),
         Addr_To_U64 (GUID_Addr),
         Attrs,
         Data_Len,
         Data_Addr);
      if St /= EFI_Success then
         Put ("cubit-boot: SetVariable(");
         Put (Name);
         Put (") failed status=");
         Put_Hex64 (St);
         Put_Line ("");
      end if;
      OK := St = EFI_Success;
   end Enroll_Secure_Boot_Variable;

   procedure Read_Min_SVN
     (Min_SVN : out Unsigned_32;
      Found   : out Boolean)
   is
      type Name_UTF16 is array (0 .. 15) of Unsigned_16 with Convention => C;
      Var_Name  : constant String := "CuBitMinSVN";
      WName     : aliased Name_UTF16 := [others => 0];
      Data_Size : aliased Unsigned_64 := 4;
      Val       : aliased Unsigned_32 := 0;
      St        : EFI_Status;
   begin
      Min_SVN := 0;
      Found   := False;
      if G_RT = System.Null_Address then
         return;
      end if;
      for I in 0 .. Var_Name'Length - 1 loop
         WName (I) := Unsigned_16 (Character'Pos (Var_Name (Var_Name'First + I)));
      end loop;
      WName (Var_Name'Length) := 0;
      St := EFI_Call5
        (Read_Ptr (G_RT, RT_GetVariable_Off),
         Addr_To_U64 (WName'Address),
         Addr_To_U64 (CuBit_Owner_GUID'Address),
         0,
         Addr_To_U64 (Data_Size'Address),
         Addr_To_U64 (Val'Address));
      if St = EFI_Success and then Data_Size = 4 then
         Min_SVN := Val;
         Found   := True;
      end if;
   end Read_Min_SVN;

   procedure Write_Min_SVN
     (Min_SVN : Unsigned_32;
      OK      : out Boolean)
   is
      type Name_UTF16 is array (0 .. 15) of Unsigned_16 with Convention => C;
      Var_Name : constant String := "CuBitMinSVN";
      WName    : aliased Name_UTF16 := [others => 0];
      Val      : aliased Unsigned_32 := Min_SVN;
      St       : EFI_Status;
   begin
      OK := False;
      if G_RT = System.Null_Address then
         return;
      end if;
      for I in 0 .. Var_Name'Length - 1 loop
         WName (I) := Unsigned_16 (Character'Pos (Var_Name (Var_Name'First + I)));
      end loop;
      WName (Var_Name'Length) := 0;
      St := EFI_Call5
        (Read_Ptr (G_RT, RT_SetVariable_Off),
         Addr_To_U64 (WName'Address),
         Addr_To_U64 (CuBit_Owner_GUID'Address),
         EFI_Attr_NV_BS,
         4,
         Addr_To_U64 (Val'Address));
      if St /= EFI_Success then
         Put ("cubit-boot: SetVariable(CuBitMinSVN) failed status=");
         Put_Hex64 (St);
         Put_Line ("");
      end if;
      OK := St = EFI_Success;
   end Write_Min_SVN;

   procedure Read_Key (Key : out Input_Key; Got_Key : out Boolean) is
      K  : aliased Input_Key := (others => 0);
      St : EFI_Status;
   begin
      Key := (others => 0);
      Got_Key := False;
      if G_ConIn = System.Null_Address then
         return;
      end if;
      St := EFI_Call2
        (Read_Ptr (G_ConIn, ConIn_ReadKeyStroke_Off),
         Addr_To_U64 (G_ConIn),
         Addr_To_U64 (K'Address));
      if St = EFI_Success then
         Key := K;
         Got_Key := True;
      end if;
   end Read_Key;

   procedure Stall_Ms (Milliseconds : Unsigned_64) is
      Ign : EFI_Status;
      pragma Unreferenced (Ign);
   begin
      if G_BS /= System.Null_Address and then Milliseconds > 0 then
         Ign := EFI_Call1 (Read_Ptr (G_BS, BS_Stall_Off), Milliseconds * 1000);
      end if;
   end Stall_Ms;

   function ESP_File_Exists (Path : String) return Boolean is
      Root_Dir    : System.Address := System.Null_Address;
      File_Handle : aliased System.Address := System.Null_Address;
      Root_OK     : Boolean;
      St          : EFI_Status;
      type Path_UTF16 is array (0 .. 255) of Unsigned_16 with Convention => C;
      WPath       : aliased Path_UTF16 := [others => 0];
   begin
      if Path'Length = 0 or else Path'Length > 250 then
         return False;
      end if;
      Open_ESP_Root (Root_Dir, Root_OK);
      if not Root_OK then
         return False;
      end if;
      for I in 0 .. Path'Length - 1 loop
         WPath (I) := Unsigned_16 (Character'Pos (Path (Path'First + I)));
      end loop;
      WPath (Path'Length) := 0;
      St := EFI_Call5
        (Read_Ptr (Root_Dir, File_Open_Off),
         Addr_To_U64 (Root_Dir),
         Addr_To_U64 (File_Handle'Address),
         Addr_To_U64 (WPath'Address),
         EFI_File_Mode_Read,
         0);
      if St = EFI_Success and then File_Handle /= System.Null_Address then
         Close_File (File_Handle);
         Close_File (Root_Dir);
         return True;
      end if;
      Close_File (Root_Dir);
      return False;
   end ESP_File_Exists;

   procedure Delete_ESP_File (Path : String; OK : out Boolean) is
      Root_Dir    : System.Address := System.Null_Address;
      File_Handle : aliased System.Address := System.Null_Address;
      Root_OK     : Boolean;
      St          : EFI_Status;
      type Path_UTF16 is array (0 .. 255) of Unsigned_16 with Convention => C;
      WPath       : aliased Path_UTF16 := [others => 0];
   begin
      OK := False;
      if Path'Length = 0 or else Path'Length > 250 then
         return;
      end if;
      Open_ESP_Root (Root_Dir, Root_OK);
      if not Root_OK then
         return;
      end if;
      for I in 0 .. Path'Length - 1 loop
         WPath (I) := Unsigned_16 (Character'Pos (Path (Path'First + I)));
      end loop;
      WPath (Path'Length) := 0;
      St := EFI_Call5
        (Read_Ptr (Root_Dir, File_Open_Off),
         Addr_To_U64 (Root_Dir),
         Addr_To_U64 (File_Handle'Address),
         Addr_To_U64 (WPath'Address),
         EFI_File_Mode_Read or EFI_File_Mode_Write,
         0);
      if St = EFI_Success and then File_Handle /= System.Null_Address then
         --  UEFI 2.10 §13.5: Delete() deletes AND closes the file handle.
         St := EFI_Call1 (Read_Ptr (File_Handle, File_Delete_Off), Addr_To_U64 (File_Handle));
         OK := St = EFI_Success;
      end if;
      Close_File (Root_Dir);
   end Delete_ESP_File;

   procedure Request_Boot_To_FW_UI
     (Supported : out Boolean;
      OK        : out Boolean)
   is
      type Name_UTF16 is array (0 .. 31) of Unsigned_16 with Convention => C;
      WSup     : aliased Name_UTF16 := [others => 0];
      WInd     : aliased Name_UTF16 := [others => 0];
      Sup_Name : constant String := "OsIndicationsSupported";
      Ind_Name : constant String := "OsIndications";
      Data_Sz  : aliased Unsigned_64 := 8;
      Sup_Val  : aliased Unsigned_64 := 0;
      Ind_Val  : aliased Unsigned_64 := 0;
      St       : EFI_Status;
   begin
      Supported := False;
      OK := False;
      if G_RT = System.Null_Address then
         return;
      end if;
      for I in 0 .. Sup_Name'Length - 1 loop
         WSup (I) := Unsigned_16 (Character'Pos (Sup_Name (Sup_Name'First + I)));
      end loop;
      WSup (Sup_Name'Length) := 0;
      St := EFI_Call5
        (Read_Ptr (G_RT, RT_GetVariable_Off),
         Addr_To_U64 (WSup'Address),
         Addr_To_U64 (Global_Variable_GUID'Address),
         0,
         Addr_To_U64 (Data_Sz'Address),
         Addr_To_U64 (Sup_Val'Address));
      if St /= EFI_Success or else Data_Sz < 8 or else (Sup_Val and EFI_OsInd_Boot_To_FW_UI) = 0 then
         return;
      end if;
      Supported := True;

      for I in 0 .. Ind_Name'Length - 1 loop
         WInd (I) := Unsigned_16 (Character'Pos (Ind_Name (Ind_Name'First + I)));
      end loop;
      WInd (Ind_Name'Length) := 0;
      Data_Sz := 8;
      St := EFI_Call5
        (Read_Ptr (G_RT, RT_GetVariable_Off),
         Addr_To_U64 (WInd'Address),
         Addr_To_U64 (Global_Variable_GUID'Address),
         0,
         Addr_To_U64 (Data_Sz'Address),
         Addr_To_U64 (Ind_Val'Address));
      if St /= EFI_Success then
         Ind_Val := 0;
      end if;
      Ind_Val := Ind_Val or EFI_OsInd_Boot_To_FW_UI;
      St := EFI_Call5
        (Read_Ptr (G_RT, RT_SetVariable_Off),
         Addr_To_U64 (WInd'Address),
         Addr_To_U64 (Global_Variable_GUID'Address),
         EFI_Attr_NV_BS_RT,
         8,
         Addr_To_U64 (Ind_Val'Address));
      OK := St = EFI_Success;
   end Request_Boot_To_FW_UI;

   procedure Measure_TPM2_PCR
     (PCR         : Unsigned_32;
      Data_Addr   : Unsigned_64;
      Data_Len    : Unsigned_64;
      Description : String;
      Present     : out Boolean;
      OK          : out Boolean)
   is
      Locate_Fn : System.Address;
      TCG2_Ptr  : aliased System.Address := System.Null_Address;
      St        : EFI_Status;
      --  Packed EFI_TCG2_EVENT: Size(4) + HeaderSize(4) + HeaderVer(2) + PCR(4) + Type(4) + Event[]
      type Event_Buf is array (0 .. 127) of Unsigned_8 with Alignment => 8;
      Ev        : aliased Event_Buf := [others => 0];
      Desc_Len  : constant Natural := Natural'Min (Description'Length, 96);
      Total_Sz  : constant Unsigned_32 := Unsigned_32 (18 + Desc_Len);

      procedure Put_LE16 (Off : Natural; V : Unsigned_16) is
      begin
         Ev (Off)     := Unsigned_8 (V and 16#FF#);
         Ev (Off + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
      end Put_LE16;

      procedure Put_LE32 (Off : Natural; V : Unsigned_32) is
      begin
         Ev (Off)     := Unsigned_8 (V and 16#FF#);
         Ev (Off + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
         Ev (Off + 2) := Unsigned_8 (Shift_Right (V, 16) and 16#FF#);
         Ev (Off + 3) := Unsigned_8 (Shift_Right (V, 24) and 16#FF#);
      end Put_LE32;
   begin
      Present := False;
      OK := False;
      if G_BS = System.Null_Address or else Data_Len = 0 then
         return;
      end if;
      Locate_Fn := Read_Ptr (G_BS, BS_LocateProtocol_Off);
      St := EFI_Call3
        (Locate_Fn,
         Addr_To_U64 (TCG2_Protocol_GUID'Address),
         0,
         Addr_To_U64 (TCG2_Ptr'Address));
      if St /= EFI_Success or else TCG2_Ptr = System.Null_Address then
         return;
      end if;
      Present := True;

      Put_LE32 (0, Total_Sz);   --  EFI_TCG2_EVENT.Size
      Put_LE32 (4, 14);         --  Header.HeaderSize (packed 14 bytes)
      Put_LE16 (8, 1);          --  Header.HeaderVersion = 1
      Put_LE32 (10, PCR);       --  Header.PCRIndex
      Put_LE32 (14, 13);        --  Header.EventType = EV_IPL (0x0D)
      for I in 0 .. Desc_Len - 1 loop
         Ev (18 + I) := Unsigned_8 (Character'Pos (Description (Description'First + I)));
      end loop;

      St := EFI_Call5
        (Read_Ptr (TCG2_Ptr, TCG2_HashLogExtendEvent_Off),
         Addr_To_U64 (TCG2_Ptr),
         0,
         Data_Addr,
         Data_Len,
         Addr_To_U64 (Ev'Address));
      OK := St = EFI_Success;
   end Measure_TPM2_PCR;

   procedure Write_ESP_File
     (Path : String;
      Data : String;
      OK   : out Boolean)
   is
      Root_Dir    : System.Address := System.Null_Address;
      File_Handle : aliased System.Address := System.Null_Address;
      Root_OK     : Boolean;
      St          : EFI_Status;
      type Path_UTF16 is array (0 .. 255) of Unsigned_16 with Convention => C;
      WPath       : aliased Path_UTF16 := [others => 0];
      Write_Size  : aliased Unsigned_64 := Unsigned_64 (Data'Length);
   begin
      OK := False;
      if Path'Length = 0 or else Path'Length > 250 or else Data'Length = 0 then
         return;
      end if;

      Open_ESP_Root (Root_Dir, Root_OK);
      if not Root_OK then
         return;
      end if;

      for I in 0 .. Path'Length - 1 loop
         WPath (I) := Unsigned_16 (Character'Pos (Path (Path'First + I)));
      end loop;
      WPath (Path'Length) := 0;

      --  If an older file exists, delete it first so the new size is exact
      St := EFI_Call5
        (Read_Ptr (Root_Dir, File_Open_Off),
         Addr_To_U64 (Root_Dir),
         Addr_To_U64 (File_Handle'Address),
         Addr_To_U64 (WPath'Address),
         EFI_File_Mode_Read or EFI_File_Mode_Write,
         0);
      if St = EFI_Success and then File_Handle /= System.Null_Address then
         declare
            Ign : constant EFI_Status :=
              EFI_Call1 (Read_Ptr (File_Handle, File_Delete_Off), Addr_To_U64 (File_Handle));
            pragma Unreferenced (Ign);
         begin
            File_Handle := System.Null_Address;
         end;
      end if;

      St := EFI_Call5
        (Read_Ptr (Root_Dir, File_Open_Off),
         Addr_To_U64 (Root_Dir),
         Addr_To_U64 (File_Handle'Address),
         Addr_To_U64 (WPath'Address),
         EFI_File_Mode_Read or EFI_File_Mode_Write or EFI_File_Mode_Create,
         0);
      if St /= EFI_Success or else File_Handle = System.Null_Address then
         Close_File (Root_Dir);
         return;
      end if;

      St := EFI_Call3
        (Read_Ptr (File_Handle, File_Write_Off),
         Addr_To_U64 (File_Handle),
         Addr_To_U64 (Write_Size'Address),
         Addr_To_U64 (Data'Address));

      declare
         Ign : constant EFI_Status :=
           EFI_Call1 (Read_Ptr (File_Handle, File_Flush_Off), Addr_To_U64 (File_Handle));
         pragma Unreferenced (Ign);
      begin
         null;
      end;

      Close_File (File_Handle);
      Close_File (Root_Dir);

      OK := St = EFI_Success and then Write_Size = Unsigned_64 (Data'Length);
   end Write_ESP_File;

   procedure Read_ESP_File
     (Path   : String;
      Buffer : out String;
      Length : out Natural;
      OK     : out Boolean)
   is
      Root_Dir    : System.Address := System.Null_Address;
      File_Handle : aliased System.Address := System.Null_Address;
      Root_OK     : Boolean;
      St          : EFI_Status;
      type Path_UTF16 is array (0 .. 255) of Unsigned_16 with Convention => C;
      WPath       : aliased Path_UTF16 := [others => 0];
      Read_Size   : aliased Unsigned_64 := Unsigned_64 (Buffer'Length);
   begin
      Buffer := [others => ' '];
      Length := 0;
      OK := False;
      if Path'Length = 0 or else Path'Length > 250 then
         return;
      end if;

      Open_ESP_Root (Root_Dir, Root_OK);
      if not Root_OK then
         return;
      end if;

      for I in 0 .. Path'Length - 1 loop
         WPath (I) := Unsigned_16 (Character'Pos (Path (Path'First + I)));
      end loop;
      WPath (Path'Length) := 0;

      St := EFI_Call5
        (Read_Ptr (Root_Dir, File_Open_Off),
         Addr_To_U64 (Root_Dir),
         Addr_To_U64 (File_Handle'Address),
         Addr_To_U64 (WPath'Address),
         EFI_File_Mode_Read,
         0);
      if St /= EFI_Success or else File_Handle = System.Null_Address then
         Close_File (Root_Dir);
         return;
      end if;

      St := EFI_Call3
        (Read_Ptr (File_Handle, File_Read_Off),
         Addr_To_U64 (File_Handle),
         Addr_To_U64 (Read_Size'Address),
         Addr_To_U64 (Buffer'Address));

      Close_File (File_Handle);
      Close_File (Root_Dir);

      if St = EFI_Success and then Read_Size <= Unsigned_64 (Buffer'Length) then
         Length := Natural (Read_Size);
         OK := True;
      end if;
   end Read_ESP_File;

   procedure Read_ESP_File_Allocated
     (Path     : String;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      Max_Size : Unsigned_64;
      Addr     : out Unsigned_64;
      Size     : out Unsigned_64;
      OK       : out Boolean;
      On_Chunk : Progress_Callback := null)
   is
      Root_Dir    : System.Address := System.Null_Address;
      File_Handle : aliased System.Address := System.Null_Address;
      Root_OK     : Boolean;
      St          : EFI_Status;
      type Path_UTF16 is array (0 .. 255) of Unsigned_16 with Convention => C;
      WPath       : aliased Path_UTF16 := [others => 0];
      type Info_Buf is array (0 .. 511) of Unsigned_8 with Alignment => 8;
      FInfo       : aliased Info_Buf := [others => 0];
      Info_Size   : aliased Unsigned_64 := Info_Buf'Length;
      File_Size   : Unsigned_64;
      Pages       : Unsigned_64;
      Alloc_Addr  : Unsigned_64 := 0;
      Alloc_OK    : Boolean := False;
      Done        : Unsigned_64 := 0;
   begin
      Addr := 0;
      Size := 0;
      OK := False;
      Reset_Last_Error;
      if Path'Length = 0 or else Path'Length > 250 then
         Append_Err ("bad path length");
         return;
      end if;

      Open_ESP_Root (Root_Dir, Root_OK);
      if not Root_OK then
         Append_Err ("Open_ESP_Root failed");
         return;
      end if;

      for I in 0 .. Path'Length - 1 loop
         WPath (I) := Unsigned_16 (Character'Pos (Path (Path'First + I)));
      end loop;
      WPath (Path'Length) := 0;

      St := EFI_Call5
        (Read_Ptr (Root_Dir, File_Open_Off),
         Addr_To_U64 (Root_Dir),
         Addr_To_U64 (File_Handle'Address),
         Addr_To_U64 (WPath'Address),
         EFI_File_Mode_Read,
         0);
      if St /= EFI_Success or else File_Handle = System.Null_Address then
         Append_Err ("File_Open failed st=");
         Append_Err_Hex (St);
         Close_File (Root_Dir);
         return;
      end if;

      St := EFI_Call4
        (Read_Ptr (File_Handle, File_GetInfo_Off),
         Addr_To_U64 (File_Handle),
         Addr_To_U64 (File_Info_GUID'Address),
         Addr_To_U64 (Info_Size'Address),
         Addr_To_U64 (FInfo'Address));
      if St /= EFI_Success then
         Append_Err ("File_GetInfo failed st=");
         Append_Err_Hex (St);
         Close_File (File_Handle);
         Close_File (Root_Dir);
         return;
      end if;

      File_Size := Read_U64 (FInfo'Address, 8);
      if File_Size = 0 or else File_Size > Max_Size then
         Append_Err ("File_Size out of range: ");
         Append_Err_Hex (File_Size);
         Close_File (File_Handle);
         Close_File (Root_Dir);
         return;
      end if;

      Pages := (File_Size + 4095) / 4096;
      Allocate_Range_Pages (Pages, Min_Addr, Max_Addr, Alloc_Addr, Alloc_OK);
      if not Alloc_OK then
         Close_File (File_Handle);
         Close_File (Root_Dir);
         return;
      end if;

      while Done < File_Size loop
         declare
            Chunk : aliased Unsigned_64 := Unsigned_64'Min (64 * 1024, File_Size - Done);
         begin
            St := EFI_Call3
              (Read_Ptr (File_Handle, File_Read_Off),
               Addr_To_U64 (File_Handle),
               Addr_To_U64 (Chunk'Address),
               Addr_To_U64 (U64_To_Addr (Alloc_Addr + Done)));
            if St /= EFI_Success or else Chunk = 0 then
               Append_Err ("File_Read failed st=");
               Append_Err_Hex (St);
               Append_Err (" done=");
               Append_Err_Hex (Done);
               Free_Pages (Alloc_Addr, Pages);
               Close_File (File_Handle);
               Close_File (Root_Dir);
               return;
            end if;
            Done := Done + Chunk;
            if On_Chunk /= null then
               On_Chunk.all;
            end if;
         end;
      end loop;

      Close_File (File_Handle);
      Close_File (Root_Dir);

      Addr := Alloc_Addr;
      Size := File_Size;
      OK := True;
   end Read_ESP_File_Allocated;

   procedure Exit_Boot_Services_And_Capture
     (Block : in out CuBit_Boot_Info.Raw_Block;
      OK    : out Boolean)
   is
      Get_MM_Fn : System.Address;
      Exit_Fn   : System.Address;
      Map_Size  : aliased Unsigned_64 := Mem_Map_Bytes;
      Map_Key   : aliased Unsigned_64 := 0;
      Desc_Size : aliased Unsigned_64 := 0;
      Desc_Ver  : aliased Unsigned_32 := 0;
      St        : EFI_Status := 1;
      Exited    : Boolean := False;
   begin
      Block.Head.Region_Count := 0;
      OK := False;
      if G_BS = System.Null_Address or else G_Image = System.Null_Address then
         return;
      end if;

      Get_MM_Fn := Read_Ptr (G_BS, BS_GetMemoryMap_Off);
      Exit_Fn   := Read_Ptr (G_BS, BS_ExitBootServices_Off);

      for Attempt in 1 .. 8 loop
         pragma Unreferenced (Attempt);
         Map_Size := Mem_Map_Bytes;
         St := EFI_Call5
           (Get_MM_Fn,
            Addr_To_U64 (Map_Size'Address),
            Addr_To_U64 (G_Mem_Map'Address),
            Addr_To_U64 (Map_Key'Address),
            Addr_To_U64 (Desc_Size'Address),
            Addr_To_U64 (Desc_Ver'Address));
         if St = EFI_Success and then Desc_Size >= 40 and then Desc_Size <= Map_Size then
            St := EFI_Call2 (Exit_Fn, Addr_To_U64 (G_Image), Map_Key);
            if St = EFI_Success then
               Exited := True;
               exit;
            end if;
         end if;
      end loop;

      if not Exited then
         return;
      end if;

      --  Convert and coalesce UEFI memory descriptors directly into CuBit_Boot_Info
      declare
         Offset : Unsigned_64 := 0;
         Base   : constant System.Address := G_Mem_Map'Address;
         Add_OK : Boolean := True;
      begin
         while Offset + Desc_Size <= Map_Size loop
            declare
               M_Type : constant Unsigned_32 := Read_U32 (Base, Storage_Offset (Offset));
               Phys   : constant Unsigned_64 := Read_U64 (Base, Storage_Offset (Offset + 8));
               N_Page : constant Unsigned_64 := Read_U64 (Base, Storage_Offset (Offset + 24));
               Len    : constant Unsigned_64 := N_Page * 4096;
            begin
               --  Skip EfiMemoryMappedIO (11) and EfiMemoryMappedIOPortSpace (12):
               --  they are MMIO apertures for UEFI runtime services (never called by
               --  CuBit), not RAM. Including them as Wire_Kind_Reserved would map
               --  high SoC MMIO (e.g. Raspberry Pi 5 0x10_7xxx_xxxx) as cacheable RAM
               --  and inflate MAX_PHYS_ADDRESSABLE past actual DRAM.
               if M_Type /= 11 and then M_Type /= 12 then
                  CuBit_Boot_Info.Add_Region
                    (Block, Phys, Len,
                     CuBit_Boot_Info.UEFI_To_Region_Kind (M_Type), Add_OK);
                  if not Add_OK then
                     return;
                  end if;
               end if;
            end;
            Offset := Offset + Desc_Size;
         end loop;
      end;

      OK := Block.Head.Region_Count > 0;
   end Exit_Boot_Services_And_Capture;

   procedure Warm_Reboot is
      Fn  : System.Address;
      Ign : EFI_Status;
      pragma Unreferenced (Ign);
   begin
      if G_RT /= System.Null_Address then
         Fn := Read_Ptr (G_RT, RT_ResetSystem_Off);
         Ign := EFI_Call4 (Fn, Efi_Reset_Warm, EFI_Success, 0, 0);
      end if;
   end Warm_Reboot;

   procedure Shutdown is
      Fn  : System.Address;
      Ign : EFI_Status;
      pragma Unreferenced (Ign);
   begin
      if G_RT /= System.Null_Address then
         Fn := Read_Ptr (G_RT, RT_ResetSystem_Off);
         Ign := EFI_Call4 (Fn, Efi_Reset_Shutdown, EFI_Success, 0, 0);
      end if;
   end Shutdown;

end UEFI;
