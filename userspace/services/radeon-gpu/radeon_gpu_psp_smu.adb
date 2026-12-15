------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK implementation of PSP 13.0.5 firmware validation/commands and
--  SMU 13.0.5 waitboost / GFXOFF power policy.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_PSP_SMU with SPARK_Mode is
   function LE16 (Raw : Raw_Common_Header; Off : Natural) return Unsigned_16 is
     (Unsigned_16 (Raw (Off))
      or Shift_Left (Unsigned_16 (Raw (Off + 1)), 8))
     with Pre => Off <= Common_Header_Bytes - 2;

   function LE32 (Raw : Raw_Common_Header; Off : Natural) return Unsigned_32 is
     (Unsigned_32 (Raw (Off))
      or Shift_Left (Unsigned_32 (Raw (Off + 1)), 8)
      or Shift_Left (Unsigned_32 (Raw (Off + 2)), 16)
      or Shift_Left (Unsigned_32 (Raw (Off + 3)), 24))
     with Pre => Off <= Common_Header_Bytes - 4;

   function Parse_Header
     (Raw        : Raw_Common_Header;
      File_Bytes : Unsigned_32) return Firmware_Header
   is
      Size_B    : constant Unsigned_32 := LE32 (Raw, 0);
      Hdr_Size  : constant Unsigned_32 := LE32 (Raw, 4);
      Hdr_Maj   : constant Unsigned_16 := LE16 (Raw, 8);
      Hdr_Min   : constant Unsigned_16 := LE16 (Raw, 10);
      IP_Maj    : constant Unsigned_16 := LE16 (Raw, 12);
      IP_Min    : constant Unsigned_16 := LE16 (Raw, 14);
      Ucode_Ver : constant Unsigned_32 := LE32 (Raw, 16);
      Ucode_Sz  : constant Unsigned_32 := LE32 (Raw, 20);
      Ucode_Off : constant Unsigned_32 := LE32 (Raw, 24);
      Crc       : constant Unsigned_32 := LE32 (Raw, 28);
   begin
      if File_Bytes < Common_Header_Bytes
        or else Size_B /= File_Bytes
        or else Hdr_Size < Common_Header_Bytes
        or else Hdr_Size > File_Bytes
        or else Ucode_Off < Common_Header_Bytes
        or else Ucode_Off > File_Bytes
        or else Ucode_Sz = 0
        or else Ucode_Sz > File_Bytes - Ucode_Off
      then
         return (Valid => False, others => <>);
      end if;

      return
        (Valid              => True,
         Size_Bytes         => Size_B,
         Header_Size_Bytes  => Hdr_Size,
         Header_Ver_Major   => Hdr_Maj,
         Header_Ver_Minor   => Hdr_Min,
         IP_Ver_Major       => IP_Maj,
         IP_Ver_Minor       => IP_Min,
         Ucode_Version      => Ucode_Ver,
         Ucode_Size_Bytes   => Ucode_Sz,
         Ucode_Array_Offset => Ucode_Off,
         CRC32              => Crc);
   end Parse_Header;

   function Encode_RB_Frame
     (Cmd_Buf_GPU_Addr : Unsigned_64;
      Cmd_Buf_Bytes    : Unsigned_32;
      Fence_GPU_Addr   : Unsigned_64;
      Fence_Value      : Unsigned_32) return PSP_RB_Frame
   is
      Frame : PSP_RB_Frame := [others => 0];
   begin
      Frame (0) := Unsigned_32 (Cmd_Buf_GPU_Addr and 16#FFFF_FFFF#);
      Frame (1) := Unsigned_32 (Shift_Right (Cmd_Buf_GPU_Addr, 32) and 16#FFFF_FFFF#);
      Frame (2) := Cmd_Buf_Bytes;
      Frame (3) := Unsigned_32 (Fence_GPU_Addr and 16#FFFF_FFFF#);
      Frame (4) := Unsigned_32 (Shift_Right (Fence_GPU_Addr, 32) and 16#FFFF_FFFF#);
      Frame (5) := Fence_Value;
      return Frame;
   end Encode_RB_Frame;

   function Encode_Load_TOC
     (TOC_GPU_Addr : Unsigned_64;
      TOC_Bytes    : Unsigned_32) return PSP_Cmd_Words
   is
     --  struct psp_gfx_cmd_resp: cmd_id at +8 (dw 2), cmd_load_toc at +28 (dw 7..9).
     ([2 => PSP_Cmd_Load_TOC,
       7 => Unsigned_32 (TOC_GPU_Addr and 16#FFFF_FFFF#),
       8 => Unsigned_32 (Shift_Right (TOC_GPU_Addr, 32) and 16#FFFF_FFFF#),
       9 => TOC_Bytes,
       others => 0]);

   function Encode_Setup_TMR
     (TMR_GPU_Addr : Unsigned_64;
      TMR_Phys_PA  : Unsigned_64;
      TMR_Bytes    : Unsigned_32) return PSP_Cmd_Words
   is
     --  struct psp_gfx_cmd_setup_tmr at +28 (dw 7..12):
     --  dw 10 tmr_flags = bit 1 (virt_phy_addr = 1), dw 11..12 = system_phy_addr.
     ([2  => PSP_Cmd_Setup_TMR,
       7  => Unsigned_32 (TMR_GPU_Addr and 16#FFFF_FFFF#),
       8  => Unsigned_32 (Shift_Right (TMR_GPU_Addr, 32) and 16#FFFF_FFFF#),
       9  => TMR_Bytes,
       10 => 16#0000_0002#, -- virt_phy_addr = 1
       11 => Unsigned_32 (TMR_Phys_PA and 16#FFFF_FFFF#),
       12 => Unsigned_32 (Shift_Right (TMR_Phys_PA, 32) and 16#FFFF_FFFF#),
       others => 0]);

   function Encode_Load_IP_FW_Raw
     (FW_Type     : Unsigned_32;
      FW_GPU_Addr : Unsigned_64;
      FW_Bytes    : Unsigned_32) return PSP_Cmd_Words
   is
     --  struct psp_gfx_cmd_load_ip_fw at +28 (dw 7..10).
     ([2  => PSP_Cmd_Load_IP_FW,
       7  => Unsigned_32 (FW_GPU_Addr and 16#FFFF_FFFF#),
       8  => Unsigned_32 (Shift_Right (FW_GPU_Addr, 32) and 16#FFFF_FFFF#),
       9  => FW_Bytes,
       10 => FW_Type,
       others => 0]);

   function Encode_Load_IP_FW
     (Kind        : Firmware_Kind;
      FW_GPU_Addr : Unsigned_64;
      FW_Bytes    : Unsigned_32) return PSP_Cmd_Words
   is (Encode_Load_IP_FW_Raw (PSP_FW_Type (Kind), FW_GPU_Addr, FW_Bytes));

   procedure Advance_Ring (S : in out PSP_State; Fence_Issued : out Unsigned_32) is
      Ring_Dwords : constant Unsigned_32 := PSP_RB_Max_Frames * PSP_RB_Frame_Dwords;
   begin
      Fence_Issued := S.Next_Fence;
      if S.Next_Fence < Unsigned_32'Last then
         S.Next_Fence := S.Next_Fence + 1;
      else
         S.Next_Fence := 1;
      end if;
      S.WPTR_Dwords :=
        ((S.WPTR_Dwords / PSP_RB_Frame_Dwords) * PSP_RB_Frame_Dwords + PSP_RB_Frame_Dwords)
        mod Ring_Dwords;
   end Advance_Ring;

   procedure Note_Ring_Created (S : out PSP_State) is
   begin
      S :=
        (Phase       => PSP_Ring_Created,
         WPTR_Dwords => 0,
         Next_Fence  => 1,
         TMR_Bytes   => 0,
         Loaded      => [others => False],
         Last_Status => 0);
   end Note_Ring_Created;

   procedure Note_TOC_Loaded (S : in out PSP_State; Required_TMR_Bytes : Unsigned_32) is
   begin
      if S.Phase = PSP_Ring_Created and then Required_TMR_Bytes >= 1_048_576 then
         S.Phase     := PSP_TOC_Loaded;
         S.TMR_Bytes := Required_TMR_Bytes;
      else
         S.Phase := PSP_Faulted;
      end if;
   end Note_TOC_Loaded;

   procedure Note_TMR_Ready (S : in out PSP_State) is
   begin
      if S.Phase = PSP_TOC_Loaded then
         S.Phase := PSP_TMR_Ready;
      else
         S.Phase := PSP_Faulted;
      end if;
   end Note_TMR_Ready;

   procedure Note_Firmware_Loaded (S : in out PSP_State; Kind : Firmware_Kind) is
   begin
      S.Loaded (Kind) := True;
   end Note_Firmware_Loaded;

   procedure Finalize_Autoload (S : in out PSP_State) is
   begin
      if S.Phase in PSP_TMR_Ready | PSP_Firmware_Ready
        and then Core_Graphics_Firmware_Loaded (S)
      then
         S.Phase := PSP_Firmware_Ready;
      else
         S.Phase := PSP_Faulted;
      end if;
   end Finalize_Autoload;

   procedure Apply_Power_Target
     (S      : in out Waitboost_State;
      Action : out Power_Action)
   is
      Want : constant Unsigned_32 :=
        (if S.Policy_Enabled and then S.Boost_Active
         then Boosted_GfxClk_MHz
         else Idle_GfxClk_MHz);
   begin
      Action := (others => <>);
      if not S.GfxOff_Disallowed then
         S.GfxOff_Disallowed         := True;
         Action.Send_GfxOff_Disallow := True;
      end if;
      S.Target_MHz := Want;
      if S.Applied_MHz /= Want then
         S.Applied_MHz            := Want;
         Action.Send_Set_Hard_Min := True;
         Action.Hard_Min_MHz      := Want;
      end if;
   end Apply_Power_Target;

   procedure Extend_Hold
     (S       : in out Waitboost_State;
      Now_Ms  : Unsigned_64;
      Hold_Ms : Unsigned_64;
      Action  : out Power_Action)
   is
      Deadline : constant Unsigned_64 :=
        (if Now_Ms <= Unsigned_64'Last - Hold_Ms then Now_Ms + Hold_Ms
         else Unsigned_64'Last);
   begin
      if S.Boost_Hints < Unsigned_64'Last then
         S.Boost_Hints := S.Boost_Hints + 1;
      end if;
      if S.Policy_Enabled then
         if Deadline > S.Hold_Until_Ms then
            S.Hold_Until_Ms := Deadline;
         end if;
         S.Boost_Active := True;
      end if;
      Apply_Power_Target (S, Action);
   end Extend_Hold;

   procedure Note_Input_Boost
     (S      : in out Waitboost_State;
      Now_Ms : Unsigned_64;
      Action : out Power_Action)
   is
   begin
      Extend_Hold (S, Now_Ms, Input_Hold_Ms, Action);
   end Note_Input_Boost;

   procedure Note_Work_Boost
     (S      : in out Waitboost_State;
      Now_Ms : Unsigned_64;
      Action : out Power_Action)
   is
   begin
      Extend_Hold (S, Now_Ms, Work_Hold_Ms, Action);
   end Note_Work_Boost;

   procedure Set_Policy
     (S       : in out Waitboost_State;
      Enabled : Boolean;
      Now_Ms  : Unsigned_64;
      Action  : out Power_Action)
   is
   begin
      S.Policy_Enabled := Enabled;
      if not Enabled then
         S.Boost_Active  := False;
         S.Hold_Until_Ms := 0;
      elsif S.Hold_Until_Ms > Now_Ms then
         S.Boost_Active := True;
      end if;
      Apply_Power_Target (S, Action);
   end Set_Policy;

   procedure Tick_Power
     (S      : in out Waitboost_State;
      Now_Ms : Unsigned_64;
      Action : out Power_Action)
   is
   begin
      if S.Boost_Active and then Now_Ms >= S.Hold_Until_Ms then
         S.Boost_Active := False;
      end if;
      Apply_Power_Target (S, Action);
   end Tick_Power;
end Radeon_GPU_PSP_SMU;
