------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK DCN 3.1.5 hardware DDC/I2C controller codecs, E-DDC multi-block
--  EDID/DisplayID transaction planner, and HPD hotplug IRQ / storm filter
--  (Linux reference: dcn_3_1_5_offset.h, dce_i2c_hw.c, irq_service_dcn315.c).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_DCN315_Regs;

package Radeon_GPU_DCN315_DDC with SPARK_Mode, Pure is
   package Regs renames Radeon_GPU_DCN315_Regs;

   --  DCN 3.1.5 has 5 DDC I2C engines (DDC1..DDC5, indexed 0..4) and
   --  5 HPD pins (HPD0..HPD4, indexed 0..4). All live in DMU segment 2.
   DDC_Count : constant := 5;
   subtype DDC_Index is Natural range 0 .. DDC_Count - 1;

   HPD_Count : constant := 5;
   subtype HPD_Index is Natural range 0 .. HPD_Count - 1;

   --  DCN 3.1.5 reference clock (48 MHz XTAL on Granite Ridge / Raphael).
   Ref_Clock_kHz       : constant := 48_000;
   Standard_Speed_kHz  : constant := 100;
   Fast_Speed_kHz      : constant := 400;

   --  E-DDC 7-bit I2C addresses (shifted left 1 on wire).
   EDID_I2C_Addr_7bit    : constant Unsigned_8 := 16#50#;
   Segment_I2C_Addr_7bit : constant Unsigned_8 := 16#30#;
   SCDC_I2C_Addr_7bit    : constant Unsigned_8 := 16#54#; -- HDMI 2.0/2.1 SCDC

   --  Chunk size per hardware I2C read (16 bytes fits every EDID monitor and
   --  stays far below DCN 3.1.5's 144-byte I2C hardware FIFO).
   EDID_Chunk_Bytes : constant := 16;
   EDID_Block_Bytes : constant := 128;
   Max_EDID_Blocks  : constant := 4; -- 512 bytes (base + CTA-861 + DisplayID)

   ---------------------------------------------------------------------------
   --  DCN 3.1.5 I2C register offsets (relative to DMU_Base_2 = 0x34C0)
   ---------------------------------------------------------------------------
   Reg_DC_I2C_CONTROL      : constant Unsigned_32 := 16#1E98#;
   Reg_DC_I2C_ARBITRATION  : constant Unsigned_32 := 16#1E99#;
   Reg_DC_I2C_SW_STATUS    : constant Unsigned_32 := 16#1E9B#;
   Reg_DC_I2C_DDC1_HW_STAT : constant Unsigned_32 := 16#1E9C#; -- +1 per DDC
   Reg_DC_I2C_DDC1_SPEED   : constant Unsigned_32 := 16#1EA2#; -- +2 per DDC
   Reg_DC_I2C_DDC1_SETUP   : constant Unsigned_32 := 16#1EA3#; -- +2 per DDC
   Reg_DC_I2C_TRANSACTION0 : constant Unsigned_32 := 16#1EAE#; -- +1 per tx (0..3)
   Reg_DC_I2C_DATA         : constant Unsigned_32 := 16#1EB2#;

   subtype Tx_Slot is Natural range 0 .. 3;

   function DDC_HW_Status_Reg (DMU_Base_2 : Unsigned_32; Engine : DDC_Index)
     return Unsigned_32 is
     (DMU_Base_2 + Reg_DC_I2C_DDC1_HW_STAT + Unsigned_32 (Engine));

   function DDC_Speed_Reg (DMU_Base_2 : Unsigned_32; Engine : DDC_Index)
     return Unsigned_32 is
     (DMU_Base_2 + Reg_DC_I2C_DDC1_SPEED + Unsigned_32 (Engine) * 2);

   function DDC_Setup_Reg (DMU_Base_2 : Unsigned_32; Engine : DDC_Index)
     return Unsigned_32 is
     (DMU_Base_2 + Reg_DC_I2C_DDC1_SETUP + Unsigned_32 (Engine) * 2);

   function Transaction_Reg (DMU_Base_2 : Unsigned_32; Slot : Tx_Slot)
     return Unsigned_32 is
     (DMU_Base_2 + Reg_DC_I2C_TRANSACTION0 + Unsigned_32 (Slot));

   --  DC_I2C_ARBITRATION bits.
   I2C_ARB_SW_USE_REQ   : constant Unsigned_32 := 16#0010_0000#;
   I2C_ARB_SW_DONE      : constant Unsigned_32 := 16#0020_0000#;
   I2C_ARB_STATUS_SHIFT : constant := 2;
   I2C_ARB_STATUS_MASK  : constant Unsigned_32 := 16#0000_0003#;
   I2C_ARB_SW_OWNED     : constant Unsigned_32 := 1;

   function Arbitration_SW_Owned (Arb_Reg : Unsigned_32) return Boolean is
     ((Shift_Right (Arb_Reg, I2C_ARB_STATUS_SHIFT) and I2C_ARB_STATUS_MASK) = I2C_ARB_SW_OWNED);

   --  DC_I2C_DDC<n>_SPEED & SETUP encoders.
   function Compute_Prescale
     (Ref_kHz   : Positive := Ref_Clock_kHz;
      Speed_kHz : Positive := Standard_Speed_kHz) return Unsigned_16
     with Pre  => Ref_kHz <= 500_000 and then Speed_kHz in 10 .. 1_000,
          Post => Compute_Prescale'Result >= 1;

   function Encode_DDC_Speed (Prescale : Unsigned_16) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (Prescale), 16)
      or Shift_Left (Unsigned_32'(2), 8)   -- START_STOP_TIMING_CNTL = 2
      or Unsigned_32'(2));                  -- THRESHOLD = 2

   function Encode_DDC_Setup (Enable : Boolean; Time_Limit : Unsigned_8 := 24)
     return Unsigned_32 is
     ((if Enable then 16#0000_0040# else 0)
      or Shift_Left (Unsigned_32 (Time_Limit), 24));

   --  DC_I2C_CONTROL encoder.
   function Encode_I2C_Control
     (Engine            : DDC_Index;
      Transaction_Count : Positive;
      Go                : Boolean;
      Soft_Reset        : Boolean := False;
      SW_Status_Reset   : Boolean := False) return Unsigned_32
     with Pre => Transaction_Count in 1 .. 4;

   --  DC_I2C_TRANSACTION<n> encoder (Count excludes the 1-byte I2C address).
   function Encode_Transaction
     (Is_Read      : Boolean;
      Byte_Count   : Positive;
      Send_Start   : Boolean;
      Send_Stop    : Boolean;
      Stop_On_NACK : Boolean := True) return Unsigned_32
     with Pre => Byte_Count in 1 .. 128;

   --  DC_I2C_DATA FIFO encoders / decoders.
   function Encode_Data_Write
     (Byte_Val    : Unsigned_8;
      Set_Index   : Boolean := False;
      Start_Index : Natural := 0) return Unsigned_32
     with Pre => Start_Index < 144;

   function Encode_Data_Read_Start (Start_Index : Natural) return Unsigned_32
     with Pre => Start_Index < 144;

   function Decode_Data_Byte (Data_Reg : Unsigned_32) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Data_Reg, 8) and 16#FF#));

   --  DC_I2C_SW_STATUS decoder.
   type I2C_Outcome is
     (Busy,
      Done_OK,
      NACK,
      Timeout,
      Aborted,
      Overflow,
      Interrupted);

   function Decode_SW_Status (Status_Reg : Unsigned_32) return I2C_Outcome;

   ---------------------------------------------------------------------------
   --  E-DDC EDID Chunk Transaction Plan (2 or 3 I2C transactions)
   ---------------------------------------------------------------------------
   Max_Write_Bytes : constant := 6;
   subtype Write_Index is Natural range 0 .. Max_Write_Bytes - 1;
   type Write_Byte_Array is array (Write_Index) of Unsigned_8;
   type Tx_Word_Array is array (Tx_Slot) of Unsigned_32;

   type EDID_Chunk_Plan is record
      Tx_Count       : Positive range 1 .. 4 := 2;
      Transactions   : Tx_Word_Array         := [others => 0];
      Write_Len      : Natural range 0 .. Max_Write_Bytes := 0;
      Write_Bytes    : Write_Byte_Array      := [others => 0];
      Read_Start_Idx : Natural range 0 .. Max_Write_Bytes := 0;
      Read_Len       : Positive range 1 .. EDID_Chunk_Bytes := EDID_Chunk_Bytes;
   end record;

   --  Plan the exact DCN hardware I2C transactions to read Chunk_Len bytes
   --  starting at byte Byte_Offset (0..511) of E-DDC EDID/DisplayID.
   function Plan_EDID_Read
     (Byte_Offset : Natural;
      Chunk_Len   : Positive := EDID_Chunk_Bytes) return EDID_Chunk_Plan
     with Pre  => Byte_Offset < Max_EDID_Blocks * EDID_Block_Bytes and then
                  Chunk_Len <= EDID_Chunk_Bytes and then
                  Byte_Offset + Chunk_Len <= Max_EDID_Blocks * EDID_Block_Bytes and then
                  (Byte_Offset / 256) = ((Byte_Offset + Chunk_Len - 1) / 256),
          Post => Plan_EDID_Read'Result.Read_Len = Chunk_Len and then
                  Plan_EDID_Read'Result.Write_Len > 0 and then
                  Plan_EDID_Read'Result.Read_Start_Idx = Plan_EDID_Read'Result.Write_Len;

   --  Plan a 1-byte SCDC (0x54) register write (used for HDMI 2.0 scrambling /
   --  1/40 TMDS clock ratio and HDMI 2.1 FRL configuration).
   function Plan_SCDC_Write (Reg_Addr, Value : Unsigned_8) return EDID_Chunk_Plan
     with Post => Plan_SCDC_Write'Result.Tx_Count = 1 and then
                  Plan_SCDC_Write'Result.Write_Len = 3;

   --  Plan a 1-byte SCDC (0x54) register read (status flags / FRL link training).
   function Plan_SCDC_Read (Reg_Addr : Unsigned_8) return EDID_Chunk_Plan
     with Post => Plan_SCDC_Read'Result.Tx_Count = 2 and then
                  Plan_SCDC_Read'Result.Read_Len = 1;

   ---------------------------------------------------------------------------
   --  DCN 3.1.5 HPD (Hot-Plug Detect) registers & IH IRQ storm filter
   ---------------------------------------------------------------------------
   Reg_HPD0_INT_STATUS  : constant Unsigned_32 := 16#1F14#;
   Reg_HPD0_INT_CONTROL : constant Unsigned_32 := 16#1F15#;
   Reg_HPD0_CONTROL     : constant Unsigned_32 := 16#1F16#;
   HPD_Stride           : constant Unsigned_32 := 16#0008#;

   function HPD_Int_Status_Reg (DMU_Base_2 : Unsigned_32; Pin : HPD_Index)
     return Unsigned_32 is
     (DMU_Base_2 + Reg_HPD0_INT_STATUS + Unsigned_32 (Pin) * HPD_Stride);

   function HPD_Int_Control_Reg (DMU_Base_2 : Unsigned_32; Pin : HPD_Index)
     return Unsigned_32 is
     (DMU_Base_2 + Reg_HPD0_INT_CONTROL + Unsigned_32 (Pin) * HPD_Stride);

   function HPD_Control_Reg (DMU_Base_2 : Unsigned_32; Pin : HPD_Index)
     return Unsigned_32 is
     (DMU_Base_2 + Reg_HPD0_CONTROL + Unsigned_32 (Pin) * HPD_Stride);

   function HPD_Connected (Int_Status_Reg : Unsigned_32) return Boolean is
     ((Int_Status_Reg and 16#0000_0002#) /= 0); -- DC_HPD_SENSE

   function HPD_Int_Pending (Int_Status_Reg : Unsigned_32) return Boolean is
     ((Int_Status_Reg and 16#0000_0001#) /= 0); -- DC_HPD_INT_STATUS

   --  Arm HPD interrupt for the opposite polarity of Currently_Connected
   --  (so we trigger on disconnect when connected, or connect when disconnected).
   function Encode_HPD_Int_Control
     (Currently_Connected : Boolean;
      Enable_IRQ          : Boolean;
      Ack                 : Boolean := True) return Unsigned_32 is
     ((if Ack then 16#0000_0001# else 0)
      or (if not Currently_Connected then 16#0000_0100# else 0) -- INT_POLARITY
      or (if Enable_IRQ then 16#0001_0000# else 0));            -- INT_EN

   HPD_Control_Default : constant Unsigned_32 :=
     16#1000_0000#             -- DC_HPD_EN = 1
     or (500 * 16#0001_0000#)  -- RX_INT_TIMER = 500
     or 500;                   -- CONNECTION_TIMER = 500

   --  IH 5.2.1 HPD IRQ source decoding (DCN client 0x04, SRCID 0x42 =
   --  DCN_1_0__SRCID__DC_HPD1_INT, CTXID 0..4 = HPD0..4, 6..10 = HPD0..4 RX).
   DCN_Src_HPD : constant Unsigned_8 := 16#42#;

   --  DC_HPD_INT_CONTROL RX interrupt ack bit (bit 20).
   HPD_RX_Int_Ack_Bit : constant Unsigned_32 := 16#0010_0000#;

   type HPD_IRQ_Match is record
      Matched : Boolean   := False;
      Pin     : HPD_Index := 0;
      Is_RX   : Boolean   := False;
   end record;

   function Decode_HPD_IRQ (IV : Regs.IH_IV_Entry) return HPD_IRQ_Match;

   --  Per-pin HPD debounce, storm filter, and periodic sense fallback tracker.
   Storm_Window_Ms        : constant Unsigned_64 := 1_000;
   Storm_Burst_Limit      : constant Natural     := 10;
   Storm_Reenable_Ms      : constant Unsigned_64 := 60_000;
   Settle_Disconnect_Ms   : constant Unsigned_64 := 100;
   Settle_Connect_Ms      : constant Unsigned_64 := 250;
   HPD_Poll_Interval_Ms   : constant Unsigned_64 := 250;
   Lightup_Retry_Delay_Ms : constant Unsigned_64 := 500;
   Max_Lightup_Retries    : constant Natural     := 6;

   type HPD_Pin_State is record
      Connected            : Boolean     := False; -- last settled state
      Raw_Connected        : Boolean     := False; -- latest observed HW sense
      Pending_Settle       : Boolean     := False;
      Saw_Disconnect_Pulse : Boolean     := False; -- low edge while settled connected
      Last_Edge_Ms         : Unsigned_64 := 0;
      Masked               : Boolean     := False;
      Masked_At_Ms         : Unsigned_64 := 0;
      Window_Start         : Unsigned_64 := 0;
      Window_Events        : Natural     := 0;
      Total_Events         : Unsigned_64 := 0;
   end record;

   type HPD_Filter_Result is record
      Changed    : Boolean := False;
      Storm_Mask : Boolean := False;
   end record;

   type HPD_Settled_Action is
     (HPD_None,
      HPD_Disconnected,
      HPD_Connected,
      HPD_Reconnected_Pulse);

   procedure Init_HPD_Pin
     (State             : out HPD_Pin_State;
      Initial_Connected : Boolean)
     with Post => State.Connected = Initial_Connected and then
                  State.Raw_Connected = Initial_Connected and then
                  not State.Pending_Settle and then
                  not State.Saw_Disconnect_Pulse and then
                  not State.Masked;

   procedure Note_HPD_Event
     (State         : in out HPD_Pin_State;
      Now_Connected : Boolean;
      Now_Ms        : Unsigned_64;
      Result        : out HPD_Filter_Result)
     with Post => State.Raw_Connected = Now_Connected and then
                  (if Result.Storm_Mask then State.Masked);

   --  Periodic MMIO sense poll & settle evaluation: catches missed IRQ edges,
   --  re-enables storm-masked pins after Storm_Reenable_Ms, and emits debounced
   --  disconnect/connect/pulse actions once the cable sense has settled.
   procedure Poll_HPD_Pin
     (State         : in out HPD_Pin_State;
      Now_Connected : Boolean;
      Now_Ms        : Unsigned_64;
      Unmask_IRQ    : out Boolean;
      Rearm_IRQ     : out Boolean;
      Action        : out HPD_Settled_Action)
     with Post =>
       State.Raw_Connected = Now_Connected and then
       (if Action = HPD_Disconnected then not State.Connected and then not State.Pending_Settle) and then
       (if Action = HPD_Connected then State.Connected and then not State.Pending_Settle) and then
       (if Action = HPD_Reconnected_Pulse then State.Connected and then not State.Pending_Settle);

   ---------------------------------------------------------------------------
   --  Primary-output disconnect / reconnect & HDMI light-up recovery tracker
   ---------------------------------------------------------------------------
   type Output_Link_Phase is
     (Link_Lit,
      Link_Disconnected,
      Link_DPMS_Off,
      Link_Awaiting_Lightup,
      Link_Failed);

   type Link_Recovery_State is record
      Phase             : Output_Link_Phase := Link_Lit;
      DPMS_Blanked      : Boolean           := False;
      Retries_Used      : Natural range 0 .. Max_Lightup_Retries := 0;
      Next_Attempt_Ms   : Unsigned_64 := 0;
      SCDC_Loss_Streak  : Natural range 0 .. 4 := 0;
      Disconnect_Count  : Unsigned_64 := 0;
      DPMS_Cycle_Count  : Unsigned_64 := 0;
      Lightup_Successes : Unsigned_64 := 0;
      Lightup_Failures  : Unsigned_64 := 0;
   end record;

   function Link_Recovery_Invariant (State : Link_Recovery_State) return Boolean is
     (not State.DPMS_Blanked or else State.Phase = Link_DPMS_Off);

   --  Intentional display low-power / DPMS standby: suppresses automatic HPD
   --  bounce or SCDC light-ups until Exit_DPMS_Off is explicitly requested.
   procedure Enter_DPMS_Off (State : in out Link_Recovery_State)
     with Post => State.DPMS_Blanked and then
                  State.Phase = Link_DPMS_Off and then
                  State.Retries_Used = 0 and then
                  State.Next_Attempt_Ms = 0 and then
                  State.SCDC_Loss_Streak = 0 and then
                  Link_Recovery_Invariant (State);

   --  Leave intentional DPMS standby: if a monitor is currently attached, arm
   --  immediate light-up (with retries if a KVM/sink wakes slowly); otherwise
   --  transition to Link_Disconnected so the next HPD connect lights it up.
   procedure Exit_DPMS_Off
     (State     : in out Link_Recovery_State;
      Connected : Boolean;
      Now_Ms    : Unsigned_64)
     with Post => not State.DPMS_Blanked and then
                  State.Retries_Used = 0 and then
                  State.SCDC_Loss_Streak = 0 and then
                  Link_Recovery_Invariant (State) and then
                  (if Connected
                   then State.Phase = Link_Awaiting_Lightup
                        and then State.Next_Attempt_Ms = Now_Ms
                   else State.Phase = Link_Disconnected
                        and then State.Next_Attempt_Ms = 0);

   procedure Note_Link_Disconnect (State : in out Link_Recovery_State)
     with Post => State.Retries_Used = 0 and then
                  State.SCDC_Loss_Streak = 0 and then
                  State.DPMS_Blanked = State.DPMS_Blanked'Old and then
                  State.Phase = (if State.DPMS_Blanked then Link_DPMS_Off else Link_Disconnected) and then
                  Link_Recovery_Invariant (State);

   procedure Schedule_Lightup
     (State  : in out Link_Recovery_State;
      Now_Ms : Unsigned_64)
     with Post => State.DPMS_Blanked = State.DPMS_Blanked'Old and then
                  State.Retries_Used = 0 and then
                  State.SCDC_Loss_Streak = 0 and then
                  Link_Recovery_Invariant (State) and then
                  (if State.DPMS_Blanked
                   then State.Phase = Link_DPMS_Off and then State.Next_Attempt_Ms = 0
                   else State.Phase = Link_Awaiting_Lightup and then State.Next_Attempt_Ms = Now_Ms);

   function Lightup_Attempt_Due
     (State  : Link_Recovery_State;
      Now_Ms : Unsigned_64) return Boolean is
     (not State.DPMS_Blanked
      and then State.Phase = Link_Awaiting_Lightup
      and then Now_Ms >= State.Next_Attempt_Ms);

   procedure Record_Lightup_Result
     (State     : in out Link_Recovery_State;
      Succeeded : Boolean;
      Now_Ms    : Unsigned_64;
      Exhausted : out Boolean)
     with Pre  => not State.DPMS_Blanked,
          Post => not State.DPMS_Blanked and then
                  Link_Recovery_Invariant (State) and then
                  (if Succeeded
                   then State.Phase = Link_Lit and then State.Retries_Used = 0 and then not Exhausted
                   elsif Exhausted
                   then State.Phase = Link_Failed
                   else State.Phase = Link_Awaiting_Lightup);

   --  Track periodic idle SCDC link-health reads while Link_Lit: two consecutive
   --  unhealthy reads trigger an automatic link retrain without waiting for HPD.
   procedure Note_SCDC_Link_Health
     (State           : in out Link_Recovery_State;
      Link_Healthy    : Boolean;
      Now_Ms          : Unsigned_64;
      Trigger_Retrain : out Boolean)
     with Pre  => Link_Recovery_Invariant (State),
          Post => Link_Recovery_Invariant (State) and then
                  (if State.DPMS_Blanked then not Trigger_Retrain) and then
                  (if Trigger_Retrain
                   then not State.DPMS_Blanked
                        and then State.Phase = Link_Awaiting_Lightup
                        and then State.Next_Attempt_Ms = Now_Ms);
end Radeon_GPU_DCN315_DDC;
