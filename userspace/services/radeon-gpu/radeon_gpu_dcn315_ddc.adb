------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK implementation of DCN 3.1.5 DDC/I2C codecs, E-DDC planner, and HPD
--  hotplug IRQ / storm filter.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_DCN315_DDC with SPARK_Mode is
   function Compute_Prescale
     (Ref_kHz   : Positive := Ref_Clock_kHz;
      Speed_kHz : Positive := Standard_Speed_kHz) return Unsigned_16
   is
      Raw : constant Natural := Ref_kHz / Speed_kHz;
   begin
      if Raw < 1 then
         return 1;
      elsif Raw > Natural (Unsigned_16'Last) then
         return Unsigned_16'Last;
      else
         return Unsigned_16 (Raw);
      end if;
   end Compute_Prescale;

   function Encode_I2C_Control
     (Engine            : DDC_Index;
      Transaction_Count : Positive;
      Go                : Boolean;
      Soft_Reset        : Boolean := False;
      SW_Status_Reset   : Boolean := False) return Unsigned_32
   is
      Word : Unsigned_32 := 0;
   begin
      if Go then
         Word := Word or 16#0000_0001#;
      end if;
      if Soft_Reset then
         Word := Word or 16#0000_0002#;
      end if;
      if SW_Status_Reset then
         Word := Word or 16#0000_0008#;
      end if;
      Word := Word or Shift_Left (Unsigned_32 (Engine), 8);
      Word := Word or Shift_Left (Unsigned_32 (Transaction_Count - 1), 20);
      return Word;
   end Encode_I2C_Control;

   function Encode_Transaction
     (Is_Read      : Boolean;
      Byte_Count   : Positive;
      Send_Start   : Boolean;
      Send_Stop    : Boolean;
      Stop_On_NACK : Boolean := True) return Unsigned_32
   is
      Word : Unsigned_32 := Shift_Left (Unsigned_32 (Byte_Count), 16);
   begin
      if Is_Read then
         Word := Word or 16#0000_0001#;
      end if;
      if Stop_On_NACK then
         Word := Word or 16#0000_0100#;
      end if;
      if Send_Start then
         Word := Word or 16#0000_1000#;
      end if;
      if Send_Stop then
         Word := Word or 16#0000_2000#;
      end if;
      return Word;
   end Encode_Transaction;

   function Encode_Data_Write
     (Byte_Val    : Unsigned_8;
      Set_Index   : Boolean := False;
      Start_Index : Natural := 0) return Unsigned_32
   is
      Word : Unsigned_32 := Shift_Left (Unsigned_32 (Byte_Val), 8);
   begin
      if Set_Index then
         Word := Word or 16#8000_0000# or Shift_Left (Unsigned_32 (Start_Index), 16);
      end if;
      return Word;
   end Encode_Data_Write;

   function Encode_Data_Read_Start (Start_Index : Natural) return Unsigned_32 is
     (16#8000_0001# or Shift_Left (Unsigned_32 (Start_Index), 16));

   function Decode_SW_Status (Status_Reg : Unsigned_32) return I2C_Outcome is
   begin
      if (Status_Reg and 16#0000_0004#) = 0 then -- DC_I2C_SW_DONE = 0
         return Busy;
      elsif (Status_Reg and 16#0000_0010#) /= 0 then
         return Aborted;
      elsif (Status_Reg and 16#0000_0020#) /= 0 then
         return Timeout;
      elsif (Status_Reg and 16#0000_0040#) /= 0 then
         return Interrupted;
      elsif (Status_Reg and 16#0000_0080#) /= 0 then
         return Overflow;
      elsif (Status_Reg and 16#0000_F100#) /= 0 then
         return NACK;
      else
         return Done_OK;
      end if;
   end Decode_SW_Status;

   function Plan_EDID_Read
     (Byte_Offset : Natural;
      Chunk_Len   : Positive := EDID_Chunk_Bytes) return EDID_Chunk_Plan
   is
      Segment  : constant Unsigned_8 := Unsigned_8 (Byte_Offset / 256);
      Word_Off : constant Unsigned_8 := Unsigned_8 (Byte_Offset mod 256);
      Plan     : EDID_Chunk_Plan;
   begin
      Plan.Read_Len := Chunk_Len;
      if Segment = 0 then
         --  2 transactions: write word offset to 0x50, repeated-start read Chunk_Len.
         Plan.Tx_Count := 2;
         Plan.Transactions (0) := Encode_Transaction
           (Is_Read => False, Byte_Count => 1, Send_Start => True, Send_Stop => False);
         Plan.Transactions (1) := Encode_Transaction
           (Is_Read => True, Byte_Count => Chunk_Len, Send_Start => True, Send_Stop => True);
         Plan.Write_Bytes (0) := Shift_Left (EDID_I2C_Addr_7bit, 1);          -- 0xA0 (W)
         Plan.Write_Bytes (1) := Word_Off;
         Plan.Write_Bytes (2) := Shift_Left (EDID_I2C_Addr_7bit, 1) or 1;     -- 0xA1 (R)
         Plan.Write_Len := 3;
         Plan.Read_Start_Idx := 3;
      else
         --  3 transactions: write E-DDC segment to 0x30, write word offset to 0x50,
         --  repeated-start read Chunk_Len from 0x50.
         Plan.Tx_Count := 3;
         Plan.Transactions (0) := Encode_Transaction
           (Is_Read => False, Byte_Count => 1, Send_Start => True, Send_Stop => False);
         Plan.Transactions (1) := Encode_Transaction
           (Is_Read => False, Byte_Count => 1, Send_Start => True, Send_Stop => False);
         Plan.Transactions (2) := Encode_Transaction
           (Is_Read => True, Byte_Count => Chunk_Len, Send_Start => True, Send_Stop => True);
         Plan.Write_Bytes (0) := Shift_Left (Segment_I2C_Addr_7bit, 1);       -- 0x60 (W)
         Plan.Write_Bytes (1) := Segment;
         Plan.Write_Bytes (2) := Shift_Left (EDID_I2C_Addr_7bit, 1);          -- 0xA0 (W)
         Plan.Write_Bytes (3) := Word_Off;
         Plan.Write_Bytes (4) := Shift_Left (EDID_I2C_Addr_7bit, 1) or 1;     -- 0xA1 (R)
         Plan.Write_Len := 5;
         Plan.Read_Start_Idx := 5;
      end if;
      return Plan;
   end Plan_EDID_Read;

   function Plan_SCDC_Write (Reg_Addr, Value : Unsigned_8) return EDID_Chunk_Plan is
      Plan : EDID_Chunk_Plan;
   begin
      Plan.Tx_Count := 1;
      Plan.Transactions (0) := Encode_Transaction
        (Is_Read => False, Byte_Count => 2, Send_Start => True, Send_Stop => True);
      Plan.Write_Bytes (0) := Shift_Left (SCDC_I2C_Addr_7bit, 1);             -- 0xA8 (W)
      Plan.Write_Bytes (1) := Reg_Addr;
      Plan.Write_Bytes (2) := Value;
      Plan.Write_Len := 3;
      Plan.Read_Start_Idx := 3;
      Plan.Read_Len := 1;
      return Plan;
   end Plan_SCDC_Write;

   function Plan_SCDC_Read (Reg_Addr : Unsigned_8) return EDID_Chunk_Plan is
      Plan : EDID_Chunk_Plan;
   begin
      Plan.Tx_Count := 2;
      Plan.Transactions (0) := Encode_Transaction
        (Is_Read => False, Byte_Count => 1, Send_Start => True, Send_Stop => False);
      Plan.Transactions (1) := Encode_Transaction
        (Is_Read => True, Byte_Count => 1, Send_Start => True, Send_Stop => True);
      Plan.Write_Bytes (0) := Shift_Left (SCDC_I2C_Addr_7bit, 1);             -- 0xA8 (W)
      Plan.Write_Bytes (1) := Reg_Addr;
      Plan.Write_Bytes (2) := Shift_Left (SCDC_I2C_Addr_7bit, 1) or 1;        -- 0xA9 (R)
      Plan.Write_Len := 3;
      Plan.Read_Start_Idx := 3;
      Plan.Read_Len := 1;
      return Plan;
   end Plan_SCDC_Read;

   function Decode_HPD_IRQ (IV : Regs.IH_IV_Entry) return HPD_IRQ_Match is
      Ctx : constant Unsigned_32 := IV.Src_Data_0 and 16#FF#;
   begin
      if IV.Client_ID /= Regs.SOC15_IH_CLIENTID_DCE or else IV.Src_ID /= DCN_Src_HPD then
         return (Matched => False, Pin => 0, Is_RX => False);
      end if;
      if Ctx < Unsigned_32 (HPD_Count) then
         return (Matched => True, Pin => HPD_Index (Ctx), Is_RX => False);
      elsif Ctx >= 6 and then Ctx < 6 + Unsigned_32 (HPD_Count) then
         return (Matched => True, Pin => HPD_Index (Ctx - 6), Is_RX => True);
      else
         return (Matched => False, Pin => 0, Is_RX => False);
      end if;
   end Decode_HPD_IRQ;

   procedure Init_HPD_Pin
     (State             : out HPD_Pin_State;
      Initial_Connected : Boolean)
   is
   begin
      State :=
        (Connected            => Initial_Connected,
         Raw_Connected        => Initial_Connected,
         Pending_Settle       => False,
         Saw_Disconnect_Pulse => False,
         Last_Edge_Ms         => 0,
         Masked               => False,
         Masked_At_Ms         => 0,
         Window_Start         => 0,
         Window_Events        => 0,
         Total_Events         => 0);
   end Init_HPD_Pin;

   procedure Note_HPD_Event
     (State         : in out HPD_Pin_State;
      Now_Connected : Boolean;
      Now_Ms        : Unsigned_64;
      Result        : out HPD_Filter_Result)
   is
      Prev_Raw : constant Boolean := State.Raw_Connected;
   begin
      Result := (Changed => False, Storm_Mask => False);
      if State.Total_Events < Unsigned_64'Last then
         State.Total_Events := State.Total_Events + 1;
      end if;

      State.Raw_Connected := Now_Connected;
      State.Last_Edge_Ms  := Now_Ms;
      State.Pending_Settle := True;
      if not Now_Connected and then State.Connected then
         State.Saw_Disconnect_Pulse := True;
      end if;

      if State.Window_Events = 0
        or else Now_Ms < State.Window_Start
        or else Now_Ms - State.Window_Start > Storm_Window_Ms
      then
         State.Window_Start  := Now_Ms;
         State.Window_Events := 1;
      elsif State.Window_Events < Natural'Last then
         State.Window_Events := State.Window_Events + 1;
      end if;

      if State.Window_Events > Storm_Burst_Limit then
         State.Masked       := True;
         State.Masked_At_Ms := Now_Ms;
         Result.Storm_Mask  := True;
         return;
      end if;

      if Now_Connected /= Prev_Raw or else Now_Connected /= State.Connected then
         Result.Changed := True;
      end if;
   end Note_HPD_Event;

   procedure Poll_HPD_Pin
     (State         : in out HPD_Pin_State;
      Now_Connected : Boolean;
      Now_Ms        : Unsigned_64;
      Unmask_IRQ    : out Boolean;
      Rearm_IRQ     : out Boolean;
      Action        : out HPD_Settled_Action)
   is
      Required_Settle : Unsigned_64;
   begin
      Unmask_IRQ := False;
      Rearm_IRQ  := False;
      Action     := HPD_None;

      if State.Masked
        and then Now_Ms >= State.Masked_At_Ms
        and then Now_Ms - State.Masked_At_Ms >= Storm_Reenable_Ms
      then
         State.Masked        := False;
         State.Window_Events := 0;
         Unmask_IRQ          := True;
         Rearm_IRQ           := True;
      end if;

      if Now_Connected /= State.Raw_Connected then
         State.Raw_Connected  := Now_Connected;
         State.Last_Edge_Ms   := Now_Ms;
         State.Pending_Settle := True;
         Rearm_IRQ            := True;
         if not Now_Connected and then State.Connected then
            State.Saw_Disconnect_Pulse := True;
         end if;
      elsif Now_Connected /= State.Connected and then not State.Pending_Settle then
         State.Last_Edge_Ms   := Now_Ms;
         State.Pending_Settle := True;
      end if;

      if State.Pending_Settle then
         Required_Settle :=
           (if State.Raw_Connected then Settle_Connect_Ms else Settle_Disconnect_Ms);
         if Now_Ms >= State.Last_Edge_Ms
           and then Now_Ms - State.Last_Edge_Ms >= Required_Settle
         then
            State.Pending_Settle := False;
            if not State.Raw_Connected then
               if State.Connected then
                  State.Connected            := False;
                  State.Saw_Disconnect_Pulse := False;
                  Action                     := HPD_Disconnected;
               else
                  State.Saw_Disconnect_Pulse := False;
               end if;
            else
               if not State.Connected then
                  State.Connected            := True;
                  State.Saw_Disconnect_Pulse := False;
                  Action                     := HPD_Connected;
               elsif State.Saw_Disconnect_Pulse then
                  State.Saw_Disconnect_Pulse := False;
                  Action                     := HPD_Reconnected_Pulse;
               end if;
            end if;
         end if;
      end if;
   end Poll_HPD_Pin;

   procedure Enter_DPMS_Off (State : in out Link_Recovery_State) is
   begin
      State.DPMS_Blanked     := True;
      State.Phase            := Link_DPMS_Off;
      State.Retries_Used     := 0;
      State.Next_Attempt_Ms  := 0;
      State.SCDC_Loss_Streak := 0;
      if State.DPMS_Cycle_Count < Unsigned_64'Last then
         State.DPMS_Cycle_Count := State.DPMS_Cycle_Count + 1;
      end if;
   end Enter_DPMS_Off;

   procedure Exit_DPMS_Off
     (State     : in out Link_Recovery_State;
      Connected : Boolean;
      Now_Ms    : Unsigned_64)
   is
   begin
      State.DPMS_Blanked     := False;
      State.Retries_Used     := 0;
      State.SCDC_Loss_Streak := 0;
      if Connected then
         State.Phase           := Link_Awaiting_Lightup;
         State.Next_Attempt_Ms := Now_Ms;
      else
         State.Phase           := Link_Disconnected;
         State.Next_Attempt_Ms := 0;
      end if;
   end Exit_DPMS_Off;

   procedure Note_Link_Disconnect (State : in out Link_Recovery_State) is
   begin
      State.Phase            := (if State.DPMS_Blanked then Link_DPMS_Off else Link_Disconnected);
      State.Retries_Used     := 0;
      State.Next_Attempt_Ms  := 0;
      State.SCDC_Loss_Streak := 0;
      if State.Disconnect_Count < Unsigned_64'Last then
         State.Disconnect_Count := State.Disconnect_Count + 1;
      end if;
   end Note_Link_Disconnect;

   procedure Schedule_Lightup
     (State  : in out Link_Recovery_State;
      Now_Ms : Unsigned_64)
   is
   begin
      State.Retries_Used     := 0;
      State.SCDC_Loss_Streak := 0;
      if State.DPMS_Blanked then
         State.Phase           := Link_DPMS_Off;
         State.Next_Attempt_Ms := 0;
      else
         State.Phase           := Link_Awaiting_Lightup;
         State.Next_Attempt_Ms := Now_Ms;
      end if;
   end Schedule_Lightup;

   procedure Record_Lightup_Result
     (State     : in out Link_Recovery_State;
      Succeeded : Boolean;
      Now_Ms    : Unsigned_64;
      Exhausted : out Boolean)
   is
   begin
      if Succeeded then
         State.Phase            := Link_Lit;
         State.Retries_Used     := 0;
         State.Next_Attempt_Ms  := 0;
         State.SCDC_Loss_Streak := 0;
         if State.Lightup_Successes < Unsigned_64'Last then
            State.Lightup_Successes := State.Lightup_Successes + 1;
         end if;
         Exhausted := False;
         return;
      end if;

      if State.Lightup_Failures < Unsigned_64'Last then
         State.Lightup_Failures := State.Lightup_Failures + 1;
      end if;

      if State.Retries_Used < Max_Lightup_Retries then
         State.Retries_Used := State.Retries_Used + 1;
         State.Phase        := Link_Awaiting_Lightup;
         if Now_Ms <= Unsigned_64'Last - Lightup_Retry_Delay_Ms then
            State.Next_Attempt_Ms := Now_Ms + Lightup_Retry_Delay_Ms;
         else
            State.Next_Attempt_Ms := Unsigned_64'Last;
         end if;
         Exhausted := False;
      else
         State.Phase           := Link_Failed;
         State.Next_Attempt_Ms := 0;
         Exhausted             := True;
      end if;
   end Record_Lightup_Result;

   procedure Note_SCDC_Link_Health
     (State           : in out Link_Recovery_State;
      Link_Healthy    : Boolean;
      Now_Ms          : Unsigned_64;
      Trigger_Retrain : out Boolean)
   is
   begin
      Trigger_Retrain := False;
      if State.Phase /= Link_Lit then
         State.SCDC_Loss_Streak := 0;
         return;
      end if;

      if Link_Healthy then
         State.SCDC_Loss_Streak := 0;
         return;
      end if;

      if State.SCDC_Loss_Streak < 4 then
         State.SCDC_Loss_Streak := State.SCDC_Loss_Streak + 1;
      end if;

      if State.SCDC_Loss_Streak >= 2 then
         Schedule_Lightup (State, Now_Ms);
         Trigger_Retrain := True;
      end if;
   end Note_SCDC_Link_Health;
end Radeon_GPU_DCN315_DDC;
