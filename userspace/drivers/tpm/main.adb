------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Ring-3 TPM 2.0 CRB & TIS/FIFO driver (SEC-029.4, Service_Role = 63).
--
--  @description
--  Provides capability-gated TPM 2.0 sealing/unsealing, hardware RNG, PCR 11
--  inspection, and hardware NV monotonic anti-rollback counters to secrets.svc.
--  Built with -fstrub=all and -fzero-call-used-regs=used. Relinquishes TPM
--  Locality 0 on every command exit path (CRB LOC_CTRL=2 / TIS ACCESS=0x20)
--  and scrubs all secret/loan/command buffers via CuBit.Secure_Zero.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Foundation;
with CuBit.Foundation.Driver;
with CuBit.Foundation.Poll_Until;
with CuBit.Handles;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Secure_Zero;
with CuBit.TPM_Protocol;
with Domain_Identities;
with Firmware_Tables.TPM2;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.P256.Point;
with Startup;
with TPM2_Protocol;
with TPM2_Session_Crypto;

procedure Main is
   package TP   renames TPM2_Protocol;
   package TSC  renames TPM2_Session_Crypto;
   package P256 renames SPARKTLSCrypto.P256.Point;
   package FTP  renames CuBit.TPM_Protocol;
   package FT   renames Firmware_Tables.TPM2;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package MO   renames CuBit.Handles.Memory_Objects;
   package DI   renames Domain_Identities;

   use type H.ABI.Kind;

   Poll_Limit     : constant := 4_000_000;
   MMIO_Virt_Base : constant Unsigned_64 := 16#0000_2100_0000#;
   MMIO_Window    : constant Unsigned_64 := Unsigned_64 (FT.MMIO_Window_Bytes);

   type Interface_Mode is (Mode_None, Mode_CRB, Mode_TIS);

   Active_Mode  : Interface_Mode := Mode_None;
   MMIO_Phys    : Unsigned_64    := 0;
   MMIO_Virt    : System.Address := System.Null_Address;
   Manufacturer : Unsigned_32    := 0;
   Firmware_Ver : Unsigned_32    := 0;
   NV_Ready     : Boolean        := False;

   --  SEC-029.6: Upgrade-resilient signed TPM 2.0 PolicyAuthorize state.
   --  Once pinned via Op_Set_Boot_Policy, Authority_Qx/Qy is immutable for the
   --  boot session; subsequent calls may rotate Approved_Policy + (Sig_R, Sig_S)
   --  for signed kernel/bootloader upgrades without re-sealing vaults or NV slots.
   type Boot_Policy_State is record
      Active          : Boolean     := False;
      Authority_Qx    : TP.Bytes_32 := [others => 0];
      Authority_Qy    : TP.Bytes_32 := [others => 0];
      Approved_Policy : TP.Bytes_32 := [others => 0];
      Sig_R           : TP.Bytes_32 := [others => 0];
      Sig_S           : TP.Bytes_32 := [others => 0];
   end record;
   Boot_Policy : Boot_Policy_State;

   function Read_8 (Off : Storage_Offset) return Unsigned_8 is
      V : Unsigned_8 with Import, Volatile, Address => MMIO_Virt + Off;
   begin
      return V;
   end Read_8;

   procedure Write_8 (Off : Storage_Offset; Val : Unsigned_8) is
      V : Unsigned_8 with Import, Volatile, Address => MMIO_Virt + Off;
   begin
      V := Val;
   end Write_8;

   function Read_32 (Off : Storage_Offset) return Unsigned_32 is
      V : Unsigned_32 with Import, Volatile, Address => MMIO_Virt + Off;
   begin
      return V;
   end Read_32;

   procedure Write_32 (Off : Storage_Offset; Val : Unsigned_32) is
      V : Unsigned_32 with Import, Volatile, Address => MMIO_Virt + Off;
   begin
      V := Val;
   end Write_32;

   function Read_64 (Off : Storage_Offset) return Unsigned_64 is
      Lo : constant Unsigned_32 := Read_32 (Off);
      Hi : constant Unsigned_32 := Read_32 (Off + 4);
   begin
      return Unsigned_64 (Lo) or Shift_Left (Unsigned_64 (Hi), 32);
   end Read_64;

   ---------------------------------------------------------------------------
   --  Hardware TPM 2.0 CRB & TIS/FIFO Command Submission
   --  Invariant: Locality 0 is relinquished on EVERY exit path!
   ---------------------------------------------------------------------------

   procedure Submit_CRB
     (Cmd      : TP.Byte_Array;
      Cmd_Len  : Natural;
      Resp     : out TP.Byte_Array;
      Resp_Len : out Natural;
      OK       : out Boolean)
   is
      LOC_STATE : constant Storage_Offset := 16#00#;
      LOC_CTRL  : constant Storage_Offset := 16#08#;
      CTRL_REQ  : constant Storage_Offset := 16#40#;
      CTRL_STS  : constant Storage_Offset := 16#44#;
      CTRL_CAN  : constant Storage_Offset := 16#48#;
      CTRL_STRT : constant Storage_Offset := 16#4C#;
      CMD_SIZE  : constant Storage_Offset := 16#58#;
      CMD_LADDR : constant Storage_Offset := 16#5C#;
      CMD_HADDR : constant Storage_Offset := 16#60#;
      RSP_SIZE  : constant Storage_Offset := 16#64#;
      RSP_ADDR  : constant Storage_Offset := 16#68#;

      Cmd_Phys  : Unsigned_64;
      Rsp_Phys  : Unsigned_64;
      Cmd_Off   : Storage_Offset := 16#80#;
      Rsp_Off   : Storage_Offset := 16#80#;
      Max_Cmd   : Unsigned_32;
      Max_Rsp   : Unsigned_32;
      Ready     : Boolean := False;
      Done      : Boolean := False;
      Got_Len   : Unsigned_32;
   begin
      Resp     := [others => 0];
      Resp_Len := 0;
      OK       := False;

      --  1. Request Locality 0 via bounded monotonic MMIO probe (max 250 ms)
      declare
         function Locality_Ready return Boolean is
           ((Read_32 (LOC_STATE) and 16#82#) = 16#82#);
         procedure Wait_Locality is new CuBit.Foundation.Poll_Until (Locality_Ready);
         Timed_Out : Boolean := False;
      begin
         Write_32 (LOC_CTRL, 1);
         Wait_Locality (Budget_Ms => 250, Timed_Out => Timed_Out, Check_Interval => 64);
         Ready := not Timed_Out;
      end;
      if not Ready then
         Write_32 (LOC_CTRL, 2);
         return;
      end if;

      --  2. Transition CRB to Command Ready
      Write_32 (CTRL_REQ, 1);
      Ready := False;
      for I in 1 .. Poll_Limit loop
         if (Read_32 (CTRL_REQ) and 1) = 0 then
            Ready := True;
            exit;
         end if;
      end loop;
      if not Ready or else (Read_32 (CTRL_STS) and 1) /= 0 then
         Write_32 (LOC_CTRL, 2);
         return;
      end if;

      Max_Cmd := Read_32 (CMD_SIZE);
      Max_Rsp := Read_32 (RSP_SIZE);
      if Max_Cmd = 0 or else Max_Cmd > 3968 then Max_Cmd := 3968; end if;
      if Max_Rsp = 0 or else Max_Rsp > 3968 then Max_Rsp := 3968; end if;
      if Unsigned_32 (Cmd_Len) > Max_Cmd then
         Write_32 (CTRL_REQ, 2);
         Write_32 (LOC_CTRL, 2);
         return;
      end if;

      Cmd_Phys := Unsigned_64 (Read_32 (CMD_LADDR))
        or Shift_Left (Unsigned_64 (Read_32 (CMD_HADDR)), 32);
      Rsp_Phys := Read_64 (RSP_ADDR);
      if Cmd_Phys >= MMIO_Phys
        and then Cmd_Phys - MMIO_Phys + Unsigned_64 (Cmd_Len) <= MMIO_Window
      then
         Cmd_Off := Storage_Offset (Cmd_Phys - MMIO_Phys);
      end if;
      if Rsp_Phys >= MMIO_Phys
        and then Rsp_Phys - MMIO_Phys + 10 <= MMIO_Window
      then
         Rsp_Off := Storage_Offset (Rsp_Phys - MMIO_Phys);
      end if;

      --  3. Write command bytes into CRB data buffer
      for I in 0 .. Cmd_Len - 1 loop
         Write_8 (Cmd_Off + Storage_Offset (I), Cmd (Cmd'First + I));
      end loop;

      --  4. Ring CRB_CTRL_START and wait for completion
      Write_32 (CTRL_CAN, 0);
      Write_32 (CTRL_STRT, 1);
      for I in 1 .. Poll_Limit loop
         if (Read_32 (CTRL_STRT) and 1) = 0 then
            Done := True;
            exit;
         end if;
      end loop;
      if not Done then
         Write_32 (CTRL_CAN, 1);
         Write_32 (CTRL_REQ, 2);
         Write_32 (LOC_CTRL, 2);
         return;
      end if;

      --  5. Read 10-byte response header & payload
      for I in 0 .. 9 loop
         Resp (Resp'First + I) := Read_8 (Rsp_Off + Storage_Offset (I));
      end loop;
      Got_Len :=
        Shift_Left (Unsigned_32 (Resp (Resp'First + 2)), 24)
        or Shift_Left (Unsigned_32 (Resp (Resp'First + 3)), 16)
        or Shift_Left (Unsigned_32 (Resp (Resp'First + 4)), 8)
        or Unsigned_32 (Resp (Resp'First + 5));

      if Got_Len >= 10
        and then Got_Len <= Max_Rsp
        and then Got_Len <= Unsigned_32 (Resp'Length)
        and then Unsigned_64 (Rsp_Off) + Unsigned_64 (Got_Len) <= MMIO_Window
      then
         for I in 10 .. Natural (Got_Len) - 1 loop
            Resp (Resp'First + I) := Read_8 (Rsp_Off + Storage_Offset (I));
         end loop;
         Resp_Len := Natural (Got_Len);
         OK       := True;
      end if;

      --  6. Scrub CRB data buffer + go idle + relinquish Locality 0
      for I in 0 .. Natural'Max (Cmd_Len, Resp_Len) - 1 loop
         if Unsigned_64 (Cmd_Off) + Unsigned_64 (I) < MMIO_Window then
            Write_8 (Cmd_Off + Storage_Offset (I), 0);
         end if;
      end loop;
      Write_32 (CTRL_REQ, 2);
      Write_32 (LOC_CTRL, 2);
   end Submit_CRB;

   procedure Submit_TIS
     (Cmd      : TP.Byte_Array;
      Cmd_Len  : Natural;
      Resp     : out TP.Byte_Array;
      Resp_Len : out Natural;
      OK       : out Boolean)
   is
      TPM_ACCESS     : constant Storage_Offset := 16#00#;
      TPM_STS        : constant Storage_Offset := 16#18#;
      TPM_FIFO       : constant Storage_Offset := 16#24#;
      STS_DATA_AVAIL : constant Unsigned_32 := 16#10#;
      STS_GO         : constant Unsigned_32 := 16#20#;
      STS_CMD_READY  : constant Unsigned_32 := 16#40#;
      STS_VALID      : constant Unsigned_32 := 16#80#;
      Ready          : Boolean := False;
      Idx            : Natural := 0;
      Burst          : Natural;
      Got_Len        : Unsigned_32;
   begin
      Resp     := [others => 0];
      Resp_Len := 0;
      OK       := False;

      --  1. Request Locality 0 (bounded by monotonic clock, max 250 ms)
      declare
         Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 250;
      begin
         Write_8 (TPM_ACCESS, 16#02#);
         for I in 1 .. Poll_Limit loop
            if (Read_8 (TPM_ACCESS) and 16#A0#) = 16#A0# then
               Ready := True;
               exit;
            end if;
            exit when I mod 256 = 0 and then CuBit.Monotonic.Milliseconds >= Deadline;
         end loop;
      end;
      if not Ready then
         Write_8 (TPM_ACCESS, 16#20#);
         return;
      end if;

      --  2. Command Ready
      Write_32 (TPM_STS, STS_CMD_READY);
      Ready := False;
      for I in 1 .. Poll_Limit loop
         if (Read_32 (TPM_STS) and STS_CMD_READY) /= 0 then
            Ready := True;
            exit;
         end if;
      end loop;
      if not Ready then
         Write_8 (TPM_ACCESS, 16#20#);
         return;
      end if;

      --  3. Write command bytes to FIFO
      while Idx < Cmd_Len loop
         Burst := Natural (Shift_Right (Read_32 (TPM_STS), 8) and 16#FFFF#);
         if Burst = 0 then
            Burst := 1;
         end if;
         while Burst > 0 and then Idx < Cmd_Len loop
            Write_8 (TPM_FIFO, Cmd (Cmd'First + Idx));
            Idx   := Idx + 1;
            Burst := Burst - 1;
         end loop;
      end loop;

      --  4. Trigger TPM_GO and wait for response data
      Write_32 (TPM_STS, STS_GO);
      Ready := False;
      for I in 1 .. Poll_Limit loop
         if (Read_32 (TPM_STS) and (STS_VALID or STS_DATA_AVAIL))
            = (STS_VALID or STS_DATA_AVAIL)
         then
            Ready := True;
            exit;
         end if;
      end loop;
      if not Ready then
         Write_32 (TPM_STS, STS_CMD_READY);
         Write_8 (TPM_ACCESS, 16#20#);
         return;
      end if;

      --  5. Read 10-byte response header + body
      for I in 0 .. 9 loop
         Resp (Resp'First + I) := Read_8 (TPM_FIFO);
      end loop;
      Got_Len :=
        Shift_Left (Unsigned_32 (Resp (Resp'First + 2)), 24)
        or Shift_Left (Unsigned_32 (Resp (Resp'First + 3)), 16)
        or Shift_Left (Unsigned_32 (Resp (Resp'First + 4)), 8)
        or Unsigned_32 (Resp (Resp'First + 5));
      if Got_Len >= 10 and then Got_Len <= Unsigned_32 (Resp'Length) then
         for I in 10 .. Natural (Got_Len) - 1 loop
            Resp (Resp'First + I) := Read_8 (TPM_FIFO);
         end loop;
         Resp_Len := Natural (Got_Len);
         OK       := True;
      end if;

      --  6. Command Ready + relinquish Locality 0
      Write_32 (TPM_STS, STS_CMD_READY);
      Write_8 (TPM_ACCESS, 16#20#);
   end Submit_TIS;

   procedure Submit_TPM
     (Cmd      : TP.Byte_Array;
      Cmd_Len  : Natural;
      Resp     : out TP.Byte_Array;
      Resp_Len : out Natural;
      OK       : out Boolean)
   is
   begin
      case Active_Mode is
         when Mode_CRB => Submit_CRB (Cmd, Cmd_Len, Resp, Resp_Len, OK);
         when Mode_TIS => Submit_TIS (Cmd, Cmd_Len, Resp, Resp_Len, OK);
         when Mode_None =>
            Resp     := [others => 0];
            Resp_Len := 0;
            OK       := False;
      end case;
   end Submit_TPM;

   procedure Flush_Handle (Handle : Unsigned_32) is
      Cmd  : TP.Byte_Array (0 .. 31);
      Resp : TP.Byte_Array (0 .. 31);
      CL, RL : Natural := 0;
      OK : Boolean := False;
      pragma Warnings (Off, RL);
      pragma Warnings (Off, OK);
   begin
      if Handle /= 0 then
         TP.Build_Flush_Context (Handle, Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
      end if;
   end Flush_Handle;

   procedure Probe_Hardware is
      Desc    : HIPC.Description;
      Mapped  : Boolean := False;
      Intf_ID : Unsigned_32;
      Cmd     : TP.Byte_Array (0 .. 63);
      Resp    : TP.Byte_Array (0 .. 127);
      CL, RL  : Natural;
      OK      : Boolean;
      Prop    : Unsigned_32 := 0;
      Val     : Unsigned_32 := 0;
      Parse_OK : Boolean := False;
   begin
      if not Startup.Tpm_Mmio.Present then
         CuBit.Log.Info ("tpm.drv: no tpm_mmio capability granted (Degraded: No TPM)");
         return;
      end if;
      Desc := HIPC.Describe (Startup.Tpm_Mmio.Value);
      if not Desc.Current or else Desc.Kind /= H.ABI.Device_Memory
        or else not Desc.Held.Read or else not Desc.Held.Write
        or else Desc.Parameter < MMIO_Window
      then
         CuBit.Log.Warning ("tpm.drv: tpm_mmio capability invalid or too small");
         return;
      end if;
      MMIO_Phys := Desc.Object;
      Mapped := CuBit.Handles.Devices.Map_Device
        (Startup.Tpm_Mmio.Value, MMIO_Phys, MMIO_Virt_Base, MMIO_Window / 4_096,
         Read_Only => False);
      if not Mapped then
         CuBit.Log.Warning ("tpm.drv: failed to map TPM MMIO window");
         return;
      end if;
      MMIO_Virt := System'To_Address (MMIO_Virt_Base);

      --  Auto-detect PTP Interface Type at offset 0x30 (TPM_INTF_ID_0):
      --    bits 3:0 = 1 => CRB (where 0x0080..0x0FFF is the CRB data buffer,
      --    so TIS TPM_DID_VID at 0x0F00 reads 0 and must NOT be probed on CRB);
      --    0 or 15 => TIS/FIFO, where TPM_DID_VID (0x0F00) must be decoded.
      Intf_ID := Read_32 (16#30#);
      if Intf_ID = 16#FFFF_FFFF# or else Intf_ID = 0 then
         CuBit.Log.Info ("tpm.drv: no TPM 2.0 device decoded at MMIO base");
         return;
      end if;
      if (Intf_ID and 16#0F#) = 1 then
         Active_Mode := Mode_CRB;
      else
         declare
            DID_VID : constant Unsigned_32 := Read_32 (16#0F00#);
         begin
            if DID_VID = 16#FFFF_FFFF# or else DID_VID = 0 then
               CuBit.Log.Info ("tpm.drv: no TIS TPM 2.0 DID_VID decoded at MMIO base");
               return;
            end if;
         end;
         Active_Mode := Mode_TIS;
      end if;

      --  Query Manufacturer & Firmware Version via TPM2_GetCapability
      TP.Build_Get_Capability (TP.TPM_PT_MANUFACTURER, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      if OK and then RL >= TP.Header_Bytes then
         TP.Parse_Get_Capability_Property (Resp (0 .. RL - 1), Prop, Val, Parse_OK);
         if Parse_OK then
            Manufacturer := Val;
         end if;
      else
         --  If CRB probe failed, try TIS fallback once before declaring absent.
         if Active_Mode = Mode_CRB then
            Active_Mode := Mode_TIS;
            Submit_TPM (Cmd, CL, Resp, RL, OK);
            if OK and then RL >= TP.Header_Bytes then
               TP.Parse_Get_Capability_Property (Resp (0 .. RL - 1), Prop, Val, Parse_OK);
               if Parse_OK then
                  Manufacturer := Val;
               end if;
            end if;
         end if;
      end if;

      if not OK or else not Parse_OK then
         Active_Mode := Mode_None;
         CuBit.Log.Warning ("tpm.drv: TPM MMIO did not respond to GetCapability");
         return;
      end if;

      TP.Build_Get_Capability (TP.TPM_PT_FIRMWARE_VER_1, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      if OK and then RL >= TP.Header_Bytes then
         TP.Parse_Get_Capability_Property (Resp (0 .. RL - 1), Prop, Val, Parse_OK);
         if Parse_OK then
            Firmware_Ver := Val;
         end if;
      end if;
      NV_Ready := True;
      CuBit.Log.Info
        ("tpm.drv: TPM 2.0 ready ("
         & (if Active_Mode = Mode_CRB then "CRB" else "TIS")
         & ") Locality 0 relinquished after probe");
   end Probe_Hardware;

   ---------------------------------------------------------------------------
   --  IPC Helpers & Operation Handlers
   ---------------------------------------------------------------------------

   procedure Answer
     (To    : Process_ID;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0;
      W1    : Unsigned_64 := 0;
      W2    : Unsigned_64 := 0;
      W3    : Unsigned_64 := 0;
      Len   : Unsigned_8  := 4)
   is
      Ans : Message := NULL_MESSAGE;
      Ign : Unsigned_64;
      pragma Unreferenced (Ign);
   begin
      Ans.tag   := (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0);
      Ans.words := [W0, W1, W2, W3];
      Ign       := reply (To, Ans);
   end Answer;

   function Is_Vault_Caller (Request : Message) return Boolean is
     (DI."=" (Request.senderDomain, DI.System_Domain)
      and then Request.authorityTag = FTP.TPM_Vault_Tag);

   procedure Handle_NV_Read (From : Process_ID; Request : Message) is
      Slot   : constant Unsigned_64 := Request.words (0);
      Cmd    : TP.Byte_Array (0 .. 63);
      Resp   : TP.Byte_Array (0 .. 127);
      CL, RL : Natural;
      OK     : Boolean;
      Val    : Unsigned_64 := 0;
      V_OK   : Boolean := False;
   begin
      if Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      elsif Slot > FTP.Max_NV_Slot then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      TP.Build_NV_Read_U64 (FTP.NV_Counter_Base_Index + Unsigned_32 (Slot), Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      if OK and then RL >= TP.Header_Bytes then
         TP.Parse_NV_Read_U64 (Resp (0 .. RL - 1), Val, V_OK);
      end if;
      if V_OK then
         Answer (From, FTP.Reply_OK, Val, Len => 1);
      else
         --  Not yet defined => return 0 cleanly so secrets.svc knows counter=0.
         Answer (From, FTP.Reply_OK, 0, Len => 1);
      end if;
   end Handle_NV_Read;

   procedure SHA256_32 (Data : TP.Bytes_32; Digest : out TP.Bytes_32) is
      In_B  : SPARKNaCl.Byte_Seq (0 .. 31);
      Out_D : SPARKTLSCrypto.Hashing.SHA256.Digest;
   begin
      for I in 0 .. 31 loop
         In_B (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Data (I));
      end loop;
      SPARKTLSCrypto.Hashing.SHA256.Hash (Out_D, In_B);
      for I in 0 .. 31 loop
         Digest (I) := Unsigned_8 (Out_D (SPARKNaCl.N32 (I)));
      end loop;
   end SHA256_32;

   procedure Verify_Authority_Approval
     (Qx         : TP.Bytes_32;
      Qy         : TP.Bytes_32;
      Approved   : TP.Bytes_32;
      Sig_R      : TP.Bytes_32;
      Sig_S      : TP.Bytes_32;
      Key_Name   : out TP.Byte_Array;
      Name_Len   : out Natural;
      Hierarchy  : out Unsigned_32;
      Ticket_Dig : out TP.Bytes_32;
      OK         : out Boolean)
   is
      Cmd    : TP.Byte_Array (0 .. 159) := [others => 0];
      Resp   : TP.Byte_Array (0 .. 159) := [others => 0];
      A_Hash : TP.Bytes_32 := [others => 0];
      Key_H  : Unsigned_32 := 0;
      CL, RL : Natural := 0;
      T_OK   : Boolean := False;
      P_OK   : Boolean := False;
   begin
      Key_Name   := [others => 0];
      Name_Len   := 0;
      Hierarchy  := 0;
      Ticket_Dig := [others => 0];
      OK         := False;

      TP.Build_Load_External_ECC_P256 (Qx, Qy, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, T_OK);
      if T_OK and then RL >= TP.Header_Bytes then
         TP.Parse_Load_External (Resp (0 .. RL - 1), Key_H, Key_Name, Name_Len, P_OK);
      end if;
      if not P_OK then
         return;
      end if;

      SHA256_32 (Approved, A_Hash);
      TP.Build_Verify_Signature_ECDSA_P256 (Key_H, A_Hash, Sig_R, Sig_S, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, T_OK);
      Flush_Handle (Key_H);
      if T_OK and then RL >= TP.Header_Bytes then
         TP.Parse_Verify_Signature_Ticket (Resp (0 .. RL - 1), Hierarchy, Ticket_Dig, OK);
      end if;
   end Verify_Authority_Approval;

   procedure Start_Satisfied_Boot_Policy_Session
     (Session_Type : Unsigned_8;
      Sess_H       : out Unsigned_32;
      OK           : out Boolean)
   is
      Nonce  : constant TP.Bytes_32 :=
        [for I in 0 .. 31 => Unsigned_8 (16#5A#) xor Unsigned_8 (I)];
      Cmd    : TP.Byte_Array (0 .. 255) := [others => 0];
      Resp   : TP.Byte_Array (0 .. 159) := [others => 0];
      CL, RL : Natural := 0;
      T_OK   : Boolean := False;
      P_OK   : Boolean := False;
   begin
      Sess_H := 0;
      OK     := False;
      TP.Build_Start_Auth_Session (Nonce, Session_Type, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, T_OK);
      if T_OK and then RL >= TP.Header_Bytes then
         TP.Parse_Start_Session_Handle (Resp (0 .. RL - 1), Sess_H, P_OK);
      end if;
      if not P_OK then
         Sess_H := 0;
         return;
      end if;
      TP.Build_Policy_PCR_Mask_SHA256 (Sess_H, TP.Boot_PCR_Mask, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, T_OK);
      if not (T_OK and then RL >= TP.Header_Bytes
              and then TP.Parse_Simple_Success (Resp (0 .. RL - 1)))
      then
         Flush_Handle (Sess_H);
         Sess_H := 0;
         return;
      end if;

      --  If signed PolicyAuthorize is active on a real Policy session, chain
      --  TPM2_PolicyAuthorize with a fresh TPM-verified ECDSA checkTicket so
      --  the TPM verifies live PCRs == Approved_Policy and replaces the session
      --  digest with the upgrade-invariant PolicyAuthorize(Authority_KeyName).
      if Session_Type = TP.TPM_SE_POLICY and then Boot_Policy.Active then
         declare
            K_Name   : TP.Byte_Array (0 .. 67) := [others => 0];
            K_NLen   : Natural := 0;
            Hier     : Unsigned_32 := 0;
            Tk_Dig   : TP.Bytes_32 := [others => 0];
            V_OK     : Boolean := False;
         begin
            Verify_Authority_Approval
              (Boot_Policy.Authority_Qx, Boot_Policy.Authority_Qy,
               Boot_Policy.Approved_Policy, Boot_Policy.Sig_R, Boot_Policy.Sig_S,
               K_Name, K_NLen, Hier, Tk_Dig, V_OK);
            if not V_OK or else K_NLen not in 1 .. 68 then
               Flush_Handle (Sess_H);
               Sess_H := 0;
               return;
            end if;
            TP.Build_Policy_Authorize_SHA256
              (Sess_H, Boot_Policy.Approved_Policy, K_Name (0 .. K_NLen - 1),
               Tk_Dig, Hier, Cmd, CL);
            Submit_TPM (Cmd, CL, Resp, RL, T_OK);
            if not (T_OK and then RL >= TP.Header_Bytes
                    and then TP.Parse_Simple_Success (Resp (0 .. RL - 1)))
            then
               Flush_Handle (Sess_H);
               Sess_H := 0;
               return;
            end if;
         end;
      end if;
      OK := True;
   end Start_Satisfied_Boot_Policy_Session;

   procedure Compute_Raw_PCR_Policy
     (Digest : out TP.Bytes_32;
      OK     : out Boolean)
   is
      Trial_H : Unsigned_32 := 0;
      S_OK    : Boolean := False;
      Cmd     : TP.Byte_Array (0 .. 31) := [others => 0];
      Resp    : TP.Byte_Array (0 .. 127) := [others => 0];
      CL, RL  : Natural := 0;
      T_OK    : Boolean := False;
   begin
      Digest := [others => 0];
      OK     := False;
      Start_Satisfied_Boot_Policy_Session (TP.TPM_SE_TRIAL, Trial_H, S_OK);
      if not S_OK then
         return;
      end if;
      TP.Build_Policy_Get_Digest (Trial_H, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, T_OK);
      Flush_Handle (Trial_H);
      if T_OK and then RL >= TP.Header_Bytes then
         TP.Parse_Policy_Get_Digest_SHA256 (Resp (0 .. RL - 1), Digest, OK);
      end if;
   end Compute_Raw_PCR_Policy;

   procedure Compute_Boot_PCR_Policy
     (Digest : out TP.Bytes_32;
      OK     : out Boolean)
   is
   begin
      Digest := [others => 0];
      OK     := False;
      if not Boot_Policy.Active then
         Compute_Raw_PCR_Policy (Digest, OK);
         return;
      end if;
      --  Compute upgrade-invariant PolicyAuthorize(Authority_KeyName) via Trial session.
      declare
         Nonce   : constant TP.Bytes_32 :=
           [for I in 0 .. 31 => Unsigned_8 (16#A5#) xor Unsigned_8 (I)];
         Zero32  : constant TP.Bytes_32 := [others => 0];
         Cmd     : TP.Byte_Array (0 .. 255) := [others => 0];
         Resp    : TP.Byte_Array (0 .. 159) := [others => 0];
         K_Name  : TP.Byte_Array (0 .. 67) := [others => 0];
         K_NLen  : Natural := 0;
         Key_H   : Unsigned_32 := 0;
         Trial_H : Unsigned_32 := 0;
         CL, RL  : Natural := 0;
         T_OK    : Boolean := False;
         P_OK    : Boolean := False;
      begin
         TP.Build_Load_External_ECC_P256
           (Boot_Policy.Authority_Qx, Boot_Policy.Authority_Qy, Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, T_OK);
         if T_OK and then RL >= TP.Header_Bytes then
            TP.Parse_Load_External (Resp (0 .. RL - 1), Key_H, K_Name, K_NLen, P_OK);
         end if;
         if not P_OK or else K_NLen not in 1 .. 68 then
            return;
         end if;
         Flush_Handle (Key_H);

         TP.Build_Start_Auth_Session (Nonce, TP.TPM_SE_TRIAL, Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, T_OK);
         P_OK := False;
         if T_OK and then RL >= TP.Header_Bytes then
            TP.Parse_Start_Session_Handle (Resp (0 .. RL - 1), Trial_H, P_OK);
         end if;
         if not P_OK then
            return;
         end if;

         TP.Build_Policy_Authorize_SHA256
           (Trial_H, Zero32, K_Name (0 .. K_NLen - 1), Zero32, TP.TPM_RH_OWNER, Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, T_OK);
         if not (T_OK and then RL >= TP.Header_Bytes
                 and then TP.Parse_Simple_Success (Resp (0 .. RL - 1)))
         then
            Flush_Handle (Trial_H);
            return;
         end if;

         TP.Build_Policy_Get_Digest (Trial_H, Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, T_OK);
         Flush_Handle (Trial_H);
         if T_OK and then RL >= TP.Header_Bytes then
            TP.Parse_Policy_Get_Digest_SHA256 (Resp (0 .. RL - 1), Digest, OK);
         end if;
      end;
   end Compute_Boot_PCR_Policy;

   procedure Handle_Get_Boot_Policy_Hash (From : Process_ID) is
      Dig    : TP.Bytes_32 := [others => 0];
      OK     : Boolean := False;
      Loan   : MO.Memory := MO.No_Memory;
      Addr   : System.Address := System.Null_Address;
      Mapped : Unsigned_64 := 0;
      Got_M  : Boolean := False;
   begin
      if Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      end if;
      CuBit.Memory_Loans.Map_Offered (From, 4_096, True, Loan, Addr, Mapped, Got_M);
      if not Got_M then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      Compute_Raw_PCR_Policy (Dig, OK);
      if OK then
         declare
            Out_B : array (0 .. 31) of Unsigned_8 with Import, Address => Addr;
         begin
            for I in 0 .. 31 loop Out_B (I) := Dig (I); end loop;
         end;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Answer (From, FTP.Reply_OK, 32, Len => 1);
      else
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1);
      end if;
   end Handle_Get_Boot_Policy_Hash;

   procedure Handle_Set_Boot_Policy (From : Process_ID; Request : Message) is
      Loan   : MO.Memory := MO.No_Memory;
      Addr   : System.Address := System.Null_Address;
      Mapped : Unsigned_64 := 0;
      Got_M  : Boolean := False;
      Qx, Qy, App, Sig_R, Sig_S : TP.Bytes_32 := [others => 0];
      K_Name : TP.Byte_Array (0 .. 67) := [others => 0];
      K_NLen : Natural := 0;
      Hier   : Unsigned_32 := 0;
      Tk_Dig : TP.Bytes_32 := [others => 0];
      V_OK   : Boolean := False;
   begin
      if not Is_Vault_Caller (Request) then
         Answer (From, FTP.Reply_Error, FTP.Err_Unauthorized, Len => 1); return;
      elsif Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      end if;
      CuBit.Memory_Loans.Map_Offered (From, 4_096, True, Loan, Addr, Mapped, Got_M);
      if not Got_M then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      declare
         Page : array (0 .. FTP.Boot_Policy_Bundle_Bytes - 1) of Unsigned_8
           with Import, Address => Addr;
      begin
         for I in 0 .. 31 loop
            Qx (I)    := Page (I);
            Qy (I)    := Page (32 + I);
            App (I)   := Page (64 + I);
            Sig_R (I) := Page (96 + I);
            Sig_S (I) := Page (128 + I);
         end loop;
         CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);

      --  Pin authority public key once installed: OS upgrades may rotate
      --  Approved_Policy + signature, NEVER swap the trusted authority key!
      if Boot_Policy.Active then
         declare
            use type TP.Byte_Array;
         begin
            if Qx /= Boot_Policy.Authority_Qx or else Qy /= Boot_Policy.Authority_Qy then
               Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
            end if;
         end;
      end if;

      Verify_Authority_Approval (Qx, Qy, App, Sig_R, Sig_S, K_Name, K_NLen, Hier, Tk_Dig, V_OK);
      if not V_OK then
         Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
      end if;

      Boot_Policy :=
        (Active          => True,
         Authority_Qx    => Qx,
         Authority_Qy    => Qy,
         Approved_Policy => App,
         Sig_R           => Sig_R,
         Sig_S           => Sig_S);
      Answer (From, FTP.Reply_OK, 1, Len => 1);
   end Handle_Set_Boot_Policy;

   procedure Handle_NV_Increment (From : Process_ID; Request : Message) is
      Slot     : constant Unsigned_64 := Request.words (0);
      NV_Idx   : Unsigned_32;
      Cmd      : TP.Byte_Array (0 .. 127) := [others => 0];
      Resp     : TP.Byte_Array (0 .. 127) := [others => 0];
      CL, RL   : Natural := 0;
      OK       : Boolean := False;
      Sess_H   : Unsigned_32 := 0;
      S_OK     : Boolean := False;
      Pol_Dig  : TP.Bytes_32 := [others => 0];
      Pol_OK   : Boolean := False;
      Hdr      : TP.Response_Header;
      Val      : Unsigned_64 := 0;
      V_OK     : Boolean := False;
   begin
      if not Is_Vault_Caller (Request) then
         Answer (From, FTP.Reply_Error, FTP.Err_Unauthorized, Len => 1); return;
      elsif Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      elsif Slot > FTP.Max_NV_Slot then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      NV_Idx := FTP.NV_Counter_Base_Index + Unsigned_32 (Slot);

      --  1. Authenticate NV_Increment with a live Boot_PCR_Mask policy session
      --     (PCRs 0, 2, 4, 7, 11). If the NV index already exists and PCRs
      --     changed (Evil-Maid boot), TPM returns TPM_RC_POLICY_FAIL and we
      --     fail closed immediately without attempting to redefine the index!
      Start_Satisfied_Boot_Policy_Session (TP.TPM_SE_POLICY, Sess_H, S_OK);
      if not S_OK then
         Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
      end if;
      TP.Build_NV_Increment
        (NV_Index => NV_Idx, Out_Buf => Cmd, Out_Len => CL,
         Auth_Handle => NV_Idx, Session_Handle => Sess_H);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      Flush_Handle (Sess_H);

      if not (OK and then RL >= TP.Header_Bytes and then TP.Parse_Simple_Success (Resp (0 .. RL - 1))) then
         Hdr := (if OK and then RL >= TP.Header_Bytes
                 then TP.Parse_Response_Header (Resp (0 .. RL - 1))
                 else (others => <>));
         --  Only define a new PCR-policy-bound NV counter if undefined (TPM_RC_HANDLE = 0x8B).
         if Hdr.Valid and then Hdr.Response_Code = 16#0000_009D# then
            Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
         end if;
         Compute_Boot_PCR_Policy (Pol_Dig, Pol_OK);
         if not Pol_OK then
            Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
         end if;
         TP.Build_NV_Define_Counter
           (NV_Index => NV_Idx, Out_Buf => Cmd, Out_Len => CL,
            Use_Policy => True, Policy_Digest => Pol_Dig);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
         Start_Satisfied_Boot_Policy_Session (TP.TPM_SE_POLICY, Sess_H, S_OK);
         if not S_OK then
            Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
         end if;
         TP.Build_NV_Increment
           (NV_Index => NV_Idx, Out_Buf => Cmd, Out_Len => CL,
            Auth_Handle => NV_Idx, Session_Handle => Sess_H);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
         Flush_Handle (Sess_H);
         if not (OK and then RL >= TP.Header_Bytes and then TP.Parse_Simple_Success (Resp (0 .. RL - 1))) then
            Hdr := (if OK and then RL >= TP.Header_Bytes
                    then TP.Parse_Response_Header (Resp (0 .. RL - 1))
                    else (others => <>));
            Answer (From, FTP.Reply_Error,
                    (if Hdr.Valid and then Hdr.Response_Code = 16#0000_009D#
                     then FTP.Err_Policy_Failed else FTP.Err_TPM_Failed), Len => 1);
            return;
         end if;
      end if;

      TP.Build_NV_Read_U64 (NV_Idx, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      if OK and then RL >= TP.Header_Bytes then
         TP.Parse_NV_Read_U64 (Resp (0 .. RL - 1), Val, V_OK);
      end if;
      if V_OK then
         Answer (From, FTP.Reply_OK, Val, Len => 1);
      else
         Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1);
      end if;
   end Handle_NV_Increment;

   procedure Handle_Extend_PCR (From : Process_ID; Request : Message) is
      PCR_Num : constant Unsigned_64 := Request.words (0);
      Loan    : MO.Memory := MO.No_Memory;
      Addr    : System.Address := System.Null_Address;
      Mapped  : Unsigned_64 := 0;
      Got_M   : Boolean := False;
      Dig     : TP.Bytes_32 := [others => 0];
      Cmd     : TP.Byte_Array (0 .. 127) := [others => 0];
      Resp    : TP.Byte_Array (0 .. 127) := [others => 0];
      CL, RL  : Natural := 0;
      OK      : Boolean := False;
   begin
      if not Is_Vault_Caller (Request) then
         Answer (From, FTP.Reply_Error, FTP.Err_Unauthorized, Len => 1); return;
      elsif Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      elsif PCR_Num > Unsigned_64 (TP.Max_PCR_Index) then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      CuBit.Memory_Loans.Map_Offered (From, 4_096, True, Loan, Addr, Mapped, Got_M);
      if not Got_M then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      declare
         Page : array (0 .. 31) of Unsigned_8 with Import, Address => Addr;
      begin
         for I in 0 .. 31 loop Dig (I) := Page (I); end loop;
         CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      TP.Build_PCR_Extend_SHA256 (TP.PCR_Index (PCR_Num), Dig, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      if OK and then RL >= TP.Header_Bytes and then TP.Parse_Simple_Success (Resp (0 .. RL - 1)) then
         Answer (From, FTP.Reply_OK, PCR_Num, Len => 1);
      else
         Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1);
      end if;
   end Handle_Extend_PCR;

   procedure Handle_Get_Random (From : Process_ID; Request : Message) is
      N      : constant Unsigned_64 := Request.words (0);
      Cmd    : TP.Byte_Array (0 .. 31);
      Resp   : TP.Byte_Array (0 .. 127);
      Rnd    : TP.Byte_Array (0 .. 47) := [others => 0];
      CL, RL : Natural;
      Rnd_L  : Natural := 0;
      OK     : Boolean;
      P_OK   : Boolean := False;
      Loan   : MO.Memory := MO.No_Memory;
      Addr   : System.Address := System.Null_Address;
      Mapped : Unsigned_64 := 0;
      Got_M  : Boolean := False;
   begin
      if Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      elsif N not in 1 .. 32 then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      CuBit.Memory_Loans.Map_Offered (From, 4_096, True, Loan, Addr, Mapped, Got_M);
      if not Got_M then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      TP.Build_Get_Random (Positive (N), Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      if OK and then RL >= TP.Header_Bytes then
         TP.Parse_Get_Random (Resp (0 .. RL - 1), Rnd, Rnd_L, P_OK);
      end if;
      if P_OK and then Rnd_L >= Natural (N) then
         declare
            Out_B : array (0 .. 31) of Unsigned_8 with Import, Address => Addr;
         begin
            for I in 0 .. Natural (N) - 1 loop
               Out_B (I) := Rnd (I);
            end loop;
         end;
         CuBit.Secure_Zero.Wipe_Span (Rnd'Address, Rnd'Length);
         CuBit.Secure_Zero.Wipe_Span (Resp'Address, Resp'Length);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Answer (From, FTP.Reply_OK, N, Len => 1);
      else
         CuBit.Secure_Zero.Wipe_Span (Rnd'Address, Rnd'Length);
         CuBit.Secure_Zero.Wipe_Span (Resp'Address, Resp'Length);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1);
      end if;
   end Handle_Get_Random;

   procedure Handle_Read_PCR11 (From : Process_ID) is
      Cmd    : TP.Byte_Array (0 .. 31);
      Resp   : TP.Byte_Array (0 .. 255);
      Dig    : TP.Bytes_32 := [others => 0];
      Upd    : Unsigned_32 := 0;
      CL, RL : Natural;
      OK     : Boolean;
      P_OK   : Boolean := False;
      Loan   : MO.Memory := MO.No_Memory;
      Addr   : System.Address := System.Null_Address;
      Mapped : Unsigned_64 := 0;
      Got_M  : Boolean := False;
   begin
      if Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      end if;
      CuBit.Memory_Loans.Map_Offered (From, 4_096, True, Loan, Addr, Mapped, Got_M);
      if not Got_M then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      TP.Build_PCR_Read (11, TP.TPM_ALG_SHA256, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, OK);
      if OK and then RL >= TP.Header_Bytes then
         TP.Parse_PCR_Read_SHA256 (Resp (0 .. RL - 1), Upd, Dig, P_OK);
      end if;
      if P_OK then
         declare
            Out_B : array (0 .. 31) of Unsigned_8 with Import, Address => Addr;
         begin
            for I in 0 .. 31 loop Out_B (I) := Dig (I); end loop;
         end;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Answer (From, FTP.Reply_OK, Unsigned_64 (Upd), 32, Len => 2);
      else
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1);
      end if;
   end Handle_Read_PCR11;

   --  SEC-029.6 Wave 3: Establish a salted ECDH AES-128-CFB parameter
   --  encryption session using the SRK's NIST P-256 public key so vault KEKs
   --  never cross the CRB/TIS/SPI bus in plaintext.
   procedure TPM_Get_Random_Bytes (Buf : out TP.Byte_Array; OK : out Boolean) is
      Cmd    : TP.Byte_Array (0 .. 31) := [others => 0];
      Resp   : TP.Byte_Array (0 .. 127) := [others => 0];
      Rnd    : TP.Byte_Array (0 .. 47) := [others => 0];
      CL, RL : Natural := 0;
      Rnd_L  : Natural := 0;
      Off    : Natural := 0;
      T_OK   : Boolean := False;
      P_OK   : Boolean := False;
   begin
      Buf := [others => 0];
      OK  := False;
      while Off < Buf'Length loop
         declare
            Want : constant Positive := Positive'Min (32, Buf'Length - Off);
         begin
            TP.Build_Get_Random (Want, Cmd, CL);
            Submit_TPM (Cmd, CL, Resp, RL, T_OK);
            P_OK := False;
            if T_OK and then RL >= TP.Header_Bytes then
               TP.Parse_Get_Random (Resp (0 .. RL - 1), Rnd, Rnd_L, P_OK);
            end if;
            if not P_OK or else Rnd_L < Want then
               CuBit.Secure_Zero.Wipe_Span (Rnd'Address, Rnd'Length);
               CuBit.Secure_Zero.Wipe_Span (Resp'Address, Resp'Length);
               CuBit.Secure_Zero.Wipe_Span (Buf'Address, Buf'Length);
               return;
            end if;
            for I in 0 .. Want - 1 loop
               Buf (Buf'First + Off + I) := Rnd (I);
            end loop;
            Off := Off + Want;
         end;
      end loop;
      CuBit.Secure_Zero.Wipe_Span (Rnd'Address, Rnd'Length);
      CuBit.Secure_Zero.Wipe_Span (Resp'Address, Resp'Length);
      OK := True;
   end TPM_Get_Random_Bytes;

   procedure Start_Salted_Param_Session
     (SRK_H      : Unsigned_32;
      SRK_X      : TP.Bytes_32;
      SRK_Y      : TP.Bytes_32;
      Param_H    : out Unsigned_32;
      Sess_Key   : out TP.Bytes_32;
      Nonce_TPM  : out TP.Bytes_32;
      OK         : out Boolean)
   is
      K_Raw   : TP.Bytes_32 := [others => 0];
      B_Raw   : TP.Byte_Array (0 .. 39) := [others => 0];
      NC      : TP.Bytes_32 := [others => 0];
      K_SN    : SPARKNaCl.Bytes_32 := [others => 0];
      B_SN    : SPARKNaCl.Byte_Seq (0 .. 39) := [others => 0];
      SRK_U   : SPARKNaCl.Byte_Seq (0 .. 64) := [others => 0];
      Qe_U    : SPARKNaCl.Byte_Seq (0 .. 64) := [others => 0];
      Z_U     : SPARKNaCl.Byte_Seq (0 .. 64) := [others => 0];
      SRK_Pt  : P256.P256_Jacobian;
      Qe_Pt   : P256.P256_Jacobian;
      Valid_U : SPARKNaCl.U32 := 0;
      Qe_X, Qe_Y, Z_X, Salt : TP.Bytes_32 := [others => 0];
      Cmd     : TP.Byte_Array (0 .. 159) := [others => 0];
      Resp    : TP.Byte_Array (0 .. 127) := [others => 0];
      CL, RL  : Natural := 0;
      R1, R2, R3, T_OK, P_OK : Boolean := False;
   begin
      Param_H   := 0;
      Sess_Key  := [others => 0];
      Nonce_TPM := [others => 0];
      OK        := False;

      --  Decode SRK P-256 public point (0x04 || SRK_X || SRK_Y)
      SRK_U (0) := 16#04#;
      for I in 0 .. 31 loop
         SRK_U (SPARKNaCl.N32 (1 + I))  := SPARKNaCl.Byte (SRK_X (I));
         SRK_U (SPARKNaCl.N32 (33 + I)) := SPARKNaCl.Byte (SRK_Y (I));
      end loop;
      P256.P256_Decode (SRK_Pt, SRK_U, Valid_U);
      if Valid_U = 0 then
         return;
      end if;

      --  Generate fresh ephemeral scalar k_e, blinding bytes, and Nonce_Caller from TPM RNG
      TPM_Get_Random_Bytes (K_Raw, R1);
      TPM_Get_Random_Bytes (B_Raw, R2);
      TPM_Get_Random_Bytes (NC, R3);
      if not (R1 and then R2 and then R3) then
         CuBit.Secure_Zero.Wipe_Span (K_Raw'Address, K_Raw'Length);
         CuBit.Secure_Zero.Wipe_Span (B_Raw'Address, B_Raw'Length);
         return;
      end if;
      --  Keep scalar strictly in 1 .. n-1 by clearing top byte to < 0xFF and setting LSB
      K_Raw (0)  := K_Raw (0) and 16#7F#;
      K_Raw (31) := K_Raw (31) or 16#01#;
      for I in 0 .. 31 loop K_SN (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (K_Raw (I)); end loop;
      for I in 0 .. 39 loop B_SN (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (B_Raw (I)); end loop;
      CuBit.Secure_Zero.Wipe_Span (K_Raw'Address, K_Raw'Length);
      CuBit.Secure_Zero.Wipe_Span (B_Raw'Address, B_Raw'Length);

      --  Blinded scalar multiplies: Q_e = k_e * G, Z = k_e * SRK_Pub; destroy k_e immediately!
      P256.P256_Mulgen_Blinded (Qe_Pt, K_SN, B_SN);
      P256.P256_To_Affine (Qe_Pt);
      P256.P256_Encode (Qe_U, Qe_Pt);

      P256.P256_Mul_Blinded (SRK_Pt, K_SN, B_SN);
      CuBit.Secure_Zero.Wipe_Span (K_SN'Address, K_SN'Length);
      CuBit.Secure_Zero.Wipe_Span (B_SN'Address, B_SN'Length);
      P256.P256_To_Affine (SRK_Pt);
      P256.P256_Encode (Z_U, SRK_Pt);

      for I in 0 .. 31 loop
         Qe_X (I) := Unsigned_8 (Qe_U (SPARKNaCl.N32 (1 + I)));
         Qe_Y (I) := Unsigned_8 (Qe_U (SPARKNaCl.N32 (33 + I)));
         Z_X (I)  := Unsigned_8 (Z_U (SPARKNaCl.N32 (1 + I)));
      end loop;
      CuBit.Secure_Zero.Wipe_Span (Z_U'Address, Z_U'Length);

      TSC.Derive_Salt (Z_X, Qe_X, SRK_X, Salt);
      CuBit.Secure_Zero.Wipe_Span (Z_X'Address, Z_X'Length);

      TP.Build_Start_Salted_AES_Session (SRK_H, NC, Qe_X, Qe_Y, Cmd, CL);
      Submit_TPM (Cmd, CL, Resp, RL, T_OK);
      if T_OK and then RL >= TP.Header_Bytes then
         TP.Parse_Start_Session_With_Nonce (Resp (0 .. RL - 1), Param_H, Nonce_TPM, P_OK);
      end if;
      if not P_OK then
         CuBit.Secure_Zero.Wipe_Span (Salt'Address, Salt'Length);
         return;
      end if;

      TSC.Derive_Session_Key (Salt, Nonce_TPM, NC, Sess_Key);
      CuBit.Secure_Zero.Wipe_Span (Salt'Address, Salt'Length);
      OK := True;
   end Start_Salted_Param_Session;

   procedure Handle_Seal_Secret (From : Process_ID; Request : Message) is
      Use_Custom_Pol : constant Boolean := (Request.words (0) = 2);
      Loan    : MO.Memory := MO.No_Memory;
      Addr    : System.Address := System.Null_Address;
      Mapped  : Unsigned_64 := 0;
      Got_M   : Boolean := False;
      Secret  : TP.Bytes_32 := [others => 0];
      Policy  : TP.Bytes_32 := [others => 0];
      Cmd     : TP.Byte_Array (0 .. 255) := [others => 0];
      Resp    : TP.Byte_Array (0 .. 1_535) := [others => 0];
      Priv    : TP.Byte_Array (0 .. TP.Max_Blob_Bytes - 1) := [others => 0];
      Pub     : TP.Byte_Array (0 .. TP.Max_Blob_Bytes - 1) := [others => 0];
      CL, RL  : Natural := 0;
      Priv_L  : Natural := 0;
      Pub_L   : Natural := 0;
      SRK_H   : Unsigned_32 := 0;
      OK      : Boolean := False;
      P_OK    : Boolean := False;
   begin
      if not Is_Vault_Caller (Request) then
         Answer (From, FTP.Reply_Error, FTP.Err_Unauthorized, Len => 1); return;
      elsif Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      end if;
      CuBit.Memory_Loans.Map_Offered (From, 4_096, True, Loan, Addr, Mapped, Got_M);
      if not Got_M then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      declare
         type Page_U8 is array (0 .. 4_095) of Unsigned_8;
         Page : Page_U8 with Import, Address => Addr;
      begin
         for I in 0 .. 31 loop Secret (I) := Page (I); end loop;
         if Use_Custom_Pol then
            for I in 0 .. 31 loop Policy (I) := Page (32 + I); end loop;
         end if;
         CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);
      end;

      --  SEC-029.6: Always bind sealed secrets to measured-boot PCR policy
      --  (PCRs 0, 2, 4, 7, 11) unless words(0)=2 explicitly supplied a policy!
      if not Use_Custom_Pol then
         Compute_Boot_PCR_Policy (Policy, P_OK);
         if not P_OK then
            CuBit.Secure_Zero.Wipe_Span (Secret'Address, Secret'Length);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
         end if;
      end if;

      --  1. CreatePrimary SRK under Owner hierarchy & extract its P-256 public point
      declare
         SRK_X, SRK_Y : TP.Bytes_32 := [others => 0];
         Param_H      : Unsigned_32 := 0;
         Sess_Key     : TP.Bytes_32 := [others => 0];
         Nonce_TPM    : TP.Bytes_32 := [others => 0];
         Nonce_Cmd    : TP.Bytes_32 := [others => 0];
         AES_Key      : TSC.Bytes_16 := [others => 0];
         IV           : TSC.Bytes_16 := [others => 0];
         Sens_Plain   : TP.Byte_Array (0 .. 35) := [others => 0];
         Sens_Enc     : TP.Byte_Array (0 .. 35) := [others => 0];
         S_OK, R_OK   : Boolean := False;
      begin
         TP.Build_Create_Primary_SRK (Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
         P_OK := False;
         if OK and then RL >= TP.Header_Bytes then
            TP.Parse_Create_Primary_SRK_Pub (Resp (0 .. RL - 1), SRK_H, SRK_X, SRK_Y, P_OK);
         end if;
         if not P_OK then
            CuBit.Secure_Zero.Wipe_Span (Secret'Address, Secret'Length);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1); return;
         end if;

         --  2. Establish salted ECDH AES-128-CFB parameter decryption session
         --     so the 32-byte vault KEK NEVER crosses the CRB/TIS/SPI bus in plaintext!
         Start_Salted_Param_Session (SRK_H, SRK_X, SRK_Y, Param_H, Sess_Key, Nonce_TPM, S_OK);
         TPM_Get_Random_Bytes (Nonce_Cmd, R_OK);
         if not (S_OK and then R_OK) then
            if Param_H /= 0 then Flush_Handle (Param_H); end if;
            Flush_Handle (SRK_H);
            CuBit.Secure_Zero.Wipe_Span (Secret'Address, Secret'Length);
            CuBit.Secure_Zero.Wipe_Span (Sess_Key'Address, Sess_Key'Length);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1); return;
         end if;

         --  Build plaintext 36B TPMS_SENSITIVE_CREATE: userAuth.size=0(2) || data.size=32(2) || secret(32)
         Sens_Plain (0) := 0; Sens_Plain (1) := 0;
         Sens_Plain (2) := 0; Sens_Plain (3) := 32;
         for I in 0 .. 31 loop Sens_Plain (4 + I) := Secret (I); end loop;
         CuBit.Secure_Zero.Wipe_Span (Secret'Address, Secret'Length);

         TSC.Derive_CFB_Key_IV (Sess_Key, Nonce_Cmd, Nonce_TPM, AES_Key, IV);
         TSC.AES128_CFB_Encrypt (AES_Key, IV, Sens_Plain, Sens_Enc);
         CuBit.Secure_Zero.Wipe_Span (Sens_Plain'Address, Sens_Plain'Length);
         CuBit.Secure_Zero.Wipe_Span (Sess_Key'Address, Sess_Key'Length);
         CuBit.Secure_Zero.Wipe_Span (AES_Key'Address, AES_Key'Length);
         CuBit.Secure_Zero.Wipe_Span (IV'Address, IV'Length);

         --  3. TPM2_Create PCR-policy-bound sealed object with encrypted inSensitive
         TP.Build_Create_Sealed_Encrypted (SRK_H, Sens_Enc, Policy, Param_H, Nonce_Cmd, Cmd, CL);
         CuBit.Secure_Zero.Wipe_Span (Sens_Enc'Address, Sens_Enc'Length);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
         CuBit.Secure_Zero.Wipe_Span (Cmd'Address, Cmd'Length);
         Flush_Handle (Param_H);
         Flush_Handle (SRK_H);
      end;

      P_OK := False;
      if OK and then RL >= TP.Header_Bytes then
         TP.Parse_Create_Blobs (Resp (0 .. RL - 1), Priv, Priv_L, Pub, Pub_L, P_OK);
      end if;
      CuBit.Secure_Zero.Wipe_Span (Resp'Address, Resp'Length);

      if not P_OK or else 4 + Priv_L + Pub_L > 4_096 then
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1); return;
      end if;

      declare
         type Page_U8 is array (0 .. 4_095) of Unsigned_8;
         Page : Page_U8 with Import, Address => Addr;
      begin
         Page (0) := Unsigned_8 (Unsigned_16 (Priv_L) and 16#FF#);
         Page (1) := Unsigned_8 (Shift_Right (Unsigned_16 (Priv_L), 8));
         Page (2) := Unsigned_8 (Unsigned_16 (Pub_L) and 16#FF#);
         Page (3) := Unsigned_8 (Shift_Right (Unsigned_16 (Pub_L), 8));
         for I in 0 .. Priv_L - 1 loop Page (4 + I) := Priv (I); end loop;
         for I in 0 .. Pub_L - 1 loop Page (4 + Priv_L + I) := Pub (I); end loop;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Answer (From, FTP.Reply_OK, Unsigned_64 (Priv_L), Unsigned_64 (Pub_L),
              Unsigned_64 (4 + Priv_L + Pub_L), Len => 3);
   end Handle_Seal_Secret;

   procedure Handle_Unseal_Secret (From : Process_ID; Request : Message) is
      Priv_L   : constant Unsigned_64 := Request.words (0);
      Pub_L    : constant Unsigned_64 := Request.words (1);
      Loan     : MO.Memory := MO.No_Memory;
      Addr     : System.Address := System.Null_Address;
      Mapped   : Unsigned_64 := 0;
      Got_M    : Boolean := False;
      Priv     : TP.Byte_Array (0 .. TP.Max_Blob_Bytes - 1) := [others => 0];
      Pub      : TP.Byte_Array (0 .. TP.Max_Blob_Bytes - 1) := [others => 0];
      Cmd      : TP.Byte_Array (0 .. 1_535) := [others => 0];
      Resp     : TP.Byte_Array (0 .. 511) := [others => 0];
      Secret   : TP.Bytes_32 := [others => 0];
      CL, RL   : Natural := 0;
      SRK_H    : Unsigned_32 := 0;
      Item_H   : Unsigned_32 := 0;
      Sess_H   : Unsigned_32 := TP.TPM_RS_PW;
      OK, P_OK : Boolean := False;
   begin
      if not Is_Vault_Caller (Request) then
         Answer (From, FTP.Reply_Error, FTP.Err_Unauthorized, Len => 1); return;
      elsif Active_Mode = Mode_None then
         Answer (From, FTP.Reply_Error, FTP.Err_No_TPM, Len => 1); return;
      elsif Priv_L not in 1 .. FTP.Max_Sealed_Blob_Bytes
        or else Pub_L not in 1 .. FTP.Max_Sealed_Blob_Bytes
        or else Priv_L + Pub_L > 4_096
      then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;

      CuBit.Memory_Loans.Map_Offered (From, 4_096, True, Loan, Addr, Mapped, Got_M);
      if not Got_M then
         Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1); return;
      end if;
      declare
         type Page_U8 is array (0 .. 4_095) of Unsigned_8;
         Page : Page_U8 with Import, Address => Addr;
      begin
         for I in 0 .. Natural (Priv_L) - 1 loop Priv (I) := Page (I); end loop;
         for I in 0 .. Natural (Pub_L) - 1 loop Pub (I) := Page (Natural (Priv_L) + I); end loop;
         CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);
      end;

      --  1. Re-derive SRK (extracting P-256 public key for salted AES-CFB session),
      --     Load sealed item, and open encrypted response session.
      declare
         SRK_X, SRK_Y   : TP.Bytes_32 := [others => 0];
         Param_H        : Unsigned_32 := 0;
         Sess_Key       : TP.Bytes_32 := [others => 0];
         Nonce_TPM_Init : TP.Bytes_32 := [others => 0];
         Nonce_Cmd      : TP.Bytes_32 := [others => 0];
         Nonce_TPM_Resp : TP.Bytes_32 := [others => 0];
         Enc_Secret     : TP.Bytes_32 := [others => 0];
         AES_Key        : TSC.Bytes_16 := [others => 0];
         IV             : TSC.Bytes_16 := [others => 0];
         S_OK, R_OK     : Boolean := False;
      begin
         TP.Build_Create_Primary_SRK (Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
         if OK and then RL >= TP.Header_Bytes then
            TP.Parse_Create_Primary_SRK_Pub (Resp (0 .. RL - 1), SRK_H, SRK_X, SRK_Y, P_OK);
         end if;
         if not P_OK then
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1); return;
         end if;

         TP.Build_Load (SRK_H, Priv (0 .. Natural (Priv_L) - 1), Pub (0 .. Natural (Pub_L) - 1), Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
         P_OK := False;
         if OK and then RL >= TP.Header_Bytes then
            TP.Parse_Load_Handle (Resp (0 .. RL - 1), Item_H, P_OK);
         end if;
         if not P_OK then
            Flush_Handle (SRK_H);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1); return;
         end if;

         Start_Salted_Param_Session (SRK_H, SRK_X, SRK_Y, Param_H, Sess_Key, Nonce_TPM_Init, S_OK);
         Flush_Handle (SRK_H);
         TPM_Get_Random_Bytes (Nonce_Cmd, R_OK);
         if not (S_OK and then R_OK) then
            if Param_H /= 0 then Flush_Handle (Param_H); end if;
            Flush_Handle (Item_H);
            CuBit.Secure_Zero.Wipe_Span (Sess_Key'Address, Sess_Key'Length);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, FTP.Err_TPM_Failed, Len => 1); return;
         end if;

         --  2. Satisfy live TPM_SE_POLICY session (Boot_PCR_Mask or signed PolicyAuthorize)
         Start_Satisfied_Boot_Policy_Session (TP.TPM_SE_POLICY, Sess_H, S_OK);
         if not S_OK then
            Flush_Handle (Param_H);
            Flush_Handle (Item_H);
            CuBit.Secure_Zero.Wipe_Span (Sess_Key'Address, Sess_Key'Length);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, FTP.Err_Policy_Failed, Len => 1); return;
         end if;

         --  3. TPM2_Unseal with TPMA_SESSION_ENCRYPT (response ciphertext over bus!)
         TP.Build_Unseal_Encrypted (Item_H, Sess_H, Param_H, Nonce_Cmd, Cmd, CL);
         Submit_TPM (Cmd, CL, Resp, RL, OK);
         Flush_Handle (Param_H);
         if Sess_H /= TP.TPM_RS_PW then
            Flush_Handle (Sess_H);
         end if;
         Flush_Handle (Item_H);

         P_OK := False;
         if OK and then RL >= TP.Header_Bytes then
            TP.Parse_Unseal_Encrypted_32 (Resp (0 .. RL - 1), Enc_Secret, Nonce_TPM_Resp, P_OK);
         end if;
         if P_OK then
            TSC.Derive_CFB_Key_IV (Sess_Key, Nonce_TPM_Resp, Nonce_Cmd, AES_Key, IV);
            TSC.AES128_CFB_Decrypt (AES_Key, IV, Enc_Secret, Secret);
            CuBit.Secure_Zero.Wipe_Span (Enc_Secret'Address, Enc_Secret'Length);
            CuBit.Secure_Zero.Wipe_Span (AES_Key'Address, AES_Key'Length);
            CuBit.Secure_Zero.Wipe_Span (IV'Address, IV'Length);
         end if;
         CuBit.Secure_Zero.Wipe_Span (Sess_Key'Address, Sess_Key'Length);
         CuBit.Secure_Zero.Wipe_Span (Nonce_TPM_Init'Address, Nonce_TPM_Init'Length);
      end;
      declare
         Fail_Code : Unsigned_64 := FTP.Err_TPM_Failed;
         Hdr       : TP.Response_Header;
      begin
         if not P_OK and then OK and then RL >= TP.Header_Bytes then
            Hdr := TP.Parse_Response_Header (Resp (0 .. RL - 1));
            if Hdr.Valid and then Hdr.Response_Code = 16#0000_009D# then
               Fail_Code := FTP.Err_Policy_Failed;
            end if;
         end if;
         CuBit.Secure_Zero.Wipe_Span (Resp'Address, Resp'Length);
         if not P_OK then
            CuBit.Secure_Zero.Wipe_Span (Secret'Address, Secret'Length);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Answer (From, FTP.Reply_Error, Fail_Code, Len => 1); return;
         end if;
      end;

      declare
         Out_B : array (0 .. 31) of Unsigned_8 with Import, Address => Addr;
      begin
         for I in 0 .. 31 loop Out_B (I) := Secret (I); end loop;
      end;
      CuBit.Secure_Zero.Wipe_Span (Secret'Address, Secret'Length);
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Answer (From, FTP.Reply_OK, 32, Len => 1);
   end Handle_Unseal_Secret;

   procedure Probe_TPM
     (Present   : out Boolean;
      IRQ       : out H.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      Probe_Hardware;
      --  tpm.drv always stays registered on role 63 so callers get typed
      --  Op_Status (present=0) even on machines without a hardware TPM.
      Present := True;
      IRQ := H.No_Interrupt;
      IRQ_Count := 1;
      CuBit.Log.Info ("tpm.drv: registered service role 63");
   end Probe_TPM;

   procedure Handle_TPM_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      case Request.tag.label is
         when FTP.Op_Status =>
            declare
               Flags : constant Unsigned_64 :=
                 (if Active_Mode /= Mode_None
                  then FTP.Flag_Present or FTP.Flag_PCR_Policy_Bound or FTP.Flag_Session_Encrypted
                  else 0)
                 or (if Active_Mode = Mode_CRB then FTP.Flag_CRB else 0)
                 or (if Active_Mode = Mode_TIS then FTP.Flag_TIS else 0)
                 or (if NV_Ready then FTP.Flag_NV_Ready else 0)
                 or (if Boot_Policy.Active then FTP.Flag_Policy_Authorize else 0);
            begin
               Answer (From, FTP.Reply_OK, Flags, Unsigned_64 (Manufacturer), Unsigned_64 (Firmware_Ver), 0);
            end;
         when FTP.Op_Get_Random =>
            Handle_Get_Random (From, Request);
         when FTP.Op_Read_PCR11 =>
            Handle_Read_PCR11 (From);
         when FTP.Op_Seal_Secret =>
            Handle_Seal_Secret (From, Request);
         when FTP.Op_Unseal_Secret =>
            Handle_Unseal_Secret (From, Request);
         when FTP.Op_NV_Read_Counter =>
            Handle_NV_Read (From, Request);
         when FTP.Op_NV_Increment_Counter =>
            Handle_NV_Increment (From, Request);
         when FTP.Op_Extend_PCR =>
            Handle_Extend_PCR (From, Request);
         when FTP.Op_Set_Boot_Policy =>
            Handle_Set_Boot_Policy (From, Request);
         when FTP.Op_Get_Boot_Policy_Hash =>
            Handle_Get_Boot_Policy_Hash (From);
         when others =>
            Answer (From, FTP.Reply_Error, FTP.Err_Bad_Request, Len => 1);
      end case;
   end Handle_TPM_Request;

   package TPM_Driver is new CuBit.Foundation.Driver
     (Service_Role        => CuBit.Foundation.Role_ID (FTP.Service_Role),
      Max_Carried_Handles => 4,
      Probe_And_Init      => Probe_TPM,
      Handle_Request      => Handle_TPM_Request,
      Quiesce             => CuBit.Foundation.Stateless_Exit);
begin
   TPM_Driver.Run (Registration => Startup.Registration);
end Main;
