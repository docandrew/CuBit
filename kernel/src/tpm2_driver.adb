------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Native runtime TPM 2.0 CRB & TIS/FIFO MMIO driver (BOOT-001.10).
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with acpi;
with BuddyAllocator;
with Firmware_Tables.TPM2;
with Mem_mgr;
with Spinlocks;
with TextIO; use TextIO;
with Virtmem;
with SPARKNaCl;
with SPARKNaCl.Hashing.SHA384;
with SPARKTLSCrypto.Hashing.SHA256;

package body TPM2_Driver with SPARK_Mode => Off is

   package FT renames Firmware_Tables.TPM2;
   package TP renames TPM2_Protocol;
   use type FT.Interface_Kind;

   Poll_Limit : constant := 4_000_000;

   Lock_Name : aliased constant String := "TPM2_Driver";
   Lock      : Spinlocks.Spinlock;
   Lock_Init : Boolean := False;

   Present       : Boolean           := False;
   Active_Kind   : FT.Interface_Kind := FT.CRB;
   MMIO_Phys     : Unsigned_64       := 0;
   MMIO_Virt     : System.Address    := System.Null_Address;
   CRB_Ctrl_Off  : Storage_Offset    := 16#40#;
   Ext_Count     : Unsigned_32       := 0;
   Cached_Upd    : Unsigned_32       := 0;
   Cached_PCR11  : TP.Bytes_32       := [others => 0];

   function Is_Present return Boolean is (Present);
   function Hot_Swap_Extensions return Unsigned_32 is (Ext_Count);
   function Last_PCR11_Updates return Unsigned_32 is (Cached_Upd);

   function Last_PCR11_Word (Index : Natural) return Unsigned_64 is
      W : Unsigned_64 := 0;
   begin
      if not Present or else Index > 3 then
         return 0;
      end if;
      for I in 0 .. 7 loop
         W := W or Shift_Left (Unsigned_64 (Cached_PCR11 (Index * 8 + I)), I * 8);
      end loop;
      return W;
   end Last_PCR11_Word;

   procedure Verify_Live_PCR11_Policy
     (Expected_PCR11 : TP.Bytes_32;
      Policy_OK      : out Boolean)
   is
      Cmd      : TP.Byte_Array (0 .. 191);
      Resp     : TP.Byte_Array (0 .. 127);
      Cmd_Len  : Natural;
      Resp_Len : Natural;
      Xfer_OK  : Boolean;
      Sess_H   : Unsigned_32 := 0;
      Sess_OK  : Boolean := False;
      Nonce    : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#30# + I)];
      Key_Name : constant TP.Byte_Array (0 .. 33) := [0 => 16#00#, 1 => 16#0B#, others => 16#CB#];
   begin
      Policy_OK := False;
      if not Present then
         return;
      end if;

      TP.Build_Start_Policy_Session (Nonce, Cmd, Cmd_Len);
      Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
      if not Xfer_OK or else Resp_Len < TP.Header_Bytes then
         return;
      end if;
      TP.Parse_Start_Session_Handle (Resp (0 .. Resp_Len - 1), Sess_H, Sess_OK);
      if not Sess_OK then
         return;
      end if;

      --  Hardware TPM2_PolicyPCR (enforces live PCR 11 == Expected_PCR11)
      TP.Build_Policy_PCR_SHA256 (Sess_H, CuBit_PCR_Index, Expected_PCR11, Cmd, Cmd_Len);
      Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
      if Xfer_OK and then Resp_Len >= TP.Header_Bytes
        and then TP.Parse_Simple_Success (Resp (0 .. Resp_Len - 1))
      then
         --  Hardware TPM2_PolicyAuthorize binding session to authority key
         TP.Build_Policy_Authorize_SHA256
           (Policy_Session  => Sess_H,
            Approved_Policy => Expected_PCR11,
            Key_Sign_Name   => Key_Name,
            Ticket_Digest   => Expected_PCR11,
            Hierarchy       => TP.TPM_RH_NULL,
            Out_Buf         => Cmd,
            Out_Len         => Cmd_Len);
         Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
         if Xfer_OK and then Resp_Len >= TP.Header_Bytes
           and then TP.Parse_Simple_Success (Resp (0 .. Resp_Len - 1))
         then
            Policy_OK := True;
         end if;
      end if;

      --  Always flush the transient policy session handle
      TP.Build_Flush_Context (Sess_H, Cmd, Cmd_Len);
      Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
   end Verify_Live_PCR11_Policy;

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

   procedure Print_Hex_Digest_Prefix (D : TP.Bytes_32) is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
      Out_S : String (1 .. 16);
   begin
      for I in 0 .. 7 loop
         Out_S (I * 2 + 1) := Hex (Natural (Shift_Right (D (I), 4)) + 1);
         Out_S (I * 2 + 2) := Hex (Natural (D (I) and 16#0F#) + 1);
      end loop;
      print (Out_S);
   end Print_Hex_Digest_Prefix;

   procedure Submit_CRB
     (Cmd      : TP.Byte_Array;
      Cmd_Len  : Natural;
      Resp     : out TP.Byte_Array;
      Resp_Len : out Natural;
      OK       : out Boolean)
   is
      LOC_STATE : constant Storage_Offset := 16#00#;
      LOC_CTRL  : constant Storage_Offset := 16#08#;
      CTRL_REQ  : constant Storage_Offset := CRB_Ctrl_Off + 16#00#;
      CTRL_STS  : constant Storage_Offset := CRB_Ctrl_Off + 16#04#;
      CTRL_CAN  : constant Storage_Offset := CRB_Ctrl_Off + 16#08#;
      CTRL_STRT : constant Storage_Offset := CRB_Ctrl_Off + 16#0C#;
      CMD_SIZE  : constant Storage_Offset := CRB_Ctrl_Off + 16#18#;
      CMD_LADDR : constant Storage_Offset := CRB_Ctrl_Off + 16#1C#;
      CMD_HADDR : constant Storage_Offset := CRB_Ctrl_Off + 16#20#;
      RSP_SIZE  : constant Storage_Offset := CRB_Ctrl_Off + 16#24#;
      RSP_ADDR  : constant Storage_Offset := CRB_Ctrl_Off + 16#28#;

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

      --  1. Request Locality 0
      Write_32 (LOC_CTRL, 1);
      for I in 1 .. Poll_Limit loop
         if (Read_32 (LOC_STATE) and 16#82#) = 16#82# then
            Ready := True;
            exit;
         end if;
      end loop;
      if not Ready then
         return;
      end if;

      --  2. Transition CRB to Command Ready state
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
      if Max_Cmd = 0 or else Max_Cmd > 3968 then
         Max_Cmd := 3968;
      end if;
      if Max_Rsp = 0 or else Max_Rsp > 3968 then
         Max_Rsp := 3968;
      end if;
      if Unsigned_32 (Cmd_Len) > Max_Cmd then
         Write_32 (LOC_CTRL, 2);
         return;
      end if;

      Cmd_Phys := Unsigned_64 (Read_32 (CMD_LADDR))
        or Shift_Left (Unsigned_64 (Read_32 (CMD_HADDR)), 32);
      Rsp_Phys := Read_64 (RSP_ADDR);

      if Cmd_Phys >= MMIO_Phys
        and then Cmd_Phys - MMIO_Phys + Unsigned_64 (Cmd_Len) <= FT.MMIO_Window_Bytes
      then
         Cmd_Off := Storage_Offset (Cmd_Phys - MMIO_Phys);
      end if;
      if Rsp_Phys >= MMIO_Phys
        and then Rsp_Phys - MMIO_Phys + 10 <= FT.MMIO_Window_Bytes
      then
         Rsp_Off := Storage_Offset (Rsp_Phys - MMIO_Phys);
      end if;

      --  3. Write command bytes into CRB data buffer
      for I in 0 .. Cmd_Len - 1 loop
         Write_8 (Cmd_Off + Storage_Offset (I), Cmd (Cmd'First + I));
      end loop;

      --  4. Clear cancel & ring CRB_CTRL_START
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
        and then Unsigned_64 (Rsp_Off) + Unsigned_64 (Got_Len) <= FT.MMIO_Window_Bytes
      then
         for I in 10 .. Natural (Got_Len) - 1 loop
            Resp (Resp'First + I) := Read_8 (Rsp_Off + Storage_Offset (I));
         end loop;
         Resp_Len := Natural (Got_Len);
         OK       := True;
      end if;

      --  6. Return to idle & relinquish locality 0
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
      TPM_ACCESS : constant Storage_Offset := 16#00#;
      TPM_STS    : constant Storage_Offset := 16#18#;
      TPM_FIFO   : constant Storage_Offset := 16#24#;

      STS_DATA_AVAIL : constant Unsigned_32 := 16#10#;
      STS_GO         : constant Unsigned_32 := 16#20#;
      STS_CMD_READY  : constant Unsigned_32 := 16#40#;
      STS_VALID      : constant Unsigned_32 := 16#80#;

      Ready   : Boolean := False;
      Idx     : Natural := 0;
      Burst   : Natural;
      Got_Len : Unsigned_32;
   begin
      Resp     := [others => 0];
      Resp_Len := 0;
      OK       := False;

      --  1. Request locality 0
      Write_8 (TPM_ACCESS, 16#02#);
      for I in 1 .. Poll_Limit loop
         if (Read_8 (TPM_ACCESS) and 16#A0#) = 16#A0# then
            Ready := True;
            exit;
         end if;
      end loop;
      if not Ready then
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

      --  3. Write command bytes to FIFO respecting burstCount
      while Idx < Cmd_Len loop
         Burst := 0;
         for P in 1 .. Poll_Limit loop
            Burst := Natural (Shift_Right (Read_32 (TPM_STS), 8) and 16#FFFF#);
            exit when Burst > 0;
         end loop;
         if Burst = 0 then
            Write_32 (TPM_STS, STS_CMD_READY);
            Write_8 (TPM_ACCESS, 16#20#);
            return;
         end if;
         while Burst > 0 and then Idx < Cmd_Len loop
            Write_8 (TPM_FIFO, Cmd (Cmd'First + Idx));
            Idx   := Idx + 1;
            Burst := Burst - 1;
         end loop;
      end loop;

      --  4. Trigger execution (tpmGo)
      Write_32 (TPM_STS, STS_GO);

      --  5. Wait for stsValid | dataAvail
      Ready := False;
      for I in 1 .. Poll_Limit loop
         if (Read_32 (TPM_STS) and (STS_VALID or STS_DATA_AVAIL)) = (STS_VALID or STS_DATA_AVAIL) then
            Ready := True;
            exit;
         end if;
      end loop;
      if not Ready then
         Write_32 (TPM_STS, STS_CMD_READY);
         Write_8 (TPM_ACCESS, 16#20#);
         return;
      end if;

      --  6. Read 10-byte response header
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

      Write_32 (TPM_STS, STS_CMD_READY);
      Write_8 (TPM_ACCESS, 16#20#);
   end Submit_TIS;

   procedure Submit_Command
     (Cmd      : TP.Byte_Array;
      Cmd_Len  : Natural;
      Resp     : out TP.Byte_Array;
      Resp_Len : out Natural;
      OK       : out Boolean)
   is
   begin
      Resp     := [others => 0];
      Resp_Len := 0;
      OK       := False;
      if not Present or else Cmd_Len < TP.Header_Bytes
        or else Cmd_Len > Cmd'Length or else Resp'Length < TP.Header_Bytes
      then
         return;
      end if;

      Spinlocks.enterCriticalSection (Lock);
      if Active_Kind = FT.TIS_FIFO then
         Submit_TIS (Cmd, Cmd_Len, Resp, Resp_Len, OK);
      else
         Submit_CRB (Cmd, Cmd_Len, Resp, Resp_Len, OK);
      end if;
      Spinlocks.exitCriticalSection (Lock);
   end Submit_Command;

   procedure Read_PCR_SHA256
     (PCR            : TP.PCR_Index;
      Update_Counter : out Unsigned_32;
      Digest         : out TP.Bytes_32;
      OK             : out Boolean)
   is
      Cmd      : TP.Byte_Array (0 .. 31);
      Resp     : TP.Byte_Array (0 .. 255);
      Cmd_Len  : Natural;
      Resp_Len : Natural;
      Xfer_OK  : Boolean;
   begin
      Update_Counter := 0;
      Digest         := [others => 0];
      OK             := False;
      TP.Build_PCR_Read (PCR, TP.TPM_ALG_SHA256, Cmd, Cmd_Len);
      Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
      if not Xfer_OK or else Resp_Len < TP.Header_Bytes then
         return;
      end if;
      TP.Parse_PCR_Read_SHA256 (Resp (0 .. Resp_Len - 1), Update_Counter, Digest, OK);
   end Read_PCR_SHA256;

   procedure Extend_PCR_Dual
     (PCR     : TP.PCR_Index;
      Dig_256 : TP.Bytes_32;
      Dig_384 : TP.Bytes_48;
      OK      : out Boolean)
   is
      Cmd      : TP.Byte_Array (0 .. 127);
      Resp     : TP.Byte_Array (0 .. 127);
      Cmd_Len  : Natural;
      Resp_Len : Natural;
      Xfer_OK  : Boolean;
   begin
      OK := False;
      --  Prefer dual SHA-256 + SHA-384 bank extension; fall back to SHA-256-only
      --  if the TPM does not activate a SHA-384 PCR bank.
      TP.Build_PCR_Extend_Dual (PCR, Dig_256, Dig_384, Cmd, Cmd_Len);
      Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
      if Xfer_OK and then Resp_Len >= TP.Header_Bytes
        and then TP.Parse_Simple_Success (Resp (0 .. Resp_Len - 1))
      then
         OK := True;
         return;
      end if;

      TP.Build_PCR_Extend_SHA256 (PCR, Dig_256, Cmd, Cmd_Len);
      Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
      if Xfer_OK and then Resp_Len >= TP.Header_Bytes
        and then TP.Parse_Simple_Success (Resp (0 .. Resp_Len - 1))
      then
         OK := True;
      end if;
   end Extend_PCR_Dual;

   procedure Extend_Hot_Swap_Kernel
     (Package_ID : String;
      Version    : String;
      SVN        : Unsigned_32;
      ELF_SHA384 : Kernel_Signature_ABI.SHA384_Digest;
      OK         : out Boolean)
   is
      Domain  : constant String := "cubit-kernel-hotswap-v1";
      Msg     : SPARKNaCl.Byte_Seq (0 .. 255) := [others => 0];
      Pos     : Natural := 0;
      D256_S  : SPARKTLSCrypto.Hashing.SHA256.Digest;
      D384_S  : SPARKNaCl.Hashing.SHA384.Digest;
      Dig_256 : TP.Bytes_32;
      Dig_384 : TP.Bytes_48;
      Counter : Unsigned_32;
      New_PCR : TP.Bytes_32;
      Read_OK : Boolean;

      procedure Append_Str (S : String) is
      begin
         for C of S loop
            exit when Pos >= 200;
            Msg (SPARKNaCl.N32 (Pos)) := Unsigned_8 (Character'Pos (C));
            Pos := Pos + 1;
         end loop;
         if Pos < 200 then
            Msg (SPARKNaCl.N32 (Pos)) := 0;
            Pos := Pos + 1;
         end if;
      end Append_Str;
   begin
      OK := False;
      if not Present then
         return;
      end if;

      Append_Str (Domain);
      Append_Str (Package_ID);
      Append_Str (Version);
      --  4-byte LE SVN
      for I in 0 .. 3 loop
         Msg (SPARKNaCl.N32 (Pos + I)) := Unsigned_8 (Shift_Right (SVN, I * 8) and 16#FF#);
      end loop;
      Pos := Pos + 4;
      --  48-byte SHA-384 of the verified candidate kernel ELF
      for I in 0 .. 47 loop
         Msg (SPARKNaCl.N32 (Pos + I)) := ELF_SHA384 (I);
      end loop;
      Pos := Pos + 48;

      declare
         Slice : constant SPARKNaCl.Byte_Seq := Msg (0 .. SPARKNaCl.N32 (Pos - 1));
      begin
         SPARKTLSCrypto.Hashing.SHA256.Hash (D256_S, Slice);
         SPARKNaCl.Hashing.SHA384.Hash (D384_S, Slice);
      end;

      for I in 0 .. 31 loop
         Dig_256 (I) := D256_S (SPARKNaCl.N32 (I));
      end loop;
      for I in 0 .. 47 loop
         Dig_384 (I) := D384_S (SPARKNaCl.N32 (I));
      end loop;

      Extend_PCR_Dual (CuBit_PCR_Index, Dig_256, Dig_384, OK);
      if OK then
         Ext_Count := Ext_Count + 1;
         Read_PCR_SHA256 (CuBit_PCR_Index, Counter, New_PCR, Read_OK);
         if Read_OK then
            Cached_Upd   := Counter;
            Cached_PCR11 := New_PCR;
         end if;
         print ("HOT-SWAP: TPM2 PCR 11 extended (updates=");
         printd (Counter);
         if Read_OK then
            print (", sha256=");
            Print_Hex_Digest_Prefix (New_PCR);
            print ("...");
         end if;
         println (")");
      else
         println ("HOT-SWAP: WARNING TPM2 PCR 11 extension failed");
      end if;
   end Extend_Hot_Swap_Kernel;

   procedure Setup (Is_Hot_Swap : Boolean := False) is
      function mapIOFrame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
      Cmd      : TP.Byte_Array (0 .. 31);
      Resp     : TP.Byte_Array (0 .. 255);
      Cmd_Len  : Natural;
      Resp_Len : Natural;
      Xfer_OK  : Boolean;
      Prop     : Unsigned_32;
      Mfg      : Unsigned_32;
      Cap_OK   : Boolean;
      Counter  : Unsigned_32;
      PCR11    : TP.Bytes_32;
      PCR_OK   : Boolean;
   begin
      if not Lock_Init then
         Spinlocks.Initialize (Lock, Lock_Name'Access);
         Lock_Init := True;
      end if;

      Present := False;
      if not acpi.tpm2Desc.Valid then
         return;
      end if;

      Active_Kind := acpi.tpm2Desc.Kind;
      MMIO_Phys   := acpi.tpm2Desc.MMIO_Base;
      if Active_Kind /= FT.TIS_FIFO
        and then acpi.tpm2Desc.Control_Area_Address >= MMIO_Phys
        and then acpi.tpm2Desc.Control_Area_Address - MMIO_Phys <= 16#F00#
      then
         CRB_Ctrl_Off := Storage_Offset (acpi.tpm2Desc.Control_Area_Address - MMIO_Phys);
      else
         CRB_Ctrl_Off := 16#40#;
      end if;

      --  Map the 20 KiB (5-page) TPM2 locality window as PG_IO
      for P in Unsigned_64 range 0 .. 4 loop
         if not mapIOFrame (Virtmem.PhysAddress (MMIO_Phys + P * 4096)) then
            println ("TPM2: failed to map MMIO register window");
            return;
         end if;
      end loop;
      MMIO_Virt := Virtmem.P2Va (Virtmem.PhysAddress (MMIO_Phys));

      --  Sanity-check DID/VID on TIS or INTF_ID on CRB before sending commands
      if Active_Kind = FT.TIS_FIFO then
         declare
            Did_Vid : constant Unsigned_32 := Read_32 (16#F00#);
         begin
            if Did_Vid = 0 or else Did_Vid = 16#FFFF_FFFF# then
               println ("TPM2: TIS DID_VID absent");
               return;
            end if;
         end;
      else
         declare
            Intf_ID : constant Unsigned_32 := Read_32 (16#30#);
         begin
            if Intf_ID = 16#FFFF_FFFF# then
               println ("TPM2: CRB INTF_ID absent");
               return;
            end if;
         end;
      end if;

      Present := True;

      --  Probe TPM2_GetCapability (PT_MANUFACTURER) and initial PCR 11 digest
      TP.Build_Get_Capability (TP.TPM_PT_MANUFACTURER, Cmd, Cmd_Len);
      Submit_Command (Cmd, Cmd_Len, Resp, Resp_Len, Xfer_OK);
      Cap_OK := False;
      Mfg    := 0;
      if Xfer_OK and then Resp_Len >= TP.Header_Bytes then
         TP.Parse_Get_Capability_Property (Resp (0 .. Resp_Len - 1), Prop, Mfg, Cap_OK);
      end if;
      if not Cap_OK then
         Present := False;
         println ("TPM2: device did not answer TPM2_GetCapability");
         return;
      end if;

      Read_PCR_SHA256 (CuBit_PCR_Index, Counter, PCR11, PCR_OK);
      if PCR_OK then
         Cached_Upd   := Counter;
         Cached_PCR11 := PCR11;
      end if;
      if not Is_Hot_Swap then
         print ("TPM2: online (");
         print (if Active_Kind = FT.TIS_FIFO then "TIS/FIFO" else "CRB");
         print (" at ");
         print (MMIO_Phys);
         print (", mfg=");
         print (Mfg);
         if PCR_OK then
            print (", PCR11 updates=");
            printd (Counter);
            print (" sha256=");
            Print_Hex_Digest_Prefix (PCR11);
            print ("...");
         end if;
         println (")");
         if PCR_OK then
            declare
               Good_Policy : Boolean := False;
               Bad_PCR     : TP.Bytes_32 := PCR11;
               Bad_Policy  : Boolean := True;
            begin
               Verify_Live_PCR11_Policy (PCR11, Good_Policy);
               Bad_PCR (0) := Bad_PCR (0) xor 16#01#;
               Verify_Live_PCR11_Policy (Bad_PCR, Bad_Policy);
               if Good_Policy and then not Bad_Policy then
                  println ("TPM2: PolicyPCR + PolicyAuthorize hardware self-check PASS (tampered PCR refused)");
               end if;
            end;
         end if;
      end if;
   end Setup;

end TPM2_Driver;
