------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  IPC wire protocol for Ring-3 tpm.drv (SEC-029.4, Service_Role = 63).
--
--  @description
--  Provides capability-gated TPM 2.0 sealing/unsealing, hardware RNG, PCR 11
--  inspection, and hardware NV monotonic anti-rollback counters to secrets.svc.
--  Mutating and secret-bearing operations require the kernel-badged
--  TPM_Vault_Tag minted exclusively by procmgr for signed com.cubit.secrets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.TPM_Protocol with Pure, SPARK_Mode => On is

   Service_Role  : constant Unsigned_64 := 63;
   TPM_Vault_Tag : constant Unsigned_64 := 16#5450_4D56#; --  "TPMV"

   --  Opcodes served by tpm.drv
   Op_Status               : constant Unsigned_32 := 16#5E01#;
   Op_Get_Random           : constant Unsigned_32 := 16#5E02#;
   Op_Read_PCR11           : constant Unsigned_32 := 16#5E03#;
   Op_Seal_Secret          : constant Unsigned_32 := 16#5E04#;
   Op_Unseal_Secret        : constant Unsigned_32 := 16#5E05#;
   Op_NV_Read_Counter      : constant Unsigned_32 := 16#5E06#;
   Op_NV_Increment_Counter : constant Unsigned_32 := 16#5E07#;
   Op_Extend_PCR           : constant Unsigned_32 := 16#5E08#;
   Op_Set_Boot_Policy      : constant Unsigned_32 := 16#5E09#;
   Op_Get_Boot_Policy_Hash : constant Unsigned_32 := 16#5E0A#;
   --  devmgr -> procmgr narrowed Device_Memory grant for [0xFED40000, +0x5000).
   Op_Devmgr_Get_TPM_MMIO  : constant Unsigned_32 := 16#5E0F#;

   TPM_MMIO_Base  : constant Unsigned_64 := 16#FED4_0000#;
   TPM_MMIO_Bytes : constant Unsigned_64 := 16#5000#;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   --  Op_Status flags in Reply_OK words (0)
   Flag_Present           : constant Unsigned_64 := 16#01#;
   Flag_CRB               : constant Unsigned_64 := 16#02#;
   Flag_TIS               : constant Unsigned_64 := 16#04#;
   Flag_NV_Ready          : constant Unsigned_64 := 16#08#;
   Flag_PCR_Policy_Bound  : constant Unsigned_64 := 16#10#;
   Flag_Policy_Authorize  : constant Unsigned_64 := 16#20#;
   Flag_Session_Encrypted : constant Unsigned_64 := 16#40#;

   --  Error codes in Reply_Error words (0)
   Err_Unauthorized  : constant Unsigned_64 := 1;
   Err_No_TPM        : constant Unsigned_64 := 2;
   Err_Bad_Request   : constant Unsigned_64 := 3;
   Err_TPM_Failed    : constant Unsigned_64 := 4;
   Err_Policy_Failed : constant Unsigned_64 := 5;

   --  TPM 2.0 NV monotonic anti-rollback counter base index (Owner hierarchy)
   NV_Counter_Base_Index : constant Unsigned_32 := 16#0140_0001#;
   Max_NV_Slot           : constant Unsigned_64 := 15;

   --  Maximum sealed blob size per TPM2B_PRIVATE / TPM2B_PUBLIC
   Max_Sealed_Blob_Bytes  : constant := 512;
   --  Signed PolicyAuthorize boot bundle: Qx(32)||Qy(32)||Approved(32)||R(32)||S(32)
   Boot_Policy_Bundle_Bytes : constant := 160;

end CuBit.TPM_Protocol;
