------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Native runtime TPM 2.0 CRB & TIS/FIFO kernel driver + post-hot-swap
--  PCR 11 extension (BOOT-001.10).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Kernel_Signature_ABI;
with TPM2_Protocol;

package TPM2_Driver with SPARK_Mode => Off is

   CuBit_PCR_Index : constant TPM2_Protocol.PCR_Index := 11;

   --  Discover and map ACPI TPM2 (CRB or TIS/FIFO), probe TPM2_GetCapability
   --  and read initial PCR 11 SHA-256 value. Safe to call both on cold boot
   --  and after live kernel hot-swap (maps MMIO without resetting TPM state).
   procedure Setup (Is_Hot_Swap : Boolean := False);

   function Is_Present return Boolean;
   function Hot_Swap_Extensions return Unsigned_32;
   function Last_PCR11_Updates return Unsigned_32;
   function Last_PCR11_Word (Index : Natural) return Unsigned_64;

   --  Execute a real TPM2 StartAuthSession -> PolicyPCR(11, Expected) ->
   --  PolicyAuthorize -> FlushContext check against live hardware PCR 11.
   procedure Verify_Live_PCR11_Policy
     (Expected_PCR11 : TPM2_Protocol.Bytes_32;
      Policy_OK      : out Boolean);

   --  Execute a raw TPM 2.0 command/response exchange under kernel lock.
   procedure Submit_Command
     (Cmd      : TPM2_Protocol.Byte_Array;
      Cmd_Len  : Natural;
      Resp     : out TPM2_Protocol.Byte_Array;
      Resp_Len : out Natural;
      OK       : out Boolean);

   procedure Read_PCR_SHA256
     (PCR            : TPM2_Protocol.PCR_Index;
      Update_Counter : out Unsigned_32;
      Digest         : out TPM2_Protocol.Bytes_32;
      OK             : out Boolean);

   procedure Extend_PCR_Dual
     (PCR     : TPM2_Protocol.PCR_Index;
      Dig_256 : TPM2_Protocol.Bytes_32;
      Dig_384 : TPM2_Protocol.Bytes_48;
      OK      : out Boolean);

   --  Extend PCR 11 inside Complete_Live_Takeover with domain-separated
   --  SHA-256 and SHA-384 measurements of the newly executing kernel so remote
   --  attestation and PolicyAuthorize PCR-11 state never drift across swaps.
   procedure Extend_Hot_Swap_Kernel
     (Package_ID : String;
      Version    : String;
      SVN        : Unsigned_32;
      ELF_SHA384 : Kernel_Signature_ABI.SHA384_Digest;
      OK         : out Boolean);

end TPM2_Driver;
