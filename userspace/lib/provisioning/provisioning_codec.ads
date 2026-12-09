------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  SPARK-proved CCL wire codec for BOOT-001.4 Converger provisioning messages:
--    - (node-hello v1 ...)    Node hardware identity + live Disk_Inventory
--    - (machine-claim v1 ...) Signed controller provisioning directive
--    - Human-verifiable Homelab SAS pairing code formatting
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Disk_Policy;
with Node_Enrollment;

package Provisioning_Codec with SPARK_Mode, Pure is

   Max_Message_Bytes : constant := 8192;

   type Codec_Status is
     (Codec_Valid,
      Codec_Empty,
      Codec_Bad_Header,
      Codec_Syntax_Error,
      Codec_Unknown_Key,
      Codec_Bad_Value,
      Codec_Too_Many_Disks,
      Codec_Buffer_Too_Small);

   type Node_Hello is record
      Identity  : Node_Enrollment.Node_Identity := (others => <>);
      Inventory : Disk_Policy.Disk_Inventory    := (others => <>);
   end record;

   procedure Parse_Node_Hello
     (Source : String;
      Hello  : out Node_Hello;
      Status : out Codec_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Message_Bytes,
        Post => (if Status = Codec_Valid then
                   Node_Enrollment.Is_Hex_64 (Hello.Identity.Hardware_ID)
                   and then Hello.Identity.Hardware_ID /= Node_Enrollment.Zero_Hex_64);

   procedure Format_Machine_Claim
     (Claim  : Node_Enrollment.Machine_Claim;
      Buffer : out String;
      Length : out Natural;
      OK     : out Boolean)
   with Pre  => Buffer'First = 1 and then Buffer'Length <= Max_Message_Bytes,
        Post => Length <= Buffer'Length;

   procedure Parse_Machine_Claim
     (Source : String;
      Claim  : out Node_Enrollment.Machine_Claim;
      Status : out Codec_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Message_Bytes,
        Post => (if Status = Codec_Valid then
                   not Claim.Signature_Verified
                   and then Node_Enrollment.Is_Hex_64 (Claim.Hardware_ID)
                   and then Claim.Hardware_ID /= Node_Enrollment.Zero_Hex_64
                   and then Claim.Target_Generation >= 1
                   and then Claim.Storehouse_URL.Length > 0);

   --  Format a 32-byte digest into a crisp 9-character SAS code ("XXXX-XXXX")
   --  for zero-infra homelab pairing confirmation.
   subtype SAS_Code is String (1 .. 9);

   type Digest_32 is array (0 .. 31) of Unsigned_8;

   function Format_SAS (D : Digest_32) return SAS_Code;

   function Bus_Image (B : Disk_Policy.Disk_Bus) return String;
   function State_Image (S : Disk_Policy.Disk_State) return String;
   function Codec_Status_Image (S : Codec_Status) return String;

end Provisioning_Codec;
