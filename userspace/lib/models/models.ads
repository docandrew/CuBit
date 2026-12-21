-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Root types for CuBit's typed model functions, immutable weight artifacts,
--  locality-gated broker (models.svc), and pure-Ada inference engine.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Models with
   SPARK_Mode => On,
   Pure
is
   subtype Byte is Unsigned_8;
   --  Strong 64-bit byte offset/size type (up to 256 TiB) so GGUF weight
   --  buffers > 2 GiB (Qwen3-4B/8B, Inkling 2 Mini, 70B+) never overflow
   --  32-bit Natural indexing, while keeping Byte_Offset + Byte_Offset
   --  overflow-free in 64-bit signed arithmetic for SPARK proofs.
   type Byte_Offset is range 0 .. 2 ** 48 - 1;
   subtype Positive_Byte_Offset is Byte_Offset range 1 .. Byte_Offset'Last;
   type Byte_Array is array (Byte_Offset range <>) of Byte;

   --  FIPS 140-3 SHA-256 digest of an immutable, data-only weight artifact.
   type Digest_256 is array (0 .. 31) of Byte;
   Zero_Digest : constant Digest_256 := [others => 0];

   --  Content-addressed CCL type schema key (matches CCL.Objects.Schema_Key).
   type Schema_Key is array (0 .. 3) of Unsigned_64;
   Zero_Schema_Key : constant Schema_Key := [others => 0];

   --  Trust Domain identifier (0 = System, >0 = user/agent/shielded domains).
   type Domain_Id is new Unsigned_32;
   No_Domain : constant Domain_Id := 0;

   --  Registered provider / model-implementation identifier.
   Max_Providers : constant := 32;
   type Provider_Index is range 0 .. Max_Providers;
   subtype Valid_Provider_Index is Provider_Index range 1 .. Max_Providers;
   No_Provider : constant Provider_Index := 0;

   --  Cost and memory ceilings (matches CCL.Interfaces.Llm / Agent budgets).
   type Nano_Usd is new Unsigned_64;
   Unlimited_Cost : constant Nano_Usd := Nano_Usd'Last;

   type MiB_Count is new Unsigned_32;

   --  Canonical example typed domain:
   --    (subject: String, from: Email_Address, body: String)
   --      -> (verdict: Spam_Verdict, confidence_pct: 0..100)
   --
   --  Email_Address is pre-parsed into validated local/domain components
   --  before the model ever sees it (prevents parser-differential spoofing).
   Max_Local_Len   : constant := 64;
   Max_Domain_Len  : constant := 128;
   Max_Subject_Len : constant := 160;
   Max_Body_Len    : constant := 1024;

   subtype Local_Length   is Natural range 0 .. Max_Local_Len;
   subtype Domain_Length  is Natural range 0 .. Max_Domain_Len;
   subtype Subject_Length is Natural range 0 .. Max_Subject_Len;
   subtype Body_Length    is Natural range 0 .. Max_Body_Len;

   type Email_Address is record
      Local      : String (1 .. Max_Local_Len)  := [others => ' '];
      Local_Len  : Local_Length                 := 0;
      Domain     : String (1 .. Max_Domain_Len) := [others => ' '];
      Domain_Len : Domain_Length                := 0;
   end record;

   function Email_Valid (Addr : Email_Address) return Boolean is
     (Addr.Local_Len > 0 and then Addr.Domain_Len >= 3);

   type Email_Sample is record
      Subject     : String (1 .. Max_Subject_Len) := [others => ' '];
      Subject_Len : Subject_Length                := 0;
      Sender      : Email_Address                 := (others => <>);
      Body_Text   : String (1 .. Max_Body_Len)    := [others => ' '];
      Body_Len    : Body_Length                   := 0;
   end record;

   --  Closed 1-bit output channel: even an adversarial prompt injection in
   --  Email_Sample.Body_Text can transmit at most 1 bit across this boundary.
   type Spam_Verdict is (Probably_Spam, Probably_Not_Spam);

   subtype Confidence_Pct is Natural range 0 .. 100;

   type Classification_Status is
     (Status_Ok,
      Status_Policy_Denied,
      Status_Invalid_Input,
      Status_Invalid_Output,
      Status_Budget_Exceeded,
      Status_Unavailable);

   type Spam_Result is record
      Status         : Classification_Status := Status_Unavailable;
      Verdict        : Spam_Verdict          := Probably_Not_Spam;
      Confidence     : Confidence_Pct        := 0;
      Cost_Spent     : Nano_Usd              := 0;
      Used_Provider  : Provider_Index        := No_Provider;
      Worker_Zeroed  : Boolean               := False;
   end record;

   --  Well-known schema keys for the prototype email classification signature
   --  and general agent streaming signature (computed from canonical CCL
   --  descriptions in real CCL.IPC.Descriptors integration).
   Email_Sample_Key : constant Schema_Key :=
     [16#4355_4249_5445_4D41#, 16#494C_5341_4D50_4C45#,
      16#0000_0000_0000_0001#, 16#A11C_E501_2026_0001#];

   Spam_Verdict_Key : constant Schema_Key :=
     [16#4355_4249_5453_5041#, 16#4D56_4552_4449_4354#,
      16#0000_0000_0000_0001#, 16#B22D_F602_2026_0001#];

   Agent_Prompt_Key : constant Schema_Key :=
     [16#4355_4249_5441_4745#, 16#4E54_5052_4F4D_5054#,
      16#0000_0000_0000_0001#, 16#C33E_0703_2026_0001#];

   Agent_Stream_Key : constant Schema_Key :=
     [16#4355_4249_5441_4745#, 16#4E54_5354_5245_414D#,
      16#0000_0000_0000_0001#, 16#D44F_1804_2026_0001#];

end Models;
