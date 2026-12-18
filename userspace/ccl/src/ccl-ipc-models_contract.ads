------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Models Service Contract (models.svc, Role 61)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pre-baked pure-CCL self-describing endpoint contract for models.svc
--  (role 61, com.cubit.models). Every multi-field input and structured output
--  uses a strongly-typed CCL record or enum (Value_Spec.Object) verified by
--  content-addressed FIPS 140-3 SHA-256 Schema_Keys — zero delimited strings.
------------------------------------------------------------------------------
pragma Ada_2022;

package CCL.IPC.Models_Contract with
   SPARK_Mode => On
is
   MODELS_SERVICE_ROLE : constant Unsigned_64 := 61;
   MODELS_ROLE_BADGE   : constant Unsigned_64 := 16#4D4F_4445_4C53_0001#;

   MODELS_TYPES : constant String :=
     "(type Spam_Verdict (enum Probably_Spam Probably_Not_Spam)) " &
     "(type Urgency_Level (enum Urgent Normal Low_Priority)) " &
     "(type Model_Locality (enum Local_Shielded Local_Standard Remote_LAN Remote_Cloud)) " &
     "(type Binding_Mode (enum Direct_Native LLM_Adapted)) " &
     "(type Admission (enum Admitted Deny_Inactive Deny_Invalid_Domain " &
     "  Deny_Schema_Mismatch Deny_Shielded_Local Deny_No_Network " &
     "  Deny_No_LAN Deny_Locality_Ceiling Deny_Ram_Exceeded " &
     "  Deny_Cost_Exceeded Deny_Open_Text_Blocked)) " &
     "(type Email_Address (record (local String) (domain String))) " &
     "(type Email_Sample (record (subject String) (sender Email_Address) (body String))) " &
     "(type Spam_Result (record (verdict Spam_Verdict) (confidence Integer) " &
     "  (mode Binding_Mode) (provider String) (adapter String) " &
     "  (rows_scored Integer) (vocab_size Integer) (elapsed_ms Integer) " &
     "  (domain_slot Integer) (zeroized Boolean))) " &
     "(type Urgency_Result (record (urgency Urgency_Level) (confidence Integer) " &
     "  (mode Binding_Mode) (provider String) (adapter String) " &
     "  (rows_scored Integer) (vocab_size Integer) (elapsed_ms Integer) " &
     "  (domain_slot Integer) (zeroized Boolean))) " &
     "(type Slot_Binding (record (slot String) (provider String))) " &
     "(type Bind_Result (record (bound Boolean) (persisted Boolean) " &
     "  (slot String) (provider String) (mode Binding_Mode) (detail String))) " &
     "(type Generate_Request (record (locality Model_Locality) (prompt String))) " &
     "(type Policy_Probe_Request (record (shielded Boolean) (network_allowed Boolean) " &
     "  (for_agent_tool Boolean) (target_locality Model_Locality) (open_text Boolean)))";

   MODELS_DESCRIPTOR : constant String :=
     MODELS_TYPES & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.models"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256)) " &
     "    (Op ""list"" Value_Spec.Unit (Value_Spec.Text 512)) " &
     "    (Op ""bind"" (Value_Spec.Object ""Slot_Binding"") (Value_Spec.Object ""Bind_Result"")) " &
     "    (Op ""classify-email"" (Value_Spec.Object ""Email_Sample"") (Value_Spec.Object ""Spam_Result"")) " &
     "    (Op ""policy-probe"" (Value_Spec.Object ""Policy_Probe_Request"") (Value_Spec.Object ""Admission"")) " &
     "    (Op ""load-gguf"" (Value_Spec.Text 128) (Value_Spec.Text 256)) " &
     "    (Op ""generate"" (Value_Spec.Object ""Generate_Request"") (Value_Spec.Text 512)) " &
     "    (Op ""summarize"" (Value_Spec.Text 512) (Value_Spec.Text 512)) " &
     "    (Op ""catalog"" Value_Spec.Unit (Value_Spec.Text 512)) " &
     "    (Op ""adapters"" Value_Spec.Unit (Value_Spec.Text 512)) " &
     "    (Op ""classify-urgency"" (Value_Spec.Object ""Email_Sample"") (Value_Spec.Object ""Urgency_Result""))])";

end CCL.IPC.Models_Contract;
