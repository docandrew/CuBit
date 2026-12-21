------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Models Service Contract (models.svc, Role 62)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Multi-role least-privilege pure-CCL contracts for models.svc (Role 62):
--    - Role 0 (MODELS_ROLE_BADGE):    com.cubit-os.models (Control Plane ONLY)
--    - Role 1 (SPAM_ROLE_BADGE):      com.cubit-os.model.email-spam-classifier
--    - Role 2 (URGENCY_ROLE_BADGE):   com.cubit-os.model.email-urgency
--    - Role 3 (SUMMARIZE_ROLE_BADGE): com.cubit-os.model.text-summarizer
--    - Role 4 (GENERATE_ROLE_BADGE):  com.cubit-os.model.generate
--
--  Every operation uses strongly-typed nominal CCL records, enums, or Lists
--  validated by FIPS 140-3 SHA-256 Schema_Keys. Scoped task roles are minted
--  as real kernel-badged send capabilities via MODELS_OPEN_INTERFACE_LABEL.
------------------------------------------------------------------------------
pragma Ada_2022;

package CCL.IPC.Models_Contract with
   SPARK_Mode => On
is
   MODELS_SERVICE_ROLE : constant Unsigned_64 := 62;

   --  IPC message label to mint a kernel-badged send capability for one
   --  scoped model interface (Role 1..4). Only callers holding MODELS_ROLE_BADGE
   --  may invoke this; words(0) carries IFACE_* below.
   MODELS_OPEN_INTERFACE_LABEL : constant Unsigned_32 := 16#4D4F_0002#;

   --  Streaming token delivery IPC labels on scoped SUMMARIZE_ROLE_BADGE
   --  (Role 3) and GENERATE_ROLE_BADGE (Role 4) endpoints. Existing CCL.IPC
   --  DESCRIBE operation counts remain unchanged for backwards compatibility.
   MODELS_STREAM_START_LABEL  : constant Unsigned_32 := 16#4D4F_0010#;
   MODELS_STREAM_PULL_LABEL   : constant Unsigned_32 := 16#4D4F_0011#;
   MODELS_STREAM_CANCEL_LABEL : constant Unsigned_32 := 16#4D4F_0012#;

   MODELS_STREAM_REPLY_OK    : constant Unsigned_32 := 16#4D4F_1000#;
   MODELS_STREAM_REPLY_CHUNK : constant Unsigned_32 := 16#4D4F_1001#;
   MODELS_STREAM_REPLY_DONE  : constant Unsigned_32 := 16#4D4F_1002#;
   MODELS_STREAM_REPLY_ERR   : constant Unsigned_32 := 16#4D4F_1003#;

   MODELS_STREAM_VERSION   : constant Unsigned_32 := 1;
   Stream_Window_Pages     : constant Unsigned_64 := 2;
   Stream_Window_Bytes     : constant Natural := 8192;
   Stream_Max_Prompt_Bytes : constant Natural := 2048;
   Stream_Max_Chunk_Bytes  : constant Natural := 4096;

   Stream_Flag_Zeroized : constant Unsigned_64 := 16#01#;
   Stream_Flag_Cloud    : constant Unsigned_64 := 16#02#;

   --  Explicitly represented wire stop reasons returned in words(0) of
   --  MODELS_STREAM_REPLY_DONE / MODELS_STREAM_REPLY_ERR.
   type Stream_Stop_Reason is
     (Stop_Running,
      Stop_Completed,
      Stop_Max_Tokens,
      Stop_Cancelled,
      Stop_Domain_Frozen,
      Stop_Domain_Revoked,
      Stop_Denied,
      Stop_Error);
   for Stream_Stop_Reason use
     (Stop_Running        => 0,
      Stop_Completed      => 1,
      Stop_Max_Tokens     => 2,
      Stop_Cancelled      => 3,
      Stop_Domain_Frozen  => 4,
      Stop_Domain_Revoked => 5,
      Stop_Denied         => 6,
      Stop_Error          => 7);

   function Stop_Reason_From_Code (Code : Unsigned_64) return Stream_Stop_Reason is
     (case Code is
         when 0      => Stop_Running,
         when 1      => Stop_Completed,
         when 2      => Stop_Max_Tokens,
         when 3      => Stop_Cancelled,
         when 4      => Stop_Domain_Frozen,
         when 5      => Stop_Domain_Revoked,
         when 6      => Stop_Denied,
         when others => Stop_Error);

   function Stop_Reason_Name (R : Stream_Stop_Reason) return String is
     (case R is
         when Stop_Running        => "running",
         when Stop_Completed      => "completed",
         when Stop_Max_Tokens     => "max_tokens",
         when Stop_Cancelled      => "cancelled",
         when Stop_Domain_Frozen  => "domain_frozen",
         when Stop_Domain_Revoked => "domain_revoked",
         when Stop_Denied         => "denied",
         when Stop_Error          => "error");

   --  Strongly-typed start request laid out at offset 0 of the caller's
   --  loaned 8 KiB writable Memory_Loans window on MODELS_STREAM_START_LABEL.
   --  Locality_Code mirrors Models.Policy.Locality'Pos (0=Local_Shielded,
   --  1=Local_Standard, 2=Remote_LAN, 3=Remote_Cloud).
   type Stream_Start_Header is record
      Version       : Unsigned_32 := MODELS_STREAM_VERSION;
      Locality_Code : Unsigned_32 := 1;
      Max_Tokens    : Unsigned_32 := 64;
      Prompt_Len    : Unsigned_32 := 0;
      Prompt        : String (1 .. Stream_Max_Prompt_Bytes) := [others => ' '];
   end record;

   IFACE_EMAIL_SPAM      : constant Unsigned_64 := 1;
   IFACE_EMAIL_URGENCY   : constant Unsigned_64 := 2;
   IFACE_TEXT_SUMMARIZER : constant Unsigned_64 := 3;
   IFACE_GENERATE        : constant Unsigned_64 := 4;

   --  Canonical per-role capability badges inside models.svc's CCL.IPC.Server.
   MODELS_ROLE_BADGE    : constant Unsigned_64 := 16#4D4F_4445_4C53_0001#;
   SPAM_ROLE_BADGE      : constant Unsigned_64 := 16#4D4F_4445_4C53_0101#;
   URGENCY_ROLE_BADGE   : constant Unsigned_64 := 16#4D4F_4445_4C53_0102#;
   SUMMARIZE_ROLE_BADGE : constant Unsigned_64 := 16#4D4F_4445_4C53_0103#;
   GENERATE_ROLE_BADGE  : constant Unsigned_64 := 16#4D4F_4445_4C53_0104#;

   --  Shared base enums used across control-plane and scoped model roles.
   SHARED_BASE_TYPES : constant String :=
     "(type Model_Locality (enum Local_Shielded Local_Standard Remote_LAN Remote_Cloud)) " &
     "(type Binding_Mode (enum Direct_Native LLM_Adapted))";

   SHARED_EMAIL_TYPES : constant String :=
     "(type Email_Address (record (local String) (domain String))) " &
     "(type Email_Sample (record (subject String) (sender Email_Address) (body String)))";

   SHARED_TEXT_RESULT_TYPE : constant String :=
     "(type Text_Result (record (ok Boolean) (mode Binding_Mode) (adapter String) " &
     "  (tokens Integer) (elapsed_ms Integer) (zeroized Boolean) " &
     "  (text String) (detail String)))";

   --  Control-plane types (Role 0: com.cubit-os.models)
   CONTROL_TYPES : constant String :=
     SHARED_BASE_TYPES & " " &
     "(type Admission (enum Admitted Deny_Inactive Deny_Invalid_Domain " &
     "  Deny_Schema_Mismatch Deny_Shielded_Local Deny_No_Network " &
     "  Deny_No_LAN Deny_Locality_Ceiling Deny_Ram_Exceeded " &
     "  Deny_Cost_Exceeded Deny_Open_Text_Blocked)) " &
     "(type Slot_Binding (record (slot String) (provider String))) " &
     "(type Bind_Result (record (bound Boolean) (persisted Boolean) " &
     "  (slot String) (provider String) (mode Binding_Mode) (detail String))) " &
     "(type Active_Binding (record (iface String) (provider String) " &
     "  (mode Binding_Mode) (locality Model_Locality) (persisted Boolean))) " &
     "(type Open_Result (record (opened Boolean) (alias String) " &
     "  (iface String) (detail String))) " &
     "(type Policy_Probe_Request (record (shielded Boolean) (network_allowed Boolean) " &
     "  (for_agent_tool Boolean) (target_locality Model_Locality) (open_text Boolean))) " &
     "(type Fetch_Status (record (free_disk_mib Integer) (stage String) " &
     "  (model String) (pct Integer) (done_mib Integer) (detail String))) " &
     "(type Model_Status (record (ready Boolean) (verified_ggufs Integer) " &
     "  (spam_provider String) (spam_mode Binding_Mode) (summ_provider String) " &
     "  (ext_loaded Boolean) (ext_model String) (pool_hits Integer) " &
     "  (pool_misses Integer) (zeroizes Integer) (denials Integer) " &
     "  (gpu_ready Boolean) (gpu_backend String) (gpu_device String) " &
     "  (gpu_shield_exclusive Boolean) (fetch Fetch_Status))) " &
     "(type Model_Info (record (name String) (mode Binding_Mode) " &
     "  (locality Model_Locality) (quant String) (ram_mib Integer) (read_only Boolean))) " &
     "(type Catalog_Entry (record (id String) (display_name String) " &
     "  (publisher String) (release_date String) (license String) " &
     "  (tasks String) (primary_task String) (summary String) " &
     "  (mode Binding_Mode) (locality Model_Locality) (quant String) " &
     "  (size_mib Integer) (ram_mib Integer) (pin String) (downloaded Boolean))) " &
     "(type Adapter_Info (record (iface String) (model_hint String) " &
     "  (constrained_enum Boolean) (variants Integer) (closed_narrow Boolean))) " &
     "(type Load_Result (record (loaded Boolean) (name String) (bytes Integer) " &
     "  (arch String) (layers Integer) (dim Integer) (vocab Integer) " &
     "  (sha256 String) (pin_verified Boolean) (read_only Boolean) " &
     "  (threads Integer) (elapsed_ms Integer) (detail String)))";

   --  All types combined (used by Models_IPC_Codec inside models.svc).
   ALL_TYPES : constant String :=
     CONTROL_TYPES & " " &
     "(type Spam_Verdict (enum Probably_Spam Probably_Not_Spam)) " &
     "(type Urgency_Level (enum Urgent Normal Low_Priority)) " &
     SHARED_EMAIL_TYPES & " " &
     "(type Spam_Result (record (verdict Spam_Verdict) (confidence Integer) " &
     "  (mode Binding_Mode) (provider String) (adapter String) " &
     "  (rows_scored Integer) (vocab_size Integer) (elapsed_ms Integer) " &
     "  (domain_slot Integer) (zeroized Boolean))) " &
     "(type Urgency_Result (record (urgency Urgency_Level) (confidence Integer) " &
     "  (mode Binding_Mode) (provider String) (adapter String) " &
     "  (rows_scored Integer) (vocab_size Integer) (elapsed_ms Integer) " &
     "  (domain_slot Integer) (zeroized Boolean))) " &
     "(type Generate_Request (record (locality Model_Locality) (prompt String))) " &
     SHARED_TEXT_RESULT_TYPE;

   --  Role 0: Control Plane ONLY (com.cubit-os.models)
   MODELS_DESCRIPTOR : constant String :=
     CONTROL_TYPES & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.models"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Object ""Model_Status"")) " &
     "    (Op ""list"" Value_Spec.Unit (Value_Spec.Object ""List<Model_Info>"")) " &
     "    (Op ""catalog"" Value_Spec.Unit (Value_Spec.Object ""List<Catalog_Entry>"")) " &
     "    (Op ""adapters"" Value_Spec.Unit (Value_Spec.Object ""List<Adapter_Info>"")) " &
     "    (Op ""bindings"" Value_Spec.Unit (Value_Spec.Object ""List<Active_Binding>"")) " &
     "    (Op ""bind"" (Value_Spec.Object ""Slot_Binding"") (Value_Spec.Object ""Bind_Result"")) " &
     "    (Op ""load-gguf"" (Value_Spec.Text 128) (Value_Spec.Object ""Load_Result"")) " &
     "    (Op ""policy-probe"" (Value_Spec.Object ""Policy_Probe_Request"") (Value_Spec.Object ""Admission"")) " &
     "    (Op ""open"" (Value_Spec.Text 96) (Value_Spec.Object ""Open_Result""))])";

   --  Role 1: Scoped Email Spam Classifier (least-privilege; zero control ops!)
   SPAM_DESCRIPTOR : constant String :=
     SHARED_BASE_TYPES & " " &
     "(type Spam_Verdict (enum Probably_Spam Probably_Not_Spam)) " &
     SHARED_EMAIL_TYPES & " " &
     "(type Spam_Result (record (verdict Spam_Verdict) (confidence Integer) " &
     "  (mode Binding_Mode) (provider String) (adapter String) " &
     "  (rows_scored Integer) (vocab_size Integer) (elapsed_ms Integer) " &
     "  (domain_slot Integer) (zeroized Boolean))) " &
     "(Endpoint " &
     "  name => ""com.cubit-os.model.email-spam-classifier"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""classify"" (Value_Spec.Object ""Email_Sample"") (Value_Spec.Object ""Spam_Result""))])";

   --  Role 2: Scoped 3-Way Email Urgency Classifier
   URGENCY_DESCRIPTOR : constant String :=
     SHARED_BASE_TYPES & " " &
     "(type Urgency_Level (enum Urgent Normal Low_Priority)) " &
     SHARED_EMAIL_TYPES & " " &
     "(type Urgency_Result (record (urgency Urgency_Level) (confidence Integer) " &
     "  (mode Binding_Mode) (provider String) (adapter String) " &
     "  (rows_scored Integer) (vocab_size Integer) (elapsed_ms Integer) " &
     "  (domain_slot Integer) (zeroized Boolean))) " &
     "(Endpoint " &
     "  name => ""com.cubit-os.model.email-urgency"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""classify"" (Value_Spec.Object ""Email_Sample"") (Value_Spec.Object ""Urgency_Result""))])";

   --  Role 3: Scoped Text Summarizer
   SUMMARIZE_DESCRIPTOR : constant String :=
     SHARED_BASE_TYPES & " " &
     SHARED_TEXT_RESULT_TYPE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.model.text-summarizer"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""summarize"" (Value_Spec.Text 512) (Value_Spec.Object ""Text_Result""))])";

   --  Role 4: Scoped General Generation
   GENERATE_DESCRIPTOR : constant String :=
     SHARED_BASE_TYPES & " " &
     "(type Generate_Request (record (locality Model_Locality) (prompt String))) " &
     SHARED_TEXT_RESULT_TYPE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.model.generate"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""generate"" (Value_Spec.Object ""Generate_Request"") (Value_Spec.Object ""Text_Result""))])";

   --  Resolve an interface name (short alias or canonical COMP-001 FQN) to its
   --  IFACE_* id (0 if unknown).
   function Resolve_Interface_Id (Name : String) return Unsigned_64 is
     (if Name = "email-spam-classifier"
        or else Name = "mail.spam_triage"
        or else Name = "com.cubit-os.model.email-spam-classifier@1"
        or else Name = "com.cubit-os.model.email-spam-classifier"
      then IFACE_EMAIL_SPAM
      elsif Name = "email-urgency"
        or else Name = "mail.urgency"
        or else Name = "com.cubit-os.model.email-urgency@1"
        or else Name = "com.cubit-os.model.email-urgency"
      then IFACE_EMAIL_URGENCY
      elsif Name = "text-summarizer"
        or else Name = "text.summarize"
        or else Name = "com.cubit-os.model.text-summarizer@1"
        or else Name = "com.cubit-os.model.text-summarizer"
      then IFACE_TEXT_SUMMARIZER
      elsif Name = "generate"
        or else Name = "com.cubit-os.model.generate@1"
        or else Name = "com.cubit-os.model.generate"
      then IFACE_GENERATE
      else 0);

   function Interface_Alias (Id : Unsigned_64) return String is
     (case Id is
         when IFACE_EMAIL_SPAM      => "email-spam-classifier",
         when IFACE_EMAIL_URGENCY   => "email-urgency",
         when IFACE_TEXT_SUMMARIZER => "text-summarizer",
         when IFACE_GENERATE        => "generate",
         when others                => "");

   function Interface_FQN (Id : Unsigned_64) return String is
     (case Id is
         when IFACE_EMAIL_SPAM      => "com.cubit-os.model.email-spam-classifier@1",
         when IFACE_EMAIL_URGENCY   => "com.cubit-os.model.email-urgency@1",
         when IFACE_TEXT_SUMMARIZER => "com.cubit-os.model.text-summarizer@1",
         when IFACE_GENERATE        => "com.cubit-os.model.generate@1",
         when others                => "");

   function Role_Badge_For (Id : Unsigned_64) return Unsigned_64 is
     (case Id is
         when IFACE_EMAIL_SPAM      => SPAM_ROLE_BADGE,
         when IFACE_EMAIL_URGENCY   => URGENCY_ROLE_BADGE,
         when IFACE_TEXT_SUMMARIZER => SUMMARIZE_ROLE_BADGE,
         when IFACE_GENERATE        => GENERATE_ROLE_BADGE,
         when others                => 0);

end CCL.IPC.Models_Contract;
