-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Prototype of models.svc: immutable SHA-256 weight store, SPARK-gated
--  Trust Domain locality & worker-pool isolation, hot-swappable typed slots,
--  and unified local-Ada + cloud-flagship provider dispatch.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.Engine_Ada;
with Models.GGUF;
with Models.Policy;

package Models.Broker is
   package P renames Models.Policy;
   package G renames Models.GGUF;
   package E renames Models.Engine_Ada;

   Max_Artifacts   : constant := 16;
   Max_Slots       : constant := 16;
   Max_Workers     : constant := 8;
   Max_Label_Len   : constant := 48;

   subtype Artifact_Index is Natural range 0 .. Max_Artifacts;
   subtype Valid_Artifact is Artifact_Index range 1 .. Max_Artifacts;
   No_Artifact : constant Artifact_Index := 0;

   type Byte_Array_Const_Access is access constant Byte_Array;

   type Artifact_Status is
     (Artifact_Ok,
      Artifact_Store_Full,
      Artifact_Digest_Mismatch,
      Artifact_Bad_GGUF);

   type Backend_Kind is
     (Backend_Ada_Linear,
      Backend_Ada_Transformer,
      Backend_Remote_LAN,
      Backend_Remote_Cloud);

   --  Callback interface for remote adapters (e.g., isolated Gemini/Claude
   --  TLS+Secrets service or LAN mTLS GPU bridge). Notice the remote adapter
   --  returns an UNTRUSTED raw label string; Models.Broker parses & validates
   --  it strictly against the CCL Spam_Verdict enum at the boundary!
   type Remote_Classify_Fn is access procedure
     (Sample       : Email_Sample;
      Raw_Verdict  : out String;
      Raw_Len      : out Natural;
      Confidence   : out Confidence_Pct;
      Cost_Spent   : out Nano_Usd;
      Ok           : out Boolean);

   type Text_Chunk_Callback is access procedure (Chunk : String);

   type Remote_Stream_Fn is access procedure
     (Prompt_Text : String;
      Max_Tokens  : Natural;
      On_Chunk    : Text_Chunk_Callback;
      Tokens_Out  : out Natural;
      Cost_Spent  : out Nano_Usd;
      Ok          : out Boolean);

   type Agent_Stream_Result is record
      Status        : Classification_Status := Status_Unavailable;
      Admission     : P.Admission_Verdict   := P.Deny_Inactive_Provider;
      Tokens_Out    : Natural               := 0;
      Cost_Spent    : Nano_Usd              := 0;
      Used_Provider : Provider_Index        := No_Provider;
      Worker_Zeroed : Boolean               := False;
   end record;

   type Broker_Metrics is record
      Pool_Hits         : Natural := 0;
      Pool_Misses       : Natural := 0;
      Zeroize_Count     : Natural := 0;
      Policy_Denials    : Natural := 0;
      Output_Rejections : Natural := 0;
      Total_Cost_Spent  : Nano_Usd := 0;
   end record;

   type Broker_State is limited private;

   --  Compute FIPS 140-3 SHA-256 digest of a raw weight blob via SPARKTLSCrypto.
   function Compute_SHA256 (Data : Byte_Array) return Digest_256;

   --  Verify SHA-256 digest + SPARK GGUF bounds and register read-only weights.
   procedure Register_Artifact
     (State           : in out Broker_State;
      Data            : Byte_Array_Const_Access;
      Expected_Digest : Digest_256;
      Id              : out Artifact_Index;
      Status          : out Artifact_Status);

   --  Register a local Ada engine provider (Linear or Transformer GGUF).
   procedure Register_Local_Provider
     (State      : in out Broker_State;
      Name       : String;
      Kind       : Backend_Kind;
      Loc        : P.Locality;
      Artifact   : Valid_Artifact;
      Input_Key  : Schema_Key;
      Output_Key : Schema_Key;
      Channel    : P.Output_Channel;
      Ram_MiB    : MiB_Count;
      Id         : out Provider_Index)
   with
      Pre => Kind in Backend_Ada_Linear | Backend_Ada_Transformer
             and then Loc in P.Local_Shielded | P.Local_Standard;

   --  Register a remote provider adapter (LAN bridge or Cloud Flagship model).
   procedure Register_Remote_Provider
     (State       : in out Broker_State;
      Name        : String;
      Kind        : Backend_Kind;
      Loc         : P.Locality;
      Input_Key   : Schema_Key;
      Output_Key  : Schema_Key;
      Channel     : P.Output_Channel;
      Est_Cost    : Nano_Usd;
      Classify_CB : Remote_Classify_Fn := null;
      Stream_CB   : Remote_Stream_Fn   := null;
      Id          : out Provider_Index)
   with
      Pre => Kind in Backend_Remote_LAN | Backend_Remote_Cloud
             and then Loc in P.Remote_LAN | P.Remote_Cloud;

   --  Bind (or live hot-swap!) a named slot to an active provider.
   procedure Bind_Slot
     (State     : in out Broker_State;
      Slot_Name : String;
      Provider  : Valid_Provider_Index;
      Ok        : out Boolean);

   --  Tier 1: Typed function invocation:
   --    (subject: String, from: Email_Address, body: String) -> Spam_Verdict
   procedure Classify_Email
     (State          : in out Broker_State;
      Caller         : P.Caller_Envelope;
      Slot_Name      : String;
      Sample         : Email_Sample;
      For_Agent_Tool : Boolean := False;
      Result         : out Spam_Result;
      Admission      : out P.Admission_Verdict);

   --  Tier 2: General Agent streaming invocation (local Ada Transformer OR
   --  Cloud Flagship provider behind the exact same Trust Domain policy gate).
   procedure Invoke_Agent_Stream
     (State         : in out Broker_State;
      Caller        : P.Caller_Envelope;
      Slot_Name     : String;
      Prompt_Text   : String;
      Prompt_Tokens : E.Token_Array;
      Max_Tokens    : Natural;
      On_Text       : Text_Chunk_Callback := null;
      On_Token      : E.Token_Callback      := null;
      Result        : out Agent_Stream_Result);

   --  Evict and zeroize all pooled workers owned by Domain (called on
   --  Trust Domain Freeze or Revoke).
   procedure Evict_Domain_Workers
     (State  : in out Broker_State;
      Domain : Domain_Id);

   procedure Record_Policy_Denial (State : in out Broker_State);
   procedure Record_Zeroize (State : in out Broker_State);

   function Get_Metrics (State : Broker_State) return Broker_Metrics;

   function Provider_Name
     (State : Broker_State;
      Id    : Provider_Index) return String;

private
   type Artifact_Entry is record
      Active : Boolean                 := False;
      Digest : Digest_256              := Zero_Digest;
      Data   : Byte_Array_Const_Access := null;
      Parsed : G.Parsed_GGUF           := (others => <>);
   end record;

   type Artifact_Array is array (Valid_Artifact) of Artifact_Entry;

   type Provider_Entry is record
      Spec        : P.Provider_Spec         := (others => <>);
      Name        : String (1 .. Max_Label_Len) := [others => ' '];
      Name_Len    : Natural                 := 0;
      Kind        : Backend_Kind            := Backend_Ada_Linear;
      Artifact    : Artifact_Index          := No_Artifact;
      Classify_CB : Remote_Classify_Fn      := null;
      Stream_CB   : Remote_Stream_Fn        := null;
   end record;

   type Provider_Array is array (Valid_Provider_Index) of Provider_Entry;

   type Slot_Entry is record
      Active   : Boolean                 := False;
      Name     : String (1 .. Max_Label_Len) := [others => ' '];
      Name_Len : Natural                 := 0;
      Provider : Provider_Index          := No_Provider;
   end record;

   type Slot_Array is array (1 .. Max_Slots) of Slot_Entry;

   type Worker_Entry is record
      Meta : P.Worker_State              := (others => <>);
      WS   : E.Transformer_Workspace_Access := null;
   end record;

   type Worker_Array is array (1 .. Max_Workers) of Worker_Entry;

   type Broker_State is limited record
      Artifacts      : Artifact_Array := [others => <>];
      Artifact_Count : Artifact_Index := 0;
      Providers      : Provider_Array := [others => <>];
      Provider_Count : Provider_Index := 0;
      Slots          : Slot_Array     := [others => <>];
      Workers        : Worker_Array   := [others => <>];
      Next_Evict     : Positive       := 1;
      Metrics        : Broker_Metrics := (others => <>);
   end record;

end Models.Broker;
