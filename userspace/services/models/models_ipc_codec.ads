------------------------------------------------------------------------------
--  CuBit models.svc — Strongly-Typed CCL.Objects Wire Codec
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Binds every nominal CCL record/enum in CCL.IPC.Models_Contract to its
--  deterministic FIPS 140-3 SHA-256 Schema_Key (Canonical_Schema_Key) and
--  provides zero-string-parsing decoders and encoders over CCL.Objects.Image.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Objects;
with CCL.Objects.Views;
with Models;
with Models.Adapter;
with Models.Policy;

package Models_IPC_Codec is

   type Type_Bindings is record
      Ready               : Boolean := False;
      Email_Sample_Bind   : CCL.Objects.Binding;
      Spam_Result_Bind    : CCL.Objects.Binding;
      Urgency_Result_Bind : CCL.Objects.Binding;
      Slot_Binding_Bind   : CCL.Objects.Binding;
      Bind_Result_Bind    : CCL.Objects.Binding;
      Generate_Req_Bind   : CCL.Objects.Binding;
      Policy_Probe_Bind   : CCL.Objects.Binding;
      Admission_Verd_Bind : CCL.Objects.Binding;
   end record;

   --  Declare CCL.IPC.Models_Contract.MODELS_TYPES and compute canonical
   --  FIPS 140-3 SHA-256 Schema_Keys matching CCL.IPC.Descriptors.
   procedure Init_Bindings (B : out Type_Bindings; Ok : out Boolean);

   --  Decode Email_Sample (subject, Email_Address(local, domain), body).
   procedure Decode_Email_Sample
     (B      : Type_Bindings;
      Snap   : in out CCL.Objects.Views.Snapshot;
      Img    : CCL.Objects.Image;
      Sample : out Models.Email_Sample;
      Valid  : out Boolean);

   --  Decode Slot_Binding (slot, provider).
   procedure Decode_Slot_Binding
     (B        : Type_Bindings;
      Snap     : in out CCL.Objects.Views.Snapshot;
      Img      : CCL.Objects.Image;
      Slot_Buf : out String;
      Slot_Len : out Natural;
      Prov_Buf : out String;
      Prov_Len : out Natural;
      Valid    : out Boolean);

   --  Decode Generate_Request (Model_Locality, prompt).
   procedure Decode_Generate_Request
     (B          : Type_Bindings;
      Snap       : in out CCL.Objects.Views.Snapshot;
      Img        : CCL.Objects.Image;
      Loc        : out Models.Policy.Locality;
      Prompt_Buf : out String;
      Prompt_Len : out Natural;
      Valid      : out Boolean);

   --  Decode Policy_Probe_Request (shielded, network_allowed, for_agent_tool,
   --  target_locality, open_text).
   procedure Decode_Policy_Probe
     (B          : Type_Bindings;
      Snap       : in out CCL.Objects.Views.Snapshot;
      Img        : CCL.Objects.Image;
      Shielded   : out Boolean;
      Net_Ok     : out Boolean;
      For_Tool   : out Boolean;
      Target_Loc : out Models.Policy.Locality;
      Open_Text  : out Boolean;
      Valid      : out Boolean);

   --  Encode strongly-typed Spam_Result record.
   procedure Encode_Spam_Result
     (B           : Type_Bindings;
      Verdict     : Models.Spam_Verdict;
      Confidence  : Natural;
      Mode        : Models.Adapter.Binding_Mode;
      Provider    : String;
      Adapter     : String;
      Rows_Scored : Natural;
      Vocab_Size  : Natural;
      Elapsed_Ms  : Natural;
      Domain_Slot : Natural;
      Zeroized    : Boolean;
      Img         : out CCL.Objects.Image;
      Ok          : out Boolean);

   --  Encode strongly-typed Urgency_Result record (Urgency_Idx: 1=Urgent, 2=Normal, 3=Low_Priority).
   procedure Encode_Urgency_Result
     (B           : Type_Bindings;
      Urgency_Idx : Positive;
      Confidence  : Natural;
      Mode        : Models.Adapter.Binding_Mode;
      Provider    : String;
      Adapter     : String;
      Rows_Scored : Natural;
      Vocab_Size  : Natural;
      Elapsed_Ms  : Natural;
      Domain_Slot : Natural;
      Zeroized    : Boolean;
      Img         : out CCL.Objects.Image;
      Ok          : out Boolean);

   --  Encode strongly-typed Bind_Result record.
   procedure Encode_Bind_Result
     (B         : Type_Bindings;
      Bound     : Boolean;
      Persisted : Boolean;
      Slot      : String;
      Provider  : String;
      Mode      : Models.Adapter.Binding_Mode;
      Detail    : String;
      Img       : out CCL.Objects.Image;
      Ok        : out Boolean);

   --  Encode strongly-typed Admission_Verdict enum.
   procedure Encode_Admission_Verdict
     (B       : Type_Bindings;
      Verdict : Models.Policy.Admission_Verdict;
      Img     : out CCL.Objects.Image;
      Ok      : out Boolean);

end Models_IPC_Codec;
