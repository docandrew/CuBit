------------------------------------------------------------------------------
--  CuBit models.svc — Strongly-Typed CCL.Objects Wire Codec
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Binds every nominal CCL record, enum, and List<T> in CCL.IPC.Models_Contract
--  to its deterministic FIPS 140-3 SHA-256 Schema_Key (Canonical_Schema_Key)
--  and provides zero-string-parsing decoders and encoders over CCL.Objects.Image.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Objects;
with CCL.Objects.Views;
with Models;
with Models.Adapter;
with Models.Catalog;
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
      Model_Status_Bind   : CCL.Objects.Binding;
      List_Models_Bind    : CCL.Objects.Binding;
      List_Catalog_Bind   : CCL.Objects.Binding;
      List_Adapters_Bind  : CCL.Objects.Binding;
      List_Bindings_Bind  : CCL.Objects.Binding;
      Open_Result_Bind    : CCL.Objects.Binding;
      Load_Result_Bind    : CCL.Objects.Binding;
      Text_Result_Bind    : CCL.Objects.Binding;
   end record;

   procedure Init_Bindings (B : out Type_Bindings; Ok : out Boolean);

   procedure Decode_Email_Sample
     (B      : Type_Bindings;
      Snap   : in out CCL.Objects.Views.Snapshot;
      Img    : CCL.Objects.Image;
      Sample : out Models.Email_Sample;
      Valid  : out Boolean);

   procedure Decode_Slot_Binding
     (B        : Type_Bindings;
      Snap     : in out CCL.Objects.Views.Snapshot;
      Img      : CCL.Objects.Image;
      Slot_Buf : out String;
      Slot_Len : out Natural;
      Prov_Buf : out String;
      Prov_Len : out Natural;
      Valid    : out Boolean);

   procedure Decode_Generate_Request
     (B          : Type_Bindings;
      Snap       : in out CCL.Objects.Views.Snapshot;
      Img        : CCL.Objects.Image;
      Loc        : out Models.Policy.Locality;
      Prompt_Buf : out String;
      Prompt_Len : out Natural;
      Valid      : out Boolean);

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

   procedure Encode_Admission_Verdict
     (B       : Type_Bindings;
      Verdict : Models.Policy.Admission_Verdict;
      Img     : out CCL.Objects.Image;
      Ok      : out Boolean);

   procedure Encode_Model_Status
     (B                    : Type_Bindings;
      Ready                : Boolean;
      Verified_GGUFs       : Natural;
      Spam_Provider        : String;
      Spam_Mode            : Models.Adapter.Binding_Mode;
      Summ_Provider        : String;
      Ext_Loaded           : Boolean;
      Ext_Model            : String;
      Pool_Hits            : Natural;
      Pool_Misses          : Natural;
      Zeroizes             : Natural;
      Denials              : Natural;
      GPU_Ready            : Boolean;
      GPU_Backend          : String;
      GPU_Device           : String;
      GPU_Shield_Exclusive : Boolean;
      Free_Disk_MiB        : Natural;
      Fetch_Stage          : String;
      Fetch_Model          : String;
      Fetch_Pct            : Natural;
      Fetch_Done_MiB       : Natural;
      Fetch_Detail         : String;
      Img                  : out CCL.Objects.Image;
      Ok                   : out Boolean);

   procedure Encode_Model_List
     (B          : Type_Bindings;
      Ext_Loaded : Boolean;
      Ext_Name   : String;
      Ext_MiB    : Natural;
      Img        : out CCL.Objects.Image;
      Ok         : out Boolean);

   procedure Encode_Catalog_List
     (B          : Type_Bindings;
      Downloaded : Models.Catalog.Downloaded_Map;
      Img        : out CCL.Objects.Image;
      Ok         : out Boolean);

   procedure Encode_Adapter_List
     (B   : Type_Bindings;
      Reg : Models.Adapter.Adapter_Registry;
      Img : out CCL.Objects.Image;
      Ok  : out Boolean);

   procedure Encode_Bindings_List
     (B               : Type_Bindings;
      Spam_Provider   : String;
      Spam_Mode       : Models.Adapter.Binding_Mode;
      Spam_Loc        : Models.Policy.Locality;
      Spam_Persisted  : Boolean;
      Urg_Provider    : String;
      Summ_Provider   : String;
      Summ_Loc        : Models.Policy.Locality;
      Summ_Persisted  : Boolean;
      Gen_Provider    : String;
      Img             : out CCL.Objects.Image;
      Ok              : out Boolean);

   procedure Encode_Open_Result
     (B      : Type_Bindings;
      Opened : Boolean;
      Alias  : String;
      Iface  : String;
      Detail : String;
      Img    : out CCL.Objects.Image;
      Ok     : out Boolean);

   procedure Encode_Load_Result
     (B            : Type_Bindings;
      Loaded       : Boolean;
      Name         : String;
      Bytes        : Models.Byte_Offset;
      Arch         : String;
      Layers       : Natural;
      Dim          : Natural;
      Vocab        : Natural;
      Sha256       : String;
      Pin_Verified : Boolean;
      Read_Only    : Boolean;
      Threads      : Natural;
      Elapsed_Ms   : Natural;
      Detail       : String;
      Img          : out CCL.Objects.Image;
      Ok           : out Boolean);

   procedure Encode_Text_Result
     (B          : Type_Bindings;
      Succeeded  : Boolean;
      Mode       : Models.Adapter.Binding_Mode;
      Adapter    : String;
      Tokens     : Natural;
      Elapsed_Ms : Natural;
      Zeroized   : Boolean;
      Text       : String;
      Detail     : String;
      Img        : out CCL.Objects.Image;
      Ok         : out Boolean);

end Models_IPC_Codec;
