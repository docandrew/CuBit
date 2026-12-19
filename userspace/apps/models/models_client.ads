------------------------------------------------------------------------------
--  CuBit models.app — Strongly-Typed CCL.Objects Client for models.svc
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Strongly-typed client for com.cubit-os.models (Role 0 control plane) and
--  kernel-badged scoped model roles (Roles 1..4 minted via
--  MODELS_OPEN_INTERFACE_LABEL). Zero stringly-typed parsing on the wire.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Objects;
with CCL.Objects.Views;
with CuBit.Handles;
with Models;
with Models.Adapter;
with Models.Policy;

package Models_Client is

   Max_Str : constant := 96;
   Max_Txt : constant := 360;

   type Bounded_Str is record
      Data : String (1 .. Max_Str) := [others => ' '];
      Len  : Natural := 0;
   end record;

   function Img (S : Bounded_Str) return String is
     (if S.Len > 0 then S.Data (1 .. S.Len) else "");

   type Bounded_Text is record
      Data : String (1 .. Max_Txt) := [others => ' '];
      Len  : Natural := 0;
   end record;

   function Img (S : Bounded_Text) return String is
     (if S.Len > 0 then S.Data (1 .. S.Len) else "");

   type Status_Info is record
      Valid          : Boolean := False;
      Ready          : Boolean := False;
      Verified_GGUFs : Natural := 0;
      Spam_Provider  : Bounded_Str;
      Spam_Mode      : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Summ_Provider  : Bounded_Str;
      Ext_Loaded     : Boolean := False;
      Ext_Model      : Bounded_Str;
      Pool_Hits      : Natural := 0;
      Pool_Misses    : Natural := 0;
      Zeroizes       : Natural := 0;
      Denials        : Natural := 0;
   end record;

   type Model_Item is record
      Name      : Bounded_Str;
      Mode      : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Locality  : Models.Policy.Locality := Models.Policy.Local_Standard;
      Quant     : Bounded_Str;
      Ram_MiB   : Natural := 0;
      Read_Only : Boolean := True;
   end record;

   type Model_List is array (1 .. 8) of Model_Item;

   type Catalog_Item is record
      Id           : Bounded_Str;
      Display_Name : Bounded_Str;
      Publisher    : Bounded_Str;
      Release_Date : Bounded_Str;
      License      : Bounded_Str;
      Tasks        : Bounded_Str;
      Primary_Task : Bounded_Str;
      Summary      : Bounded_Text;
      Mode         : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Locality     : Models.Policy.Locality := Models.Policy.Local_Standard;
      Quant        : Bounded_Str;
      Size_MiB     : Natural := 0;
      Ram_MiB      : Natural := 0;
      Pin          : Bounded_Str;
      Downloaded   : Boolean := False;
   end record;

   type Catalog_List is array (1 .. 8) of Catalog_Item;

   type Adapter_Item is record
      Iface            : Bounded_Str;
      Model_Hint       : Bounded_Str;
      Constrained_Enum : Boolean := False;
      Variants         : Natural := 0;
      Closed_Narrow    : Boolean := False;
   end record;

   type Adapter_List is array (1 .. 8) of Adapter_Item;

   type Binding_Item is record
      Iface     : Bounded_Str;
      Provider  : Bounded_Str;
      Mode      : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Locality  : Models.Policy.Locality := Models.Policy.Local_Standard;
      Persisted : Boolean := False;
   end record;

   type Binding_List is array (1 .. 6) of Binding_Item;

   type Bind_Reply is record
      Ok        : Boolean := False;
      Bound     : Boolean := False;
      Persisted : Boolean := False;
      Slot      : Bounded_Str;
      Provider  : Bounded_Str;
      Mode      : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Detail    : Bounded_Str;
   end record;

   type Load_Reply is record
      Ok           : Boolean := False;
      Loaded       : Boolean := False;
      Name         : Bounded_Str;
      Bytes        : Natural := 0;
      Arch         : Bounded_Str;
      Layers       : Natural := 0;
      Dim          : Natural := 0;
      Vocab        : Natural := 0;
      Sha256       : Bounded_Str;
      Pin_Verified : Boolean := False;
      Read_Only    : Boolean := False;
      Threads      : Natural := 0;
      Elapsed_Ms   : Natural := 0;
      Detail       : Bounded_Str;
   end record;

   type Spam_Reply is record
      Ok          : Boolean := False;
      Verdict     : Models.Spam_Verdict := Models.Probably_Not_Spam;
      Confidence  : Natural := 0;
      Mode        : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Provider    : Bounded_Str;
      Adapter     : Bounded_Str;
      Rows_Scored : Natural := 0;
      Vocab_Size  : Natural := 0;
      Elapsed_Ms  : Natural := 0;
      Domain_Slot : Natural := 0;
      Zeroized    : Boolean := False;
      Detail      : Bounded_Str;
   end record;

   type Urgency_Reply is record
      Ok          : Boolean := False;
      Urgency_Idx : Positive := 2; -- 1=Urgent, 2=Normal, 3=Low_Priority
      Confidence  : Natural := 0;
      Mode        : Models.Adapter.Binding_Mode := Models.Adapter.Direct_Native;
      Provider    : Bounded_Str;
      Adapter     : Bounded_Str;
      Rows_Scored : Natural := 0;
      Vocab_Size  : Natural := 0;
      Elapsed_Ms  : Natural := 0;
      Domain_Slot : Natural := 0;
      Zeroized    : Boolean := False;
      Detail      : Bounded_Str;
   end record;

   type Text_Reply is record
      Ok         : Boolean := False;
      Succeeded  : Boolean := False;
      Mode       : Models.Adapter.Binding_Mode := Models.Adapter.LLM_Adapted;
      Adapter    : Bounded_Str;
      Tokens     : Natural := 0;
      Elapsed_Ms : Natural := 0;
      Zeroized   : Boolean := False;
      Text       : Bounded_Text;
      Detail     : Bounded_Str;
   end record;

   type Client_State is limited record
      Ready               : Boolean := False;
      Control_EP          : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Spam_EP             : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Urgency_EP          : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Summarize_EP        : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Generate_EP         : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      --  Bound CCL.Objects schemas matching models.svc bit-for-bit.
      Model_Status_Bind   : CCL.Objects.Binding;
      List_Models_Bind    : CCL.Objects.Binding;
      List_Catalog_Bind   : CCL.Objects.Binding;
      List_Adapters_Bind  : CCL.Objects.Binding;
      List_Bindings_Bind  : CCL.Objects.Binding;
      Slot_Binding_Bind   : CCL.Objects.Binding;
      Bind_Result_Bind    : CCL.Objects.Binding;
      Load_Result_Bind    : CCL.Objects.Binding;
      Policy_Probe_Bind   : CCL.Objects.Binding;
      Admission_Bind      : CCL.Objects.Binding;
      Email_Sample_Bind   : CCL.Objects.Binding;
      Spam_Result_Bind    : CCL.Objects.Binding;
      Urgency_Result_Bind : CCL.Objects.Binding;
      Generate_Req_Bind   : CCL.Objects.Binding;
      Text_Result_Bind    : CCL.Objects.Binding;
      --  Heap-owned reusable snapshot & image buffers (keeps stack small).
      Snap                : CCL.Objects.Views.Snapshot;
      Work_Img            : CCL.Objects.Image;
   end record;

   type Client_Access is access Client_State;

   procedure Init
     (C          : in out Client_State;
      Control_EP : CuBit.Handles.Endpoint;
      Ok         : out Boolean);

   procedure Fetch_Status   (C : in out Client_State; Info : out Status_Info);
   procedure Fetch_Models   (C : in out Client_State; Items : out Model_List; Count : out Natural);
   procedure Fetch_Catalog  (C : in out Client_State; Items : out Catalog_List; Count : out Natural);
   procedure Fetch_Adapters (C : in out Client_State; Items : out Adapter_List; Count : out Natural);
   procedure Fetch_Bindings (C : in out Client_State; Items : out Binding_List; Count : out Natural);

   procedure Bind_Slot
     (C        : in out Client_State;
      Slot     : String;
      Provider : String;
      Res      : out Bind_Reply);

   procedure Load_GGUF
     (C        : in out Client_State;
      Filename : String;
      Res      : out Load_Reply);

   procedure Probe_Policy
     (C          : in out Client_State;
      Shielded   : Boolean;
      Net_Ok     : Boolean;
      For_Tool   : Boolean;
      Target_Loc : Models.Policy.Locality;
      Open_Text  : Boolean;
      Ok         : out Boolean;
      Verdict    : out Models.Policy.Admission_Verdict);

   procedure Classify_Email
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Res     : out Spam_Reply);

   procedure Classify_Urgency
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Res     : out Urgency_Reply);

   procedure Summarize_Text
     (C    : in out Client_State;
      Text : String;
      Res  : out Text_Reply);

   procedure Generate_Text
     (C      : in out Client_State;
      Loc    : Models.Policy.Locality;
      Prompt : String;
      Res    : out Text_Reply);

   --  Split-phase async IPC helpers: Prepare_* and Finish_* run on the UI
   --  thread (where CCL.Objects.Views.Capture has full stack headroom), while
   --  Execute_Prepared_IPC runs on the CuBit.UI.Async_Worker thread with
   --  < 1 KB stack usage.
   procedure Prepare_Pre_Load_GGUF (Filename : String);
   procedure Prepare_Bind
     (C        : in out Client_State;
      Slot     : String;
      Provider : String;
      Target   : out CuBit.Handles.Endpoint;
      Ok       : out Boolean);
   procedure Prepare_Load_GGUF
     (C        : in out Client_State;
      Filename : String;
      Target   : out CuBit.Handles.Endpoint;
      Ok       : out Boolean);
   procedure Prepare_Probe_Policy
     (C          : in out Client_State;
      Shielded   : Boolean;
      Net_Ok     : Boolean;
      For_Tool   : Boolean;
      Target_Loc : Models.Policy.Locality;
      Open_Text  : Boolean;
      Target     : out CuBit.Handles.Endpoint;
      Ok         : out Boolean);
   procedure Prepare_Classify_Email
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Target  : out CuBit.Handles.Endpoint;
      Ok      : out Boolean);
   procedure Prepare_Classify_Urgency
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Target  : out CuBit.Handles.Endpoint;
      Ok      : out Boolean);
   procedure Prepare_Summarize
     (C      : in out Client_State;
      Text   : String;
      Target : out CuBit.Handles.Endpoint;
      Ok     : out Boolean);
   procedure Prepare_Generate
     (C      : in out Client_State;
      Loc    : Models.Policy.Locality;
      Prompt : String;
      Target : out CuBit.Handles.Endpoint;
      Ok     : out Boolean);

   procedure Execute_Prepared_IPC
     (Control_EP : CuBit.Handles.Endpoint;
      Run_Pre    : Boolean;
      Target     : CuBit.Handles.Endpoint;
      Pre_Ok     : out Boolean;
      Main_Ok    : out Boolean);

   procedure Finish_Pre_Load         (C : in out Client_State; Call_Ok : Boolean; Res : out Load_Reply);
   procedure Finish_Bind             (C : in out Client_State; Call_Ok : Boolean; Res : out Bind_Reply);
   procedure Finish_Load_GGUF        (C : in out Client_State; Call_Ok : Boolean; Res : out Load_Reply);
   procedure Finish_Probe_Policy     (C : in out Client_State; Call_Ok : Boolean; Ok : out Boolean; Verdict : out Models.Policy.Admission_Verdict);
   procedure Finish_Classify_Email   (C : in out Client_State; Call_Ok : Boolean; Res : out Spam_Reply);
   procedure Finish_Classify_Urgency (C : in out Client_State; Call_Ok : Boolean; Res : out Urgency_Reply);
   procedure Finish_Text_Reply       (C : in out Client_State; Call_Ok : Boolean; Res : out Text_Reply);

end Models_Client;
