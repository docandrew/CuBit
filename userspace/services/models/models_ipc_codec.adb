------------------------------------------------------------------------------
--  CuBit models.svc — Strongly-Typed CCL.Objects Wire Codec
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Interface_Sources;
with CCL.IPC.Descriptors;
with CCL.IPC.Models_Contract;
with CCL.Types;

package body Models_IPC_Codec is
   package Views renames CCL.Objects.Views;
   use type CCL.Objects.Build_Result;
   use type CCL.Objects.Schema_Key;
   use type CCL.Types.Type_Reference;
   use type Models.Adapter.Projection_Kind;
   use type Models.Policy.Output_Channel;

   procedure Bind_Spec
     (Types   : in out CCL.Types.Registry;
      Spec    : String;
      Binding : out CCL.Objects.Binding;
      Ok      : out Boolean)
   is
      Ref : CCL.Types.Type_Reference;
      Key : CCL.Objects.Schema_Key;
   begin
      Ok := False;
      CCL.IPC.Descriptors.Resolve_Type_Spec (Types, Spec, Ref);
      if Ref = CCL.Types.Invalid_Type then
         return;
      end if;
      Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Types, Ref);
      if Key = CCL.Objects.No_Schema then
         return;
      end if;
      CCL.Objects.Bind (Types, Ref, Key, Binding, Ok);
   end Bind_Spec;

   procedure Init_Bindings (B : out Type_Bindings; Ok : out Boolean) is
      Types : CCL.Types.Registry;
      Step  : Boolean := False;
   begin
      B.Ready := False;
      Ok      := False;

      CCL.Interface_Sources.Declare_Types
        (CCL.IPC.Models_Contract.ALL_TYPES, Types, Step);
      if not Step then
         return;
      end if;

      Bind_Spec (Types, "Email_Sample", B.Email_Sample_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Spam_Result", B.Spam_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Urgency_Result", B.Urgency_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Slot_Binding", B.Slot_Binding_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Bind_Result", B.Bind_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Generate_Request", B.Generate_Req_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Policy_Probe_Request", B.Policy_Probe_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Admission", B.Admission_Verd_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Model_Status", B.Model_Status_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Model_Info>", B.List_Models_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Catalog_Entry>", B.List_Catalog_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Adapter_Info>", B.List_Adapters_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Active_Binding>", B.List_Bindings_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Open_Result", B.Open_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Load_Result", B.Load_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Text_Result", B.Text_Result_Bind, Step);
      if not Step then return; end if;

      B.Ready := True;
      Ok      := True;
   end Init_Bindings;

   procedure Copy_Trunc
     (Src : String;
      Dst : out String;
      Len : out Natural)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) :=
           Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Copy_Trunc;

   function Decode_Locality
     (Choice : CCL.Types.Component_Count) return Models.Policy.Locality
   is
   begin
      case Choice is
         when 1      => return Models.Policy.Local_Shielded;
         when 2      => return Models.Policy.Local_Standard;
         when 3      => return Models.Policy.Remote_LAN;
         when 4      => return Models.Policy.Remote_Cloud;
         when others => return Models.Policy.Local_Shielded;
      end case;
   end Decode_Locality;

   procedure Decode_Email_Sample
     (B      : Type_Bindings;
      Snap   : in out CCL.Objects.Views.Snapshot;
      Img    : CCL.Objects.Image;
      Sample : out Models.Email_Sample;
      Valid  : out Boolean)
   is
      Accepted : Boolean := False;
      Root_C, Subj_C, Addr_C, Loc_C, Dom_C, Body_C : Views.Cursor;
   begin
      Sample := (others => <>);
      Valid  := False;
      if not B.Ready then
         return;
      end if;

      Views.Capture (Snap, B.Email_Sample_Bind, Img, Accepted);
      if not Accepted then
         return;
      end if;

      Root_C := Views.Root (Snap);
      Subj_C := Views.Field (Snap, Root_C, 1);
      Addr_C := Views.Field (Snap, Root_C, 2);
      Body_C := Views.Field (Snap, Root_C, 3);
      if not Views.Is_Valid (Snap, Subj_C)
        or else not Views.Is_Valid (Snap, Addr_C)
        or else not Views.Is_Valid (Snap, Body_C)
      then
         return;
      end if;

      Loc_C := Views.Field (Snap, Addr_C, 1);
      Dom_C := Views.Field (Snap, Addr_C, 2);
      if not Views.Is_Valid (Snap, Loc_C) or else not Views.Is_Valid (Snap, Dom_C) then
         return;
      end if;

      declare
         Subj_N, Loc_N, Dom_N, Body_N : Natural;
      begin
         Copy_Trunc (Views.Text (Snap, Subj_C), Sample.Subject, Subj_N);
         Copy_Trunc (Views.Text (Snap, Loc_C), Sample.Sender.Local, Loc_N);
         Copy_Trunc (Views.Text (Snap, Dom_C), Sample.Sender.Domain, Dom_N);
         Copy_Trunc (Views.Text (Snap, Body_C), Sample.Body_Text, Body_N);
         Sample.Subject_Len       := Subj_N;
         Sample.Sender.Local_Len  := Loc_N;
         Sample.Sender.Domain_Len := Dom_N;
         Sample.Body_Len          := Body_N;
         Valid := Models.Email_Valid (Sample.Sender);
      end;
   end Decode_Email_Sample;

   procedure Decode_Slot_Binding
     (B        : Type_Bindings;
      Snap     : in out CCL.Objects.Views.Snapshot;
      Img      : CCL.Objects.Image;
      Slot_Buf : out String;
      Slot_Len : out Natural;
      Prov_Buf : out String;
      Prov_Len : out Natural;
      Valid    : out Boolean)
   is
      Accepted : Boolean := False;
      Root_C, Slot_C, Prov_C : Views.Cursor;
   begin
      Slot_Buf := [others => ' '];
      Slot_Len := 0;
      Prov_Buf := [others => ' '];
      Prov_Len := 0;
      Valid    := False;
      if not B.Ready then
         return;
      end if;

      Views.Capture (Snap, B.Slot_Binding_Bind, Img, Accepted);
      if not Accepted then
         return;
      end if;

      Root_C := Views.Root (Snap);
      Slot_C := Views.Field (Snap, Root_C, 1);
      Prov_C := Views.Field (Snap, Root_C, 2);
      if not Views.Is_Valid (Snap, Slot_C) or else not Views.Is_Valid (Snap, Prov_C) then
         return;
      end if;

      Copy_Trunc (Views.Text (Snap, Slot_C), Slot_Buf, Slot_Len);
      Copy_Trunc (Views.Text (Snap, Prov_C), Prov_Buf, Prov_Len);
      Valid := Slot_Len > 0 and then Prov_Len > 0;
   end Decode_Slot_Binding;

   procedure Decode_Generate_Request
     (B          : Type_Bindings;
      Snap       : in out CCL.Objects.Views.Snapshot;
      Img        : CCL.Objects.Image;
      Loc        : out Models.Policy.Locality;
      Prompt_Buf : out String;
      Prompt_Len : out Natural;
      Valid      : out Boolean)
   is
      Accepted : Boolean := False;
      Root_C, Loc_C, Prompt_C : Views.Cursor;
      Alt : CCL.Types.Component_Count;
   begin
      Loc        := Models.Policy.Local_Standard;
      Prompt_Buf := [others => ' '];
      Prompt_Len := 0;
      Valid      := False;
      if not B.Ready then
         return;
      end if;

      Views.Capture (Snap, B.Generate_Req_Bind, Img, Accepted);
      if not Accepted then
         return;
      end if;

      Root_C   := Views.Root (Snap);
      Loc_C    := Views.Field (Snap, Root_C, 1);
      Prompt_C := Views.Field (Snap, Root_C, 2);
      if not Views.Is_Valid (Snap, Loc_C) or else not Views.Is_Valid (Snap, Prompt_C) then
         return;
      end if;

      Alt := Views.Alternative (Snap, Loc_C);
      if Alt not in 1 .. 4 then
         return;
      end if;
      Loc := Decode_Locality (Alt);
      Copy_Trunc (Views.Text (Snap, Prompt_C), Prompt_Buf, Prompt_Len);
      Valid := True;
   end Decode_Generate_Request;

   procedure Decode_Policy_Probe
     (B          : Type_Bindings;
      Snap       : in out CCL.Objects.Views.Snapshot;
      Img        : CCL.Objects.Image;
      Shielded   : out Boolean;
      Net_Ok     : out Boolean;
      For_Tool   : out Boolean;
      Target_Loc : out Models.Policy.Locality;
      Open_Text  : out Boolean;
      Valid      : out Boolean)
   is
      Accepted : Boolean := False;
      Root_C, C1, C2, C3, C4, C5 : Views.Cursor;
      Alt : CCL.Types.Component_Count;
   begin
      Shielded   := True;
      Net_Ok     := False;
      For_Tool   := False;
      Target_Loc := Models.Policy.Local_Shielded;
      Open_Text  := False;
      Valid      := False;
      if not B.Ready then
         return;
      end if;

      Views.Capture (Snap, B.Policy_Probe_Bind, Img, Accepted);
      if not Accepted then
         return;
      end if;

      Root_C := Views.Root (Snap);
      C1 := Views.Field (Snap, Root_C, 1);
      C2 := Views.Field (Snap, Root_C, 2);
      C3 := Views.Field (Snap, Root_C, 3);
      C4 := Views.Field (Snap, Root_C, 4);
      C5 := Views.Field (Snap, Root_C, 5);
      if not (Views.Is_Valid (Snap, C1) and then Views.Is_Valid (Snap, C2)
              and then Views.Is_Valid (Snap, C3) and then Views.Is_Valid (Snap, C4)
              and then Views.Is_Valid (Snap, C5))
      then
         return;
      end if;

      Alt := Views.Alternative (Snap, C4);
      if Alt not in 1 .. 4 then
         return;
      end if;

      Shielded   := Views.Scalar (Snap, C1).First /= 0;
      Net_Ok     := Views.Scalar (Snap, C2).First /= 0;
      For_Tool   := Views.Scalar (Snap, C3).First /= 0;
      Target_Loc := Decode_Locality (Alt);
      Open_Text  := Views.Scalar (Snap, C5).First /= 0;
      Valid      := True;
   end Decode_Policy_Probe;

   procedure Append_Enum
     (Img    : in out CCL.Objects.Image;
      Choice : CCL.Types.Component_Index;
      Step   : in out CCL.Objects.Build_Result)
   is
   begin
      if Step = CCL.Objects.Added then
         CCL.Objects.Append (Img, CCL.Objects.Variant_Cell (Choice), Step);
      end if;
      if Step = CCL.Objects.Added then
         CCL.Objects.Append (Img, CCL.Objects.Unit_Cell, Step);
      end if;
   end Append_Enum;

   procedure Append_Int64
     (Img  : in out CCL.Objects.Image;
      Val  : Integer_64;
      Step : in out CCL.Objects.Build_Result)
   is
   begin
      if Step = CCL.Objects.Added then
         CCL.Objects.Append (Img, CCL.Objects.Integer_Cell (Val), Step);
      end if;
   end Append_Int64;

   procedure Append_Int
     (Img  : in out CCL.Objects.Image;
      Val  : Natural;
      Step : in out CCL.Objects.Build_Result)
   is
   begin
      Append_Int64 (Img, Integer_64 (Val), Step);
   end Append_Int;

   procedure Append_Str
     (Img  : in out CCL.Objects.Image;
      Val  : String;
      Step : in out CCL.Objects.Build_Result)
   is
   begin
      if Step = CCL.Objects.Added then
         CCL.Objects.Append_Text (Img, Val, Step);
      end if;
   end Append_Str;

   procedure Append_Bool
     (Img  : in out CCL.Objects.Image;
      Val  : Boolean;
      Step : in out CCL.Objects.Build_Result)
   is
   begin
      if Step = CCL.Objects.Added then
         CCL.Objects.Append (Img, CCL.Objects.Boolean_Cell (Val), Step);
      end if;
   end Append_Bool;

   procedure Append_Prod
     (Img    : in out CCL.Objects.Image;
      Fields : CCL.Types.Component_Count;
      Step   : in out CCL.Objects.Build_Result)
   is
   begin
      if Step = CCL.Objects.Added then
         CCL.Objects.Append (Img, CCL.Objects.Product_Cell (Fields), Step);
      end if;
   end Append_Prod;

   procedure Append_Mode
     (Img  : in out CCL.Objects.Image;
      Mode : Models.Adapter.Binding_Mode;
      Step : in out CCL.Objects.Build_Result)
   is
   begin
      Append_Enum (Img, CCL.Types.Component_Index (Models.Adapter.Binding_Mode'Pos (Mode) + 1), Step);
   end Append_Mode;

   procedure Append_Locality
     (Img  : in out CCL.Objects.Image;
      Loc  : Models.Policy.Locality;
      Step : in out CCL.Objects.Build_Result)
   is
   begin
      Append_Enum (Img, CCL.Types.Component_Index (Models.Policy.Locality'Pos (Loc) + 1), Step);
   end Append_Locality;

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
      Ok          : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.Spam_Result_Bind);
      Append_Prod (Img, 10, Step);
      Append_Enum (Img, CCL.Types.Component_Index (Models.Spam_Verdict'Pos (Verdict) + 1), Step);
      Append_Int (Img, Confidence, Step);
      Append_Mode (Img, Mode, Step);
      Append_Str (Img, Provider, Step);
      Append_Str (Img, Adapter, Step);
      Append_Int (Img, Rows_Scored, Step);
      Append_Int (Img, Vocab_Size, Step);
      Append_Int (Img, Elapsed_Ms, Step);
      Append_Int (Img, Domain_Slot, Step);
      Append_Bool (Img, Zeroized, Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Spam_Result_Bind);
   end Encode_Spam_Result;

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
      Ok          : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      Clamped : constant CCL.Types.Component_Index :=
        (if Urgency_Idx in 1 .. 3 then CCL.Types.Component_Index (Urgency_Idx) else 2);
   begin
      Img := CCL.Objects.Empty (B.Urgency_Result_Bind);
      Append_Prod (Img, 10, Step);
      Append_Enum (Img, Clamped, Step);
      Append_Int (Img, Confidence, Step);
      Append_Mode (Img, Mode, Step);
      Append_Str (Img, Provider, Step);
      Append_Str (Img, Adapter, Step);
      Append_Int (Img, Rows_Scored, Step);
      Append_Int (Img, Vocab_Size, Step);
      Append_Int (Img, Elapsed_Ms, Step);
      Append_Int (Img, Domain_Slot, Step);
      Append_Bool (Img, Zeroized, Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Urgency_Result_Bind);
   end Encode_Urgency_Result;

   procedure Encode_Bind_Result
     (B         : Type_Bindings;
      Bound     : Boolean;
      Persisted : Boolean;
      Slot      : String;
      Provider  : String;
      Mode      : Models.Adapter.Binding_Mode;
      Detail    : String;
      Img       : out CCL.Objects.Image;
      Ok        : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.Bind_Result_Bind);
      Append_Prod (Img, 6, Step);
      Append_Bool (Img, Bound, Step);
      Append_Bool (Img, Persisted, Step);
      Append_Str (Img, Slot, Step);
      Append_Str (Img, Provider, Step);
      Append_Mode (Img, Mode, Step);
      Append_Str (Img, Detail, Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Bind_Result_Bind);
   end Encode_Bind_Result;

   procedure Encode_Admission_Verdict
     (B       : Type_Bindings;
      Verdict : Models.Policy.Admission_Verdict;
      Img     : out CCL.Objects.Image;
      Ok      : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.Admission_Verd_Bind);
      Append_Enum (Img, CCL.Types.Component_Index (Models.Policy.Admission_Verdict'Pos (Verdict) + 1), Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Admission_Verd_Bind);
   end Encode_Admission_Verdict;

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
      Ok                   : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.Model_Status_Bind);
      Append_Prod (Img, 16, Step);
      Append_Bool (Img, Ready, Step);
      Append_Int (Img, Verified_GGUFs, Step);
      Append_Str (Img, Spam_Provider, Step);
      Append_Mode (Img, Spam_Mode, Step);
      Append_Str (Img, Summ_Provider, Step);
      Append_Bool (Img, Ext_Loaded, Step);
      Append_Str (Img, Ext_Model, Step);
      Append_Int (Img, Pool_Hits, Step);
      Append_Int (Img, Pool_Misses, Step);
      Append_Int (Img, Zeroizes, Step);
      Append_Int (Img, Denials, Step);
      Append_Bool (Img, GPU_Ready, Step);
      Append_Str (Img, GPU_Backend, Step);
      Append_Str (Img, GPU_Device, Step);
      Append_Bool (Img, GPU_Shield_Exclusive, Step);
      Append_Prod (Img, 6, Step);
      Append_Int (Img, Free_Disk_MiB, Step);
      Append_Str (Img, Fetch_Stage, Step);
      Append_Str (Img, Fetch_Model, Step);
      Append_Int (Img, Fetch_Pct, Step);
      Append_Int (Img, Fetch_Done_MiB, Step);
      Append_Str (Img, Fetch_Detail, Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Model_Status_Bind);
   end Encode_Model_Status;

   procedure Encode_Model_List
     (B          : Type_Bindings;
      Ext_Loaded : Boolean;
      Ext_Name   : String;
      Ext_MiB    : Natural;
      Img        : out CCL.Objects.Image;
      Ok         : out Boolean)
   is
      Step  : CCL.Objects.Build_Result := CCL.Objects.Added;
      Count : constant Natural := (if Ext_Loaded then 4 else 3);

      procedure Emit_Item
        (Name      : String;
         Mode      : Models.Adapter.Binding_Mode;
         Loc       : Models.Policy.Locality;
         Quant     : String;
         Ram_MiB   : Natural;
         Read_Only : Boolean)
      is
      begin
         Append_Prod (Img, 6, Step);
         Append_Str (Img, Name, Step);
         Append_Mode (Img, Mode, Step);
         Append_Locality (Img, Loc, Step);
         Append_Str (Img, Quant, Step);
         Append_Int (Img, Ram_MiB, Step);
         Append_Bool (Img, Read_Only, Step);
      end Emit_Item;
   begin
      Img := CCL.Objects.Empty (B.List_Models_Bind);
      CCL.Objects.Append (Img, CCL.Objects.Sequence_Cell (Count), Step);
      Emit_Item ("ada.linear.spam-f32", Models.Adapter.Direct_Native,
                 Models.Policy.Local_Standard, "F32", 1, True);
      Emit_Item ("ada.transformer.spam-q8", Models.Adapter.Direct_Native,
                 Models.Policy.Local_Standard, "Q8_0", 4, True);
      Emit_Item ("ada.transformer.spam-q4-shld", Models.Adapter.Direct_Native,
                 Models.Policy.Local_Shielded, "Q4_0", 2, True);
      if Ext_Loaded then
         Emit_Item (Ext_Name, Models.Adapter.LLM_Adapted,
                    Models.Policy.Local_Standard, "GGUF", Ext_MiB, True);
      end if;
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.List_Models_Bind);
   end Encode_Model_List;

   procedure Encode_Catalog_List
     (B          : Type_Bindings;
      Downloaded : Models.Catalog.Downloaded_Map;
      Img        : out CCL.Objects.Image;
      Ok         : out Boolean)
   is
      package Cat renames Models.Catalog;
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.List_Catalog_Bind);
      CCL.Objects.Append (Img, CCL.Objects.Sequence_Cell (Natural (Cat.Entry_Index'Last)), Step);
      for I in Cat.Entry_Index loop
         Append_Prod (Img, 15, Step);
         Append_Str (Img, Cat.Entry_Id (I), Step);
         Append_Str (Img, Cat.Entry_Display_Name (I), Step);
         Append_Str (Img, Cat.Entry_Publisher (I), Step);
         Append_Str (Img, Cat.Entry_Release_Date (I), Step);
         Append_Str (Img, Cat.Entry_License (I), Step);
         Append_Str (Img, Cat.Entry_Tasks (I), Step);
         Append_Str (Img, Cat.Entry_Primary_Task (I), Step);
         Append_Str (Img, Cat.Entry_Summary (I), Step);
         Append_Mode (Img, Cat.Entry_Mode (I), Step);
         Append_Locality (Img, Cat.Entry_Locality (I), Step);
         Append_Str (Img, Cat.Entry_Quant (I), Step);
         Append_Int (Img, Cat.Entry_Size_MiB (I), Step);
         Append_Int (Img, Cat.Entry_Ram_MiB (I), Step);
         Append_Str (Img, Cat.Entry_Pin (I), Step);
         Append_Bool (Img, Downloaded (I), Step);
      end loop;
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.List_Catalog_Bind);
   end Encode_Catalog_List;

   procedure Encode_Adapter_List
     (B   : Type_Bindings;
      Reg : Models.Adapter.Adapter_Registry;
      Img : out CCL.Objects.Image;
      Ok  : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.List_Adapters_Bind);
      CCL.Objects.Append (Img, CCL.Objects.Sequence_Cell (Reg.Count), Step);
      for I in 1 .. Reg.Count loop
         declare
            R : Models.Adapter.Adapter_Recipe renames Reg.Items (I);
         begin
            Append_Prod (Img, 5, Step);
            Append_Str (Img, R.Interface_Name (1 .. R.Interface_Len), Step);
            Append_Str (Img, R.Model_Hint (1 .. R.Model_Hint_Len), Step);
            Append_Bool (Img, R.Projection = Models.Adapter.Proj_Constrained_Enum, Step);
            Append_Int (Img, R.Variant_Count, Step);
            Append_Bool (Img, R.Channel = Models.Policy.Closed_Narrow, Step);
         end;
      end loop;
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.List_Adapters_Bind);
   end Encode_Adapter_List;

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
      Ok              : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;

      procedure Emit_Row
        (Iface : String;
         Prov  : String;
         Mode  : Models.Adapter.Binding_Mode;
         Loc   : Models.Policy.Locality;
         Pers  : Boolean)
      is
      begin
         Append_Prod (Img, 5, Step);
         Append_Str (Img, Iface, Step);
         Append_Str (Img, Prov, Step);
         Append_Mode (Img, Mode, Step);
         Append_Locality (Img, Loc, Step);
         Append_Bool (Img, Pers, Step);
      end Emit_Row;
   begin
      Img := CCL.Objects.Empty (B.List_Bindings_Bind);
      CCL.Objects.Append (Img, CCL.Objects.Sequence_Cell (4), Step);
      Emit_Row ("com.cubit-os.model.email-spam-classifier@1",
                Spam_Provider, Spam_Mode, Spam_Loc, Spam_Persisted);
      Emit_Row ("com.cubit-os.model.email-urgency@1",
                Urg_Provider, Models.Adapter.LLM_Adapted, Models.Policy.Local_Standard, False);
      Emit_Row ("com.cubit-os.model.text-summarizer@1",
                Summ_Provider, Models.Adapter.LLM_Adapted, Summ_Loc, Summ_Persisted);
      Emit_Row ("com.cubit-os.model.generate@1",
                Gen_Provider, Models.Adapter.LLM_Adapted, Models.Policy.Local_Standard, False);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.List_Bindings_Bind);
   end Encode_Bindings_List;

   procedure Encode_Open_Result
     (B      : Type_Bindings;
      Opened : Boolean;
      Alias  : String;
      Iface  : String;
      Detail : String;
      Img    : out CCL.Objects.Image;
      Ok     : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.Open_Result_Bind);
      Append_Prod (Img, 4, Step);
      Append_Bool (Img, Opened, Step);
      Append_Str (Img, Alias, Step);
      Append_Str (Img, Iface, Step);
      Append_Str (Img, Detail, Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Open_Result_Bind);
   end Encode_Open_Result;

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
      Ok           : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.Load_Result_Bind);
      Append_Prod (Img, 13, Step);
      Append_Bool (Img, Loaded, Step);
      Append_Str (Img, Name, Step);
      Append_Int64 (Img, Integer_64 (Bytes), Step);
      Append_Str (Img, Arch, Step);
      Append_Int (Img, Layers, Step);
      Append_Int (Img, Dim, Step);
      Append_Int (Img, Vocab, Step);
      Append_Str (Img, Sha256, Step);
      Append_Bool (Img, Pin_Verified, Step);
      Append_Bool (Img, Read_Only, Step);
      Append_Int (Img, Threads, Step);
      Append_Int (Img, Elapsed_Ms, Step);
      Append_Str (Img, Detail, Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Load_Result_Bind);
   end Encode_Load_Result;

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
      Ok         : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Img := CCL.Objects.Empty (B.Text_Result_Bind);
      Append_Prod (Img, 8, Step);
      Append_Bool (Img, Succeeded, Step);
      Append_Mode (Img, Mode, Step);
      Append_Str (Img, Adapter, Step);
      Append_Int (Img, Tokens, Step);
      Append_Int (Img, Elapsed_Ms, Step);
      Append_Bool (Img, Zeroized, Step);
      Append_Str (Img, Text, Step);
      Append_Str (Img, Detail, Step);
      Ok := Step = CCL.Objects.Added and then CCL.Objects.Validate (Img, B.Text_Result_Bind);
   end Encode_Text_Result;

end Models_IPC_Codec;
