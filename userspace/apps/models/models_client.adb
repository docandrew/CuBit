------------------------------------------------------------------------------
--  CuBit models.app — Strongly-Typed CCL.Objects Client for models.svc
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Interface_Sources;
with CCL.IPC.Descriptors;
with CCL.IPC.Models_Contract;
with CCL.IPC.Wire;
with CCL.Types;
with CuBit.Handles.IPC;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;

package body Models_Client is
   package H     renames CuBit.Handles;
   package HIPC  renames CuBit.Handles.IPC;
   package MC    renames CCL.IPC.Models_Contract;
   package Views renames CCL.Objects.Views;
   package Wire  renames CCL.IPC.Wire;

   use type CCL.Objects.Build_Result;
   use type CCL.Objects.Schema_Key;
   use type CCL.Types.Type_Reference;
   use type HIPC.Carried_Kind;
   use type Wire.Payload_Kind;
   use type Wire.Reply_Status;

   CALL_TIMEOUT_MS : constant Unsigned_64 := 60_000;

   Loan_Buf    : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Req_Env     : Wire.Request_Envelope;
   Rep_Env     : Wire.Reply_Envelope;
   Pre_Req_Env : Wire.Request_Envelope;
   Pre_Rep_Env : Wire.Reply_Envelope;

   procedure Set_Str (Dst : out Bounded_Str; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Max_Str);
   begin
      Dst.Data := [others => ' '];
      if N > 0 then
         Dst.Data (1 .. N) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst.Len := N;
   end Set_Str;

   procedure Set_Txt (Dst : out Bounded_Text; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Max_Txt);
   begin
      Dst.Data := [others => ' '];
      if N > 0 then
         Dst.Data (1 .. N) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst.Len := N;
   end Set_Txt;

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

   procedure Clear_Req (Op : Positive; Kind : Wire.Payload_Kind) is
   begin
      Req_Env.Op          := Unsigned_16 (Op);
      Req_Env.Arg_Kind    := Kind;
      Req_Env.Text_Length := 0;
      Req_Env.Arg_Schema  := CCL.Objects.No_Schema;
   end Clear_Req;

   procedure Round_Trip
     (Target : H.Endpoint;
      Ok     : out Boolean)
   is
      Msg     : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Rep_Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Loan_Ok : Boolean := True;
      Call_Ok : Boolean := False;
      Now_Ms  : Unsigned_64;
   begin
      Rep_Env.Status      := Wire.Reply_Status'Last;
      Rep_Env.Result_Kind := Wire.None_Payload;
      Rep_Env.Text_Length := 0;
      Ok                  := False;
      if not H.Valid (Target) then
         return;
      end if;

      if not CuBit.Memory_Loans.Ready (Loan_Buf) then
         CuBit.Memory_Loans.Create_Mapped (Wire.Loan_Pages, Loan_Buf, Loan_Ok);
      end if;
      if not Loan_Ok then
         return;
      end if;

      declare
         Req_View : Wire.Request_Envelope with Import, Address => Loan_Buf.Base;
      begin
         Req_View := Req_Env;
      end;

      Msg.tag :=
        (label => CuBit.Protocols.CCL_IPC_LABEL, length => 1,
         protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := CuBit.Protocols.CCL_IPC_VERSION;

      Now_Ms := CuBit.Monotonic.Milliseconds;
      CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Item     => Loan_Buf,
         Writable => True,
         Request  => Msg,
         Reply    => Rep_Msg,
         OK       => Call_Ok,
         Deadline => (if Now_Ms <= Unsigned_64'Last - CALL_TIMEOUT_MS
                      then Now_Ms + CALL_TIMEOUT_MS else Unsigned_64'Last));
      CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);

      if not Call_Ok or else Rep_Msg.tag.label /= 16#F000# then
         return;
      end if;

      declare
         Rep_View : Wire.Reply_Envelope with Import, Address => Loan_Buf.Base;
      begin
         Rep_Env := Rep_View;
      end;
      Ok := (Rep_Env.Status = Wire.Reply_Ok);
   end Round_Trip;

   procedure Ensure_Scoped_Endpoint
     (Control_EP : H.Endpoint;
      Iface_Id   : Unsigned_64;
      Slot_EP    : in out H.Endpoint)
   is
      Msg     : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Carried : HIPC.Carried;
      Tag     : CuBit.Messages.MessageTag;
      Now_Ms  : Unsigned_64;
   begin
      if H.Valid (Slot_EP) or else not H.Valid (Control_EP) then
         return;
      end if;

      Msg.tag :=
        (label => MC.MODELS_OPEN_INTERFACE_LABEL, length => 1,
         protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Iface_Id;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Tag := HIPC.Call_Accepting
        (Target   => Control_EP,
         Msg      => Msg,
         Deadline => (if Now_Ms <= Unsigned_64'Last - 5_000
                      then Now_Ms + 5_000 else Unsigned_64'Last),
         Received => Carried);
      if Tag.label /= 16#F000# or else Carried.Kind /= HIPC.Present then
         return;
      end if;
      declare
         Acc : constant HIPC.Accepted_Endpoint := HIPC.Accept_Endpoint (Carried);
      begin
         if Acc.OK and then H.Valid (Acc.Value) then
            Slot_EP := Acc.Value;
         else
            declare
               Ignore_C : constant HIPC.Close_Result := HIPC.Close (Carried);
               pragma Unreferenced (Ignore_C);
            begin
               null;
            end;
         end if;
      end;
   end Ensure_Scoped_Endpoint;

   function Decode_Mode (Alt : CCL.Types.Component_Count) return Models.Adapter.Binding_Mode is
     (if Alt = 2 then Models.Adapter.LLM_Adapted else Models.Adapter.Direct_Native);

   function Decode_Loc (Alt : CCL.Types.Component_Count) return Models.Policy.Locality is
     (case Alt is
         when 1      => Models.Policy.Local_Shielded,
         when 2      => Models.Policy.Local_Standard,
         when 3      => Models.Policy.Remote_LAN,
         when 4      => Models.Policy.Remote_Cloud,
         when others => Models.Policy.Local_Standard);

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

   procedure Init
     (C          : in out Client_State;
      Control_EP : CuBit.Handles.Endpoint;
      Ok         : out Boolean)
   is
      Types : CCL.Types.Registry;
      Step  : Boolean := False;
   begin
      C.Ready      := False;
      C.Control_EP := Control_EP;
      Ok           := False;

      CCL.Interface_Sources.Declare_Types (MC.ALL_TYPES, Types, Step);
      if not Step then return; end if;

      Bind_Spec (Types, "Model_Status", C.Model_Status_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Model_Info>", C.List_Models_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Catalog_Entry>", C.List_Catalog_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Adapter_Info>", C.List_Adapters_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "List<Active_Binding>", C.List_Bindings_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Slot_Binding", C.Slot_Binding_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Bind_Result", C.Bind_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Load_Result", C.Load_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Policy_Probe_Request", C.Policy_Probe_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Admission", C.Admission_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Email_Sample", C.Email_Sample_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Spam_Result", C.Spam_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Urgency_Result", C.Urgency_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Generate_Request", C.Generate_Req_Bind, Step);
      if not Step then return; end if;
      Bind_Spec (Types, "Text_Result", C.Text_Result_Bind, Step);
      if not Step then return; end if;

      C.Ready := True;
      Ok      := True;
   end Init;

   procedure Fetch_Status (C : in out Client_State; Info : out Status_Info) is
      Ok, Cap_Ok : Boolean := False;
      R : Views.Cursor;
   begin
      Info := (others => <>);
      if not C.Ready or else not H.Valid (C.Control_EP) then
         return;
      end if;
      Clear_Req (1, Wire.None_Payload);
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         return;
      end if;
      Views.Capture (C.Snap, C.Model_Status_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then
         return;
      end if;
      R := Views.Root (C.Snap);
      Info.Valid          := True;
      Info.Ready          := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 1)).First /= 0;
      Info.Verified_GGUFs := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 2)).First);
      Set_Str (Info.Spam_Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 3)));
      Info.Spam_Mode      := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 4)));
      Set_Str (Info.Summ_Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 5)));
      Info.Ext_Loaded     := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First /= 0;
      Set_Str (Info.Ext_Model, Views.Text (C.Snap, Views.Field (C.Snap, R, 7)));
      Info.Pool_Hits      := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 8)).First);
      Info.Pool_Misses    := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 9)).First);
      Info.Zeroizes       := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 10)).First);
      Info.Denials        := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 11)).First);
   end Fetch_Status;

   procedure Fetch_Models (C : in out Client_State; Items : out Model_List; Count : out Natural) is
      Ok, Cap_Ok : Boolean := False;
      R, Cur : Views.Cursor;
   begin
      Items := [others => (others => <>)];
      Count := 0;
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;
      Clear_Req (2, Wire.None_Payload);
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then return; end if;
      Views.Capture (C.Snap, C.List_Models_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R   := Views.Root (C.Snap);
      Cur := Views.First_Element (C.Snap, R);
      while Views.Is_Valid (C.Snap, Cur) and then Count < Items'Last loop
         Count := Count + 1;
         Set_Str (Items (Count).Name, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 1)));
         Items (Count).Mode      := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, Cur, 2)));
         Items (Count).Locality  := Decode_Loc (Views.Alternative (C.Snap, Views.Field (C.Snap, Cur, 3)));
         Set_Str (Items (Count).Quant, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 4)));
         Items (Count).Ram_MiB   := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 5)).First);
         Items (Count).Read_Only := Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 6)).First /= 0;
         Cur := Views.Next_Element (C.Snap, R, Cur);
      end loop;
   end Fetch_Models;

   procedure Fetch_Catalog (C : in out Client_State; Items : out Catalog_List; Count : out Natural) is
      Ok, Cap_Ok : Boolean := False;
      R, Cur : Views.Cursor;
   begin
      Items := [others => (others => <>)];
      Count := 0;
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;
      Clear_Req (3, Wire.None_Payload);
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then return; end if;
      Views.Capture (C.Snap, C.List_Catalog_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R   := Views.Root (C.Snap);
      Cur := Views.First_Element (C.Snap, R);
      while Views.Is_Valid (C.Snap, Cur) and then Count < Items'Last loop
         Count := Count + 1;
         Set_Str  (Items (Count).Id,           Views.Text (C.Snap, Views.Field (C.Snap, Cur, 1)));
         Set_Str  (Items (Count).Display_Name, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 2)));
         Set_Str  (Items (Count).Publisher,    Views.Text (C.Snap, Views.Field (C.Snap, Cur, 3)));
         Set_Str  (Items (Count).Release_Date, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 4)));
         Set_Str  (Items (Count).License,      Views.Text (C.Snap, Views.Field (C.Snap, Cur, 5)));
         Set_Str  (Items (Count).Tasks,        Views.Text (C.Snap, Views.Field (C.Snap, Cur, 6)));
         Set_Str  (Items (Count).Primary_Task, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 7)));
         Set_Txt  (Items (Count).Summary,      Views.Text (C.Snap, Views.Field (C.Snap, Cur, 8)));
         Items (Count).Mode     := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, Cur, 9)));
         Items (Count).Locality := Decode_Loc  (Views.Alternative (C.Snap, Views.Field (C.Snap, Cur, 10)));
         Set_Str  (Items (Count).Quant,        Views.Text (C.Snap, Views.Field (C.Snap, Cur, 11)));
         Items (Count).Size_MiB := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 12)).First);
         Items (Count).Ram_MiB  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 13)).First);
         Set_Str  (Items (Count).Pin,          Views.Text (C.Snap, Views.Field (C.Snap, Cur, 14)));
         Items (Count).Downloaded := Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 15)).First /= 0;
         Cur := Views.Next_Element (C.Snap, R, Cur);
      end loop;
   end Fetch_Catalog;

   procedure Fetch_Adapters (C : in out Client_State; Items : out Adapter_List; Count : out Natural) is
      Ok, Cap_Ok : Boolean := False;
      R, Cur : Views.Cursor;
   begin
      Items := [others => (others => <>)];
      Count := 0;
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;
      Clear_Req (4, Wire.None_Payload);
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then return; end if;
      Views.Capture (C.Snap, C.List_Adapters_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R   := Views.Root (C.Snap);
      Cur := Views.First_Element (C.Snap, R);
      while Views.Is_Valid (C.Snap, Cur) and then Count < Items'Last loop
         Count := Count + 1;
         Set_Str (Items (Count).Iface, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 1)));
         Set_Str (Items (Count).Model_Hint, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 2)));
         Items (Count).Constrained_Enum := Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 3)).First /= 0;
         Items (Count).Variants         := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 4)).First);
         Items (Count).Closed_Narrow    := Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 5)).First /= 0;
         Cur := Views.Next_Element (C.Snap, R, Cur);
      end loop;
   end Fetch_Adapters;

   procedure Fetch_Bindings (C : in out Client_State; Items : out Binding_List; Count : out Natural) is
      Ok, Cap_Ok : Boolean := False;
      R, Cur : Views.Cursor;
   begin
      Items := [others => (others => <>)];
      Count := 0;
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;
      Clear_Req (5, Wire.None_Payload);
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then return; end if;
      Views.Capture (C.Snap, C.List_Bindings_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R   := Views.Root (C.Snap);
      Cur := Views.First_Element (C.Snap, R);
      while Views.Is_Valid (C.Snap, Cur) and then Count < Items'Last loop
         Count := Count + 1;
         Set_Str (Items (Count).Iface, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 1)));
         Set_Str (Items (Count).Provider, Views.Text (C.Snap, Views.Field (C.Snap, Cur, 2)));
         Items (Count).Mode      := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, Cur, 3)));
         Items (Count).Locality  := Decode_Loc (Views.Alternative (C.Snap, Views.Field (C.Snap, Cur, 4)));
         Items (Count).Persisted := Views.Scalar (C.Snap, Views.Field (C.Snap, Cur, 5)).First /= 0;
         Cur := Views.Next_Element (C.Snap, R, Cur);
      end loop;
   end Fetch_Bindings;

   procedure Bind_Slot
     (C        : in out Client_State;
      Slot     : String;
      Provider : String;
      Res      : out Bind_Reply)
   is
      Step   : CCL.Objects.Build_Result := CCL.Objects.Added;
      Ok, Cap_Ok : Boolean := False;
      R : Views.Cursor;
   begin
      Res := (others => <>);
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;

      C.Work_Img := CCL.Objects.Empty (C.Slot_Binding_Bind);
      CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (2), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Slot, Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Provider, Step); end if;
      if Step /= CCL.Objects.Added or else not CCL.Objects.Validate (C.Work_Img, C.Slot_Binding_Bind) then
         return;
      end if;

      Clear_Req (6, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Slot_Binding_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then return; end if;
      Views.Capture (C.Snap, C.Bind_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;

      R := Views.Root (C.Snap);
      Res.Ok        := True;
      Res.Bound     := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 1)).First /= 0;
      Res.Persisted := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 2)).First /= 0;
      Set_Str (Res.Slot, Views.Text (C.Snap, Views.Field (C.Snap, R, 3)));
      Set_Str (Res.Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Res.Mode      := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 5)));
      Set_Str (Res.Detail, Views.Text (C.Snap, Views.Field (C.Snap, R, 6)));
   end Bind_Slot;

   procedure Load_GGUF
     (C        : in out Client_State;
      Filename : String;
      Res      : out Load_Reply)
   is
      N : constant Natural := Natural'Min (Filename'Length, 128);
      Ok, Cap_Ok : Boolean := False;
      R : Views.Cursor;
   begin
      Res := (others => <>);
      if not C.Ready or else not H.Valid (C.Control_EP) or else N = 0 then return; end if;

      Clear_Req (7, Wire.Text_Payload);
      Req_Env.Text_Length := N;
      Req_Env.Text_Arg (1 .. N) := Filename (Filename'First .. Filename'First + N - 1);
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         Set_Str (Res.Detail, "IPC call failed");
         return;
      end if;
      Views.Capture (C.Snap, C.Load_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;

      R := Views.Root (C.Snap);
      Res.Ok           := True;
      Res.Loaded       := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 1)).First /= 0;
      Set_Str (Res.Name, Views.Text (C.Snap, Views.Field (C.Snap, R, 2)));
      Res.Bytes        := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 3)).First);
      Set_Str (Res.Arch, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Res.Layers       := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 5)).First);
      Res.Dim          := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First);
      Res.Vocab        := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 7)).First);
      Set_Str (Res.Sha256, Views.Text (C.Snap, Views.Field (C.Snap, R, 8)));
      Res.Pin_Verified := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 9)).First /= 0;
      Res.Read_Only    := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 10)).First /= 0;
      Res.Threads      := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 11)).First);
      Res.Elapsed_Ms   := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 12)).First);
      Set_Str (Res.Detail, Views.Text (C.Snap, Views.Field (C.Snap, R, 13)));
   end Load_GGUF;

   procedure Probe_Policy
     (C          : in out Client_State;
      Shielded   : Boolean;
      Net_Ok     : Boolean;
      For_Tool   : Boolean;
      Target_Loc : Models.Policy.Locality;
      Open_Text  : Boolean;
      Ok         : out Boolean;
      Verdict    : out Models.Policy.Admission_Verdict)
   is
      Step   : CCL.Objects.Build_Result := CCL.Objects.Added;
      Cap_Ok : Boolean := False;
      Alt    : CCL.Types.Component_Count;
   begin
      Ok      := False;
      Verdict := Models.Policy.Deny_Inactive_Provider;
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;

      C.Work_Img := CCL.Objects.Empty (C.Policy_Probe_Bind);
      CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (5), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (Shielded), Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (Net_Ok), Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (For_Tool), Step); end if;
      Append_Enum (C.Work_Img, CCL.Types.Component_Index (Models.Policy.Locality'Pos (Target_Loc) + 1), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (Open_Text), Step); end if;
      if Step /= CCL.Objects.Added or else not CCL.Objects.Validate (C.Work_Img, C.Policy_Probe_Bind) then
         return;
      end if;

      Clear_Req (8, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Policy_Probe_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Round_Trip (C.Control_EP, Ok);
      if not Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then Ok := False; return; end if;
      Views.Capture (C.Snap, C.Admission_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then Ok := False; return; end if;
      Alt := Views.Alternative (C.Snap, Views.Root (C.Snap));
      if Alt in 1 .. Models.Policy.Admission_Verdict'Pos (Models.Policy.Admission_Verdict'Last) + 1 then
         Verdict := Models.Policy.Admission_Verdict'Val (Alt - 1);
         Ok := True;
      else
         Ok := False;
      end if;
   end Probe_Policy;

   procedure Build_Email_Image
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Ok      : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      C.Work_Img := CCL.Objects.Empty (C.Email_Sample_Bind);
      CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (3), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Subject, Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (2), Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Local, Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Domain, Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Body_S, Step); end if;
      Ok := (Step = CCL.Objects.Added) and then CCL.Objects.Validate (C.Work_Img, C.Email_Sample_Bind);
   end Build_Email_Image;

   procedure Classify_Email
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Res     : out Spam_Reply)
   is
      Build_Ok, Call_Ok, Cap_Ok : Boolean := False;
      R : Views.Cursor;
   begin
      Res := (others => <>);
      if not C.Ready then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_EMAIL_SPAM, C.Spam_EP);
      if not H.Valid (C.Spam_EP) then
         Set_Str (Res.Detail, "could not mint email-spam-classifier capability");
         return;
      end if;
      Build_Email_Image (C, Subject, Local, Domain, Body_S, Build_Ok);
      if not Build_Ok then return; end if;

      Clear_Req (1, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Email_Sample_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Round_Trip (C.Spam_EP, Call_Ok);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         if Rep_Env.Text_Length > 0 then
            Set_Str (Res.Detail, Rep_Env.Text_Result (1 .. Rep_Env.Text_Length));
         else
            Set_Str (Res.Detail, "classify failed");
         end if;
         return;
      end if;
      Views.Capture (C.Snap, C.Spam_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;

      R := Views.Root (C.Snap);
      Res.Ok          := True;
      Res.Verdict     := (if Views.Alternative (C.Snap, Views.Field (C.Snap, R, 1)) = 1
                          then Models.Probably_Spam else Models.Probably_Not_Spam);
      Res.Confidence  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 2)).First);
      Res.Mode        := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 3)));
      Set_Str (Res.Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Set_Str (Res.Adapter, Views.Text (C.Snap, Views.Field (C.Snap, R, 5)));
      Res.Rows_Scored := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First);
      Res.Vocab_Size  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 7)).First);
      Res.Elapsed_Ms  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 8)).First);
      Res.Domain_Slot := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 9)).First);
      Res.Zeroized    := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 10)).First /= 0;
   end Classify_Email;

   procedure Classify_Urgency
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Res     : out Urgency_Reply)
   is
      Build_Ok, Call_Ok, Cap_Ok : Boolean := False;
      R : Views.Cursor;
      Alt : CCL.Types.Component_Count;
   begin
      Res := (others => <>);
      if not C.Ready then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_EMAIL_URGENCY, C.Urgency_EP);
      if not H.Valid (C.Urgency_EP) then
         Set_Str (Res.Detail, "could not mint email-urgency capability");
         return;
      end if;
      Build_Email_Image (C, Subject, Local, Domain, Body_S, Build_Ok);
      if not Build_Ok then return; end if;

      Clear_Req (1, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Email_Sample_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Round_Trip (C.Urgency_EP, Call_Ok);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         if Rep_Env.Text_Length > 0 then
            Set_Str (Res.Detail, Rep_Env.Text_Result (1 .. Rep_Env.Text_Length));
         else
            Set_Str (Res.Detail, "urgency failed (load a GGUF first)");
         end if;
         return;
      end if;
      Views.Capture (C.Snap, C.Urgency_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;

      R := Views.Root (C.Snap);
      Alt := Views.Alternative (C.Snap, Views.Field (C.Snap, R, 1));
      Res.Ok          := True;
      Res.Urgency_Idx := (if Alt in 1 .. 3 then Positive (Alt) else 2);
      Res.Confidence  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 2)).First);
      Res.Mode        := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 3)));
      Set_Str (Res.Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Set_Str (Res.Adapter, Views.Text (C.Snap, Views.Field (C.Snap, R, 5)));
      Res.Rows_Scored := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First);
      Res.Vocab_Size  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 7)).First);
      Res.Elapsed_Ms  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 8)).First);
      Res.Domain_Slot := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 9)).First);
      Res.Zeroized    := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 10)).First /= 0;
   end Classify_Urgency;

   procedure Decode_Text_Reply (C : in out Client_State; Res : out Text_Reply) is
      Cap_Ok : Boolean := False;
      R : Views.Cursor;
   begin
      Res := (others => <>);
      Views.Capture (C.Snap, C.Text_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R := Views.Root (C.Snap);
      Res.Ok         := True;
      Res.Succeeded  := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 1)).First /= 0;
      Res.Mode       := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 2)));
      Set_Str (Res.Adapter, Views.Text (C.Snap, Views.Field (C.Snap, R, 3)));
      Res.Tokens     := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 4)).First);
      Res.Elapsed_Ms := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 5)).First);
      Res.Zeroized   := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First /= 0;
      Set_Txt (Res.Text, Views.Text (C.Snap, Views.Field (C.Snap, R, 7)));
      Set_Str (Res.Detail, Views.Text (C.Snap, Views.Field (C.Snap, R, 8)));
   end Decode_Text_Reply;

   procedure Summarize_Text
     (C    : in out Client_State;
      Text : String;
      Res  : out Text_Reply)
   is
      N : constant Natural := Natural'Min (Text'Length, 512);
      Call_Ok : Boolean := False;
   begin
      Res := (others => <>);
      if not C.Ready or else N = 0 then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_TEXT_SUMMARIZER, C.Summarize_EP);
      if not H.Valid (C.Summarize_EP) then
         Set_Str (Res.Detail, "could not mint text-summarizer capability");
         return;
      end if;
      Clear_Req (1, Wire.Text_Payload);
      Req_Env.Text_Length := N;
      Req_Env.Text_Arg (1 .. N) := Text (Text'First .. Text'First + N - 1);
      Round_Trip (C.Summarize_EP, Call_Ok);
      if Call_Ok and then Rep_Env.Result_Kind = Wire.Object_Payload then
         Decode_Text_Reply (C, Res);
      else
         Set_Str (Res.Detail, "summarize failed");
      end if;
   end Summarize_Text;

   procedure Generate_Text
     (C      : in out Client_State;
      Loc    : Models.Policy.Locality;
      Prompt : String;
      Res    : out Text_Reply)
   is
      Step    : CCL.Objects.Build_Result := CCL.Objects.Added;
      Call_Ok : Boolean := False;
   begin
      Res := (others => <>);
      if not C.Ready then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_GENERATE, C.Generate_EP);
      if not H.Valid (C.Generate_EP) then
         Set_Str (Res.Detail, "could not mint generate capability");
         return;
      end if;

      C.Work_Img := CCL.Objects.Empty (C.Generate_Req_Bind);
      CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (2), Step);
      Append_Enum (C.Work_Img, CCL.Types.Component_Index (Models.Policy.Locality'Pos (Loc) + 1), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Prompt, Step); end if;
      if Step /= CCL.Objects.Added or else not CCL.Objects.Validate (C.Work_Img, C.Generate_Req_Bind) then
         return;
      end if;

      Clear_Req (1, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Generate_Req_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Round_Trip (C.Generate_EP, Call_Ok);
      if Call_Ok and then Rep_Env.Result_Kind = Wire.Object_Payload then
         Decode_Text_Reply (C, Res);
      else
         Set_Str (Res.Detail, "generate failed");
      end if;
   end Generate_Text;

   procedure Round_Trip_Pair
     (Target : H.Endpoint;
      Req    : Wire.Request_Envelope;
      Rep    : out Wire.Reply_Envelope;
      Ok     : out Boolean);
   pragma Unreferenced (Round_Trip_Pair);

   procedure Round_Trip_Pair
     (Target : H.Endpoint;
      Req    : Wire.Request_Envelope;
      Rep    : out Wire.Reply_Envelope;
      Ok     : out Boolean)
   is
   begin
      pragma Unreferenced (Target, Req);
      Rep.Status := Wire.Reply_Status'Last;
      Ok := False;
   end Round_Trip_Pair;

   procedure Round_Trip_Pre (Target : H.Endpoint; Ok : out Boolean) is
      Msg     : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Rep_Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Loan_Ok : Boolean := True;
      Call_Ok : Boolean := False;
      Now_Ms  : Unsigned_64;
   begin
      Pre_Rep_Env.Status      := Wire.Reply_Status'Last;
      Pre_Rep_Env.Result_Kind := Wire.None_Payload;
      Pre_Rep_Env.Text_Length := 0;
      Ok                      := False;
      if not H.Valid (Target) then return; end if;

      if not CuBit.Memory_Loans.Ready (Loan_Buf) then
         CuBit.Memory_Loans.Create_Mapped (Wire.Loan_Pages, Loan_Buf, Loan_Ok);
      end if;
      if not Loan_Ok then return; end if;

      declare
         Req_View : Wire.Request_Envelope with Import, Address => Loan_Buf.Base;
      begin
         Req_View := Pre_Req_Env;
      end;

      Msg.tag :=
        (label => CuBit.Protocols.CCL_IPC_LABEL, length => 1,
         protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := CuBit.Protocols.CCL_IPC_VERSION;

      Now_Ms := CuBit.Monotonic.Milliseconds;
      CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Item     => Loan_Buf,
         Writable => True,
         Request  => Msg,
         Reply    => Rep_Msg,
         OK       => Call_Ok,
         Deadline => (if Now_Ms <= Unsigned_64'Last - CALL_TIMEOUT_MS
                      then Now_Ms + CALL_TIMEOUT_MS else Unsigned_64'Last));
      CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);

      if not Call_Ok or else Rep_Msg.tag.label /= 16#F000# then return; end if;

      declare
         Rep_View : Wire.Reply_Envelope with Import, Address => Loan_Buf.Base;
      begin
         Pre_Rep_Env := Rep_View;
      end;
      Ok := (Pre_Rep_Env.Status = Wire.Reply_Ok);
   end Round_Trip_Pre;

   procedure Prepare_Pre_Load_GGUF (Filename : String) is
      N : constant Natural := Natural'Min (Filename'Length, 128);
   begin
      Pre_Req_Env.Op          := 7;
      Pre_Req_Env.Arg_Kind    := Wire.Text_Payload;
      Pre_Req_Env.Text_Length := N;
      Pre_Req_Env.Arg_Schema  := CCL.Objects.No_Schema;
      if N > 0 then
         Pre_Req_Env.Text_Arg (1 .. N) := Filename (Filename'First .. Filename'First + N - 1);
      end if;
   end Prepare_Pre_Load_GGUF;

   procedure Prepare_Bind
     (C        : in out Client_State;
      Slot     : String;
      Provider : String;
      Target   : out CuBit.Handles.Endpoint;
      Ok       : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Target := C.Control_EP;
      Ok := False;
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;
      C.Work_Img := CCL.Objects.Empty (C.Slot_Binding_Bind);
      CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (2), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Slot, Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Provider, Step); end if;
      if Step /= CCL.Objects.Added or else not CCL.Objects.Validate (C.Work_Img, C.Slot_Binding_Bind) then
         return;
      end if;
      Clear_Req (6, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Slot_Binding_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Ok := True;
   end Prepare_Bind;

   procedure Prepare_Load_GGUF
     (C        : in out Client_State;
      Filename : String;
      Target   : out CuBit.Handles.Endpoint;
      Ok       : out Boolean)
   is
      N : constant Natural := Natural'Min (Filename'Length, 128);
   begin
      Target := C.Control_EP;
      Ok := False;
      if not C.Ready or else not H.Valid (C.Control_EP) or else N = 0 then return; end if;
      Clear_Req (7, Wire.Text_Payload);
      Req_Env.Text_Length := N;
      Req_Env.Text_Arg (1 .. N) := Filename (Filename'First .. Filename'First + N - 1);
      Ok := True;
   end Prepare_Load_GGUF;

   procedure Prepare_Probe_Policy
     (C          : in out Client_State;
      Shielded   : Boolean;
      Net_Ok     : Boolean;
      For_Tool   : Boolean;
      Target_Loc : Models.Policy.Locality;
      Open_Text  : Boolean;
      Target     : out CuBit.Handles.Endpoint;
      Ok         : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Target := C.Control_EP;
      Ok := False;
      if not C.Ready or else not H.Valid (C.Control_EP) then return; end if;
      C.Work_Img := CCL.Objects.Empty (C.Policy_Probe_Bind);
      CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (5), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (Shielded), Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (Net_Ok), Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (For_Tool), Step); end if;
      Append_Enum (C.Work_Img, CCL.Types.Component_Index (Models.Policy.Locality'Pos (Target_Loc) + 1), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append (C.Work_Img, CCL.Objects.Boolean_Cell (Open_Text), Step); end if;
      if Step /= CCL.Objects.Added or else not CCL.Objects.Validate (C.Work_Img, C.Policy_Probe_Bind) then
         return;
      end if;
      Clear_Req (8, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Policy_Probe_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Ok := True;
   end Prepare_Probe_Policy;

   procedure Prepare_Classify_Email
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Target  : out CuBit.Handles.Endpoint;
      Ok      : out Boolean)
   is
      Build_Ok : Boolean := False;
   begin
      Target := H.No_Endpoint;
      Ok := False;
      if not C.Ready then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_EMAIL_SPAM, C.Spam_EP);
      if not H.Valid (C.Spam_EP) then return; end if;
      Build_Email_Image (C, Subject, Local, Domain, Body_S, Build_Ok);
      if not Build_Ok then return; end if;
      Clear_Req (1, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Email_Sample_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Target := C.Spam_EP;
      Ok := True;
   end Prepare_Classify_Email;

   procedure Prepare_Classify_Urgency
     (C       : in out Client_State;
      Subject : String;
      Local   : String;
      Domain  : String;
      Body_S  : String;
      Target  : out CuBit.Handles.Endpoint;
      Ok      : out Boolean)
   is
      Build_Ok : Boolean := False;
   begin
      Target := H.No_Endpoint;
      Ok := False;
      if not C.Ready then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_EMAIL_URGENCY, C.Urgency_EP);
      if not H.Valid (C.Urgency_EP) then return; end if;
      Build_Email_Image (C, Subject, Local, Domain, Body_S, Build_Ok);
      if not Build_Ok then return; end if;
      Clear_Req (1, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Email_Sample_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Target := C.Urgency_EP;
      Ok := True;
   end Prepare_Classify_Urgency;

   procedure Prepare_Summarize
     (C      : in out Client_State;
      Text   : String;
      Target : out CuBit.Handles.Endpoint;
      Ok     : out Boolean)
   is
      N : constant Natural := Natural'Min (Text'Length, 512);
   begin
      Target := H.No_Endpoint;
      Ok := False;
      if not C.Ready or else N = 0 then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_TEXT_SUMMARIZER, C.Summarize_EP);
      if not H.Valid (C.Summarize_EP) then return; end if;
      Clear_Req (1, Wire.Text_Payload);
      Req_Env.Text_Length := N;
      Req_Env.Text_Arg (1 .. N) := Text (Text'First .. Text'First + N - 1);
      Target := C.Summarize_EP;
      Ok := True;
   end Prepare_Summarize;

   procedure Prepare_Generate
     (C      : in out Client_State;
      Loc    : Models.Policy.Locality;
      Prompt : String;
      Target : out CuBit.Handles.Endpoint;
      Ok     : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
   begin
      Target := H.No_Endpoint;
      Ok := False;
      if not C.Ready then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_GENERATE, C.Generate_EP);
      if not H.Valid (C.Generate_EP) then return; end if;
      C.Work_Img := CCL.Objects.Empty (C.Generate_Req_Bind);
      CCL.Objects.Append (C.Work_Img, CCL.Objects.Product_Cell (2), Step);
      Append_Enum (C.Work_Img, CCL.Types.Component_Index (Models.Policy.Locality'Pos (Loc) + 1), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (C.Work_Img, Prompt, Step); end if;
      if Step /= CCL.Objects.Added or else not CCL.Objects.Validate (C.Work_Img, C.Generate_Req_Bind) then
         return;
      end if;
      Clear_Req (1, Wire.Object_Payload);
      Req_Env.Arg_Schema := CCL.Objects.Identity (C.Generate_Req_Bind);
      Req_Env.Object_Arg := C.Work_Img;
      Target := C.Generate_EP;
      Ok := True;
   end Prepare_Generate;

   procedure Execute_Prepared_IPC
     (Control_EP : CuBit.Handles.Endpoint;
      Run_Pre    : Boolean;
      Target     : CuBit.Handles.Endpoint;
      Pre_Ok     : out Boolean;
      Main_Ok    : out Boolean)
   is
   begin
      Pre_Ok := False;
      if Run_Pre then
         Round_Trip_Pre (Control_EP, Pre_Ok);
      end if;
      Round_Trip (Target, Main_Ok);
   end Execute_Prepared_IPC;

   procedure Decode_Load_From
     (C       : in out Client_State;
      Env     : Wire.Reply_Envelope;
      Call_Ok : Boolean;
      Res     : out Load_Reply)
   is
      Cap_Ok : Boolean := False;
      R      : Views.Cursor;
   begin
      Res := (others => <>);
      if not Call_Ok or else Env.Result_Kind /= Wire.Object_Payload then
         Set_Str (Res.Detail, "IPC call failed");
         return;
      end if;
      Views.Capture (C.Snap, C.Load_Result_Bind, Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R := Views.Root (C.Snap);
      Res.Ok           := True;
      Res.Loaded       := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 1)).First /= 0;
      Set_Str (Res.Name, Views.Text (C.Snap, Views.Field (C.Snap, R, 2)));
      Res.Bytes        := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 3)).First);
      Set_Str (Res.Arch, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Res.Layers       := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 5)).First);
      Res.Dim          := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First);
      Res.Vocab        := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 7)).First);
      Set_Str (Res.Sha256, Views.Text (C.Snap, Views.Field (C.Snap, R, 8)));
      Res.Pin_Verified := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 9)).First /= 0;
      Res.Read_Only    := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 10)).First /= 0;
      Res.Threads      := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 11)).First);
      Res.Elapsed_Ms   := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 12)).First);
      Set_Str (Res.Detail, Views.Text (C.Snap, Views.Field (C.Snap, R, 13)));
   end Decode_Load_From;

   procedure Finish_Pre_Load (C : in out Client_State; Call_Ok : Boolean; Res : out Load_Reply) is
   begin
      Decode_Load_From (C, Pre_Rep_Env, Call_Ok, Res);
   end Finish_Pre_Load;

   procedure Finish_Load_GGUF (C : in out Client_State; Call_Ok : Boolean; Res : out Load_Reply) is
   begin
      Decode_Load_From (C, Rep_Env, Call_Ok, Res);
   end Finish_Load_GGUF;

   procedure Finish_Bind (C : in out Client_State; Call_Ok : Boolean; Res : out Bind_Reply) is
      Cap_Ok : Boolean := False;
      R      : Views.Cursor;
   begin
      Res := (others => <>);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then return; end if;
      Views.Capture (C.Snap, C.Bind_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R := Views.Root (C.Snap);
      Res.Ok        := True;
      Res.Bound     := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 1)).First /= 0;
      Res.Persisted := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 2)).First /= 0;
      Set_Str (Res.Slot, Views.Text (C.Snap, Views.Field (C.Snap, R, 3)));
      Set_Str (Res.Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Res.Mode      := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 5)));
      Set_Str (Res.Detail, Views.Text (C.Snap, Views.Field (C.Snap, R, 6)));
   end Finish_Bind;

   procedure Finish_Probe_Policy
     (C       : in out Client_State;
      Call_Ok : Boolean;
      Ok      : out Boolean;
      Verdict : out Models.Policy.Admission_Verdict)
   is
      Cap_Ok : Boolean := False;
      Alt    : CCL.Types.Component_Count;
   begin
      Ok := False;
      Verdict := Models.Policy.Deny_Inactive_Provider;
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then return; end if;
      Views.Capture (C.Snap, C.Admission_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      Alt := Views.Alternative (C.Snap, Views.Root (C.Snap));
      if Alt in 1 .. Models.Policy.Admission_Verdict'Pos (Models.Policy.Admission_Verdict'Last) + 1 then
         Verdict := Models.Policy.Admission_Verdict'Val (Alt - 1);
         Ok := True;
      end if;
   end Finish_Probe_Policy;

   procedure Finish_Classify_Email (C : in out Client_State; Call_Ok : Boolean; Res : out Spam_Reply) is
      Cap_Ok : Boolean := False;
      R      : Views.Cursor;
   begin
      Res := (others => <>);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         if Rep_Env.Text_Length > 0 then
            Set_Str (Res.Detail, Rep_Env.Text_Result (1 .. Rep_Env.Text_Length));
         else
            Set_Str (Res.Detail, "classify failed");
         end if;
         return;
      end if;
      Views.Capture (C.Snap, C.Spam_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R := Views.Root (C.Snap);
      Res.Ok          := True;
      Res.Verdict     := (if Views.Alternative (C.Snap, Views.Field (C.Snap, R, 1)) = 1
                          then Models.Probably_Spam else Models.Probably_Not_Spam);
      Res.Confidence  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 2)).First);
      Res.Mode        := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 3)));
      Set_Str (Res.Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Set_Str (Res.Adapter, Views.Text (C.Snap, Views.Field (C.Snap, R, 5)));
      Res.Rows_Scored := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First);
      Res.Vocab_Size  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 7)).First);
      Res.Elapsed_Ms  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 8)).First);
      Res.Domain_Slot := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 9)).First);
      Res.Zeroized    := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 10)).First /= 0;
   end Finish_Classify_Email;

   procedure Finish_Classify_Urgency (C : in out Client_State; Call_Ok : Boolean; Res : out Urgency_Reply) is
      Cap_Ok : Boolean := False;
      R      : Views.Cursor;
      Alt    : CCL.Types.Component_Count;
   begin
      Res := (others => <>);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         if Rep_Env.Text_Length > 0 then
            Set_Str (Res.Detail, Rep_Env.Text_Result (1 .. Rep_Env.Text_Length));
         else
            Set_Str (Res.Detail, "urgency failed");
         end if;
         return;
      end if;
      Views.Capture (C.Snap, C.Urgency_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then return; end if;
      R := Views.Root (C.Snap);
      Alt := Views.Alternative (C.Snap, Views.Field (C.Snap, R, 1));
      Res.Ok          := True;
      Res.Urgency_Idx := (if Alt in 1 .. 3 then Positive (Alt) else 2);
      Res.Confidence  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 2)).First);
      Res.Mode        := Decode_Mode (Views.Alternative (C.Snap, Views.Field (C.Snap, R, 3)));
      Set_Str (Res.Provider, Views.Text (C.Snap, Views.Field (C.Snap, R, 4)));
      Set_Str (Res.Adapter, Views.Text (C.Snap, Views.Field (C.Snap, R, 5)));
      Res.Rows_Scored := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 6)).First);
      Res.Vocab_Size  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 7)).First);
      Res.Elapsed_Ms  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 8)).First);
      Res.Domain_Slot := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, R, 9)).First);
      Res.Zeroized    := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 10)).First /= 0;
   end Finish_Classify_Urgency;

   procedure Finish_Text_Reply (C : in out Client_State; Call_Ok : Boolean; Res : out Text_Reply) is
   begin
      Res := (others => <>);
      if Call_Ok and then Rep_Env.Result_Kind = Wire.Object_Payload then
         Decode_Text_Reply (C, Res);
      else
         Set_Str (Res.Detail, "model request failed");
      end if;
   end Finish_Text_Reply;

end Models_Client;
