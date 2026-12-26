------------------------------------------------------------------------------
--  CuBit models.app — Strongly-Typed CCL.Objects Client for models.svc
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Interface_Sources;
with CCL.IPC.Descriptors;
with CCL.IPC.Wire;
with CCL.Types;
with CuBit.Atomics;
with CuBit.Handles.IPC;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;
with CuBit.UI.App;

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

   CALL_TIMEOUT_MS        : constant Unsigned_64 := 60_000;
   LONG_CALL_TIMEOUT_MS   : constant Unsigned_64 := 300_000;
   STREAM_PULL_TIMEOUT_MS : constant Unsigned_64 := 120_000;

   Loan_Buf    : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Req_Env     : Wire.Request_Envelope;
   Rep_Env     : Wire.Reply_Envelope;

   --  Dedicated 8 KiB streaming loan window & wait-free live stream state.
   Stream_Loan        : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Live_Stream_Target : H.Endpoint := H.No_Endpoint;
   Live_Buf           : String (1 .. Max_Stream) := [others => ' '];
   Live_Len           : aliased Unsigned_32 := 0;
   Live_Tokens        : aliased Unsigned_32 := 0;
   Live_Elapsed_Ms    : aliased Unsigned_32 := 0;
   Live_Chunks        : aliased Unsigned_32 := 0;
   Live_Stream_Id     : aliased Unsigned_64 := 0;
   Live_Stop          : MC.Stream_Stop_Reason := MC.Stop_Error;
   Live_Zeroized      : Boolean := False;
   Live_Cloud         : Boolean := False;
   Live_Detail        : Bounded_Str;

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
     (Target     : H.Endpoint;
      Ok         : out Boolean;
      No_Timeout : Boolean := False)
   is
      Msg      : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Rep_Msg  : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Loan_Ok  : Boolean := True;
      Call_Ok  : Boolean := False;
      Now_Ms   : Unsigned_64;
      Deadline : Unsigned_64;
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

      declare
         Timeout_Ms : constant Unsigned_64 :=
           (if No_Timeout then LONG_CALL_TIMEOUT_MS else CALL_TIMEOUT_MS);
      begin
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Deadline := (if Now_Ms <= Unsigned_64'Last - Timeout_Ms
                      then Now_Ms + Timeout_Ms else Unsigned_64'Last);
      end;

      CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Item     => Loan_Buf,
         Writable => True,
         Request  => Msg,
         Reply    => Rep_Msg,
         OK       => Call_Ok,
         Deadline => Deadline);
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
      Info.GPU_Ready      := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 12)).First /= 0;
      Set_Str (Info.GPU_Backend, Views.Text (C.Snap, Views.Field (C.Snap, R, 13)));
      Set_Str (Info.GPU_Device,  Views.Text (C.Snap, Views.Field (C.Snap, R, 14)));
      Info.GPU_Shield_Exclusive := Views.Scalar (C.Snap, Views.Field (C.Snap, R, 15)).First /= 0;
      declare
         F : constant Views.Cursor := Views.Field (C.Snap, R, 16);
      begin
         Info.Free_Disk_MiB  := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, F, 1)).First);
         Set_Str (Info.Fetch_Stage,  Views.Text (C.Snap, Views.Field (C.Snap, F, 2)));
         Set_Str (Info.Fetch_Model,  Views.Text (C.Snap, Views.Field (C.Snap, F, 3)));
         Info.Fetch_Pct      := Natural'Min (100, Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, F, 4)).First));
         Info.Fetch_Done_MiB := Natural (Views.Scalar (C.Snap, Views.Field (C.Snap, F, 5)).First);
         Set_Str (Info.Fetch_Detail, Views.Text (C.Snap, Views.Field (C.Snap, F, 6)));
      end;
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
      Round_Trip (C.Control_EP, Ok, No_Timeout => True);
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
      Round_Trip (C.Summarize_EP, Call_Ok, No_Timeout => True);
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
      Round_Trip (C.Generate_EP, Call_Ok, No_Timeout => True);
      if Call_Ok and then Rep_Env.Result_Kind = Wire.Object_Payload then
         Decode_Text_Reply (C, Res);
      else
         Set_Str (Res.Detail, "generate failed");
      end if;
   end Generate_Text;

   procedure Reset_Live_Stream is
   begin
      Live_Buf      := [others => ' '];
      Live_Stop     := MC.Stop_Running;
      Live_Zeroized := False;
      Live_Cloud    := False;
      Live_Detail   := (others => <>);
      CuBit.Atomics.Store_Release_32 (Live_Len'Address, 0);
      CuBit.Atomics.Store_Release_32 (Live_Tokens'Address, 0);
      CuBit.Atomics.Store_Release_32 (Live_Elapsed_Ms'Address, 0);
      CuBit.Atomics.Store_Release_32 (Live_Chunks'Address, 0);
      CuBit.Atomics.Store_Release_64 (Live_Stream_Id'Address, 0);
      Live_Stream_Target := H.No_Endpoint;
   end Reset_Live_Stream;

   procedure Run_Stream
     (Target  : H.Endpoint;
      Start_H : MC.Stream_Start_Header;
      Res     : out Stream_Summary)
   is
      Loan_Ok   : Boolean := True;
      Call_Ok   : Boolean := False;
      Msg       : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Rep_Msg   : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag       : CuBit.Messages.MessageTag;
      Stream_Id : Unsigned_64 := 0;
   begin
      Res := (others => <>);
      if not H.Valid (Target) then
         Live_Stop := MC.Stop_Error;
         Set_Str (Live_Detail, "invalid model endpoint");
         Res.Stop_Reason := Live_Stop;
         Res.Detail      := Live_Detail;
         return;
      end if;

      if not CuBit.Memory_Loans.Ready (Stream_Loan) then
         CuBit.Memory_Loans.Create_Mapped (MC.Stream_Window_Pages, Stream_Loan, Loan_Ok);
      end if;
      if not Loan_Ok then
         Live_Stop := MC.Stop_Error;
         Set_Str (Live_Detail, "cannot allocate 8 KiB stream loan");
         Res.Stop_Reason := Live_Stop;
         Res.Detail      := Live_Detail;
         return;
      end if;

      declare
         Hdr_View : MC.Stream_Start_Header with Import, Address => Stream_Loan.Base;
      begin
         Hdr_View := Start_H;
      end;

      Msg.tag :=
        (label => MC.MODELS_STREAM_START_LABEL, length => 2,
         protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Unsigned_64 (MC.MODELS_STREAM_VERSION);
      Msg.words (1) := Unsigned_64 (MC.Stream_Window_Bytes);

      CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Item     => Stream_Loan,
         Writable => True,
         Request  => Msg,
         Reply    => Rep_Msg,
         OK       => Call_Ok,
         Deadline => CuBit.Messages.Deadline_After (CALL_TIMEOUT_MS));

      if not Call_Ok or else Rep_Msg.tag.label /= MC.MODELS_STREAM_REPLY_OK then
         if Call_Ok and then Rep_Msg.tag.label = MC.MODELS_STREAM_REPLY_ERR then
            Live_Stop := MC.Stop_Reason_From_Code (Rep_Msg.words (0));
            declare
               DLen : constant Natural :=
                 Natural (Unsigned_64'Min (Rep_Msg.words (1), Unsigned_64 (Max_Str)));
               Win : array (0 .. MC.Stream_Window_Bytes - 1) of Unsigned_8
                 with Import, Address => Stream_Loan.Base;
               Tmp : String (1 .. Max_Str) := [others => ' '];
            begin
               for I in 1 .. DLen loop
                  Tmp (I) := Character'Val (Win (I - 1));
               end loop;
               if DLen > 0 then
                  Set_Str (Live_Detail, Tmp (1 .. DLen));
               else
                  Set_Str (Live_Detail, MC.Stop_Reason_Name (Live_Stop));
               end if;
            end;
         else
            Live_Stop := MC.Stop_Error;
            Set_Str (Live_Detail, "stream start IPC failed");
         end if;
         CuBit.Memory_Loans.Revoke_Peers (Stream_Loan);
         Res.Stop_Reason := Live_Stop;
         Res.Detail      := Live_Detail;
         return;
      end if;

      Stream_Id := Rep_Msg.words (0);
      Live_Stream_Target := Target;
      CuBit.Atomics.Store_Release_64 (Live_Stream_Id'Address, Stream_Id);
      CuBit.UI.App.Wake_UI;

      loop
         Msg := CuBit.Messages.NULL_MESSAGE;
         Msg.tag :=
           (label => MC.MODELS_STREAM_PULL_LABEL, length => 2,
            protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Stream_Id;
         Msg.words (1) := 0;
         Tag := HIPC.Call
           (Target, Msg, CuBit.Messages.Deadline_After (STREAM_PULL_TIMEOUT_MS));

         if Tag.label = MC.MODELS_STREAM_REPLY_CHUNK then
            declare
               Count : constant Natural :=
                 Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (MC.Stream_Max_Chunk_Bytes)));
               Win : array (0 .. MC.Stream_Window_Bytes - 1) of Unsigned_8
                 with Import, Address => Stream_Loan.Base;
               Cur_Len : Natural :=
                 Natural (CuBit.Atomics.Load_32 (Live_Len'Address, CuBit.Atomics.Relaxed));
               Chunks  : constant Unsigned_32 :=
                 CuBit.Atomics.Load_32 (Live_Chunks'Address, CuBit.Atomics.Relaxed);
            begin
               for I in 0 .. Count - 1 loop
                  exit when Cur_Len >= Max_Stream;
                  Cur_Len := Cur_Len + 1;
                  Live_Buf (Cur_Len) := Character'Val (Win (I));
               end loop;
               CuBit.Atomics.Store_Release_32 (Live_Len'Address, Unsigned_32 (Cur_Len));
               CuBit.Atomics.Store_Release_32 (Live_Tokens'Address, Unsigned_32 (Msg.words (1)));
               CuBit.Atomics.Store_Release_32 (Live_Elapsed_Ms'Address, Unsigned_32 (Msg.words (2)));
               if Count > 0 then
                  CuBit.Atomics.Store_Release_32 (Live_Chunks'Address, Chunks + 1);
                  CuBit.UI.App.Wake_UI;
               end if;
            end;

         elsif Tag.label = MC.MODELS_STREAM_REPLY_DONE then
            Live_Stop     := MC.Stop_Reason_From_Code (Msg.words (0));
            Live_Zeroized := (Msg.words (3) and MC.Stream_Flag_Zeroized) /= 0;
            Live_Cloud    := (Msg.words (3) and MC.Stream_Flag_Cloud) /= 0;
            CuBit.Atomics.Store_Release_32 (Live_Tokens'Address, Unsigned_32 (Msg.words (1)));
            CuBit.Atomics.Store_Release_32 (Live_Elapsed_Ms'Address, Unsigned_32 (Msg.words (2)));
            Set_Str (Live_Detail, MC.Stop_Reason_Name (Live_Stop));
            exit;

         else
            Live_Stop := MC.Stop_Error;
            Set_Str (Live_Detail, "stream pull IPC failed");
            exit;
         end if;
      end loop;

      CuBit.Atomics.Store_Release_64 (Live_Stream_Id'Address, 0);
      Live_Stream_Target := H.No_Endpoint;
      CuBit.Memory_Loans.Revoke_Peers (Stream_Loan);
      CuBit.UI.App.Wake_UI;

      declare
         N : constant Natural :=
           Natural'Min (Natural (CuBit.Atomics.Load_Acquire_32 (Live_Len'Address)), Max_Stream);
      begin
         Res.Stop_Reason := Live_Stop;
         Res.Ok          := Live_Stop in MC.Stop_Completed | MC.Stop_Max_Tokens | MC.Stop_Cancelled;
         Res.Tokens      := Natural (CuBit.Atomics.Load_Acquire_32 (Live_Tokens'Address));
         Res.Elapsed_Ms  := Natural (CuBit.Atomics.Load_Acquire_32 (Live_Elapsed_Ms'Address));
         Res.Chunks      := Natural (CuBit.Atomics.Load_Acquire_32 (Live_Chunks'Address));
         Res.Zeroized    := Live_Zeroized;
         Res.Cloud       := Live_Cloud;
         Res.Detail      := Live_Detail;
         if N > 0 then
            Res.Text (1 .. N) := Live_Buf (1 .. N);
         end if;
         Res.Text_Len := N;
      end;
   end Run_Stream;

   procedure Stream_Summarize
     (C          : in out Client_State;
      Text       : String;
      Max_Tokens : Positive := 96;
      Res        : out Stream_Summary)
   is
      N : constant Natural := Natural'Min (Text'Length, MC.Stream_Max_Prompt_Bytes);
      H_Req : MC.Stream_Start_Header;
   begin
      Res := (others => <>);
      if not C.Ready or else N = 0 then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_TEXT_SUMMARIZER, C.Summarize_EP);
      if not H.Valid (C.Summarize_EP) then
         Set_Str (Res.Detail, "could not mint text-summarizer capability");
         return;
      end if;
      Reset_Live_Stream;
      H_Req :=
        (Version       => MC.MODELS_STREAM_VERSION,
         Locality_Code => 1,
         Max_Tokens    => Unsigned_32 (Natural'Min (Max_Tokens, 1024)),
         Prompt_Len    => Unsigned_32 (N),
         Prompt        => [others => ' ']);
      H_Req.Prompt (1 .. N) := Text (Text'First .. Text'First + N - 1);
      Run_Stream (C.Summarize_EP, H_Req, Res);
   end Stream_Summarize;

   procedure Stream_Generate
     (C          : in out Client_State;
      Loc        : Models.Policy.Locality;
      Prompt     : String;
      Max_Tokens : Positive := 96;
      Res        : out Stream_Summary)
   is
      N : constant Natural := Natural'Min (Prompt'Length, MC.Stream_Max_Prompt_Bytes);
      H_Req : MC.Stream_Start_Header;
   begin
      Res := (others => <>);
      if not C.Ready then return; end if;
      Ensure_Scoped_Endpoint (C.Control_EP, MC.IFACE_GENERATE, C.Generate_EP);
      if not H.Valid (C.Generate_EP) then
         Set_Str (Res.Detail, "could not mint generate capability");
         return;
      end if;
      Reset_Live_Stream;
      H_Req :=
        (Version       => MC.MODELS_STREAM_VERSION,
         Locality_Code => Unsigned_32 (Models.Policy.Locality'Pos (Loc)),
         Max_Tokens    => Unsigned_32 (Natural'Min (Max_Tokens, 1024)),
         Prompt_Len    => Unsigned_32 (N),
         Prompt        => [others => ' ']);
      if N > 0 then
         H_Req.Prompt (1 .. N) := Prompt (Prompt'First .. Prompt'First + N - 1);
      end if;
      Run_Stream (C.Generate_EP, H_Req, Res);
   end Stream_Generate;

   procedure Cancel_Active_Stream (Cancelled : out Boolean) is
      Id     : constant Unsigned_64 := CuBit.Atomics.Load_Acquire_64 (Live_Stream_Id'Address);
      Target : constant H.Endpoint  := Live_Stream_Target;
      Msg    : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag    : CuBit.Messages.MessageTag;
      Now    : Unsigned_64;
   begin
      Cancelled := False;
      if Id = 0 or else not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label => MC.MODELS_STREAM_CANCEL_LABEL, length => 1,
         protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Id;
      Now := CuBit.Monotonic.Milliseconds;
      Tag := HIPC.Call
        (Target, Msg, (if Now <= Unsigned_64'Last - 1_000 then Now + 1_000 else Unsigned_64'Last));
      Cancelled := (Tag.label = MC.MODELS_STREAM_REPLY_OK);
   end Cancel_Active_Stream;

   procedure Snapshot_Live_Stream
     (Out_Text   : out String;
      Out_Len    : out Natural;
      Tokens     : out Natural;
      Elapsed_Ms : out Natural;
      Chunks     : out Natural;
      Active     : out Boolean)
   is
      N : constant Natural :=
        Natural'Min (Natural (CuBit.Atomics.Load_Acquire_32 (Live_Len'Address)), Out_Text'Length);
   begin
      Out_Text := [others => ' '];
      if N > 0 then
         Out_Text (Out_Text'First .. Out_Text'First + N - 1) := Live_Buf (1 .. N);
      end if;
      Out_Len    := N;
      Tokens     := Natural (CuBit.Atomics.Load_Acquire_32 (Live_Tokens'Address));
      Elapsed_Ms := Natural (CuBit.Atomics.Load_Acquire_32 (Live_Elapsed_Ms'Address));
      Chunks     := Natural (CuBit.Atomics.Load_Acquire_32 (Live_Chunks'Address));
      Active     := CuBit.Atomics.Load_Acquire_64 (Live_Stream_Id'Address) /= 0;
   end Snapshot_Live_Stream;

end Models_Client;
