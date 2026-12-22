------------------------------------------------------------------------------
--  CuBit.Models_IPC — Lightweight Strongly-Typed Client for models.svc
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Interface_Sources;
with CCL.IPC.Descriptors;
with CCL.IPC.Models_Contract;
with CCL.IPC.Wire;
with CCL.Objects;
with CCL.Objects.Views;
with CCL.Types;
with CuBit.Handles.IPC;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;

package body CuBit.Models_IPC is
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

   --  Off-stack reusable IPC & schema state (keeps caller stacks tiny).
   Is_Ready          : Boolean := False;
   Control_EP        : H.Endpoint := H.No_Endpoint;
   Spam_EP           : H.Endpoint := H.No_Endpoint;
   Urgency_EP        : H.Endpoint := H.No_Endpoint;
   Summarize_EP      : H.Endpoint := H.No_Endpoint;
   Loan_Buf          : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;

   Type_Reg          : CCL.Types.Registry;
   Email_Sample_Bind : CCL.Objects.Binding;
   Spam_Result_Bind  : CCL.Objects.Binding;
   Urgency_Res_Bind  : CCL.Objects.Binding;
   Text_Result_Bind  : CCL.Objects.Binding;

   Work_Img          : CCL.Objects.Image;
   Snap              : Views.Snapshot;
   Req_Env           : Wire.Request_Envelope;
   Rep_Env           : Wire.Reply_Envelope;

   procedure Set_Short (Dst : out Bounded_Short; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Max_Short);
   begin
      Dst.Data := [others => ' '];
      if N > 0 then
         Dst.Data (1 .. N) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst.Len := N;
   end Set_Short;

   procedure Set_Text (Dst : out Bounded_Text; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Max_Text);
   begin
      Dst.Data := [others => ' '];
      if N > 0 then
         Dst.Data (1 .. N) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst.Len := N;
   end Set_Text;

   procedure Bind_Spec
     (Spec    : String;
      Binding : out CCL.Objects.Binding;
      Ok      : out Boolean)
   is
      Ref : CCL.Types.Type_Reference;
      Key : CCL.Objects.Schema_Key;
   begin
      Ok := False;
      CCL.IPC.Descriptors.Resolve_Type_Spec (Type_Reg, Spec, Ref);
      if Ref = CCL.Types.Invalid_Type then
         return;
      end if;
      Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Type_Reg, Ref);
      if Key = CCL.Objects.No_Schema then
         return;
      end if;
      CCL.Objects.Bind (Type_Reg, Ref, Key, Binding, Ok);
   end Bind_Spec;

   procedure Split_Address
     (Addr     : String;
      Local_B  : out String;
      Local_N  : out Natural;
      Domain_B : out String;
      Domain_N : out Natural)
   is
      At_Pos : Natural := 0;
   begin
      Local_B  := [others => ' '];
      Domain_B := [others => ' '];
      Local_N  := 0;
      Domain_N := 0;

      for I in Addr'Range loop
         if Addr (I) = '@' then
            At_Pos := I;
            exit;
         end if;
      end loop;

      if At_Pos > Addr'First and then At_Pos < Addr'Last then
         declare
            L : constant String := Addr (Addr'First .. At_Pos - 1);
            D : constant String := Addr (At_Pos + 1 .. Addr'Last);
         begin
            Local_N  := Natural'Min (L'Length, Local_B'Length);
            Domain_N := Natural'Min (D'Length, Domain_B'Length);
            if Local_N > 0 then
               Local_B (Local_B'First .. Local_B'First + Local_N - 1) :=
                 L (L'First .. L'First + Local_N - 1);
            end if;
            if Domain_N > 0 then
               Domain_B (Domain_B'First .. Domain_B'First + Domain_N - 1) :=
                 D (D'First .. D'First + Domain_N - 1);
            end if;
         end;
      else
         Local_B (Local_B'First .. Local_B'First + 5) := "sender";
         Local_N := 6;
         Domain_B (Domain_B'First .. Domain_B'First + 10) := "unknown.org";
         Domain_N := 11;
      end if;
   end Split_Address;

   procedure Ensure_Scoped_Endpoint
     (Iface_Id : Unsigned_64;
      Slot_EP  : in out H.Endpoint)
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

   procedure Round_Trip (Target : H.Endpoint; Ok : out Boolean) is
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

      Now_Ms := CuBit.Monotonic.Milliseconds;
      Deadline := (if Now_Ms <= Unsigned_64'Last - CALL_TIMEOUT_MS
                   then Now_Ms + CALL_TIMEOUT_MS else Unsigned_64'Last);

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

   procedure Build_Email_Image
     (Subject   : String;
      From_Addr : String;
      Body_Text : String;
      Ok        : out Boolean)
   is
      Step  : CCL.Objects.Build_Result := CCL.Objects.Added;
      Loc_B : String (1 .. 64);
      Loc_N : Natural := 0;
      Dom_B : String (1 .. 64);
      Dom_N : Natural := 0;
      Sub_N : constant Natural := Natural'Min (Subject'Length, 160);
      Bod_N : constant Natural := Natural'Min (Body_Text'Length, 512);
   begin
      Split_Address (From_Addr, Loc_B, Loc_N, Dom_B, Dom_N);
      Work_Img := CCL.Objects.Empty (Email_Sample_Bind);
      CCL.Objects.Append (Work_Img, CCL.Objects.Product_Cell (3), Step);
      if Step = CCL.Objects.Added then
         CCL.Objects.Append_Text
           (Work_Img,
            (if Sub_N > 0 then Subject (Subject'First .. Subject'First + Sub_N - 1) else "(no subject)"),
            Step);
      end if;
      if Step = CCL.Objects.Added then
         CCL.Objects.Append (Work_Img, CCL.Objects.Product_Cell (2), Step);
      end if;
      if Step = CCL.Objects.Added then
         CCL.Objects.Append_Text (Work_Img, Loc_B (1 .. Loc_N), Step);
      end if;
      if Step = CCL.Objects.Added then
         CCL.Objects.Append_Text (Work_Img, Dom_B (1 .. Dom_N), Step);
      end if;
      if Step = CCL.Objects.Added then
         CCL.Objects.Append_Text
           (Work_Img,
            (if Bod_N > 0 then Body_Text (Body_Text'First .. Body_Text'First + Bod_N - 1) else ""),
            Step);
      end if;
      Ok := (Step = CCL.Objects.Added) and then CCL.Objects.Validate (Work_Img, Email_Sample_Bind);
   end Build_Email_Image;

   procedure Initialize
     (Models_EP : CuBit.Handles.Endpoint;
      Ok        : out Boolean)
   is
      Step : Boolean := False;
   begin
      Is_Ready   := False;
      Control_EP := Models_EP;
      Ok         := False;
      if not H.Valid (Models_EP) then
         return;
      end if;

      CCL.Interface_Sources.Declare_Types (MC.ALL_TYPES, Type_Reg, Step);
      if not Step then return; end if;

      Bind_Spec ("Email_Sample", Email_Sample_Bind, Step);
      if not Step then return; end if;
      Bind_Spec ("Spam_Result", Spam_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Spec ("Urgency_Result", Urgency_Res_Bind, Step);
      if not Step then return; end if;
      Bind_Spec ("Text_Result", Text_Result_Bind, Step);
      if not Step then return; end if;

      Is_Ready := True;
      Ok       := True;
   end Initialize;

   function Ready return Boolean is (Is_Ready);

   procedure Classify_Email
     (Subject   : String;
      From_Addr : String;
      Body_Text : String;
      Res       : out Spam_Outcome)
   is
      Build_Ok, Call_Ok, Cap_Ok : Boolean := False;
      R : Views.Cursor;
   begin
      Res := (others => <>);
      if not Is_Ready then
         Set_Short (Res.Detail, "models.svc not connected");
         return;
      end if;
      Ensure_Scoped_Endpoint (MC.IFACE_EMAIL_SPAM, Spam_EP);
      if not H.Valid (Spam_EP) then
         Set_Short (Res.Detail, "email-spam-classifier capability unavailable");
         return;
      end if;
      Build_Email_Image (Subject, From_Addr, Body_Text, Build_Ok);
      if not Build_Ok then
         Set_Short (Res.Detail, "email payload build failed");
         return;
      end if;

      Req_Env.Op          := 1;
      Req_Env.Arg_Kind    := Wire.Object_Payload;
      Req_Env.Text_Length := 0;
      Req_Env.Arg_Schema  := CCL.Objects.Identity (Email_Sample_Bind);
      Req_Env.Object_Arg  := Work_Img;

      Round_Trip (Spam_EP, Call_Ok);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         if Rep_Env.Text_Length > 0 then
            Set_Short (Res.Detail, Rep_Env.Text_Result (1 .. Rep_Env.Text_Length));
         else
            Set_Short (Res.Detail, "models.svc spam triage failed");
         end if;
         return;
      end if;

      Views.Capture (Snap, Spam_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then
         Set_Short (Res.Detail, "invalid Spam_Result payload");
         return;
      end if;

      R := Views.Root (Snap);
      Res.Ok         := True;
      Res.Is_Spam    := (Views.Alternative (Snap, Views.Field (Snap, R, 1)) = 1);
      Res.Confidence := Natural (Views.Scalar (Snap, Views.Field (Snap, R, 2)).First);
      Set_Short (Res.Provider, Views.Text (Snap, Views.Field (Snap, R, 4)));
      Res.Elapsed_Ms := Natural (Views.Scalar (Snap, Views.Field (Snap, R, 8)).First);
      Res.Zeroized   := Views.Scalar (Snap, Views.Field (Snap, R, 10)).First /= 0;
   end Classify_Email;

   procedure Classify_Urgency
     (Subject   : String;
      From_Addr : String;
      Body_Text : String;
      Res       : out Urgency_Outcome)
   is
      Build_Ok, Call_Ok, Cap_Ok : Boolean := False;
      R   : Views.Cursor;
      Alt : CCL.Types.Component_Count;
   begin
      Res := (others => <>);
      if not Is_Ready then
         Set_Short (Res.Detail, "models.svc not connected");
         return;
      end if;
      Ensure_Scoped_Endpoint (MC.IFACE_EMAIL_URGENCY, Urgency_EP);
      if not H.Valid (Urgency_EP) then
         Set_Short (Res.Detail, "email-urgency capability unavailable");
         return;
      end if;
      Build_Email_Image (Subject, From_Addr, Body_Text, Build_Ok);
      if not Build_Ok then
         Set_Short (Res.Detail, "email payload build failed");
         return;
      end if;

      Req_Env.Op          := 1;
      Req_Env.Arg_Kind    := Wire.Object_Payload;
      Req_Env.Text_Length := 0;
      Req_Env.Arg_Schema  := CCL.Objects.Identity (Email_Sample_Bind);
      Req_Env.Object_Arg  := Work_Img;

      Round_Trip (Urgency_EP, Call_Ok);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         if Rep_Env.Text_Length > 0 then
            Set_Short (Res.Detail, Rep_Env.Text_Result (1 .. Rep_Env.Text_Length));
         else
            Set_Short (Res.Detail, "load a local language model for urgency triage");
         end if;
         return;
      end if;

      Views.Capture (Snap, Urgency_Res_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then
         Set_Short (Res.Detail, "invalid Urgency_Result payload");
         return;
      end if;

      R := Views.Root (Snap);
      Alt := Views.Alternative (Snap, Views.Field (Snap, R, 1));
      Res.Ok := True;
      Res.Level :=
        (case Alt is
            when 1 => Urgency_Urgent,
            when 3 => Urgency_Low,
            when others => Urgency_Normal);
      Res.Confidence := Natural (Views.Scalar (Snap, Views.Field (Snap, R, 2)).First);
      Set_Short (Res.Provider, Views.Text (Snap, Views.Field (Snap, R, 4)));
      Res.Elapsed_Ms := Natural (Views.Scalar (Snap, Views.Field (Snap, R, 8)).First);
   end Classify_Urgency;

   procedure Summarize_Text
     (Text : String;
      Res  : out Summary_Outcome)
   is
      N : constant Natural := Natural'Min (Text'Length, 512);
      Call_Ok, Cap_Ok : Boolean := False;
      R : Views.Cursor;
   begin
      Res := (others => <>);
      if not Is_Ready or else N = 0 then
         Set_Short (Res.Detail, "models.svc not connected");
         return;
      end if;
      Ensure_Scoped_Endpoint (MC.IFACE_TEXT_SUMMARIZER, Summarize_EP);
      if not H.Valid (Summarize_EP) then
         Set_Short (Res.Detail, "text-summarizer capability unavailable");
         return;
      end if;

      Req_Env.Op          := 1;
      Req_Env.Arg_Kind    := Wire.Text_Payload;
      Req_Env.Arg_Schema  := CCL.Objects.No_Schema;
      Req_Env.Text_Length := N;
      Req_Env.Text_Arg (1 .. N) := Text (Text'First .. Text'First + N - 1);

      Round_Trip (Summarize_EP, Call_Ok);
      if not Call_Ok or else Rep_Env.Result_Kind /= Wire.Object_Payload then
         if Rep_Env.Text_Length > 0 then
            Set_Short (Res.Detail, Rep_Env.Text_Result (1 .. Rep_Env.Text_Length));
         else
            Set_Short (Res.Detail, "load a local language model in Models app to summarize");
         end if;
         return;
      end if;

      Views.Capture (Snap, Text_Result_Bind, Rep_Env.Object_Result, Cap_Ok);
      if not Cap_Ok then
         Set_Short (Res.Detail, "invalid Text_Result payload");
         return;
      end if;

      R := Views.Root (Snap);
      Res.Ok         := True;
      Res.Succeeded  := Views.Scalar (Snap, Views.Field (Snap, R, 1)).First /= 0;
      Res.Tokens     := Natural (Views.Scalar (Snap, Views.Field (Snap, R, 4)).First);
      Res.Elapsed_Ms := Natural (Views.Scalar (Snap, Views.Field (Snap, R, 5)).First);
      Res.Zeroized   := Views.Scalar (Snap, Views.Field (Snap, R, 6)).First /= 0;
      Set_Text (Res.Text, Views.Text (Snap, Views.Field (Snap, R, 7)));
      Set_Short (Res.Detail, Views.Text (Snap, Views.Field (Snap, R, 8)));
   end Summarize_Text;

   procedure Close is
   begin
      CuBit.Memory_Loans.Close (Loan_Buf);
      Spam_EP      := H.No_Endpoint;
      Urgency_EP   := H.No_Endpoint;
      Summarize_EP := H.No_Endpoint;
      Is_Ready     := False;
   end Close;

end CuBit.Models_IPC;
