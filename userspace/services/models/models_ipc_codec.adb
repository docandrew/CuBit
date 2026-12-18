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

   procedure Bind_Named
     (Types   : CCL.Types.Registry;
      Name    : String;
      Binding : out CCL.Objects.Binding;
      Ok      : out Boolean)
   is
      Ref : constant CCL.Types.Type_Reference :=
        CCL.Interface_Sources.Named_Type (Types, Name);
      Key : CCL.Objects.Schema_Key;
   begin
      Ok := False;
      if Ref = CCL.Types.Invalid_Type then
         return;
      end if;
      Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Types, Ref);
      if Key = CCL.Objects.No_Schema then
         return;
      end if;
      CCL.Objects.Bind (Types, Ref, Key, Binding, Ok);
   end Bind_Named;

   procedure Init_Bindings (B : out Type_Bindings; Ok : out Boolean) is
      Types : CCL.Types.Registry;
      Step  : Boolean := False;
   begin
      B.Ready := False;
      Ok      := False;

      CCL.Interface_Sources.Declare_Types
        (CCL.IPC.Models_Contract.MODELS_TYPES, Types, Step);
      if not Step then
         return;
      end if;

      Bind_Named (Types, "Email_Sample", B.Email_Sample_Bind, Step);
      if not Step then return; end if;
      Bind_Named (Types, "Spam_Result", B.Spam_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Named (Types, "Urgency_Result", B.Urgency_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Named (Types, "Slot_Binding", B.Slot_Binding_Bind, Step);
      if not Step then return; end if;
      Bind_Named (Types, "Bind_Result", B.Bind_Result_Bind, Step);
      if not Step then return; end if;
      Bind_Named (Types, "Generate_Request", B.Generate_Req_Bind, Step);
      if not Step then return; end if;
      Bind_Named (Types, "Policy_Probe_Request", B.Policy_Probe_Bind, Step);
      if not Step then return; end if;
      Bind_Named (Types, "Admission", B.Admission_Verd_Bind, Step);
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

   procedure Append_Int
     (Img  : in out CCL.Objects.Image;
      Val  : Natural;
      Step : in out CCL.Objects.Build_Result)
   is
   begin
      if Step = CCL.Objects.Added then
         CCL.Objects.Append (Img, CCL.Objects.Integer_Cell (Integer_64 (Val)), Step);
      end if;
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
      CCL.Objects.Append (Img, CCL.Objects.Product_Cell (10), Step);
      Append_Enum (Img, CCL.Types.Component_Index (Models.Spam_Verdict'Pos (Verdict) + 1), Step);
      Append_Int (Img, Confidence, Step);
      Append_Enum (Img, CCL.Types.Component_Index (Models.Adapter.Binding_Mode'Pos (Mode) + 1), Step);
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
      CCL.Objects.Append (Img, CCL.Objects.Product_Cell (10), Step);
      Append_Enum (Img, Clamped, Step);
      Append_Int (Img, Confidence, Step);
      Append_Enum (Img, CCL.Types.Component_Index (Models.Adapter.Binding_Mode'Pos (Mode) + 1), Step);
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
      CCL.Objects.Append (Img, CCL.Objects.Product_Cell (6), Step);
      Append_Bool (Img, Bound, Step);
      Append_Bool (Img, Persisted, Step);
      Append_Str (Img, Slot, Step);
      Append_Str (Img, Provider, Step);
      Append_Enum (Img, CCL.Types.Component_Index (Models.Adapter.Binding_Mode'Pos (Mode) + 1), Step);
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

end Models_IPC_Codec;
