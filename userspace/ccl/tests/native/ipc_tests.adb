pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Domain_Identities; use Domain_Identities;
with CuBit.Authority_Policy;
with CuBit.Protocols.Stream_Connections;
with CCL.Catalog;
with CCL.Evaluation;
with CCL.Host_Values;
with CCL.Interface_Sources;
with CCL.IPC;
with CCL.IPC.Audio_Contract;
with CCL.IPC.Client;
with CCL.IPC.Descriptors;
with CCL.IPC.Logstore_Contract;
with CCL.IPC.Models_Contract;
with CCL.IPC.Patchbay;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CCL.Interactive;
with VST_Audio_Ring;
with VST_DSP;
with CCL.Completions;
with CCL.Console_Prelude;
with CCL.Interfaces.Processes;
with CCL.Interfaces.Logs;
with CCL.Language;
with CCL.Objects;
with CCL.Types;

package body IPC_Tests is
   package SC renames CuBit.Protocols.Stream_Connections;
   package AP renames CuBit.Authority_Policy;

   use type CCL.IPC.Client.Attach_Status;
   use type CCL.IPC.Consumers_Mode;
   use type CCL.IPC.Patchbay.Splice_Decision;
   use type CCL.IPC.Producers_Mode;
   use type CCL.IPC.Ring_Mode;
   use type CCL.IPC.Wire.Reply_Status;
   use type CCL.Language.Interpretation_Status;
   use type CCL.Objects.Build_Result;
   use type CCL.Objects.Schema_Key;

   Failed : Natural := 0;

   procedure Check (Condition : Boolean; Label : String) is
   begin
      if not Condition then
         Put_Line ("FAIL [CCL.IPC]: " & Label);
         Failed := Failed + 1;
      end if;
   end Check;

   --  Shared pure-CCL descriptors (10 lines of plain CCL -- zero Ada glue).
   LOG_TYPES_SRC : constant String :=
     "(type Severity (enum Debug Info Warn Error Critical)) " &
     "(type LogItem (record (seq Integer) (source String) (severity Severity) (message String)))";

   LOG_OBSERVER_DESC : constant String :=
     LOG_TYPES_SRC & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.observer"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""recent"" (Value_Spec.Text 64) (Value_Spec.Object ""List<LogItem>"")) " &
     "    (Op ""minimum"" Value_Spec.Unit (Value_Spec.Object ""Severity""))] " &
     "  outlets => [" &
     "    (Outlet ""events"" ""LogItem"")])";

   LOG_CONTROL_DESC : constant String :=
     "(type Severity (enum Debug Info Warn Error Critical)) " &
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.control"" " &
     "  tier => Role_Tier.Admin_Control " &
     "  ops => [" &
     "    (Op ""minimum"" Value_Spec.Unit (Value_Spec.Object ""Severity"")) " &
     "    (Op ""set-minimum"" (Value_Spec.Object ""Severity"") Value_Spec.Bool Authority_Kind.Control)])";

   LOG_PUBLISHER_DESC : constant String :=
     LOG_TYPES_SRC & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.publisher"" " &
     "  tier => Role_Tier.Standard " &
     "  inlets => [" &
     "    (Inlet ""records"" ""LogItem"" producers => Producers.Multiple_Producers)])";

   LOG_HW_TCB_DESC : constant String :=
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.tcb-audit"" " &
     "  tier => Role_Tier.TCB_Hardware " &
     "  ops => [" &
     "    (Op ""watermark"" Value_Spec.Unit Value_Spec.Int)])";

   --  Enterprise clustered FQN (61 chars, well past the old 32/48-char ceiling).
   CLUSTER_LOG_DESC : constant String :=
     LOG_TYPES_SRC & " " &
     "(Endpoint " &
     "  name => ""com.contoso.people-ops.tools.cluster1.node.logstore.observer"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""recent"" (Value_Spec.Text 64) (Value_Spec.Object ""List<LogItem>""))])";

   --  Incompatible replacement descriptor (changed LogItem schema: added host field).
   LOG_INCOMPATIBLE_DESC : constant String :=
     "(type Severity (enum Debug Info Warn Error Critical)) " &
     "(type LogItem (record (seq Integer) (source String) (host String) (severity Severity) (message String))) " &
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.observer"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""recent"" (Value_Spec.Text 64) (Value_Spec.Object ""List<LogItem>"")) " &
     "    (Op ""minimum"" Value_Spec.Unit (Value_Spec.Object ""Severity""))])";

   --  Audio workstation patchbay descriptors (different sibling types, same Audio_Samples_48k!).
   SYNTH_DESC : constant String :=
     "(type Synth_Voice (record (osc Integer) (detune Integer))) " &
     "(type Audio_Samples_48k (record (frames Integer) (channels Integer))) " &
     "(Endpoint " &
     "  name => ""com.cubit-os.synth"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [(Op ""set-freq"" Value_Spec.Int Value_Spec.Bool Authority_Kind.Control)] " &
     "  outlets => [(Outlet ""audio-out"" ""Audio_Samples_48k"" Ring.Realtime 4)])";

   MIXER_DESC : constant String :=
     "(type Mixer_Status (record (muted Boolean) (gain Integer))) " &
     "(type Audio_Samples_48k (record (frames Integer) (channels Integer))) " &
     "(Endpoint " &
     "  name => ""com.cubit-os.mixer"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [(Op ""set-volume"" Value_Spec.Int Value_Spec.Bool Authority_Kind.Control)] " &
     "  inlets => [(Inlet ""track-1"" ""Audio_Samples_48k"" Ring.Realtime 4)])";

   --  Declarative prelude.ccl text (matching userspace/ccl/prelude.ccl).
   PRELUDE_SRC : constant String :=
     "(alias logs com.cubit-os.logstore.observer) " &
     "(alias logs-admin com.cubit-os.logstore.control) " &
     "(define (logs (source String)) (List LogItem) (logs.recent source)) ";

   OBSERVER_BADGE  : constant Unsigned_64 := 16#4C4F_4700_0000_0001#;
   CONTROL_BADGE   : constant Unsigned_64 := 16#4C4F_4300_0000_0001#;
   PUBLISHER_BADGE : constant Unsigned_64 := 16#4C4F_5010_0000_0001#;
   TCB_BADGE       : constant Unsigned_64 := 16#4C4F_5400_0000_0001#;

   --  Helpers to build native CCL.Objects.Image values for LogItem lists and Severity.
   function Build_Severity_Image
     (Binding : CCL.Objects.Binding; Choice : CCL.Types.Component_Index) return CCL.Objects.Image
   is
      Img : CCL.Objects.Image := CCL.Objects.Empty (Binding);
      Res : CCL.Objects.Build_Result;
   begin
      CCL.Objects.Append (Img, CCL.Objects.Variant_Cell (Choice), Res);
      Check (Res = CCL.Objects.Added, "append Severity variant cell");
      CCL.Objects.Append (Img, CCL.Objects.Unit_Cell, Res);
      Check (Res = CCL.Objects.Added and then CCL.Objects.Validate (Img, Binding),
             "build Severity image");
      return Img;
   end Build_Severity_Image;

   function Build_Log_List_Image
     (Binding  : CCL.Objects.Binding;
      Source   : String;
      Count    : Natural;
      Prefix   : String) return CCL.Objects.Image
   is
      Img : CCL.Objects.Image := CCL.Objects.Empty (Binding);
      Res : CCL.Objects.Build_Result;
   begin
      CCL.Objects.Append (Img, CCL.Objects.Sequence_Cell (Count), Res);
      Check (Res = CCL.Objects.Added, "append list cell");
      for I in 1 .. Count loop
         CCL.Objects.Append (Img, CCL.Objects.Product_Cell (4), Res);
         Check (Res = CCL.Objects.Added, "append LogItem product cell");
         CCL.Objects.Append (Img, CCL.Objects.Integer_Cell (Integer_64 (I)), Res);
         Check (Res = CCL.Objects.Added, "append seq");
         CCL.Objects.Append_Text (Img, Source, Res);
         Check (Res = CCL.Objects.Added, "append source");
         CCL.Objects.Append (Img, CCL.Objects.Variant_Cell (2), Res); -- Info
         Check (Res = CCL.Objects.Added, "append severity");
         CCL.Objects.Append (Img, CCL.Objects.Unit_Cell, Res);
         Check (Res = CCL.Objects.Added, "append severity unit payload");
         CCL.Objects.Append_Text (Img, Prefix & Integer'Image (I), Res);
         Check (Res = CCL.Objects.Added, "append message");
      end loop;
      Check (CCL.Objects.Validate (Img, Binding), "validate LogItem list image");
      return Img;
   end Build_Log_List_Image;

   type Logstore_State is record
      Min_Severity   : CCL.Types.Component_Index := 2; -- Info
      Record_Count   : Natural := 2;
      Msg_Prefix     : String (1 .. 4) := "mem-";
      Sev_Binding    : CCL.Objects.Binding;
      List_Binding   : CCL.Objects.Binding;
      Tamper_Reply   : Boolean := False;
   end record;

   procedure Execute_Logstore
     (State   : in out Logstore_State;
      Role    : CCL.IPC.Role_Index;
      Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
   begin
      if Role = 0 then
         --  Observer role: 1 = recent, 2 = minimum
         if Ordinal = 1 then
            declare
               Src : constant String :=
                 Request.Text_Arg (1 .. Request.Text_Length);
               Img : CCL.Objects.Image :=
                 Build_Log_List_Image
                   (State.List_Binding, Src, State.Record_Count, State.Msg_Prefix);
               Key : CCL.Objects.Schema_Key := CCL.Objects.Identity (State.List_Binding);
            begin
               if State.Tamper_Reply then
                  Key (0) := Key (0) xor 16#DEAD_BEEF#;
                  Img.Schema := Key;
               end if;
               Reply := CCL.IPC.Wire.Ok_Object_Reply (Img, Key);
            end;
         elsif Ordinal = 2 then
            Reply :=
              CCL.IPC.Wire.Ok_Object_Reply
                (Build_Severity_Image (State.Sev_Binding, State.Min_Severity),
                 CCL.Objects.Identity (State.Sev_Binding));
         else
            Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
         end if;
      elsif Role = 1 then
         --  Control role: 1 = minimum, 2 = set-minimum
         if Ordinal = 1 then
            Reply :=
              CCL.IPC.Wire.Ok_Object_Reply
                (Build_Severity_Image (State.Sev_Binding, State.Min_Severity),
                 CCL.Objects.Identity (State.Sev_Binding));
         elsif Ordinal = 2 then
            declare
               Choice_Raw : constant Unsigned_64 := Request.Object_Arg.Cells (1).First;
            begin
               if Choice_Raw in 1 .. 5 then
                  State.Min_Severity := CCL.Types.Component_Index (Choice_Raw);
                  Reply := CCL.IPC.Wire.Ok_Boolean_Reply (True);
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("invalid severity");
               end if;
            end;
         else
            Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
         end if;
      elsif Role = 3 then
         --  TCB_Hardware role: 1 = watermark
         Reply := CCL.IPC.Wire.Ok_Integer_Reply (42);
      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
   end Execute_Logstore;

   procedure Dispatch_Logstore_Server is new CCL.IPC.Server.Handle_Request
     (Service_State => Logstore_State,
      Execute_Op    => Execute_Logstore);

   type Loopback_Bus is record
      Clients       : CCL.IPC.Client.Registry;
      Primary_Srv   : CCL.IPC.Server.Instance;
      Primary_State : Logstore_State;
      DB_Srv        : CCL.IPC.Server.Instance;
      DB_State      : Logstore_State;
      Use_DB        : Boolean := False;
      Observer_Slot : CCL.IPC.Client.Endpoint_Slot := 0;
      Control_Slot  : CCL.IPC.Client.Endpoint_Slot := 1;
      Cluster_Slot  : CCL.IPC.Client.Endpoint_Slot := 2;
      Splice_Count  : Natural := 0;
      Last_From     : CCL.IPC.Client.Endpoint_Slot := 0;
      Last_To       : CCL.IPC.Client.Endpoint_Slot := 0;
      Caller_Domain : Domain_Identity := System_Domain;
      Tamper_Wire   : Boolean := False;
   end record;

   procedure Loopback_Transport
     (Bus     : in out Loopback_Bus;
      Slot    : CCL.IPC.Client.Endpoint_Slot;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      Badge : Unsigned_64 := OBSERVER_BADGE;
   begin
      if Slot = Bus.Control_Slot then
         Badge := CONTROL_BADGE;
      else
         Badge := OBSERVER_BADGE;
      end if;

      if Bus.Use_DB and then Slot = Bus.Observer_Slot then
         Dispatch_Logstore_Server
           (Bus.DB_Srv, Bus.DB_State, Bus.Caller_Domain, Badge, Request, Reply);
      else
         Dispatch_Logstore_Server
           (Bus.Primary_Srv, Bus.Primary_State, Bus.Caller_Domain, Badge, Request, Reply);
      end if;

      if Bus.Tamper_Wire and then Reply.Status = CCL.IPC.Wire.Reply_Ok then
         Reply.Result_Schema (0) := Reply.Result_Schema (0) xor 16#CAFE_BABE#;
      end if;
   end Loopback_Transport;

   procedure Loopback_Splice
     (Bus       : in out Loopback_Bus;
      From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index;
      Plan      : CCL.IPC.Patchbay.Ring_Wiring_Plan;
      OK        : out Boolean;
      Detail    : out CCL.Host_Values.Text)
   is
      pragma Unreferenced (From_Port, To_Port, Plan);
      Copied : Boolean;
   begin
      Bus.Splice_Count := Bus.Splice_Count + 1;
      Bus.Last_From := From_Slot;
      Bus.Last_To := To_Slot;
      OK := True;
      CCL.Host_Values.Copy_Text ("spliced", Detail, Copied);
      pragma Unreferenced (Copied);
   end Loopback_Splice;

   procedure Generic_Client_Dispatch is new CCL.IPC.Client.Dispatch_Call
     (Transport_Context => Loopback_Bus,
      Invoke_Transport  => Loopback_Transport,
      Splice_Transport  => Loopback_Splice);

   procedure Host_Adapter
     (Context  : in out Loopback_Bus;
      Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
   begin
      Generic_Client_Dispatch (Context.Clients, Context, Binding, Argument, Reply);
   end Host_Adapter;

   procedure Eval_With_IPC is new CCL.Evaluation.Evaluate_With_Values
     (Host_Context => Loopback_Bus,
      Invoke       => Host_Adapter);

   procedure Run is
      Types        : CCL.Types.Registry;
      Types_Ok     : Boolean;
      Sev_Ref      : CCL.Types.Type_Reference;
      Item_Ref     : CCL.Types.Type_Reference;
      List_Ref     : CCL.Types.Type_Reference;
      Sev_Key      : CCL.Objects.Schema_Key;
      List_Key     : CCL.Objects.Schema_Key;
      Sev_Bind     : CCL.Objects.Binding;
      List_Bind    : CCL.Objects.Binding;
      Bind_Ok      : Boolean;

      Bus          : Loopback_Bus;
      Catalog      : CCL.Catalog.Interface_Catalog := CCL.Catalog.Empty_Catalog;
      Grants       : CCL.Catalog.Granted_Bindings;
      Role_Obs, Role_Ctrl, Role_Pub, Role_Tcb : CCL.IPC.Role_Index;
      Added        : Boolean;
      Ord          : CCL.IPC.Op_Ordinal;
      Desc_Rep     : CCL.IPC.Wire.Reply_Envelope;
      Attach_Res   : CCL.IPC.Client.Attach_Status;
      Outcome      : CCL.Language.Interpretation_Result;

      Domain_User  : constant Domain_Identity := Encode (2, 1);
      Domain_Other : constant Domain_Identity := Encode (3, 1);
      Dom_Ok       : Boolean;
      Found_Dom    : Boolean;
      Prior_Limit  : CCL.IPC.Role_Ceiling;
      Vetted       : CCL.IPC.Server.Domains.Vetted_Caller;
      Role_Check   : CCL.IPC.Role_Index;
      Admitted     : Boolean;
   begin
      CCL.Catalog.Initialize (Grants);
      CCL.IPC.Client.Initialize (Bus.Clients);

      --  Prepare server-side compiled Schema_Keys and Bindings (zero runtime parsing on server!).
      CCL.Interface_Sources.Declare_Types (LOG_TYPES_SRC, Types, Types_Ok);
      Check (Types_Ok, "declare logstore types");
      CCL.IPC.Descriptors.Resolve_Type_Spec (Types, "Severity", Sev_Ref);
      CCL.IPC.Descriptors.Resolve_Type_Spec (Types, "LogItem", Item_Ref);
      CCL.IPC.Descriptors.Resolve_Type_Spec (Types, "List<LogItem>", List_Ref);
      Sev_Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Types, Sev_Ref);
      List_Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Types, List_Ref);
      CCL.Objects.Bind (Types, Sev_Ref, Sev_Key, Sev_Bind, Bind_Ok);
      Check (Bind_Ok, "bind Severity");
      CCL.Objects.Bind (Types, List_Ref, List_Key, List_Bind, Bind_Ok);
      Check (Bind_Ok, "bind List<LogItem>");

      --  Initialize Primary in-memory logstore broker (opt-in Broker_Ceilings).
      CCL.IPC.Server.Initialize (Bus.Primary_Srv, Policy => CCL.IPC.Server.Broker_Ceilings);
      Bus.Primary_State :=
        (Min_Severity => 2, Record_Count => 2, Msg_Prefix => "mem-",
         Sev_Binding => Sev_Bind, List_Binding => List_Bind, Tamper_Reply => False);

      CCL.IPC.Server.Add_Role
        (Bus.Primary_Srv, OBSERVER_BADGE, CCL.IPC.Standard, LOG_OBSERVER_DESC, Role_Obs, Added);
      Check (Added and then Role_Obs = 0, "add logstore observer role");
      CCL.IPC.Server.Add_Operation
        (Bus.Primary_Srv, Role_Obs,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 64, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => List_Bind),
         Ord, Added);
      Check (Added and then Ord = 1, "add observer.recent");
      CCL.IPC.Server.Add_Operation
        (Bus.Primary_Srv, Role_Obs,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Sev_Bind),
         Ord, Added);
      Check (Added and then Ord = 2, "add observer.minimum");

      CCL.IPC.Server.Add_Role
        (Bus.Primary_Srv, CONTROL_BADGE, CCL.IPC.Admin_Control, LOG_CONTROL_DESC, Role_Ctrl, Added);
      Check (Added and then Role_Ctrl = 1, "add logstore control role");
      CCL.IPC.Server.Add_Operation
        (Bus.Primary_Srv, Role_Ctrl,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Sev_Bind),
         Ord, Added);
      Check (Added and then Ord = 1, "add control.minimum");
      CCL.IPC.Server.Add_Operation
        (Bus.Primary_Srv, Role_Ctrl,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Object_Payload,
          Arg_Text_Limit => 0, Arg_Binding => Sev_Bind,
          Result_Kind => CCL.IPC.Wire.Boolean_Payload, Result_Text_Limit => 0,
          Result_Binding => <>),
         Ord, Added);
      Check (Added and then Ord = 2, "add control.set-minimum");

      CCL.IPC.Server.Add_Role
        (Bus.Primary_Srv, PUBLISHER_BADGE, CCL.IPC.Standard, LOG_PUBLISHER_DESC, Role_Pub, Added);
      Check (Added and then Role_Pub = 2, "add logstore publisher role");

      CCL.IPC.Server.Add_Role
        (Bus.Primary_Srv, TCB_BADGE, CCL.IPC.TCB_Hardware, LOG_HW_TCB_DESC, Role_Tcb, Added);
      Check (Added and then Role_Tcb = 3, "add logstore tcb-audit role");

      --  ====================================================================
      --  Test 3 (first): Trust Domain fail-closed enforcement on DESCRIBE/INVOKE
      --  ====================================================================
      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, No_Domain, OBSERVER_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Access_Denied,
             "No_Domain refused on DESCRIBE (zero metadata leakage)");

      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, Domain_User, OBSERVER_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Access_Denied,
             "unconfigured user domain refused on DESCRIBE");

      --  Configure Domain_User for Standard tier + Observer role ONLY.
      CCL.IPC.Server.Set_Domain_Ceiling
        (Bus.Primary_Srv, Domain_User,
         (Max_Tier => CCL.IPC.Standard, Role_Mask => CCL.IPC.Role_Bit (Role_Obs)), Dom_Ok);
      Check (Dom_Ok, "configure Domain_User ceiling");

      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, Domain_User, OBSERVER_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Ok,
             "configured Domain_User admitted for observer DESCRIBE");

      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, Domain_User, CONTROL_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Access_Denied,
             "Domain_User denied for Admin_Control role DESCRIBE");

      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, Domain_User, PUBLISHER_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Access_Denied,
             "Domain_User denied for role outside Role_Mask");

      --  Freeze -> immediately denied; Unfreeze -> admitted again; Revoke -> denied.
      CCL.IPC.Server.Freeze_Domain (Bus.Primary_Srv, Domain_User, Dom_Ok);
      Check (Dom_Ok, "freeze Domain_User");
      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, Domain_User, OBSERVER_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Access_Denied,
             "frozen Domain_User denied on DESCRIBE");

      CCL.IPC.Server.Unfreeze_Domain (Bus.Primary_Srv, Domain_User, Found_Dom);
      Check (Found_Dom, "unfreeze Domain_User");
      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, Domain_User, OBSERVER_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Ok,
             "unfrozen Domain_User re-admitted on DESCRIBE");

      --  TCB_Hardware role: System_Domain allowed; non-System ALWAYS denied even
      --  if configured with Max_Tier => TCB_Hardware and All_Roles_Mask!
      CCL.IPC.Server.Set_Domain_Ceiling
        (Bus.Primary_Srv, Domain_User,
         (Max_Tier => CCL.IPC.TCB_Hardware, Role_Mask => CCL.IPC.All_Roles_Mask), Dom_Ok);
      Check (Dom_Ok, "attempt TCB ceiling on user domain");
      CCL.IPC.Server.Check_Admission
        (Bus.Primary_Srv, Domain_User, TCB_BADGE, Role_Check, Vetted, Admitted);
      Check (not Admitted, "non-System domain NEVER admitted to TCB_Hardware role");
      CCL.IPC.Server.Check_Admission
        (Bus.Primary_Srv, System_Domain, TCB_BADGE, Role_Check, Vetted, Admitted);
      Check (Admitted and then Role_Check = Role_Tcb,
             "System_Domain admitted to TCB_Hardware role");

      CCL.IPC.Server.Revoke_Domain (Bus.Primary_Srv, Domain_User, Found_Dom, Prior_Limit);
      Check (Found_Dom and then Prior_Limit.Role_Mask = CCL.IPC.All_Roles_Mask,
             "revoke Domain_User returns prior ceiling");
      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, Domain_User, OBSERVER_BADGE, Desc_Rep);
      Check (Desc_Rep.Status = CCL.IPC.Wire.Reply_Access_Denied,
             "revoked Domain_User denied on DESCRIBE");

      --  ====================================================================
      --  Test 2: Dynamic DESCRIBE -> Catalog publish -> Declarative prelude.ccl
      --  ====================================================================
      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, System_Domain, OBSERVER_BADGE, Desc_Rep);
      CCL.IPC.Client.Attach_From_Describe
        (Bus.Clients, Desc_Rep, Catalog, Grants, Bus.Observer_Slot, Attach_Res);
      Check (Attach_Res = CCL.IPC.Client.Attached, "attach com.cubit-os.logstore.observer");

      CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, System_Domain, CONTROL_BADGE, Desc_Rep);
      CCL.IPC.Client.Attach_From_Describe
        (Bus.Clients, Desc_Rep, Catalog, Grants, Bus.Control_Slot, Attach_Res);
      Check (Attach_Res = CCL.IPC.Client.Attached, "attach com.cubit-os.logstore.control");

      declare
         Pub_Slot : CCL.IPC.Client.Endpoint_Slot;
      begin
         CCL.IPC.Server.Handle_Describe (Bus.Primary_Srv, System_Domain, PUBLISHER_BADGE, Desc_Rep);
         CCL.IPC.Client.Attach_From_Describe
           (Bus.Clients, Desc_Rep, Catalog, Grants, Pub_Slot, Attach_Res);
         Check (Attach_Res = CCL.IPC.Client.Attached,
                "attach pure-stream publisher role (0 ops, 1 inlet)");
      end;

      --  Direct FQN invocation:
      Eval_With_IPC
        ("(length (com.cubit-os.logstore.observer.recent ""desktop""))",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Integer = 2,
             "direct FQN com.cubit-os.logstore.observer.recent returns 2 records");

      --  Declarative prelude.ccl invocation: (logs "desktop") + (logs-admin.set-minimum ...)
      Eval_With_IPC
        (PRELUDE_SRC & "(length (logs ""desktop""))",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Integer = 2,
             "declarative prelude.ccl (logs ""desktop"") returns 2 records");

      --  Pipeline invocation using aliased FQN op!
      Eval_With_IPC
        (PRELUDE_SRC & "(->> ""desktop"" logs.recent length)",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Integer = 2,
             "pipeline (->> ""desktop"" logs.recent length) works with alias");

      --  Mutate severity via control role and observe via observer role:
      Eval_With_IPC
        (PRELUDE_SRC & "(logs-admin.set-minimum Severity.Error)",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Boolean,
             "logs-admin.set-minimum Severity.Error succeeds");
      Check (Bus.Primary_State.Min_Severity = 4,
             "server state updated to Severity.Error (4)");

      Eval_With_IPC
        (PRELUDE_SRC &
         "(match (logs.minimum) ((Severity.Error) 1) ((Severity.Info) 0) ((Severity.Debug) 0) " &
         "((Severity.Warn) 0) ((Severity.Critical) 0))",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Integer = 1,
             "logs.minimum returns updated Severity.Error");

      --  ====================================================================
      --  Test 1: Enterprise clustered FQN (61 chars) + (alias ...)
      --  ====================================================================
      declare
         Cluster_Reply : constant CCL.IPC.Wire.Reply_Envelope :=
           CCL.IPC.Wire.Ok_Text_Reply (CLUSTER_LOG_DESC);
      begin
         CCL.IPC.Client.Attach_From_Describe
           (Bus.Clients, Cluster_Reply, Catalog, Grants, Bus.Cluster_Slot, Attach_Res);
         Check (Attach_Res = CCL.IPC.Client.Attached,
                "attach 61-char enterprise clustered FQN");
      end;

      Eval_With_IPC
        ("(length (com.contoso.people-ops.tools.cluster1.node.logstore.observer.recent ""api""))",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Integer = 2,
             "direct 61-char clustered FQN call succeeds");

      Eval_With_IPC
        ("(alias c1 com.contoso.people-ops.tools.cluster1.node.logstore.observer) " &
         "(->> ""api"" c1.recent length)",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Integer = 2,
             "aliased 61-char clustered FQN pipeline succeeds");

      --  ====================================================================
      --  Test 4: Hot-swap logstore backend -> independent DB-backed service
      --  ====================================================================
      CCL.IPC.Server.Initialize (Bus.DB_Srv, Policy => CCL.IPC.Server.Broker_Ceilings);
      Bus.DB_State :=
        (Min_Severity => 3, Record_Count => 5, Msg_Prefix => "pg--",
         Sev_Binding => Sev_Bind, List_Binding => List_Bind, Tamper_Reply => False);
      CCL.IPC.Server.Add_Role
        (Bus.DB_Srv, OBSERVER_BADGE, CCL.IPC.Standard, LOG_OBSERVER_DESC, Role_Obs, Added);
      Check (Added, "add DB-backed observer role");
      CCL.IPC.Server.Add_Operation
        (Bus.DB_Srv, Role_Obs,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 64, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => List_Bind),
         Ord, Added);
      Check (Added, "add DB-backed observer.recent");
      CCL.IPC.Server.Add_Operation
        (Bus.DB_Srv, Role_Obs,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Sev_Bind),
         Ord, Added);
      Check (Added, "add DB-backed observer.minimum");

      --  Verify incompatible backend replacement is rejected fail-closed!
      CCL.IPC.Client.Verify_Backend_Swap
        (Bus.Clients, Bus.Observer_Slot,
         CCL.IPC.Wire.Ok_Text_Reply (LOG_INCOMPATIBLE_DESC), Attach_Res);
      Check (Attach_Res = CCL.IPC.Client.Swap_Incompatible,
             "incompatible replacement backend rejected by FIPS SHA-256 Schema_Key check");

      --  Verify compatible DB-backed replacement is accepted and seamlessly serves
      --  the exact same unmodified CCL + prelude.ccl!
      CCL.IPC.Server.Handle_Describe (Bus.DB_Srv, System_Domain, OBSERVER_BADGE, Desc_Rep);
      CCL.IPC.Client.Verify_Backend_Swap
        (Bus.Clients, Bus.Observer_Slot, Desc_Rep, Attach_Res);
      Check (Attach_Res = CCL.IPC.Client.Attached,
             "compatible DB-backed logstore swap verified");
      Bus.Use_DB := True;

      Eval_With_IPC
        (PRELUDE_SRC & "(length (logs ""desktop""))",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status = CCL.Language.Succeeded
             and then Outcome.Result_Value.Integer = 5,
             "unmodified prelude.ccl (logs ""desktop"") now reads 5 records from DB-backed service");

      Bus.Use_DB := False;

      --  ====================================================================
      --  Test 5: Tampered wire Schema_Key rejection (both client & server)
      --  ====================================================================
      Bus.Tamper_Wire := True;
      Eval_With_IPC
        (PRELUDE_SRC & "(length (logs ""desktop""))",
         50_000, Catalog, Grants, Bus, Outcome);
      Check (Outcome.Status /= CCL.Language.Succeeded,
             "client rejects tampered wire Result_Schema fail-closed");
      Bus.Tamper_Wire := False;

      declare
         Bad_Req  : CCL.IPC.Wire.Request_Envelope;
         Bad_Rep  : CCL.IPC.Wire.Reply_Envelope;
      begin
         Bad_Req.Op := 2; -- control.set-minimum
         Bad_Req.Arg_Kind := CCL.IPC.Wire.Object_Payload;
         Bad_Req.Arg_Schema := Sev_Key;
         Bad_Req.Arg_Schema (0) := Bad_Req.Arg_Schema (0) xor 1;
         Bad_Req.Object_Arg := Build_Severity_Image (Sev_Bind, 3);
         Dispatch_Logstore_Server
           (Bus.Primary_Srv, Bus.Primary_State, System_Domain, CONTROL_BADGE, Bad_Req, Bad_Rep);
         Check (Bad_Rep.Status = CCL.IPC.Wire.Reply_Schema_Mismatch,
                "server rejects tampered incoming Arg_Schema fail-closed");
      end;

      --  ====================================================================
      --  Test 6: Real-time Audio Patchbay (synth.audio-out -> mixer.track-1)
      --  ====================================================================
      declare
         Synth_Slot, Mixer_Slot : CCL.IPC.Client.Endpoint_Slot;
         Synth_Out, Mixer_In, Log_Out, Log_In : CCL.IPC.Port_Contract;
         Found_Port : Boolean;
         Src_Ref    : constant SC.Connector_Reference :=
           (Process_Instance => 101, Local_Connector => 1, Generation => 1);
         Dst_Ref    : constant SC.Connector_Reference :=
           (Process_Instance => 102, Local_Connector => 1, Generation => 1);
         Bind_Ref   : constant SC.Binding_Reference :=
           (Identity => 77, Generation => 1);
         Plan       : CCL.IPC.Patchbay.Ring_Wiring_Plan;
         Decision   : CCL.IPC.Patchbay.Splice_Decision;

         function Make_Approvals
           (Src_Port, Dst_Port : CCL.IPC.Port_Contract;
            Allow_All          : Boolean) return SC.Approvals
         is
            Key : constant SC.Connection_Key :=
              (Controller_Instance => 1,
               Binding             => Bind_Ref,
               Source              => (Src_Ref, Src_Port.Direction, CCL.IPC.To_Stream_Policy (Src_Port)),
               Destination         => (Dst_Ref, Dst_Port.Direction, CCL.IPC.To_Stream_Policy (Dst_Port)));
            Dec : constant AP.Decision := (if Allow_All then AP.Approved else AP.Session_Denied);
         begin
            return
              [SC.Reconfigure_Binding  => (For_Connection => Key, Outcome => Dec),
               SC.Release_To_Recipient => (For_Connection => Key, Outcome => AP.Approved),
               SC.Accept_From_Source   => (For_Connection => Key, Outcome => AP.Approved)];
         end Make_Approvals;
      begin
         CCL.IPC.Client.Attach_From_Describe
           (Bus.Clients, CCL.IPC.Wire.Ok_Text_Reply (SYNTH_DESC),
            Catalog, Grants, Synth_Slot, Attach_Res);
         Check (Attach_Res = CCL.IPC.Client.Attached, "attach com.cubit-os.synth");

         CCL.IPC.Client.Attach_From_Describe
           (Bus.Clients, CCL.IPC.Wire.Ok_Text_Reply (MIXER_DESC),
            Catalog, Grants, Mixer_Slot, Attach_Res);
         Check (Attach_Res = CCL.IPC.Client.Attached, "attach com.cubit-os.mixer");

         CCL.IPC.Client.Find_Port
           (Bus.Clients, "com.cubit-os.synth", "audio-out", SC.Outlet, Synth_Out, Found_Port);
         Check (Found_Port, "find synth outlet audio-out");

         CCL.IPC.Client.Find_Port
           (Bus.Clients, "com.cubit-os.mixer", "track-1", SC.Inlet, Mixer_In, Found_Port);
         Check (Found_Port, "find mixer inlet track-1");

         Check (Synth_Out.Element_Schema = Mixer_In.Element_Schema,
                "canonical FIPS SHA-256 Schema_Key matches across services with different sibling types");

         --  Same-domain RT audio splice succeeds -> zero-copy Realtime ring plan!
         CCL.IPC.Patchbay.Plan_Splice
           (Source_Port => Synth_Out, Dest_Port => Mixer_In,
            Source_Domain => Domain_User, Dest_Domain => Domain_User,
            Cross_Domain_Approved => False,
            Controller_Instance => 1, Binding => Bind_Ref,
            Source_Ref => Src_Ref, Dest_Ref => Dst_Ref,
            Evidence => Make_Approvals (Synth_Out, Mixer_In, Allow_All => True),
            Plan => Plan, Outcome => Decision);
         Check (Decision = CCL.IPC.Patchbay.Splice_Approved
                and then Plan.Approved
                and then Plan.Mode = CCL.IPC.Realtime
                and then Plan.Pages = 4
                and then Plan.Source_Consumers = CCL.IPC.Multiple_Consumers
                and then Plan.Dest_Producers = CCL.IPC.Single_Producer,
                "RT audio patchbay synth.audio-out -> mixer.track-1 approved with exact multiplicity");

         --  Cross-domain splice denied without explicit approval!
         CCL.IPC.Patchbay.Plan_Splice
           (Source_Port => Synth_Out, Dest_Port => Mixer_In,
            Source_Domain => Domain_User, Dest_Domain => Domain_Other,
            Cross_Domain_Approved => False,
            Controller_Instance => 1, Binding => Bind_Ref,
            Source_Ref => Src_Ref, Dest_Ref => Dst_Ref,
            Evidence => Make_Approvals (Synth_Out, Mixer_In, Allow_All => True),
            Plan => Plan, Outcome => Decision);
         Check (Decision = CCL.IPC.Patchbay.Cross_Domain_Denied and then not Plan.Approved,
                "cross-domain audio splice blocked when Cross_Domain_Approved = False");

         --  Cross-domain splice succeeds when explicitly approved + 3-way evidence!
         CCL.IPC.Patchbay.Plan_Splice
           (Source_Port => Synth_Out, Dest_Port => Mixer_In,
            Source_Domain => Domain_User, Dest_Domain => Domain_Other,
            Cross_Domain_Approved => True,
            Controller_Instance => 1, Binding => Bind_Ref,
            Source_Ref => Src_Ref, Dest_Ref => Dst_Ref,
            Evidence => Make_Approvals (Synth_Out, Mixer_In, Allow_All => True),
            Plan => Plan, Outcome => Decision);
         Check (Decision = CCL.IPC.Patchbay.Splice_Approved and then Plan.Approved,
                "cross-domain audio splice allowed with explicit approval + 3-way evidence");

         --  Missing 3-way Stream_Connections approval -> Authority_Denied!
         CCL.IPC.Patchbay.Plan_Splice
           (Source_Port => Synth_Out, Dest_Port => Mixer_In,
            Source_Domain => Domain_User, Dest_Domain => Domain_User,
            Cross_Domain_Approved => False,
            Controller_Instance => 1, Binding => Bind_Ref,
            Source_Ref => Src_Ref, Dest_Ref => Dst_Ref,
            Evidence => Make_Approvals (Synth_Out, Mixer_In, Allow_All => False),
            Plan => Plan, Outcome => Decision);
         Check (Decision = CCL.IPC.Patchbay.Authority_Denied and then not Plan.Approved,
                "patchbay rejects missing Stream_Connections 3-way approval");

         --  Wrong direction (Inlet -> Inlet) -> Wrong_Direction!
         CCL.IPC.Patchbay.Plan_Splice
           (Source_Port => Mixer_In, Dest_Port => Mixer_In,
            Source_Domain => Domain_User, Dest_Domain => Domain_User,
            Cross_Domain_Approved => False,
            Controller_Instance => 1, Binding => Bind_Ref,
            Source_Ref => Src_Ref, Dest_Ref => Dst_Ref,
            Evidence => Make_Approvals (Synth_Out, Mixer_In, Allow_All => True),
            Plan => Plan, Outcome => Decision);
         Check (Decision = CCL.IPC.Patchbay.Wrong_Direction and then not Plan.Approved,
                "patchbay rejects Inlet -> Inlet wiring");

         --  Schema mismatch: LogItem outlet -> Audio_Samples_48k inlet!
         CCL.IPC.Client.Find_Port
           (Bus.Clients, "com.cubit-os.logstore.observer", "events", SC.Outlet, Log_Out, Found_Port);
         Check (Found_Port, "find logstore observer outlet events");

         CCL.IPC.Patchbay.Plan_Splice
           (Source_Port => Log_Out, Dest_Port => Mixer_In,
            Source_Domain => Domain_User, Dest_Domain => Domain_User,
            Cross_Domain_Approved => False,
            Controller_Instance => 1, Binding => Bind_Ref,
            Source_Ref => Src_Ref, Dest_Ref => Dst_Ref,
            Evidence => Make_Approvals (Log_Out, Mixer_In, Allow_All => True),
            Plan => Plan, Outcome => Decision);
         Check (Decision = CCL.IPC.Patchbay.Element_Schema_Mismatch and then not Plan.Approved,
                "patchbay rejects LogItem outlet -> Audio_Samples_48k inlet");

         --  Ring mode mismatch: Broadcast LogItem outlet -> Lossless LogItem inlet!
         CCL.IPC.Client.Find_Port
           (Bus.Clients, "com.cubit-os.logstore.publisher", "records", SC.Inlet, Log_In, Found_Port);
         Check (Found_Port and then Log_In.Producers = CCL.IPC.Multiple_Producers,
                "find logstore publisher inlet records (Multiple_Producers)");

         CCL.IPC.Patchbay.Plan_Splice
           (Source_Port => Log_Out, Dest_Port => Log_In,
            Source_Domain => Domain_User, Dest_Domain => Domain_User,
            Cross_Domain_Approved => False,
            Controller_Instance => 1, Binding => Bind_Ref,
            Source_Ref => Src_Ref, Dest_Ref => Dst_Ref,
            Evidence => Make_Approvals (Log_Out, Log_In, Allow_All => True),
            Plan => Plan, Outcome => Decision);
         Check (Decision = CCL.IPC.Patchbay.Ring_Mode_Mismatch and then not Plan.Approved,
                "patchbay rejects Broadcast -> Lossless ring mode mismatch");
      end;

      --  ====================================================================
      --  Test 7: Verify live CCL.IPC.Logstore_Contract descriptors & FIPS keys
      --  ====================================================================
      declare
         Live_Types : CCL.Types.Registry;
         Live_Ok    : Boolean;
         Live_Cat   : CCL.Catalog.Interface_Catalog := CCL.Catalog.Empty_Catalog;
         Obs_Ep, Ctl_Ep, Pub_Ep : CCL.IPC.Descriptors.Parsed_Endpoint;
         P_Stat     : CCL.IPC.Descriptors.Parse_Status;
         S_Ref, E_Ref, L_Ref : CCL.Types.Type_Reference;
         S_Key, E_Key, L_Key : CCL.Objects.Schema_Key;
         Hex : constant String := "0123456789ABCDEF";
         function H64 (W : Unsigned_64) return String is
            S : String (1 .. 16);
            V : Unsigned_64 := W;
         begin
            for I in reverse 1 .. 16 loop
               S (I) := Hex (Natural (V and 15) + 1);
               V := Shift_Right (V, 4);
            end loop;
            return "16#" & S (1 .. 4) & "_" & S (5 .. 8) & "_" & S (9 .. 12) & "_" & S (13 .. 16) & "#";
         end H64;
         function KImg (K : CCL.Objects.Schema_Key) return String is
           ("[" & H64 (K (0)) & ", " & H64 (K (1)) & ", " & H64 (K (2)) & ", " & H64 (K (3)) & "]");
      begin
         CCL.Interface_Sources.Declare_Types (CCL.Interfaces.Logs.TYPE_SOURCE, Live_Types, Live_Ok);
         Check (Live_Ok, "declare live CCL.Interfaces.Logs.TYPE_SOURCE");
         CCL.IPC.Descriptors.Resolve_Type_Spec (Live_Types, "Severity", S_Ref);
         CCL.IPC.Descriptors.Resolve_Type_Spec (Live_Types, "LogEntry", E_Ref);
         CCL.IPC.Descriptors.Resolve_Type_Spec (Live_Types, "List<LogItem>", L_Ref);
         S_Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Live_Types, S_Ref);
         E_Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Live_Types, E_Ref);
         L_Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Live_Types, L_Ref);
         if S_Key /= CCL.IPC.Logstore_Contract.SEVERITY_SCHEMA_KEY then
            Put_Line ("EXPECTED SEVERITY_SCHEMA_KEY => " & KImg (S_Key));
         end if;
         if E_Key /= CCL.IPC.Logstore_Contract.LOG_ENTRY_SCHEMA_KEY then
            Put_Line ("EXPECTED LOG_ENTRY_SCHEMA_KEY => " & KImg (E_Key));
         end if;
         if L_Key /= CCL.IPC.Logstore_Contract.LIST_LOGITEM_SCHEMA_KEY then
            Put_Line ("EXPECTED LIST_LOGITEM_SCHEMA_KEY => " & KImg (L_Key));
         end if;
         Check (S_Key = CCL.IPC.Logstore_Contract.SEVERITY_SCHEMA_KEY,
                "live Logstore_Contract SEVERITY_SCHEMA_KEY matches Canonical_Schema_Key");
         Check (E_Key = CCL.IPC.Logstore_Contract.LOG_ENTRY_SCHEMA_KEY,
                "live Logstore_Contract LOG_ENTRY_SCHEMA_KEY matches Canonical_Schema_Key");
         Check (L_Key = CCL.IPC.Logstore_Contract.LIST_LOGITEM_SCHEMA_KEY,
                "live Logstore_Contract LIST_LOGITEM_SCHEMA_KEY matches Canonical_Schema_Key");

         --  Also verify all 3 live descriptors coexist cleanly alongside static CCL.Interfaces.Logs!
         declare
            Log_Err : CCL.Catalog.Catalog_Error;
            use type CCL.Catalog.Catalog_Error;
            use type CCL.IPC.Descriptors.Parse_Status;
         begin
            CCL.Interfaces.Logs.Publish (Live_Cat, Log_Err);
            Check (Log_Err = CCL.Catalog.Catalog_Valid, "publish static logs.*");
            CCL.IPC.Descriptors.Parse_And_Publish
              (CCL.IPC.Logstore_Contract.OBSERVER_DESCRIPTOR, Live_Cat, Obs_Ep, P_Stat);
            Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid and then Obs_Ep.Valid,
                   "live OBSERVER_DESCRIPTOR parses and coexists with static logs.*");
            CCL.IPC.Descriptors.Parse_And_Publish
              (CCL.IPC.Logstore_Contract.CONTROL_DESCRIPTOR, Live_Cat, Ctl_Ep, P_Stat);
            Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid and then Ctl_Ep.Valid,
                   "live CONTROL_DESCRIPTOR parses and coexists with static logs.*");
            CCL.IPC.Descriptors.Parse_And_Publish
              (CCL.IPC.Logstore_Contract.PUBLISHER_DESCRIPTOR, Live_Cat, Pub_Ep, P_Stat);
            Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid and then Pub_Ep.Valid,
                   "live PUBLISHER_DESCRIPTOR parses and coexists with static logs.*");
            declare
               Mod_Ep, Spam_Ep, Urg_Ep, Summ_Ep, Gen_Ep : CCL.IPC.Descriptors.Parsed_Endpoint;
               use type CCL.IPC.Wire.Payload_Kind;
            begin
               CCL.IPC.Descriptors.Parse_And_Publish
                 (CCL.IPC.Models_Contract.MODELS_DESCRIPTOR, Live_Cat, Mod_Ep, P_Stat);
               Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid
                      and then Mod_Ep.Valid
                      and then Mod_Ep.Op_Total = 9
                      and then (for all K in CCL.IPC.Op_Ordinal range 1 .. 9 =>
                                  Mod_Ep.Operations (K).Result_Kind = CCL.IPC.Wire.Object_Payload),
                      "Models_Contract Role 0 (control plane) parses with 9 Object_Payload ops");
               CCL.IPC.Descriptors.Parse_And_Publish
                 (CCL.IPC.Models_Contract.SPAM_DESCRIPTOR, Live_Cat, Spam_Ep, P_Stat);
               Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid
                      and then Spam_Ep.Valid and then Spam_Ep.Op_Total = 1
                      and then Spam_Ep.Operations (1).Arg_Kind = CCL.IPC.Wire.Object_Payload
                      and then Spam_Ep.Operations (1).Result_Kind = CCL.IPC.Wire.Object_Payload,
                      "Models_Contract Role 1 (email-spam-classifier) parses and coexists");
               CCL.IPC.Descriptors.Parse_And_Publish
                 (CCL.IPC.Models_Contract.URGENCY_DESCRIPTOR, Live_Cat, Urg_Ep, P_Stat);
               Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid
                      and then Urg_Ep.Valid and then Urg_Ep.Op_Total = 1,
                      "Models_Contract Role 2 (email-urgency) parses and coexists");
               CCL.IPC.Descriptors.Parse_And_Publish
                 (CCL.IPC.Models_Contract.SUMMARIZE_DESCRIPTOR, Live_Cat, Summ_Ep, P_Stat);
               Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid
                      and then Summ_Ep.Valid and then Summ_Ep.Op_Total = 1,
                      "Models_Contract Role 3 (text-summarizer) parses and coexists");
               CCL.IPC.Descriptors.Parse_And_Publish
                 (CCL.IPC.Models_Contract.GENERATE_DESCRIPTOR, Live_Cat, Gen_Ep, P_Stat);
               Check (P_Stat = CCL.IPC.Descriptors.Descriptor_Valid
                      and then Gen_Ep.Valid and then Gen_Ep.Op_Total = 1,
                      "Models_Contract Role 4 (generate) parses and coexists");
            end;
         end;

         --  ==================================================================
         --  TEST 11: Audio VST Contract + Typed Stream<AudioBlock_48k> |> Piping
         --           + Compile-time Type Rejection + VST_Audio_Ring & VST_DSP
         --  ==================================================================
         declare
            Audio_Types : CCL.Types.Registry;
            Audio_Ok    : Boolean;
            AB_Ref      : CCL.Types.Type_Reference;
            AB_Key      : CCL.Objects.Schema_Key;
            Audio_Cat   : CCL.Catalog.Interface_Catalog := CCL.Catalog.Empty_Catalog;
            Audio_Gr    : CCL.Catalog.Granted_Bindings;
            Audio_Bus   : Loopback_Bus;
            S_Osc, S_Filt, S_Fx, S_Scope, S_Mix, S_Log : CCL.IPC.Client.Endpoint_Slot;
            St          : CCL.IPC.Client.Attach_Status;
            Eval_Out    : CCL.Language.Interpretation_Result;
            Ring        : VST_Audio_Ring.Shared_Ring;
            Prod        : VST_Audio_Ring.Block_Rings.Producer :=
              VST_Audio_Ring.Block_Rings.New_Producer;
            Cons        : VST_Audio_Ring.Block_Rings.Consumer :=
              VST_Audio_Ring.Block_Rings.New_Consumer;
            Osc_S       : VST_DSP.Osc_State;
            Filt_S      : VST_DSP.Filter_State;
            FX_S        : VST_DSP.FX_State;
            Tx_Block, Rx_Block : VST_Audio_Ring.Audio_Block;
            Pushed, Taken : Boolean;
            Non_Zero    : Boolean := False;
         begin
            CCL.Interface_Sources.Declare_Types
              (CCL.IPC.Audio_Contract.AUDIO_BLOCK_TYPE_SOURCE, Audio_Types, Audio_Ok);
            Check (Audio_Ok, "declare AudioBlock_48k type");
            CCL.IPC.Descriptors.Resolve_Type_Spec (Audio_Types, "AudioBlock_48k", AB_Ref);
            AB_Key := CCL.IPC.Descriptors.Canonical_Schema_Key (Audio_Types, AB_Ref);
            if AB_Key /= CCL.IPC.Audio_Contract.AUDIO_BLOCK_SCHEMA_KEY then
               Put_Line ("EXPECTED AUDIO_BLOCK_SCHEMA_KEY => " & KImg (AB_Key));
            end if;
            Check (AB_Key = CCL.IPC.Audio_Contract.AUDIO_BLOCK_SCHEMA_KEY,
                   "Audio_Contract AUDIO_BLOCK_SCHEMA_KEY matches Canonical_Schema_Key");

            CCL.Catalog.Initialize (Audio_Gr);
            CCL.IPC.Client.Initialize (Audio_Bus.Clients);

            CCL.IPC.Client.Attach_From_Describe
              (Audio_Bus.Clients,
               CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Audio_Contract.OSC_DESCRIPTOR),
               Audio_Cat, Audio_Gr, S_Osc, St, Override_Name => "osc");
            Check (St = CCL.IPC.Client.Attached, "attach osc via Override_Name");

            CCL.IPC.Client.Attach_From_Describe
              (Audio_Bus.Clients,
               CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Audio_Contract.FILTER_DESCRIPTOR),
               Audio_Cat, Audio_Gr, S_Filt, St, Override_Name => "filter");
            Check (St = CCL.IPC.Client.Attached, "attach filter via Override_Name");

            CCL.IPC.Client.Attach_From_Describe
              (Audio_Bus.Clients,
               CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Audio_Contract.FX_DESCRIPTOR),
               Audio_Cat, Audio_Gr, S_Fx, St, Override_Name => "fx");
            Check (St = CCL.IPC.Client.Attached, "attach fx via Override_Name");

            CCL.IPC.Client.Attach_From_Describe
              (Audio_Bus.Clients,
               CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Audio_Contract.SCOPE_DESCRIPTOR),
               Audio_Cat, Audio_Gr, S_Scope, St, Override_Name => "scope");
            Check (St = CCL.IPC.Client.Attached, "attach scope via Override_Name");

            CCL.IPC.Client.Attach_From_Describe
              (Audio_Bus.Clients,
               CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Audio_Contract.MIXER_DESCRIPTOR),
               Audio_Cat, Audio_Gr, S_Mix, St, Override_Name => "mixer");
            Check (St = CCL.IPC.Client.Attached, "attach mixer via Override_Name");

            declare
               S_Usb : CCL.IPC.Client.Endpoint_Slot;
            begin
               CCL.IPC.Client.Attach_From_Describe
                 (Audio_Bus.Clients,
                  CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Audio_Contract.USB_AUDIO_DESCRIPTOR),
                  Audio_Cat, Audio_Gr, S_Usb, St, Override_Name => "usb-audio");
               Check (St = CCL.IPC.Client.Attached and then S_Usb /= 0,
                      "attach usb-audio via Override_Name");
            end;

            CCL.IPC.Client.Attach_From_Describe
              (Audio_Bus.Clients,
               CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Logstore_Contract.OBSERVER_DESCRIPTOR),
               Audio_Cat, Audio_Gr, S_Log, St, Override_Name => "logs");
            Check (St = CCL.IPC.Client.Attached, "attach logs alongside audio endpoints");
            pragma Unreferenced (S_Osc, S_Filt, S_Fx, S_Scope, S_Log);

            --  Pure CCL infix |> pipeline: 4 peer-to-peer splices in ONE expression!
            declare
               Lowered : constant String :=
                 CCL.Interactive.Lower ("(osc.out) |> filter.in |> fx.in |> scope.in |> mixer.in");
            begin
               Eval_With_IPC (Lowered, 50_000, Audio_Cat, Audio_Gr, Audio_Bus, Eval_Out);
               Check (Eval_Out.Status = CCL.Language.Succeeded,
                      "pure CCL (osc.out) |> filter.in |> fx.in |> scope.in |> mixer.in succeeds");
               Check (Audio_Bus.Splice_Count = 4,
                      "all 4 typed peer-to-peer splices executed in order");
               Check (Audio_Bus.Last_To = S_Mix,
                      "final splice terminated at mixer.in");
            end;

            --  Compile-time static type check rejects Stream<LogEntry> -> AudioBlock_48k Inlet!
            declare
               Bad_Lowered : constant String :=
                 CCL.Interactive.Lower ("(logs.events) |> filter.in");
            begin
               Eval_With_IPC (Bad_Lowered, 50_000, Audio_Cat, Audio_Gr, Audio_Bus, Eval_Out);
               Check (Eval_Out.Status /= CCL.Language.Succeeded,
                      "CCL type checker rejects (logs.events) |> filter.in at compile time");
               Check (Audio_Bus.Splice_Count = 4,
                      "rejected pipe executed zero IPC splices");
            end;

            --  USB MIDI -> Synth / Filter MIDI inlets (Stream<MIDI_Event>) succeed!
            declare
               Midi_Osc : constant String :=
                 CCL.Interactive.Lower ("(usb-audio.midi) |> osc.midi");
               Midi_Flt : constant String :=
                 CCL.Interactive.Lower ("(usb-audio.midi) |> filter.midi");
               Usb_Aud  : constant String :=
                 CCL.Interactive.Lower ("(usb-audio.audio) |> filter.in |> mixer.in");
               Bad_Midi : constant String :=
                 CCL.Interactive.Lower ("(usb-audio.midi) |> filter.in");
            begin
               Eval_With_IPC (Midi_Osc, 50_000, Audio_Cat, Audio_Gr, Audio_Bus, Eval_Out);
               Check (Eval_Out.Status = CCL.Language.Succeeded,
                      "pure CCL (usb-audio.midi) |> osc.midi succeeds");
               Eval_With_IPC (Midi_Flt, 50_000, Audio_Cat, Audio_Gr, Audio_Bus, Eval_Out);
               Check (Eval_Out.Status = CCL.Language.Succeeded,
                      "pure CCL (usb-audio.midi) |> filter.midi succeeds");
               Eval_With_IPC (Usb_Aud, 50_000, Audio_Cat, Audio_Gr, Audio_Bus, Eval_Out);
               Check (Eval_Out.Status = CCL.Language.Succeeded,
                      "pure CCL (usb-audio.audio) |> filter.in |> mixer.in succeeds");
               Check (Audio_Bus.Splice_Count = 8,
                      "all 4 USB Audio/MIDI splices executed (total 8)");
               Eval_With_IPC (Bad_Midi, 50_000, Audio_Cat, Audio_Gr, Audio_Bus, Eval_Out);
               Check (Eval_Out.Status /= CCL.Language.Succeeded,
                      "CCL type checker rejects (usb-audio.midi) |> filter.in (MIDI -> Audio mismatch)");
               Check (Audio_Bus.Splice_Count = 8,
                      "rejected MIDI -> Audio pipe executed zero IPC splices");
            end;

            --  Verify VST_Audio_Ring FIFO + VST_DSP signal chain.
            VST_Audio_Ring.Initialize_Header (Ring.Header, Generation => 1);
            VST_DSP.Render_Osc (Osc_S, Produced_TSC => 12_345, Generation => 1, Block => Tx_Block);
            VST_DSP.Process_Filter (Filt_S, Tx_Block);
            VST_DSP.Process_FX (FX_S, Tx_Block);
            VST_Audio_Ring.Try_Push (Prod, Ring, Tx_Block, Pushed);
            Check (Pushed, "VST_Audio_Ring.Try_Push succeeds");
            VST_Audio_Ring.Try_Take (Cons, Ring, Rx_Block, Taken);
            Check (Taken and then Rx_Block.Produced_TSC = 12_345,
                   "VST_Audio_Ring.Try_Take preserves audio block & Produced_TSC");
            for S of Rx_Block.Samples loop
               if S /= 0 then
                  Non_Zero := True;
                  exit;
               end if;
            end loop;
            Check (Non_Zero, "VST_DSP osc -> filter -> fx produces live non-zero stereo audio");
         end;
      end;

      --  ====================================================================
      --  Test 12: Transparent Capability_Scoped Trust Domain admission &
      --           strongly-typed proc.* lifecycle interface + prelude shortcuts
      --  ====================================================================
      declare
         Cap_Srv    : CCL.IPC.Server.Instance;
         Role_Std   : CCL.IPC.Role_Index;
         Role_TCB   : CCL.IPC.Role_Index;
         Added_Cap  : Boolean;
         Freeze_Ok  : Boolean;
         Rep_Cap    : CCL.IPC.Wire.Reply_Envelope;
         Owner_Dom  : constant Domain_Identity := Domain_Identities.From_Word (2);
         Work_Dom   : constant Domain_Identity := Domain_Identities.From_Word (3);
         Proc_Cat   : CCL.Catalog.Interface_Catalog := CCL.Catalog.Empty_Catalog;
         Proc_Err   : CCL.Catalog.Catalog_Error;
         Proc_C     : CCL.Interfaces.Processes.Contracts;
         Proc_Ok    : Boolean;
         Proc_Img   : CCL.Objects.Image;
         Proc_Built : Boolean;
         Proc_Rec   : CCL.Interfaces.Processes.Spawned_Record;
         P_Res      : String (1 .. CCL.Console_Prelude.Maximum_Output);
         P_Len      : Natural;
         P_Match    : Boolean;
         use type CCL.Catalog.Catalog_Error;
         use type CCL.IPC.Server.Admission_Mode;
      begin
         --  Default Initialize is Capability_Scoped (zero Trust Domain config in apps!)
         CCL.IPC.Server.Initialize (Cap_Srv);
         Check (Cap_Srv.Policy = CCL.IPC.Server.Capability_Scoped,
                "CCL.IPC.Server.Initialize defaults to Capability_Scoped");
         CCL.IPC.Server.Add_Role
           (Cap_Srv, 16#BEEF_0001#, CCL.IPC.Standard,
            CCL.IPC.Audio_Contract.OSC_DESCRIPTOR, Role_Std, Added_Cap);
         Check (Added_Cap, "Capability_Scoped Add_Role Standard");
         CCL.IPC.Server.Add_Role
           (Cap_Srv, 16#BEEF_0002#, CCL.IPC.TCB_Hardware,
            CCL.IPC.Audio_Contract.MIXER_DESCRIPTOR, Role_TCB, Added_Cap);
         Check (Added_Cap, "Capability_Scoped Add_Role TCB_Hardware");
         CCL.IPC.Server.Add_Role
           (Cap_Srv, CCL.IPC.Server.Splice_Badge_For (7), CCL.IPC.Standard,
            CCL.IPC.Audio_Contract.OSC_DESCRIPTOR, Role_TCB, Added_Cap);
         Check (not Added_Cap, "Add_Role refuses reserved splice badge prefix");
         pragma Unreferenced (Role_Std, Role_TCB);

         --  Owner & Work domains transparently admitted with valid badge!
         CCL.IPC.Server.Handle_Describe (Cap_Srv, Owner_Dom, 16#BEEF_0001#, Rep_Cap);
         Check (Rep_Cap.Status = CCL.IPC.Wire.Reply_Ok,
                "Capability_Scoped transparently admits Owner Trust Domain");
         CCL.IPC.Server.Handle_Describe (Cap_Srv, Work_Dom, 16#BEEF_0001#, Rep_Cap);
         Check (Rep_Cap.Status = CCL.IPC.Wire.Reply_Ok,
                "Capability_Scoped transparently admits Work Trust Domain");

         --  Disjoint splice badge separation: Outlet_EP can NEVER invoke DESCRIBE
         --  or control-plane splice ops; control badge can NEVER forge ATTACH_RING!
         declare
            Splice_Tag : constant Unsigned_64 := CCL.IPC.Server.Splice_Badge_For (42);
            OK_Flag    : Boolean := False;
         begin
            CCL.IPC.Server.Handle_Describe (Cap_Srv, Owner_Dom, Splice_Tag, Rep_Cap);
            Check (Rep_Cap.Status = CCL.IPC.Wire.Reply_Access_Denied,
                   "Outlet_EP splice badge refused on DESCRIBE");

            CCL.IPC.Server.Validate_Splice_Control (Cap_Srv, Owner_Dom, 16#BEEF_0001#, OK_Flag);
            Check (OK_Flag, "Validate_Splice_Control accepts valid role badge in Owner domain");
            CCL.IPC.Server.Validate_Splice_Control (Cap_Srv, Owner_Dom, Splice_Tag, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Control refuses Outlet_EP splice badge");
            CCL.IPC.Server.Validate_Splice_Control (Cap_Srv, Owner_Dom, 0, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Control refuses zero badge");
            CCL.IPC.Server.Validate_Splice_Control (Cap_Srv, No_Domain, 16#BEEF_0001#, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Control refuses No_Domain");

            CCL.IPC.Server.Validate_Splice_Attach (Cap_Srv, Owner_Dom, Splice_Tag, 42, OK_Flag);
            Check (OK_Flag, "Validate_Splice_Attach accepts matching generation splice badge");
            CCL.IPC.Server.Validate_Splice_Attach (Cap_Srv, Owner_Dom, Splice_Tag, 99, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Attach refuses mismatched generation");
            CCL.IPC.Server.Validate_Splice_Attach (Cap_Srv, Owner_Dom, 16#BEEF_0001#, 42, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Attach refuses control role badge");
            CCL.IPC.Server.Validate_Splice_Attach (Cap_Srv, Owner_Dom, CCL.IPC.Server.Splice_Badge_For (0), 0, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Attach refuses generation 0");
         end;

         --  Still fail-closed against badge=0, No_Domain, TCB_Hardware, and frozen domains!
         CCL.IPC.Server.Handle_Describe (Cap_Srv, Owner_Dom, 0, Rep_Cap);
         Check (Rep_Cap.Status = CCL.IPC.Wire.Reply_Access_Denied,
                "Capability_Scoped refuses zero badge");
         CCL.IPC.Server.Handle_Describe (Cap_Srv, No_Domain, 16#BEEF_0001#, Rep_Cap);
         Check (Rep_Cap.Status = CCL.IPC.Wire.Reply_Access_Denied,
                "Capability_Scoped refuses No_Domain");
         CCL.IPC.Server.Handle_Describe (Cap_Srv, Owner_Dom, 16#BEEF_0002#, Rep_Cap);
         Check (Rep_Cap.Status = CCL.IPC.Wire.Reply_Access_Denied,
                "Capability_Scoped refuses TCB_Hardware role for non-System domain");
         CCL.IPC.Server.Freeze_Domain (Cap_Srv, Work_Dom, Freeze_Ok);
         Check (Freeze_Ok, "Freeze_Domain on Work_Dom succeeds");
         CCL.IPC.Server.Handle_Describe (Cap_Srv, Work_Dom, 16#BEEF_0001#, Rep_Cap);
         Check (Rep_Cap.Status = CCL.IPC.Wire.Reply_Access_Denied,
                "Capability_Scoped still enforces Freeze_Domain");
         declare
            OK_Flag : Boolean := False;
         begin
            CCL.IPC.Server.Validate_Splice_Control (Cap_Srv, Work_Dom, 16#BEEF_0001#, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Control enforces Freeze_Domain");
            CCL.IPC.Server.Validate_Splice_Attach
              (Cap_Srv, Work_Dom, CCL.IPC.Server.Splice_Badge_For (42), 42, OK_Flag);
            Check (not OK_Flag, "Validate_Splice_Attach enforces Freeze_Domain");
         end;

         --  Strongly-typed proc.* catalog publication & schema validation
         CCL.Interfaces.Processes.Define_Types (Proc_C, Proc_Ok);
         Check (Proc_Ok, "CCL.Interfaces.Processes.Define_Types succeeds");
         CCL.Interfaces.Processes.Publish (Proc_Cat, Proc_Err);
         Check (Proc_Err = CCL.Catalog.Catalog_Valid,
                "CCL.Interfaces.Processes.Publish succeeds");
         Proc_Rec.Pid := 42;
         Proc_Rec.Name (1 .. 3) := "osc";
         Proc_Rec.Name_Len := 3;
         Proc_Rec.Program (1 .. 11) := "vst-osc.app";
         Proc_Rec.Program_Len := 11;
         Proc_Rec.Ports (1 .. 3) := "out";
         Proc_Rec.Ports_Len := 3;
         CCL.Interfaces.Processes.Spawned_Value (Proc_C.Spawned, Proc_Rec, Proc_Img, Proc_Built);
         Check (Proc_Built, "Spawned_Process object builds and validates");

         --  Prelude shortcuts expand cleanly to typed Spawn_Process (1-arg and 2-arg)
         CCL.Console_Prelude.Expand_Leading ("spawn", "osc vst-osc.app", False, P_Res, P_Len, P_Match);
         Check (P_Match and then P_Res (1 .. P_Len) =
                  "(proc.spawn (Spawn_Process name => ""osc"" program => ""vst-osc.app""))",
                "prelude `spawn osc vst-osc.app` expands to typed Spawn_Process");
         CCL.Console_Prelude.Expand_Leading ("spawn", "vst-osc.app", False, P_Res, P_Len, P_Match);
         Check (P_Match and then P_Res (1 .. P_Len) =
                  "(proc.spawn (Spawn_Process name => ""vst-osc"" program => ""vst-osc.app""))",
                "prelude 1-arg `spawn vst-osc.app` derives clean name");
         CCL.Console_Prelude.Expand_Leading ("stop", "osc", False, P_Res, P_Len, P_Match);
         Check (P_Match and then P_Res (1 .. P_Len) = "(proc.stop ""osc"")",
                "prelude `stop osc` expands to (proc.stop ""osc"")");
         CCL.Console_Prelude.Expand_Leading ("disconnect", "osc", False, P_Res, P_Len, P_Match);
         Check (P_Match and then P_Res (1 .. P_Len) = "(proc.disconnect ""osc"")",
                "prelude `disconnect osc` expands to (proc.disconnect ""osc"")");

         --  Rich field-name + field-type tooltips via CCL.Completions
         declare
            Comp : CCL.Completions.Result;
         begin
            CCL.Completions.Complete (Proc_Cat, "(proc.spawn ", ' ', Comp);
            Check (Comp.Signature_Visible
                   and then CCL.Completions.Describe (Comp.Signature, Comp.Signature_Origin) =
                     "(proc.spawn (Spawn_Process name:String program:String)) -> Spawned_Process",
                   "tooltip for proc.spawn shows record name, field names & types");

            CCL.Completions.Complete (Proc_Cat, "(Spawn_Process ", ' ', Comp);
            Check (Comp.Signature_Visible
                   and then CCL.Completions.Describe (Comp.Signature, Comp.Signature_Origin) =
                     "(Spawn_Process name:String program:String) -> Spawn_Process",
                   "tooltip for Spawn_Process constructor shows field names & types");

            CCL.Completions.Complete (Proc_Cat, "(proc.attached ", ' ', Comp);
            Check (Comp.Signature_Visible
                   and then CCL.Completions.Describe (Comp.Signature, Comp.Signature_Origin) =
                     "(proc.attached) -> List<Spawned_Process>",
                   "tooltip for proc.attached shows List<Spawned_Process>");
         end;
      end;

      --  ====================================================================
      --  Test 14: Multiple aliased instances of identical descriptor (s1, s2)
      --  ====================================================================
      declare
         Multi_Reg    : CCL.IPC.Client.Registry;
         Multi_Cat    : CCL.Catalog.Interface_Catalog := CCL.Catalog.Empty_Catalog;
         Multi_Grants : CCL.Catalog.Granted_Bindings;
         Scope_Desc   : constant CCL.IPC.Wire.Reply_Envelope :=
           CCL.IPC.Wire.Ok_Text_Reply (CCL.IPC.Audio_Contract.SCOPE_DESCRIPTOR);
         Slot_1, Slot_2 : CCL.IPC.Client.Endpoint_Slot;
         Stat_1, Stat_2 : CCL.IPC.Client.Attach_Status;
         Res_1, Res_2   : CCL.Catalog.Resolved_Operation;
         Found_1, Found_2 : Boolean;
         Bind_1, Bind_2 : Unsigned_32;
         GFound_1, GFound_2 : Boolean;
      begin
         CCL.IPC.Client.Initialize (Multi_Reg);
         CCL.IPC.Client.Attach_From_Describe
           (Multi_Reg, Scope_Desc, Multi_Cat, Multi_Grants, Slot_1, Stat_1,
            Override_Name => "s1");
         CCL.IPC.Client.Attach_From_Describe
           (Multi_Reg, Scope_Desc, Multi_Cat, Multi_Grants, Slot_2, Stat_2,
            Override_Name => "s2");
         Check (Stat_1 = CCL.IPC.Client.Attached and then Stat_2 = CCL.IPC.Client.Attached,
                "attaching two aliased instances (s1, s2) of identical descriptor succeeds");
         Check (Slot_1 /= Slot_2,
                "aliased instances s1 and s2 receive distinct endpoint slots");

         CCL.Catalog.Resolve (Multi_Cat, "s1.set-label", Res_1, Found_1);
         CCL.Catalog.Resolve (Multi_Cat, "s2.set-label", Res_2, Found_2);
         Check (Found_1 and then Found_2,
                "both s1.set-label and s2.set-label resolve in catalog");

         CCL.Catalog.Find_Granted_Binding (Multi_Grants, Res_1, Bind_1, GFound_1);
         CCL.Catalog.Find_Granted_Binding (Multi_Grants, Res_2, Bind_2, GFound_2);
         Check (GFound_1 and then GFound_2 and then Bind_1 /= Bind_2,
                "s1.set-label and s2.set-label bind to distinct runtime bindings");
      end;

      if Failed /= 0 then
         Put_Line (Natural'Image (Failed) & " CCL.IPC test(s) failed");
         raise Program_Error;
      else
         Put_Line ("All CCL.IPC tests passed");
      end if;
   end Run;
end IPC_Tests;
