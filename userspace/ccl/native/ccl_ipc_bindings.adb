pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Failures;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Services;
with CuBit.Launching;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_IDs;
with CuBit.Protocols;
with CuBit.Protocols.Stream_Connections;
with CCL.Interfaces.Processes;
with CCL.IPC.Models_Contract;
with CCL.IPC.Patchbay;
with CCL.IPC.Wire;
with CCL.Objects;
with CCL.Types;
with CCL_Native_Bindings;
with VST_Introducer;

package body CCL_IPC_Bindings is
   package Proc_Iface renames CCL.Interfaces.Processes;
   package MC         renames CCL.IPC.Models_Contract;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;
   use type CCL.IPC.Client.Attach_Status;
   use type CCL.IPC.Wire.Reply_Status;
   use type CuBit.Handles.IPC.Carried_Kind;

   CALL_TIMEOUT_MS : constant Unsigned_64 := 5_000;

   MAX_STARTED : constant := 8;
   subtype Start_Index is Natural range 1 .. MAX_STARTED;

   type Spawned_Child is record
      Active      : Boolean := False;
      Pid         : Integer_64 := 0;
      Name        : Proc_Iface.Alias_Text   := [others => ' '];
      Name_Len    : Natural range 0 .. Proc_Iface.MAX_ALIAS   := 0;
      Program     : Proc_Iface.Program_Text := [others => ' '];
      Program_Len : Natural range 0 .. Proc_Iface.MAX_PROGRAM := 0;
      EP          : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Child       : CuBit.Launching.Child;
      Describe    : CCL.IPC.Wire.Reply_Envelope;
   end record;

   Spawned_List      : array (Start_Index) of Spawned_Child := [others => <>];

   MAX_MODEL_IFACES : constant := 6;
   subtype Model_Iface_Index is Natural range 1 .. MAX_MODEL_IFACES;

   type Opened_Model_Iface is record
      Active    : Boolean := False;
      Id        : Unsigned_64 := 0;
      Alias     : String (1 .. 32) := [others => ' '];
      Alias_Len : Natural range 0 .. 32 := 0;
      EP        : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Describe  : CCL.IPC.Wire.Reply_Envelope;
   end record;

   Model_Ifaces      : array (Model_Iface_Index) of Opened_Model_Iface := [others => <>];
   Pending_Refresh   : Boolean := False;
   Next_Splice_Gen   : Unsigned_64 := 1;
   Proc_Contracts    : Proc_Iface.Contracts;
   Proc_Contracts_Ok : Boolean := False;

   Launcher : constant CuBit.Launching.Launcher :=
     CuBit.Launching.Using
       (CuBit.Handles.Services.Process_Manager.Optional_Named ("process-manager"));

   Registry  : CCL.IPC.Client.Registry;
   Endpoints : array (CCL.IPC.Client.Endpoint_Slot) of CuBit.Handles.Endpoint :=
     [others => CuBit.Handles.No_Endpoint];
   Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;

   Active_Edges : Stream_Edge_Array := [others => <>];
   Topology_Ver : Unsigned_64 := 1;

   procedure Copy_Str (Dest : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Dest'Length, Src'Length);
   begin
      Dest := [others => ' '];
      if N > 0 then
         Dest (Dest'First .. Dest'First + N - 1) :=
           Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Copy_Str;

   procedure Record_Edge
     (From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index;
      Gen       : Unsigned_64)
   is
      From_EP : constant String := CCL.IPC.Image (Registry.Slots (From_Slot).Endpoint.Name);
      To_EP   : constant String := CCL.IPC.Image (Registry.Slots (To_Slot).Endpoint.Name);
      FP_Spec : CCL.IPC.Port_Contract renames Registry.Slots (From_Slot).Endpoint.Ports (From_Port);
      TP_Spec : CCL.IPC.Port_Contract renames Registry.Slots (To_Slot).Endpoint.Ports (To_Port);
      FP_Name : constant String := CCL.Types.Image (FP_Spec.Name);
      TP_Name : constant String := CCL.Types.Image (TP_Spec.Name);
      Ty_Name : constant String := CCL.Types.Image (FP_Spec.Element_Type_Name);
      Slot_Ix : Natural := 0;
   begin
      --  Channel_Key = 0 replaces any existing edge targeting (To_EP, TP_Name).
      for I in Active_Edges'Range loop
         if Active_Edges (I).Active then
            if Active_Edges (I).To_Name_Len = To_EP'Length
              and then Active_Edges (I).To_Name (1 .. Active_Edges (I).To_Name_Len) = To_EP
              and then Active_Edges (I).To_Port_Len = TP_Name'Length
              and then Active_Edges (I).To_Port_Name (1 .. Active_Edges (I).To_Port_Len) = TP_Name
            then
               Active_Edges (I).Active := False;
               if Slot_Ix = 0 then
                  Slot_Ix := I;
               end if;
            end if;
         elsif Slot_Ix = 0 then
            Slot_Ix := I;
         end if;
      end loop;

      if Slot_Ix > 0 then
         Active_Edges (Slot_Ix) := (others => <>);
         Active_Edges (Slot_Ix).Active := True;
         Active_Edges (Slot_Ix).From_Slot := From_Slot;
         Active_Edges (Slot_Ix).From_Port := From_Port;
         Active_Edges (Slot_Ix).To_Slot := To_Slot;
         Active_Edges (Slot_Ix).To_Port := To_Port;
         Active_Edges (Slot_Ix).Generation := Gen;
         Active_Edges (Slot_Ix).Mode := FP_Spec.Mode;
         Active_Edges (Slot_Ix).Pages := FP_Spec.Pages;
         Copy_Str (Active_Edges (Slot_Ix).From_Name, Active_Edges (Slot_Ix).From_Name_Len, From_EP);
         Copy_Str (Active_Edges (Slot_Ix).From_Port_Name, Active_Edges (Slot_Ix).From_Port_Len, FP_Name);
         Copy_Str (Active_Edges (Slot_Ix).To_Name, Active_Edges (Slot_Ix).To_Name_Len, To_EP);
         Copy_Str (Active_Edges (Slot_Ix).To_Port_Name, Active_Edges (Slot_Ix).To_Port_Len, TP_Name);
         Copy_Str (Active_Edges (Slot_Ix).Type_Name, Active_Edges (Slot_Ix).Type_Len, Ty_Name);
         Topology_Ver := Topology_Ver + 1;
      end if;
   end Record_Edge;

   procedure Remove_Edges_For (Name : String) is
      Changed : Boolean := False;
   begin
      for I in Active_Edges'Range loop
         if Active_Edges (I).Active then
            if (Active_Edges (I).From_Name_Len = Name'Length
                and then Active_Edges (I).From_Name (1 .. Active_Edges (I).From_Name_Len) = Name)
              or else
               (Active_Edges (I).To_Name_Len = Name'Length
                and then Active_Edges (I).To_Name (1 .. Active_Edges (I).To_Name_Len) = Name)
            then
               Active_Edges (I).Active := False;
               Changed := True;
            end if;
         end if;
      end loop;
      if Changed then
         Topology_Ver := Topology_Ver + 1;
      end if;
   end Remove_Edges_For;

   function Make_Text (S : String) return CCL.Host_Values.Text is
      T  : CCL.Host_Values.Text;
      OK : Boolean;
   begin
      CCL.Host_Values.Copy_Text (S, T, OK);
      if not OK then
         T.Length := 0;
      end if;
      return T;
   end Make_Text;

   procedure Ensure_Loan (OK : out Boolean) is
   begin
      if CuBit.Memory_Loans.Ready (Loan) then
         OK := True;
      else
         CuBit.Memory_Loans.Create_Mapped (CCL.IPC.Wire.Loan_Pages, Loan, OK);
      end if;
   end Ensure_Loan;

   procedure Round_Trip
     (Target     : CuBit.Handles.Endpoint;
      Request    : CCL.IPC.Wire.Request_Envelope;
      Reply      : out CCL.IPC.Wire.Reply_Envelope;
      No_Timeout : Boolean := False)
   is
      Loan_Ok  : Boolean;
      Call_Ok  : Boolean;
      Msg      : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Rep_Msg  : CuBit.Messages.Message;
      Now_Ms   : Unsigned_64;
      Deadline : Unsigned_64;
   begin
      Reply := CCL.IPC.Wire.Failed_Reply
        (CuBit.Failures.Failed (CuBit.Failures.Unavailable, "ipc service unavailable"));

      if not CuBit.Handles.Valid (Target) then
         return;
      end if;

      Ensure_Loan (Loan_Ok);
      if not Loan_Ok then
         Reply := CCL.IPC.Wire.Failed_Reply
           (CuBit.Failures.Failed (CuBit.Failures.Exhausted, "could not allocate ipc loan buffer"));
         return;
      end if;

      declare
         Req_Overlay : CCL.IPC.Wire.Request_Envelope
           with Import, Address => Loan.Base;
      begin
         Req_Overlay := Request;
      end;

      Msg.tag :=
        (label    => CuBit.Protocols.CCL_IPC_LABEL,
         length   => 1,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words (0) := CuBit.Protocols.CCL_IPC_VERSION;

      if No_Timeout then
         Deadline := CuBit.Messages.Wait_Forever;
      else
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Deadline := (if Now_Ms <= Unsigned_64'Last - CALL_TIMEOUT_MS
                      then Now_Ms + CALL_TIMEOUT_MS
                      else Unsigned_64'Last);
      end if;

      CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Item     => Loan,
         Writable => True,
         Request  => Msg,
         Reply    => Rep_Msg,
         OK       => Call_Ok,
         Deadline => Deadline);
      CuBit.Memory_Loans.Revoke_Peers (Loan);

      if not Call_Ok or else Rep_Msg.tag.label /= 16#F000# then
         return;
      end if;

      declare
         Rep_Overlay : CCL.IPC.Wire.Reply_Envelope
           with Import, Address => Loan.Base;
      begin
         Reply := Rep_Overlay;
      end;
   end Round_Trip;

   function Is_Model_Endpoint (EP_Name : String) return Boolean is
     (EP_Name = "models"
      or else EP_Name = "email-spam-classifier"
      or else EP_Name = "email-urgency"
      or else EP_Name = "text-summarizer"
      or else EP_Name = "generate");

   type Native_Transport_Context is null record;

   procedure Invoke_Slot
     (Context : in out Native_Transport_Context;
      Slot    : CCL.IPC.Client.Endpoint_Slot;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      pragma Unreferenced (Context);
      EP_Name : constant String := CCL.IPC.Image (Registry.Slots (Slot).Endpoint.Name);
   begin
      Round_Trip
        (Endpoints (Slot), Request, Reply,
         No_Timeout => Is_Model_Endpoint (EP_Name));
   end Invoke_Slot;

   procedure Splice_Slot
     (Context   : in out Native_Transport_Context;
      From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index;
      Plan      : CCL.IPC.Patchbay.Ring_Wiring_Plan;
      OK        : out Boolean;
      Detail    : out CCL.Host_Values.Text)
   is
      pragma Unreferenced (Context, Plan);
      Gen : constant Unsigned_64 := Next_Splice_Gen;
   begin
      Next_Splice_Gen := Next_Splice_Gen + 1;
      VST_Introducer.Splice_Endpoints
        (Producer_EP => Endpoints (From_Slot),
         Outlet_Port => Positive (From_Port),
         Consumer_EP => Endpoints (To_Slot),
         Inlet_Port  => Positive (To_Port),
         Generation  => Gen,
         Channel_Key => 0,
         OK          => OK);
      if OK then
         Record_Edge (From_Slot, From_Port, To_Slot, To_Port, Gen);
         Detail := Make_Text ("spliced");
      else
         Detail := Make_Text ("peer-to-peer stream splice failed");
      end if;
   end Splice_Slot;

   procedure Dispatch_Native is new CCL.IPC.Client.Dispatch_Call
     (Transport_Context => Native_Transport_Context,
      Invoke_Transport  => Invoke_Slot,
      Splice_Transport  => Splice_Slot);

   procedure Probe_Endpoint
     (Target        : CuBit.Handles.Endpoint;
      Catalog       : in out CCL.Catalog.Interface_Catalog;
      Grants        : in out CCL.Catalog.Granted_Bindings;
      Override_Name : String := "")
   is
      Desc_Rep : CCL.IPC.Wire.Reply_Envelope;
      Slot     : CCL.IPC.Client.Endpoint_Slot;
      Status   : CCL.IPC.Client.Attach_Status;
   begin
      if not CuBit.Handles.Valid (Target) then
         return;
      end if;
      Round_Trip (Target, CCL.IPC.Wire.Describe_Request, Desc_Rep);
      CCL.IPC.Client.Attach_From_Describe
        (Registry, Desc_Rep, Catalog, Grants, Slot, Status,
         Override_Name => Override_Name);
      if Status = CCL.IPC.Client.Attached then
         Endpoints (Slot) := Target;
      end if;
   end Probe_Endpoint;

   procedure Grant_Process_Lifecycle
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings)
   is
      Err   : CCL.Catalog.Catalog_Error;
      Res   : CCL.Catalog.Resolved_Operation;
      Found : Boolean;
      G_Res : CCL.Catalog.Grant_Result := CCL.Catalog.Grant_Added;
      pragma Warnings (Off, G_Res);
   begin
      if not Proc_Contracts_Ok then
         Proc_Iface.Define_Types (Proc_Contracts, Proc_Contracts_Ok);
      end if;
      CCL.Catalog.Resolve (Catalog, "proc.spawn", Res, Found);
      if not Found then
         Proc_Iface.Publish (Catalog, Err);
         if Err /= CCL.Catalog.Catalog_Valid then
            return;
         end if;
      end if;
      for Op in Proc_Iface.Lifecycle_Operation loop
         CCL.Catalog.Resolve (Catalog, "proc." & Proc_Iface.Name (Op), Res, Found);
         if Found then
            CCL.Catalog.Install (Grants, Res, Proc_Iface.Binding_Of (Op), G_Res);
         end if;
      end loop;
   end Grant_Process_Lifecycle;

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean)
   is
      Slot   : CCL.IPC.Client.Endpoint_Slot;
      Status : CCL.IPC.Client.Attach_Status;
   begin
      Pending_Refresh := False;
      CCL.IPC.Client.Initialize (Registry);
      Endpoints := [others => CuBit.Handles.No_Endpoint];

      --  Grant proc.spawn, proc.stop, proc.disconnect, proc.attached on the
      --  existing `proc` interface (proc.list is granted by CCL_Process_Bindings).
      Grant_Process_Lifecycle (Catalog, Grants);

      --  Discover live self-describing services permitted by startup grants.
      if CCL_Native_Bindings.Log_Observer.Present then
         Probe_Endpoint
           (CuBit.Handles.Services.Log_Observer.Handle (CCL_Native_Bindings.Log_Observer.Value),
            Catalog, Grants);
      end if;
      Probe_Endpoint (CCL_Native_Bindings.Log_Control, Catalog, Grants);
      Probe_Endpoint (CCL_Native_Bindings.Mixer, Catalog, Grants, Override_Name => "mixer");
      Probe_Endpoint (CCL_Native_Bindings.USB_Audio, Catalog, Grants, Override_Name => "usb-audio");
      Probe_Endpoint (CCL_Native_Bindings.Models, Catalog, Grants, Override_Name => "models");

      --  Re-attach all spawned child processes from their cached DESCRIBE replies.
      for I in Start_Index loop
         if Spawned_List (I).Active and then CuBit.Handles.Valid (Spawned_List (I).EP) then
            CCL.IPC.Client.Attach_From_Describe
              (Registry,
               Spawned_List (I).Describe,
               Catalog,
               Grants,
               Slot,
               Status,
               Override_Name => Spawned_List (I).Name (1 .. Spawned_List (I).Name_Len));
            if Status = CCL.IPC.Client.Attached then
               Endpoints (Slot) := Spawned_List (I).EP;
            end if;
         end if;
      end loop;

      --  Re-attach all dynamically opened scoped model interface handles.
      for I in Model_Iface_Index loop
         if Model_Ifaces (I).Active and then CuBit.Handles.Valid (Model_Ifaces (I).EP) then
            CCL.IPC.Client.Attach_From_Describe
              (Registry,
               Model_Ifaces (I).Describe,
               Catalog,
               Grants,
               Slot,
               Status,
               Override_Name => Model_Ifaces (I).Alias (1 .. Model_Ifaces (I).Alias_Len));
            if Status = CCL.IPC.Client.Attached then
               Endpoints (Slot) := Model_Ifaces (I).EP;
            end if;
         end if;
      end loop;

      Topology_Ver := Topology_Ver + 1;
      Success := True;
   end Install;

   function Handles (Binding : Interfaces.Unsigned_32) return Boolean is
     (CCL.IPC.Client.Handles (Binding) or else Proc_Iface.Handles_Lifecycle (Binding));

   procedure Set_Record_Field
     (Dest : out String;
      Len  : out Natural;
      Src  : String)
   is
      Count : constant Natural := Natural'Min (Src'Length, Dest'Length);
   begin
      Dest := [others => ' '];
      if Count > 0 then
         Dest (Dest'First .. Dest'First + Count - 1) :=
           Src (Src'First .. Src'First + Count - 1);
      end if;
      Len := Count;
   end Set_Record_Field;

   procedure Format_Ports
     (Slot  : CCL.IPC.Client.Endpoint_Slot;
      Buf   : out Proc_Iface.Ports_Text;
      Len   : out Natural)
   is
      procedure Put (S : String) is
      begin
         for C of S loop
            exit when Len >= Buf'Last;
            Len := Len + 1;
            Buf (Len) := C;
         end loop;
      end Put;
   begin
      Buf := [others => ' '];
      Len := 0;
      for P in 1 .. Registry.Slots (Slot).Endpoint.Port_Total loop
         if P > 1 then
            Put (", ");
         end if;
         Put (CCL.Types.Image
           (Registry.Slots (Slot).Endpoint.Ports (CCL.IPC.Port_Index (P)).Name));
      end loop;
   end Format_Ports;

   procedure Extract_Ports_From_Describe
     (Desc_Text : String;
      Buf       : out Proc_Iface.Ports_Text;
      Len       : out Natural)
   is
      procedure Put (S : String) is
      begin
         for C of S loop
            exit when Len >= Buf'Last;
            Len := Len + 1;
            Buf (Len) := C;
         end loop;
      end Put;

      procedure Scan_Tag (Tag : String) is
         I : Integer := Desc_Text'First;
      begin
         while I + Tag'Length <= Desc_Text'Last loop
            if Desc_Text (I .. I + Tag'Length - 1) = Tag then
               declare
                  Q1 : Integer := I + Tag'Length;
                  Q2 : Integer := 0;
               begin
                  while Q1 <= Desc_Text'Last and then Desc_Text (Q1) /= '"' loop
                     Q1 := Q1 + 1;
                  end loop;
                  if Q1 < Desc_Text'Last then
                     Q2 := Q1 + 1;
                     while Q2 <= Desc_Text'Last and then Desc_Text (Q2) /= '"' loop
                        Q2 := Q2 + 1;
                     end loop;
                     if Q2 <= Desc_Text'Last and then Q2 > Q1 + 1 then
                        if Len > 0 then
                           Put (", ");
                        end if;
                        Put (Desc_Text (Q1 + 1 .. Q2 - 1));
                        I := Q2;
                     end if;
                  end if;
               end;
            end if;
            I := I + 1;
         end loop;
      end Scan_Tag;
   begin
      Buf := [others => ' '];
      Len := 0;
      Scan_Tag ("(Inlet ");
      Scan_Tag ("(Outlet ");
   end Extract_Ports_From_Describe;

   procedure Handle_Process_Spawn
     (Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      use type CuBit.Launching.Launch_Result;
      Name_Buf  : Proc_Iface.Alias_Text;
      Name_Len  : Natural := 0;
      Prog_Buf  : Proc_Iface.Program_Text;
      Prog_Len  : Natural := 0;
      Valid     : Boolean := False;
      Idx       : Natural := 0;
      EP        : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Ch        : CuBit.Launching.Child;
      OK        : Boolean := False;
      Desc      : CCL.IPC.Wire.Reply_Envelope;
      End_Res   : CuBit.Launching.Launch_Result := CuBit.Launching.Launched;
      Spawn_Rec : Proc_Iface.Spawned_Record;
      Img       : CCL.Objects.Image;
      Built     : Boolean := False;
      Child_Pid : Integer_64 := 0;
      pragma Warnings (Off, End_Res);
   begin
      Reply.Success := False;
      Reply.Value := CCL.Host_Values.Integer_Constant (0);

      if not Proc_Contracts_Ok then
         Reply.Why := CuBit.Failures.Failed
           (CuBit.Failures.Unavailable, "proc contracts unavailable");
         return;
      end if;

      Proc_Iface.Read_Spawn
        (Proc_Contracts.Spawn, Argument.Object,
         Name_Buf, Name_Len, Prog_Buf, Prog_Len, Valid);
      if not Valid then
         Reply.Why := CuBit.Failures.Failed
           (CuBit.Failures.Invalid_Argument,
            "Spawn_Process requires non-empty name and program");
         return;
      end if;

      declare
         Alias : constant String := Name_Buf (1 .. Name_Len);
         Prog  : constant String := Prog_Buf (1 .. Prog_Len);
      begin
         for I in Start_Index loop
            if Spawned_List (I).Active
              and then Spawned_List (I).Name_Len = Alias'Length
              and then Spawned_List (I).Name (1 .. Spawned_List (I).Name_Len) = Alias
            then
               Idx := I;
               exit;
            elsif not Spawned_List (I).Active and then Idx = 0 then
               Idx := I;
            end if;
         end loop;
         if Idx = 0 then
            Reply.Why := CuBit.Failures.Failed
              (CuBit.Failures.Exhausted, "spawned process table full (max 8)");
            return;
         end if;

         VST_Introducer.Spawn_Node (Launcher, Prog, EP, Ch, OK);
         if not OK then
            Reply.Why := CuBit.Failures.Failed
              (CuBit.Failures.Unavailable, "procmgr failed to launch " & Prog);
            return;
         end if;

         Round_Trip (EP, CCL.IPC.Wire.Describe_Request, Desc);
         if Desc.Status /= CCL.IPC.Wire.Reply_Ok then
            CuBit.Launching.End_Child (Ch, End_Res);
            Reply.Why := CuBit.Failures.Failed
              (CuBit.Failures.Unavailable,
               Prog & " refused or did not answer DESCRIBE (" &
               CCL.IPC.Wire.Reply_Status'Image (Desc.Status) & ")");
            return;
         end if;

         if Spawned_List (Idx).Active then
            VST_Introducer.Unsplice_Endpoint (Spawned_List (Idx).EP, 0, 1, 0);
            VST_Introducer.Unsplice_Endpoint (Spawned_List (Idx).EP, 1, 1, 0);
            Remove_Edges_For (Alias);
            CuBit.Launching.End_Child (Spawned_List (Idx).Child, End_Res);
         end if;

         Child_Pid := Integer_64 (CuBit.Process_IDs.To_Word (Ch.Process) and 16#FFFF_FFFF#);
         Spawned_List (Idx).Active := True;
         Spawned_List (Idx).Pid := Child_Pid;
         Set_Record_Field (Spawned_List (Idx).Name, Spawned_List (Idx).Name_Len, Alias);
         Set_Record_Field (Spawned_List (Idx).Program, Spawned_List (Idx).Program_Len, Prog);
         Spawned_List (Idx).EP := EP;
         Spawned_List (Idx).Child := Ch;
         Spawned_List (Idx).Describe := Desc;
         Pending_Refresh := True;

         Spawn_Rec.Pid := Child_Pid;
         Set_Record_Field (Spawn_Rec.Name, Spawn_Rec.Name_Len, Alias);
         Set_Record_Field (Spawn_Rec.Program, Spawn_Rec.Program_Len, Prog);
         Extract_Ports_From_Describe
           (Desc.Text_Result (1 .. Desc.Text_Length), Spawn_Rec.Ports, Spawn_Rec.Ports_Len);
         Proc_Iface.Spawned_Value (Proc_Contracts.Spawned, Spawn_Rec, Img, Built);
         if Built then
            Reply.Success := True;
            Reply.Value := CCL.Host_Values.Object_Constant (Img);
         else
            Reply.Why := CuBit.Failures.Failed
              (CuBit.Failures.Unavailable, "failed to construct Spawned_Process");
         end if;
      end;
   end Handle_Process_Spawn;

   procedure Handle_Process_Stop
     (Name  : String;
      Reply : out CCL.Host_Values.Call_Result)
   is
      use type CuBit.Launching.Launch_Result;
      End_Res : CuBit.Launching.Launch_Result := CuBit.Launching.Launched;
      Found   : Boolean := False;
      pragma Warnings (Off, End_Res);
   begin
      Reply.Success := False;
      Reply.Value := CCL.Host_Values.Integer_Constant (0);
      for I in Start_Index loop
         if Spawned_List (I).Active
           and then Spawned_List (I).Name_Len = Name'Length
           and then Spawned_List (I).Name (1 .. Spawned_List (I).Name_Len) = Name
         then
            VST_Introducer.Unsplice_Endpoint (Spawned_List (I).EP, 0, 1, 0);
            VST_Introducer.Unsplice_Endpoint (Spawned_List (I).EP, 1, 1, 0);
            Remove_Edges_For (Name);
            CuBit.Launching.End_Child (Spawned_List (I).Child, End_Res);
            Spawned_List (I).Active := False;
            Spawned_List (I).Pid := 0;
            Spawned_List (I).EP := CuBit.Handles.No_Endpoint;
            Pending_Refresh := True;
            Found := True;
            exit;
         end if;
      end loop;
      if not Found then
         Reply.Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Found, "no spawned process named " & Name);
         return;
      end if;
      Reply.Success := True;
      Reply.Value := CCL.Host_Values.Text_Constant (Make_Text ("stopped " & Name));
   end Handle_Process_Stop;

   procedure Handle_Process_Disconnect
     (Name  : String;
      Reply : out CCL.Host_Values.Call_Result)
   is
      Found : Boolean := False;
   begin
      Reply.Success := False;
      Reply.Value := CCL.Host_Values.Integer_Constant (0);
      if Name = "mixer" and then CuBit.Handles.Valid (CCL_Native_Bindings.Mixer) then
         VST_Introducer.Unsplice_Endpoint (CCL_Native_Bindings.Mixer, 0, 1, 0);
         Remove_Edges_For (Name);
         Found := True;
      elsif Name = "usb-audio" and then CuBit.Handles.Valid (CCL_Native_Bindings.USB_Audio) then
         VST_Introducer.Unsplice_Endpoint (CCL_Native_Bindings.USB_Audio, 0, 1, 0);
         VST_Introducer.Unsplice_Endpoint (CCL_Native_Bindings.USB_Audio, 1, 2, 0);
         VST_Introducer.Unsplice_Endpoint (CCL_Native_Bindings.USB_Audio, 1, 3, 0);
         Remove_Edges_For (Name);
         Found := True;
      else
         for I in Start_Index loop
            if Spawned_List (I).Active
              and then Spawned_List (I).Name_Len = Name'Length
              and then Spawned_List (I).Name (1 .. Spawned_List (I).Name_Len) = Name
            then
               VST_Introducer.Unsplice_Endpoint (Spawned_List (I).EP, 0, 1, 0);
               VST_Introducer.Unsplice_Endpoint (Spawned_List (I).EP, 0, 2, 0);
               VST_Introducer.Unsplice_Endpoint (Spawned_List (I).EP, 1, 1, 0);
               VST_Introducer.Unsplice_Endpoint (Spawned_List (I).EP, 1, 2, 0);
               VST_Introducer.Unsplice_Endpoint (Spawned_List (I).EP, 1, 3, 0);
               Remove_Edges_For (Name);
               Found := True;
               exit;
            end if;
         end loop;
      end if;

      if not Found then
         Reply.Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Found, "no active process named " & Name);
         return;
      end if;
      Reply.Success := True;
      Reply.Value := CCL.Host_Values.Text_Constant (Make_Text ("disconnected " & Name));
   end Handle_Process_Disconnect;

   procedure Handle_Process_Attached (Reply : out CCL.Host_Values.Call_Result) is
      Items : Proc_Iface.Spawned_Record_Array (1 .. CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS);
      Count : Natural := 0;
      Img   : CCL.Objects.Image;
      Built : Boolean := False;
   begin
      Reply.Success := False;
      Reply.Value := CCL.Host_Values.Integer_Constant (0);
      if not Proc_Contracts_Ok then
         Reply.Why := CuBit.Failures.Failed
           (CuBit.Failures.Unavailable, "proc contracts unavailable");
         return;
      end if;

      for Slot in CCL.IPC.Client.Endpoint_Slot loop
         if Registry.Slots (Slot).Active and then Count < Items'Last then
            Count := Count + 1;
            declare
               Name_Str : constant String :=
                 CCL.IPC.Image (Registry.Slots (Slot).Endpoint.Name);
               Prog_Set : Boolean := False;
            begin
               Items (Count).Pid := 0;
               Set_Record_Field (Items (Count).Name, Items (Count).Name_Len, Name_Str);
               for I in Start_Index loop
                  if Spawned_List (I).Active
                    and then Spawned_List (I).Name_Len = Name_Str'Length
                    and then Spawned_List (I).Name (1 .. Spawned_List (I).Name_Len) = Name_Str
                  then
                     Items (Count).Pid := Spawned_List (I).Pid;
                     Set_Record_Field
                       (Items (Count).Program, Items (Count).Program_Len,
                        Spawned_List (I).Program (1 .. Spawned_List (I).Program_Len));
                     Prog_Set := True;
                     exit;
                  end if;
               end loop;
               if not Prog_Set then
                  Set_Record_Field
                    (Items (Count).Program, Items (Count).Program_Len, "service");
               end if;
               Format_Ports (Slot, Items (Count).Ports, Items (Count).Ports_Len);
            end;
         end if;
      end loop;

      Proc_Iface.Spawned_List_Value (Proc_Contracts.Spawned_List, Items (1 .. Count), Img, Built);
      if Built then
         Reply.Success := True;
         Reply.Value := CCL.Host_Values.Object_Constant (Img);
      else
         Reply.Why := CuBit.Failures.Failed
           (CuBit.Failures.Unavailable, "failed to build List<Spawned_Process>");
      end if;
   end Handle_Process_Attached;

   procedure Attach_Model_Interface
     (Models_EP : CuBit.Handles.Endpoint;
      Name      : String)
   is
      Id       : constant Unsigned_64 := MC.Resolve_Interface_Id (Name);
      Alias    : constant String := MC.Interface_Alias (Id);
      Slot_Idx : Natural := 0;
      Msg      : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Carried  : CuBit.Handles.IPC.Carried;
      Tag      : CuBit.Messages.MessageTag;
      Now_Ms   : Unsigned_64;
      Desc_Rep : CCL.IPC.Wire.Reply_Envelope;
   begin
      if Id = 0 or else Alias'Length = 0 or else not CuBit.Handles.Valid (Models_EP) then
         return;
      end if;
      for I in Model_Iface_Index loop
         if Model_Ifaces (I).Active and then Model_Ifaces (I).Id = Id then
            return;
         elsif not Model_Ifaces (I).Active and then Slot_Idx = 0 then
            Slot_Idx := I;
         end if;
      end loop;
      if Slot_Idx = 0 then
         return;
      end if;

      Msg.tag :=
        (label    => MC.MODELS_OPEN_INTERFACE_LABEL,
         length   => 1,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words (0) := Id;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Tag := CuBit.Handles.IPC.Call_Accepting
        (Target   => Models_EP,
         Msg      => Msg,
         Deadline => (if Now_Ms <= Unsigned_64'Last - CALL_TIMEOUT_MS
                      then Now_Ms + CALL_TIMEOUT_MS else Unsigned_64'Last),
         Received => Carried);
      if Tag.label /= 16#F000# or else Carried.Kind /= CuBit.Handles.IPC.Present then
         return;
      end if;

      declare
         Acc : constant CuBit.Handles.IPC.Accepted_Endpoint :=
           CuBit.Handles.IPC.Accept_Endpoint (Carried);
      begin
         if not Acc.OK or else not CuBit.Handles.Valid (Acc.Value) then
            declare
               Ignore_C : constant CuBit.Handles.IPC.Close_Result :=
                 CuBit.Handles.IPC.Close (Carried);
               pragma Unreferenced (Ignore_C);
            begin
               return;
            end;
         end if;
         Round_Trip (Acc.Value, CCL.IPC.Wire.Describe_Request, Desc_Rep);
         if Desc_Rep.Status = CCL.IPC.Wire.Reply_Ok then
            Model_Ifaces (Slot_Idx).Active := True;
            Model_Ifaces (Slot_Idx).Id     := Id;
            Copy_Str (Model_Ifaces (Slot_Idx).Alias, Model_Ifaces (Slot_Idx).Alias_Len, Alias);
            Model_Ifaces (Slot_Idx).EP       := Acc.Value;
            Model_Ifaces (Slot_Idx).Describe := Desc_Rep;
            Pending_Refresh := True;
         else
            declare
               Ignore_C : constant CuBit.Handles.IPC.Close_Result :=
                 CuBit.Handles.IPC.Close (Acc.Value);
               pragma Unreferenced (Ignore_C);
            begin
               null;
            end;
         end if;
      end;
   end Attach_Model_Interface;

   procedure Invoke
     (Binding  : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      Ctx : Native_Transport_Context;
   begin
      if Binding = Proc_Iface.Binding_Of (Proc_Iface.Spawn) then
         Handle_Process_Spawn (Argument, Reply);
      elsif Binding = Proc_Iface.Binding_Of (Proc_Iface.Stop) then
         Handle_Process_Stop
           (Argument.Content.Data (1 .. Argument.Content.Length), Reply);
      elsif Binding = Proc_Iface.Binding_Of (Proc_Iface.Disconnect) then
         Handle_Process_Disconnect
           (Argument.Content.Data (1 .. Argument.Content.Length), Reply);
      elsif Binding = Proc_Iface.Binding_Of (Proc_Iface.Attached) then
         Handle_Process_Attached (Reply);
      else
         Dispatch_Native (Registry, Ctx, Binding, Argument, Reply);
         if Reply.Success
           and then CCL.IPC.Client.Handles (Binding)
           and then not CCL.IPC.Client.Is_Port_Binding (Binding)
           and then Argument.Kind = CCL.Host_Values.Text_Value
         then
            declare
               Slot : constant CCL.IPC.Client.Endpoint_Slot :=
                 CCL.IPC.Client.Slot_Of (Binding);
               Ord  : constant CCL.IPC.Op_Ordinal :=
                 CCL.IPC.Client.Ordinal_Of (Binding);
            begin
               if Registry.Slots (Slot).Active
                 and then CCL.IPC.Image (Registry.Slots (Slot).Endpoint.Name) = "models"
                 and then CCL.Types.Image (Registry.Slots (Slot).Endpoint.Operations (Ord).Name) = "open"
               then
                  Attach_Model_Interface
                    (Endpoints (Slot), Argument.Content.Data (1 .. Argument.Content.Length));
               end if;
            end;
         end if;
      end if;
   end Invoke;

   procedure Find_Port
     (Endpoint_FQN : String;
      Port_Name    : String;
      Direction    : CCL.IPC.Port_Direction;
      Port         : out CCL.IPC.Port_Contract;
      Found        : out Boolean)
   is
   begin
      CCL.IPC.Client.Find_Port (Registry, Endpoint_FQN, Port_Name, Direction, Port, Found);
   end Find_Port;

   procedure Resolve_Live_Endpoint_Port
     (EP_Name   : String;
      Port_Name : String;
      Slot_Out  : out CCL.IPC.Client.Endpoint_Slot;
      Port_Out  : out CCL.IPC.Port_Index;
      Found     : out Boolean)
   is
   begin
      Slot_Out := 0;
      Port_Out := 1;
      Found := False;
      for Slot in CCL.IPC.Client.Endpoint_Slot loop
         if Registry.Slots (Slot).Active
           and then CCL.IPC.Image (Registry.Slots (Slot).Endpoint.Name) = EP_Name
         then
            for P in 1 .. Registry.Slots (Slot).Endpoint.Port_Total loop
               declare
                  PN : constant CCL.IPC.Port_Index := CCL.IPC.Port_Index (P);
               begin
                  if Registry.Slots (Slot).Endpoint.Ports (PN).Defined
                    and then CCL.Types.Image (Registry.Slots (Slot).Endpoint.Ports (PN).Name) = Port_Name
                  then
                     Slot_Out := Slot;
                     Port_Out := PN;
                     Found := True;
                     return;
                  end if;
               end;
            end loop;
         end if;
      end loop;
   end Resolve_Live_Endpoint_Port;

   procedure Snapshot_Topology (Top : out Stream_Topology) is
   begin
      Top := (others => <>);
      Top.Version := Topology_Ver;

      for Slot in CCL.IPC.Client.Endpoint_Slot loop
         if Registry.Slots (Slot).Active and then Top.Endpoint_Count < Top.Endpoints'Last then
            Top.Endpoint_Count := Top.Endpoint_Count + 1;
            declare
               E        : Endpoint_Snapshot renames Top.Endpoints (Top.Endpoint_Count);
               Name_Str : constant String := CCL.IPC.Image (Registry.Slots (Slot).Endpoint.Name);
               Prog_Set : Boolean := False;
            begin
               E := (others => <>);
               E.Active := True;
               E.Slot := Slot;
               E.Pid := 0;
               E.Op_Count := Registry.Slots (Slot).Endpoint.Op_Total;
               Copy_Str (E.Name, E.Name_Len, Name_Str);
               for I in Start_Index loop
                  if Spawned_List (I).Active
                    and then Spawned_List (I).Name_Len = Name_Str'Length
                    and then Spawned_List (I).Name (1 .. Spawned_List (I).Name_Len) = Name_Str
                  then
                     E.Pid := Spawned_List (I).Pid;
                     Copy_Str
                       (E.Program, E.Program_Len,
                        Spawned_List (I).Program (1 .. Spawned_List (I).Program_Len));
                     Prog_Set := True;
                     exit;
                  end if;
               end loop;
               if not Prog_Set then
                  Copy_Str (E.Program, E.Program_Len, "service");
               end if;
               for P in 1 .. Registry.Slots (Slot).Endpoint.Port_Total loop
                  declare
                     PN   : constant CCL.IPC.Port_Index := CCL.IPC.Port_Index (P);
                     Spec : CCL.IPC.Port_Contract renames Registry.Slots (Slot).Endpoint.Ports (PN);
                  begin
                     if Spec.Defined and then E.Port_Count < MAX_TOPOLOGY_PORTS then
                        E.Port_Count := E.Port_Count + 1;
                        E.Ports (E.Port_Count).Defined := True;
                        E.Ports (E.Port_Count).Port_Num := PN;
                        E.Ports (E.Port_Count).Direction := Spec.Direction;
                        E.Ports (E.Port_Count).Element_Schema := Spec.Element_Schema;
                        E.Ports (E.Port_Count).Mode := Spec.Mode;
                        E.Ports (E.Port_Count).Pages := Spec.Pages;
                        E.Ports (E.Port_Count).Producers := Spec.Producers;
                        E.Ports (E.Port_Count).Consumers := Spec.Consumers;
                        Copy_Str
                          (E.Ports (E.Port_Count).Name,
                           E.Ports (E.Port_Count).Name_Len,
                           CCL.Types.Image (Spec.Name));
                        Copy_Str
                          (E.Ports (E.Port_Count).Type_Name,
                           E.Ports (E.Port_Count).Type_Len,
                           CCL.Types.Image (Spec.Element_Type_Name));
                     end if;
                  end;
               end loop;
            end;
         end if;
      end loop;

      for I in Active_Edges'Range loop
         if Active_Edges (I).Active and then Top.Edge_Count < Top.Edges'Last then
            declare
               FS, TS : CCL.IPC.Client.Endpoint_Slot;
               FP, TP : CCL.IPC.Port_Index;
               F_Ok, T_Ok : Boolean;
            begin
               Resolve_Live_Endpoint_Port
                 (Active_Edges (I).From_Name (1 .. Active_Edges (I).From_Name_Len),
                  Active_Edges (I).From_Port_Name (1 .. Active_Edges (I).From_Port_Len),
                  FS, FP, F_Ok);
               Resolve_Live_Endpoint_Port
                 (Active_Edges (I).To_Name (1 .. Active_Edges (I).To_Name_Len),
                  Active_Edges (I).To_Port_Name (1 .. Active_Edges (I).To_Port_Len),
                  TS, TP, T_Ok);
               if F_Ok and then T_Ok then
                  Top.Edge_Count := Top.Edge_Count + 1;
                  Top.Edges (Top.Edge_Count) := Active_Edges (I);
                  Top.Edges (Top.Edge_Count).From_Slot := FS;
                  Top.Edges (Top.Edge_Count).From_Port := FP;
                  Top.Edges (Top.Edge_Count).To_Slot := TS;
                  Top.Edges (Top.Edge_Count).To_Port := TP;
               end if;
            end;
         end if;
      end loop;
   end Snapshot_Topology;

   function Ports_Compatible
     (From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index) return Boolean
   is
      use type CuBit.Protocols.Stream_Connections.Connector_Direction;
      use type CCL.Objects.Schema_Key;
      use type CCL.IPC.Ring_Mode;
   begin
      if From_Slot = To_Slot
        or else not Registry.Slots (From_Slot).Active
        or else not Registry.Slots (To_Slot).Active
        or else From_Port > Registry.Slots (From_Slot).Endpoint.Port_Total
        or else To_Port > Registry.Slots (To_Slot).Endpoint.Port_Total
      then
         return False;
      end if;
      declare
         Src : CCL.IPC.Port_Contract renames Registry.Slots (From_Slot).Endpoint.Ports (From_Port);
         Dst : CCL.IPC.Port_Contract renames Registry.Slots (To_Slot).Endpoint.Ports (To_Port);
      begin
         return Src.Defined
           and then Dst.Defined
           and then Src.Direction = CuBit.Protocols.Stream_Connections.Outlet
           and then Dst.Direction = CuBit.Protocols.Stream_Connections.Inlet
           and then Src.Element_Schema = Dst.Element_Schema
           and then Src.Mode = Dst.Mode;
      end;
   end Ports_Compatible;

   procedure Splice_Ports
     (From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index;
      OK        : out Boolean;
      Message   : out String;
      Msg_Len   : out Natural)
   is
      Gen : Unsigned_64;
   begin
      OK := False;
      Message := [others => ' '];
      Msg_Len := 0;
      if not Ports_Compatible (From_Slot, From_Port, To_Slot, To_Port) then
         Copy_Str (Message, Msg_Len, "Incompatible stream ports (Schema_Key or Ring_Mode mismatch)");
         return;
      end if;
      if not CuBit.Handles.Valid (Endpoints (From_Slot))
        or else not CuBit.Handles.Valid (Endpoints (To_Slot))
      then
         Copy_Str (Message, Msg_Len, "Endpoint handle unavailable");
         return;
      end if;
      Gen := Next_Splice_Gen;
      Next_Splice_Gen := Next_Splice_Gen + 1;
      VST_Introducer.Splice_Endpoints
        (Producer_EP => Endpoints (From_Slot),
         Outlet_Port => Positive (From_Port),
         Consumer_EP => Endpoints (To_Slot),
         Inlet_Port  => Positive (To_Port),
         Generation  => Gen,
         Channel_Key => 0,
         OK          => OK);
      if OK then
         Record_Edge (From_Slot, From_Port, To_Slot, To_Port, Gen);
         declare
            F_EP : constant String := CCL.IPC.Image (Registry.Slots (From_Slot).Endpoint.Name);
            F_Pt : constant String :=
              CCL.Types.Image (Registry.Slots (From_Slot).Endpoint.Ports (From_Port).Name);
            T_EP : constant String := CCL.IPC.Image (Registry.Slots (To_Slot).Endpoint.Name);
            T_Pt : constant String :=
              CCL.Types.Image (Registry.Slots (To_Slot).Endpoint.Ports (To_Port).Name);
         begin
            Copy_Str (Message, Msg_Len, "(" & F_EP & "." & F_Pt & ") |> " & T_EP & "." & T_Pt);
         end;
      else
         Copy_Str (Message, Msg_Len, "Peer-to-peer stream splice failed");
      end if;
   end Splice_Ports;

   procedure Unsplice_Edge
     (Edge_Index : Positive;
      OK         : out Boolean;
      Message    : out String;
      Msg_Len    : out Natural)
   is
      Seen : Natural := 0;
   begin
      OK := False;
      Message := [others => ' '];
      Msg_Len := 0;
      for I in Active_Edges'Range loop
         if Active_Edges (I).Active then
            declare
               FS, TS : CCL.IPC.Client.Endpoint_Slot;
               FP, TP : CCL.IPC.Port_Index;
               F_Ok, T_Ok : Boolean;
            begin
               Resolve_Live_Endpoint_Port
                 (Active_Edges (I).From_Name (1 .. Active_Edges (I).From_Name_Len),
                  Active_Edges (I).From_Port_Name (1 .. Active_Edges (I).From_Port_Len),
                  FS, FP, F_Ok);
               Resolve_Live_Endpoint_Port
                 (Active_Edges (I).To_Name (1 .. Active_Edges (I).To_Name_Len),
                  Active_Edges (I).To_Port_Name (1 .. Active_Edges (I).To_Port_Len),
                  TS, TP, T_Ok);
               if F_Ok and then T_Ok then
                  Seen := Seen + 1;
                  if Seen = Edge_Index then
                     if CuBit.Handles.Valid (Endpoints (TS)) then
                        VST_Introducer.Unsplice_Endpoint (Endpoints (TS), 0, Positive (TP), 0);
                     end if;
                     Copy_Str
                       (Message, Msg_Len,
                        "Disconnected " &
                        Active_Edges (I).From_Name (1 .. Active_Edges (I).From_Name_Len) & "." &
                        Active_Edges (I).From_Port_Name (1 .. Active_Edges (I).From_Port_Len) &
                        " -> " &
                        Active_Edges (I).To_Name (1 .. Active_Edges (I).To_Name_Len) & "." &
                        Active_Edges (I).To_Port_Name (1 .. Active_Edges (I).To_Port_Len));
                     Active_Edges (I).Active := False;
                     Topology_Ver := Topology_Ver + 1;
                     OK := True;
                     return;
                  end if;
               end if;
            end;
         end if;
      end loop;
      Copy_Str (Message, Msg_Len, "Stream connection no longer active");
   end Unsplice_Edge;

   function Attached_Count return Natural is (Registry.Count);
   function Refresh_Requested return Boolean is (Pending_Refresh);
   function Topology_Version return Interfaces.Unsigned_64 is (Topology_Ver);
end CCL_IPC_Bindings;
