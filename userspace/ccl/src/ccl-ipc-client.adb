pragma Ada_2022;
with CCL.CuBit_Failures;
with CCL.Failures;
with CCL.Objects;
with CCL.Types;
with CuBit.Authority_Policy;
with CuBit.Failures;
with CuBit.Protocols.Stream_Connections;
with Domain_Identities;

package body CCL.IPC.Client is
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;
   use type CCL.IPC.Descriptors.Parse_Status;
   use type CCL.IPC.Patchbay.Splice_Decision;
   use type CCL.IPC.Wire.Payload_Kind;
   use type CCL.IPC.Wire.Reply_Status;
   use type CuBit.Protocols.Stream_Connections.Connector_Direction;

   procedure Decode_Stream_Handle
     (Handle : Integer_64;
      Slot   : out Endpoint_Slot;
      Port   : out Port_Index;
      Valid  : out Boolean)
   is
      Offset   : Integer_64;
      Slot_Val : Integer_64;
      Port_Val : Integer_64;
   begin
      Slot := 0;
      Port := 1;
      Valid := False;
      if Handle < STREAM_HANDLE_BASE then
         return;
      end if;
      Offset := Handle - STREAM_HANDLE_BASE;
      Slot_Val := Offset / 16;
      Port_Val := Offset mod 16;
      if Slot_Val in Integer_64 (Endpoint_Slot'First) .. Integer_64 (Endpoint_Slot'Last)
        and then Port_Val in Integer_64 (Port_Index'First) .. Integer_64 (Port_Index'Last)
      then
         Slot := Endpoint_Slot (Slot_Val);
         Port := Port_Index (Port_Val);
         Valid := True;
      end if;
   end Decode_Stream_Handle;

   procedure Initialize (R : out Registry) is
   begin
      R := (Count => 0, Slots => [others => <>]);
   end Initialize;

   procedure Attach_From_Describe
     (R              : in out Registry;
      Describe_Reply : Wire.Reply_Envelope;
      Catalog        : in out CCL.Catalog.Interface_Catalog;
      Grants         : in out CCL.Catalog.Granted_Bindings;
      Slot           : out Endpoint_Slot;
      Status         : out Attach_Status;
      Override_Name  : String := "")
   is
      Candidate_Cat    : CCL.Catalog.Interface_Catalog := Catalog;
      Candidate_Grants : CCL.Catalog.Granted_Bindings := Grants;
      Parsed           : Descriptors.Parsed_Endpoint;
      Parse_Res        : Descriptors.Parse_Status;
      Free_Slot        : Endpoint_Slot := 0;
      Has_Slot         : Boolean := False;
   begin
      Slot := 0;
      if Describe_Reply.Status = Wire.Reply_Access_Denied then
         Status := Describe_Denied;
         return;
      elsif Describe_Reply.Status /= Wire.Reply_Ok
        or else Describe_Reply.Result_Kind /= Wire.Text_Payload
        or else Describe_Reply.Text_Length = 0
      then
         Status := Describe_Failed;
         return;
      end if;

      for I in Endpoint_Slot loop
         if not R.Slots (I).Active then
            Free_Slot := I;
            Has_Slot := True;
            exit;
         end if;
      end loop;
      if not Has_Slot then
         Status := Registry_Full;
         return;
      end if;

      Descriptors.Parse_And_Publish
        (Descriptor_Text => Describe_Reply.Text_Result (1 .. Describe_Reply.Text_Length),
         Catalog         => Candidate_Cat,
         Endpoint        => Parsed,
         Status          => Parse_Res,
         Override_Name   => Override_Name);
      if Parse_Res /= Descriptors.Descriptor_Valid or else not Parsed.Valid then
         Status := Invalid_Descriptor;
         return;
      end if;

      --  Grant all discovered RPC operations under IPC_Dynamic.
      for Ord in 1 .. Parsed.Op_Total loop
         declare
            Op_Num   : constant Op_Ordinal := Op_Ordinal (Ord);
            Op       : Descriptors.Operation_Spec renames Parsed.Operations (Op_Num);
            Resolved : CCL.Catalog.Resolved_Operation;
            Found    : Boolean;
            G_Res    : CCL.Catalog.Grant_Result;
            FQN      : constant String :=
              Image (Parsed.Name) & "." & CCL.Types.Image (Op.Name);
         begin
            CCL.Catalog.Resolve (Candidate_Cat, FQN, Resolved, Found);
            if not Found then
               Status := Grant_Failed;
               return;
            end if;
            CCL.Catalog.Install
              (Item      => Candidate_Grants,
               Operation => Resolved,
               Binding   => Binding_Of (Free_Slot, Op_Num),
               Result    => G_Res);
            if G_Res not in CCL.Catalog.Grant_Added | CCL.Catalog.Grant_Existing then
               Status := Grant_Failed;
               return;
            end if;
         end;
      end loop;

      --  Grant all discovered typed Stream<T> Inlet and Outlet port bindings.
      for P in 1 .. Parsed.Port_Total loop
         declare
            Port_Num : constant Port_Index := Port_Index (P);
            Port     : Port_Contract renames Parsed.Ports (Port_Num);
            Resolved : CCL.Catalog.Resolved_Operation;
            Found    : Boolean;
            G_Res    : CCL.Catalog.Grant_Result;
            FQN      : constant String :=
              Image (Parsed.Name) & "." & CCL.Types.Image (Port.Name);
         begin
            CCL.Catalog.Resolve (Candidate_Cat, FQN, Resolved, Found);
            if not Found then
               Status := Grant_Failed;
               return;
            end if;
            CCL.Catalog.Install
              (Item      => Candidate_Grants,
               Operation => Resolved,
               Binding   => Port_Binding_Of (Free_Slot, Port_Num),
               Result    => G_Res);
            if G_Res not in CCL.Catalog.Grant_Added | CCL.Catalog.Grant_Existing then
               Status := Grant_Failed;
               return;
            end if;
         end;
      end loop;

      Catalog := Candidate_Cat;
      Grants := Candidate_Grants;
      R.Slots (Free_Slot) :=
        (Active     => True,
         Endpoint   => Parsed,
         Generation => 1);
      R.Count := R.Count + 1;
      Slot := Free_Slot;
      Status := Attached;
   end Attach_From_Describe;

   procedure Detach
     (R    : in out Registry;
      Slot : Endpoint_Slot)
   is
   begin
      if R.Slots (Slot).Active then
         R.Slots (Slot) := (others => <>);
         if R.Count > 0 then
            R.Count := R.Count - 1;
         end if;
      end if;
   end Detach;

   procedure Verify_Backend_Swap
     (R                 : in out Registry;
      Slot              : Endpoint_Slot;
      Replacement_Reply : Wire.Reply_Envelope;
      Status            : out Attach_Status)
   is
      Temp_Catalog : CCL.Catalog.Interface_Catalog := CCL.Catalog.Empty_Catalog;
      Replacement  : Descriptors.Parsed_Endpoint;
      Parse_Res    : Descriptors.Parse_Status;
   begin
      if not R.Slots (Slot).Active then
         Status := Describe_Failed;
         return;
      end if;

      if Replacement_Reply.Status = Wire.Reply_Access_Denied then
         Status := Describe_Denied;
         return;
      elsif Replacement_Reply.Status /= Wire.Reply_Ok
        or else Replacement_Reply.Result_Kind /= Wire.Text_Payload
        or else Replacement_Reply.Text_Length = 0
      then
         Status := Describe_Failed;
         return;
      end if;

      Descriptors.Parse_And_Publish
        (Descriptor_Text =>
           Replacement_Reply.Text_Result (1 .. Replacement_Reply.Text_Length),
         Catalog         => Temp_Catalog,
         Endpoint        => Replacement,
         Status          => Parse_Res);
      if Parse_Res /= Descriptors.Descriptor_Valid or else not Replacement.Valid then
         Status := Invalid_Descriptor;
         return;
      end if;

      declare
         Existing : Descriptors.Parsed_Endpoint renames R.Slots (Slot).Endpoint;
      begin
         if not Same_Endpoint (Existing.Name, Replacement.Name)
           or else Replacement.Op_Total < Existing.Op_Total
         then
            Status := Swap_Incompatible;
            return;
         end if;

         --  Every already-bound operation must match name, arity, payload kind,
         --  and FIPS SHA-256 Schema_Key verbatim.
         for Ord in 1 .. Existing.Op_Total loop
            declare
               O   : constant Op_Ordinal := Op_Ordinal (Ord);
               Old_Op : Descriptors.Operation_Spec renames Existing.Operations (O);
               New_Op : Descriptors.Operation_Spec renames Replacement.Operations (O);
            begin
               if not CCL.Types.Same (Old_Op.Name, New_Op.Name)
                 or else Old_Op.Parameters /= New_Op.Parameters
                 or else Old_Op.Arg_Kind /= New_Op.Arg_Kind
                 or else Old_Op.Result_Kind /= New_Op.Result_Kind
                 or else Old_Op.Import.Argument_Schema /= New_Op.Import.Argument_Schema
                 or else Old_Op.Import.Result_Schema /= New_Op.Import.Result_Schema
               then
                  Status := Swap_Incompatible;
                  return;
               end if;
            end;
         end loop;
      end;

      R.Slots (Slot).Generation := R.Slots (Slot).Generation + 1;
      Status := Attached;
   end Verify_Backend_Swap;

   procedure Find_Port
     (R            : Registry;
      Endpoint_FQN : String;
      Port_Name    : String;
      Direction    : Port_Direction;
      Port         : out Port_Contract;
      Found        : out Boolean)
   is
   begin
      Port := (others => <>);
      Found := False;
      for I in Endpoint_Slot loop
         if R.Slots (I).Active
           and then Image (R.Slots (I).Endpoint.Name) = Endpoint_FQN
         then
            for P in 1 .. R.Slots (I).Endpoint.Port_Total loop
               declare
                  Candidate : Port_Contract renames R.Slots (I).Endpoint.Ports (P);
               begin
                  if Candidate.Defined
                    and then Candidate.Direction = Direction
                    and then CCL.Types.Image (Candidate.Name) = Port_Name
                  then
                     Port := Candidate;
                     Found := True;
                     return;
                  end if;
               end;
            end loop;
         end if;
      end loop;
   end Find_Port;

   procedure Dispatch_Call
     (R        : Registry;
      Context  : in out Transport_Context;
      Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      Slot     : Endpoint_Slot;
      Ordinal  : Op_Ordinal;
      Wire_Req : Wire.Request_Envelope;
      Wire_Rep : Wire.Reply_Envelope;
      Built    : Boolean;
      Out_Val  : CCL.Host_Values.Value;
      Out_Fail : CuBit.Failures.Failure;
      Ok       : Boolean;
   begin
      Reply :=
        (Value   => CCL.Host_Values.Integer_Constant (0),
         Success => False,
         Why     => CCL.Failures.Failed (CCL.Failures.Not_Found, "unrecognized ipc binding"));

      if not Handles (Binding) then
         return;
      end if;

      Slot := Slot_Of (Binding);
      if not R.Slots (Slot).Active then
         Reply.Why := CCL.Failures.Failed (CCL.Failures.Unavailable, "endpoint not attached");
         return;
      end if;

      --  Typed Stream<T> Outlet / Inlet port operation:
      --    * Outlet (0 args)  -> returns typed Stream<T> handle for (Slot, Port)
      --    * Inlet  (1 arg)   -> validates Plan_Splice and invokes Splice_Transport
      if Is_Port_Binding (Binding) then
         declare
            To_Port   : constant Port_Index := Port_Index_Of (Binding);
            From_Slot : Endpoint_Slot;
            From_Port : Port_Index;
            H_Valid   : Boolean;
            Plan      : Patchbay.Ring_Wiring_Plan;
            Decision  : Patchbay.Splice_Decision;
            Spliced   : Boolean := False;
            Detail    : CCL.Host_Values.Text := (Length => 0, Data => [others => ' ']);
            Pass_Out  : Natural;
         begin
            if Natural (To_Port) > R.Slots (Slot).Endpoint.Port_Total
              or else not R.Slots (Slot).Endpoint.Ports (To_Port).Defined
            then
               Reply.Why := CCL.Failures.Failed (CCL.Failures.Not_Found, "port not defined");
               return;
            end if;

            if R.Slots (Slot).Endpoint.Ports (To_Port).Direction =
               CuBit.Protocols.Stream_Connections.Outlet
            then
               Reply :=
                 (Value   => CCL.Host_Values.Integer_Constant (Stream_Handle_Of (Slot, To_Port)),
                  Success => True,
                  Why     => <>);
               return;
            end if;

            --  Inlet splice: Argument is the upstream Outlet's Stream<T> handle.
            if Argument.Kind /= CCL.Host_Values.Integer_Value then
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Invalid_Argument, "expected Stream handle argument");
               return;
            end if;

            Decode_Stream_Handle (Argument.Integer, From_Slot, From_Port, H_Valid);
            if not H_Valid
              or else not R.Slots (From_Slot).Active
              or else Natural (From_Port) > R.Slots (From_Slot).Endpoint.Port_Total
              or else not R.Slots (From_Slot).Endpoint.Ports (From_Port).Defined
            then
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Invalid_Argument, "stale or unknown upstream outlet stream");
               return;
            end if;

            declare
               Src_Port : Port_Contract renames R.Slots (From_Slot).Endpoint.Ports (From_Port);
               Dst_Port : Port_Contract renames R.Slots (Slot).Endpoint.Ports (To_Port);
               Src_Ref  : constant CuBit.Protocols.Stream_Connections.Connector_Reference :=
                 (Process_Instance => Unsigned_64 (From_Slot) + 1,
                  Local_Connector  => Unsigned_32 (From_Port),
                  Generation       => Unsigned_64 (R.Slots (From_Slot).Generation));
               Dst_Ref  : constant CuBit.Protocols.Stream_Connections.Connector_Reference :=
                 (Process_Instance => Unsigned_64 (Slot) + 1,
                  Local_Connector  => Unsigned_32 (To_Port),
                  Generation       => Unsigned_64 (R.Slots (Slot).Generation));
               Bind_Ref : constant CuBit.Protocols.Stream_Connections.Binding_Reference :=
                 (Identity => Unsigned_64 (Slot) * 16 + Unsigned_64 (To_Port), Generation => 1);
               Conn_Key : constant CuBit.Protocols.Stream_Connections.Connection_Key :=
                 (Controller_Instance => 1,
                  Binding             => Bind_Ref,
                  Source              => (Reference => Src_Ref, Direction => Src_Port.Direction,
                                          Profile   => To_Stream_Policy (Src_Port)),
                  Destination         => (Reference => Dst_Ref, Direction => Dst_Port.Direction,
                                          Profile   => To_Stream_Policy (Dst_Port)));
               Evidence : constant CuBit.Protocols.Stream_Connections.Approvals :=
                 [others => (For_Connection => Conn_Key,
                             Outcome        => CuBit.Authority_Policy.Approved)];
            begin
               Patchbay.Plan_Splice
                 (Source_Port           => Src_Port,
                  Dest_Port             => Dst_Port,
                  Source_Domain         => Domain_Identities.System_Domain,
                  Dest_Domain           => Domain_Identities.System_Domain,
                  Cross_Domain_Approved => False,
                  Controller_Instance   => 1,
                  Binding               => Bind_Ref,
                  Source_Ref            => Src_Ref,
                  Dest_Ref              => Dst_Ref,
                  Evidence              => Evidence,
                  Plan                  => Plan,
                  Outcome               => Decision);
               if Decision /= Patchbay.Splice_Approved then
                  Reply.Why := CCL.Failures.Failed
                    (CCL.Failures.Invalid_Argument,
                     "patchbay splice refused: " & Patchbay.Splice_Decision'Image (Decision));
                  return;
               end if;
            end;

            Splice_Transport
              (Context   => Context,
               From_Slot => From_Slot,
               From_Port => From_Port,
               To_Slot   => Slot,
               To_Port   => To_Port,
               Plan      => Plan,
               OK        => Spliced,
               Detail    => Detail);
            if not Spliced then
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Unavailable,
                  (if Detail.Length > 0 then Detail.Data (1 .. Detail.Length)
                   else "peer-to-peer ring splice failed"));
               return;
            end if;

            Pass_Out := Descriptors.Pass_Through_Outlet (R.Slots (Slot).Endpoint, To_Port);
            if Pass_Out > 0 then
               Reply :=
                 (Value   => CCL.Host_Values.Integer_Constant
                               (Stream_Handle_Of (Slot, Port_Index (Pass_Out))),
                  Success => True,
                  Why     => <>);
            else
               Reply :=
                 (Value   => CCL.Host_Values.Text_Constant (Detail),
                  Success => True,
                  Why     => <>);
            end if;
            return;
         end;
      end if;

      Ordinal := Ordinal_Of (Binding);
      if Natural (Ordinal) > R.Slots (Slot).Endpoint.Op_Total then
         Reply.Why := CCL.Failures.Failed (CCL.Failures.Unavailable, "operation not attached");
         return;
      end if;

      declare
         Op : Descriptors.Operation_Spec renames R.Slots (Slot).Endpoint.Operations (Ordinal);
         Arg_Schema : constant CCL.Objects.Schema_Key :=
           (if Op.Arg_Kind = Wire.Object_Payload
            then CCL.Objects.Identity (Op.Arg_Binding)
            else CCL.Objects.No_Schema);
      begin
         Wire.Build_Invoke_Request
           (Op        => Ordinal,
            Has_Param => Op.Parameters = 1,
            Expected  => Op.Arg_Kind,
            Schema    => Arg_Schema,
            Argument  => Argument,
            Request   => Wire_Req,
            Ok        => Built);
         if not Built then
            Reply.Why := CCL.Failures.Failed
              (CCL.Failures.Invalid_Argument, "argument violated local contract");
            return;
         end if;

         Invoke_Transport (Context, Slot, Wire_Req, Wire_Rep);

         Wire.Extract_Reply_Value
           (Reply         => Wire_Rep,
            Expected_Kind => Op.Result_Kind,
            Text_Limit    => Op.Result_Text_Limit,
            Contract      => Op.Result_Binding,
            Value         => Out_Val,
            Failure       => Out_Fail,
            Succeeded     => Ok);
         if Ok then
            Reply := (Value => Out_Val, Success => True, Why => <>);
         else
            Reply :=
              (Value   => CCL.Host_Values.Integer_Constant (0),
               Success => False,
               Why     => CCL.CuBit_Failures.To_CCL (Out_Fail));
         end if;
      end;
   end Dispatch_Call;

end CCL.IPC.Client;
