pragma Ada_2022;

package body CCL.IPC.Patchbay with
   SPARK_Mode => On
is
   procedure Plan_Splice
     (Source_Port           : Port_Contract;
      Dest_Port             : Port_Contract;
      Source_Domain         : Domain_Identity;
      Dest_Domain           : Domain_Identity;
      Cross_Domain_Approved : Boolean;
      Controller_Instance   : Unsigned_64;
      Binding               : SC.Binding_Reference;
      Source_Ref            : SC.Connector_Reference;
      Dest_Ref              : SC.Connector_Reference;
      Evidence              : SC.Approvals;
      Plan                  : out Ring_Wiring_Plan;
      Outcome               : out Splice_Decision)
   is
   begin
      Plan := (others => <>);

      if not Valid_Port (Source_Port) or else not Valid_Port (Dest_Port) then
         Outcome := Invalid_Port_Contract;
         return;
      end if;

      if Source_Domain = No_Domain or else Dest_Domain = No_Domain then
         Outcome := Invalid_Trust_Domain;
         return;
      end if;

      if Source_Port.Direction /= SC.Outlet or else Dest_Port.Direction /= SC.Inlet then
         Outcome := Wrong_Direction;
         return;
      end if;

      if Source_Port.Element_Schema /= Dest_Port.Element_Schema then
         Outcome := Element_Schema_Mismatch;
         return;
      end if;

      if Source_Port.Signal /= Dest_Port.Signal then
         Outcome := Signal_Mismatch;
         return;
      end if;

      if Source_Port.Mode /= Dest_Port.Mode then
         Outcome := Ring_Mode_Mismatch;
         return;
      end if;

      if Source_Domain /= Dest_Domain and then not Cross_Domain_Approved then
         Outcome := Cross_Domain_Denied;
         return;
      end if;

      declare
         Src_Policy : constant SP.Policy := To_Stream_Policy (Source_Port);
         Dst_Policy : constant SP.Policy := To_Stream_Policy (Dest_Port);
         Req        : constant SC.Request :=
           (Controller_Instance => Controller_Instance,
            Binding             => Binding,
            Source              =>
              (Reference => Source_Ref,
               Direction => Source_Port.Direction,
               Profile   => Src_Policy),
            Destination         =>
              (Reference => Dest_Ref,
               Direction => Dest_Port.Direction,
               Profile   => Dst_Policy));
         Conn_Res   : SC.Decision;
      begin
         if not SP.Compatible (Src_Policy, Dst_Policy) then
            Outcome := Policy_Incompatible;
            return;
         end if;

         Conn_Res := SC.Check (Req, Evidence);
         if Conn_Res /= SC.Connection_Allowed then
            Outcome := Authority_Denied;
            return;
         end if;

         Plan :=
           (Approved       => True,
            Mode           => Source_Port.Mode,
            Signal         => Source_Port.Signal,
            Pages          => Source_Port.Pages,
            Element_Schema => Source_Port.Element_Schema,
            Source_Domain    => Source_Domain,
            Dest_Domain      => Dest_Domain,
            Source_Ref       => Source_Ref,
            Dest_Ref         => Dest_Ref,
            Source_Consumers => Source_Port.Consumers,
            Dest_Producers   => Dest_Port.Producers);
         Outcome := Splice_Approved;
      end;
   end Plan_Splice;
end CCL.IPC.Patchbay;
