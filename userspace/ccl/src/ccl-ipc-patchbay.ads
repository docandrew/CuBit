------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Typed Stream Patchbay Admission
--
--  Pure SPARK admission for splicing a zero-copy shared-memory data-plane ring
--  directly between a producer's Outlet<T> and a consumer's Inlet<T>.
--
--  Once admitted, data flows directly between services over CuBit's fast
--  shared-memory rings (Inlet_Rings / Stream_Rings / Audio_Ring) with ZERO
--  CCL VM involvement.
--
--  Enforces:
--    1. Valid Outlet -> Inlet directionality (never Inlet->Inlet or Outlet->Outlet).
--    2. Exact 256-bit FIPS SHA-256 element Schema_Key equality
--       (e.g. Stream<Audio_Samples_48k> -> Stream<Audio_Samples_48k> ONLY).
--    3. Matching Signal_Kind, Ring_Mode, and CuBit.Protocols.Stream_Policies.
--    4. Non-empty Trust Domains; cross-domain splicing fails closed unless
--       explicitly approved.
--    5. Three-way CuBit.Protocols.Stream_Connections authority check
--       (Reconfigure_Binding, Release_To_Recipient, Accept_From_Source).
------------------------------------------------------------------------------
pragma Ada_2022;
with Domain_Identities; use Domain_Identities;
with CuBit.Protocols.Stream_Connections;
with CuBit.Protocols.Stream_Policies;

package CCL.IPC.Patchbay with
   SPARK_Mode => On
is
   package SC renames CuBit.Protocols.Stream_Connections;
   package SP renames CuBit.Protocols.Stream_Policies;
   use type SC.Connector_Direction;
   use type SC.Decision;

   type Splice_Decision is
     (Splice_Approved,
      Invalid_Port_Contract,
      Invalid_Trust_Domain,
      Wrong_Direction,
      Element_Schema_Mismatch,
      Signal_Mismatch,
      Ring_Mode_Mismatch,
      Policy_Incompatible,
      Cross_Domain_Denied,
      Authority_Denied);

   --  Approved direct shared-memory ring geometry handed to procmgr/launcher
   --  to lend a zero-copy ring grant directly between Source and Destination.
   type Ring_Wiring_Plan is record
      Approved       : Boolean := False;
      Mode           : Ring_Mode := Broadcast;
      Signal         : Signal_Kind := Stream;
      Pages          : Ring_Page_Count := 4;
      Element_Schema : CCL.Objects.Schema_Key := CCL.Objects.No_Schema;
      Source_Domain  : Domain_Identity := No_Domain;
      Dest_Domain    : Domain_Identity := No_Domain;
      Source_Ref     : SC.Connector_Reference := (others => <>);
      Dest_Ref       : SC.Connector_Reference := (others => <>);
      Source_Consumers : Consumers_Mode := Multiple_Consumers;
      Dest_Producers   : Producers_Mode := Single_Producer;
   end record;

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
   with Post =>
     (Outcome = Splice_Approved) = Plan.Approved
     and then (if Outcome = Splice_Approved then
                 Valid_Port (Source_Port)
                 and then Valid_Port (Dest_Port)
                 and then Source_Port.Direction = SC.Outlet
                 and then Dest_Port.Direction = SC.Inlet
                 and then Source_Port.Element_Schema = Dest_Port.Element_Schema
                 and then Source_Port.Signal = Dest_Port.Signal
                 and then Source_Port.Mode = Dest_Port.Mode
                 and then Source_Domain /= No_Domain
                 and then Dest_Domain /= No_Domain
                 and then (Source_Domain = Dest_Domain or else Cross_Domain_Approved)
                 and then Plan.Element_Schema = Source_Port.Element_Schema
                 and then Plan.Mode = Source_Port.Mode
                 and then Plan.Pages = Source_Port.Pages
                 and then Plan.Source_Consumers = Source_Port.Consumers
                 and then Plan.Dest_Producers = Dest_Port.Producers);

end CCL.IPC.Patchbay;
