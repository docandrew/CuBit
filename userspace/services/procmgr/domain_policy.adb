-------------------------------------------------------------------------------
--  CuBit procmgr
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain policy & attenuation implementation (CTX-001).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Domain_Policy with
   SPARK_Mode => On
is
   function Attenuate_Storage (Parent, Requested : Storage_Ceiling) return Storage_Ceiling is
      Kept_Root : Boolean := False;
      Effective : Storage_Path := Empty_Path;
   begin
      if Parent.Has_Root and then Requested.Has_Root then
         if Path_Within (Requested.Root_Path, Parent.Root_Path) then
            Kept_Root := True;
            Effective := Requested.Root_Path;
         elsif Path_Within (Parent.Root_Path, Requested.Root_Path) then
            Kept_Root := True;
            Effective := Parent.Root_Path;
         end if;
      end if;

      return
        (Has_Root        => Kept_Root,
         Root_Path       => Effective,
         Allow_Write     => Kept_Root and then Parent.Allow_Write
                            and then Requested.Allow_Write,
         Allow_System_RO => Parent.Allow_System_RO and then Requested.Allow_System_RO,
         Ephemeral       => Parent.Ephemeral or else Requested.Ephemeral,
         Quota_Bytes     => Attenuate_Quota (Parent.Quota_Bytes, Requested.Quota_Bytes));
   end Attenuate_Storage;

   function Attenuate_Network (Parent, Requested : Network_Ceiling) return Network_Ceiling is
      Prof         : Network_Profile;
      Allow_Listen : Boolean := False;
      Port_First   : Port_Number := No_Port;
      Port_Last    : Port_Number := No_Port;
   begin
      if Profile_Covered (Requested.Profile, Parent.Profile) then
         Prof := Requested.Profile;
      elsif Profile_Covered (Parent.Profile, Requested.Profile) then
         Prof := Parent.Profile;
      else
         Prof := No_Network;
      end if;

      if Prof = No_Network then
         return No_Network_Ceiling;
      end if;

      if Parent.Allow_Listen
        and then Requested.Allow_Listen
        and then Listen_Range_Valid (Parent)
        and then Listen_Range_Valid (Requested)
      then
         declare
            Lo : constant Port_Number := Port_Number'Max (Parent.Listen_Port_First, Requested.Listen_Port_First);
            Hi : constant Port_Number := Port_Number'Min (Parent.Listen_Port_Last, Requested.Listen_Port_Last);
         begin
            if Lo >= 1 and then Lo <= Hi then
               Allow_Listen := True;
               Port_First := Lo;
               Port_Last := Hi;
            end if;
         end;
      end if;

      return
        (Profile           => Prof,
         Allow_LAN         => Parent.Allow_LAN and then Requested.Allow_LAN,
         Max_Connections   => Connection_Limit'Min (Parent.Max_Connections,
                                                    Requested.Max_Connections),
         Allow_Listen      => Allow_Listen,
         Listen_Port_First => Port_First,
         Listen_Port_Last  => Port_Last);
   end Attenuate_Network;

   function Attenuate_For_App_Isolation
     (Parent  : Domain_Spec;
      Mode    : App_Isolation_Mode;
      App_Seg : Path_Segment_Id) return Domain_Spec
   is
      Req_Net : constant Network_Ceiling :=
        (if Mode = Shielded_Web_App then
            (Profile           => Public_Web_Only,
             Allow_LAN         => False,
             Max_Connections   => 64,
             Allow_Listen      => False,
             Listen_Port_First => No_Port,
             Listen_Port_Last  => No_Port)
         else
            No_Network_Ceiling);
      Net : constant Network_Ceiling := Attenuate_Network (Parent.Envelope.Network, Req_Net);
      Kinds : SL.Kind_Set := Parent.Envelope.Kinds;
      Storage : Storage_Ceiling := Parent.Envelope.Storage;
      Next_Budget : constant Subdomain_Depth := Parent.Envelope.Subdomain_Budget - 1;
   begin
      Kinds (SL.Startup_Only_Control) := False;
      Kinds (SL.Observation) := False;
      if Mode = Shielded_Offline_App then
         Kinds (SL.Outbound_Network) := False;
      end if;
      if Storage.Has_Root then
         Storage.Root_Path.Depth := Storage.Root_Path.Depth + 1;
         Storage.Root_Path.Segments (Storage.Root_Path.Depth) := App_Seg;
      else
         Storage.Allow_Write := False;
      end if;
      return
        (Envelope =>
           (Kinds               => Kinds,
            Service_Rights      => Parent.Envelope.Service_Rights,
            Allowed_Roles       => Intersect_Roles (Parent.Envelope.Allowed_Roles,
                                                    App_Sandbox_Allowed_Roles),
            Storage             => Storage,
            Network             => Net,
            Allow_Debug_Observe => False,
            Allow_Subdomains    => Next_Budget > 0,
            Subdomain_Budget    => Next_Budget),
         Shielded      => True,
         Rank          => Parent.Rank,
         Unlock_Claims => Parent.Unlock_Claims);
   end Attenuate_For_App_Isolation;

   function Attenuate_Envelope (Parent, Requested : Domain_Envelope) return Domain_Envelope is
      Sub_Allowed : constant Boolean :=
        Parent.Allow_Subdomains and then Requested.Allow_Subdomains;
   begin
      return
        (Kinds               => [for K in SL.Request_Kind =>
                                    Parent.Kinds (K) and then Requested.Kinds (K)],
         Service_Rights      => Parent.Service_Rights and Requested.Service_Rights,
         Allowed_Roles       => Intersect_Roles (Parent.Allowed_Roles, Requested.Allowed_Roles),
         Storage             => Attenuate_Storage (Parent.Storage, Requested.Storage),
         Network             => Attenuate_Network (Parent.Network, Requested.Network),
         Allow_Debug_Observe => Parent.Allow_Debug_Observe
                                and then Requested.Allow_Debug_Observe,
         Allow_Subdomains    => Sub_Allowed,
         Subdomain_Budget    => (if Sub_Allowed then
                                    Subdomain_Depth'Min (Parent.Subdomain_Budget,
                                                         Requested.Subdomain_Budget)
                                 else 0));
   end Attenuate_Envelope;

   procedure Lemma_Envelope_Covered_Transitive (A, B, C : Domain_Envelope) is
      pragma Unreferenced (B);
   begin
      null;
   end Lemma_Envelope_Covered_Transitive;

   procedure Lemma_Web_Preset_Bounded is
   begin
      null;
   end Lemma_Web_Preset_Bounded;

   procedure Lemma_High_To_Low_Requires_Guard
     (Src_Rank, Dst_Rank : Classification_Rank;
      Held_Claims        : Principal_Claims;
      Transfer_Req       : Claim_Requirement)
   is
   begin
      null;
   end Lemma_High_To_Low_Requires_Guard;

   procedure Lemma_Ownership_Separation
     (Target_Spec : Domain_Spec;
      Held        : Principal_Claims)
   is
   begin
      null;
   end Lemma_Ownership_Separation;

   procedure Lemma_Untrusted_Denied_Privileged_Roles
     (Kind_Of_Principal : Principal_Kind;
      Spec              : Domain_Spec;
      Auth_Floor        : Admin_Auth_Policy;
      Role              : Service_Role_Index;
      Asked             : LAtt.Rights_Mask)
   is
   begin
      null;
   end Lemma_Untrusted_Denied_Privileged_Roles;

end Domain_Policy;
