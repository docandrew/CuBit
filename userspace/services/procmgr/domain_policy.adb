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
      Prof : Network_Profile;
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

      return
        (Profile         => Prof,
         Allow_LAN       => Parent.Allow_LAN and then Requested.Allow_LAN,
         Max_Connections => Connection_Limit'Min (Parent.Max_Connections,
                                                  Requested.Max_Connections));
   end Attenuate_Network;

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
