-------------------------------------------------------------------------------
--  CuBit procmgr
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK Trust Domain registry body (CTX-001, Slice 3).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Domain_Registry with
   SPARK_Mode => On
is
   use type DP.Network_Profile;

   function Make_Label (Text : String) return DCA.Label_Text is
      Result : DCA.Label_Text := [others => ' '];
      Len    : constant DCA.Label_Length := Label_Length_Of (Text);
   begin
      for I in 1 .. Len loop
         Result (I) := Text (Text'First + (I - 1));
      end loop;
      return Result;
   end Make_Label;

   function Empty_Record return Domain_Record is ((others => <>));

   procedure Lookup
     (R     : Registry;
      Id    : DI.Domain_Identity;
      Found : out Boolean;
      Rec   : out Domain_Record)
   is
   begin
      Found := False;
      Rec := Empty_Record;
      if Id = DI.No_Domain then
         return;
      end if;
      for I in Domain_Index loop
         pragma Loop_Invariant
           (for all K in 1 .. I - 1 =>
              not (R.Slots (K).Used and then R.Slots (K).Identity = Id));
         if R.Slots (I).Used and then R.Slots (I).Identity = Id then
            Found := True;
            Rec := R.Slots (I);
            return;
         end if;
      end loop;
   end Lookup;

   procedure Register_Root_Domain
     (R              : in out Registry;
      Id             : DI.Domain_Identity;
      Label          : String;
      Accent_RGB     : Unsigned_32;
      Spec           : DP.Domain_Spec;
      OK             : out Boolean;
      Kind           : DP.Principal_Kind := DP.Standard_User;
      Isolate_Claims : Boolean := False)
   is
      Free_Slot : Domain_Count := 0;
   begin
      OK := False;
      if Id = DI.No_Domain then
         return;
      end if;
      for I in Domain_Index loop
         pragma Loop_Invariant
           ((for all K in 1 .. I - 1 =>
               not (R.Slots (K).Used and then R.Slots (K).Identity = Id))
            and then (if Free_Slot /= 0 then
                         Free_Slot < I and then not R.Slots (Free_Slot).Used));
         if R.Slots (I).Used and then R.Slots (I).Identity = Id then
            return;
         elsif not R.Slots (I).Used and then Free_Slot = 0 then
            Free_Slot := I;
         end if;
      end loop;
      if Free_Slot = 0 then
         return;
      end if;
      R.Slots (Free_Slot) :=
        (Used           => True,
         Identity       => Id,
         Parent         => DI.System_Domain,
         Root_Domain    => Id,
         Kind           => Kind,
         Spec           => Spec,
         Depth          => 0,
         Frozen         => False,
         Has_Own_Claims => Isolate_Claims,
         Claims         => DP.Unauthenticated_Claims,
         Accent_RGB     => Accent_RGB,
         Label          => Make_Label (Label),
         Label_Len      => Label_Length_Of (Label),
         Process_Count  => 0);
      OK := True;
   end Register_Root_Domain;

   procedure Register_Subdomain
     (R              : in out Registry;
      Parent_Id      : DI.Domain_Identity;
      Child_Id       : DI.Domain_Identity;
      Label          : String;
      Accent_RGB     : Unsigned_32;
      Requested_Spec : DP.Domain_Spec;
      OK             : out Boolean)
   is
      Parent_Slot : Domain_Count := 0;
      Free_Slot   : Domain_Count := 0;
   begin
      OK := False;
      if Parent_Id = DI.No_Domain or else Child_Id = DI.No_Domain or else
         Child_Id = DI.System_Domain or else Parent_Id = Child_Id
      then
         return;
      end if;

      for I in Domain_Index loop
         pragma Loop_Invariant
           ((for all K in 1 .. I - 1 =>
               not (R.Slots (K).Used and then R.Slots (K).Identity = Child_Id))
            and then (if Parent_Slot /= 0 then
                         Parent_Slot < I
                         and then R.Slots (Parent_Slot).Used
                         and then R.Slots (Parent_Slot).Identity = Parent_Id)
            and then (if Free_Slot /= 0 then
                         Free_Slot < I and then not R.Slots (Free_Slot).Used));
         if R.Slots (I).Used and then R.Slots (I).Identity = Child_Id then
            return;
         elsif R.Slots (I).Used and then R.Slots (I).Identity = Parent_Id then
            Parent_Slot := I;
         elsif not R.Slots (I).Used and then Free_Slot = 0 then
            Free_Slot := I;
         end if;
      end loop;

      if Parent_Slot = 0 or else Free_Slot = 0 then
         return;
      end if;

      if R.Slots (Parent_Slot).Frozen or else
         R.Slots (Parent_Slot).Depth = DP.Max_Subdomain_Depth or else
         not DP.Can_Spawn_Subdomain (R.Slots (Parent_Slot).Spec, Requested_Spec)
      then
         return;
      end if;

      R.Slots (Free_Slot) :=
        (Used           => True,
         Identity       => Child_Id,
         Parent         => Parent_Id,
         Root_Domain    => (if R.Slots (Parent_Slot).Root_Domain /= DI.No_Domain
                            then R.Slots (Parent_Slot).Root_Domain
                            else Parent_Id),
         Kind           => R.Slots (Parent_Slot).Kind,
         Spec           => Requested_Spec,
         Depth          => R.Slots (Parent_Slot).Depth + 1,
         Frozen         => False,
         Has_Own_Claims => False,
         Claims         => DP.Unauthenticated_Claims,
         Accent_RGB     => Accent_RGB,
         Label          => Make_Label (Label),
         Label_Len      => Label_Length_Of (Label),
         Process_Count  => 0);
      OK := True;
   end Register_Subdomain;

   procedure Set_Frozen
     (R      : in out Registry;
      Id     : DI.Domain_Identity;
      Frozen : Boolean;
      OK     : out Boolean)
   is
   begin
      OK := False;
      if Id = DI.No_Domain or else Id = DI.System_Domain then
         return;
      end if;
      for I in Domain_Index loop
         pragma Loop_Invariant (Valid (R));
         if R.Slots (I).Used and then R.Slots (I).Identity = Id then
            R.Slots (I).Frozen := Frozen;
            OK := True;
            return;
         end if;
      end loop;
   end Set_Frozen;

   type Slot_Mask is array (Domain_Index) of Boolean;

   procedure Mark_Subtree
     (R      : Registry;
      Id     : DI.Domain_Identity;
      Marked : out Slot_Mask;
      Count  : out Domain_Count)
   with Pre  => Valid (R) and then Id /= DI.No_Domain and then Id /= DI.System_Domain,
        Post => (for all K in Domain_Index =>
                   (if R.Slots (K).Used and then R.Slots (K).Identity = Id then Marked (K)))
   is
   begin
      Marked := [others => False];
      Count := 0;
      for I in Domain_Index loop
         pragma Loop_Invariant
           (Count <= I - 1
            and then (for all K in 1 .. I - 1 =>
                        (if R.Slots (K).Used and then R.Slots (K).Identity = Id then Marked (K))));
         if R.Slots (I).Used and then R.Slots (I).Identity = Id then
            Marked (I) := True;
            if Count < Max_Domains then Count := Count + 1; end if;
         end if;
      end loop;
      for Pass in 1 .. DP.Max_Subdomain_Depth loop
         pragma Loop_Invariant
           (for all K in Domain_Index =>
              (if R.Slots (K).Used and then R.Slots (K).Identity = Id then Marked (K)));
         for I in Domain_Index loop
            pragma Loop_Invariant
              (for all K in Domain_Index =>
                 (if R.Slots (K).Used and then R.Slots (K).Identity = Id then Marked (K)));
            if R.Slots (I).Used and then not Marked (I) and then R.Slots (I).Identity /= DI.System_Domain then
               for P in Domain_Index loop
                  pragma Loop_Invariant
                    (for all K in Domain_Index =>
                       (if R.Slots (K).Used and then R.Slots (K).Identity = Id then Marked (K)));
                  if Marked (P) and then R.Slots (P).Used and then R.Slots (I).Parent = R.Slots (P).Identity then
                     Marked (I) := True;
                     if Count < Max_Domains then Count := Count + 1; end if;
                     exit;
                  end if;
               end loop;
            end if;
         end loop;
      end loop;
   end Mark_Subtree;

   procedure Freeze_Subtree
     (R            : in out Registry;
      Id           : DI.Domain_Identity;
      Frozen_Count : out Domain_Count)
   is
      Marked : Slot_Mask;
   begin
      Frozen_Count := 0;
      if Id = DI.No_Domain or else Id = DI.System_Domain then return; end if;
      Mark_Subtree (R, Id, Marked, Frozen_Count);
      for I in Domain_Index loop
         pragma Loop_Invariant (Valid (R));
         if Marked (I) and then R.Slots (I).Used then
            R.Slots (I).Frozen := True;
         end if;
      end loop;
   end Freeze_Subtree;

   procedure Revoke_Subtree
     (R             : in out Registry;
      Id            : DI.Domain_Identity;
      Revoked_Count : out Domain_Count)
   is
      Marked : Slot_Mask;
   begin
      Revoked_Count := 0;
      if Id = DI.No_Domain or else Id = DI.System_Domain then return; end if;
      Mark_Subtree (R, Id, Marked, Revoked_Count);
      for I in Domain_Index loop
         pragma Loop_Invariant
           (Valid (R)
            and then (for all K in 1 .. I - 1 =>
                        not (R.Slots (K).Used and then R.Slots (K).Identity = Id))
            and then (for all K in I .. Max_Domains =>
                        (if R.Slots (K).Used and then R.Slots (K).Identity = Id then Marked (K))));
         if Marked (I) then
            R.Slots (I) := Empty_Record;
         end if;
      end loop;
   end Revoke_Subtree;

   function Any_Ancestor_Frozen
     (R      : Registry;
      Target : DI.Domain_Identity) return Boolean
   is
      Current : DI.Domain_Identity := Target;
      Found   : Boolean;
      Rec     : Domain_Record;
   begin
      if Target = DI.No_Domain then
         return False;
      end if;
      for Step in Domain_Index loop
         pragma Loop_Invariant (Valid (R));
         Lookup (R, Current, Found, Rec);
         if not Found then
            return False;
         end if;
         if Rec.Frozen then
            return True;
         end if;
         if Rec.Parent = DI.No_Domain or else Rec.Parent = Current then
            return False;
         end if;
         Current := Rec.Parent;
      end loop;
      return False;
   end Any_Ancestor_Frozen;

   function Is_Within_Subtree
     (R        : Registry;
      Target   : DI.Domain_Identity;
      Ancestor : DI.Domain_Identity) return Boolean
   is
      Current : DI.Domain_Identity := Target;
      Found   : Boolean;
      Rec     : Domain_Record;
   begin
      if Target = DI.No_Domain or else Ancestor = DI.No_Domain then
         return False;
      end if;
      for Step in Domain_Index loop
         pragma Loop_Invariant (Valid (R));
         Lookup (R, Current, Found, Rec);
         if not Found then
            return False;
         end if;
         if Current = Ancestor then
            return True;
         end if;
         if Rec.Parent = DI.No_Domain or else Rec.Parent = Current then
            return False;
         end if;
         Current := Rec.Parent;
      end loop;
      return False;
   end Is_Within_Subtree;

   function Can_Launch_Into
     (R              : Registry;
      Caller_Domain  : DI.Domain_Identity;
      Target_Domain  : DI.Domain_Identity;
      System_Startup : Boolean) return Boolean
   is
      Found : Boolean;
      Rec   : Domain_Record;
   begin
      if Target_Domain = DI.No_Domain then
         return False;
      end if;
      if Target_Domain = DI.System_Domain then
         return System_Startup and then Contains (R, DI.System_Domain);
      end if;
      if not System_Startup and then Caller_Domain = DI.No_Domain then
         return False;
      end if;
      Lookup (R, Target_Domain, Found, Rec);
      if not Found or else Rec.Frozen or else Any_Ancestor_Frozen (R, Target_Domain) then
         return False;
      end if;
      if Caller_Domain = DI.System_Domain then
         return True;
      end if;
      if Caller_Domain = DI.No_Domain then
         return System_Startup;
      end if;
      if Any_Ancestor_Frozen (R, Caller_Domain) then
         return False;
      end if;
      return Is_Within_Subtree (R, Target_Domain, Caller_Domain);
   end Can_Launch_Into;

   procedure Resolve_Launch
     (R                  : Registry;
      Caller_Domain      : DI.Domain_Identity;
      Requested_Domain   : DI.Domain_Identity;
      Active_Seat_Domain : DI.Domain_Identity;
      System_Startup     : Boolean;
      Result             : out Vetted_Launch_Target)
   is
   begin
      Result := (Allowed => False, Target => DI.No_Domain);
      if System_Startup then
         Result := (Allowed => True, Target => DI.System_Domain);
         return;
      end if;

      if Caller_Domain = DI.No_Domain then
         return;
      end if;

      if Requested_Domain /= DI.No_Domain then
         if Can_Launch_Into (R, Caller_Domain, Requested_Domain, System_Startup => False) then
            Result := (Allowed => True, Target => Requested_Domain);
         end if;
         return;
      end if;

      if Active_Seat_Domain /= DI.No_Domain
        and then Active_Seat_Domain /= DI.System_Domain
        and then Can_Launch_Into (R, Caller_Domain, Active_Seat_Domain, System_Startup => False)
      then
         Result := (Allowed => True, Target => Active_Seat_Domain);
         return;
      end if;

      if Caller_Domain = DI.System_Domain then
         Result := (Allowed => True, Target => DI.System_Domain);
         return;
      end if;

      if Can_Launch_Into (R, Caller_Domain, Caller_Domain, System_Startup => False) then
         Result := (Allowed => True, Target => Caller_Domain);
      end if;
   end Resolve_Launch;

   procedure Authorize_Mint_Principal
     (R                 : Registry;
      Caller_Domain     : DI.Domain_Identity;
      Has_Control_Badge : Boolean;
      Target_Kind       : DP.Principal_Kind;
      Decision          : out Vetted_Control_Decision)
   is
      Found : Boolean;
      Rec   : Domain_Record;
   begin
      Decision := (Authorized => False, Caller_Kind => DP.Ephemeral_Guest);
      if Caller_Domain = DI.No_Domain or else Target_Kind = DP.System_Principal then
         return;
      end if;
      if Caller_Domain = DI.System_Domain then
         Decision := (Authorized => True, Caller_Kind => DP.System_Principal);
         return;
      end if;
      if not Has_Control_Badge then
         return;
      end if;
      Lookup (R, Caller_Domain, Found, Rec);
      if not Found or else Rec.Frozen or else Any_Ancestor_Frozen (R, Caller_Domain) then
         return;
      end if;
      if Target_Kind = DP.Machine_Owner then
         if not DP.Can_Manage_Ownership (Rec.Kind) then
            return;
         end if;
      end if;
      if not DP.Can_Administer_Principal (Rec.Kind, Target_Kind) then
         return;
      end if;
      Decision := (Authorized => True, Caller_Kind => Rec.Kind);
   end Authorize_Mint_Principal;

   procedure Authorize_Control_Target
     (R                 : Registry;
      Caller_Domain     : DI.Domain_Identity;
      Has_Control_Badge : Boolean;
      Target_Domain     : DI.Domain_Identity;
      Decision          : out Vetted_Control_Decision)
   is
      Target_Found, Caller_Found : Boolean;
      Target_Rec, Caller_Rec     : Domain_Record;
   begin
      Decision := (Authorized => False, Caller_Kind => DP.Ephemeral_Guest);
      if Caller_Domain = DI.No_Domain
        or else Target_Domain = DI.No_Domain
        or else Target_Domain = DI.System_Domain
      then
         return;
      end if;
      Lookup (R, Target_Domain, Target_Found, Target_Rec);
      if not Target_Found then
         return;
      end if;
      if Caller_Domain = DI.System_Domain then
         Decision := (Authorized => True, Caller_Kind => DP.System_Principal);
         return;
      end if;
      if not Has_Control_Badge then
         return;
      end if;
      Lookup (R, Caller_Domain, Caller_Found, Caller_Rec);
      if not Caller_Found or else Caller_Rec.Frozen
        or else Any_Ancestor_Frozen (R, Caller_Domain)
      then
         return;
      end if;
      if not DP.Can_Administer_Principal (Caller_Rec.Kind, Target_Rec.Kind) then
         return;
      end if;
      Decision := (Authorized => True, Caller_Kind => Caller_Rec.Kind);
   end Authorize_Control_Target;

   procedure Authorize_Spawn_Subdomain
     (R                 : Registry;
      Caller_Domain     : DI.Domain_Identity;
      Has_Control_Badge : Boolean;
      Parent_Domain     : DI.Domain_Identity;
      Decision          : out Vetted_Control_Decision)
   is
      Parent_Found : Boolean;
      Parent_Rec   : Domain_Record;
   begin
      Decision := (Authorized => False, Caller_Kind => DP.Ephemeral_Guest);
      if Caller_Domain = DI.No_Domain
        or else Parent_Domain = DI.No_Domain
        or else Parent_Domain = DI.System_Domain
      then
         return;
      end if;
      Lookup (R, Parent_Domain, Parent_Found, Parent_Rec);
      if not Parent_Found or else Parent_Rec.Frozen
        or else Any_Ancestor_Frozen (R, Parent_Domain)
      then
         return;
      end if;
      if Caller_Domain = Parent_Domain then
         Decision := (Authorized => True, Caller_Kind => Parent_Rec.Kind);
         return;
      end if;
      Authorize_Control_Target
        (R, Caller_Domain, Has_Control_Badge, Parent_Domain, Decision);
   end Authorize_Spawn_Subdomain;

   function Can_Create_Bridge
     (R              : Registry;
      Src_Id         : DI.Domain_Identity;
      Dst_Id         : DI.Domain_Identity;
      Guard_Approved : Boolean) return Boolean
   is
      Src_Found, Dst_Found : Boolean;
      Src_Rec, Dst_Rec     : Domain_Record;
      Transfer_Req         : constant DP.Claim_Requirement :=
        (Require_Auth           => False,
         Min_Auth               => DP.Unauthenticated,
         Require_Local_Presence => False,
         Require_Recent_Confirm => False);
   begin
      Lookup (R, Src_Id, Src_Found, Src_Rec);
      Lookup (R, Dst_Id, Dst_Found, Dst_Rec);
      if not Src_Found or else not Dst_Found then
         return False;
      end if;
      if Src_Rec.Frozen or else Dst_Rec.Frozen then
         return False;
      end if;
      return DP.Allow_Cross_Domain_Transfer
        (Src_Rank       => Src_Rec.Spec.Rank,
         Dst_Rank       => Dst_Rec.Spec.Rank,
         Guard_Approved => Guard_Approved,
         Held_Claims    => Effective_Claims (R, Src_Id),
         Transfer_Req   => Transfer_Req);
   end Can_Create_Bridge;

   procedure Update_Claims
     (R      : in out Registry;
      Claims : DP.Principal_Claims)
   is
   begin
      R.Claims := Claims;
   end Update_Claims;

   procedure Update_Domain_Claims
     (R         : in out Registry;
      Target_Id : DI.Domain_Identity;
      Claims    : DP.Principal_Claims;
      OK        : out Boolean)
   is
   begin
      OK := False;
      if Target_Id = DI.No_Domain or else Target_Id = DI.System_Domain then
         return;
      end if;
      for I in Domain_Index loop
         pragma Loop_Invariant
           (Valid (R)
            and then (for all K in Domain_Index =>
                        R.Slots (K).Used = R'Loop_Entry.Slots (K).Used
                        and then R.Slots (K).Identity = R'Loop_Entry.Slots (K).Identity
                        and then R.Slots (K).Claims = R'Loop_Entry.Slots (K).Claims
                        and then R.Slots (K).Has_Own_Claims =
                                   R'Loop_Entry.Slots (K).Has_Own_Claims));
         if R.Slots (I).Used and then R.Slots (I).Identity = Target_Id then
            R.Slots (I).Has_Own_Claims := True;
            R.Slots (I).Claims := Claims;
            OK := True;
            return;
         end if;
      end loop;
   end Update_Domain_Claims;

   procedure Lock_Principal_Claims
     (R       : in out Registry;
      Root_Id : DI.Domain_Identity;
      OK      : out Boolean)
   is
      Found_Any : Boolean := False;
   begin
      OK := False;
      if Root_Id = DI.No_Domain or else Root_Id = DI.System_Domain then
         return;
      end if;
      for I in Domain_Index loop
         pragma Loop_Invariant
           (Valid (R)
            and then (for all K in Domain_Index =>
                        R.Slots (K).Used = R'Loop_Entry.Slots (K).Used
                        and then R.Slots (K).Identity = R'Loop_Entry.Slots (K).Identity
                        and then R.Slots (K).Root_Domain = R'Loop_Entry.Slots (K).Root_Domain
                        and then (if R.Slots (K).Used
                                     and then R.Slots (K).Identity /= Root_Id
                                     and then R.Slots (K).Root_Domain /= Root_Id
                                  then
                                     R.Slots (K).Claims = R'Loop_Entry.Slots (K).Claims
                                     and then R.Slots (K).Has_Own_Claims =
                                                R'Loop_Entry.Slots (K).Has_Own_Claims)));
         if R.Slots (I).Used
           and then (R.Slots (I).Identity = Root_Id
                     or else R.Slots (I).Root_Domain = Root_Id)
         then
            --  Root keeps Has_Own_Claims = True (locked to Unauthenticated);
            --  child Zones clear Has_Own_Claims so they inherit Root's locked
            --  state now and automatically unlock when Root re-authenticates.
            R.Slots (I).Has_Own_Claims := (R.Slots (I).Identity = Root_Id);
            R.Slots (I).Claims := DP.Unauthenticated_Claims;
            Found_Any := True;
         end if;
      end loop;
      OK := Found_Any;
   end Lock_Principal_Claims;

   function Effective_Claims
     (R  : Registry;
      Id : DI.Domain_Identity) return DP.Principal_Claims
   is
      Found      : Boolean;
      Rec        : Domain_Record;
      Root_Found : Boolean;
      Root_Rec   : Domain_Record;
   begin
      Lookup (R, Id, Found, Rec);
      if not Found then
         return DP.Unauthenticated_Claims;
      end if;
      if Rec.Has_Own_Claims then
         return Rec.Claims;
      end if;
      if Rec.Root_Domain /= DI.No_Domain and then Rec.Root_Domain /= Id then
         Lookup (R, Rec.Root_Domain, Root_Found, Root_Rec);
         if Root_Found and then Root_Rec.Has_Own_Claims then
            return Root_Rec.Claims;
         end if;
      end if;
      return R.Claims;
   end Effective_Claims;

   procedure Note_Process_Delta
     (R         : in out Registry;
      Id        : DI.Domain_Identity;
      Increment : Boolean)
   is
   begin
      if Id = DI.No_Domain then
         return;
      end if;
      for I in Domain_Index loop
         pragma Loop_Invariant (Valid (R));
         if R.Slots (I).Used and then R.Slots (I).Identity = Id then
            if Increment then
               if R.Slots (I).Process_Count < Unsigned_32'Last then
                  R.Slots (I).Process_Count := R.Slots (I).Process_Count + 1;
               end if;
            else
               if R.Slots (I).Process_Count > 0 then
                  R.Slots (I).Process_Count := R.Slots (I).Process_Count - 1;
               end if;
            end if;
            return;
         end if;
      end loop;
   end Note_Process_Delta;

   procedure Snapshot_Trust_Map
     (R       : Registry;
      Entries : out Trust_Map_Array;
      Count   : out Domain_Count)
   is
      N : Domain_Count := 0;
   begin
      Entries := [others => (others => <>)];
      for I in Domain_Index loop
         pragma Loop_Invariant (N <= I - 1);
         if R.Slots (I).Used then
            N := N + 1;
            declare
               Rec   : Domain_Record renames R.Slots (I);
               Flags : DCA.Trust_Map_Flags := DCA.TM_Flag_Active;
            begin
               if Rec.Frozen then
                  Flags := Flags or DCA.TM_Flag_Frozen;
               end if;
               if Rec.Spec.Shielded then
                  Flags := Flags or DCA.TM_Flag_Shielded;
               end if;
               if Rec.Spec.Envelope.Network.Profile /= DP.No_Network then
                  Flags := Flags or DCA.TM_Flag_Allow_Net;
               end if;
               if Rec.Spec.Envelope.Network.Allow_LAN then
                  Flags := Flags or DCA.TM_Flag_Allow_LAN;
               end if;
               if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Desktop) then
                  Flags := Flags or DCA.TM_Flag_Allow_Desktop;
               end if;
               Entries (N) :=
                 (Domain_Word   => DI.To_Word (Rec.Identity),
                  Parent_Word   => DI.To_Word (Rec.Parent),
                  Flags         => Flags,
                  Accent_RGB    => Rec.Accent_RGB,
                  Rank          => Unsigned_8 (Rec.Spec.Rank),
                  Depth         => Unsigned_8 (Rec.Depth),
                  Label_Len     => Unsigned_8 (Rec.Label_Len),
                  Reserved      => 0,
                  Process_Count => Rec.Process_Count,
                  Label         => Rec.Label);
            end;
         end if;
      end loop;
      Count := N;
   end Snapshot_Trust_Map;

end Domain_Registry;
