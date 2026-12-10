-------------------------------------------------------------------------------
--  CuBit OS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domains kernel security state machine implementation (CTX-001).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Trust_Domains with
   SPARK_Mode => On
is
   procedure Init_Table (T : out Domain_Table; System_Shielded : Boolean := False) is
   begin
      T := (Domains => [others => (others => <>)]);
      T.Domains (System_Domain_Slot) :=
        (Identity => System_Domain,
         Parent   => No_Domain_Slot,
         Depth    => 0,
         State    => Active,
         Epoch    => 1,
         Shielded => System_Shielded,
         Next_Gen => Domain_Identities.Initial_Generation + 1);
   end Init_Table;

   procedure Create_Domain
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Parent      : Domain_Slot_Or_None;
      Shielded    : Boolean;
      Result      : out Create_Result;
      Id          : out Domain_Identity)
   is
      Gen       : Domain_Identities.Generation;
      New_Depth : Domain_Depth := 0;
   begin
      Id := No_Domain;

      if T.Domains (Target_Slot).State /= Unused then
         Result := Slot_Busy;
         return;
      end if;

      if T.Domains (Target_Slot).Next_Gen > Generation_Limit
        or else T.Domains (Target_Slot).Epoch > Epoch_Limit
      then
         Result := Generation_Exhausted;
         return;
      end if;

      if Parent /= No_Domain_Slot then
         if Parent = Target_Slot or else T.Domains (Parent).State /= Active then
            Result := Parent_Invalid;
            return;
         end if;
         if T.Domains (Parent).Depth = Max_Depth then
            Result := Depth_Exceeded;
            return;
         end if;
         if T.Domains (Parent).Shielded and then not Shielded then
            Result := Shield_Downgrade;
            return;
         end if;
         New_Depth := T.Domains (Parent).Depth + 1;
      end if;

      Gen := T.Domains (Target_Slot).Next_Gen;
      Id := Encode (Domain_Identities.Slot (Target_Slot), Gen);
      Lemma_Encode_Injective (Domain_Identities.Slot (Target_Slot), No_Slot, Gen, 0);

      T.Domains (Target_Slot) :=
        (Identity => Id,
         Parent   => Parent,
         Depth    => New_Depth,
         State    => Active,
         Epoch    => T.Domains (Target_Slot).Epoch,
         Shielded => Shielded,
         Next_Gen => Gen + 1);
      Result := Created;
   end Create_Domain;

   procedure Reclaim_Dead_Slot
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Result      : out Reclaim_Result)
   is
      T_Old      : constant Domain_Table := T;
      Kept_Gen   : constant Domain_Identities.Generation := T.Domains (Target_Slot).Next_Gen;
      Kept_Epoch : constant Domain_Epoch := T.Domains (Target_Slot).Epoch;
   begin
      if T.Domains (Target_Slot).State /= Dead then
         Result := Not_Dead;
         return;
      end if;

      for S in Domain_Slot loop
         if T.Domains (S).State /= Unused and then T.Domains (S).Parent = Target_Slot then
            Result := Has_Children;
            return;
         end if;
         pragma Loop_Invariant
           (for all K in Domain_Slot'First .. S =>
              not (T.Domains (K).State /= Unused
                   and then T.Domains (K).Parent = Target_Slot));
      end loop;

      T.Domains (Target_Slot) :=
        (Identity => No_Domain,
         Parent   => No_Domain_Slot,
         Depth    => 0,
         State    => Unused,
         Epoch    => Kept_Epoch,
         Shielded => False,
         Next_Gen => Kept_Gen);
      Result := Reclaimed;

      for K in Domain_Slot loop
         pragma Assert (Valid_Record (T_Old.Domains (K), K));
         pragma Assert (Valid_Edge (T_Old, K));
         pragma Assert (Valid_Record (T.Domains (K), K));
         pragma Assert (Valid_Edge (T, K));
         pragma Loop_Invariant
           (for all J in Domain_Slot'First .. K =>
              Valid_Record (T.Domains (J), J) and then Valid_Edge (T, J));
      end loop;
   end Reclaim_Dead_Slot;

   procedure Collect_Subtree
     (T    : Domain_Table;
      Root : Domain_Slot;
      Mask : out Subtree_Mask)
   is
      Root_Depth : constant Domain_Depth := T.Domains (Root).Depth;
   begin
      pragma Assert
        (for all K in Domain_Slot =>
           (if T.Domains (K).State /= Unused
               and then T.Domains (K).Parent /= No_Domain_Slot
            then T.Domains (T.Domains (K).Parent).Depth < T.Domains (K).Depth));

      Mask := [others => False];
      Mask (Root) := True;

      if Root_Depth < Max_Depth then
         for D in Root_Depth + 1 .. Max_Depth loop
            pragma Loop_Invariant (Mask (Root));
            pragma Loop_Invariant
              (for all K in Domain_Slot =>
                 (if Mask (K) then
                     T.Domains (K).State /= Unused
                     and then T.Domains (K).Depth >= Root_Depth
                     and then T.Domains (K).Depth < D));
            pragma Loop_Invariant
              (for all K in Domain_Slot =>
                 (if T.Domains (K).State /= Unused
                     and then T.Domains (K).Depth < D
                     and then T.Domains (K).Parent /= No_Domain_Slot
                     and then Mask (T.Domains (K).Parent)
                  then Mask (K)));

            for S in Domain_Slot loop
               if T.Domains (S).State /= Unused
                 and then T.Domains (S).Depth = D
                 and then T.Domains (S).Parent /= No_Domain_Slot
                 and then Mask (T.Domains (S).Parent)
               then
                  Mask (S) := True;
                  pragma Assert
                    (for all K in Domain_Slot =>
                       (if T.Domains (K).State /= Unused
                           and then T.Domains (K).Depth <= D
                           and then T.Domains (K).Parent /= No_Domain_Slot
                        then T.Domains (K).Parent /= S));
               end if;

               pragma Loop_Invariant (Mask (Root));
               pragma Loop_Invariant
                 (for all K in Domain_Slot =>
                    (if Mask (K) then
                        T.Domains (K).State /= Unused
                        and then T.Domains (K).Depth >= Root_Depth
                        and then T.Domains (K).Depth <= D));
               pragma Loop_Invariant
                 (for all K in Domain_Slot =>
                    (if T.Domains (K).State /= Unused
                        and then T.Domains (K).Depth < D
                        and then T.Domains (K).Parent /= No_Domain_Slot
                        and then Mask (T.Domains (K).Parent)
                     then Mask (K)));
               pragma Loop_Invariant
                 (for all K in Domain_Slot'First .. S =>
                    (if T.Domains (K).State /= Unused
                        and then T.Domains (K).Depth = D
                        and then T.Domains (K).Parent /= No_Domain_Slot
                        and then Mask (T.Domains (K).Parent)
                     then Mask (K)));
            end loop;
         end loop;
      end if;
   end Collect_Subtree;

   procedure Freeze_Subtree
     (T        : in out Domain_Table;
      Root     : Domain_Slot;
      Affected : out Subtree_Mask)
   is
      T_Old : constant Domain_Table := T;
   begin
      Collect_Subtree (T, Root, Affected);

      for S in Domain_Slot loop
         pragma Loop_Invariant
           (for all K in Domain_Slot =>
              T.Domains (K).Identity = T_Old.Domains (K).Identity
              and then T.Domains (K).Parent = T_Old.Domains (K).Parent
              and then T.Domains (K).Depth = T_Old.Domains (K).Depth
              and then T.Domains (K).Epoch = T_Old.Domains (K).Epoch
              and then T.Domains (K).Shielded = T_Old.Domains (K).Shielded
              and then T.Domains (K).Next_Gen = T_Old.Domains (K).Next_Gen);
         pragma Loop_Invariant
           (for all K in Domain_Slot =>
              (if K < S then
                  (if Affected (K) then
                      T.Domains (K).State /= Active
                      and then (if T_Old.Domains (K).State = Active then
                                   T.Domains (K).State = Frozen
                                else
                                   T.Domains (K).State = T_Old.Domains (K).State)
                   else
                      T.Domains (K).State = T_Old.Domains (K).State)
               else
                  T.Domains (K).State = T_Old.Domains (K).State));

         if Affected (S) and then T.Domains (S).State = Active then
            T.Domains (S).State := Frozen;
         end if;
      end loop;

      for K in Domain_Slot loop
         pragma Assert (Valid_Record (T_Old.Domains (K), K));
         pragma Assert (Valid_Edge (T_Old, K));
         pragma Assert (Valid_Record (T.Domains (K), K));
         pragma Assert (Valid_Edge (T, K));
         pragma Loop_Invariant
           (for all J in Domain_Slot'First .. K =>
              Valid_Record (T.Domains (J), J) and then Valid_Edge (T, J));
      end loop;
   end Freeze_Subtree;

   procedure Unfreeze_Domain
     (T      : in out Domain_Table;
      Target : Domain_Slot;
      Result : out Unfreeze_Result)
   is
      T_Old : constant Domain_Table := T;
      P     : constant Domain_Slot_Or_None := T.Domains (Target).Parent;
   begin
      if T.Domains (Target).State /= Frozen then
         Result := Not_Frozen;
         return;
      end if;

      if P /= No_Domain_Slot and then T.Domains (P).State /= Active then
         Result := Parent_Not_Active;
         return;
      end if;

      T.Domains (Target).State := Active;
      Result := Unfrozen;

      for K in Domain_Slot loop
         pragma Assert (Valid_Record (T_Old.Domains (K), K));
         pragma Assert (Valid_Edge (T_Old, K));
         pragma Assert (Valid_Record (T.Domains (K), K));
         pragma Assert (Valid_Edge (T, K));
         pragma Loop_Invariant
           (for all J in Domain_Slot'First .. K =>
              Valid_Record (T.Domains (J), J) and then Valid_Edge (T, J));
      end loop;
   end Unfreeze_Domain;

   procedure Begin_Revoke_Subtree
     (T        : in out Domain_Table;
      Root     : Domain_Slot;
      Affected : out Subtree_Mask)
   is
      T_Old : constant Domain_Table := T;
   begin
      Collect_Subtree (T, Root, Affected);

      for S in Domain_Slot loop
         pragma Loop_Invariant
           (for all K in Domain_Slot =>
              T.Domains (K).Identity = T_Old.Domains (K).Identity
              and then T.Domains (K).Parent = T_Old.Domains (K).Parent
              and then T.Domains (K).Depth = T_Old.Domains (K).Depth
              and then T.Domains (K).Shielded = T_Old.Domains (K).Shielded
              and then T.Domains (K).Next_Gen = T_Old.Domains (K).Next_Gen);
         pragma Loop_Invariant
           (for all K in Domain_Slot =>
              (if K < S then
                  (if Affected (K) then
                      T.Domains (K).State in Revoking | Dead
                      and then (if T_Old.Domains (K).State in Active | Frozen then
                                   T.Domains (K).State = Revoking
                                   and then T.Domains (K).Epoch = T_Old.Domains (K).Epoch + 1
                                else
                                   T.Domains (K) = T_Old.Domains (K))
                   else
                      T.Domains (K) = T_Old.Domains (K))
               else
                  T.Domains (K) = T_Old.Domains (K)));

         if Affected (S) and then T.Domains (S).State in Active | Frozen then
            pragma Assert (Valid_Record (T_Old.Domains (S), S));
            T.Domains (S).Epoch := T.Domains (S).Epoch + 1;
            T.Domains (S).State := Revoking;
         end if;
      end loop;

      for K in Domain_Slot loop
         pragma Assert (Valid_Record (T_Old.Domains (K), K));
         pragma Assert (Valid_Edge (T_Old, K));
         pragma Assert (Valid_Record (T.Domains (K), K));
         pragma Assert (Valid_Edge (T, K));
         pragma Loop_Invariant
           (for all J in Domain_Slot'First .. K =>
              Valid_Record (T.Domains (J), J) and then Valid_Edge (T, J));
      end loop;
   end Begin_Revoke_Subtree;

   procedure Finish_Revoke
     (T      : in out Domain_Table;
      Target : Domain_Slot)
   is
   begin
      T.Domains (Target).State := Dead;
   end Finish_Revoke;

   procedure Transfer_Memory_Cap
     (T               : Domain_Table;
      Sender_Domain   : Domain_Slot;
      Receiver_Domain : Domain_Slot;
      Ep              : Endpoint_Descriptor;
      Direction       : Flow_Direction;
      Mode            : Cap_Transfer_Mode;
      Src             : Memory_Cap;
      Requested       : CapabilityRights;
      Dst             : out Memory_Cap;
      Result          : out Transfer_Result)
   is
      Effective_Rights : CapabilityRights := Requested;
   begin
      Dst := Null_Memory_Cap;

      if not Endpoint_Connects (T, Sender_Domain, Receiver_Domain, Ep, Direction) then
         Result := Call_Refused;
         return;
      end if;

      if not Memory_Cap_Transferable_Now (T, Src) then
         Result := Cap_Stale;
         return;
      end if;

      if Mode = Copy_Cap and then not Src.Rights (RIGHT_GRANT) then
         Result := No_Grant_Right;
         return;
      end if;

      if not isSubsetOf (Requested, Src.Rights) then
         Result := Would_Amplify;
         return;
      end if;

      declare
         Diff : constant CapabilityRights := Requested and not Src.Rights with Ghost;
      begin
         pragma Assert (Diff = NO_RIGHTS);
         pragma Assert (not Diff (RIGHT_WRITE));
         pragma Assert (not Diff (RIGHT_GRANT));
      end;

      --  RIGHT_REVOKE never travels (matching Capability_Derivation CD-X).
      Effective_Rights (RIGHT_REVOKE) := False;

      if Src.Sealed_Export_RO then
         if Requested (RIGHT_WRITE) then
            Result := Write_On_Export_RO;
            return;
         end if;
      elsif Sender_Domain /= Receiver_Domain then
         if Src.Owner_Domain /= Sender_Domain then
            Result := Third_Domain_Smuggle;
            return;
         end if;
         --  Strip RIGHT_GRANT on cross-domain mutable CAP_MEMORY transfer.
         Effective_Rights (RIGHT_GRANT) := False;
      end if;

      Dst :=
        (Valid            => True,
         Owner_Domain     => Src.Owner_Domain,
         Owner_Epoch      => Src.Owner_Epoch,
         Sealed_Export_RO => Src.Sealed_Export_RO,
         Rights           => Effective_Rights);
      Result := Transferred;
   end Transfer_Memory_Cap;

   procedure Transfer_Endpoint_Cap
     (T               : Domain_Table;
      Sender_Domain   : Domain_Slot;
      Receiver_Domain : Domain_Slot;
      Ep              : Endpoint_Descriptor;
      Direction       : Flow_Direction;
      Mode            : Cap_Transfer_Mode;
      Src             : Endpoint_Cap;
      Requested       : CapabilityRights;
      Dst             : out Endpoint_Cap;
      Result          : out Transfer_Result)
   is
      Effective_Rights : CapabilityRights := Requested;
   begin
      Dst := Null_Endpoint_Cap;

      if not Endpoint_Connects (T, Sender_Domain, Receiver_Domain, Ep, Direction) then
         Result := Call_Refused;
         return;
      end if;

      if not Src.Valid or else not Endpoint_Live (T, Src.Target) then
         Result := Cap_Stale;
         return;
      end if;

      if Mode = Copy_Cap and then not Src.Rights (RIGHT_GRANT) then
         Result := No_Grant_Right;
         return;
      end if;

      if not isSubsetOf (Requested, Src.Rights) then
         Result := Would_Amplify;
         return;
      end if;

      --  Enforce Endpoint_Cap_Valid for the receiving domain.
      if Src.Target.Owner_Domain /= Receiver_Domain
        and then Src.Target.Kind /= Broker_Endpoint
        and then not (Src.Target.Kind = Bridge_Endpoint
                      and then Src.Target.Bridge_Peer = Receiver_Domain)
      then
         Result := Endpoint_Membrane_Refused;
         return;
      end if;

      Effective_Rights (RIGHT_REVOKE) := False;

      Dst :=
        (Valid  => True,
         Target => Src.Target,
         Rights => Effective_Rights);
      Result := Transferred;
   end Transfer_Endpoint_Cap;

   procedure Transfer_Memory_Into_Table
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : in out Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Dst_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Result    : out Transfer_Result)
   is
      New_Cap : Memory_Cap;
   begin
      Transfer_Memory_Cap
        (T               => T,
         Sender_Domain   => Proc_Dom (Sender),
         Receiver_Domain => Proc_Dom (Receiver),
         Ep              => Ep,
         Direction       => Direction,
         Mode            => Mode,
         Src             => Caps.Mem_Caps (Sender, Src_Slot),
         Requested       => Requested,
         Dst             => New_Cap,
         Result          => Result);

      if Result = Transferred then
         if Mode = Move_Cap then
            Caps.Mem_Caps (Sender, Src_Slot) := Null_Memory_Cap;
         end if;
         Caps.Mem_Caps (Receiver, Dst_Slot) := New_Cap;
      end if;
   end Transfer_Memory_Into_Table;

   procedure Transfer_Endpoint_Into_Table
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : in out Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Dst_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Result    : out Transfer_Result)
   is
      Caps_Old : constant Global_Cap_State := Caps with Ghost;
      New_Cap  : Endpoint_Cap;
   begin
      Transfer_Endpoint_Cap
        (T               => T,
         Sender_Domain   => Proc_Dom (Sender),
         Receiver_Domain => Proc_Dom (Receiver),
         Ep              => Ep,
         Direction       => Direction,
         Mode            => Mode,
         Src             => Caps.Ep_Caps (Sender, Src_Slot),
         Requested       => Requested,
         Dst             => New_Cap,
         Result          => Result);

      if Result = Transferred then
         pragma Assert (Endpoint_Cap_Valid (New_Cap, Proc_Dom (Receiver)));
         pragma Assert (Endpoint_Cap_Valid (Null_Endpoint_Cap, Proc_Dom (Sender)));
         if Mode = Move_Cap then
            Caps.Ep_Caps (Sender, Src_Slot) := Null_Endpoint_Cap;
         end if;
         Caps.Ep_Caps (Receiver, Dst_Slot) := New_Cap;
         pragma Assert
           (for all P in Model_Process =>
              (for all C in Model_Cap_Slot =>
                 (if P = Receiver and then C = Dst_Slot then
                     Caps.Ep_Caps (P, C) = New_Cap
                  elsif Mode = Move_Cap and then P = Sender and then C = Src_Slot then
                     Caps.Ep_Caps (P, C) = Null_Endpoint_Cap
                  else
                     Caps.Ep_Caps (P, C) = Caps_Old.Ep_Caps (P, C))));
         pragma Assert
           (for all P in Model_Process =>
              (for all C in Model_Cap_Slot =>
                 Endpoint_Cap_Valid (Caps.Ep_Caps (P, C), Proc_Dom (P))));
      end if;
   end Transfer_Endpoint_Into_Table;

   procedure Begin_Switch
     (T    : Domain_Table;
      S    : in out CPU_Switch_State;
      Next : Domain_Slot)
   is
   begin
      S.Next := Next;
      S.In_Progress := True;
      S.Scrub_Done := not Should_Scrub_Switch (T, S.Current, Next);
      S.L1D_Flush_Done := not Should_Flush_L1D (T, S.Current, Next);
   end Begin_Switch;

   procedure Record_Scrub_Done
     (S             : in out CPU_Switch_State;
      Did_L1D_Flush : Boolean)
   is
   begin
      S.Scrub_Done := True;
      S.L1D_Flush_Done := S.L1D_Flush_Done or else Did_L1D_Flush;
   end Record_Scrub_Done;

   procedure Commit_Switch
     (T              : Domain_Table;
      S              : in out CPU_Switch_State;
      Sibling_Domain : Domain_Slot_Or_None)
   is
      pragma Unreferenced (T, Sibling_Domain);
   begin
      S.Current := S.Next;
      S.Next := No_Domain_Slot;
      S.In_Progress := False;
      S.Scrub_Done := False;
      S.L1D_Flush_Done := False;
   end Commit_Switch;

   procedure Lemma_No_Third_Domain_Smuggling
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : Global_Cap_State;
      Broker    : Model_Process;
      Victim    : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Dst       : out Memory_Cap;
      Result    : out Transfer_Result)
   is
   begin
      Transfer_Memory_Cap
        (T               => T,
         Sender_Domain   => Proc_Dom (Broker),
         Receiver_Domain => Proc_Dom (Victim),
         Ep              => Ep,
         Direction       => Direction,
         Mode            => Mode,
         Src             => Caps.Mem_Caps (Broker, Src_Slot),
         Requested       => Requested,
         Dst             => Dst,
         Result          => Result);
   end Lemma_No_Third_Domain_Smuggling;

   procedure Lemma_No_Local_Endpoint_Leak
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Dst       : out Endpoint_Cap;
      Result    : out Transfer_Result)
   is
   begin
      Transfer_Endpoint_Cap
        (T               => T,
         Sender_Domain   => Proc_Dom (Sender),
         Receiver_Domain => Proc_Dom (Receiver),
         Ep              => Ep,
         Direction       => Direction,
         Mode            => Mode,
         Src             => Caps.Ep_Caps (Sender, Src_Slot),
         Requested       => Requested,
         Dst             => Dst,
         Result          => Result);
   end Lemma_No_Local_Endpoint_Leak;

   procedure Lemma_Revoke_Invalidates_Root_And_Child
     (T         : in out Domain_Table;
      Root      : Domain_Slot;
      Child     : Domain_Slot;
      Ep_Root   : Endpoint_Descriptor;
      Ep_Child  : Endpoint_Descriptor;
      Cap_Root  : Memory_Cap;
      Cap_Child : Memory_Cap;
      Affected  : out Subtree_Mask)
   is
   begin
      Begin_Revoke_Subtree (T, Root, Affected);
      pragma Assert (Affected (Root));
      pragma Assert (Affected (Child));
      pragma Assert (not Endpoint_Live (T, Ep_Root));
      pragma Assert (not Endpoint_Live (T, Ep_Child));
      pragma Assert (not Memory_Cap_Live (T, Cap_Root));
      pragma Assert (not Memory_Cap_Live (T, Cap_Child));
   end Lemma_Revoke_Invalidates_Root_And_Child;

   procedure Lemma_Recycle_Never_Reissues_Identity
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Parent      : Domain_Slot_Or_None;
      Shielded    : Boolean;
      Prior_Id    : out Domain_Identity;
      Rec_Res     : out Reclaim_Result;
      Cre_Res     : out Create_Result;
      New_Id      : out Domain_Identity)
   is
      Prior_Gen : constant Domain_Identities.Generation :=
        Generation_Of (T.Domains (Target_Slot).Identity);
   begin
      Prior_Id := T.Domains (Target_Slot).Identity;
      Reclaim_Dead_Slot (T, Target_Slot, Rec_Res);
      Create_Domain (T, Target_Slot, Parent, Shielded, Cre_Res, New_Id);
      if Cre_Res = Created then
         Lemma_Encode_Injective
           (Domain_Identities.Slot (Target_Slot),
            Domain_Identities.Slot (Target_Slot),
            Prior_Gen,
            Generation_Of (New_Id));
         pragma Assert (Generation_Of (New_Id) /= Prior_Gen);
         pragma Assert (New_Id /= Prior_Id);
      end if;
   end Lemma_Recycle_Never_Reissues_Identity;

   procedure Lemma_Locally_Respects_Transfer
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : in out Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Observer  : Domain_Slot;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Dst_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Result    : out Transfer_Result)
   is
      pragma Unreferenced (Observer);
   begin
      Transfer_Memory_Into_Table
        (T         => T,
         Proc_Dom  => Proc_Dom,
         Caps      => Caps,
         Sender    => Sender,
         Receiver  => Receiver,
         Ep        => Ep,
         Direction => Direction,
         Mode      => Mode,
         Src_Slot  => Src_Slot,
         Dst_Slot  => Dst_Slot,
         Requested => Requested,
         Result    => Result);
   end Lemma_Locally_Respects_Transfer;

   procedure Lemma_Recycle_Never_Revives_Stale_Bridge_Or_Cap
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Parent      : Domain_Slot_Or_None;
      Shielded    : Boolean;
      Prior_Ep    : Endpoint_Descriptor;
      Prior_Br    : Endpoint_Descriptor;
      Prior_Cap   : Memory_Cap;
      Affected    : out Subtree_Mask;
      Rec_Res     : out Reclaim_Result;
      Cre_Res     : out Create_Result;
      New_Id      : out Domain_Identity)
   is
      Prior_Epoch : constant Domain_Epoch := T.Domains (Target_Slot).Epoch;
   begin
      Begin_Revoke_Subtree (T, Target_Slot, Affected);
      pragma Assert (T.Domains (Target_Slot).Epoch = Prior_Epoch + 1);
      Finish_Revoke (T, Target_Slot);
      pragma Assert (T.Domains (Target_Slot).Epoch = Prior_Epoch + 1);
      Reclaim_Dead_Slot (T, Target_Slot, Rec_Res);
      pragma Assert (Rec_Res = Reclaimed);
      pragma Assert (T.Domains (Target_Slot).Epoch = Prior_Epoch + 1);
      Create_Domain (T, Target_Slot, Parent, Shielded, Cre_Res, New_Id);
      pragma Assert (T.Domains (Target_Slot).Epoch = Prior_Epoch + 1);
      pragma Assert (T.Domains (Target_Slot).Epoch /= Prior_Epoch);
      pragma Assert (not Endpoint_Live (T, Prior_Ep));
      pragma Assert (not Can_Call_Endpoint (T, Target_Slot, Prior_Br));
      pragma Assert (not Memory_Cap_Live (T, Prior_Cap));
   end Lemma_Recycle_Never_Revives_Stale_Bridge_Or_Cap;

   procedure Apply_Endpoint_Policy
     (Ep             : in out Endpoint_Descriptor;
      New_Kind       : Endpoint_Kind;
      New_Peer       : Domain_Slot_Or_None;
      Applied        : out Boolean;
      New_Peer_Epoch : Domain_Epoch := 1)
   is
   begin
      if Can_Set_Endpoint_Policy
        (Ep.Owner_Domain, Ep.Kind, Ep.Bridge_Peer, New_Kind, New_Peer)
      then
         if Ep.Kind = Local_Only then
            Ep.Bridge_Peer_Epoch := New_Peer_Epoch;
         end if;
         Ep.Kind := New_Kind;
         Ep.Bridge_Peer := New_Peer;
         Applied := True;
      else
         Applied := False;
      end if;
   end Apply_Endpoint_Policy;

end Trust_Domains;
