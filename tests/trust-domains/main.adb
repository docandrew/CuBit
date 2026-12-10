pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces;
with Capabilities; use Capabilities;
with Domain_Identities; use Domain_Identities;
with Trust_Domains; use Trust_Domains;

procedure Main is
   use type Interfaces.Unsigned_64;

   Checks : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   T         : Domain_Table;
   Res       : Create_Result;
   Rec_Res   : Reclaim_Result;
   Id_Work   : Domain_Identity;
   Id_Web    : Domain_Identity;
   Id_Web_2  : Domain_Identity;
   Id_Tab    : Domain_Identity;
   Id_Bad    : Domain_Identity;
   Affected  : Subtree_Mask;
   Unf_Res   : Unfreeze_Result;

   Work_Slot : constant Domain_Slot := 2;
   Web_Slot  : constant Domain_Slot := 3;
   Tab_Slot  : constant Domain_Slot := 4;
   Pers_Slot : constant Domain_Slot := 5;

   Proc_Dom  : Process_Domain_Map := [others => System_Domain_Slot];
   Caps      : Global_Cap_State;
   T_Res     : Transfer_Result;
   Ep_Broker : Endpoint_Descriptor;
   Ep_Local  : Endpoint_Descriptor;
   Ep_Bridge : Endpoint_Descriptor;

   Sw : CPU_Switch_State := Initial_Switch_State;
begin
   --  1. Domain_Identities round-trip and non-collision.
   Check (Slot_Of (System_Domain) = System_Slot, "System_Domain slot");
   Check (Generation_Of (System_Domain) = Domain_Identities.Initial_Generation, "System_Domain gen");
   Check (To_Word (System_Domain) /= To_Word (No_Domain), "System_Domain /= No_Domain");
   Check (From_Word (To_Word (System_Domain)) = System_Domain, "To_Word/From_Word");

   --  2. Init_Table and forest creation (TD-1).
   Init_Table (T, System_Shielded => False);
   Check (Valid_Table (T), "Init_Table valid");

   Create_Domain (T, Work_Slot, No_Domain_Slot, Shielded => False, Result => Res, Id => Id_Work);
   Check (Res = Created and then Id_Work /= No_Domain, "Create Work");

   Create_Domain (T, Web_Slot, No_Domain_Slot, Shielded => True, Result => Res, Id => Id_Web);
   Check (Res = Created and then Id_Web /= Id_Work, "Create Web (Shielded)");

   --  Attempting to downgrade Shielded on a child of Web must be refused.
   Create_Domain (T, Tab_Slot, Web_Slot, Shielded => False, Result => Res, Id => Id_Bad);
   Check (Res = Shield_Downgrade and then Id_Bad = No_Domain, "Refuse Shield_Downgrade");

   --  Shielded child of Web succeeds with Depth = 1.
   Create_Domain (T, Tab_Slot, Web_Slot, Shielded => True, Result => Res, Id => Id_Tab);
   Check (Res = Created and then T.Domains (Tab_Slot).Depth = 1, "Create Web/Tab child");

   Create_Domain (T, Pers_Slot, No_Domain_Slot, Shielded => False, Result => Res, Id => Id_Bad);
   Check (Res = Created, "Create Personal");

   --  3. Hard cross-domain CAP_MEMORY + CAP_ENDPOINT membrane (TD-3, TD-4).
   Proc_Dom (1) := System_Domain_Slot; --  Broker (e.g., filesystem)
   Proc_Dom (2) := Work_Slot;          --  Work client
   Proc_Dom (3) := Web_Slot;           --  Untrusted Web client

   Caps.Mem_Caps (2, 1) :=
     (Valid            => True,
      Owner_Domain     => Work_Slot,
      Owner_Epoch      => T.Domains (Work_Slot).Epoch,
      Sealed_Export_RO => False,
      Rights           => (RIGHT_READ | RIGHT_WRITE | RIGHT_GRANT => True, others => False));

   Ep_Local :=
     (Owner_Domain => Work_Slot,
      Owner_Epoch  => T.Domains (Work_Slot).Epoch,
      Kind         => Local_Only,
      Bridge_Peer  => No_Domain_Slot,
      Bridge_Peer_Epoch => 1);
   Check (not Can_Call_Endpoint (T, Web_Slot, Ep_Local), "Cross-domain Local_Only refused");

   --  Endpoint_Connects catches mismatched Receiver_Domain (fixes audit hole 1!).
   Ep_Broker :=
     (Owner_Domain => System_Domain_Slot,
      Owner_Epoch  => T.Domains (System_Domain_Slot).Epoch,
      Kind         => Broker_Endpoint,
      Bridge_Peer  => No_Domain_Slot,
      Bridge_Peer_Epoch => 1);
   Transfer_Memory_Into_Table
     (T, Proc_Dom, Caps, Sender => 2, Receiver => 3, Ep => Ep_Broker,
      Direction => Request_Flow, Mode => Copy_Cap, Src_Slot => 1, Dst_Slot => 1,
      Requested => READ_ONLY, Result => T_Res);
   Check (T_Res = Call_Refused and then not Caps.Mem_Caps (3, 1).Valid,
          "Mismatched Receiver_Domain /= Ep.Owner_Domain refused");

   --  Work lends its mutable CAP_MEMORY ring to System Broker -> succeeds, RIGHT_GRANT stripped!
   Transfer_Memory_Into_Table
     (T, Proc_Dom, Caps, Sender => 2, Receiver => 1, Ep => Ep_Broker,
      Direction => Request_Flow, Mode => Copy_Cap, Src_Slot => 1, Dst_Slot => 1,
      Requested => (RIGHT_READ | RIGHT_WRITE | RIGHT_GRANT => True, others => False),
      Result => T_Res);
   Check (T_Res = Transferred, "Work -> Broker ring lend succeeds");
   Check (Caps.Mem_Caps (1, 1).Valid and then not Caps.Mem_Caps (1, 1).Rights (RIGHT_GRANT),
          "Broker received ring with RIGHT_GRANT stripped");
   Check (Caps.Mem_Caps (1, 1).Rights (RIGHT_READ)
          and then Caps.Mem_Caps (1, 1).Rights (RIGHT_WRITE),
          "Broker retains RW on ring");

   --  Buggy Broker attempts to smuggle Work's ring into Web via Copy AND Move -> REFUSED!
   Ep_Bridge :=
     (Owner_Domain => Web_Slot,
      Owner_Epoch  => T.Domains (Web_Slot).Epoch,
      Kind         => Bridge_Endpoint,
      Bridge_Peer  => System_Domain_Slot,
      Bridge_Peer_Epoch => T.Domains (System_Domain_Slot).Epoch);
   Transfer_Memory_Into_Table
     (T, Proc_Dom, Caps, Sender => 1, Receiver => 3, Ep => Ep_Bridge,
      Direction => Request_Flow, Mode => Copy_Cap, Src_Slot => 1, Dst_Slot => 1,
      Requested => READ_ONLY, Result => T_Res);
   Check (T_Res /= Transferred and then not Caps.Mem_Caps (3, 1).Valid,
          "Broker 3rd-domain Copy smuggling blocked");
   Transfer_Memory_Into_Table
     (T, Proc_Dom, Caps, Sender => 1, Receiver => 3, Ep => Ep_Bridge,
      Direction => Request_Flow, Mode => Move_Cap, Src_Slot => 1, Dst_Slot => 1,
      Requested => READ_ONLY, Result => T_Res);
   Check (T_Res = Third_Domain_Smuggle and then not Caps.Mem_Caps (3, 1).Valid,
          "Broker 3rd-domain Move smuggling blocked");

   --  CAP_ENDPOINT membrane: Local_Only endpoint cannot leak to another domain.
   Caps.Ep_Caps (2, 1) :=
     (Valid  => True,
      Target => Ep_Local,
      Rights => (RIGHT_READ | RIGHT_WRITE | RIGHT_GRANT => True, others => False));
   Transfer_Endpoint_Into_Table
     (T, Proc_Dom, Caps, Sender => 2, Receiver => 1, Ep => Ep_Broker,
      Direction => Request_Flow, Mode => Copy_Cap, Src_Slot => 1, Dst_Slot => 1,
      Requested => READ_WRITE, Result => T_Res);
   Check (T_Res = Endpoint_Membrane_Refused and then not Caps.Ep_Caps (1, 1).Valid,
          "Local_Only CAP_ENDPOINT cross-domain leak blocked");

   --  Broker_Endpoint CAN be transferred across domains (e.g., System -> Web via bridge).
   Caps.Ep_Caps (1, 2) :=
     (Valid  => True,
      Target => Ep_Broker,
      Rights => (RIGHT_READ | RIGHT_WRITE | RIGHT_GRANT => True, others => False));
   Transfer_Endpoint_Into_Table
     (T, Proc_Dom, Caps, Sender => 1, Receiver => 3, Ep => Ep_Bridge,
      Direction => Request_Flow, Mode => Copy_Cap, Src_Slot => 2, Dst_Slot => 2,
      Requested => READ_WRITE, Result => T_Res);
   Check (T_Res = Transferred and then Caps.Ep_Caps (3, 2).Valid,
          "Broker_Endpoint introduction to Web succeeds");

   --  Sealed_Export_RO publication fans out RO from System to Web, never RW.
   Caps.Mem_Caps (1, 2) :=
     (Valid            => True,
      Owner_Domain     => System_Domain_Slot,
      Owner_Epoch      => T.Domains (System_Domain_Slot).Epoch,
      Sealed_Export_RO => True,
      Rights           => (RIGHT_READ | RIGHT_GRANT => True, others => False));
   Transfer_Memory_Into_Table
     (T, Proc_Dom, Caps, Sender => 1, Receiver => 3, Ep => Ep_Bridge,
      Direction => Request_Flow, Mode => Copy_Cap, Src_Slot => 2, Dst_Slot => 2,
      Requested => READ_ONLY, Result => T_Res);
   Check (T_Res = Transferred and then Caps.Mem_Caps (3, 2).Rights (RIGHT_READ)
          and then not Caps.Mem_Caps (3, 2).Rights (RIGHT_WRITE),
          "Export_RO RO fan-out succeeds");

   --  4. Private Switch_Controller typestate & Shielded SMT rules (TD-6).
   Check (Can_Coschedule_Siblings (T, Work_Slot, Pers_Slot), "Normal/Normal SMT allowed");
   Check (not Can_Coschedule_Siblings (T, Work_Slot, Web_Slot), "Normal/Shielded SMT blocked");
   Check (Can_Coschedule_Siblings (T, Web_Slot, Web_Slot), "Same-domain Shielded SMT allowed");
   Check (not Should_Scrub_Switch (T, Work_Slot, Pers_Slot), "Normal->Normal zero flush");
   Check (Should_Scrub_Switch (T, Work_Slot, Web_Slot), "Normal->Shielded requires scrub");
   Check (Should_Flush_L1D (T, Web_Slot, Work_Slot), "Shielded->Normal requires L1D flush");

   Begin_Switch (T, Sw, Work_Slot);
   Commit_Switch (T, Sw, Sibling_Domain => Pers_Slot);
   Begin_Switch (T, Sw, Pers_Slot);
   Commit_Switch (T, Sw, Sibling_Domain => Work_Slot);
   Begin_Switch (T, Sw, Web_Slot);
   Check (not Scrub_Satisfied (Sw), "Entering Shielded requires scrub");
   Record_Scrub_Done (Sw, Did_L1D_Flush => False);
   Commit_Switch (T, Sw, Sibling_Domain => No_Domain_Slot);
   Begin_Switch (T, Sw, Work_Slot);
   Check (not L1D_Flush_Satisfied (Sw), "Leaving Shielded requires L1D flush");
   Record_Scrub_Done (Sw, Did_L1D_Flush => True);
   Commit_Switch (T, Sw, Sibling_Domain => Pers_Slot);

   --  5. Freeze cascade, Unfreeze guard, O(1) Revoke cascade, and Dead-slot recycling (TD-2, TD-5, TD-8).
   Freeze_Subtree (T, Web_Slot, Affected);
   Check (Affected (Web_Slot) and then Affected (Tab_Slot) and then not Affected (Work_Slot),
          "Freeze_Subtree hits Web + Tab only");
   Unfreeze_Domain (T, Tab_Slot, Unf_Res);
   Check (Unf_Res = Parent_Not_Active, "Cannot unfreeze child under Frozen parent");
   Unfreeze_Domain (T, Web_Slot, Unf_Res);
   Check (Unf_Res = Unfrozen, "Unfreeze parent succeeds");
   Unfreeze_Domain (T, Tab_Slot, Unf_Res);
   Check (Unf_Res = Unfrozen, "Unfreeze child succeeds once parent Active");

   declare
      Old_Web_Epoch : constant Domain_Epoch := T.Domains (Web_Slot).Epoch;
      Old_Tab_Epoch : constant Domain_Epoch := T.Domains (Tab_Slot).Epoch;
      Ep_Web        : constant Endpoint_Descriptor :=
        (Owner_Domain => Web_Slot, Owner_Epoch => Old_Web_Epoch,
         Kind => Local_Only, Bridge_Peer => No_Domain_Slot,
         Bridge_Peer_Epoch => 1);
      Br_To_Web     : constant Endpoint_Descriptor :=
        (Owner_Domain => Work_Slot, Owner_Epoch => T.Domains (Work_Slot).Epoch,
         Kind => Bridge_Endpoint, Bridge_Peer => Web_Slot,
         Bridge_Peer_Epoch => Old_Web_Epoch);
      Cap_Tab       : constant Memory_Cap :=
        (Valid => True, Owner_Domain => Tab_Slot, Owner_Epoch => Old_Tab_Epoch,
         Sealed_Export_RO => False, Rights => READ_WRITE);
   begin
      Check (Can_Call_Endpoint (T, Web_Slot, Br_To_Web),
             "Live Web slot can call bridge targeting its epoch");
      Begin_Revoke_Subtree (T, Web_Slot, Affected);
      Check (T.Domains (Web_Slot).State = Revoking
             and then T.Domains (Tab_Slot).State = Revoking,
             "Revoke cascades to Web + Tab");
      Check (not Endpoint_Live (T, Ep_Web), "O(1) epoch invalidates Web endpoint");
      Check (not Memory_Cap_Live (T, Cap_Tab), "O(1) epoch invalidates Tab CAP_MEMORY");
      Finish_Revoke (T, Tab_Slot);
      Finish_Revoke (T, Web_Slot);

      --  TD-8: Reclaiming parent BEFORE child must be refused (no dangling Parent pointer).
      Reclaim_Dead_Slot (T, Web_Slot, Rec_Res);
      Check (Rec_Res = Has_Children, "Cannot reclaim Dead parent while child exists");

      --  Bottom-up reclamation: child first, then parent, then create fresh domain with strictly new Id.
      Reclaim_Dead_Slot (T, Tab_Slot, Rec_Res);
      Check (Rec_Res = Reclaimed, "Reclaim Dead child succeeds");
      Reclaim_Dead_Slot (T, Web_Slot, Rec_Res);
      Check (Rec_Res = Reclaimed, "Reclaim Dead parent succeeds once childless");

      Create_Domain (T, Web_Slot, No_Domain_Slot, Shielded => True, Result => Res, Id => Id_Web_2);
      Check (Res = Created and then Id_Web_2 /= Id_Web
             and then Slot_Of (Id_Web_2) = Slot_Of (Id_Web)
             and then Generation_Of (Id_Web_2) = Generation_Of (Id_Web) + 1
             and then T.Domains (Web_Slot).Epoch > Old_Web_Epoch,
             "Recycled slot issues strictly new Domain_Identity and strictly newer Epoch");
      Check (not Endpoint_Live (T, Ep_Web),
             "Stale Web endpoint NEVER revives after slot recycling");
      Check (not Can_Call_Endpoint (T, Web_Slot, Br_To_Web),
             "Stale bridge targeting prior Web epoch NEVER revives after slot recycling");
   end;

   --  6. TD-9: Monotonic / write-once endpoint domain policy transitions.
   declare
      Ep_Sys : Endpoint_Descriptor :=
        (Owner_Domain => System_Domain_Slot, Owner_Epoch => 1,
         Kind => Local_Only, Bridge_Peer => No_Domain_Slot,
         Bridge_Peer_Epoch => 1);
      Ep_Non : Endpoint_Descriptor :=
        (Owner_Domain => Work_Slot, Owner_Epoch => 1,
         Kind => Local_Only, Bridge_Peer => No_Domain_Slot,
         Bridge_Peer_Epoch => 1);
      Applied : Boolean;
   begin
      Apply_Endpoint_Policy (Ep_Sys, Bridge_Endpoint, Work_Slot, Applied);
      Check (not Applied and then Ep_Sys.Kind = Local_Only,
             "TD-9: System_Domain endpoint refuses Bridge_Endpoint");

      Apply_Endpoint_Policy (Ep_Sys, Broker_Endpoint, No_Domain_Slot, Applied);
      Check (Applied and then Ep_Sys.Kind = Broker_Endpoint,
             "TD-9: System_Domain Local_Only -> Broker_Endpoint succeeds");

      Apply_Endpoint_Policy (Ep_Sys, Broker_Endpoint, No_Domain_Slot, Applied);
      Check (Applied and then Ep_Sys.Kind = Broker_Endpoint,
             "TD-9: Broker_Endpoint -> Broker_Endpoint is idempotent");

      Apply_Endpoint_Policy (Ep_Sys, Bridge_Endpoint, Work_Slot, Applied);
      Check (not Applied and then Ep_Sys.Kind = Broker_Endpoint,
             "TD-9: Broker_Endpoint refuses Bridge_Endpoint downgrade");

      Apply_Endpoint_Policy (Ep_Sys, Local_Only, No_Domain_Slot, Applied);
      Check (not Applied and then Ep_Sys.Kind = Broker_Endpoint,
             "TD-9: Broker_Endpoint refuses Local_Only downgrade");

      Apply_Endpoint_Policy (Ep_Non, Bridge_Endpoint, System_Domain_Slot, Applied);
      Check (Applied and then Ep_Non.Kind = Bridge_Endpoint
             and then Ep_Non.Bridge_Peer = System_Domain_Slot,
             "TD-9: non-System Local_Only -> Bridge_Endpoint(System) succeeds");

      Apply_Endpoint_Policy (Ep_Non, Bridge_Endpoint, System_Domain_Slot, Applied);
      Check (Applied and then Ep_Non.Bridge_Peer = System_Domain_Slot,
             "TD-9: Bridge_Endpoint with identical peer is idempotent");

      Apply_Endpoint_Policy (Ep_Non, Bridge_Endpoint, Pers_Slot, Applied);
      Check (not Applied and then Ep_Non.Bridge_Peer = System_Domain_Slot,
             "TD-9: Bridge_Endpoint refuses clobbering Bridge_Peer");

      Apply_Endpoint_Policy (Ep_Non, Broker_Endpoint, No_Domain_Slot, Applied);
      Check (not Applied and then Ep_Non.Kind = Bridge_Endpoint
             and then Ep_Non.Bridge_Peer = System_Domain_Slot,
             "TD-9: Bridge_Endpoint refuses morphing into Broker_Endpoint");
   end;

   Put_Line ("trust-domains:" & Checks'Image & " checks," & Failed'Image & " failed");
   if Failed /= 0 then
      raise Program_Error with "trust-domains test failed";
   end if;
end Main;
