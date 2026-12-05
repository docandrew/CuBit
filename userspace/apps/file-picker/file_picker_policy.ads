------------------------------------------------------------------------------
--  CuBit Broker File Picker
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK policy for the System-domain Broker File Picker (Powerbox,
--  CTX-001 Slice 4). Proved at gnatprove level 2 with 0 pragma Assume.
--
--  @description
--  Enforces capability-safe file handoff across Trust Domains:
--    1. No handoff without explicit User_Confirmed = True;
--    2. Frozen source OR frozen destination domain always refuses;
--    3. Cross-domain picks NEVER grant write access or directory browsing —
--       they ONLY produce an immutable single-file Read-Only CAP_MEMORY
--       snapshot (Cross_Domain_RO_Snapshot);
--    4. High -> Low classified domain picks (Source_Rank > 0 and
--       Dest_Rank < Source_Rank) refuse unless Guard_Approved = True.
------------------------------------------------------------------------------
pragma Ada_2022;
with Domain_Identities; use Domain_Identities;

package File_Picker_Policy with
   SPARK_Mode => On,
   Pure
is
   subtype Classification_Rank is Natural range 0 .. 4;
   Unranked_Peer : constant Classification_Rank := 0;

   type Pick_Request is record
      Source_Domain      : Domain_Identity := No_Domain;
      Source_Rank        : Classification_Rank := Unranked_Peer;
      Source_Frozen      : Boolean := False;
      Dest_Domain        : Domain_Identity := No_Domain;
      Dest_Rank          : Classification_Rank := Unranked_Peer;
      Dest_Frozen        : Boolean := False;
      User_Confirmed     : Boolean := False;
      Guard_Approved     : Boolean := False;
      Request_Write      : Boolean := False;
      Source_Allows_Read : Boolean := False;
      Source_Allows_Write : Boolean := False;
   end record;

   type Pick_Outcome is
     (Refuse_Unconfirmed,
      Refuse_Invalid_Domain,
      Refuse_Frozen,
      Refuse_No_Source_Read,
      Refuse_Classification_Guard,
      Allow_Same_Domain_RO,
      Allow_Same_Domain_RW,
      Allow_Cross_Domain_RO_Snapshot);

   function Evaluate_Pick (Req : Pick_Request) return Pick_Outcome
   with
      Global => null,
      Post   =>
        (if not Req.User_Confirmed then
            Evaluate_Pick'Result = Refuse_Unconfirmed)
        and then
        (if Evaluate_Pick'Result in Allow_Same_Domain_RO
                                  | Allow_Same_Domain_RW
                                  | Allow_Cross_Domain_RO_Snapshot
         then
            Req.User_Confirmed
            and then Req.Source_Domain /= No_Domain
            and then Req.Dest_Domain /= No_Domain
            and then not Req.Source_Frozen
            and then not Req.Dest_Frozen
            and then Req.Source_Allows_Read)
        and then
        (if Evaluate_Pick'Result = Allow_Same_Domain_RW then
            Req.Source_Domain = Req.Dest_Domain
            and then Req.Request_Write
            and then Req.Source_Allows_Write)
        and then
        (if Evaluate_Pick'Result = Allow_Cross_Domain_RO_Snapshot then
            Req.Source_Domain /= Req.Dest_Domain
            and then (if Req.Source_Rank > Unranked_Peer
                         and then Req.Dest_Rank < Req.Source_Rank
                      then Req.Guard_Approved))
        and then
        (if Req.Source_Domain /= Req.Dest_Domain then
            Evaluate_Pick'Result /= Allow_Same_Domain_RW
            and then Evaluate_Pick'Result /= Allow_Same_Domain_RO);

   --  Cross-domain picks can never produce a writable grant.
   procedure Lemma_Cross_Domain_Never_Writable (Req : Pick_Request)
   with
      Ghost,
      Global => null,
      Pre    => Req.Source_Domain /= Req.Dest_Domain,
      Post   => Evaluate_Pick (Req) /= Allow_Same_Domain_RW;

   --  High -> Low classified picks are blocked without explicit Guard_Approved.
   procedure Lemma_High_Rank_File_Needs_Guard (Req : Pick_Request)
   with
      Ghost,
      Global => null,
      Pre    => Req.Source_Domain /= No_Domain
                and then Req.Dest_Domain /= No_Domain
                and then Req.Source_Domain /= Req.Dest_Domain
                and then Req.Source_Rank > Unranked_Peer
                and then Req.Dest_Rank < Req.Source_Rank
                and then not Req.Guard_Approved,
      Post   => Evaluate_Pick (Req) not in
                  Allow_Same_Domain_RO
                | Allow_Same_Domain_RW
                | Allow_Cross_Domain_RO_Snapshot;

end File_Picker_Policy;
