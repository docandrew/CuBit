-------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain clipboard policy (CTX-001, CP-1): per-domain isolated
--  clipboards for normal Ctrl+C/Ctrl+V plus explicit compositor trusted-path
--  cross-domain transfer tokens and optional Classification_Rank guard.
--
--  @description
--  Pure SPARK, proved at gnatprove level 2 with 0 pragma Assume
--  (tests/domain-policy). Extends Clipboard_Gestures so:
--  * Normal paste (Ctrl+V) inside the same domain requires a fresh single-use
--    Paste_Gesture ticket (background apps can never snoop the clipboard);
--  * Normal hardware-initiated Ctrl+V across unranked/peer domains succeeds
--    without a modal prompt when Strict_Prompt = False (the compositor owns
--    the hardware keyboard directly), consuming the single-use Paste_Gesture
--    ticket; when Strict_Prompt = True it returns Cross_Domain_Needs_Gesture
--    until a single-use Transfer_Token is issued;
--  * Secret clipboard entries NEVER cross domains (not even with a live
--    Paste_Gesture or fresh Transfer_Token);
--  * Frozen source OR destination domains ALWAYS refuse paste;
--  * High -> Low classified flows (Owner_Rank > 0 and Dest_Rank < Owner_Rank)
--    NEVER succeed on a bare Ctrl+V — they require a fresh Transfer_Token
--    with Guard_Approved = True.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with Domain_Identities; use Domain_Identities;
with Clipboard_Gestures; use Clipboard_Gestures;

package Clipboard_Domain_Policy with
   SPARK_Mode => On,
   Pure
is
   subtype Classification_Rank is Natural range 0 .. 4;
   Unranked_Peer : constant Classification_Rank := 0;

   type Entry_Meta is record
      Occupied     : Boolean := False;
      Owner_Domain : Domain_Identity := No_Domain;
      Owner_Rank   : Classification_Rank := Unranked_Peer;
      Secret       : Boolean := False;
   end record;

   type Transfer_Token is record
      Live           : Boolean := False;
      Source_Domain  : Domain_Identity := No_Domain;
      Dest_Domain    : Domain_Identity := No_Domain;
      Dest_Surface   : Surface_Name := No_Surface;
      Guard_Approved : Boolean := False;
      Issued         : Millisecond := 0;
   end record;

   No_Transfer_Token : constant Transfer_Token := (others => <>);

   function Token_Fresh
     (Tok         : Transfer_Token;
      Source      : Domain_Identity;
      Dest        : Domain_Identity;
      Surface     : Surface_Name;
      Now         : Millisecond) return Boolean is
     (Tok.Live
      and then Source /= No_Domain
      and then Dest /= No_Domain
      and then Source /= Dest
      and then Surface /= No_Surface
      and then Tok.Source_Domain = Source
      and then Tok.Dest_Domain = Dest
      and then Tok.Dest_Surface = Surface
      and then Now >= Tok.Issued
      and then Now - Tok.Issued <= Window_Ms);

   procedure Issue_Transfer_Token
     (Tok            : out Transfer_Token;
      Source         : Domain_Identity;
      Dest           : Domain_Identity;
      Surface        : Live_Surface;
      Guard_Approved : Boolean;
      Now            : Millisecond)
   with
      Global => null,
      Pre    => Source /= No_Domain
                and then Dest /= No_Domain
                and then Source /= Dest,
      Post   => Token_Fresh (Tok, Source, Dest, Surface, Now)
                and then Tok.Guard_Approved = Guard_Approved;

   procedure Revoke_Transfer_Token (Tok : out Transfer_Token)
   with
      Global => null,
      Post   => not Tok.Live;

   type Paste_Outcome is
     (Allow_Same_Domain,
      Allow_Cross_Domain,
      Refuse_Empty,
      Refuse_Frozen,
      Refuse_No_Gesture,
      Cross_Domain_Needs_Gesture,
      Refuse_Secret_Cross_Domain,
      Refuse_Classification_Guard);

   procedure Evaluate_Paste
     (Item          : Entry_Meta;
      Dest_Domain   : Domain_Identity;
      Dest_Rank     : Classification_Rank;
      Dest_Surface  : Surface_Name;
      Source_Frozen : Boolean;
      Dest_Frozen   : Boolean;
      Gestures      : in out Clipboard_Gestures.State;
      Transfer      : in out Transfer_Token;
      Now           : Millisecond;
      Outcome       : out Paste_Outcome;
      Strict_Prompt : Boolean := False)
   with
      Global => null,
      Post   =>
        (if Outcome = Allow_Same_Domain then
            Item.Occupied
            and then not Source_Frozen
            and then not Dest_Frozen
            and then Item.Owner_Domain /= No_Domain
            and then Item.Owner_Domain = Dest_Domain
            and then Fresh (Gestures'Old (Paste_Gesture), Dest_Surface, Now)
            and then not Gestures (Paste_Gesture).Live
            and then Transfer = Transfer'Old)
        and then
        (if Outcome = Allow_Cross_Domain then
            Item.Occupied
            and then not Source_Frozen
            and then not Dest_Frozen
            and then not Item.Secret
            and then Item.Owner_Domain /= No_Domain
            and then Dest_Domain /= No_Domain
            and then Item.Owner_Domain /= Dest_Domain
            and then
            ((Token_Fresh
                (Transfer'Old, Item.Owner_Domain, Dest_Domain, Dest_Surface, Now)
              and then (if Item.Owner_Rank > Unranked_Peer
                           and then Dest_Rank < Item.Owner_Rank
                        then Transfer'Old.Guard_Approved)
              and then not Transfer.Live
              and then Gestures = Gestures'Old)
             or else
             (not Strict_Prompt
              and then not (Item.Owner_Rank > Unranked_Peer
                            and then Dest_Rank < Item.Owner_Rank)
              and then Fresh (Gestures'Old (Paste_Gesture), Dest_Surface, Now)
              and then not Gestures (Paste_Gesture).Live
              and then Transfer = Transfer'Old)))
        and then
        (if Item.Occupied
            and then Item.Owner_Domain /= No_Domain
            and then Dest_Domain /= No_Domain
            and then (Source_Frozen or else Dest_Frozen)
         then Outcome = Refuse_Frozen)
        and then
        (if Item.Occupied and then not Source_Frozen and then not Dest_Frozen
            and then Item.Owner_Domain /= No_Domain
            and then Dest_Domain /= No_Domain
            and then Item.Owner_Domain /= Dest_Domain
            and then Item.Secret
         then Outcome = Refuse_Secret_Cross_Domain)
        and then
        (if Outcome not in Allow_Same_Domain | Allow_Cross_Domain then
            Gestures = Gestures'Old and then Transfer = Transfer'Old);

   --  CP-1: Pasting from a Frozen source domain into an Active destination
   --  domain is always refused (even with a fresh transfer token).
   procedure Lemma_Frozen_Source_Blocks_Paste
     (Item         : Entry_Meta;
      Dest_Domain  : Domain_Identity;
      Dest_Rank    : Classification_Rank;
      Dest_Surface : Surface_Name;
      Gestures     : in out Clipboard_Gestures.State;
      Transfer     : in out Transfer_Token;
      Now          : Millisecond;
      Outcome      : out Paste_Outcome)
   with
      Ghost,
      Global => null,
      Pre    => Item.Occupied
                and then Item.Owner_Domain /= No_Domain
                and then Dest_Domain /= No_Domain,
      Post   => Outcome = Refuse_Frozen;

   --  CP-1: Secret entries never cross domains, even with a fresh token.
   procedure Lemma_Secret_Never_Crosses_Domains
     (Item         : Entry_Meta;
      Dest_Domain  : Domain_Identity;
      Dest_Rank    : Classification_Rank;
      Dest_Surface : Surface_Name;
      Gestures     : in out Clipboard_Gestures.State;
      Transfer     : in out Transfer_Token;
      Now          : Millisecond;
      Outcome      : out Paste_Outcome)
   with
      Ghost,
      Global => null,
      Pre    => Item.Occupied
                and then Item.Secret
                and then Item.Owner_Domain /= No_Domain
                and then Dest_Domain /= No_Domain
                and then Item.Owner_Domain /= Dest_Domain,
      Post   => Outcome = Refuse_Secret_Cross_Domain;

   --  CP-1: High -> Low classified clipboard paste is blocked without a Guard.
   procedure Lemma_High_Rank_Blocked_Without_Guard
     (Item         : Entry_Meta;
      Dest_Domain  : Domain_Identity;
      Dest_Rank    : Classification_Rank;
      Dest_Surface : Surface_Name;
      Gestures     : in out Clipboard_Gestures.State;
      Transfer     : in out Transfer_Token;
      Now          : Millisecond;
      Outcome      : out Paste_Outcome)
   with
      Ghost,
      Global => null,
      Pre    => Item.Occupied
                and then not Item.Secret
                and then Item.Owner_Domain /= No_Domain
                and then Dest_Domain /= No_Domain
                and then Item.Owner_Domain /= Dest_Domain
                and then Item.Owner_Rank > Unranked_Peer
                and then Dest_Rank < Item.Owner_Rank
                and then not Transfer.Guard_Approved,
      Post   => Outcome not in Allow_Same_Domain | Allow_Cross_Domain;

end Clipboard_Domain_Policy;
