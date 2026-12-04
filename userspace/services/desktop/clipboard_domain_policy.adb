-------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain clipboard policy implementation (CTX-001).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Clipboard_Domain_Policy with
   SPARK_Mode => On
is
   procedure Issue_Transfer_Token
     (Tok            : out Transfer_Token;
      Source         : Domain_Identity;
      Dest           : Domain_Identity;
      Surface        : Live_Surface;
      Guard_Approved : Boolean;
      Now            : Millisecond)
   is
   begin
      Tok :=
        (Live           => True,
         Source_Domain  => Source,
         Dest_Domain    => Dest,
         Dest_Surface   => Surface,
         Guard_Approved => Guard_Approved,
         Issued         => Now);
   end Issue_Transfer_Token;

   procedure Revoke_Transfer_Token (Tok : out Transfer_Token) is
   begin
      Tok := No_Transfer_Token;
   end Revoke_Transfer_Token;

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
   is
      Granted     : Boolean;
      High_To_Low : Boolean;
   begin
      if not Item.Occupied
        or else Item.Owner_Domain = No_Domain
        or else Dest_Domain = No_Domain
      then
         Outcome := Refuse_Empty;
         return;
      end if;

      if Source_Frozen or else Dest_Frozen then
         Outcome := Refuse_Frozen;
         return;
      end if;

      if Item.Owner_Domain = Dest_Domain then
         Redeem (Gestures, Paste_Gesture, Dest_Surface, Now, Granted);
         Outcome := (if Granted then Allow_Same_Domain else Refuse_No_Gesture);
         return;
      end if;

      --  Cross-domain paste path.
      if Item.Secret then
         Outcome := Refuse_Secret_Cross_Domain;
         return;
      end if;

      High_To_Low :=
        Item.Owner_Rank > Unranked_Peer and then Dest_Rank < Item.Owner_Rank;

      if Token_Fresh
        (Transfer, Item.Owner_Domain, Dest_Domain, Dest_Surface, Now)
      then
         if High_To_Low and then not Transfer.Guard_Approved then
            Outcome := Refuse_Classification_Guard;
            return;
         end if;
         Transfer.Live := False;
         Outcome := Allow_Cross_Domain;
         return;
      end if;

      if High_To_Low then
         Outcome := Refuse_Classification_Guard;
         return;
      end if;

      if Strict_Prompt then
         Outcome := Cross_Domain_Needs_Gesture;
         return;
      end if;

      --  Default everyday mode: compositor-verified hardware Ctrl+V /
      --  Shift+Insert / Super+V on Dest_Surface allows peer cross-domain paste
      --  without a modal nag prompt; unsolicited background reads still fail.
      Redeem (Gestures, Paste_Gesture, Dest_Surface, Now, Granted);
      Outcome := (if Granted then Allow_Cross_Domain else Refuse_No_Gesture);
   end Evaluate_Paste;

   procedure Lemma_Frozen_Source_Blocks_Paste
     (Item         : Entry_Meta;
      Dest_Domain  : Domain_Identity;
      Dest_Rank    : Classification_Rank;
      Dest_Surface : Surface_Name;
      Gestures     : in out Clipboard_Gestures.State;
      Transfer     : in out Transfer_Token;
      Now          : Millisecond;
      Outcome      : out Paste_Outcome)
   is
   begin
      Evaluate_Paste
        (Item          => Item,
         Dest_Domain   => Dest_Domain,
         Dest_Rank     => Dest_Rank,
         Dest_Surface  => Dest_Surface,
         Source_Frozen => True,
         Dest_Frozen   => False,
         Gestures      => Gestures,
         Transfer      => Transfer,
         Now           => Now,
         Outcome       => Outcome);
   end Lemma_Frozen_Source_Blocks_Paste;

   procedure Lemma_Secret_Never_Crosses_Domains
     (Item         : Entry_Meta;
      Dest_Domain  : Domain_Identity;
      Dest_Rank    : Classification_Rank;
      Dest_Surface : Surface_Name;
      Gestures     : in out Clipboard_Gestures.State;
      Transfer     : in out Transfer_Token;
      Now          : Millisecond;
      Outcome      : out Paste_Outcome)
   is
   begin
      Evaluate_Paste
        (Item          => Item,
         Dest_Domain   => Dest_Domain,
         Dest_Rank     => Dest_Rank,
         Dest_Surface  => Dest_Surface,
         Source_Frozen => False,
         Dest_Frozen   => False,
         Gestures      => Gestures,
         Transfer      => Transfer,
         Now           => Now,
         Outcome       => Outcome);
   end Lemma_Secret_Never_Crosses_Domains;

   procedure Lemma_High_Rank_Blocked_Without_Guard
     (Item         : Entry_Meta;
      Dest_Domain  : Domain_Identity;
      Dest_Rank    : Classification_Rank;
      Dest_Surface : Surface_Name;
      Gestures     : in out Clipboard_Gestures.State;
      Transfer     : in out Transfer_Token;
      Now          : Millisecond;
      Outcome      : out Paste_Outcome)
   is
   begin
      Evaluate_Paste
        (Item          => Item,
         Dest_Domain   => Dest_Domain,
         Dest_Rank     => Dest_Rank,
         Dest_Surface  => Dest_Surface,
         Source_Frozen => False,
         Dest_Frozen   => False,
         Gestures      => Gestures,
         Transfer      => Transfer,
         Now           => Now,
         Outcome       => Outcome);
   end Lemma_High_Rank_Blocked_Without_Guard;

end Clipboard_Domain_Policy;
