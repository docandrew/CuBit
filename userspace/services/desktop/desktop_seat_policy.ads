------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK Desktop Seat, Lock/Greeter, Multi-User Visibility, and
--  Per-Principal Clipboard Isolation Policy (Slice B).
--
--  @description
--  Proved at gnatprove level 2 with 0 pragma Assume (tests/domain-policy):
--    * When Mode = Locked_Greeter, no surface is visible and no clipboard
--      transfer is permitted;
--    * When inside an active Guest Zone, Owner/System surfaces are hidden
--      and Owner clipboard contents can never cross into Guest;
--    * Two distinct Principal roots (Alice /= Bob) never see each other's
--      surfaces and never share clipboard slots, while cross-Zone paste
--      within the active principal's own subtree remains permitted (subject
--      to Clipboard_Domain_Policy).
------------------------------------------------------------------------------
pragma Ada_2022;
with Domain_Identities;

package Desktop_Seat_Policy with
   SPARK_Mode => On,
   Pure
is
   package DI renames Domain_Identities;
   use type DI.Domain_Identity;

   type Seat_Mode is (Locked_Greeter, Active_Session);

   type Seat_State is record
      Mode        : Seat_Mode := Active_Session;
      Active_Root : DI.Domain_Identity := DI.System_Domain;
      Guest_Root  : DI.Domain_Identity := DI.No_Domain;
   end record;

   function Valid_Seat (S : Seat_State) return Boolean is
     ((if S.Mode = Locked_Greeter then S.Active_Root = DI.No_Domain
       else S.Active_Root /= DI.No_Domain)
      and then S.Guest_Root /= DI.System_Domain);

   function Initial_Owner_Seat return Seat_State is
     ((Mode        => Active_Session,
       Active_Root => DI.System_Domain,
       Guest_Root  => DI.No_Domain))
   with
      Post => Valid_Seat (Initial_Owner_Seat'Result);

   function Is_Locked (S : Seat_State) return Boolean is
     (S.Mode = Locked_Greeter);

   function Is_Guest_Active (S : Seat_State) return Boolean is
     (S.Mode = Active_Session
      and then S.Guest_Root /= DI.No_Domain
      and then S.Active_Root = S.Guest_Root);

   --  Whether a window owned by Surface_Domain (whose principal root is
   --  Surface_Root) may be rendered, focused, hit-tested, listed in Deskbar,
   --  or included in default screen capture on seat S.
   function Surface_Visible
     (S              : Seat_State;
      Surface_Domain : DI.Domain_Identity;
      Surface_Root   : DI.Domain_Identity) return Boolean
   is
     (if S.Mode = Locked_Greeter then
         False
      elsif Is_Guest_Active (S) then
         Surface_Domain /= DI.No_Domain
         and then Surface_Domain /= DI.System_Domain
         and then Surface_Root = S.Guest_Root
      elsif S.Active_Root = DI.System_Domain then
         (S.Guest_Root = DI.No_Domain or else Surface_Root /= S.Guest_Root)
      else
         Surface_Domain = DI.System_Domain
         or else Surface_Root = S.Active_Root)
   with
      Pre => Valid_Seat (S);

   --  Whether a clipboard copy/paste between Src_Root and Dst_Root is allowed
   --  on seat S (layered above Clipboard_Domain_Policy's gesture/rank checks).
   function Clipboard_Permitted
     (S        : Seat_State;
      Src_Root : DI.Domain_Identity;
      Dst_Root : DI.Domain_Identity) return Boolean
   is
     (if S.Mode = Locked_Greeter then
         False
      elsif Is_Guest_Active (S) then
         Src_Root = S.Guest_Root and then Dst_Root = S.Guest_Root
      elsif S.Active_Root = DI.System_Domain then
         (S.Guest_Root = DI.No_Domain
          or else (Src_Root /= S.Guest_Root and then Dst_Root /= S.Guest_Root))
      else
         Src_Root = S.Active_Root and then Dst_Root = S.Active_Root)
   with
      Pre => Valid_Seat (S);

   procedure Lock (S : in out Seat_State)
   with
      Global => null,
      Pre    => Valid_Seat (S),
      Post   => Valid_Seat (S)
                and then S.Mode = Locked_Greeter
                and then S.Active_Root = DI.No_Domain
                and then S.Guest_Root = S'Old.Guest_Root;

   procedure Unlock_Owner (S : in out Seat_State)
   with
      Global => null,
      Pre    => Valid_Seat (S),
      Post   => Valid_Seat (S)
                and then S.Mode = Active_Session
                and then S.Active_Root = DI.System_Domain;

   procedure Unlock_Principal
     (S       : in out Seat_State;
      Root_Id : DI.Domain_Identity)
   with
      Global => null,
      Pre    => Valid_Seat (S) and then Root_Id /= DI.No_Domain,
      Post   => Valid_Seat (S)
                and then S.Mode = Active_Session
                and then S.Active_Root = Root_Id;

   procedure Enter_Guest
     (S        : in out Seat_State;
      Guest_Id : DI.Domain_Identity)
   with
      Global => null,
      Pre    => Valid_Seat (S)
                and then Guest_Id /= DI.No_Domain
                and then Guest_Id /= DI.System_Domain,
      Post   => Valid_Seat (S)
                and then Is_Guest_Active (S)
                and then S.Guest_Root = Guest_Id;

   procedure Exit_Guest
     (S             : in out Seat_State;
      Revoke_Target : out DI.Domain_Identity)
   with
      Global => null,
      Pre    => Valid_Seat (S),
      Post   => Valid_Seat (S)
                and then S.Guest_Root = DI.No_Domain
                and then Revoke_Target = S'Old.Guest_Root
                and then S.Mode = Active_Session
                and then S.Active_Root = DI.System_Domain;

   procedure Lemma_Seat_Isolation
     (S          : Seat_State;
      Alice_Root : DI.Domain_Identity;
      Bob_Root   : DI.Domain_Identity;
      Zone_Dom   : DI.Domain_Identity)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Seat (S)
                and then Alice_Root /= DI.No_Domain
                and then Alice_Root /= DI.System_Domain
                and then Bob_Root /= DI.No_Domain
                and then Bob_Root /= DI.System_Domain
                and then Alice_Root /= Bob_Root
                and then Zone_Dom /= DI.No_Domain
                and then Zone_Dom /= DI.System_Domain,
      Post   => (if S.Mode = Locked_Greeter then
                    not Surface_Visible (S, Zone_Dom, Alice_Root)
                    and then not Clipboard_Permitted (S, Alice_Root, Alice_Root))
                and then (if S.Mode = Active_Session and then S.Active_Root = Alice_Root then
                             Surface_Visible (S, Zone_Dom, Alice_Root)
                             and then not Surface_Visible (S, Zone_Dom, Bob_Root)
                             and then Clipboard_Permitted (S, Alice_Root, Alice_Root)
                             and then not Clipboard_Permitted (S, Alice_Root, Bob_Root)
                             and then not Clipboard_Permitted (S, Bob_Root, Alice_Root));

end Desktop_Seat_Policy;
