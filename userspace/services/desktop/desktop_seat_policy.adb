------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK Desktop Seat policy body (Slice B).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Seat_Policy with
   SPARK_Mode => On
is
   procedure Lock (S : in out Seat_State) is
   begin
      S.Mode := Locked_Greeter;
      S.Active_Root := DI.No_Domain;
   end Lock;

   procedure Unlock_Owner (S : in out Seat_State) is
   begin
      S.Mode := Active_Session;
      S.Active_Root := DI.System_Domain;
   end Unlock_Owner;

   procedure Unlock_Principal
     (S       : in out Seat_State;
      Root_Id : DI.Domain_Identity)
   is
   begin
      S.Mode := Active_Session;
      S.Active_Root := Root_Id;
   end Unlock_Principal;

   procedure Enter_Guest
     (S        : in out Seat_State;
      Guest_Id : DI.Domain_Identity)
   is
   begin
      S.Mode := Active_Session;
      S.Guest_Root := Guest_Id;
      S.Active_Root := Guest_Id;
   end Enter_Guest;

   procedure Exit_Guest
     (S             : in out Seat_State;
      Revoke_Target : out DI.Domain_Identity)
   is
   begin
      Revoke_Target := S.Guest_Root;
      S.Guest_Root := DI.No_Domain;
      --  SEC-027.4: Leaving Guest MUST lock the seat to the Greeter rather than
      --  unauthentically dropping into the Owner's active session.
      S.Mode := Locked_Greeter;
      S.Active_Root := DI.No_Domain;
   end Exit_Guest;

   procedure Lemma_Seat_Isolation
     (S          : Seat_State;
      Alice_Root : DI.Domain_Identity;
      Bob_Root   : DI.Domain_Identity;
      Zone_Dom   : DI.Domain_Identity)
   is
      pragma Unreferenced (S, Alice_Root, Bob_Root, Zone_Dom);
   begin
      null;
   end Lemma_Seat_Isolation;

end Desktop_Seat_Policy;
