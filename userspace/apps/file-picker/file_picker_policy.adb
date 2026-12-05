------------------------------------------------------------------------------
--  CuBit Broker File Picker
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK policy implementation for the System-domain Broker File Picker.
------------------------------------------------------------------------------
pragma Ada_2022;

package body File_Picker_Policy with
   SPARK_Mode => On
is
   function Evaluate_Pick (Req : Pick_Request) return Pick_Outcome is
   begin
      if not Req.User_Confirmed then
         return Refuse_Unconfirmed;
      end if;

      if Req.Source_Domain = No_Domain or else Req.Dest_Domain = No_Domain then
         return Refuse_Invalid_Domain;
      end if;

      if Req.Source_Frozen or else Req.Dest_Frozen then
         return Refuse_Frozen;
      end if;

      if not Req.Source_Allows_Read then
         return Refuse_No_Source_Read;
      end if;

      if Req.Source_Domain = Req.Dest_Domain then
         if Req.Request_Write and then Req.Source_Allows_Write then
            return Allow_Same_Domain_RW;
         else
            return Allow_Same_Domain_RO;
         end if;
      end if;

      --  Cross-domain handoff: never writable, always RO single-file snapshot,
      --  and High -> Low classified transfer requires explicit Guard_Approved.
      if Req.Source_Rank > Unranked_Peer
        and then Req.Dest_Rank < Req.Source_Rank
        and then not Req.Guard_Approved
      then
         return Refuse_Classification_Guard;
      end if;

      return Allow_Cross_Domain_RO_Snapshot;
   end Evaluate_Pick;

   procedure Lemma_Cross_Domain_Never_Writable (Req : Pick_Request) is null;
   procedure Lemma_High_Rank_File_Needs_Guard (Req : Pick_Request) is null;

end File_Picker_Policy;
