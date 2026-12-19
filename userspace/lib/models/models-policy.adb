-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved implementation of Models.Policy.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Models.Policy with
   SPARK_Mode => On
is
   function Attenuate_Envelope
     (Parent    : Caller_Envelope;
      Requested : Caller_Envelope;
      Child_Id  : Domain_Id) return Caller_Envelope
   is
      Child_Shielded : constant Boolean :=
        Parent.Shielded or else Requested.Shielded;
      Child_Net : constant Boolean :=
        Parent.Network_Allowed and then Requested.Network_Allowed
        and then not Child_Shielded;
      Child_LAN : constant Boolean :=
        Parent.LAN_Allowed and then Requested.LAN_Allowed
        and then Child_Net;
      Raw_Loc : constant Locality :=
        Locality'Min (Parent.Max_Locality, Requested.Max_Locality);
      Child_Loc : constant Locality :=
        (if Child_Shielded then Local_Shielded else Raw_Loc);
   begin
      return
        (Domain                   => Child_Id,
         Shielded                 => Child_Shielded,
         Network_Allowed          => Child_Net,
         LAN_Allowed              => Child_LAN,
         Max_Locality             => Child_Loc,
         Cost_Ceiling             => Nano_Usd'Min (Parent.Cost_Ceiling,
                                                   Requested.Cost_Ceiling),
         Ram_Ceiling_MiB          => MiB_Count'Min (Parent.Ram_Ceiling_MiB,
                                                    Requested.Ram_Ceiling_MiB),
         Allow_Open_Text_To_Agent => Parent.Allow_Open_Text_To_Agent
                                     and then Requested.Allow_Open_Text_To_Agent);
   end Attenuate_Envelope;

   function Admit_Invocation
     (Caller         : Caller_Envelope;
      Req_Input_Key  : Schema_Key;
      Req_Output_Key : Schema_Key;
      Provider       : Provider_Spec;
      For_Agent_Tool : Boolean) return Admission_Verdict
   is
   begin
      if not Provider.Active then
         return Deny_Inactive_Provider;
      end if;

      if Caller.Domain = No_Domain then
         return Deny_Invalid_Domain;
      end if;

      if Provider.Input_Key /= Req_Input_Key
        or else Provider.Output_Key /= Req_Output_Key
      then
         return Deny_Schema_Mismatch;
      end if;

      if Caller.Shielded and then Provider.Loc /= Local_Shielded then
         return Deny_Shielded_Requires_Local;
      end if;

      if Provider.Loc > Caller.Max_Locality then
         return Deny_Locality_Exceeds_Ceiling;
      end if;

      if Provider.Loc = Remote_Cloud and then not Caller.Network_Allowed then
         return Deny_Network_Forbidden;
      end if;

      if Provider.Loc = Remote_LAN then
         if not Caller.Network_Allowed then
            return Deny_Network_Forbidden;
         elsif not Caller.LAN_Allowed then
            return Deny_LAN_Forbidden;
         end if;
      end if;

      if Provider.Ram_MiB > Caller.Ram_Ceiling_MiB then
         return Deny_Ram_Exceeded;
      end if;

      if Provider.Est_Cost_Nano_Usd > Caller.Cost_Ceiling then
         return Deny_Cost_Exceeded;
      end if;

      if For_Agent_Tool
        and then not Caller.Allow_Open_Text_To_Agent
        and then Provider.Channel = Open_Text
      then
         return Deny_Open_Text_Blocked;
      end if;

      return Admitted;
   end Admit_Invocation;

   function Can_Reuse_Worker
     (Caller   : Caller_Envelope;
      Worker   : Worker_State;
      Artifact : Digest_256) return Boolean
   is
   begin
      if not Worker.In_Use then
         return False;
      end if;
      if Caller.Domain = No_Domain then
         return False;
      end if;
      if Caller.Shielded or else Worker.Shielded_Ephemeral then
         return False;
      end if;
      return Worker.Owner_Domain = Caller.Domain
             and then Worker.Artifact_Digest = Artifact;
   end Can_Reuse_Worker;

end Models.Policy;
