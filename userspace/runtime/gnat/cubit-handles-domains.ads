------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain control operations (CTX-001, Domain_ABI): create, bind,
--  freeze, unfreeze, revoke, mark broker/bridge endpoints, and inspect
--  domains through SYSCALL_CALL on a CAP_DOMAIN handle (0 new syscalls).
------------------------------------------------------------------------------
pragma Ada_2022;
with Domain_ABI;
with Domain_Identities;

package CuBit.Handles.Domains is

   package ABI renames Domain_ABI;
   subtype Domain_ID is Domain_Identities.Domain_Identity;

   type Domain_State_Kind is (Unused, Active, Frozen, Revoking, Dead);
   type Domain_Depth is range 0 .. 255;
   type Domain_Epoch_Number is mod 2 ** 32;

   type Create_Result is record
      Outcome : ABI.Outcome := ABI.Invalid_Domain;
      Domain  : Domain_ID := Domain_Identities.No_Domain;
   end record;

   type Inspection is record
      Outcome  : ABI.Outcome := ABI.Invalid_Domain;
      Identity : Domain_ID := Domain_Identities.No_Domain;
      Parent   : Domain_ID := Domain_Identities.No_Domain;
      State    : Domain_State_Kind := Unused;
      Shielded : Boolean := False;
      Depth    : Domain_Depth := 0;
      Epoch    : Domain_Epoch_Number := 0;
   end record;

   --  Create a top-level compartment (Parent = No_Domain) or an attenuated
   --  child sub-domain under Parent.
   function Create
     (Authority : Domain;
      Parent    : Domain_ID := Domain_Identities.No_Domain;
      Shielded  : Boolean := False) return Create_Result;

   --  Bind an unstarted child process (and re-home its own endpoint) to Target.
   function Bind_Process
     (Authority : Domain;
      Child     : Process;
      Target    : Domain_ID) return ABI.Outcome;

   --  Freeze Target and all active descendants; halt their threads and block
   --  new cross-domain IPC until Unfreeze.
   function Freeze (Authority : Domain; Target : Domain_ID) return ABI.Outcome;

   --  Unfreeze Target (requires parent to be Active or absent).
   function Unfreeze (Authority : Domain; Target : Domain_ID) return ABI.Outcome;

   --  O(1) revoke Target and all descendants: invalidate endpoints, forcibly
   --  end domain-owned memory objects (overriding broker adoption), and kill
   --  all processes in the subtree.
   function Revoke (Authority : Domain; Target : Domain_ID) return ABI.Outcome;

   --  Mark an endpoint as a Broker_Endpoint (accepts cross-domain calls and
   --  lending from any active domain; strips GRANT on cross-domain memory).
   function Mark_Broker
     (Authority : Domain;
      Target    : Endpoint) return ABI.Outcome;

   --  Mark an endpoint as a Bridge_Endpoint to Peer_Domain (explicit
   --  point-to-point cross-domain channel).
   function Create_Bridge
     (Authority   : Domain;
      Target      : Endpoint;
      Peer_Domain : Domain_ID) return ABI.Outcome;

   --  Inspect Target (or the caller's own domain when Target = No_Domain).
   function Inspect
     (Authority : Domain;
      Target    : Domain_ID := Domain_Identities.No_Domain) return Inspection;

end CuBit.Handles.Domains;
