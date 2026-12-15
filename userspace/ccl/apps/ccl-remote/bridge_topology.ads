------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Live Trust Domain topology, process table, and Zone lifecycle adapter for
--  CuBit Bridge (4D Situation Room).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Bridge_Policy;
with Domain_Identities;
with Remote_Consent;
with Remote_Wire;

package Bridge_Topology is
   package BP renames Bridge_Policy;
   package DI renames Domain_Identities;
   package W  renames Remote_Wire;

   Max_JSON_Bytes : constant := 65_536;

   --  Append a JSON-escaped string (including surrounding quotes) to Buf.
   procedure Append_Text (Buf : in out String; Len : in out Natural; S : String);
   procedure Append_JSON_String (Buf : in out String; Len : in out Natural; S : String);
   procedure Append_U64 (Buf : in out String; Len : in out Natural; V : Unsigned_64);
   procedure Append_Hex64 (Buf : in out String; Len : in out Natural; V : Unsigned_64);

   --  Track active remote operator sessions, fingerprint revocation blocklist,
   --  and durable structured audit activity events (logstore + ring buffer).
   procedure Touch_Session
     (Peer_Name       : String;
      Peer_FP_Hex     : String;
      Auth_Kind       : String;
      Agent_Domain    : DI.Domain_Identity;
      Approved_Scopes : Remote_Consent.Scope_Mask);

   function Is_FP_Revoked (FP_Hex : String) return Boolean;

   procedure Revoke_Session
     (FP_Hex       : String;
      Bound_Domain : out Unsigned_64;
      Found        : out Boolean);

   procedure Record_Activity
     (Actor       : String;
      Auth_Kind   : String;
      Domain_Word : Unsigned_64;
      Action      : String;
      Target      : String;
      Outcome     : String);

   --  Build the Trust-Domain-scoped /api/topology JSON payload. When Visibility
   --  is Vis_Zone_Scoped, zones, processes, sessions, and activity are filtered
   --  server-side by SPARK-proved Bridge_Policy predicates.
   procedure Build_Topology_JSON
     (Peer_Name       : String;
      Peer_FP_Hex     : String;
      Agent_Domain    : DI.Domain_Identity;
      Approved_Scopes : Remote_Consent.Scope_Mask;
      Active_Grants   : W.Grant_Set;
      Visibility      : BP.Visibility_Mode;
      Auth_Kind       : String;
      Buf             : out String;
      Len             : out Natural)
   with Pre => Buf'First = 1 and then Buf'Length >= 8_192;

   --  Invoke Op_Domain_Freeze / Op_Domain_Unfreeze / Op_Domain_Revoke on
   --  procmgr via Startup.Domain_Control. Fails closed if domain-control is
   --  absent or Target is System_Domain / No_Domain.
   procedure Control_Zone
     (Op          : Unsigned_32;
      Domain_Word : Unsigned_64;
      OK          : out Boolean);

   --  Spawn a live Trust Zone (or child service/share zone) via procmgr's
   --  Op_Domain_Spawn_Sub + Domain_Create_Meta. Used by Bridge's declarative
   --  Plan -> Deploy flow.
   procedure Spawn_Zone
     (Parent_Word : Unsigned_64;
      Label       : String;
      Color_RGB   : Unsigned_32;
      Net_Mode    : Natural;
      Shielded    : Boolean;
      Headless    : Boolean;
      Ephemeral   : Boolean;
      Allow_Write : Boolean;
      Require_HW  : Boolean;
      Port_First  : Unsigned_16;
      Port_Last   : Unsigned_16;
      Sub_Path    : String;
      New_Domain  : out Unsigned_64;
      OK          : out Boolean);

end Bridge_Topology;
