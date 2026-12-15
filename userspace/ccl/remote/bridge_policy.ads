------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK Trust-Domain principal policy parser, CN matcher, and
--  server-side observation-scoping predicates for CuBit Bridge (BRIDGE-002 M1).
--
--  @description
--  Replaces hardcoded role dashboards with declarative cert/principal-to-
--  Trust-Domain rules (`bridge.principal.*` in config.svc / system.ccl).
--  Proves at SPARK Level 2 (0 pragma Assume) that:
--    * A Zone_Scoped viewer can NEVER observe non-System Trust Zones outside
--      its own Domain (or direct child subdomains);
--    * A Zone_Scoped viewer can NEVER observe processes belonging to invisible
--      Zones, other operators' sessions, or unrelated activity records;
--    * Principal rule parsing is total, bounded, and fails closed on invalid
--      syntax or unknown capability tokens.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Bridge_Policy with
   SPARK_Mode => On,
   Pure
is
   Max_Pattern_Bytes : constant := 64;
   Max_Zone_Bytes    : constant := 24;

   subtype Pattern_Length is Natural range 0 .. Max_Pattern_Bytes;
   subtype Zone_Length    is Natural range 0 .. Max_Zone_Bytes;

   type Visibility_Mode is (Vis_Host_All, Vis_Zone_Scoped);

   type Principal_Rule is record
      Used           : Boolean := False;
      Pattern        : String (1 .. Max_Pattern_Bytes) := [others => ' '];
      Pattern_Len    : Pattern_Length := 0;
      Visibility     : Visibility_Mode := Vis_Zone_Scoped;
      Pinned_Zone    : String (1 .. Max_Zone_Bytes) := [others => ' '];
      Pinned_Len     : Zone_Length := 0;
      Allow_Headless : Boolean := False;
      Allow_Observe  : Boolean := True;
      Allow_Files    : Boolean := False;
      Allow_Builds   : Boolean := False;
      Allow_Mutate   : Boolean := False;
      Allow_Capture  : Boolean := False;
   end record;

   --  Parse a declarative `bridge.principal.*` config value:
   --    "cn=auditor.local visibility=host headless=true caps=observe"
   --    "cn=sre.local visibility=host headless=true caps=observe,mutate"
   --    "cn=*.ops.cubit.local visibility=host headless=true caps=all"
   --    "cn=dev.local visibility=zone zone=Blog-Svc headless=true caps=observe,files,builds"
   procedure Parse_Principal_Rule
     (Text  : String;
      Rule  : out Principal_Rule;
      Valid : out Boolean)
   with
      Global => null,
      Post   => (if Valid then Rule.Used and then Rule.Pattern_Len >= 1
                 else not Rule.Used);

   --  Case-insensitive CN matcher supporting exact match ("owner.local") and
   --  single leading wildcard suffix ("*.ops.cubit.local").
   function Match_CN (Pattern, CN : String) return Boolean
   with Global => null;

   --  Server-side Trust Domain observation visibility predicates (proved).
   function Zone_Visible
     (Vis           : Visibility_Mode;
      Viewer_Domain : Unsigned_64;
      Zone_Domain   : Unsigned_64;
      Zone_Parent   : Unsigned_64;
      Is_System     : Boolean) return Boolean
   is
     (Vis = Vis_Host_All
      or else Is_System
      or else (Viewer_Domain /= 0
               and then (Zone_Domain = Viewer_Domain
                         or else Zone_Parent = Viewer_Domain)))
   with
      Global => null,
      Post   => (if Vis = Vis_Zone_Scoped
                   and then not Is_System
                   and then Zone_Domain /= Viewer_Domain
                   and then Zone_Parent /= Viewer_Domain
                 then not Zone_Visible'Result);

   function Process_Visible
     (Vis               : Visibility_Mode;
      Viewer_Domain     : Unsigned_64;
      Proc_Domain       : Unsigned_64;
      Proc_Zone_Visible : Boolean;
      Is_System_Proc    : Boolean) return Boolean
   is
     (Vis = Vis_Host_All
      or else (Proc_Zone_Visible
               and then (Viewer_Domain = 0
                         or else Proc_Domain = Viewer_Domain
                         or else Is_System_Proc)))
   with
      Global => null,
      Post   => (if Vis = Vis_Zone_Scoped and then not Proc_Zone_Visible then
                    not Process_Visible'Result);

   function Session_Visible
     (Vis        : Visibility_Mode;
      Viewer_FP  : String;
      Session_FP : String) return Boolean
   with
      Global => null,
      Post   => (if Vis = Vis_Zone_Scoped and then Viewer_FP /= Session_FP then
                    not Session_Visible'Result);

   function Activity_Visible
     (Vis           : Visibility_Mode;
      Viewer_Domain : Unsigned_64;
      Event_Domain  : Unsigned_64;
      Viewer_Name   : String;
      Event_Actor   : String) return Boolean
   with
      Global => null,
      Post   => (if Vis = Vis_Zone_Scoped
                   and then (Viewer_Domain = 0 or else Event_Domain /= Viewer_Domain)
                   and then Viewer_Name /= Event_Actor
                 then not Activity_Visible'Result);

end Bridge_Policy;
