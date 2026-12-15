------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
--
--  Hosted unit tests for Bridge_HTTP (SPARK router, path safety, Bearer auth,
--  and fail-closed admission gate).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Bridge_HTTP;
with Bridge_Policy;

procedure Bridge_HTTP_Tests is
   package BH renames Bridge_HTTP;
   package BP renames Bridge_Policy;
   use type BH.Method_Kind;
   use type BH.Route_Kind;
   use type BP.Visibility_Mode;

   CRLF : constant String := ASCII.CR & ASCII.LF;
   Checks : Natural := 0;

   procedure Expect (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Put_Line ("FAIL: " & Label);
         raise Program_Error with Label;
      end if;
   end Expect;

   Req : BH.Parsed_Request;
   Val : String (1 .. 64);
   Len : Natural;
   OK  : Boolean;
begin
   --  1. HTTP prefix detection vs binary CBRM frames
   Expect (BH.Is_HTTP_Prefix ("GET "), "GET prefix");
   Expect (BH.Is_HTTP_Prefix ("POST"), "POST prefix");
   Expect (BH.Is_HTTP_Prefix ("PUT "), "PUT prefix");
   Expect (BH.Is_HTTP_Prefix ("DELE"), "DELETE prefix");
   Expect (not BH.Is_HTTP_Prefix ("CBRM"), "CBRM is not HTTP");

   --  2. Path safety & traversal rejection
   Expect (BH.Path_Safe ("/"), "root safe");
   Expect (BH.Path_Safe ("/api/topology"), "api safe");
   Expect (not BH.Path_Safe (""), "empty unsafe");
   Expect (not BH.Path_Safe ("api/topology"), "missing slash unsafe");
   Expect (not BH.Path_Safe ("/../etc/passwd"), "traversal rejected");
   Expect (not BH.Path_Safe ("/api/.."), "trailing traversal rejected");
   Expect (not BH.Path_Safe ("/\windows"), "backslash rejected");
   Expect (not BH.Path_Safe ("/bad" & ASCII.NUL & "path"), "NUL rejected");
   Expect (BH.Classify_Route ("/../style.css") = BH.Route_Not_Found, "traversal route not found");

   --  3. Fail-closed admission gate across EVERY route and method
   for R in BH.Route_Kind loop
      for M in BH.Method_Kind loop
         if R in BH.Protected_API_Route then
            Expect (not BH.Route_Admitted (M, R, Authenticated => False),
                    "protected route must fail closed when unauthenticated");
         end if;
         if R in BH.Static_Route and then M /= BH.Method_Get then
            Expect (not BH.Route_Admitted (M, R, Authenticated => True),
                    "static route rejects non-GET");
         end if;
      end loop;
   end loop;
   Expect (BH.Route_Admitted (BH.Method_Get, BH.Route_Static_Index, False), "GET / public");
   Expect (BH.Route_Admitted (BH.Method_Get, BH.Route_Static_Blueprint_JS, False), "GET /blueprint.js public");
   Expect (BH.Route_Admitted (BH.Method_Get, BH.Route_Static_DRC_JS, False), "GET /drc.js public");
   Expect (BH.Route_Admitted (BH.Method_Get, BH.Route_Auth_Status, False), "GET /api/auth/status public");
   Expect (BH.Route_Admitted (BH.Method_Post, BH.Route_Auth_Enroll, False), "POST /api/enroll public");
   Expect (not BH.Route_Admitted (BH.Method_Get, BH.Route_Auth_Enroll, False), "GET /api/enroll rejected");
   Expect (BH.Route_Admitted (BH.Method_Get, BH.Route_API_Topology, True), "GET /api/topology authed");
   Expect (BH.Route_Admitted (BH.Method_Post, BH.Route_API_Zone_Freeze, True), "POST /api/zones/freeze authed");
   Expect (BH.Route_Admitted (BH.Method_Post, BH.Route_API_Zone_Spawn, True), "POST /api/zones/spawn authed");
   Expect (not BH.Route_Admitted (BH.Method_Post, BH.Route_API_Zone_Spawn, False), "POST /api/zones/spawn fails closed");
   Expect (BH.Route_Admitted (BH.Method_Post, BH.Route_API_Session_Revoke, True), "POST /api/sessions/revoke authed");
   Expect (not BH.Route_Admitted (BH.Method_Post, BH.Route_API_Session_Revoke, False), "POST /api/sessions/revoke fails closed");

   --  4. Full header block parsing (Bearer auth, query string, keep-alive, Content-Length)
   BH.Parse_Header_Block
     ("POST /api/eval?mode=strict HTTP/1.1" & CRLF &
      "Host: cubit.local:8445" & CRLF &
      "Authorization: Bearer 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef" & CRLF &
      "Content-Length: 24" & CRLF &
      "Connection: keep-alive" & CRLF & CRLF,
      Req);
   Expect (Req.Valid, "valid POST /api/eval");
   Expect (Req.Method = BH.Method_Post, "method POST");
   Expect (Req.Route = BH.Route_API_Eval, "route API_Eval");
   Expect (Req.Content_Length = 24, "content length 24");
   Expect (Req.Keep_Alive, "keep-alive true");
   Expect (Req.Auth_Token_Len = 64, "64-char bearer token");
   Expect (Req.Auth_Token (1 .. 8) = "01234567", "bearer token prefix");

   BH.Query_Param (Req.Query (1 .. Req.Query_Len), "mode", Val, Len, OK);
   Expect (OK and then Val (1 .. Len) = "strict", "query param mode=strict");

   --  5. Oversized Content-Length rejected
   BH.Parse_Header_Block
     ("POST /api/eval HTTP/1.1" & CRLF &
      "Content-Length: 999999" & CRLF & CRLF,
      Req);
   Expect (not Req.Valid, "oversized body rejected");

   --  6. Connection: close honored
   BH.Parse_Header_Block
     ("GET /index.html HTTP/1.1" & CRLF &
      "Connection: close" & CRLF & CRLF,
      Req);
   Expect (Req.Valid and then not Req.Keep_Alive and then Req.Route = BH.Route_Static_Index,
           "GET /index.html close");

   --  7. Multi-parameter query parsing
   BH.Query_Param ("service=procmgr&from=1000&to=5000", "from", Val, Len, OK);
   Expect (OK and then Val (1 .. Len) = "1000", "query from=1000");
   BH.Query_Param ("service=procmgr&from=1000&to=5000", "to", Val, Len, OK);
   Expect (OK and then Val (1 .. Len) = "5000", "query to=5000");
   BH.Query_Param ("service=procmgr&from=1000&to=5000", "missing", Val, Len, OK);
   Expect (not OK and then Len = 0, "missing query param");

   --  8. Bridge_Policy declarative principal rules & Zone-scoped visibility
   declare
      R : BP.Principal_Rule;
      V : Boolean := False;
   begin
      BP.Parse_Principal_Rule
        ("cn=auditor.local visibility=host headless=true caps=observe", R, V);
      Expect (V and then R.Visibility = BP.Vis_Host_All
                and then R.Allow_Headless and then R.Allow_Observe
                and then not R.Allow_Mutate and then not R.Allow_Files
                and then not R.Allow_Builds,
              "auditor rule parses as read-only host observer");

      BP.Parse_Principal_Rule
        ("cn=*.tenant.cubit.local visibility=zone zone=Blog-Svc headless=true caps=observe,files,builds", R, V);
      Expect (V and then R.Visibility = BP.Vis_Zone_Scoped
                and then R.Pinned_Zone (1 .. R.Pinned_Len) = "Blog-Svc"
                and then R.Allow_Files and then R.Allow_Builds and then not R.Allow_Mutate,
              "zone-scoped tenant rule parses cleanly");

      BP.Parse_Principal_Rule ("cn=bad.local caps=root_magic", R, V);
      Expect (not V and then not R.Used, "unknown capability token fails closed");

      Expect (BP.Match_CN ("owner.local", "OWNER.LOCAL"), "exact CN match CI");
      Expect (BP.Match_CN ("*.ops.cubit.local", "alice.ops.cubit.local"), "wildcard CN suffix match");
      Expect (not BP.Match_CN ("*.ops.cubit.local", "ops.cubit.local"), "wildcard requires non-empty prefix");
      Expect (not BP.Match_CN ("*.ops.cubit.local", "evil.local"), "wildcard rejects non-match");

      --  Zone-scoped visibility isolation proofs
      Expect (BP.Zone_Visible (BP.Vis_Host_All, 16#20#, 16#30#, 1, False), "host viewer sees all zones");
      Expect (BP.Zone_Visible (BP.Vis_Zone_Scoped, 16#20#, 16#20#, 1, False), "zone viewer sees own zone");
      Expect (BP.Zone_Visible (BP.Vis_Zone_Scoped, 16#20#, 16#21#, 16#20#, False), "zone viewer sees child zone");
      Expect (not BP.Zone_Visible (BP.Vis_Zone_Scoped, 16#20#, 16#30#, 1, False), "zone viewer cannot see sibling zone");
      Expect (BP.Process_Visible (BP.Vis_Zone_Scoped, 16#20#, 16#10001#, True, True), "zone viewer sees system processes");
      Expect (not BP.Process_Visible (BP.Vis_Zone_Scoped, 16#20#, 16#30#, False, False), "zone viewer cannot see sibling zone processes");
      Expect (BP.Session_Visible (BP.Vis_Host_All, "aaaa", "bbbb"), "host viewer sees all sessions");
      Expect (not BP.Session_Visible (BP.Vis_Zone_Scoped, "aaaa", "bbbb"), "zone viewer only sees own session");
      Expect (not BP.Activity_Visible (BP.Vis_Zone_Scoped, 16#20#, 16#30#, "alice", "bob"),
              "zone viewer cannot see other domain activity");

      --  9. Workload supervision & Blueprint persistence routes fail closed unauthenticated
      Expect (BH.Classify_Route ("/api/workloads") = BH.Route_API_Workloads, "classify /api/workloads");
      Expect (BH.Classify_Route ("/api/blueprint") = BH.Route_API_Blueprint, "classify /api/blueprint");
      Expect (not BH.Route_Admitted (BH.Method_Get, BH.Route_API_Workloads, Authenticated => False),
              "GET /api/workloads denied unauth");
      Expect (not BH.Route_Admitted (BH.Method_Post, BH.Route_API_Workloads, Authenticated => False),
              "POST /api/workloads denied unauth");
      Expect (BH.Route_Admitted (BH.Method_Post, BH.Route_API_Workloads, Authenticated => True),
              "POST /api/workloads admitted authed");
      Expect (BH.Route_Admitted (BH.Method_Delete, BH.Route_API_Workloads, Authenticated => True),
              "DELETE /api/workloads admitted authed");
      Expect (not BH.Route_Admitted (BH.Method_Put, BH.Route_API_Blueprint, Authenticated => False),
              "PUT /api/blueprint denied unauth");
      Expect (BH.Route_Admitted (BH.Method_Put, BH.Route_API_Blueprint, Authenticated => True),
              "PUT /api/blueprint admitted authed");
      Expect (not BH.Route_Admitted (BH.Method_Post, BH.Route_API_Blueprint, Authenticated => True),
              "POST /api/blueprint rejected (PUT/GET/DELETE only)");
      Expect (BH.Classify_Route ("/api/stream") = BH.Route_API_Stream, "classify /api/stream");
      Expect (not BH.Route_Admitted (BH.Method_Get, BH.Route_API_Stream, Authenticated => False),
              "GET /api/stream denied unauth");
      Expect (BH.Route_Admitted (BH.Method_Get, BH.Route_API_Stream, Authenticated => True),
              "GET /api/stream admitted authed");
      Expect (not BH.Route_Admitted (BH.Method_Post, BH.Route_API_Stream, Authenticated => True),
              "POST /api/stream rejected (GET only)");
   end;

   Put_Line ("bridge_http_tests: PASS (" & Natural'Image (Checks) & " checks)");
end Bridge_HTTP_Tests;
