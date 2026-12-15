------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK HTTP/1.1 request parser, static asset allowlist, and fail-closed
--  authentication gate for CuBit Bridge (served over TLS 1.3 on port 8445).
--
--  @description
--  Proves at SPARK level 2 (0 pragma Assume) that:
--    * Every operational /api/* route fails closed unless Authenticated = True;
--    * Unauthenticated TLS 1.3 clients may only GET the static Bridge UI
--      allowlist, query /api/auth/status, or POST /api/enroll (which triggers
--      the unspoofable Desktop Consent Card);
--    * Static asset routes only admit GET and map strictly to fixed filenames
--      under @system/Assets/cubit-bridge/ (no caller-supplied filesystem path);
--    * Path traversal (".."), backslashes, NULs, and control characters are
--      always rejected.
------------------------------------------------------------------------------
pragma Ada_2022;

package Bridge_HTTP with
   SPARK_Mode => On,
   Pure
is
   Max_Path_Bytes   : constant := 256;
   Max_Query_Bytes  : constant := 256;
   Max_Header_Value : constant := 256;
   Max_Body_Bytes   : constant := 65_536;

   subtype Path_Length   is Natural range 0 .. Max_Path_Bytes;
   subtype Query_Length  is Natural range 0 .. Max_Query_Bytes;
   subtype Header_Length is Natural range 0 .. Max_Header_Value;

   type Method_Kind is
     (Method_Unknown,
      Method_Get,
      Method_Post,
      Method_Put,
      Method_Delete);

   type Route_Kind is
     (Route_Not_Found,
      --  Public read-only static Bridge UI allowlist (GET only)
      Route_Static_Index,
      Route_Static_CSS,
      Route_Static_Bridge_JS,
      Route_Static_Blueprint_JS,
      Route_Static_DRC_JS,
      Route_Static_Console_JS,
      Route_Static_Highlight_JS,
      Route_Static_Units_JS,
      --  Public auth status & Consent-Card browser enrollment over TLS 1.3
      Route_Auth_Status,
      Route_Auth_Enroll,
      --  Strictly authenticated CuBit Bridge operational APIs
      Route_API_Topology,
      Route_API_Eval,
      Route_API_Logs,
      Route_API_Metrics,
      Route_API_Generations,
      Route_API_Gen_Activate,
      Route_API_Gen_Rollback,
      Route_API_Jobs,
      Route_API_Job_Cancel,
      Route_API_Files,
      Route_API_Screen,
      Route_API_Zone_Freeze,
      Route_API_Zone_Unfreeze,
      Route_API_Zone_Revoke,
      Route_API_Zone_Spawn,
      Route_API_Session_Revoke,
      Route_API_Workloads,
      Route_API_Blueprint,
      Route_API_Stream);

   subtype Static_Route is Route_Kind range Route_Static_Index .. Route_Static_Units_JS;
   subtype Public_Route is Route_Kind range Route_Static_Index .. Route_Auth_Enroll;
   subtype Protected_API_Route is Route_Kind range Route_API_Topology .. Route_API_Stream;

   type Parsed_Request is record
      Valid          : Boolean       := False;
      Method         : Method_Kind   := Method_Unknown;
      Route          : Route_Kind    := Route_Not_Found;
      Path           : String (1 .. Max_Path_Bytes)  := [others => ' '];
      Path_Len       : Path_Length   := 0;
      Query          : String (1 .. Max_Query_Bytes) := [others => ' '];
      Query_Len      : Query_Length  := 0;
      Content_Length : Natural range 0 .. Max_Body_Bytes := 0;
      Keep_Alive     : Boolean       := True;
      Auth_Token     : String (1 .. Max_Header_Value) := [others => ' '];
      Auth_Token_Len : Header_Length := 0;
   end record;

   --  Distinguish an HTTP/1.1 request prefix from binary "CBRM" frames.
   function Is_HTTP_Prefix (First_Four : String) return Boolean is
     (First_Four'Length = 4
      and then (First_Four = "GET "
                or else First_Four = "POST"
                or else First_Four = "PUT "
                or else First_Four = "DELE"
                or else First_Four = "HEAD"
                or else First_Four = "OPTI"))
   with Global => null;

   function Is_Static_Route (R : Route_Kind) return Boolean is
     (R in Static_Route)
   with Global => null;

   function Is_Public_Route (R : Route_Kind) return Boolean is
     (R in Public_Route)
   with Global => null;

   function Path_Safe (S : String) return Boolean is
     (S'Length >= 1
      and then S (S'First) = '/'
      and then (for all I in S'Range =>
                  S (I) in '!' .. '~'
                  and then S (I) /= '\'
                  and then (if I > S'First then
                               not (S (I - 1) = '.' and then S (I) = '.'))))
   with Global => null;

   --  Classify a validated path into a known Bridge route.
   function Classify_Route (Path : String) return Route_Kind
   with
      Global => null,
      Post   => (if not Path_Safe (Path) then Classify_Route'Result = Route_Not_Found);

   --  Fail-closed route & method admission gate:
   --    * Static UI routes accept GET only;
   --    * /api/auth/status accepts GET only; /api/enroll accepts POST only;
   --    * Every Protected_API_Route REQUIRES Authenticated = True!
   function Route_Admitted
     (Method        : Method_Kind;
      Route         : Route_Kind;
      Authenticated : Boolean) return Boolean
   is
     (case Route is
         when Route_Not_Found           => False,
         when Static_Route              => Method = Method_Get,
         when Route_Auth_Status         => Method = Method_Get,
         when Route_Auth_Enroll         => Method = Method_Post,
         when Route_API_Topology        => Authenticated and then Method = Method_Get,
         when Route_API_Eval            => Authenticated and then Method = Method_Post,
         when Route_API_Logs            => Authenticated and then Method = Method_Get,
         when Route_API_Metrics         => Authenticated and then Method = Method_Get,
         when Route_API_Generations     => Authenticated and then Method = Method_Get,
         when Route_API_Gen_Activate    => Authenticated and then Method = Method_Post,
         when Route_API_Gen_Rollback    => Authenticated and then Method = Method_Post,
         when Route_API_Jobs            => Authenticated and then Method in Method_Get | Method_Post,
         when Route_API_Job_Cancel      => Authenticated and then Method in Method_Post | Method_Delete,
         when Route_API_Files           => Authenticated and then Method in Method_Get | Method_Put | Method_Delete,
         when Route_API_Screen          => Authenticated and then Method = Method_Get,
         when Route_API_Zone_Freeze     => Authenticated and then Method = Method_Post,
         when Route_API_Zone_Unfreeze   => Authenticated and then Method = Method_Post,
         when Route_API_Zone_Revoke     => Authenticated and then Method = Method_Post,
         when Route_API_Zone_Spawn      => Authenticated and then Method = Method_Post,
         when Route_API_Session_Revoke  => Authenticated and then Method = Method_Post,
         when Route_API_Workloads       => Authenticated and then Method in Method_Get | Method_Post | Method_Delete,
         when Route_API_Blueprint       => Authenticated and then Method in Method_Get | Method_Put | Method_Delete,
         when Route_API_Stream          => Authenticated and then Method = Method_Get)
   with
      Global => null,
      Post   => (if not Authenticated and then not Is_Public_Route (Route) then
                    not Route_Admitted'Result)
                and then (if Is_Static_Route (Route) and then Method /= Method_Get then
                             not Route_Admitted'Result)
                and then (if Route = Route_Not_Found then not Route_Admitted'Result);

   --  Map a Static_Route to its fixed asset filename (never user-controlled).
   function Static_Filename (R : Static_Route) return String
   with Global => null;

   function Static_Content_Type (R : Static_Route) return String
   with Global => null;

   --  Parse an HTTP/1.1 header block (up to CRLF CRLF) into Parsed_Request.
   --  Rejects malformed lines, oversized Content-Length (> Max_Body_Bytes),
   --  invalid paths, or non-HTTP/1.x versions.
   procedure Parse_Header_Block
     (Block  : String;
      Result : out Parsed_Request)
   with
      Global => null,
      Post   => (if Result.Valid then
                    Result.Path_Len >= 1
                    and then Path_Safe (Result.Path (1 .. Result.Path_Len)));

   --  Extract a query parameter value by exact key (e.g. "service" from
   --  "service=desktop&last=60"). Returns Found = False if absent or empty.
   procedure Query_Param
     (Query   : String;
      Key     : String;
      Out_Buf : out String;
      Out_Len : out Natural;
      Found   : out Boolean)
   with
      Global => null,
      Pre    => Out_Buf'Length >= 1 and then Key'Length >= 1,
      Post   => Out_Len <= Out_Buf'Length
                and then (if not Found then Out_Len = 0);

end Bridge_HTTP;
