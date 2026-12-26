------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  ccl-remote: the LAN remote session (tools/cubit-remote is its host
--  client). Off unless its launch parameters say listen => LAN; then it
--  makes a pairing token, shows it at the device, listens on every
--  configured address, and serves one framed request per connection
--  (Remote_Wire) for the paired principal: Diagnose always, Files, Builds
--  and Mail only as the parameters grant.
--
--  @description
--  Plaintext on the LAN: the token authenticates every request but nothing
--  is encrypted (TLS is the next step: tls.svc is client-only today; see
--  tests/ccl-remote/README.md). What the host does is shown to the person
--  at the device and logged ("ccl-remote: host <op> ..."): the operation,
--  its CCL source or place and name (cut to one short line) and how it
--  ended (Remote_Activity). Never shown or logged: the token, file
--  contents, evaluation results.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.App;
with Remote_Log;
with Parameters;
with Startup;
with Bridge_HTTP;
with Bridge_Server;
with Bridge_Telemetry;
with Bridge_Workloads;
with Remote_Wire;
with Remote_Transport;
with Domain_Identities;
with Remote_TLS;
with Remote_Consent;
with Remote_Pairing;
with Remote_Host;
with Remote_Files;
with Remote_Jobs;
with Remote_Apps;
with Remote_Generations;
with Remote_Activity;
with Remote_Capture;
with Remote_Development;
with System;
with CuBit.Monotonic;

procedure Main is
   package W renames Remote_Wire;
   use type W.Status;
   use type W.Job_State;
   use type W.Operation;
   use type W.Place;
   use type W.Capture_Result;
   use type Remote_Activity.Kind;
   use type Parameters.Remote_Listen_Value;
   use type Parameters.Pairing_Display_Value;

   P : constant Parameters.Remote_Parameters_Value := Parameters.Value;
   --  The one port the manifest's listen scope names.
   LAN_Port : constant Unsigned_16 := 8445;

   --  Deadlines (monotonic milliseconds from now).
   Request_Read_Ms : constant := 10_000;
   Response_Write_Ms : constant := 30_000;
   --  netstack's interface events go to netmgr only: addresses are asked
   --  for again on this period (sooner while there are none yet).
   Address_Refresh_Ms : constant := 10_000;
   Address_Wait_Ms : constant := 1_000;
   --  While a build runs its outlets are drained this often; while the
   --  pairing window is open its input is polled this often.
   Job_Drain_Ms : constant := 50;
   Window_Poll_Ms : constant := 100;
   Show_Poll_Ms : constant := 250;
   --  Wrong tokens before the endpoint stops answering until it restarts
   --  (the token is 128 bits; this only bounds a misbehaving client).
   Maximum_Failed_Attempts : constant := 32;

   --  Capture: the startup entry granted display-capture (Remote_Capture).
   Grants : constant W.Grant_Set :=
     [W.Diagnose => True, W.Files => P.files, W.Builds => P.builds, W.Mail => P.mail,
      W.Capture => Remote_Capture.Available];
   Failed_Attempts : Natural := 0;
   Paired : Boolean := False;
   OK : Boolean;

   function Now return Unsigned_64 is (CuBit.Monotonic.Milliseconds);
   function After (Milliseconds : Unsigned_64) return Unsigned_64 is
     (if Now > Unsigned_64'Last - Milliseconds then Unsigned_64'Last else Now + Milliseconds);

   procedure Log (Text : String) renames Remote_Log.Note;

   function Grant_Names return String is
     ("diagnose" & (if P.files then ", files" else "") & (if P.builds then ", builds" else "") &
      (if P.mail then ", mail" else "") & (if Grants (W.Capture) then ", capture" else ""));

   function Addresses return String is
      function Join (From : Positive) return String is
        (if From > Remote_Transport.Listening then ""
         elsif From = Remote_Transport.Listening then Remote_Transport.Address (From)
         else Remote_Transport.Address (From) & " " & Join (From + 1));
   begin
      return Join (1);
   end Addresses;

   --  For activity lines (this runtime keeps no enumeration images).
   function Verb (Op : W.Operation) return String is
     (case Op is
         when W.Hello => "hello", when W.Evaluate => "evaluate", when W.List => "list",
         when W.Stat => "stat", when W.Get => "get", when W.Put | W.Commit => "put",
         when W.Remove => "rm", when W.Build_Start => "build", when W.Build_Poll => "build poll",
         when W.Build_Cancel => "build cancel", when W.Capture => "capture",
         when W.App_Replace => "replace", when W.App_Rollback => "rollback",
         when W.App_Status => "status", when W.System_Activate => "system activate",
         when W.System_Rollback => "system rollback", when W.System_Generations => "system generations",
         when W.Read_Result => "read result");
   function Place_Name (Where : W.Place) return String is
     (case Where is
         when W.None => "", when W.Workspace => "workspace",
         when W.Mail_To_Device => "mail/to-device", when W.Mail_To_Host => "mail/to-host",
         when W.Captures => "captures");
   --  What the person reads: a mailbox operation is mail, whatever its verb.
   function Activity_Kind (Op : W.Operation; Where : W.Place) return Remote_Activity.Kind is
     (if Where in W.Mail_To_Device | W.Mail_To_Host and then Op in W.List .. W.Remove
      then Remote_Activity.Mail
      else (case Op is
               when W.Hello => Remote_Activity.Hello, when W.Evaluate | W.Read_Result => Remote_Activity.Evaluate,
               when W.List => Remote_Activity.List, when W.Stat => Remote_Activity.Stat,
               when W.Get => Remote_Activity.Get, when W.Put | W.Commit => Remote_Activity.Put,
               when W.Remove => Remote_Activity.Remove,
               when W.Build_Start | W.Build_Poll | W.Build_Cancel => Remote_Activity.Build,
               when W.Capture => Remote_Activity.Capture,
               when W.App_Replace | W.App_Rollback | W.App_Status
                  | W.System_Activate | W.System_Rollback | W.System_Generations => Remote_Activity.App));
   function Outcome_Of (Result : W.Status) return Remote_Activity.Outcome is
     (case Result is
         when W.OK => Remote_Activity.OK,
         when W.Unauthorized | W.Not_Granted | W.Locked | W.Capacity => Remote_Activity.Refused,
         when others => Remote_Activity.Failed);

   function Status_Name (Result : W.Status) return String is
     (case Result is
         when W.OK => "ok", when W.Malformed => "malformed", when W.Unauthorized => "unauthorized",
         when W.Not_Granted => "not granted", when W.Not_Found => "not found",
         when W.Too_Large => "too large", when W.Conflict => "conflict", when W.Busy => "busy",
         when W.Failed => "failed", when W.Integrity_Mismatch => "SHA-256 mismatch",
         when W.Unavailable => "the work root is not on @system",
         when W.Unsupported_Version => "unsupported version", when W.Locked => "locked",
         when W.Capacity => "too many apps");

   --  One operation of the host: kept for the window and logged.
   procedure Note (Op : W.Operation; Where : W.Place; Argument : String; Result : Remote_Activity.Outcome) is
      Kind : constant Remote_Activity.Kind := Activity_Kind (Op, Where);
      --  A mailbox verb says what was done in it ("mail get mail/to-host/x").
      Shown : constant String :=
        (if Kind in Remote_Activity.Mail | Remote_Activity.App
         then Verb (Op) & (if Argument'Length > 0 then " " else "") & Argument
         else Argument);
   begin
      Remote_Activity.Add (Now, Kind, Shown, Result);
      Log ("host " & Remote_Activity.Line (Remote_Activity.Entry_At (Remote_Activity.Count)));
      Remote_Pairing.Activity_Changed;
   end Note;
   --  "workspace/upload/blob.bin", "mail/to-host" (no name).
   function Path_Of (Where : W.Place; Name : String) return String is
     (Place_Name (Where) & (if Name'Length > 0 then "/" & Name else ""));

   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Value'Image;
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   ---------------------------------------------------------------------------
   --  One request
   ---------------------------------------------------------------------------
   Header_Text : String (1 .. W.Request_Header_Bytes);
   Body_Text : String (1 .. W.Maximum_Request_Body);
   Reply : W.Byte_Array (1 .. W.Maximum_Response_Body);

   procedure Respond (Result : W.Status; Length : W.Response_Body_Length) is
      Header : constant W.Response_Header := W.Encode_Response_Header (Result, Length);
      Text : String (1 .. W.Response_Header_Bytes + Length);
      Sent : Boolean;
   begin
      for I in Header'Range loop
         Text (I) := Character'Val (Header (I));
      end loop;
      for I in 1 .. Length loop
         Text (W.Response_Header_Bytes + I) := Character'Val (Reply (I));
      end loop;
      Remote_TLS.Write_All (Text, Remote_TLS.Monotonic_Ms (After (Response_Write_Ms)), Sent);
   end Respond;

   procedure Put_Text (Text : String; At_Index : Positive; Length : out Natural) is
   begin
      Length := Natural'Min (Text'Length, Reply'Last - At_Index + 1);
      for I in 1 .. Length loop
         Reply (At_Index + I - 1) := Character'Pos (Text (Text'First + I - 1));
      end loop;
   end Put_Text;

   function Is_Ops_CN (Name : String) return Boolean is
   begin
      if Name'Length >= 5 and then Name (Name'First .. Name'First + 4) = "owner" then
         return True;
      end if;
      for I in Name'First .. Name'Last - 4 loop
         if Name (I .. I + 4) = ".ops." then
            return True;
         end if;
      end loop;
      return False;
   end Is_Ops_CN;

   procedure Serve is
      Header : W.Request_Header;
      Item : W.Request;
      Result : W.Status;
      Read : Boolean;
      TLS_OK : Boolean := True;
      First_Four : String (1 .. 4) := [others => ' '];
      Have_First : Boolean := False;
      Requests   : Natural := 0;
      use type Remote_Consent.Scope_Mask;
      Active_Grants : W.Grant_Set := Grants;
      Approved_Scopes : Remote_Consent.Scope_Mask := Remote_Consent.Scope_None;
      Agent_Dom : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;
      Consent_OK : Boolean := False;
      Consent_Cached : Boolean := False;
      Length : Natural := 0;
   begin
      Remote_TLS.Accept_Handshake (Remote_TLS.Monotonic_Ms (After (15_000)), TLS_OK);
      if not TLS_OK then
         return;
      end if;

      --  Peek the first 4 bytes to cleanly multiplex same-port HTTPS (CuBit
      --  Bridge 4D Situation Room & JSON APIs) and persistent binary CBRM.
      Remote_TLS.Read_Exact (First_Four, Remote_TLS.Monotonic_Ms (After (Request_Read_Ms)), Read);
      if not Read then
         return;
      end if;
      if Remote_TLS.Is_Enabled and then Bridge_HTTP.Is_HTTP_Prefix (First_Four) then
         Bridge_Server.Serve_HTTP_Connection (First_Four, Grants);
         return;
      end if;

      --  Binary CBRM path: fail closed unless peer presented a verified mTLS
      --  client certificate (or plaintext legacy mode is active).
      if Remote_TLS.Is_Enabled and then not Remote_TLS.Peer_Authenticated then
         Respond (W.Unauthorized, 0);
         return;
      end if;

      Have_First := True;
      --  Persistent keep-alive loop over the single TLS 1.3 connection!
      while Requests < 8192 loop
         Requests := Requests + 1;
         if Have_First then
            Header_Text (1 .. 4) := First_Four;
            Remote_TLS.Read_Exact
              (Header_Text (5 .. W.Request_Header_Bytes),
               Remote_TLS.Monotonic_Ms (After (Request_Read_Ms)), Read);
            Have_First := False;
         else
            Remote_TLS.Read_Exact
              (Header_Text, Remote_TLS.Monotonic_Ms (After (500)), Read);
         end if;
         exit when not Read;

         declare
            Bytes : W.Byte_Array (1 .. W.Request_Header_Bytes);
         begin
            for I in Bytes'Range loop
               Bytes (I) := Character'Pos (Header_Text (I));
            end loop;
            W.Decode_Header (Bytes, Header, Result);
         end;
         if Result /= W.OK then
            Respond (Result, 0);
            return;
         end if;
         if Remote_TLS.Is_Enabled then
            --  mTLS 1.3 mode: authenticated by X.509 client certificate +
            --  unspoofable Desktop Compositor Consent Card (with headless
            --  recovery for pre-enrolled Owner/Ops certs when desktop is down).
            --  Verify live consent on the first request of each TLS connection
            --  and on every privileged replace/rollback/capture request; reuse
            --  the verified session grants across sequential bulk chunks.
            declare
               Need_Check : constant Boolean :=
                 not Consent_Cached
                 or else Header.Op in W.App_Replace | W.App_Rollback
                                    | W.System_Activate | W.System_Rollback
                                    | W.Capture;
               Req_Scopes : Remote_Consent.Scope_Mask := Remote_Consent.Scope_None;
            begin
               if Need_Check then
                  if Grants (W.Files) or else Grants (W.Builds) then
                     Req_Scopes := Req_Scopes or Remote_Consent.Scope_Build_Test;
                  end if;
                  if Grants (W.Builds) then
                     Req_Scopes := Req_Scopes or Remote_Consent.Scope_Upgrade_Apps;
                  end if;
                  if Grants (W.Capture) then
                     Req_Scopes := Req_Scopes or Remote_Consent.Scope_Capture_Screen;
                  end if;
                  if Startup.Desktop.Present then
                     Remote_Consent.Authorize_Peer
                       (Remote_TLS.Peer_Name, Remote_TLS.Peer_Fingerprint,
                        Req_Scopes, Wait_Ms => 60_000,
                        Approved_Scopes => Approved_Scopes,
                        Agent_Domain    => Agent_Dom,
                        Authorized      => Consent_OK);
                     --  If desktop.svc restarted (e.g. during a live desktop.svc or
                     --  radeon-gpu.drv hot-swap), Startup.Desktop points at the retired
                     --  PID; allow pre-enrolled Owner/Ops certs to recover seamlessly.
                     if not Consent_OK and then Remote_Consent.Last_Desktop_Offline
                       and then Is_Ops_CN (Remote_TLS.Peer_Name)
                     then
                        Approved_Scopes := Req_Scopes;
                        Agent_Dom := Domain_Identities.No_Domain;
                        Consent_OK := True;
                     end if;
                  elsif Is_Ops_CN (Remote_TLS.Peer_Name) then
                     Approved_Scopes := Req_Scopes;
                     Agent_Dom := Domain_Identities.No_Domain;
                     Consent_OK := True;
                  else
                     Consent_OK := False;
                  end if;
                  Consent_Cached := Consent_OK;
               end if;
            end;
            if not Consent_OK then
               Note (Header.Op, Header.Where,
                     Remote_TLS.Peer_Name & " (consent denied/paused)",
                     Remote_Activity.Refused);
               Respond (W.Unauthorized, 0);
               return;
            end if;
            Active_Grants := Remote_Consent.Intersect_Grants (Grants, Approved_Scopes);
            declare
               Is_Upgrade_Op : constant Boolean :=
                 Header.Op in W.App_Replace | W.App_Rollback | W.System_Activate | W.System_Rollback;
               Upgrade_Place_OK : constant Boolean :=
                 (if Header.Op in W.App_Replace | W.System_Activate
                  then Header.Where = W.Workspace else Header.Where = W.None);
            begin
               if Is_Upgrade_Op then
                  if not (Grants (W.Builds) and then Upgrade_Place_OK
                          and then Remote_Consent.Upgrades_Allowed (Approved_Scopes))
                  then
                     Note (Header.Op, Header.Where,
                           Remote_TLS.Peer_Name & " (upgrades unchecked)",
                           Remote_Activity.Refused);
                     Respond (W.Not_Granted, 0);
                     return;
                  end if;
               elsif Header.Op in W.List | W.Stat | W.Get
                 and then Header.Where = W.Workspace
                 and then not Active_Grants (W.Files)
               then
                  Note (Header.Op, Header.Where,
                        Remote_TLS.Peer_Name & " (workspace files unchecked)",
                        Remote_Activity.Refused);
                  Respond (W.Not_Granted, 0);
                  return;
               elsif not W.Admits (Active_Grants, Header.Op, Header.Where) then
                  Note (Header.Op, Header.Where, Path_Of (Header.Where, "") & " (not granted)", Remote_Activity.Refused);
                  Respond (W.Not_Granted, 0);
                  return;
               end if;
            end;
         else
            --  Legacy pairing token mode when mTLS credentials are not provisioned.
            if Failed_Attempts >= Maximum_Failed_Attempts then
               Respond (W.Locked, 0);
               return;
            elsif not Remote_Pairing.Matches (Header.Credential) then
               Failed_Attempts := Failed_Attempts + 1;
               Note (Header.Op, W.None, "with a wrong pairing token (" & Decimal (Unsigned_64 (Failed_Attempts)) &
                     " of" & Natural'Image (Maximum_Failed_Attempts) & ")", Remote_Activity.Refused);
               if Failed_Attempts = Maximum_Failed_Attempts then
                  Log ("too many wrong tokens: locked until ccl-remote.app restarts");
               end if;
               Respond (W.Unauthorized, 0);
               return;
            end if;
            if not W.Admits (Active_Grants, Header.Op, Header.Where) then
               Note (Header.Op, Header.Where, Path_Of (Header.Where, "") & " (not granted)", Remote_Activity.Refused);
               Respond (W.Not_Granted, 0);
               return;
            end if;
         end if;
         Remote_TLS.Read_Exact
           (Body_Text (1 .. Header.Length), Remote_TLS.Monotonic_Ms (After (Request_Read_Ms)), Read);
         if not Read then
            return;
         end if;
         Length := 0;
         declare
            Data : W.Byte_Array (1 .. Header.Length);
         begin
            for I in Data'Range loop
               Data (I) := Character'Pos (Body_Text (I));
            end loop;
            W.Decode_Body (Header, Data, Item, Result);
            if Result /= W.OK then
               Note (Header.Op, Header.Where, "(a malformed request)", Remote_Activity.Failed);
               Respond (Result, 0);
               return;
            end if;
            Reply := [others => 0];
            declare
               Name : constant String := Item.Name (1 .. Item.Name_Last);
            begin
               case Item.Op is
                  when W.Hello =>
                     Reply (1) := W.Grant_Bits (Active_Grants);
                     W.Put_U32 (Reply, 2, W.Maximum_Chunk_Bytes);
                     --  The name, then (its own line) the development-only
                     --  authority this endpoint holds (Remote_Development).
                     Put_Text ("ccl-remote 0.2.0 (CuBit Bridge)" & ASCII.LF & Remote_Development.Summary, 6, Length);
                     Length := Length + 5;
                     if not Paired then
                        Paired := True;
                        Remote_Pairing.Paired (Remote_Transport.Peer);
                        Log ("a host paired" & (if Remote_Transport.Peer = "" then ""
                                                else " from " & Remote_Transport.Peer));
                        --  Desktop's Remote access section shows who; its
                        --  "Allow screen capture" switch starts off again.
                        Remote_Capture.Announce (Remote_Capture.Paired, Remote_Transport.Peer);
                     end if;
                     Note (Item.Op, Item.Where, "", Remote_Activity.OK);

                  when W.Evaluate =>
                     --  The whole result is kept; the reply carries its length
                     --  and its first chunk, Read_Result the rest.
                     declare
                        Source : String (1 .. Item.Data_Length);
                        Succeeded : Boolean;
                     begin
                        for I in Source'Range loop
                           Source (I) := Character'Val (Data (Item.Data_First + I - 1));
                        end loop;
                        Remote_Host.Set_Session_Grants
                          (Allow_Files   => (if Remote_TLS.Is_Enabled then Active_Grants (W.Files) else True),
                           Allow_Capture => Active_Grants (W.Capture));
                        Remote_Host.Evaluate (Source, Succeeded);
                        Note (Item.Op, Item.Where, Source,
                              (if Succeeded then Remote_Activity.OK else Remote_Activity.Failed));
                        Reply (1) := (if Succeeded then 1 else 0);
                        W.Put_U64 (Reply, 2, Unsigned_64 (Remote_Host.Result_Length));
                        Put_Text (Remote_Host.Result_Part (0, W.Maximum_Chunk_Bytes), W.Evaluate_Fixed_Bytes + 1, Length);
                        Length := Length + W.Evaluate_Fixed_Bytes;
                     end;

                  when W.Read_Result =>
                     W.Put_U64 (Reply, 1, Unsigned_64 (Remote_Host.Result_Length));
                     Put_Text (Remote_Host.Result_Part (Natural (Item.Offset), W.Maximum_Chunk_Bytes),
                               W.Offset_Bytes + 1, Length);
                     Length := Length + W.Offset_Bytes;

                  when W.List =>
                     Remote_Files.List (Item.Where, Name, Reply, Length, Result);

                  when W.Stat =>
                     declare
                        Size : Unsigned_64;
                        Hash : W.Digest;
                     begin
                        Remote_Files.Stat (Item.Where, Name, Size, Hash, Result);
                        if Result = W.OK then
                           W.Put_U64 (Reply, 1, Size);
                           for I in W.Digest_Index loop
                              Reply (W.Offset_Bytes + I) := Hash (I);
                           end loop;
                           Length := W.Offset_Bytes + W.Digest_Bytes;
                        end if;
                     end;

                  when W.Get =>
                     Remote_Files.Get (Item.Where, Name, Item.Offset, Reply, Length, Result);

                  when W.Put =>
                     Remote_Files.Put
                       (Item.Where, Name, Item.Offset,
                        Data (Item.Data_First .. Item.Data_First + Item.Data_Length - 1), Result);

                  when W.Commit =>
                     Remote_Files.Commit (Item.Where, Name, Item.Size, Item.Hash, Result);
                     Note (Item.Op, Item.Where, Path_Of (Item.Where, Name) & " (" & Decimal (Item.Size) & " bytes" &
                           (if Result = W.OK then ", SHA-256 checked)" else ")"), Outcome_Of (Result));

                  when W.Remove =>
                     Remote_Files.Remove (Item.Where, Name, Result);

                  when W.Build_Start =>
                     declare
                        Job : Unsigned_32;
                     begin
                        Remote_Jobs.Start (Name, Job, Result);
                        if Result = W.OK then
                           W.Put_U32 (Reply, 1, Job);
                           Length := W.Job_Bytes;
                        end if;
                        Note (Item.Op, Item.Where,
                              Name & (if Result = W.OK then " (job" & Job'Image & ")" else ""), Outcome_Of (Result));
                     end;

                  when W.Build_Poll =>
                     declare
                        State : W.Job_State;
                        Code : Unsigned_32;
                        Total, First_Kept : Unsigned_64;
                        Fixed : constant := 1 + 4 + 8 + 8;
                        Output_Length : Natural;
                     begin
                        Remote_Jobs.Poll (Item.Job, Item.Offset, State, Code, Total, First_Kept,
                                          Reply (Fixed + 1 .. Reply'Last), Output_Length);
                        Reply (1) := W.Job_State'Enum_Rep (State);
                        W.Put_U32 (Reply, 2, Code);
                        W.Put_U64 (Reply, 6, Total);
                        W.Put_U64 (Reply, 14, First_Kept);
                        Length := Fixed + Output_Length;
                        Result := (if State = W.Unknown_Job then W.Not_Found else W.OK);
                     end;

                  when W.Build_Cancel =>
                     declare
                        State : W.Job_State;
                     begin
                        Remote_Jobs.Cancel (Item.Job, State);
                        Reply (1) := W.Job_State'Enum_Rep (State);
                        Length := 1;
                        Result := (if State = W.Unknown_Job then W.Not_Found else W.OK);
                        Note (Item.Op, Item.Where, "job" & Item.Job'Image, Outcome_Of (Result));
                     end;

                  when W.Capture =>
                     --  One frame as a PNG in the Captures place; the host
                     --  then reads it with Get (chunks, SHA-256 checked).
                     declare
                        Outcome : W.Capture_Result;
                        Width, Height : Natural;
                        Pixels : System.Address;
                        Size : Unsigned_64 := 0;
                        Hash : W.Digest := [others => 0];
                        Saved : W.Status;
                        Shot : constant String := W.Capture_Name (Item.Output);
                        Whole : constant Boolean := Item.Area_Width = 0 and then Item.Area_Height = 0
                          and then Item.Area_X = 0 and then Item.Area_Y = 0;
                        Argument : constant String :=
                          "output" & Item.Output'Image &
                          (if Whole then "" else " area " & Decimal (Unsigned_64 (Item.Area_X)) & "," &
                             Decimal (Unsigned_64 (Item.Area_Y)) & " " & Decimal (Unsigned_64 (Item.Area_Width)) &
                             "x" & Decimal (Unsigned_64 (Item.Area_Height)));
                     begin
                        Remote_Capture.Take
                          (Item.Output, (Item.Area_X, Item.Area_Y, Item.Area_Width, Item.Area_Height),
                           Outcome, Width, Height, Pixels);
                        if Outcome = W.Captured then
                           Remote_Capture.Save_PNG (Shot, Width, Height, Pixels, Size, Hash, Saved);
                           if Saved /= W.OK then
                              Outcome := W.Capture_Failed;
                           end if;
                        end if;
                        Remote_Capture.Note
                          (Argument & (if Outcome = W.Captured
                                       then " " & Decimal (Unsigned_64 (Width)) & "x" & Decimal (Unsigned_64 (Height)) &
                                            " -> captures/" & Shot & " (" & Decimal (Size) & " bytes)"
                                       else ""),
                           Outcome);
                        Reply (1) := W.Capture_Result'Enum_Rep (Outcome);
                        Length := 1;
                        if Outcome = W.Captured then
                           W.Put_U32 (Reply, 2, Unsigned_32 (Width));
                           W.Put_U32 (Reply, 6, Unsigned_32 (Height));
                           W.Put_U64 (Reply, 10, Size);
                           for I in W.Digest_Index loop
                              Reply (18 + I - 1) := Hash (I);
                           end loop;
                           Put_Text (Shot, W.Capture_Fixed_Bytes + 1, Length);
                           Length := W.Capture_Fixed_Bytes + Length;
                        end if;
                     end;

                  when W.App_Replace | W.App_Rollback | W.App_Status =>
                     --  An app built here swapped for its running copy
                     --  (Remote_Apps); procmgr asks the Desktop's switch.
                     declare
                        Done : Remote_Apps.Report;
                        App : constant String :=
                          (if Item.Op = W.App_Replace then W.App_Of_Product (Name) else Name);
                     begin
                        case Item.Op is
                           when W.App_Replace => Remote_Apps.Replace (Name, Done, Result);
                           when W.App_Rollback => Remote_Apps.Rollback (Name, Done, Result);
                           when others => Remote_Apps.Query (Name, Done, Result);
                        end case;
                        if Result = W.OK then
                           Remote_Apps.Encode (Done, Reply);
                           Length := W.App_Response_Bytes;
                        end if;
                        Note (Item.Op, Item.Where,
                              (if Result = W.OK then Remote_Apps.Image (App, Done)
                               else App & " (" & Status_Name (Result) & ")"),
                              (if Result /= W.OK then Outcome_Of (Result)
                               else (case Done.Result is
                                        when W.Replaced | W.Rolled_Back | W.Reported => Remote_Activity.OK,
                                        when W.Switch_Off | W.No_Previous => Remote_Activity.Refused,
                                        when W.Start_Failed | W.Stop_Failed => Remote_Activity.Failed)));
                        --  The activity entry is cut to its width; procmgr's
                        --  reason is the line that matters, whole.
                        if Result = W.OK and then W."=" (Done.Result, W.Start_Failed) then
                           Log ("app " & App & " not started: " & Remote_Apps.Image (App, Done));
                        end if;
                     end;

                  when W.System_Activate | W.System_Rollback =>
                     --  A new system generation (a service's pin changed)
                     --  activated, or the one before (Remote_Generations);
                     --  procmgr switches the service and asks the Desktop's
                     --  switch.
                     declare
                        Done : Remote_Generations.Report;
                        Service : String (1 .. (if Item.Op = W.System_Activate then Item.Data_Length else 0));
                     begin
                        for I in Service'Range loop
                           Service (I) := Character'Val (Data (Item.Data_First + I - 1));
                        end loop;
                        if Item.Op = W.System_Activate then
                           Remote_Generations.Activate (Name, Service, Item.Grace, Item.Health, Done, Result);
                        else
                           Remote_Generations.Rollback (Item.Grace, Item.Health, Done, Result);
                        end if;
                        if Result = W.OK then
                           Remote_Generations.Encode (Done, Reply);
                           Length := W.Generation_Response_Bytes;
                        end if;
                        Note (Item.Op, Item.Where,
                              (if Result = W.OK then Remote_Generations.Image (Done)
                               else (if Service'Length > 0 then Service & " " else "") &
                                    "(" & Status_Name (Result) & ")"),
                              (if Result /= W.OK then Outcome_Of (Result)
                               else (case Done.Result is
                                        when W.Activated | W.Unchanged | W.Pending_Boot => Remote_Activity.OK,
                                        when W.Refused | W.No_Previous_Generation | W.Too_Many_Changes =>
                                          Remote_Activity.Refused,
                                        when W.Rolled_Back_Generation | W.Stop_Failed_Generation
                                           | W.Rollback_Failed => Remote_Activity.Failed)));
                     end;

                  when W.System_Generations =>
                     Remote_Generations.List (Reply, Length, Result);
                     Note (Item.Op, Item.Where, "", Outcome_Of (Result));
               end case;
            end;
         end;
         --  File operations, once each: a download at its first chunk, an
         --  upload when it is committed (above), or a chunk that failed.
         if Item.Op in W.List | W.Stat | W.Remove
           or else (Item.Op = W.Get and then (Item.Offset = 0 or else Result /= W.OK))
           or else (Item.Op = W.Put and then Result /= W.OK)
         then
            Note (Item.Op, Item.Where, Path_Of (Item.Where, Item.Name (1 .. Item.Name_Last)), Outcome_Of (Result));
         end if;
         if Result /= W.OK then
            Length := (if Item.Op = W.Build_Poll then Length else 0);
         end if;
         Respond (Result, Length);
      end loop;
   end Serve;

   Port : Unsigned_16;
   Changed : Boolean;
   Next_Refresh : Unsigned_64 := 0;
   Next_Show_Poll : Unsigned_64 := 0;
   Shown : Boolean;
   TLS_Ready : Boolean := False;
   TLS_Fatal : Boolean := False;
   Standby_Mode : Boolean := False;
   Transport_Up : Boolean := False;

   procedure Activate_Listener (OK_Out : out Boolean) is
   begin
      OK_Out := False;
      Port := LAN_Port;
      if P.work.Length = 0 or else P.work.Length > Remote_Files.Maximum_Root_Bytes then
         Log ("the work root parameter is empty or too long; not listening");
         return;
      end if;
      Remote_Pairing.Generate (OK);
      if not OK then
         Log ("the CPU gave no random words for a pairing token; not listening");
         return;
      end if;
      Remote_Files.Initialize (P.work.Data (1 .. P.work.Length), OK);
      if not OK then
         Log ("the work places under " & P.work.Data (1 .. P.work.Length) & " could not be made; not listening");
         return;
      end if;
      Remote_Jobs.Initialize (P.work.Data (1 .. P.work.Length));
      Remote_Apps.Initialize (P.work.Data (1 .. P.work.Length));
      Remote_Transport.Initialize (OK);
      if not OK then
         Log ("no network authority (the startup entry needs (network approve-declared)); not listening");
         return;
      end if;
      Transport_Up := True;
      if TLS_Ready then
         Log ("TLS 1.3 mTLS active on port" & Port'Image &
              " (Compositor Consent Card enforced); grants: " & Grant_Names);
      else
         Log ("DEVELOPMENT PLAINTEXT on the LAN, port" & Port'Image & "; grants: " & Grant_Names);
      end if;
      Remote_Transport.Refresh (Port, Changed);
      Next_Refresh := After (if Remote_Transport.Listening = 0 then Address_Wait_Ms else Address_Refresh_Ms);
      if not Remote_TLS.Is_Enabled then
         Remote_Pairing.Show
           ((if P.display = Parameters.Window then Remote_Pairing.Window else Remote_Pairing.Test_Console),
            Addresses, Grant_Names, Shown);
         if not Shown then
            Log ("the pairing code could not be shown (no desktop?); not listening");
            Remote_Transport.Close;
            Transport_Up := False;
            return;
         end if;
      else
         Log ("TLS 1.3 mTLS listener ready (no plaintext pairing code)");
      end if;
      Remote_Capture.Announce (Remote_Capture.Listening, "");
      Bridge_Workloads.Reconcile_On_Boot;
      Log (Remote_Development.Summary);
      Log ("ready");
      OK_Out := True;
   end Activate_Listener;

   procedure Init_Remote (Init_OK : out Boolean) is
   begin
      Init_OK := False;
      Remote_Host.Initialize (OK);
      if not OK then
         Log ("the CCL environment did not start; not listening");
         return;
      end if;
      Remote_TLS.Initialize (TLS_Ready, TLS_Fatal);
      if TLS_Fatal then
         Log ("mTLS credentials failed to initialize; refusing to listen in plaintext");
         return;
      end if;
      if P.listen = Parameters.Off and then not TLS_Ready then
         if P.display = Parameters.Window and then Remote_Capture.Available then
            Log ("standby (waiting for Apps -> Development -> Remote Access)");
            Standby_Mode := True;
            Init_OK := True;
            return;
         else
            Log ("off (launch parameter listen => Remote_Listen.Off)");
            return;
         end if;
      end if;
      Activate_Listener (Init_OK);
   end Init_Remote;

   procedure Step_Remote
     (Now_Tick : CuBit.Foundation.Milliseconds;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Now_Tick);
      Act_OK : Boolean := False;
   begin
      if Standby_Mode then
         if Remote_Capture.Poll_Show_Requested then
            Log ("activated from Apps -> Development -> Remote Access");
            Standby_Mode := False;
            Activate_Listener (Act_OK);
            if not Act_OK then
               Done := True;
            end if;
         end if;
         return;
      end if;

      if Now >= Next_Refresh then
         Remote_Transport.Refresh (Port, Changed);
         if Changed then
            Log ("listening on " & Addresses);
            Remote_Pairing.Update (Addresses);
         end if;
         Next_Refresh := After (if Remote_Transport.Listening = 0 then Address_Wait_Ms else Address_Refresh_Ms);
      end if;
      Remote_Jobs.Pump;
      Bridge_Workloads.Pump;
      Bridge_Telemetry.Tick;
      Remote_Pairing.Service;
      if P.display = Parameters.Window and then not Remote_Pairing.Window_Open
        and then Remote_Capture.Available and then Now >= Next_Show_Poll
      then
         Next_Show_Poll := After (Show_Poll_Ms);
         if Remote_Capture.Poll_Show_Requested then
            Remote_Pairing.Reopen (Addresses, Grant_Names);
         end if;
      end if;
      Remote_Transport.Accept_Connection
        (Unsigned_64'Min
           (Next_Refresh,
            (if Remote_Jobs.Running then After (Job_Drain_Ms)
             elsif Remote_Pairing.Window_Open then After (Window_Poll_Ms)
             elsif P.display = Parameters.Window and then Remote_Capture.Available then After (Show_Poll_Ms)
             else After (Show_Poll_Ms))),
         OK);
      if OK then
         Serve;
         Remote_TLS.Close_Connection;
      end if;
   end Step_Remote;

   function Remote_Deadline
     (Now_Tick : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      use type CuBit.Foundation.Milliseconds;
   begin
      if Standby_Mode then
         return Now_Tick + Show_Poll_Ms;
      end if;
      return Now_Tick;
   end Remote_Deadline;

   procedure Quiesce_Remote is
   begin
      if Transport_Up then
         Remote_Transport.Close;
         Transport_Up := False;
      end if;
   end Quiesce_Remote;

   package Remote_App is new CuBit.Foundation.App
     (Init          => Init_Remote,
      Step          => Step_Remote,
      Next_Deadline => Remote_Deadline,
      Quiesce       => Quiesce_Remote);
begin
   Remote_App.Run;
end Main;
