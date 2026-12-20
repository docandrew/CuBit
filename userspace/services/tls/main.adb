pragma Ada_2022;
with CuBit.Console_Route;
with CuBit.Log;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with Startup;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Net_Channels;
with CuBit.Settings;
with CuBit.Filesystems;
with CuBit.Memory_Loans;
with CuBit.TLS_Protocol; use CuBit.TLS_Protocol;
with CuBit.TLS_Scopes;
with CuBit.Secret_Egress_Protocol;
with CuBit.Secure_Zero;
with Secret_Egress_Splice;
with SPARKNaCl; use SPARKNaCl;
with SPARKTLS; use SPARKTLS;
with SPARKTLS.Client;
with SPARKTLS.Cert_Verify;
with SPARKTLS.RBG;
with X509;
with TLS_Clock;
with Client_Scopes;
with Memory_Object_ABI;
with Domain_Identities;
with SPARKTLSCrypto.Hashing.SHA384;
with Service_Handoff_ABI;
with Net_Handoff_ABI;
with CuBit.Monotonic;

--  tls.svc: TLS client service. Applications ask for a TLS stream to a host
--  name; the service checks the caller's (tls-scope ...) authority, connects
--  through netstack, runs a SPARKTLS client session with WebPKI validation
--  against the system trust store, and relays plaintext. Session keys never
--  leave this process. Single-threaded event loop: client requests, async
--  netstack completions and deadlines.
procedure Main is
   use type System.Address;

   Net_Service : constant CuBit.Handles.Endpoint := Startup.Tcp;
   FS_Service : constant CuBit.Handles.Endpoint := Startup.Filesystem;
   use type CuBit.Handles.Reply;

   package Streams renames CuBit.Net_Channels;
   package HIPC renames CuBit.Handles.IPC;
   package N renames CuBit.Handles.Notifications;

   Handshake_Timeout_MS : constant := 20_000;

   --  One 64-bit arena notification word holds up to 64 concurrent TLS
   --  channels. Only in-flight handshakes hold a heavy Handshake_Pool slot;
   --  established connections recycle their handshake slot immediately.
   Maximum_Channels   : constant := 64;
   Maximum_Handshakes : constant := 16;
   subtype Channel_Index is Natural range 0 .. Maximum_Channels - 1;

   --  Per-channel netstack stream: ciphertext out and in go through its
   --  rings with no IPC per record. The receive ring holds more than one
   --  maximum TLS record (16 KiB plus overhead).
   Send_Ring_Bytes : constant := 16_384;
   Receive_Ring_Bytes : constant := 32_768;

   --  Closed: the connection ended (peer close, error or timeout) but the
   --  client still holds the channel ID. Buffered plaintext can still be
   --  read, then EOF or the error; SHUT frees the channel.
   type Phase_Kind is
     (Free, Connecting, Handshaking, Established, Failed, Closed);

   type Channel is record
      Phase : Phase_Kind := Free;
      Id : Unsigned_64 := 0;
      Owner : Process_ID := No_Process;
      --  The client's transfer buffer, mapped for the channel's lifetime.
      Client_Mem : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Client_Address : System.Address := System.Null_Address;
      Client_Bytes : Natural := 0;
      Client_Waker : N.Waker := N.No_Waker;
      Name : String (1 .. CuBit.TLS_Scopes.Maximum_Name);
      Name_Length : CuBit.TLS_Scopes.Name_Length := 0;
      Port : Unsigned_16 := 0;
      Bytes_Tx : Unsigned_64 := 0;
      Auth_Splice_Used : Boolean := False;
      --  Our stream lent to netstack (its grant stays with the slot).
      Net : Streams.Stream;
      --  Waiting on netstack for received ciphertext or send ring room.
      Blocked : Boolean := False;
      Deadline : Unsigned_64 := Unsigned_64'Last;
      --  Deferred client replies, saved into per-channel reply slots.
      Open_Waiting : Boolean := False;
      Read_Waiting : Boolean := False;
      Read_Offset, Read_Max : Natural := 0;
      Read_Deadline : Unsigned_64 := Unsigned_64'Last;
      --  Decrypted data not yet delivered to the client.
      Plain_Length, Plain_Position : Natural := 0;
      Peer_Closed : Boolean := False;
      Error : Failure := Service_Failure;
   end record;

   Channels : array (Channel_Index) of Channel;
   type Session_Array is array (Channel_Index) of Client_Session;
   type Session_Array_Access is access Session_Array;
   Sessions_Ptr : constant Session_Array_Access := new Session_Array;
   Sessions : Session_Array renames Sessions_Ptr.all;
   --  SPARKTLS keeps each in-flight handshake's working state (about 180 KB:
   --  reassembly, peer chain, stapled OCSP, RecordFlux arena) in a slot of
   --  this pool. Once a handshake finishes, SPARKTLS releases the slot for
   --  the next connecting channel, so Maximum_Handshakes < Maximum_Channels.
   type Handshake_Pool_Access is access SPARKTLS.Handshake_Pool;
   Handshakes : constant Handshake_Pool_Access :=
     new SPARKTLS.Handshake_Pool (Size => Maximum_Handshakes);
   type Plain_Array is array (Channel_Index) of Byte_Seq (0 .. 16_383);
   type Plain_Array_Access is access Plain_Array;
   Plain_Ptr : constant Plain_Array_Access := new Plain_Array;
   Plain : Plain_Array renames Plain_Ptr.all;
   Next_Id : Unsigned_64 := 1;
   Scopes : Client_Scopes.Table;
   Roots : aliased Trust_Store;
   Loaded_Root_Count : Unsigned_32 := 0;

   --  Static name overrides from the tls.hosts setting ("name=a.b.c.d ...").
   Maximum_Hosts : constant := 8;
   type Host_Entry is record
      Name : String (1 .. CuBit.TLS_Scopes.Maximum_Name);
      Name_Length : Natural := 0;
      Address : String (1 .. 15);
      Address_Length : Natural := 0;
   end record;
   Hosts : array (1 .. Maximum_Hosts) of Host_Entry;
   Host_Count : Natural := 0;

   --  Requests answered later: each channel's waiting open and read, and
   --  the request of a handler that calls out first (a synchronous call to
   --  netstack must not answer for it). The client being served answers
   --  directly (Client_Now).
   Held_Reply : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Open_Replies, Read_Replies : array (Channel_Index) of CuBit.Handles.Reply :=
     [others => CuBit.Handles.No_Reply];
   Client_Now : Process_ID := No_Process;

   --  Set a request aside to answer later; False when the kernel refused.
   function Save (Into : out CuBit.Handles.Reply) return Boolean is
      Saved : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
   begin
      Into := (if Saved.Saved then Saved.Handle else CuBit.Handles.No_Reply);
      return Saved.Saved;
   end Save;

   procedure Wake_Client (I : Channel_Index) is
      Ignore : Unsigned_64;
   begin
      if N.Valid (Channels (I).Client_Waker) then
         Ignore := N.Wake (Channels (I).Client_Waker);
      end if;
   end Wake_Client;

   --  Answer a saved request (used up) ...
   procedure Send_Reply
     (Saved : in out CuBit.Handles.Reply; Label : Unsigned_32; Length : Unsigned_8;
      W0 : Unsigned_64 := 0; W1 : Unsigned_64 := 0)
   is
      Ignore : Unsigned_64;
   begin
      Ignore := replyCap
        (Saved,
         (tag => (label => Label, length => Length, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words => [W0, W1, 0, 0], senderDomain => <>));
      Saved := CuBit.Handles.No_Reply;
   end Send_Reply;

   --  ... or the request being served.
   procedure Send_Current
     (Label : Unsigned_32; Length : Unsigned_8;
      W0 : Unsigned_64 := 0; W1 : Unsigned_64 := 0)
   is
      Ignore : Unsigned_64;
   begin
      Ignore := reply
        (Client_Now,
         (tag => (label => Label, length => Length, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words => [W0, W1, 0, 0], senderDomain => <>));
   end Send_Current;

   procedure Fail_Request (Code : Failure; Saved : in out CuBit.Handles.Reply) is
   begin
      Send_Reply (Saved, Reply_Error, 1, Unsigned_64 (Failure'Enum_Rep (Code)));
   end Fail_Request;

   procedure Fail_Request (Code : Failure) is
   begin
      Send_Current (Reply_Error, 1, Unsigned_64 (Failure'Enum_Rep (Code)));
   end Fail_Request;

   function Map_Error (Code : Error_Code) return Failure is
     (case Code is
         when Certificate_Expired => Certificate_Expired,
         when Bad_Certificate | Certificate_Unknown | Certificate_Verify_Failed =>
            Certificate_Untrusted,
         when Certificate_Revoked | Bad_Certificate_Status_Response |
              Certificate_Required => Certificate_Rejected,
         when Entropy_Failure | Internal_Error | Insufficient_Buffer |
              Bad_Configuration | No_Free_Sessions => Service_Failure,
         when others => Protocol_Alert);

   ---------------------------------------------------------------------------
   --  Channel teardown, in two steps. Retire ends the connection: it
   --  completes a waiting open or read, drops the session and closes the
   --  netstack channel. A channel whose ID the client already holds stays,
   --  Closed, until the client's SHUT calls Free, so a peer close never
   --  makes a client's channel ID disappear under it.
   ---------------------------------------------------------------------------
   procedure Free (I : Channel_Index) is
      C : Channel renames Channels (I);
      Closed : Boolean;
   begin
      if CuBit.Handles.Memory_Objects.Valid (C.Client_Mem) then
         CuBit.Memory_Loans.Close_Mapped (C.Client_Mem);
      end if;
      if N.Valid (C.Client_Waker) then
         Closed := N.Close (C.Client_Waker);
         pragma Unreferenced (Closed);
         C.Client_Waker := N.No_Waker;
      end if;
      Plain (I) := [others => 0];
      --  Keep the netstack stream and its grant for reuse by this slot.
      C := (Net => C.Net, others => <>);
   end Free;

   procedure Retire (I : Channel_Index; Code : Failure) is
      C : Channel renames Channels (I);
      Client_Holds_Id : constant Boolean := not C.Open_Waiting;
   begin
      if C.Open_Waiting then
         C.Open_Waiting := False;
         Fail_Request (Code, Open_Replies (I));
      end if;
      if C.Read_Waiting and then C.Plain_Position >= C.Plain_Length then
         C.Read_Waiting := False;
         if Code = Peer_Closed then
            Send_Reply (Read_Replies (I), Reply_EOF, 0);
         else
            Fail_Request (Code, Read_Replies (I));
         end if;
      end if;
      Drop (Sessions (I), Handshakes.all);
      --  Synchronous shut: netstack takes what the send ring holds (a
      --  close_notify), sends FIN and releases its acquisition of our grant.
      Streams.Close (C.Net, Net_Service);
      C.Blocked := False;
      C.Error := Code;
      C.Deadline := Unsigned_64'Last;
      if Client_Holds_Id then
         C.Phase := Closed;
         Wake_Client (I);
      else
         Free (I);
      end if;
   end Retire;


   --  Serve a waiting client read from buffered plaintext.
   procedure Serve_Read (I : Channel_Index) is
      C : Channel renames Channels (I);
      Count : Natural;
   begin
      if not C.Read_Waiting or else C.Plain_Position >= C.Plain_Length then
         return;
      end if;
      Count := Natural'Min (C.Read_Max, C.Plain_Length - C.Plain_Position);
      declare
         Target : Byte_Seq (0 .. N32 (Count) - 1) with Import,
           Address => C.Client_Address + Storage_Offset (C.Read_Offset);
      begin
         Target := Plain (I) (N32 (C.Plain_Position) ..
                              N32 (C.Plain_Position + Count) - 1);
      end;
      C.Plain_Position := C.Plain_Position + Count;
      C.Read_Waiting := False;
      Send_Reply (Read_Replies (I), Reply_OK, 1, Unsigned_64 (Count));
   end Serve_Read;

   ---------------------------------------------------------------------------
   --  Drive: run the SPARKTLS state machine until it needs the network or
   --  the client. At most one netstack operation is outstanding per channel.
   ---------------------------------------------------------------------------

   --  The stream's status as a failure (after its last received byte).
   function Stream_Failure (I : Channel_Index) return Failure is
     (case Streams.Status (Channels (I).Net) is
         when Streams.Layout.Status_Peer_Finished => Peer_Closed,
         when Streams.Layout.Status_Timed_Out => Timeout,
         when others => Connect_Failed);

   procedure Drive (I : Channel_Index) is
      C : Channel renames Channels (I);
      Result : Action;
      Count, Fed : N32;
      Area : System.Address;
      Room : Natural;
   begin
      C.Blocked := False;
      while C.Phase in Handshaking | Established loop
         --  Decrypted data must be read before the session advances again,
         --  or the next record overwrites it. While our buffer still holds
         --  undelivered plaintext, wait for the client instead.
         if Has_Plaintext (Sessions (I)) then
            exit when C.Plain_Position < C.Plain_Length;
            Read_Plaintext (Sessions (I), Plain (I), Count);
            C.Plain_Length := Natural (Count);
            C.Plain_Position := 0;
            Serve_Read (I);
            if C.Plain_Position < C.Plain_Length then
               Wake_Client (I);
            end if;
         end if;
         SPARKTLS.Client.Advance (Sessions (I), Handshakes.all, Result);
         case Result is
            when OK =>
               null;
            when Has_Output =>
               --  Encrypt straight into the send ring.
               Streams.Writable (C.Net, Area, Room);
               if Room = 0 and then not Streams.Failed (C.Net) then
                  Streams.Want (C.Net, Streams.Layout.Want_Writable);
                  Streams.Writable (C.Net, Area, Room);
               end if;
               if Streams.Failed (C.Net) then
                  C.Error := Stream_Failure (I);
                  C.Phase := Failed;
               elsif Room = 0 then
                  C.Blocked := True;
                  exit;
               else
                  declare
                     Out_Area : Byte_Seq (0 .. N32 (Room) - 1)
                       with Import, Address => Area;
                  begin
                     Drain_Ciphertext (Sessions (I), Out_Area, Count);
                  end;
                  Streams.Commit (C.Net, Natural (Count));
               end if;
            when Need_Input =>
               --  Feed received ciphertext straight from the receive ring.
               Streams.Readable (C.Net, Area, Room);
               if Room = 0 and then not Streams.Final (C.Net) and then
                 (C.Phase = Handshaking or else
                  ((C.Read_Waiting or else N.Valid (C.Client_Waker))
                   and then C.Plain_Position >= C.Plain_Length))
               then
                  --  Someone needs the data: the handshake, or a client
                  --  read (or async waker client) with nothing buffered.
                  Streams.Want (C.Net, Streams.Layout.Want_Readable);
                  Streams.Readable (C.Net, Area, Room);
                  if Room = 0 and then not Streams.Final (C.Net) then
                     C.Blocked := True;
                     exit;
                  end if;
               end if;
               if Room > 0 then
                  declare
                     Chunk : Byte_Seq (0 .. N32 (Room) - 1)
                       with Import, Address => Area;
                  begin
                     Feed_Ciphertext (Sessions (I), Chunk, Fed);
                  end;
                  if Fed = 0 then
                     --  The session asked for input, so it has processed
                     --  what it holds; taking nothing means a record
                     --  exceeds its buffer.
                     CuBit.Log.Warning ("tls: channel" & C.Id'Image &
                                 " failed: record exceeds input buffer");
                     C.Error := Protocol_Alert;
                     C.Phase := Failed;
                     exit;
                  end if;
                  Streams.Consume (C.Net, Natural (Fed));
               elsif Streams.Final (C.Net) then
                  C.Error := Stream_Failure (I);
                  C.Peer_Closed := C.Error = Peer_Closed;
                  C.Phase := Failed;
               else
                  exit;
               end if;
            when Handshake_Done =>
               C.Phase := Established;
               C.Deadline := Unsigned_64'Last;
               if C.Open_Waiting then
                  C.Open_Waiting := False;
                  Send_Reply (Open_Replies (I), Reply_OK, 1, C.Id);
               else
                  Wake_Client (I);
               end if;
               CuBit.Log.Info ("tls: channel" & C.Id'Image & " established with " &
                           C.Name (1 .. C.Name_Length));
            when Plaintext_Ready =>
               exit when C.Plain_Position < C.Plain_Length;
               Read_Plaintext (Sessions (I), Plain (I), Count);
               C.Plain_Length := Natural (Count);
               C.Plain_Position := 0;
               Serve_Read (I);
               if C.Plain_Position < C.Plain_Length then
                  Wake_Client (I);
               end if;
            when Error_Alert =>
               C.Error := Map_Error (Last_Error (Sessions (I)));
               CuBit.Log.Warning ("tls: channel" & C.Id'Image & " failed: " &
                           Name (C.Error));
               C.Phase := Failed;
            when Shutdown =>
               C.Peer_Closed := True;
               C.Error := Peer_Closed;
               C.Phase := Failed;
         end case;
      end loop;
      if C.Phase = Failed then
         --  Remaining plaintext stays readable after Retire.
         Serve_Read (I);
         Retire (I, C.Error);
      end if;
   end Drive;

   ---------------------------------------------------------------------------
   --  Client operations.
   ---------------------------------------------------------------------------
   function Find (Owner : Process_ID; Id : Unsigned_64) return Integer is
   begin
      for I in Channel_Index loop
         if Channels (I).Phase /= Free and then Channels (I).Id = Id and then
           Channels (I).Owner = Owner
         then
            return I;
         end if;
      end loop;
      return -1;
   end Find;

   function Lookup_Host (Name : String; Address : out String; Length : out Natural)
     return Boolean is
   begin
      Address := [others => ' '];
      Length := 0;
      for H of Hosts (1 .. Host_Count) loop
         if H.Name_Length = Name'Length and then
           H.Name (1 .. H.Name_Length) = Name
         then
            Address (Address'First .. Address'First + H.Address_Length - 1) :=
              H.Address (1 .. H.Address_Length);
            Length := H.Address_Length;
            return True;
         end if;
      end loop;
      return False;
   end Lookup_Host;

   procedure Handle_Open (From : Process_ID; Request : Message) is
      Length : constant Natural := Natural (Request.tag.length);
      Size : constant Unsigned_64 := Request.words (1);
      Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 2);
      Async_Waker : N.Waker := N.No_Waker;
      Async_Mode : Boolean := False;
      Client_Mem : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Mem_Carried : HIPC.Carried;
      Has_Mem_Carried : Boolean := False;
      Address : System.Address := System.Null_Address;
      Mapped_Bytes : Unsigned_64 := 0;
      Acquired : Boolean := False;
      Free_Index : Integer := -1;
      Colon : Natural := 0;
      Port_Value : Natural := 0;
      Name : String (1 .. CuBit.TLS_Scopes.Maximum_Name);
      Name_Length : Natural := 0;
      Port : Unsigned_16;
      Target : String (1 .. 15);
      Target_Length : Natural;

      procedure Drop_Handles is
         Closed : Boolean;
         Ignored_C : HIPC.Close_Result;
         pragma Unreferenced (Ignored_C);
      begin
         if N.Valid (Async_Waker) then
            Closed := N.Close (Async_Waker);
            pragma Unreferenced (Closed);
            Async_Waker := N.No_Waker;
         end if;
         if Has_Mem_Carried then
            Ignored_C := HIPC.Close (Mem_Carried);
            Has_Mem_Carried := False;
         end if;
         if CuBit.Handles.Memory_Objects.Valid (Client_Mem) then
            CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         end if;
      end Drop_Handles;
   begin
      for K in 1 .. Offered.Count loop
         declare
            Carried : constant HIPC.Carried := HIPC.Carried_At (Offered, K);
            AW : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (Carried);
         begin
            if AW.OK and then not N.Valid (Async_Waker) then
               Async_Waker := AW.Value;
               Async_Mode := True;
            elsif not Has_Mem_Carried then
               Mem_Carried := Carried;
               Has_Mem_Carried := True;
            else
               declare
                  Ignored : constant HIPC.Close_Result := HIPC.Close (Carried);
                  pragma Unreferenced (Ignored);
               begin
                  null;
               end;
            end if;
         end;
      end loop;
      if Length = 0 or else Size not in 1 .. 1_048_576 or else
        Unsigned_64 (Length) > Size or else Request.words (2) /= 0
        or else not Has_Mem_Carried
      then
         Drop_Handles;
         Fail_Request (Malformed_Request);
         return;
      end if;
      Has_Mem_Carried := False;
      CuBit.Memory_Loans.Map_Carried
        (Mem_Carried, Size, Writable => True, Mem => Client_Mem, Base => Address,
         Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then
         Drop_Handles;
         Fail_Request (Malformed_Request);
         return;
      end if;
      declare
         Text : String (1 .. Length) with Import, Address => Address;
      begin
         for I in reverse Text'Range loop
            if Text (I) = ':' then Colon := I; exit; end if;
         end loop;
         if Colon in 2 .. Length - 1 and then Colon - 1 <= Name'Length and then
           Length - Colon <= 5
         then
            for C of Text (Colon + 1 .. Length) loop
               if C not in '0' .. '9' then Port_Value := 0; exit; end if;
               Port_Value := Port_Value * 10 + Character'Pos (C) - Character'Pos ('0');
            end loop;
            Name_Length := Colon - 1;
            for I in 1 .. Name_Length loop
               Name (I) := CuBit.TLS_Scopes.Lower (Text (I));
            end loop;
         end if;
      end;
      if Name_Length = 0 or else Port_Value not in 1 .. 65_535 or else
        not CuBit.TLS_Scopes.Valid_Name (Name (1 .. Name_Length))
      then
         Drop_Handles;
         Fail_Request (Malformed_Request);
         return;
      end if;
      Port := Unsigned_16 (Port_Value);
      if not Client_Scopes.Allows
        (Scopes, To_Word (From), Name (1 .. Name_Length), Port)
      then
         Drop_Handles;
         CuBit.Log.Warning ("tls: scope denied " & Name (1 .. Name_Length));
         Fail_Request (Scope_Denied);
         return;
      end if;
      --  Certificate validity depends on trustworthy time.
      if TLS_Clock.Now.Year = 0 then
         Drop_Handles;
         Fail_Request (Clock_Untrusted);
         return;
      end if;
      for I in Channel_Index loop
         if Channels (I).Phase = Free and then
           Channels (I).Net.Base /= System.Null_Address
         then
            Free_Index := I;
            exit;
         end if;
      end loop;
      if Free_Index < 0 or else (not Async_Mode and then not Save (Open_Replies (Free_Index))) then
         Drop_Handles;
         Fail_Request (Quota_Exceeded);
         return;
      end if;
      declare
         I : constant Channel_Index := Free_Index;
         C : Channel renames Channels (I);
         Scheme_Prefix : constant String := "@net:tcp:";
         Port_Image : constant String := Port'Image;
         Via_Address : constant Boolean := Lookup_Host
           (Name (1 .. Name_Length), Target, Target_Length);
         Host_Part : constant String :=
           (if Via_Address then Target (1 .. Target_Length)
            else Name (1 .. Name_Length));
         Scheme : constant String := Scheme_Prefix & Host_Part & ":" &
           Port_Image (Port_Image'First + 1 .. Port_Image'Last);
         Started : Boolean;
      begin
         C.Phase := Connecting;
         C.Id := Next_Id;
         Next_Id := Next_Id + 1;
         C.Owner := From;
         C.Client_Mem := Client_Mem;
         C.Client_Address := Address;
         C.Client_Bytes := Natural (Size);
         C.Client_Waker := Async_Waker;
         C.Name (1 .. Name_Length) := Name (1 .. Name_Length);
         C.Name_Length := Name_Length;
         C.Port := Port;
         C.Bytes_Tx := 0;
         C.Auth_Splice_Used := False;
         C.Open_Waiting := not Async_Mode;
         C.Deadline := CuBit.Monotonic.Milliseconds + Handshake_Timeout_MS;
         Sessions (I) := SPARKTLS.Client.Configure
           ((Server_Name => To_Name (Name (1 .. Name_Length)),
             Trust => Roots'Unchecked_Access,
             Get_Time => TLS_Clock.Now'Access,
             Verify_Mode => Mode_WebPKI,
             others => <>),
            Handshakes.all);
         if Async_Mode then
            --  Reply immediately with C.Id before calling netstack so our
            --  outgoing call never clobbers the current caller's reply.
            Send_Current (Reply_OK, 1, C.Id);
         end if;
         Streams.Reset (C.Net);
         Streams.Start_Open (C.Net, Net_Service, Scheme, Started);
         if not Started then
            Retire (I, Busy);
         end if;
      end;
   end Handle_Open;

   procedure Handle_Write (From : Process_ID; Request : Message) is
      Index : constant Integer := Find (From, Request.words (0));
      Offset : constant Unsigned_64 := Request.words (1);
      Length : constant Unsigned_64 := Request.words (2);
      Written : N32;
   begin
      if Index < 0 then
         Fail_Request (Unknown_Channel);
         return;
      end if;
      declare
         C : Channel renames Channels (Index);
      begin
         if C.Phase /= Established then
            Fail_Request (if C.Phase = Closed then C.Error else Busy);
         elsif Offset > Unsigned_64 (C.Client_Bytes) or else
           Length > Unsigned_64 (C.Client_Bytes) - Offset or else Length = 0
         then
            Fail_Request (Malformed_Request);
         else
            declare
               Data : constant Byte_Seq
                 (0 .. N32 (Unsigned_64'Min (Length, 16_384)) - 1)
                 with Import,
                 Address => C.Client_Address + Storage_Offset (Offset);
            begin
               Write_Plaintext (Sessions (Index), Data, Written);
            end;
            if Unsigned_64 (Written) <= Unsigned_64'Last - C.Bytes_Tx then
               C.Bytes_Tx := C.Bytes_Tx + Unsigned_64 (Written);
            else
               C.Bytes_Tx := Unsigned_64'Last;
            end if;
            Send_Current (Reply_OK, 1, Unsigned_64 (Written));
            Drive (Index);
         end if;
      end;
   end Handle_Write;

   --  SEC-029.2: Transport-agnostic push-only delegated secret egress handler.
   --  Accepts Write_Delegated_Secret_Operation strictly from System_Domain
   --  callers holding the kernel-badged Secret_Egress_Tag (secrets.svc).
   --  Delegates all ownership, one-shot burn, peer/port, pre-auth cap, and
   --  framing checks to the SPARK-proved Secret_Egress_Splice engine, writes
   --  the spliced command straight into SPARKTLS, and wipes all plaintext
   --  buffers via CuBit.Secure_Zero.
   procedure Handle_Write_Delegated_Secret (From : Process_ID; Request : Message) is
      package SEP renames CuBit.Secret_Egress_Protocol;
      package SES renames Secret_Egress_Splice;

      procedure Reply_Egress_Err (Code : SEP.Egress_Error) is
      begin
         Send_Current (SEP.Reply_Error, 1, Unsigned_64 (SEP.Egress_Error'Enum_Rep (Code)));
      end Reply_Egress_Err;

      Chan_ID    : constant Unsigned_64 := Request.words (0);
      Client_PID : constant Unsigned_64 := Request.words (1);
      Wire_Len   : constant Unsigned_64 := Request.words (2);
      Loan       : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Addr       : System.Address := System.Null_Address;
      Mapped     : Unsigned_64 := 0;
      Acquired   : Boolean := False;
      Wire       : SES.Wire_Buffer := [others => 0];
      Pkt        : SES.Decoded_Packet := SES.Empty_Packet;
      Dec_OK     : Boolean := False;
      Index      : Integer := -1;
      Chan_Peer  : SES.Peer_Buffer := [others => 0];
      Out_Buf    : SES.Splice_Buffer := [others => 0];
      Out_Len    : SES.Splice_Len_Type := 0;
      Splice_Err : SEP.Egress_Error := SEP.Err_Malformed;
      Splice_OK  : Boolean := False;
      Written    : N32 := 0;
   begin
      if Request.authorityTag /= SEP.Secret_Egress_Tag
        or else Domain_Identities."/=" (Request.senderDomain, Domain_Identities.System_Domain)
      then
         Reply_Egress_Err (SEP.Err_Unauthorized);
         return;
      end if;

      if Request.tag.label /= SEP.Write_Delegated_Secret_Operation
        or else Wire_Len /= Unsigned_64 (SEP.Wire_Total_Bytes)
        or else Request.words (3) /= 0
        or else Chan_ID = 0
        or else Client_PID = 0
      then
         Reply_Egress_Err (SEP.Err_Malformed);
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (From, Wire_Len, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => Acquired);
      if not Acquired then
         Reply_Egress_Err (SEP.Err_Malformed);
         return;
      end if;

      declare
         Src : SES.Wire_Buffer with Import, Address => Addr;
      begin
         Wire := Src;
      end;
      --  Immediately scrub the shared loan page and unmap before decoding.
      CuBit.Secure_Zero.Wipe_Span (Addr, SEP.Wire_Total_Bytes);
      CuBit.Memory_Loans.Close_Mapped (Loan);

      SES.Decode_Wire (Wire, Pkt, Dec_OK);
      CuBit.Secure_Zero.Wipe_Span (Wire'Address, Wire'Length);
      if not Dec_OK then
         CuBit.Secure_Zero.Wipe_Span (Pkt.Secret'Address, Pkt.Secret'Length);
         SES.Clear_Packet (Pkt);
         Reply_Egress_Err (SEP.Err_Bad_Framing);
         return;
      end if;

      for I in Channel_Index loop
         if Channels (I).Phase /= Free and then Channels (I).Id = Chan_ID then
            Index := I;
            exit;
         end if;
      end loop;

      if Index < 0 then
         CuBit.Secure_Zero.Wipe_Span (Pkt.Secret'Address, Pkt.Secret'Length);
         SES.Clear_Packet (Pkt);
         Reply_Egress_Err (SEP.Err_Unknown_Channel);
         return;
      end if;

      declare
         C : Channel renames Channels (Index);
         Peer_L : constant Natural := Natural'Min (C.Name_Length, SEP.Maximum_Peer_Bytes);
      begin
         if C.Name_Length > SEP.Maximum_Peer_Bytes then
            CuBit.Secure_Zero.Wipe_Span (Pkt.Secret'Address, Pkt.Secret'Length);
            SES.Clear_Packet (Pkt);
            Reply_Egress_Err (SEP.Err_Peer_Mismatch);
            return;
         end if;
         for K in 0 .. Peer_L - 1 loop
            Chan_Peer (K) := Unsigned_8 (Character'Pos (C.Name (K + 1)));
         end loop;

         SES.Authorize_And_Splice
           (Chan_Owner       => To_Word (C.Owner),
            Chan_Established => C.Phase = Established,
            Chan_Peer        => Chan_Peer,
            Chan_Peer_Len    => Peer_L,
            Chan_Port        => C.Port,
            Chan_Bytes_Tx    => C.Bytes_Tx,
            Auth_Splice_Used => C.Auth_Splice_Used,
            Client_PID       => Client_PID,
            Pkt              => Pkt,
            Output           => Out_Buf,
            Out_Len          => Out_Len,
            Status           => Splice_Err,
            OK               => Splice_OK);

         CuBit.Secure_Zero.Wipe_Span (Pkt.Secret'Address, Pkt.Secret'Length);
         CuBit.Secure_Zero.Wipe_Span (Pkt.Inner_Prefix'Address, Pkt.Inner_Prefix'Length);
         SES.Clear_Packet (Pkt);

         if not Splice_OK then
            CuBit.Secure_Zero.Wipe_Span (Out_Buf'Address, Out_Buf'Length);
            Reply_Egress_Err (Splice_Err);
            return;
         end if;

         declare
            Data : Byte_Seq (0 .. N32 (Out_Len) - 1)
              with Import, Address => Out_Buf'Address;
         begin
            Write_Plaintext (Sessions (Index), Data, Written);
         end;
         CuBit.Secure_Zero.Wipe_Span (Out_Buf'Address, Out_Buf'Length);

         if Natural (Written) /= Out_Len then
            Reply_Egress_Err (SEP.Err_Write_Failed);
            return;
         end if;

         if Unsigned_64 (Written) <= Unsigned_64'Last - C.Bytes_Tx then
            C.Bytes_Tx := C.Bytes_Tx + Unsigned_64 (Written);
         else
            C.Bytes_Tx := Unsigned_64'Last;
         end if;
         Drive (Index);
         Send_Current (SEP.Reply_OK, 1, Unsigned_64 (Written));
      end;
   end Handle_Write_Delegated_Secret;

   procedure Handle_Read (From : Process_ID; Request : Message) is
      Index : constant Integer := Find (From, Request.words (0));
      Offset : constant Unsigned_64 := Request.words (1);
      Max : constant Unsigned_64 := Request.words (2);
      Nonblocking : constant Boolean := Request.tag.length = 4 and then Request.words (3) = 0;
   begin
      if Index < 0 then
         Fail_Request (Unknown_Channel);
         return;
      end if;
      declare
         C : Channel renames Channels (Index);
      begin
         if C.Read_Waiting then
            Fail_Request (Busy);
         elsif Offset > Unsigned_64 (C.Client_Bytes) or else
           Max > Unsigned_64 (C.Client_Bytes) - Offset or else Max = 0 or else
           Request.tag.length not in 3 .. 4
         then
            Fail_Request (Malformed_Request);
         elsif C.Phase = Closed and then C.Plain_Position >= C.Plain_Length then
            if C.Error = Peer_Closed then
               Send_Current (Reply_EOF, 0);
            else
               Fail_Request (C.Error);
            end if;
         elsif C.Phase /= Established and then C.Phase /= Closed then
            Fail_Request (Busy);
         elsif Nonblocking then
            if C.Phase = Established and then C.Plain_Position >= C.Plain_Length then
               Drive (Index);
            end if;
            if C.Plain_Position < C.Plain_Length then
               declare
                  Count : constant Natural := Natural'Min (Natural (Max), C.Plain_Length - C.Plain_Position);
                  Target : Byte_Seq (0 .. N32 (Count) - 1) with Import,
                    Address => C.Client_Address + Storage_Offset (Offset);
               begin
                  Target := Plain (Index) (N32 (C.Plain_Position) ..
                                           N32 (C.Plain_Position + Count) - 1);
                  C.Plain_Position := C.Plain_Position + Count;
                  Send_Current (Reply_OK, 1, Unsigned_64 (Count));
               end;
               if C.Phase = Established then
                  Drive (Index);
               end if;
            elsif C.Phase = Closed then
               if C.Error = Peer_Closed then
                  Send_Current (Reply_EOF, 0);
               else
                  Fail_Request (C.Error);
               end if;
            else
               Send_Current (Reply_OK, 1, 0);
            end if;
         elsif not Save (Read_Replies (Index)) then
            Fail_Request (Service_Failure);
         else
            C.Read_Waiting := True;
            C.Read_Offset := Natural (Offset);
            C.Read_Max := Natural (Max);
            C.Read_Deadline :=
              (if Request.tag.length = 4 then Request.words (3) else Unsigned_64'Last);
            Serve_Read (Index);
            if C.Read_Waiting then
               Drive (Index);
            end if;
         end if;
      end;
   end Handle_Read;

   procedure Handle_Shut (From : Process_ID; Request : Message) is
      Index : constant Integer := Find (From, Request.words (0));
      Count : N32;
      Area : System.Address;
      Room : Natural;
   begin
      if Index < 0 then
         Fail_Request (Unknown_Channel);
         return;
      end if;
      if not Save (Held_Reply) then
         return;
      end if;
      declare
         C : Channel renames Channels (Index);
      begin
         --  Best-effort close_notify, sent synchronously before releasing.
         if C.Phase = Established and then
           not Write_Limit_Reached (Sessions (Index))
         then
            SPARKTLS.Client.Close_Notify (Sessions (Index));
            Streams.Writable (C.Net, Area, Room);
            if Room > 0 then
               declare
                  Out_Area : Byte_Seq (0 .. N32 (Room) - 1)
                    with Import, Address => Area;
               begin
                  Drain_Ciphertext (Sessions (Index), Out_Area, Count);
               end;
               Streams.Commit (C.Net, Natural (Count));
            end if;
         end if;
         if C.Phase /= Closed then
            Retire (Index, Peer_Closed);
         end if;
         Free (Index);
      end;
      Send_Reply (Held_Reply, Reply_OK, 0);
   end Handle_Shut;

   procedure Handle_Info (From : Process_ID; Request : Message) is
      Index : constant Integer := Find (From, Request.words (0));
   begin
      if Index < 0 then
         Fail_Request (Unknown_Channel);
         return;
      end if;
      case Channels (Index).Phase is
         when Established =>
            Send_Current (Reply_OK, 2,
               Unsigned_64 (TLS_Version'Pos (Get_Version (Sessions (Index)))),
               Unsigned_64 (Negotiated_Suite (Sessions (Index))));
         when Connecting | Handshaking =>
            Fail_Request (Busy);
         when Closed | Failed =>
            Fail_Request (Channels (Index).Error);
         when Free =>
            Fail_Request (Unknown_Channel);
      end case;
   end Handle_Info;

   ---------------------------------------------------------------------------
   --  Policy operations from procmgr.
   ---------------------------------------------------------------------------
   procedure Handle_Set_Scopes (From : Process_ID; Request : Message) is
      Client : constant Unsigned_64 := Request.words (0);
      Count : constant Unsigned_64 := Request.words (1);
      Policy_Mem : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Address : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired, Installed : Boolean;
      List : Client_Scopes.Scope_List;
   begin
      if Client = 0 or else Count not in 1 .. Maximum_Scopes_Per_Client then
         Fail_Request (Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, Count * Scope_Entry_Bytes, Writable => False,
         Mem => Policy_Mem, Base => Address, Mapped_Bytes => Mapped_Bytes,
         OK => Acquired);
      if not Acquired then
         Fail_Request (Malformed_Request);
         return;
      end if;
      declare
         Raw : array (0 .. Natural (Count) * Scope_Entry_Bytes - 1) of Unsigned_8
           with Import, Address => Address;
         Valid : Boolean := True;
      begin
         for E in 0 .. Natural (Count) - 1 loop
            declare
               Base : constant Natural := E * Scope_Entry_Bytes;
               Length : constant Natural := Natural (Raw (Base + 1));
               Text : String (1 .. 64);
            begin
               if Raw (Base) /= 1 or else Length not in 1 .. 64 then
                  Valid := False;
               else
                  for C in 1 .. Length loop
                     Text (C) := Character'Val (Raw (Base + 7 + C));
                  end loop;
                  CuBit.TLS_Scopes.Parse (Text (1 .. Length), List (E + 1), Valid);
               end if;
            end;
            exit when not Valid;
         end loop;
         CuBit.Memory_Loans.Close_Mapped (Policy_Mem);
         if not Valid then
            Fail_Request (Malformed_Request);
            return;
         end if;
      end;
      Client_Scopes.Install
        (Scopes, Client, List, Client_Scopes.Scope_Count (Count), Installed);
      if Installed then
         Send_Current (Reply_OK, 0);
      else
         Fail_Request (Quota_Exceeded);
      end if;
   end Handle_Set_Scopes;

   procedure Handle_Revoke (Request : Message) is
      Client : constant Unsigned_64 := Request.words (0);
   begin
      if Client = 0 then
         Fail_Request (Malformed_Request);
         return;
      end if;
      if not Save (Held_Reply) then
         return;
      end if;
      Client_Scopes.Revoke (Scopes, Client);
      for I in Channel_Index loop
         if Channels (I).Phase /= Free and then
           To_Word (Channels (I).Owner) = Client
         then
            Retire (I, Scope_Denied);
            if Channels (I).Phase = Closed then
               Free (I);
            end if;
         end if;
      end loop;
      Send_Reply (Held_Reply, Reply_OK, 0);
   end Handle_Revoke;

   ---------------------------------------------------------------------------
   --  Start-up: trust store, static hosts, buffers.
   ---------------------------------------------------------------------------
   --  Where the trust store may be, first found wins: the system volume,
   --  by alias (FS-033: whichever disk booted), then the optical live
   --  medium's own tree. Each has a read-only filesystem scope in the
   --  manifest.
   type Roots_Location is (System_Volume, Live_Medium);
   function Roots_Path (Location : Roots_Location) return String is
     (case Location is
         when System_Volume => "@system/tls/roots.der",
         when Live_Medium => "@cd:0/tls/roots.der");
   Roots_Capacity : constant := 262_144;

   function Load_Roots return Boolean is
      use CuBit.Filesystems;
      Loan : CuBit.Memory_Loans.Buffer;
      Granted, OK : Boolean;
      Msg : Message;
      Handle : File_Handle;
      Total : Natural := 0;
      Loaded : Natural;
   begin
      CuBit.Memory_Loans.Create_Mapped (Roots_Capacity / 4_096, Loan, Granted);
      if not Granted then
         return False;
      end if;
      OK := False;
      for Location in Roots_Location loop
         declare
            Candidate : constant String := Roots_Path (Location);
            Path      : String (1 .. Candidate'Length) with Import, Address => Loan.Base;
            Open_Info : Open_Reply;
         begin
            Path := Candidate;
            Msg := Open_Request (Candidate'Length, OPEN_READ_ONLY);
            Msg.tag := CuBit.Memory_Loans.Call_Lending
              (FS_Service, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
            Decode_Open_Reply (Msg.tag, Msg, Open_Info, OK);
            if OK then
               Handle := Open_Info.Handle;
               CuBit.Log.Info ("tls: trust store " & Candidate);
               exit;
            end if;
         end;
      end loop;
      if not OK then
         CuBit.Memory_Loans.Close (Loan);
         CuBit.Log.Warning ("tls: no trust store (tls/roots.der) on @nvme:0, @cd:0 or @ufs:0");
         return False;
      end if;
      declare
         Read_N  : Unsigned_64;
         Read_OK : Boolean;
      begin
         Msg := Read_At_Request (Handle, Roots_Capacity, 0);
         Msg.tag := CuBit.Memory_Loans.Call_Lending
           (FS_Service, Msg, Loan, Writable => True, Deadline => CuBit.Messages.Wait_Forever);
         Decode_Transfer_Reply (Msg.tag, Msg, Roots_Capacity, Read_N, Read_OK);
         if Read_OK then
            Total := Natural (Read_N);
         end if;
      end;
      Msg := Close_Request (Handle);
      Msg.tag := capCall (FS_Service, Msg, CuBit.Messages.Wait_Forever);
      if Total = 0 or else Total = Roots_Capacity then
         CuBit.Memory_Loans.Close (Loan);
         CuBit.Log.Warning ("tls: root bundle empty or larger than" &
                     Roots_Capacity'Image & " bytes");
         return False;
      end if;
      declare
         DER : X509.Byte_Seq (0 .. X509.N32 (Total) - 1)
           with Import, Address => Loan.Base;
      begin
         SPARKTLS.Cert_Verify.Load_Roots (Roots, DER, Loaded, OK);
      if OK then
         Loaded_Root_Count := Unsigned_32 (Loaded);
      end if;
      end;
      CuBit.Memory_Loans.Close (Loan);
      CuBit.Log.Info ("tls: loaded" & Loaded'Image & " trust anchors");
      return OK and then Loaded > 0;
   end Load_Roots;

   procedure Load_Hosts is
      use all type CuBit.Settings.Outcome;
      Stored : constant Startup.Settings.Tls_Hosts.Reading := Startup.Settings.Tls_Hosts.Read;
   begin
      if Stored.Kind /= Present or else Stored.Item.Length not in 1 .. 1_024 then
         return;
      end if;
      declare
         Text : constant String := CuBit.Settings.Image (Stored.Item);
         Length : constant Natural := Text'Length;
         Position : Natural := 1;
      begin
         while Position <= Length and then Host_Count < Maximum_Hosts loop
            while Position <= Length and then Text (Position) = ' ' loop
               Position := Position + 1;
            end loop;
            exit when Position > Length;
            declare
               Start : constant Natural := Position;
               Equals, Stop : Natural := 0;
            begin
               while Position <= Length and then Text (Position) /= ' ' loop
                  if Text (Position) = '=' and then Equals = 0 then
                     Equals := Position;
                  end if;
                  Position := Position + 1;
               end loop;
               Stop := Position - 1;
               if Equals > Start and then Equals < Stop and then
                 Equals - Start <= CuBit.TLS_Scopes.Maximum_Name and then
                 Stop - Equals <= 15 and then
                 CuBit.TLS_Scopes.Valid_Name (Text (Start .. Equals - 1)) and then
                 (for all C of Text (Equals + 1 .. Stop) => C in '0' .. '9' | '.')
               then
                  Host_Count := Host_Count + 1;
                  declare
                     H : Host_Entry renames Hosts (Host_Count);
                  begin
                     H.Name_Length := Equals - Start;
                     for I in 1 .. H.Name_Length loop
                        H.Name (I) := CuBit.TLS_Scopes.Lower (Text (Start + I - 1));
                     end loop;
                     H.Address_Length := Stop - Equals;
                     H.Address (1 .. H.Address_Length) := Text (Equals + 1 .. Stop);
                  end;
               else
                  CuBit.Log.Warning ("tls: ignoring malformed tls.hosts entry");
               end if;
            end;
         end loop;
      end;
   end Load_Hosts;

   Net_Arena : Streams.Arena;

   function Setup_Buffers return Boolean is
      Granted : Boolean;
   begin
      --  One arena lent to netstack; each channel keeps its own buffer.
      Streams.Create_Arena
        (Net_Arena, Net_Service,
         Send_Ring_Bytes, Receive_Ring_Bytes, Maximum_Channels, Granted);
      if not Granted then
         return False;
      end if;
      for I in Channel_Index loop
         Streams.Prepare (Channels (I).Net, Net_Arena, I, I, Net_Service);
      end loop;
      return True;
   end Setup_Buffers;

   function Next_Deadline return Unsigned_64 is
      Deadline : Unsigned_64 := Unsigned_64'Last;
   begin
      for C of Channels loop
         if C.Phase /= Free then
            Deadline := Unsigned_64'Min (Deadline, C.Deadline);
            if C.Read_Waiting then
               Deadline := Unsigned_64'Min (Deadline, C.Read_Deadline);
            end if;
         end if;
      end loop;
      return Deadline;
   end Next_Deadline;

   procedure Expire (Now : Unsigned_64) is
   begin
      for I in Channel_Index loop
         declare
            C : Channel renames Channels (I);
         begin
            if C.Phase in Connecting | Handshaking and then Now >= C.Deadline then
               Retire (I, Timeout);
            elsif C.Read_Waiting and then Now >= C.Read_Deadline then
               C.Read_Waiting := False;
               Fail_Request (Timeout, Read_Replies (I));
            end if;
         end;
      end loop;
   end Expire;

   Entropy_OK : Boolean;
   From : Process_ID;
   --  HOTSWAP-001.5: Stateful FIPS 140-3 tls.svc handoff (SHA-384 sealed).
   package SHA renames Service_Handoff_ABI;
   package NA  renames Net_Handoff_ABI;
   package MO  renames CuBit.Handles.Memory_Objects;

   Handoff_Phase   : SHA.Handoff_Phase := SHA.Phase_Running;
   Handoff_Gen     : Unsigned_64 := 0;
   Handoff_Capsule : MO.Memory := MO.No_Memory;
   Handoff_Exit    : Boolean := False;

   procedure Close_Handoff_Capsule (Revoke_Object : Boolean := True) is
      Ignore_Rev : Memory_Object_ABI.Outcome;
      Ignore_Cls : Boolean;
   begin
      if MO.Valid (Handoff_Capsule) then
         if Revoke_Object then
            Ignore_Rev := MO.Revoke (Handoff_Capsule);
         end if;
         Ignore_Cls := MO.Close (Handoff_Capsule);
         Handoff_Capsule := MO.No_Memory;
      end if;
   end Close_Handoff_Capsule;

   procedure Handle_Handoff (Sender : Process_ID; Req : Message) is
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome, Domain_Identities.Domain_Identity;
      Handoff_Reply_OK  : constant Unsigned_32 := 16#F000#;
      Handoff_Reply_Err : constant Unsigned_32 := 16#F001#;

      procedure Reply_H (OK : Boolean; W0 : Unsigned_64 := 0; W1 : Unsigned_64 := 0; W2 : Unsigned_64 := 0) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then Handoff_Reply_OK else Handoff_Reply_Err),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words := [0 => W0, 1 => W1, 2 => W2, 3 => 0];
         Ignore := reply (Sender, Ans);
      end Reply_H;
   begin
      if Sender = No_Process
        or else Domain_Identities."/=" (Req.senderDomain, Domain_Identities.System_Domain)
        or else Sender /= Registered_Driver (DRIVER_PROCMGR)
      then
         Reply_H (False);
         return;
      end if;

      if Req.tag.label = SHA.Op_Handoff_Export then
         declare
            Quiesced    : Boolean := False;
            Active_Conn : Unsigned_32 := 0;
            Off_Pol     : constant Natural := SHA.Header_Bytes + SHA.Section_Entry_Bytes;
            Total_Bytes : constant Natural := Off_Pol + NA.TLS_Policy_Bytes;
            Cap         : MO.Memory := MO.No_Memory;
            Map_Addr    : System.Address := System.Null_Address;
            MO_St       : Memory_Object_ABI.Outcome;
            Ignore_MO   : Memory_Object_ABI.Outcome;
            Ignore_Cl   : Boolean;
         begin
            if not SHA.Admits_Mutations (Handoff_Phase) then
               Reply_H (False);
               return;
            end if;
            SHA.Enter_Quiesced_Standby (Handoff_Phase, Quiesced);
            if not Quiesced then
               Reply_H (False);
               return;
            end if;
            Close_Handoff_Capsule (Revoke_Object => True);

            for I in Channel_Index loop
               if Channels (I).Phase /= Free then
                  Active_Conn := Active_Conn + 1;
               end if;
            end loop;

            MO_St := MO.Create (MO.Own_Process, 1, Writable => True, Item => Cap, Grant => True);
            if MO_St /= Memory_Object_ABI.Done then
               SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
               Reply_H (False);
               return;
            end if;
            MO_St := MO.Map (Cap, Writable => True, Address => Map_Addr);
            if MO_St /= Memory_Object_ABI.Done or else Map_Addr = System.Null_Address then
               Ignore_Cl := MO.Close (Cap);
               SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
               Reply_H (False);
               return;
            end if;

            declare
               Buf  : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr  : SHA.Capsule_Header :=
                 (Magic         => SHA.Capsule_Magic,
                  ABI_Major_Ver => SHA.ABI_Major,
                  ABI_Minor_Ver => SHA.ABI_Minor,
                  Service_Kind  => SHA.Service_TLS,
                  Digest_Alg    => SHA.Digest_Alg_SHA384,
                  Flags         => 0,
                  Generation    => Handoff_Gen + 1,
                  Total_Bytes   => Unsigned_64 (Total_Bytes),
                  Section_Count => 1,
                  Dir_Offset    => SHA.Header_Bytes,
                  Source_PID    => 0,
                  Timestamp_Ms  => CuBit.Monotonic.Milliseconds,
                  Digest        => SHA.Zero_Digest);
               Pol  : constant NA.TLS_Policy_State :=
                 (Policy_Flags       => NA.TLS_Flag_FIPS_Only or NA.TLS_Flag_MLKEM_Hybrid or NA.TLS_Flag_Strict_SNI,
                  Root_CA_Count      => Loaded_Root_Count,
                  Active_Scope_Count => 0,
                  Active_Conn_Count  => Active_Conn,
                  Bundle_Epoch       => Handoff_Gen + 1,
                  Bundle_SHA256      => [others => 0]);
               Copy : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig  : SPARKTLSCrypto.Hashing.SHA384.Digest;
            begin
               Buf := [others => 0];
               SHA.Encode_Section_Entry
                 (Buf, 0, (Kind => NA.Sec_TLS_Policy_State, Version => NA.Section_Version_V1, Flags => 0,
                           Offset => Unsigned_64 (Off_Pol), Length => Unsigned_64 (NA.TLS_Policy_Bytes)));
               NA.Encode_TLS_Policy (Buf, Off_Pol, Pol);
               SHA.Encode_Header (Buf, Hdr);
               for I in 0 .. Total_Bytes - 1 loop
                  Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
               end loop;
               SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
               for I in SHA.Digest_Index loop
                  Hdr.Digest (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
               end loop;
               SHA.Encode_Header (Buf, Hdr);
            end;

            Ignore_MO := MO.Unmap (Cap);
            Handoff_Capsule := Cap;
            Handoff_Gen := Handoff_Gen + 1;

            declare
               Rep : Message := NULL_MESSAGE;
               Res : HIPC.Reply_Result;
               pragma Unreferenced (Res);
            begin
               Rep.tag := (label => Handoff_Reply_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
               Rep.words := [0 => Unsigned_64 (Total_Bytes), 1 => Unsigned_64 (Loaded_Root_Count),
                             2 => Unsigned_64 (Active_Conn), 3 => 0];
               Res := HIPC.Reply_With
                 (Sender, Rep, [1 => HIPC.Copied (MO.Copy (Cap, (Read => True, Grant => True, others => False)))]);
            end;
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Adopt then
         declare
            Cap_Bytes : constant Unsigned_64 := Req.words (0);
            Rec       : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 1);
            Acc       : HIPC.Accepted_Memory;
            Cap       : MO.Memory := MO.No_Memory;
            Map_Addr  : System.Address := System.Null_Address;
            MO_St     : Memory_Object_ABI.Outcome;
            Ignore_MO : Memory_Object_ABI.Outcome;
            Ignore_Cl : Boolean;
            Adopted   : Boolean := False;
            CA_Count  : Unsigned_64 := 0;
         begin
            if Rec.Count = 1 and then Cap_Bytes >= SHA.Header_Bytes and then Cap_Bytes <= 4096 then
               Acc := HIPC.Accept_Memory (HIPC.Carried_At (Rec, 1));
               if Acc.OK then
                  Cap := Acc.Value;
                  MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
                  if MO_St = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
                     declare
                        Total_N : constant Natural := Natural (Cap_Bytes);
                        Buf     : SHA.Byte_Buffer (0 .. Total_N - 1) with Import, Address => Map_Addr;
                        Hdr     : SHA.Capsule_Header;
                        Dir     : SHA.Section_Directory;
                        St      : SHA.Decode_Status;
                        Copy    : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_N - 1));
                        Dig     : SPARKTLSCrypto.Hashing.SHA384.Digest;
                        Calc    : SHA.Digest_Bytes;
                        Pol     : NA.TLS_Policy_State;
                        Pol_OK  : Boolean := False;
                     begin
                        SHA.Decode_Header (Buf, Hdr, St);
                        if St = SHA.Status_OK and then Hdr.Service_Kind = SHA.Service_TLS
                          and then Hdr.Total_Bytes = Cap_Bytes
                        then
                           for I in 0 .. Total_N - 1 loop
                              if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                                 Copy (SPARKNaCl.N32 (I)) := 0;
                              else
                                 Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                              end if;
                           end loop;
                           SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
                           for I in SHA.Digest_Index loop
                              Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                           end loop;
                           if SHA.Digests_Equal (Hdr.Digest, Calc) then
                              SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, St);
                              if St = SHA.Status_OK and then Hdr.Section_Count = 1
                                and then Dir (0).Kind = NA.Sec_TLS_Policy_State
                                and then Dir (0).Length >= NA.TLS_Policy_Bytes
                              then
                                 NA.Decode_TLS_Policy (Buf, Natural (Dir (0).Offset), Pol, Pol_OK);
                                 if Pol_OK then
                                    Handoff_Gen := Hdr.Generation;
                                    Handoff_Phase := SHA.Phase_Running;
                                    CA_Count := Unsigned_64 (Pol.Root_CA_Count);
                                    Adopted := True;
                                    CuBit.Log.Info ("tls: HOTSWAP-001.5 adopted SHA-384 FIPS TLS policy capsule");
                                 end if;
                              end if;
                           end if;
                        end if;
                     end;
                     Ignore_MO := MO.Unmap (Cap);
                  end if;
                  Ignore_Cl := MO.Close (Cap);
               end if;
            end if;
            Reply_H (Adopted, CA_Count, Handoff_Gen, 0);
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Resume then
         declare
            OK : Boolean := False;
         begin
            SHA.Resume_From_Standby (Handoff_Phase, OK);
            Close_Handoff_Capsule (Revoke_Object => False);
            Reply_H (OK, Handoff_Gen, 0, 0);
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Commit then
         declare
            OK : Boolean := False;
         begin
            SHA.Commit_Cutover (Handoff_Phase, OK);
            Close_Handoff_Capsule (Revoke_Object => False);
            if OK then
               Handoff_Exit := True;
            end if;
            Reply_H (OK, Handoff_Gen, 0, 0);
         end;
      end if;
   end Handle_Handoff;

   Request : Message;
   Found, Progress : Boolean;
   Ignore : Unsigned_64;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.Exit_On_Stop;
   HIPC.Accept_Handles (4);
   CuBit.Log.Info ("tls: starting");
   SPARKTLS.RBG.Init (Entropy_OK);
   if not Entropy_OK then
      CuBit.Log.Warning ("tls: entropy or DRBG self-test failed; exiting");
      return;
   end if;
   if not Load_Roots then
      CuBit.Log.Warning ("tls: no trust anchors; exiting");
      return;
   end if;
   Load_Hosts;
   if not Setup_Buffers then
      CuBit.Log.Warning ("tls: netstack buffers unavailable; exiting");
      return;
   end if;
   Ignore := registerDriver (Service_Role, Startup.Registration);
   if Ignore = Unsigned_64'Last then
      CuBit.Log.Warning ("tls: registration failed");
      return;
   end if;
   CuBit.Log.Info ("tls: ready");

   loop
      exit when Handoff_Exit;
      Progress := False;
      for I in Channel_Index loop
         if Channels (I).Phase = Connecting then
            declare
               S : constant Unsigned_32 := Streams.Status (Channels (I).Net);
            begin
               if S = Streams.Layout.Status_Open then
                  Channels (I).Phase := Handshaking;
                  Drive (I);
                  Progress := True;
               elsif S /= Streams.Layout.Status_Opening then
                  Channels (I).Error := Connect_Failed;
                  Channels (I).Phase := Failed;
                  Drive (I);
                  Progress := True;
               end if;
            end;
         elsif Channels (I).Blocked then
            Drive (I);
         end if;
      end loop;

      Poll_Service_Request (From, Request, Found);
      Client_Now := From;
      if Found then
         Progress := True;
         if Request.tag.label in SHA.Op_Handoff_Export | SHA.Op_Handoff_Adopt |
                                 SHA.Op_Handoff_Resume | SHA.Op_Handoff_Commit
         then
            Handle_Handoff (From, Request);
         elsif Request.authorityTag = Policy_Tag then
            case Request.tag.label is
               when Set_Scopes_Operation => Handle_Set_Scopes (From, Request);
               when Revoke_Operation => Handle_Revoke (Request);
               when others => Fail_Request (Malformed_Request);
            end case;
         elsif Request.authorityTag = CuBit.Secret_Egress_Protocol.Secret_Egress_Tag then
            Handle_Write_Delegated_Secret (From, Request);
         else
            case Request.tag.label is
               when Open_Operation => Handle_Open (From, Request);
               when Write_Operation => Handle_Write (From, Request);
               when Read_Operation => Handle_Read (From, Request);
               when Shut_Operation => Handle_Shut (From, Request);
               when Info_Operation => Handle_Info (From, Request);
               when others => Fail_Request (Malformed_Request);
            end case;
         end if;
      end if;

      Expire (CuBit.Monotonic.Milliseconds);
      if not Progress then
         if Wait_For_Activity_Until (Next_Deadline) = Unavailable then
            CuBit.Log.Warning ("tls: activity wait unavailable");
            return;
         end if;
      end if;
   end loop;
end Main;
