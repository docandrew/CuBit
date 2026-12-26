pragma Ada_2022;
with Interfaces; use Interfaces;

with CuBit.Foundation;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Protocols; use CuBit.Protocols;
with CuBit.Handles;
with CuBit.Handles.IPC;
with Startup;

procedure Main is
   use ASCII;
   package RT renames CuBit.Foundation.Runtime;

   REPLY_OK    : constant Unsigned_32 := 16#F000#;
   REPLY_ERROR : constant Unsigned_32 := 16#F001#;

   -- Native Rust ABI fixtures, isolated from normal CCL operations. Two
   -- separately launched probes must complete their own full-width echo
   -- before reporting opposite Clock-authority outcomes.
   RUST_ECHO               : constant Unsigned_32 := 16#0C10#;
   RUST_REPORT             : constant Unsigned_32 := 16#0C11#;
   RUST_ALLOCATION_REPORT  : constant Unsigned_32 := 16#0C12#;
   RUST_HEAP_REPORT        : constant Unsigned_32 := 16#0C13#;
   --  A Rust peer's thread probe passed (no_std Rust has no console of its
   --  own since the kernel console is gone, ABI-002: it reports here).
   RUST_THREADS_REPORT     : constant Unsigned_32 := 16#0C14#;
   Rust_Peers              : array (1 .. 2) of Process_ID := [others => No_Process];
   Rust_Allocation_Passed  : array (1 .. 2) of Boolean := [others => False];
   Rust_Allowed            : Process_ID := No_Process;
   Rust_Denied             : Process_ID := No_Process;
   --  The first probe's request, answered when its peer finishes.
   Rust_Reply              : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Hello                   : constant MessageWords :=
     [16#7266_206F_6C6C_6548#, 16#2174_7375_5220_6D6F#,
      16#8000_0000_FFFF_FFFF#, 16#1234_5678_9ABC_DEF0#];

   procedure Init_Test_Host (OK : out Boolean) is
   begin
      debugPrint ("ccl-test-host: starting" & LF);
      OK := True;
   end Init_Test_Host;

   procedure On_Test_Host_Registered is
   begin
      debugPrint ("ccl-test-host: registered" & LF);
   end On_Test_Host_Registered;

   procedure Handle_Test_Host_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Response    : Message := NULL_MESSAGE;
      Defer_Reply : Boolean := False;
   begin
      if Request.tag.label = CCL_TEST_OP_INCREMENT and then
        Request.tag.length >= 1
      then
         debugPrint ("ccl-test-host: import invoked" & LF);
         Response.tag :=
           (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Response.words (0) := Request.words (0) + 1;
      elsif Request.tag = (label => RUST_ECHO, length => 4, protocol => 0, ipc => <>, reserved => 0) and then
        Request.words = Hello and then From /= No_Process
      then
         for Peer of Rust_Peers loop
            if Peer = No_Process or else Peer = From then
               Peer := From;
               Response := Request;
               Response.tag.label := REPLY_OK;
               exit;
            end if;
         end loop;
         debugPrint ("rust-probe: Hello from Rust! (IPC)" & LF);
      elsif Request.tag = (label => RUST_ALLOCATION_REPORT, length => 1, protocol => 0, ipc => <>, reserved => 0) and then
        Request.words = [1, 0, 0, 0] and then From /= No_Process
      then
         Response.tag := (label => REPLY_ERROR, length => 0,
                          protocol => 0, ipc => <>, reserved => 0);
         for P in Rust_Peers'Range loop
            if Rust_Peers (P) = From and then not Rust_Allocation_Passed (P) then
               Rust_Allocation_Passed (P) := True;
               Response.tag := (label => REPLY_OK, length => 0,
                                protocol => 0, ipc => <>, reserved => 0);
               debugPrint ("TEST: PASS rust-allocator peer" & Integer'Image (P) & LF);
               exit;
            end if;
         end loop;
      elsif Request.tag = (label => RUST_HEAP_REPORT, length => 1, protocol => 0, ipc => <>, reserved => 0) and then
        Request.words = [1, 0, 0, 0] and then From /= No_Process and then
        From = Rust_Allowed and then Rust_Denied /= No_Process
      then
         Response.tag := (label => REPLY_OK, length => 0, protocol => 0, ipc => <>, reserved => 0);
         debugPrint ("TEST: PASS rust-heap-rollback" & LF);
      elsif Request.tag = (label => RUST_THREADS_REPORT, length => 1, protocol => 0, ipc => <>, reserved => 0) and then
        Request.words (0) = 1 and then From /= No_Process and then
        (From = Rust_Peers (1) or else From = Rust_Peers (2))
      then
         Response.tag := (label => REPLY_OK, length => 0, protocol => 0, ipc => <>, reserved => 0);
         debugPrint ("RUST-THREADS: PASS" & LF);
      elsif Request.tag = (label => RUST_REPORT, length => 2, protocol => 0, ipc => <>, reserved => 0) and then
        Request.words (2) = 0 and then Request.words (3) = 0 and then
        From /= No_Process and then
        ((From = Rust_Peers (1) and then Rust_Allocation_Passed (1)) or else
         (From = Rust_Peers (2) and then Rust_Allocation_Passed (2)) or else
         (Request.words (0) = 0 and then
          (From = Rust_Peers (1) or else From = Rust_Peers (2))))
      then
         if Request.words (0) = 1 and then Rust_Allowed = No_Process and then
           From /= Rust_Denied
         then
            Rust_Allowed := From;
            debugPrint ("TEST: PASS rust-clock-authorized" & LF);
         elsif Request.words (0) = 2 and then Request.words (1) = 0 and then
           Rust_Denied = No_Process and then From /= Rust_Allowed
         then
            Rust_Denied := From;
            debugPrint ("TEST: PASS rust-clock-denied" & LF);
         else
            debugPrint ("TEST: FAIL rust-probe outcome" &
                        Unsigned_64'Image (Request.words (0)) & " detail" &
                        Unsigned_64'Image (Request.words (1)) & LF);
         end if;
         Response.tag := (label => REPLY_OK, length => 0, protocol => 0, ipc => <>, reserved => 0);
         if Rust_Allowed /= No_Process and then Rust_Denied /= No_Process then
            if CuBit.Handles.Valid (Rust_Reply) then
               RT.Answer_Saved (Rust_Reply, Response);
               Rust_Reply := CuBit.Handles.No_Reply;
            end if;
            debugPrint ("TEST: PASS rust-native" & LF);
         elsif Request.words (0) in 1 | 2 then
            -- Keep the first process alive until its peer finishes. A PID is
            -- reusable after exit; it is not a permanent process identity.
            declare
               Kept         : Boolean := False;
               Ignore_Close : CuBit.Handles.IPC.Close_Result;
               pragma Unreferenced (Ignore_Close);
            begin
               if CuBit.Handles.Valid (Rust_Reply) then
                  Ignore_Close := CuBit.Handles.IPC.Close (Rust_Reply);
                  Rust_Reply := CuBit.Handles.No_Reply;
               end if;
               RT.Keep_Reply (Rust_Reply, Kept);
               if Kept then
                  Defer_Reply := True;
               else
                  Rust_Reply := CuBit.Handles.No_Reply;
                  debugPrint ("TEST: FAIL rust-probe deferred reply" & LF);
               end if;
            end;
         end if;
      else
         Response.tag :=
           (label => REPLY_ERROR, length => 0, protocol => 0, ipc => <>, reserved => 0);
      end if;

      if not Defer_Reply then
         RT.Send_Reply (From, Response);
      end if;
   end Handle_Test_Host_Request;

   procedure Quiesce_Test_Host is
      Ignore_Close : CuBit.Handles.IPC.Close_Result;
      pragma Unreferenced (Ignore_Close);
   begin
      if CuBit.Handles.Valid (Rust_Reply) then
         Ignore_Close := CuBit.Handles.IPC.Close (Rust_Reply);
         Rust_Reply := CuBit.Handles.No_Reply;
      end if;
   end Quiesce_Test_Host;

   package Test_Host_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.Role_ID (DRIVER_CCL_TEST),
      Max_Carried_Handles       => 0,
      Route_Console_To_Logstore => True,
      Init                      => Init_Test_Host,
      On_Registered             => On_Test_Host_Registered,
      Handle_Request            => Handle_Test_Host_Request,
      Quiesce                   => Quiesce_Test_Host);
begin
   Test_Host_Service.Run (Startup.Registration);
end Main;
