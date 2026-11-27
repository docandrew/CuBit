--  Native caller-death fixture. Both requests use the same FIFO async lane:
--  receipt of the second completion establishes that the first reply is saved.
--  Review MC-2: it also ends with threads still in calls that carry handle
--  lists (the server holds them unanswered); the kernel must give back
--  every page those calls held, or it says "account still charged".
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Startup;
with CuBit.Process_Calls;
with Departing_Calls;

procedure Departing is
   --  The departing fixture's manifest is the client's: its ipc-test entry.
   Service : constant CuBit.Handles.Endpoint := CuBit.Handles.Startup.Endpoint_Named ("ipc-test");
   Hold : constant Unsigned_32 := 16#090B#;
   Ready : constant Unsigned_32 := 16#090C#;
   Hold_Token : constant Unsigned_64 := 16#D1ED_0001#;
   Ready_Token : constant Unsigned_64 := 16#D1ED_0002#;
   Msg : Message := NULL_MESSAGE;
   Entries : CompletionRing := [others => NULL_COMPLETION];
   Count, Ignored : Unsigned_64;
begin
   if not Departing_Calls.Start (Service) then
      debugPrint ("TEST: FAIL async-ipc departing calls" & ASCII.LF);
      return;
   end if;
   debugPrint ("ipctest-departing:" & Departing_Calls.Callers'Image &
               " calls with handle lists in flight" & ASCII.LF);
   Msg.tag := (label => Hold, length => 0, protocol => 0, ipc => <>, reserved => 0);
   if not capSubmit (Service, Msg, Hold_Token) then
      debugPrint ("TEST: FAIL async-ipc departing hold submit" & ASCII.LF);
      return;
   end if;
   Msg.tag.label := Ready;
   if not capSubmit (Service, Msg, Ready_Token) then
      debugPrint ("TEST: FAIL async-ipc departing barrier submit" & ASCII.LF);
      return;
   end if;
   Count := waitCompletion (Entries'Address, 1, 1);
   if Count /= 1 or else Entries (0).status /= COMPLETION_OK or else
     Entries (0).token /= Ready_Token or else
     Entries (0).msg.tag.label /= 16#F000#
   then
      debugPrint ("TEST: FAIL async-ipc departing barrier" & ASCII.LF);
      debugPrint ("departing: count" & Count'Image &
                  " token" & Entries (0).token'Image &
                  " status" & Entries (0).status'Image &
                  " label" & Entries (0).msg.tag.label'Image & ASCII.LF);
      return;
   end if;
   debugPrint ("ipctest-departing: exiting with saved reply" & ASCII.LF);
   CuBit.Process_Calls.Exit_Process;
end Departing;
