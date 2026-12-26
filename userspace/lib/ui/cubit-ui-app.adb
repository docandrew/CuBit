------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Minimal desktop-surface harness for native CuBit UI applications
------------------------------------------------------------------------------
with System; use type System.Address;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Control_Events;
with CuBit.Process_Events;
with CuBit.Process_IDs;
with CuBit.Desktop.Client;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Desktop;
with CuBit.Readiness;
with CuBit.UI.Theme_Data;
with CuBit.UI.Window_Chrome;
with CuBit.Deadlines;
with CuBit.Channels;
with CuBit.Channel_Protocol;
with CuBit.Published_Clock;
with Client_Frame_Wakeup;
with UI_Desktop_Service;
with CuBit.Log;
with CuBit.Handles;
with CuBit.Handles.Notifications;
with CuBit.Monotonic;
with CuBit.Waits;

package body CuBit.UI.App is
   use ASCII;
   package DP  renames CuBit.Desktop_Protocol;
   package DC  renames CuBit.Desktop.Client;
   package CD  renames CuBit.Foundation.Contracts.Desktop;
   package F   renames CuBit.Foundation;
   package FP  renames Client_Frame_Pair;
   package IP  renames Client_Input_Provenance;
   use type DP.Status_Code;
   use type DC.Outcome_Kind;
   use type DP.Protocol_Flags;

   use type DP.Operation;
   use type DP.Input_Event_Kind;

   WINDOW_CHROME_W : constant Natural := 2 * CuBit.UI.Window_Chrome.Border_Width;
   WINDOW_CHROME_H : constant Natural :=
     CuBit.UI.Window_Chrome.Client_Top + CuBit.UI.Window_Chrome.Border_Width;

   package Ring renames Client_Surface_Ring;
   package Wire renames Compositor_Surface_Wire;
   use type Wire.Request_Kind;
   use type Ring.Submit_Result;
   --  Opening a window's ring is one call to Desktop, at most this long.
   RING_OPEN_LIMIT_MS : constant := 2_000;
   --  Bounded deadline for runtime Desktop control RPCs so a busy or restarting
   --  compositor never permanently hangs a client application.
   CALL_TIMEOUT_MS : constant := 2_000;
   --  How long Open waits for each of Desktop's answers. A window asked for
   --  while Desktop is still starting is answered when its start is done
   --  (LOG-011): the wait is for that answer, not a retry.
   OPEN_ANSWER_LIMIT_MS : constant := 30_000;

   function Input_Stopped (win : Window) return Boolean is (win.inputStopped);

   --  A window the toolkit stops, or whose input stalls, without the user
   --  closing it says why (UI-039), through the program's logstore binding
   --  (CuBit.Log, echoed to the debug console) so `logs` shows it.
   type Stop_Reason is
     (Reply_Failed,          --  the input wait completed with a failure status
      Reply_Rejected,        --  its reply did not decode as a Wait_Input result
      Surface_Ended,         --  Desktop answered Bad_Object: the surface is gone
      Ring_Ended,            --  the window's surface ring is no longer open
      Activity_Unavailable,  --  the process's activity wait failed
      Wait_Not_Reserved,     --  no input wait could be reserved (one is pending)
      Wait_Not_Submitted);   --  the input request could not be submitted

   procedure Report_Stop
     (win : in out Window; Reason : Stop_Reason; Detail : String := "")
   is
      Window_Text : constant String := "ui-app: window" & Unsigned_64'Image (win.surfaceId);
      Tail : constant String := (if Detail = "" then "" else " " & Detail);
   begin
      --  A stall repeats on every loop turn: report it once until a wait
      --  is submitted again.
      if Reason in Wait_Not_Reserved | Wait_Not_Submitted then
         if win.inputStallReported then return; end if;
         win.inputStallReported := True;
      end if;
      case Reason is
         when Reply_Failed =>
            CuBit.Log.Warning (Window_Text & " stopped: input reply failed" & Tail);
         when Reply_Rejected =>
            CuBit.Log.Warning (Window_Text & " stopped: input reply rejected" & Tail);
         when Surface_Ended =>
            CuBit.Log.Warning (Window_Text & " stopped: Desktop ended the surface" & Tail);
         when Ring_Ended =>
            CuBit.Log.Warning (Window_Text & " stopped: surface ring ended" & Tail);
         when Activity_Unavailable =>
            CuBit.Log.Warning (Window_Text & " stopped: activity wait unavailable" & Tail);
         when Wait_Not_Reserved =>
            CuBit.Log.Warning (Window_Text & " input stalled: wait not reserved" & Tail);
         when Wait_Not_Submitted =>
            CuBit.Log.Warning (Window_Text & " input stalled: wait not submitted" & Tail);
      end case;
   end Report_Stop;

   Wake_Trace : Wake_Record;
   Publish_Trace : Publish_Record;
   function Last_Wake return Wake_Record is (Wake_Trace);
   function Last_Publish return Publish_Record is (Publish_Trace);

   function Image (Item : Open_Result) return String is
     (case Item is
        when Opened => "opened",
        when Invalid_Request => "invalid request (size, minima or flags)",
        when Window_Busy => "the window is still waiting or closing",
        when Desktop_Unavailable => "no desktop to ask (no endpoint, or no answer)",
        when Desktop_Refused => "the desktop refused the hello or its information",
        when Surface_Refused => "the desktop refused the surface",
        when Limits_Refused => "the desktop refused the window's limits",
        when Buffer_Not_Attached => "its frame buffers were not attached",
        when Ring_Not_Opened => "its surface ring did not open");

   function Is_Open (win : Window) return Boolean is
   begin
      return win.surfaceId /= 0;
   end Is_Open;

   function Surface_ID (win : Window) return Unsigned_64 is
   begin
      return win.surfaceId;
   end Surface_ID;

   function Width (win : Window) return Natural is
   begin
      return win.width;
   end Width;

   function Height (win : Window) return Natural is
   begin
      return win.height;
   end Height;

   function Full_Rect (win : Window) return CuBit.UI.Rect is
   begin
      return (x => 0, y => 0, w => win.width, h => win.height);
   end Full_Rect;

   function Canvas (win : Window) return CuBit.UI.Canvas is
   begin
      return
        (addr        => (if win.protectedFrames then FP.Address (win.frames) else win.bufferAddr),
         width       => win.width,
         height      => win.height,
         pitch       => win.pitch,
         densityNumerator => win.densityNumerator,
         densityDenominator => win.densityDenominator,
         clipEnabled => False,
         clip        => (others => 0), others => <>);
   end Canvas;

   function Previous_Canvas (win : Window) return CuBit.UI.Canvas is
     (if win.protectedFrames and then System."/=" (FP.Previous_Address (win.frames), System.Null_Address)
      then (addr => FP.Previous_Address (win.frames), width => win.width, height => win.height,
            pitch => win.pitch, densityNumerator => win.densityNumerator,
            densityDenominator => win.densityDenominator, clipEnabled => False,
            clip => (others => 0), others => <>)
      else (others => <>));

   function Canvas
      (win : Window; clip : CuBit.UI.Rect) return CuBit.UI.Canvas
   is
      result : constant CuBit.UI.Canvas := Canvas (win);
   begin
      if CuBit.UI.Is_Empty (clip) then
         return result;
      elsif clip.x = 0 and then clip.y = 0 and then
            clip.w = win.width and then clip.h = win.height
      then
         return result;
      else
         return CuBit.UI.With_Repair_Clip (result, clip);
      end if;
   end Canvas;

   function Horizontal_Chrome (win : Window) return Natural is
   begin
      if (win.flags and WINDOW_FLAG_DECORATED) /= 0 then
         return WINDOW_CHROME_W;
      end if;
      return 0;
   end Horizontal_Chrome;

   function Vertical_Chrome (win : Window) return Natural is
   begin
      if (win.flags and WINDOW_FLAG_DECORATED) /= 0 then
         return WINDOW_CHROME_H;
      end if;
      return 0;
   end Vertical_Chrome;

   function Content_Size_From_Surface
      (win : Window; surfaceSize : Unsigned_64; horizontal : Boolean)
      return Natural
   is
      chrome : constant Natural :=
         (if horizontal then Horizontal_Chrome (win) else Vertical_Chrome (win));
      value : Natural;
   begin
      if surfaceSize <= Unsigned_64 (chrome) then
         return 1;
      end if;
      value := Natural (surfaceSize - Unsigned_64 (chrome));
      if value = 0 then
         return 1;
      end if;
      return value;
   end Content_Size_From_Surface;

   procedure Ensure_Buffer
      (win : in out Window; width, height : Natural; ok : out Boolean)
   is
      pages : Unsigned_64;
      created : Boolean;
      candidateLoan : CuBit.Memory_Loans.Buffer := win.bufferLoan;
      replacing : Boolean := False;
      wireReq, wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
      config : FP.Pub.Configuration_Result;
   begin
      ok := False;
      if win.surfaceId = 0 then return; end if;
      if win.protectedFrames then
         if not win.configStale then
            ok := FP.Configuration (win.frames).Status = DP.Success;
            return;
         end if;
         FP.Configure (win.frames, DP.Live_Surface_Name (win.surfaceId), ok);
         win.configStale := not ok;
         if ok then
            config := FP.Configuration (win.frames);
            win.width := Natural (config.Value.Width);
            win.height := Natural (config.Value.Height);
            win.pitch := config.Value.Layout.Pitch;
            win.densityNumerator := config.Value.Numerator;
            win.densityDenominator := config.Value.Denominator;
         end if;
         return;
      end if;
      if width not in 1 .. Natural (DP.Positive_Extent'Last) or else
         height not in 1 .. Natural (DP.Positive_Extent'Last) or else
         not DP.Valid_Layout ((DP.Positive_Extent (width), DP.Positive_Extent (height), width * 4))
      then return; end if;
      pages := (Unsigned_64 (width) * 4 * Unsigned_64 (height) + 4095) / 4096;
      if win.bufferPages = 0 or else pages > win.bufferPages then
         CuBit.Memory_Loans.Create_Mapped (pages, candidateLoan, created);
         if not created then return; end if;
         replacing := True;
      end if;
      wireReq := DP.Encode_Attachment ((DP.Live_Surface_Name (win.surfaceId), 1,
        (DP.Positive_Extent (width), DP.Positive_Extent (height), width * 4)));
      DC.Call_Wire_With_Loan
        (UI_Desktop_Service.Endpoint, CD.Op_Attach_Buffer, wireReq, candidateLoan,
         wireRep, outcome,
         Deadline_Ms  => F.Milliseconds (CALL_TIMEOUT_MS),
         Check_Status => False,
         Revoke_After => False,
         Wipe_After   => False);
      ok := DC.Succeeded (outcome)
        and then DP.Decode_Status (wireRep, DP.Attach_Buffer) = DP.Success;
      if ok then
         if replacing and win.bufferPages /= 0 then CuBit.Memory_Loans.Close (win.bufferLoan); end if;
         win.bufferLoan := candidateLoan;
         win.bufferAddr := candidateLoan.Base;
         if replacing then win.bufferPages := pages; end if;
         win.width := width; win.height := height; win.pitch := width * 4;
      elsif replacing then CuBit.Memory_Loans.Close (candidateLoan);
      end if;
   end Ensure_Buffer;

   function Frame_Pending (win : Window) return Boolean is
     ((win.protectedFrames and then
        (FP.Pending (win.frames) or else not CuBit.UI.Is_Empty (win.deferredDamage)))
      or else not CuBit.UI.Is_Empty (win.presentBacklog));

   procedure Ring_Pump (win : in out Window);
   UI_Waker : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker
     with Volatile;

   procedure Ensure_UI_Waker is
      package N renames CuBit.Handles.Notifications;
      use type N.ABI.Outcome;
      W : N.Waker := UI_Waker;
   begin
      if not N.Valid (W) then
         if N.Mint_Thread_Waker (Badge => 1, Grant => False, Result => W) = N.ABI.Ok then
            UI_Waker := W;
         end if;
      end if;
   end Ensure_UI_Waker;

   procedure Hold_Inputs_From (win : in out Window; First : Unsigned_64) is
   begin
      IP.Hold_From (win.provenance, First);
   end Hold_Inputs_From;

   procedure Wake_UI is
      package N renames CuBit.Handles.Notifications;
      W : constant N.Waker := UI_Waker;
      Ignore : Unsigned_64;
   begin
      if N.Valid (W) then
         Ignore := N.Wake (W);
      end if;
   end Wake_UI;

   procedure Begin_Input_Event (win : in out Window; event : Input_Event) is
      Accepted : Boolean;
   begin
      if not win.protectedFrames or else not win.provenanceHealthy then return; end if;
      if event.serial = 0 or else event.serial > win.lastEvent then
         win.provenanceHealthy := False; return;
      end if;
      IP.Begin_Event (win.provenance, event.serial, Accepted);
      win.provenanceHealthy := Accepted;
   end Begin_Input_Event;
   procedure Finish_Input_Event (win : in out Window; event : Input_Event) is
      Accepted : Boolean;
   begin
      if not win.protectedFrames or else not win.provenanceHealthy then return; end if;
      IP.Finish_Event (win.provenance, event.serial, Accepted);
      win.provenanceHealthy := Accepted;
   end Finish_Input_Event;
   procedure Cancel_Paint (win : in out Window) is
      Ignored : Unsigned_64;
   begin
      if win.protectedFrames then FP.Cancel_Paint (win.frames); end if;
      IP.End_Paint (win.provenance, False, Ignored);
   end Cancel_Paint;

   procedure Begin_Paint
     (win : in out Window; changed : CuBit.UI.Rect;
      repair : out CuBit.UI.Rect; ready : out Boolean)
   is
      clipped : CuBit.UI.Rect;
      debt, changedDebt : FP.Debt.Box;
      Captured : Boolean;
   begin
      ready := False; repair := (others => 0);
      if not Is_Open (win) or else win.inputStopped then return; end if;
      if not win.protectedFrames then
         repair := CuBit.UI.Clamp_Rect (Canvas (win), changed);
         ready := not CuBit.UI.Is_Empty (repair);
         return;
      end if;
      clipped := CuBit.UI.Clamp_Rect (Canvas (win), changed);
      win.deferredDamage := CuBit.UI.Union_Rect (win.deferredDamage, clipped);
      Ring_Pump (win);
      declare
         Was_Stale : constant Boolean := win.configStale;
         Old_W     : constant Natural := win.width;
         Old_H     : constant Natural := win.height;
      begin
         Ensure_Buffer (win, win.width, win.height, ready);
         if not ready then return; end if;
         if Was_Stale or else win.width /= Old_W or else win.height /= Old_H then
            win.deferredDamage := Full_Rect (win);
         end if;
      end;
      clipped := CuBit.UI.Clamp_Rect (Canvas (win), win.deferredDamage);
      changedDebt := (if CuBit.UI.Is_Empty (clipped) then FP.Debt.Empty else
        (clipped.x, clipped.y, clipped.x + clipped.w, clipped.y + clipped.h));
      FP.Begin_Paint (win.frames, win.ring, changedDebt, debt, ready);
      win.deferredDamage := (others => 0);
      if ready then
         repair := (debt.Left, debt.Top, debt.Right - debt.Left, debt.Bottom - debt.Top);
         IP.Begin_Paint (win.provenance, Captured);
         win.provenanceHealthy := win.provenanceHealthy and Captured;
      end if;
   end Begin_Paint;

   procedure Refresh_Theme;

   procedure Open
      (win : in out Window;
       width, height : Natural;
       flags : Unsigned_64;
       Result : out Open_Result;
       title : String := "Application";
       protected_frames : Boolean := False;
       minimum_width : Natural := 0;
       minimum_height : Natural := 0;
       preferred_size : Boolean := False)
   is
      helloRes : DP.Hello_Result;
      infoRes : DP.Information_Result;
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
      creation : DP.Creation_Result;
      limits : DP.Limits_Request;
      initialW, initialH, minW, minH : Unsigned_64;
      maxW : Unsigned_64 := 0;
      maxH : Unsigned_64 := 0;
      attached : Boolean;
      Fresh_Provenance : IP.State;
      procedure Fail (Why : Open_Result) is
      begin
         Result := Why;
         debugPrint ("ui-app: window '" & title & "' not opened: " & Image (Why) & LF);
         CuBit.Log.Warning ("ui-app: window '" & title & "' not opened: " & Image (Why));
      end Fail;
   begin
      Result := Window_Busy;
      --  Open proceeds directly without legacy async input waits.
      if Is_Open (win) then Close (win); end if;
      if Is_Open (win) then Fail (Window_Busy); return; end if;
      FP.Reset (win.frames, attached);
      if not attached then Fail (Window_Busy); return; end if;
      win.protectedFrames := protected_frames;
      win.sentBye := False;
      win.inputStopped := False;
      win.inputErrorReported := False;
      win.width := 0; win.height := 0; win.pitch := 0;
      win.densityNumerator := 1; win.densityDenominator := 1;
      win.lastEvent := 0; win.inputMayRemain := False;
      win.inputStats := (Batch_Enabled => True, others => <>);
      win.ringCount := 0; win.ringNext := 0; win.ringMore := False; win.ringAcked := 0;
      win.inputGeneration := 0; win.inputRequested := False;
      win.presentBacklog := (others => 0);
      win.configStale := True;
      win.deferredDamage := (others => 0);
      win.firstManagedFrame := False;
      win.provenance := Fresh_Provenance; win.provenanceHealthy := True;
      win.flags :=
        (if protected_frames
         then flags or DP.Window_Feature'Enum_Rep (DP.Capture_Protected)
         else flags);
      -- Validate the public API before adding chrome or converting into the
      -- wire's bounded geometry. Bad caller input leaves the window unopened.
      if width not in 1 .. Natural (DP.Pixel_Extent'Last) - WINDOW_CHROME_W or else
        height not in 1 .. Natural (DP.Pixel_Extent'Last) - WINDOW_CHROME_H or else
        minimum_width > width or else minimum_height > height or else
        flags > DP.Feature_Bits ([others => True])
      then
         Fail (Invalid_Request);
         return;
      end if;
      initialW := Unsigned_64 (width + WINDOW_CHROME_W);
      initialH := Unsigned_64 (height + WINDOW_CHROME_H);
      minW := (if minimum_width = 0 then initialW else
                 Unsigned_64 (minimum_width + WINDOW_CHROME_W));
      minH := (if minimum_height = 0 then initialH else
                 Unsigned_64 (minimum_height + WINDOW_CHROME_H));

      if (flags and WINDOW_FLAG_FIXED_SIZE) /= 0 then
         minW := initialW; minH := initialH;
         maxW := initialW;
         maxH := initialH;
      end if;

      if not CuBit.Handles.Valid (UI_Desktop_Service.Endpoint) then
         Fail (Desktop_Unavailable);
         return;
      end if;
      DC.Hello
        (UI_Desktop_Service.Endpoint, helloRes, outcome,
         Revision    => DP.Current_Revision,
         Deadline_Ms => F.Milliseconds (OPEN_ANSWER_LIMIT_MS));
      if outcome.Kind in DC.Service_Unavailable | DC.Timed_Out | DC.Call_Ended | DC.Call_Revoked then
         Fail (Desktop_Unavailable);
         return;
      end if;
      if not DC.Succeeded (outcome) or else helloRes.Status /= DP.Success then
         Fail (Desktop_Refused);
         return;
      end if;

      Refresh_Theme;
      DC.Get_Information
        (UI_Desktop_Service.Endpoint, infoRes, outcome,
         Deadline_Ms => F.Milliseconds (OPEN_ANSWER_LIMIT_MS));
      if outcome.Kind in DC.Service_Unavailable | DC.Timed_Out | DC.Call_Ended | DC.Call_Revoked then
         Fail (Desktop_Unavailable);
         return;
      end if;
      if not DC.Succeeded (outcome) or else infoRes.Status /= DP.Success then
         Fail (Desktop_Refused);
         return;
      end if;

      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Create_Surface,
         DP.Encode_Create ((DP.Pixel_Extent (initialW), DP.Pixel_Extent (initialH), DP.Window_Surface,
                           (if preferred_size then DP.Preferred_Size else DP.Desktop_Sized))),
         wireRep, outcome,
         Deadline_Ms  => F.Milliseconds (OPEN_ANSWER_LIMIT_MS),
         Check_Status => False);
      if not DC.Succeeded (outcome) then
         Fail (Desktop_Unavailable);
         return;
      end if;
      creation := DP.Decode_Creation_Result (wireRep);
      if creation.Status /= DP.Success then
         Close (win);
         Fail (Surface_Refused);
         return;
      end if;
      win.surfaceId := Unsigned_64 (creation.Surface);

      if minW > Unsigned_64 (creation.Width) then
         minW := Unsigned_64 (creation.Width);
      end if;
      if minH > Unsigned_64 (creation.Height) then
         minH := Unsigned_64 (creation.Height);
      end if;
      win.maximumW := maxW;
      win.maximumH := maxH;
      win.savedMinW := minW;
      win.savedMinH := minH;
      win.savedWidth := width;
      win.savedHeight := height;
      win.savedPreferredSize := preferred_size;
      win.savedTitleLen := Natural'Min (title'Length, DP.Maximum_Window_Title);
      if win.savedTitleLen > 0 then
         win.savedTitle (1 .. win.savedTitleLen) :=
           title (title'First .. title'First + win.savedTitleLen - 1);
      end if;
      limits.Surface := creation.Surface;
      limits.Bounds :=
        (DP.Pixel_Extent (minW), DP.Pixel_Extent (minH),
         DP.Pixel_Extent (maxW), DP.Pixel_Extent (maxH));
      for feature in DP.Window_Feature loop
         limits.Features (feature) :=
           (win.flags and DP.Window_Feature'Enum_Rep (feature)) /= 0;
      end loop;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Set_Window_Limits,
         DP.Encode_Limits (limits), wireRep, outcome,
         Deadline_Ms  => F.Milliseconds (OPEN_ANSWER_LIMIT_MS),
         Check_Status => False);
      if not DC.Succeeded (outcome) or else
        DP.Decode_Limits_Result (wireRep).Status /= DP.Success
      then
         Close (win);
         Fail (Limits_Refused);
         return;
      end if;

      Set_Title (win, title);

      declare
         actualW : constant Natural :=
           Content_Size_From_Surface (win, Unsigned_64 (creation.Width), True);
         actualH : constant Natural :=
           Content_Size_From_Surface (win, Unsigned_64 (creation.Height), False);
      begin
         Ensure_Buffer (win, actualW, actualH, attached);
      end;
      if not attached then
         Close (win);
         Fail (Buffer_Not_Attached);
         return;
      end if;

      --  The window's ring: from here on, frames and input take no call.
      --  There is no synchronous fallback: without its ring the window
      --  does not open, and says why.
      declare
         use type CuBit.Channels.Open_Result;
         Result : CuBit.Channels.Open_Result;
         Refusal : CuBit.Channel_Protocol.Open_Refusal;
      begin
         Ring.Open (win.ring, UI_Desktop_Service.Endpoint,
                    CuBit.Deadlines.At_Monotonic
                      (CuBit.Published_Clock.Milliseconds + RING_OPEN_LIMIT_MS), attached,
                    Result, Refusal);
         if not attached then
            CuBit.Log.Warning
              ("ui-app: window" & Unsigned_64'Image (win.surfaceId) & " not opened: surface ring " &
               (case Result is
                  when CuBit.Channels.Refused =>
                    "refused reason=" & CuBit.Channel_Protocol.Open_Refusal'Image (Refusal),
                  when CuBit.Channels.Failed => "open failed (no answer by" &
                    Natural'Image (RING_OPEN_LIMIT_MS) & " ms, or no grant)",
                  when CuBit.Channels.Opened => "attach failed"));
            Close (win);
            Fail (Ring_Not_Opened);
            return;
         end if;
      end;

      Result := Opened;
   end Open;

   --  HOTSWAP-001.4: Transparently reconnect an open window to a restarted
   --  desktop.svc (or after a GPU hot-swap). Asks procmgr over the badged
   --  introducer for the new desktop endpoint, re-runs Hello / Get_Information /
   --  Create_Surface (reclaiming the SHA-384 capsule's preserved window slot),
   --  re-attaches frame buffers, and reopens the surface ring.
   procedure Reconnect_Window (win : in out Window; Reconnected : out Boolean) is
      RECONNECT_DEADLINE_MS : constant := 15_000;
      Old_Surface_Id : constant Unsigned_64 := win.surfaceId;
      Req_W : constant Natural := Natural'Max (1, (if win.width > 0 then win.width else win.savedWidth));
      Req_H : constant Natural := Natural'Max (1, (if win.height > 0 then win.height else win.savedHeight));
      Chrome_W : constant Natural := Horizontal_Chrome (win);
      Chrome_H : constant Natural := Vertical_Chrome (win);
      Initial_W : constant Unsigned_64 := Unsigned_64 (Req_W + Chrome_W);
      Initial_H : constant Unsigned_64 := Unsigned_64 (Req_H + Chrome_H);
      Deadline : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds + RECONNECT_DEADLINE_MS;
      Fresh_Provenance : IP.State;
      Frames_Ready : Boolean := not win.protectedFrames;
      Got_Endpoint : Boolean := False;
      Ignore_Sleep : Unsigned_64;
      pragma Unreferenced (Ignore_Sleep);
   begin
      Reconnected := False;
      if win.sentBye or else Old_Surface_Id = 0 then
         return;
      end if;
      Cancel_Paint (win);
      Ring.Close (win.ring);
      win.ringCount := 0;
      win.ringNext := 0;
      win.ringMore := False;
      win.ringAcked := 0;
      win.inputGeneration := 0;
      win.inputRequested := False;
      win.lastEvent := 0;
      win.inputMayRemain := False;
      win.inputStopped := False;
      win.presentBacklog := (others => 0);
      win.deferredDamage := (others => 0);
      win.configStale := True;
      win.firstManagedFrame := False;
      win.provenance := Fresh_Provenance;
      win.provenanceHealthy := True;
      if not win.protectedFrames and then win.bufferPages /= 0 then
         CuBit.Memory_Loans.Close (win.bufferLoan);
         win.bufferPages := 0;
         win.bufferAddr := System.Null_Address;
      end if;

      while CuBit.Published_Clock.Milliseconds < Deadline loop
         if win.protectedFrames and then not Frames_Ready then
            declare
               Released : Boolean := False;
            begin
               FP.Close (win.frames, Released);
               if Released then
                  FP.Reset (win.frames, Frames_Ready);
               end if;
            end;
            if not Frames_Ready then
               Ignore_Sleep := CuBit.Waits.Sleep_For (50);
               goto Next_Attempt;
            end if;
         end if;

         if not Got_Endpoint then
            UI_Desktop_Service.Reconnect (Got_Endpoint);
            if not Got_Endpoint then
               Ignore_Sleep := CuBit.Waits.Sleep_For (100);
               goto Next_Attempt;
            end if;
         end if;

         declare
            helloRes : DP.Hello_Result;
            infoRes  : DP.Information_Result;
            wireRep  : DP.Wire_Message;
            outcome  : DC.Call_Outcome;
            creation : DP.Creation_Result;
            limits : DP.Limits_Request;
            attached : Boolean := False;
            Open_Res : CuBit.Channels.Open_Result;
            Refusal  : CuBit.Channel_Protocol.Open_Refusal;
            Content_W, Content_H : Natural;
         begin
            DC.Hello
              (UI_Desktop_Service.Endpoint, helloRes, outcome,
               Revision => DP.Current_Revision, Deadline_Ms => 2_000);
            if not DC.Succeeded (outcome) or else helloRes.Status /= DP.Success then
               Got_Endpoint := False;
               Ignore_Sleep := CuBit.Waits.Sleep_For (100);
               goto Next_Attempt;
            end if;

            Refresh_Theme;
            DC.Get_Information (UI_Desktop_Service.Endpoint, infoRes, outcome, Deadline_Ms => 2_000);
            if not DC.Succeeded (outcome) or else infoRes.Status /= DP.Success then
               Got_Endpoint := False;
               Ignore_Sleep := CuBit.Waits.Sleep_For (100);
               goto Next_Attempt;
            end if;

            DC.Call_Wire
              (UI_Desktop_Service.Endpoint, CD.Op_Create_Surface,
               DP.Encode_Create ((DP.Pixel_Extent (Initial_W), DP.Pixel_Extent (Initial_H),
                                  DP.Window_Surface,
                                  (if win.savedPreferredSize then DP.Preferred_Size else DP.Desktop_Sized))),
               wireRep, outcome, Deadline_Ms => 5_000, Check_Status => False);
            if not DC.Succeeded (outcome) then
               Got_Endpoint := False;
               Ignore_Sleep := CuBit.Waits.Sleep_For (100);
               goto Next_Attempt;
            end if;
            creation := DP.Decode_Creation_Result (wireRep);
            if creation.Status /= DP.Success then
               Ignore_Sleep := CuBit.Waits.Sleep_For (150);
               goto Next_Attempt;
            end if;

            win.surfaceId := Unsigned_64 (creation.Surface);
            Content_W := Content_Size_From_Surface (win, Unsigned_64 (creation.Width), True);
            Content_H := Content_Size_From_Surface (win, Unsigned_64 (creation.Height), False);

            limits.Surface := creation.Surface;
            limits.Bounds :=
              (DP.Pixel_Extent (Unsigned_64'Max (1, win.savedMinW)),
               DP.Pixel_Extent (Unsigned_64'Max (1, win.savedMinH)),
               DP.Pixel_Extent (win.maximumW),
               DP.Pixel_Extent (win.maximumH));
            for feature in DP.Window_Feature loop
               limits.Features (feature) :=
                 (win.flags and DP.Window_Feature'Enum_Rep (feature)) /= 0;
            end loop;
            DC.Call_Wire
              (UI_Desktop_Service.Endpoint, CD.Op_Set_Window_Limits,
               DP.Encode_Limits (limits), wireRep, outcome,
               Deadline_Ms => 2_000, Check_Status => False);

            if win.surfaceId /= Old_Surface_Id and then win.savedTitleLen > 0 then
               Set_Title (win, win.savedTitle (1 .. win.savedTitleLen));
            end if;

            Ensure_Buffer (win, Content_W, Content_H, attached);
            if not attached then
               Ignore_Sleep := CuBit.Waits.Sleep_For (150);
               goto Next_Attempt;
            end if;

            Ring.Open (win.ring, UI_Desktop_Service.Endpoint,
                       CuBit.Deadlines.At_Monotonic
                         (CuBit.Published_Clock.Milliseconds + RING_OPEN_LIMIT_MS),
                       attached, Open_Res, Refusal);
            if not attached then
               Ring.Close (win.ring);
               Ignore_Sleep := CuBit.Waits.Sleep_For (150);
               goto Next_Attempt;
            end if;

            win.width := Content_W;
            win.height := Content_H;
            CuBit.Log.Warning ("ui-app: reconnected to desktop.svc (surface=" &
              Unsigned_64'Image (win.surfaceId) & ")");
            Reconnected := True;
            return;
         end;

         <<Next_Attempt>>
      end loop;
   end Reconnect_Window;

   procedure Request_Size
      (win : in out Window;
       width, height : Natural;
       minimum_width, minimum_height : Natural;
       ok : out Boolean)
   is
      limits : DP.Limits_Request;
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
      resized : DP.Resize_Result;
      chromeW : constant Natural := Horizontal_Chrome (win);
      chromeH : constant Natural := Vertical_Chrome (win);
   begin
      ok := False;
      if win.surfaceId = 0 or else
        width not in 1 .. Natural (DP.Pixel_Extent'Last) - chromeW or else
        height not in 1 .. Natural (DP.Pixel_Extent'Last) - chromeH or else
        minimum_width > width or else minimum_height > height or else
        (win.maximumW > 0 and then Unsigned_64 (width + chromeW) > win.maximumW) or else
        (win.maximumH > 0 and then Unsigned_64 (height + chromeH) > win.maximumH)
      then
         return;
      end if;
      limits.Surface := DP.Live_Surface_Name (win.surfaceId);
      limits.Bounds :=
        (DP.Pixel_Extent (minimum_width + chromeW), DP.Pixel_Extent (minimum_height + chromeH),
         DP.Pixel_Extent (win.maximumW), DP.Pixel_Extent (win.maximumH));
      for feature in DP.Window_Feature loop
         limits.Features (feature) :=
           (win.flags and DP.Window_Feature'Enum_Rep (feature)) /= 0;
      end loop;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Set_Window_Limits,
         DP.Encode_Limits (limits), wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) or else
        DP.Decode_Limits_Result (wireRep).Status /= DP.Success
      then
         debugPrint ("ui-app: window limits failed" & LF);
         return;
      end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Resize_Surface,
         DP.Encode_Resize ((DP.Live_Surface_Name (win.surfaceId),
                            DP.Pixel_Extent (width + chromeW), DP.Pixel_Extent (height + chromeH))),
         wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) then
         debugPrint ("ui-app: window resize timed out" & LF);
         return;
      end if;
      resized := DP.Decode_Resize_Result (wireRep);
      ok := resized.Status = DP.Success;
      if ok then
         win.configStale := True;
      end if;
   end Request_Size;

   procedure Set_Title (win : Window; title : String) is
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
      Limit : constant Natural := Natural'Min (title'Length, DP.Maximum_Window_Title);
      Offset : Natural := 0;
      Chunk : Natural;
   begin
      if win.surfaceId = 0 then
         return;
      end if;
      Chunk := Natural'Min (Limit, DP.Title_Length'Last);
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Set_Window_Title,
         DP.Encode_Title
           ((DP.Live_Surface_Name (win.surfaceId),
             DP.Make_Title (if Chunk > 0 then title (title'First .. title'First + Chunk - 1) else ""))),
         wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) or else
        DP.Decode_Status (wireRep, DP.Set_Window_Title) /= DP.Success
      then
         debugPrint ("ui-app: window title request failed" & LF);
         return;
      end if;
      Offset := Chunk;
      while Offset < Limit loop
         Chunk := Natural'Min (Limit - Offset, DP.Title_Length'Last);
         DC.Call_Wire
           (UI_Desktop_Service.Endpoint, CD.Op_Append_Window_Title,
            DP.Encode_Title_Append
              ((DP.Live_Surface_Name (win.surfaceId),
                DP.Make_Title (title (title'First + Offset .. title'First + Offset + Chunk - 1)))),
            wireRep, outcome,
            Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
         if not DC.Succeeded (outcome) or else
           DP.Decode_Status (wireRep, DP.Append_Window_Title) /= DP.Success
         then
            debugPrint ("ui-app: window title append failed" & LF);
            return;
         end if;
         Offset := Offset + Chunk;
      end loop;
   end Set_Title;

   procedure Post_Notification
     (Title  : String;
      Detail : String := "";
      Level  : CuBit.Desktop_Protocol.Notification_Urgency := CuBit.Desktop_Protocol.Notify_Normal)
   is
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
   begin
      if not CuBit.Handles.Valid (UI_Desktop_Service.Endpoint) then
         return;
      end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Post_Notification,
         DP.Encode_Notification (DP.Make_Notification (Title, Detail, Level)),
         wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      pragma Unreferenced (wireRep, outcome);
   end Post_Notification;

   procedure Refresh_Theme is
      Reply_Words : MessageWords;
      Reply_Wire  : DP.Wire_Message;
      Outcome     : DC.Call_Outcome;
      Candidate : Theme_Data.Palette_Colors := Theme_Data.Colors (Current_Theme);
      Revision : Unsigned_64 := 0;
      Valid : Boolean;
   begin
      for Index in Theme_Data.Chunk_Index loop
         DC.Call_Contract_No_Loan
           (UI_Desktop_Service.Endpoint, CD.Op_Get_Appearance,
            [0 => Unsigned_64 (Index), others => 0], 1,
            Reply_Words, Outcome,
            Deadline_Ms  => F.Milliseconds (CALL_TIMEOUT_MS),
            Check_Status => False,
            Reply_Wire   => Reply_Wire);
         if not DC.Succeeded (Outcome) or else
           Reply_Wire.Label /= DP.Code (DP.Get_Appearance) or else
           Reply_Wire.Length /= 4 or else Reply_Wire.Flags /= 0 or else
           Reply_Wire.Reserved /= 0 or else Reply_Words (0) = 0
         then return; end if;
         if Index = 0 then Revision := Reply_Words (0);
         elsif Revision /= Reply_Words (0) then return;
         end if;
         Theme_Data.Merge (Candidate, Index,
           [Reply_Words (1), Reply_Words (2), Reply_Words (3)], Valid);
         if not Valid then return; end if;
      end loop;
      --  Publish only a complete, same-generation snapshot. A later change
      --  already has another notification queued; never install mixed colors.
      Set_Theme (Theme_Data.To_Theme (Candidate));
   end Refresh_Theme;

   procedure Apply_Input_Result
      (win : in out Window;
       decoded : DP.Input_Result;
       event : out Input_Event;
       found : out Boolean)
   is
   begin
      event := (others => <>);
      found := False;
      if win.surfaceId = 0 or else win.inputStopped then
         return;
      end if;

      win.inputMayRemain := False;
      if decoded.Status /= DP.Success then
         if not win.inputErrorReported then
            debugPrint ("ui-app: input request or reply rejected" & LF);
            win.inputErrorReported := True;
         end if;
         if decoded.Status = DP.Bad_Object then
            -- The decoder accepts this only from a valid status response.
            -- Do not clear the surface identity or free uncertain frame loans.
            Report_Stop (win, Surface_Ended, "verdict=" & DP.Status_Code'Image (decoded.Status));
            win.inputStopped := True;
            win.ringCount := 0; win.ringNext := 0;
         end if;
         return;
      end if;
      win.inputErrorReported := False;
      win.inputMayRemain := decoded.Value.More_Pending;
      win.lastEvent := decoded.Value.Serial;
      if decoded.Value.Kind = DP.No_Input then
         return;
      end if;

      event := CuBit.UI.Input.Decode
        ((kind     => DP.Input_Event_Kind'Enum_Rep (decoded.Value.Kind),
          serial   => decoded.Value.Serial,
          payload0 => decoded.Value.Payload0,
          payload1 => decoded.Value.Payload1,
          others   => <>));
      if event.kind = INPUT_CONFIGURE then
         Refresh_Theme;
         win.configStale := True;
         declare
            newW : constant Natural :=
               Content_Size_From_Surface (win, event.payload0, True);
            newH : constant Natural :=
               Content_Size_From_Surface (win, event.payload1, False);
            resized : Boolean;
         begin
            Ensure_Buffer (win, newW, newH, resized);
            event.payload0 := Unsigned_64 (win.width);
            event.payload1 := Unsigned_64 (win.height);
         end;
      elsif event.kind = INPUT_RESYNC then
         Refresh_Theme;
         win.configStale := True;
      end if;
      found := True;
   end Apply_Input_Result;

   procedure Add_Input_Count (Value : in out Unsigned_64; Amount : Unsigned_64 := 1) is
   begin
      Value := (if Amount > Unsigned_64'Last - Value then Unsigned_64'Last else Value + Amount);
   end Add_Input_Count;

   function Input_Statistics (win : Window) return Input_Diagnostics is
      Result : Input_Diagnostics := win.inputStats;
   begin
      Result.Channel_Disabled := not Ring.Is_Open (win.ring);
      Result.Cache_Rejections := Unsigned_64'Max (Result.Cache_Rejections, Ring.Stray_Answers (win.ring));
      return Result;
   end Input_Statistics;

   --  Count, saturating.
   procedure Count (Value : in out Unsigned_64; Amount : Unsigned_64 := 1) renames Add_Input_Count;

   --  Every answer the ring holds: input into the window's event queue,
   --  frame answers to the frame pair; then a backlogged attached present
   --  if a frame slot is free. Never blocks; no system call unless Desktop
   --  sleeps and a request is submitted.
   procedure Ring_Pump (win : in out Window) is
      Tag : Ring.Token;
      Answer : Wire.Result;
      Got, Matched, Refused : Boolean;
      Result : Ring.Submit_Result;
      Ignore : Ring.Token;
      r : CuBit.UI.Rect;
   begin
      if not Ring.Is_Open (win.ring) then
         return;
      end if;
      loop
         Ring.Reap (win.ring, Tag, Answer, Got);
         exit when not Got;
         case Answer.Kind is
            when Wire.Receive_Input =>
               if Answer.Status = DP.Success and then win.ringNext >= win.ringCount then
                  Count (win.inputStats.Successful_Fetches);
                  Count (win.inputStats.Fetched_Events, Unsigned_64 (Answer.Count));
                  win.ringEvents := Answer.Events;
                  win.ringCount := Answer.Count;
                  win.ringNext := 0;
                  win.ringMore := Answer.More;
                  win.ringAcked := Answer.Events (Answer.Count).Serial;
               elsif Answer.Status = DP.Success then
                  --  Never asked for while events wait: dropped.
                  Count (win.inputStats.Cache_Rejections);
               else
                  declare
                     Ignore_Event : Input_Event;
                     Ignore_Found : Boolean;
                  begin
                     --  Bad_Object (the surface is gone) stops the window's
                     --  input; any other refusal is reported once.
                     Apply_Input_Result
                       (win, (if Answer.Status = DP.Bad_Object then (Status => DP.Bad_Object)
                              else (Status => DP.Invalid_Request)), Ignore_Event, Ignore_Found);
                  end;
               end if;
            when Wire.Present =>
               null;
            when Wire.Publish | Wire.Await_Retirement =>
               FP.Note_Answer (win.frames, win.ring, Tag, Answer, Matched, Refused);
               if Refused then
                  --  Perhaps a configuration this window has not seen yet.
                  --  Re-queue full damage so the refused frame is never dropped.
                  win.configStale := True;
                  win.deferredDamage :=
                    CuBit.UI.Union_Rect (win.deferredDamage, Full_Rect (win));
               end if;
         end case;
      end loop;
      if not CuBit.UI.Is_Empty (win.presentBacklog) and then Ring.Can_Submit (win.ring, Wire.Present) then
         r := win.presentBacklog;
         Ring.Submit (win.ring,
           (Kind => Wire.Present, Surface => DP.Live_Surface_Name (win.surfaceId),
            Area => (DP.Pixel_Coordinate (r.x), DP.Pixel_Coordinate (r.y),
                     DP.Pixel_Extent (r.w), DP.Pixel_Extent (r.h)),
            Input_After => win.lastEvent), Ignore, Result);
         if Result = Ring.Queued then
            win.presentBacklog := (others => 0);
         end if;
      end if;
   end Ring_Pump;

   --  Take one received event (More: others follow, here or at Desktop).
   procedure Take_Ring_Input
     (win : in out Window; event : out Input_Event; found : out Boolean) is
   begin
      event := (others => <>); found := False;
      if win.ringNext >= win.ringCount then return; end if;
      win.ringNext := win.ringNext + 1;
      Count (win.inputStats.Delivered_Events);
      declare
         Item : DP.Input_Envelope := win.ringEvents (win.ringNext);
      begin
         Item.More_Pending := win.ringNext < win.ringCount or else win.ringMore;
         Apply_Input_Result (win, (DP.Success, Item), event, found);
      end;
   end Take_Ring_Input;

   --  Keep one input request outstanding while nothing waits here.
   procedure Request_Ring_Input (win : in out Window) is
      Result : Ring.Submit_Result;
      Ignore : Ring.Token;
   begin
      if win.surfaceId = 0 or else win.inputStopped or else win.ringNext < win.ringCount or else
        Ring.Outstanding (win.ring, Wire.Receive_Input) > 0
      then return; end if;
      --  Parking the next request needs no wake: Desktop answers it from
      --  input yet to come, and that input wakes Desktop. Unless Desktop
      --  already holds input for this window (its generation moved since
      --  the last request) or said more was pending: then it must hear now.
      Ring.Submit (win.ring, (Kind => Wire.Receive_Input, Surface => DP.Live_Surface_Name (win.surfaceId),
                              After => win.ringAcked), Ignore, Result, Wake => False);
      if Result = Ring.Queued then
         declare
            Generation : constant Interfaces.Unsigned_32 := Ring.Input_Generation (win.ring);
         begin
            if not win.inputRequested or else Generation /= win.inputGeneration or else win.ringMore then
               Ring.Owe_Skipped_Wake (win.ring);
            end if;
            win.inputGeneration := Generation;
            win.inputRequested := True;
         end;
      end if;
      case Result is
         when Ring.Queued => win.inputStallReported := False;
         when Ring.Full => Report_Stop (win, Wait_Not_Submitted, "ring=full");
         when Ring.Ended => Report_Stop (win, Wait_Not_Submitted, "ring=ended");
      end case;
   end Request_Ring_Input;

   procedure Poll_Cached_Input
     (win : in out Window; event : out Input_Event; found : out Boolean) is
   begin
      event := (others => <>); found := False;
      if win.surfaceId = 0 or else win.inputStopped then return; end if;
      Take_Ring_Input (win, event, found);
   end Poll_Cached_Input;

   --  Poll_Input without the doorbell: Run wakes Desktop once a frame
   --  (Present) or before it sleeps (Ring.Arm), not per request.
   procedure Poll_Ring_Input
      (win : in out Window;
       event : out Input_Event;
       found : out Boolean)
   is
   begin
      event := (others => <>); found := False;
      if win.surfaceId = 0 or else win.inputStopped then return; end if;
      Ring_Pump (win);
      Take_Ring_Input (win, event, found);
      Request_Ring_Input (win);
   end Poll_Ring_Input;

   procedure Poll_Input
      (win : in out Window;
       event : out Input_Event;
       found : out Boolean)
   is
   begin
      Poll_Ring_Input (win, event, found);
      Ring.Flush (win.ring);
   end Poll_Input;

   --  Kernel events (Stop, grant notices) are filed on activity wakes and
   --  drained immediately whenever Readiness.Events advances (zero syscalls
   --  on pure ring frame/input hot paths).
   Last_Events_Produced : CuBit.Readiness.Count := 0;

   --  Sleep until this process has activity (a ring answer Desktop rang
   --  for, a completion, a message) or Deadline (a kernel word). Armed
   --  first: an answer that arrived meanwhile returns at once. One system
   --  call per wake; a kernel notice (the ring's wake) comes back with it.
   --  Need_Frames False: no frame waits on a present's or publication's
   --  answer, so those answers do not wake it (IPC-010: Desktop's
   --  retirement wakes skip an idle window).
   procedure Sleep_For_Activity (win : in out Window; Deadline : Unsigned_64; Woke : out Wake_Result;
                                 Need_Frames : Boolean := True) is
      Notice : aliased Message;
      Slept : constant Unsigned_64 := (if Trace_Wakes then CuBit.Monotonic.Microseconds else 0);
   begin
      Ensure_UI_Waker;
      if not Ring.Arm (win.ring, Skip_Frames => not Need_Frames) then
         Woke := Work_Available;
         if Trace_Wakes then
            Wake_Trace := (CuBit.UI.App.Answer_Waiting, Slept, Slept,
                           (if Deadline = Wait_Forever then 0 else Deadline));
         end if;
         return;
      end if;
      Wait_For_Activity_Or_Event (Deadline, Notice, Woke);
      if Trace_Wakes then
         Wake_Trace := ((case Woke is
                           when Event_Taken => CuBit.UI.App.Notice,
                           when Work_Available => CuBit.UI.App.Work,
                           when Deadline_Reached => CuBit.UI.App.Deadline,
                           when CuBit.Messages.Unavailable => CuBit.UI.App.Unavailable),
                        Slept, CuBit.Monotonic.Microseconds,
                        (if Deadline = Wait_Forever then 0 else Deadline));
      end if;
      Ring.Disarm (win.ring);
      case Woke is
         when Event_Taken =>
            if CuBit.Process_Events.Has_Room then
               CuBit.Process_Events.File (Notice);
            end if;
            Last_Events_Produced := CuBit.Readiness.Produced (CuBit.Readiness.Events);
         when Work_Available =>
            --  Kernel notices and events go to their one reader.
            CuBit.Process_Events.Poll;
            if CuBit.Process_Events.Has_Room then
               Last_Events_Produced := CuBit.Readiness.Produced (CuBit.Readiness.Events);
            end if;
         when Deadline_Reached | Unavailable =>
            null;
      end case;
   end Sleep_For_Activity;

   procedure Wait_Input_Until
      (win : in out Window;
       deadline : Unsigned_64;
       event : out Input_Event;
       found : out Boolean)
   is
      Woke : Wake_Result;
      PEER_POLL_MS : constant := 500;
   begin
      loop
         Poll_Input (win, event, found);
         exit when found or else win.surfaceId = 0 or else win.inputStopped;
         if not Ring.Is_Open (win.ring) or else Ring.Peer_Gone (win.ring) then
            declare
               Reconnected : Boolean;
            begin
               Reconnect_Window (win, Reconnected);
               if Reconnected then
                  event := (kind => INPUT_RESYNC, others => <>);
                  found := True;
                  exit;
               end if;
               exit;
            end;
         end if;
         exit when deadline /= 0 and then CuBit.Published_Clock.Milliseconds >= deadline;
         declare
            Health_At : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds + PEER_POLL_MS;
            Wait_At   : constant Unsigned_64 :=
              (if deadline = 0 then Health_At else Unsigned_64'Min (deadline, Health_At));
         begin
            Sleep_For_Activity (win, Wait_At, Woke);
         end;
         if Woke = Unavailable then
            Report_Stop (win, Activity_Unavailable);
            exit;
         end if;
      end loop;
   end Wait_Input_Until;

   procedure Wait_Input
      (win : in out Window;
       event : out Input_Event;
       found : out Boolean)
   is
   begin
      Wait_Input_Until (win, 0, event, found);
   end Wait_Input;

   function Cached_Input_Count (win : Window) return Natural is
     (win.ringCount - win.ringNext);

   function Input_May_Remain (win : Window) return Boolean is
     (win.inputMayRemain or else win.ringNext < win.ringCount);

   function Request_Pointer_Cursor
      (win : Window; cursor : CuBit.UI.Pointer_Cursor_Style)
      return Boolean
   is
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
   begin
      if win.surfaceId = 0 then
         return False;
      end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Set_Pointer_Cursor,
         DP.Encode_Cursor
           ((DP.Live_Surface_Name (win.surfaceId),
             (case cursor is
                when Pointer_Default => DP.Default_Cursor,
                when Pointer_Text => DP.Text_Cursor,
                when Pointer_Resize_Horizontal => DP.Horizontal_Resize_Cursor,
                when Pointer_Resize_Vertical => DP.Vertical_Resize_Cursor,
                when Pointer_Resize_Diagonal => DP.Diagonal_Resize_Cursor,
                when Pointer_Hand => DP.Hand_Cursor))),
         wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) then
         return False;
      end if;
      return DP.Decode_Status (wireRep, DP.Set_Pointer_Cursor) = DP.Success;
   end Request_Pointer_Cursor;

   procedure Set_Pointer_Cursor
      (win : Window; cursor : CuBit.UI.Pointer_Cursor_Style) is
   begin
      if not Request_Pointer_Cursor (win, cursor) then
         debugPrint ("ui-app: pointer cursor request failed" & LF);
      end if;
   end Set_Pointer_Cursor;

   procedure Configure_Layer
      (win                 : Window;
       role                : CuBit.Desktop_Protocol.Layer_Role;
       anchor              : CuBit.Desktop_Protocol.Layer_Anchor := CuBit.Desktop_Protocol.Anchor_Free;
       marginLeft          : CuBit.Desktop_Protocol.Layer_Margin := 0;
       marginTop           : CuBit.Desktop_Protocol.Layer_Margin := 0;
       marginRight         : CuBit.Desktop_Protocol.Layer_Margin := 0;
       marginBottom        : CuBit.Desktop_Protocol.Layer_Margin := 0;
       exclusiveEdge       : CuBit.Desktop_Protocol.Layer_Exclusive_Edge := CuBit.Desktop_Protocol.Edge_None;
       exclusiveThickness  : CuBit.Desktop_Protocol.Layer_Exclusive_Thickness := 0;
       inputMode           : CuBit.Desktop_Protocol.Layer_Input_Mode := CuBit.Desktop_Protocol.Input_Interactive;
       focusPolicy         : CuBit.Desktop_Protocol.Layer_Focus_Policy := CuBit.Desktop_Protocol.Focus_Normal;
       alphaMode           : CuBit.Desktop_Protocol.Layer_Alpha_Mode := CuBit.Desktop_Protocol.Alpha_Opaque;
       attachSurface       : CuBit.Desktop_Protocol.Surface_Name := 0;
       admitted            : out Boolean)
   is
      req : DP.Layer_Config_Request;
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
      res : DP.Layer_Config_Result;
   begin
      admitted := False;
      if win.surfaceId = 0 then
         return;
      end if;
      req :=
        (Surface             => DP.Live_Surface_Name (win.surfaceId),
         Role                => role,
         Anchor              => anchor,
         Exclusive_Edge      => exclusiveEdge,
         Exclusive_Thickness => exclusiveThickness,
         Input_Mode          => inputMode,
         Focus_Policy        => focusPolicy,
         Alpha_Mode          => alphaMode,
         Margin_Left         => marginLeft,
         Margin_Top          => marginTop,
         Margin_Right        => marginRight,
         Margin_Bottom       => marginBottom,
         Attach_Surface      => attachSurface);
      if not DP.Valid_Layer_Config (req) then
         return;
      end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Configure_Layer,
         DP.Encode_Layer_Config (req), wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) then
         return;
      end if;
      res := DP.Decode_Layer_Config_Result (wireRep);
      admitted := res.Status = DP.Success;
   end Configure_Layer;

   procedure Set_Input_Region
      (win      : Window;
       index    : CuBit.Desktop_Protocol.Input_Region_Index;
       count    : CuBit.Desktop_Protocol.Input_Region_Count;
       area     : CuBit.UI.Rect;
       accepted : out Boolean)
   is
      req : DP.Input_Region_Request;
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
   begin
      accepted := False;
      if win.surfaceId = 0 then
         return;
      end if;
      req :=
        (Surface => DP.Live_Surface_Name (win.surfaceId),
         Index   => index,
         Count   => count,
         Area    => (DP.Pixel_Coordinate (Natural'Min (area.x, Natural (DP.Pixel_Coordinate'Last))),
                     DP.Pixel_Coordinate (Natural'Min (area.y, Natural (DP.Pixel_Coordinate'Last))),
                     DP.Pixel_Extent (Natural'Min (area.w, Natural (DP.Pixel_Extent'Last))),
                     DP.Pixel_Extent (Natural'Min (area.h, Natural (DP.Pixel_Extent'Last)))));
      if not DP.Valid_Input_Region (req) then
         return;
      end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Set_Input_Regions,
         DP.Encode_Input_Region (req), wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) then
         return;
      end if;
      accepted := DP.Decode_Status (wireRep, DP.Set_Input_Regions) = DP.Success;
   end Set_Input_Region;

   procedure Report_Text_Input
      (win   : Window;
       hint  : CuBit.Desktop_Protocol.Input_Method_Hint;
       caret : CuBit.UI.Rect)
   is
      req : DP.Text_Input_Report_Request;
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
   begin
      if win.surfaceId = 0 then
         return;
      end if;
      req :=
        (Surface => DP.Live_Surface_Name (win.surfaceId),
         Hint    => hint,
         Caret   => (DP.Pixel_Coordinate (Natural'Min (caret.x, Natural (DP.Pixel_Coordinate'Last))),
                     DP.Pixel_Coordinate (Natural'Min (caret.y, Natural (DP.Pixel_Coordinate'Last))),
                     DP.Pixel_Extent (Natural'Min (caret.w, Natural (DP.Pixel_Extent'Last))),
                     DP.Pixel_Extent (Natural'Min (caret.h, Natural (DP.Pixel_Extent'Last)))));
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Report_Text_Input,
         DP.Encode_Text_Input_Report (req), wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      pragma Unreferenced (wireRep, outcome);
   end Report_Text_Input;

   procedure Inject_IME_Text
      (win       : Window;
       codepoint : Interfaces.Unsigned_32;
       accepted  : out Boolean)
   is
      req : DP.IME_Inject_Request;
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
   begin
      accepted := False;
      if win.surfaceId = 0 or else not DP.Valid_IME_Codepoint (codepoint) then
         return;
      end if;
      req :=
        (Surface   => DP.Live_Surface_Name (win.surfaceId),
         Action    => DP.IME_Commit_Text,
         Codepoint => codepoint,
         Key       => DP.No_HID_Usage,
         Modifiers => (others => <>));
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Inject_Input_Method,
         DP.Encode_IME_Inject (req), wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) then
         return;
      end if;
      accepted := DP.Decode_Status (wireRep, DP.Inject_Input_Method) = DP.Success;
   end Inject_IME_Text;

   procedure Inject_IME_Key
      (win       : Window;
       usage     : CuBit.Desktop_Protocol.HID_Usage;
       modifiers : CuBit.Desktop_Protocol.Modifier_Payload := (others => <>);
       accepted  : out Boolean)
   is
      req : DP.IME_Inject_Request;
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
   begin
      accepted := False;
      if win.surfaceId = 0 then
         return;
      end if;
      req :=
        (Surface   => DP.Live_Surface_Name (win.surfaceId),
         Action    => DP.IME_Commit_Key,
         Codepoint => 16#0020#,
         Key       => usage,
         Modifiers => modifiers);
      if not DP.Valid_IME_Inject (req) then
         return;
      end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Inject_Input_Method,
         DP.Encode_IME_Inject (req), wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) then
         return;
      end if;
      accepted := DP.Decode_Status (wireRep, DP.Inject_Input_Method) = DP.Success;
   end Inject_IME_Key;

   procedure Query_IME_State
      (win    : Window;
       result : out CuBit.Desktop_Protocol.IME_Query_Result)
   is
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
   begin
      if win.surfaceId = 0 then
         result := (Status => DP.Bad_State);
         return;
      end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Query_Input_Method,
         DP.Encode_IME_Query (DP.Live_Surface_Name (win.surfaceId)), wireRep, outcome,
         Deadline_Ms => F.Milliseconds (CALL_TIMEOUT_MS), Check_Status => False);
      if not DC.Succeeded (outcome) then
         result := (Status => DP.Bad_State);
         return;
      end if;
      result := DP.Decode_IME_Query_Result (wireRep);
   end Query_IME_State;

   procedure Present
      (win : in out Window; damage : CuBit.UI.Rect)
   is
      r : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Canvas (win), damage);
      accepted : Boolean;
      Watermark : Unsigned_64;
   begin
      if win.surfaceId = 0 or else win.inputStopped or else CuBit.UI.Is_Empty (r) then
         Cancel_Paint (win);
         return;
      end if;

      if win.protectedFrames then
         Watermark := (if win.provenanceHealthy and IP.Painting (win.provenance)
                       then IP.Frozen (win.provenance) else 0);
         FP.Publish (win.frames, win.ring, (r.x, r.y, r.x + r.w, r.y + r.h), accepted, Watermark);
         Ring.Flush (win.ring);
         if Trace_Wakes then
            Publish_Trace := (CuBit.Monotonic.Microseconds,
                              Unsigned_64 (r.w) * Unsigned_64 (r.h), accepted);
         end if;
         IP.End_Paint (win.provenance, accepted, Watermark);
         if not accepted then
            win.configStale := True;
            win.deferredDamage :=
              CuBit.UI.Union_Rect (win.deferredDamage, Full_Rect (win));
         elsif not win.firstManagedFrame then
            win.firstManagedFrame := True;
            debugPrint ("ui-app: protected frame published" & LF);
         end if;
         return;
      end if;

      --  The attached buffer: one Present in the ring (answered once Desktop
      --  has drawn it). With every frame slot taken, the damage waits and
      --  goes with the next free slot (Ring_Pump): never an unbounded queue.
      win.presentBacklog := CuBit.UI.Union_Rect (win.presentBacklog, r);
      Ring_Pump (win);
      --  The frame is complete: one wake for all it queued, if Desktop sleeps.
      Ring.Flush (win.ring);
   end Present;

   function Wheel_Taken (interaction : Pointer_Interaction; event : Input_Event) return Boolean is
     (event.kind = INPUT_POINTER_WHEEL and then interaction.wheelTaken);

   procedure Apply_Pointer_Event
      (interaction : in out Pointer_Interaction;
       ui : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       win : Window;
       event : Input_Event;
       dirty : in out CuBit.UI.Rect;
       repaint : Pointer_Repaint_Policy := Repaint_Changed_Controls)
   is
      x, y : Natural;
      hit : CuBit.UI.Controls.Control_ID;
      down : Boolean;
      retainedChanged : Boolean := False;
      retainedHandled : Boolean := False;

      procedure Mark_Visual (id : CuBit.UI.Controls.Control_ID) is
      begin
         CuBit.UI.Controls.Mark_Visual_Dirty (dirty, controls, id);
      end Mark_Visual;

      procedure Mark_Action (id : CuBit.UI.Controls.Control_ID) is
      begin
         CuBit.UI.Controls.Mark_Action_Dirty (dirty, controls, id);
      end Mark_Action;

      procedure Mark_Hover_Transition
         (next : CuBit.UI.Controls.Control_ID)
      is
      begin
         if next /= interaction.hovered then
            Mark_Visual (interaction.hovered);
            Mark_Visual (next);
         end if;
         interaction.hovered := next;
      end Mark_Hover_Transition;

      procedure Update_Cursor
         (control : CuBit.UI.Controls.Control_ID)
      is
         nextCursor : constant CuBit.UI.Pointer_Cursor_Style :=
           CuBit.UI.Controls.Cursor (controls, control);
      begin
         if nextCursor /= interaction.cursor and then
           Request_Pointer_Cursor (win, nextCursor)
         then
            interaction.cursor := nextCursor;
         end if;
      end Update_Cursor;
   begin
      interaction.wheelTaken := False;
      if event.kind = INPUT_RESYNC then
         x := Natural (event.payload0 and 16#FFFF_FFFF#);
         y := Natural (Shift_Right (event.payload0, 32));
         hit := CuBit.UI.Controls.Hit (controls, x, y);
         down := (event.payload1 and 1) /= 0;
         CuBit.UI.Controls.Dispatch_Pointer
           (controls, interaction.captured,
            CuBit.UI.Controls.Pointer_Cancel, x, y,
            retainedChanged, retainedHandled);
         interaction.captured := CuBit.UI.Controls.NO_CONTROL;
         interaction.hovered := hit;
         CuBit.UI.State.Resynchronize_Pointer (ui, x, y, down);
         Update_Cursor (hit);
         dirty := CuBit.UI.Union_Rect (dirty, Full_Rect (win));
         return;
      end if;

      if event.kind /= INPUT_POINTER_MOVE and then
         event.kind /= INPUT_POINTER_DOWN and then
         event.kind /= INPUT_POINTER_UP and then
         event.kind /= INPUT_POINTER_WHEEL
      then
         return;
      end if;

      x := Natural (event.payload0 and 16#FFFF_FFFF#);
      y := Natural (Shift_Right (event.payload0, 32));

      if not CuBit.UI.Controls.Is_Valid (controls) then
         if interaction.controlsValid then
            declare
               Diag : constant String :=
                 "ui-app: invalid control map (conflict_id="
                 & CuBit.UI.Controls.Control_ID'Image (CuBit.UI.Controls.Conflict_ID (controls))
                 & ", overflow="
                 & Boolean'Image (CuBit.UI.Controls.Overflowed (controls))
                 & "); input disabled";
            begin
               debugPrint (Diag & LF);
               CuBit.Log.Warning (Diag);
            end;
         end if;
         interaction.controlsValid := False;
         interaction.captured := CuBit.UI.Controls.NO_CONTROL;
         interaction.hovered := CuBit.UI.Controls.NO_CONTROL;
         CuBit.UI.State.Resynchronize_Pointer
           (ui, x, y,
            (if event.kind = INPUT_POINTER_MOVE
             then (event.payload1 and 1) /= 0
             else event.kind = INPUT_POINTER_DOWN));
         ui.pointer.enabled := False;
         Update_Cursor (CuBit.UI.Controls.NO_CONTROL);
         dirty := CuBit.UI.Union_Rect (dirty, Full_Rect (win));
         return;
      end if;
      interaction.controlsValid := True;
      hit := CuBit.UI.Controls.Hit (controls, x, y);

      if event.kind = INPUT_POINTER_MOVE then
         down := (event.payload1 and 1) /= 0;
         CuBit.UI.State.Set_Pointer (ui, x, y, down);
         if down then
            CuBit.UI.Controls.Dispatch_Pointer
              (controls, interaction.captured,
               CuBit.UI.Controls.Pointer_Move, x, y,
               retainedChanged, retainedHandled);
         end if;
         if repaint = Repaint_Every_Motion then
            dirty := CuBit.UI.Union_Rect (dirty, Full_Rect (win));
            interaction.hovered := hit;
            Update_Cursor
              ((if down then interaction.captured else hit));
         else
            Mark_Hover_Transition (hit);
            if down then
               if retainedHandled then
                  if retainedChanged then
                     Mark_Action (interaction.captured);
                  end if;
               elsif CuBit.UI.Controls.Has_Continuous_Action
                    (controls, interaction.captured)
               then
                  --  Splitters, sliders, and scrollbar thumbs can change
                  --  continuously while captured. Click controls cannot;
                  --  repainting their containing view for held motion only
                  --  adds latency and presentation traffic.
                  Mark_Action (interaction.captured);
               end if;
               Update_Cursor (interaction.captured);
            else
               Update_Cursor (hit);
            end if;
         end if;
      elsif event.kind = INPUT_POINTER_DOWN then
         if interaction.captured /= CuBit.UI.Controls.NO_CONTROL then
            CuBit.UI.Controls.Dispatch_Pointer
              (controls, interaction.captured,
               CuBit.UI.Controls.Pointer_Cancel, x, y,
               retainedChanged, retainedHandled);
            Mark_Visual (interaction.captured);
         end if;
         Mark_Hover_Transition (hit);
         interaction.captured := hit;
         Update_Cursor (hit);
         CuBit.UI.State.Set_Pointer
           (ui, x, y, True, pressed => True);
         CuBit.UI.Controls.Dispatch_Pointer
           (controls, hit, CuBit.UI.Controls.Pointer_Press, x, y,
            retainedChanged, retainedHandled);
         --  Sliders, scrollbars, and splitters can change their value on the
         --  pressed frame.  Their registered action region must therefore be
         --  rendered immediately; buttons with local actions simply register
         --  their own bounds.
         if retainedHandled and then retainedChanged then
            Mark_Action (hit);
         elsif retainedHandled then
            Mark_Visual (hit);
         elsif CuBit.UI.Controls.Has_Continuous_Action (controls, hit) then
            Mark_Action (hit);
         else
            Mark_Visual (hit);
         end if;
      elsif event.kind = INPUT_POINTER_UP then
         CuBit.UI.Controls.Dispatch_Pointer
           (controls, interaction.captured,
            CuBit.UI.Controls.Pointer_Release, x, y,
            retainedChanged, retainedHandled);
         if retainedHandled and then retainedChanged then
            Mark_Action (interaction.captured);
         elsif retainedHandled then
            Mark_Visual (interaction.captured);
         elsif CuBit.UI.Controls.Has_Continuous_Action
              (controls, interaction.captured)
         then
            Mark_Action (interaction.captured);
         else
            Mark_Visual (interaction.captured);
         end if;
         Mark_Hover_Transition (hit);
         CuBit.UI.State.Set_Pointer
           (ui, x, y, False, released => True);
         interaction.captured := CuBit.UI.Controls.NO_CONTROL;
         Update_Cursor (hit);
      else
         --  Wheel payload1 is a signed delta, not a button mask. Keep the
         --  existing button state while updating hover for wheel-at-pointer.
         CuBit.UI.State.Set_Pointer (ui, x, y, ui.pointer.down);
         Mark_Hover_Transition (hit);
         Update_Cursor (hit);
         --  UI-035: the scroll container under the pointer takes the
         --  wheel; the app sees it only when none does.
         declare
            wheelDamage : CuBit.UI.Rect;
         begin
            CuBit.UI.Controls.Route_Wheel
              (controls, x, y, CuBit.UI.Input.Pointer_Wheel_Delta (event), interaction.wheelTaken, wheelDamage);
            if not CuBit.UI.Is_Empty (wheelDamage) then
               dirty := CuBit.UI.Union_Rect (dirty, wheelDamage);
            end if;
         end;
      end if;
   end Apply_Pointer_Event;

   procedure Run (win : in out Window)
   is
      running : Boolean := True;
      drainLimit : constant Natural := 32;
      dirtyBatchLimit : constant Natural := 4;
      pointer : Pointer_Interaction;
      pendingEvent : Input_Event;
      hasPendingEvent : Boolean := False;
      pendingActivity : Boolean := False;
      --  Run stopped the window for a reason it reported (Report_Stop).
      abnormal : Boolean := False;
      procedure Paint (Damage : CuBit.UI.Rect) is
         Repair : CuBit.UI.Rect;
         Ready : Boolean;
      begin
         Begin_Paint (win, Damage, Repair, Ready);
         if not Ready then return; end if;
         Render (win, Repair);
         if CuBit.UI.State.Followup_Render_Requested (ui) then
            Cancel_Paint (win);
            Begin_Paint (win, Full_Rect (win), Repair, Ready);
            if not Ready then return; end if;
            Render (win, Repair);
         end if;
         Present (win, Repair);
      end Paint;
      --  procmgr's Stop (PWR-003): the kernel's control event becomes a
      --  System_Shutdown close request, after the app's recovery hook.
      --  Grant events taken on the way are filed back (none is lost).
      procedure Take_Stop is
         Item : CuBit.Control_Events.Event;
         Found : Boolean;
         Stop_Seen : Boolean := False;
         Kept : array (1 .. CuBit.Process_Events.Kept_Events) of CuBit.Control_Events.Event;
         Kept_Count : Natural := 0;
         dirty : CuBit.UI.Rect := (others => 0);
         use type CuBit.Control_Events.Event_Kind, CuBit.Control_Events.Control_Kind;
         use type CuBit.Readiness.Count;
         Now_Produced : constant CuBit.Readiness.Count :=
           CuBit.Readiness.Produced (CuBit.Readiness.Events);
      begin
         if Now_Produced /= Last_Events_Produced then
            CuBit.Process_Events.Poll;
            if CuBit.Process_Events.Has_Room then
               Last_Events_Produced := Now_Produced;
            end if;
         end if;
         loop
            CuBit.Process_Events.Next_Filed (Item, Found);
            exit when not Found;
            if Item.Kind = CuBit.Control_Events.Control then
               Stop_Seen := Stop_Seen or else Item.Control = CuBit.Control_Events.Stop;
            elsif Item.Kind in CuBit.Control_Events.Grant_Revoked | CuBit.Control_Events.Grant_Returned then
               --  The window's ring ending (Desktop closed it, or Desktop
               --  is gone) is the toolkit's; every other grant event is
               --  filed back for the program.
               declare
                  Ring_Ends : Boolean;
               begin
                  Ring.Note_Event (win.ring, Item, Ring_Ends);
                  if not Ring_Ends and then Kept_Count < Kept'Last then
                     Kept_Count := Kept_Count + 1;
                     Kept (Kept_Count) := Item;
                  end if;
               end;
            end if;
         end loop;
         for K in 1 .. Kept_Count loop
            exit when not CuBit.Process_Events.Has_Room;
            declare
               M : Message := NULL_MESSAGE;
            begin
               M.tag := (label => (if Kept (K).Kind = CuBit.Control_Events.Grant_Revoked
                                   then CuBit.Control_Events.Grant_Revoked_Label
                                   else CuBit.Control_Events.Grant_Returned_Label),
                         length => CuBit.Control_Events.Grant_Event_Words,
                         protocol => 0, ipc => <>, reserved => 0);
               M.words (0) := Kept (K).Slot;
               M.words (1) := Kept (K).Generation;
               M.words (2) := CuBit.Process_IDs.To_Word (Kept (K).Peer);
               CuBit.Process_Events.File (M);
            end;
         end loop;
         if Stop_Seen and then running then
            debugPrint ("ui-app: Stop received: closing (System_Shutdown)" & LF);
            Save_Recovery (win, CuBit.UI.Input.System_Shutdown);
            Handle_Event (win, CuBit.UI.Input.Close_Event (CuBit.UI.Input.System_Shutdown), dirty, running);
            --  Shutdown never waits on an app: it ends whatever it chose.
            running := False;
         end if;
      end Take_Stop;
   begin
      if not Is_Open (win) then
         return;
      end if;

      Paint (Full_Rect (win));

      while running and then Is_Open (win) and then not win.inputStopped loop
         Take_Stop;
         exit when not running;
         if not Ring.Is_Open (win.ring) or else Ring.Peer_Gone (win.ring) then
            declare
               Reconnected : Boolean;
            begin
               Reconnect_Window (win, Reconnected);
               if Reconnected then
                  Paint (Full_Rect (win));
               else
                  Report_Stop (win, Ring_Ended);
                  abnormal := True;
                  exit;
               end if;
            end;
         end if;
         declare
            dirty : CuBit.UI.Rect := (others => 0);
            dirtyEvents : Natural := 0;
         begin
            for i in 1 .. drainLimit loop
               declare
                  event : Input_Event;
                  found : Boolean;
                  fromWait : constant Boolean := hasPendingEvent;
               begin
                  if hasPendingEvent then
                     event := pendingEvent;
                     found := True;
                     hasPendingEvent := False;
                  else
                     Poll_Ring_Input (win, event, found);
                  end if;
                  exit when not found;

                  --  Press/release/wheel events are ordering barriers for
                  --  immediate-mode widgets.  Render accumulated motion while
                  --  the prior button state is still active; otherwise a
                  --  move followed by release in one drain batch makes a
                  --  splitter lose its final position and visual update.
                  if not CuBit.UI.Is_Empty (dirty) and then
                    (event.kind = INPUT_POINTER_DOWN or else
                     event.kind = INPUT_POINTER_UP or else
                     event.kind = INPUT_POINTER_WHEEL)
                  then
                     pendingEvent := event;
                     hasPendingEvent := True;
                     exit;
                  end if;

                  if not CuBit.UI.Is_Empty (dirty) then
                     dirtyEvents := dirtyEvents + 1;
                  end if;

                  Begin_Input_Event (win, event);
                  if event.kind = INPUT_CONFIGURE or else event.kind = INPUT_RESYNC then
                     dirty := Full_Rect (win);
                  end if;
                  Apply_Pointer_Event
                    (pointer, ui, controls, win, event, dirty,
                     pointerRepaint);
                  --  A wheel a scroll container took is not the app's too.
                  if not Wheel_Taken (pointer, event) then
                     Handle_Event (win, event, dirty, running);
                  end if;
                  Finish_Input_Event (win, event);
                  exit when not running;
                  --  Keyboard, wheel, configuration, and application-defined
                  --  events may change which controls exist or where they are
                  --  placed.  Rebuild the immediate-mode control map before
                  --  dispatching another queued event against it. Pointer
                  --  motion is the only event class safe to coalesce here.
                  exit when event.kind /= INPUT_POINTER_MOVE and then
                            not CuBit.UI.Is_Empty (dirty);
                  --  A blocking wait reply tells us whether another event was
                  --  already queued. If not, avoid an immediately-following
                  --  empty poll and return to the atomic wait path. An event
                  --  arriving after the reply will wake that wait normally.
                  exit when fromWait and then not Input_May_Remain (win);
                  --  Immediate-mode controls must observe a pressed frame
                  --  before release. This also makes depressed feedback
                  --  deterministic even when the input queue is busy.
                  exit when
                    (event.kind = INPUT_POINTER_DOWN or else
                     event.kind = INPUT_POINTER_UP) and then
                    not CuBit.UI.Is_Empty (dirty);
                  exit when not CuBit.UI.Is_Empty (dirty) and then
                            dirtyEvents >= dirtyBatchLimit;
               end;
            end loop;

            if not CuBit.UI.Is_Empty (dirty) or else
              (win.protectedFrames and then (FP.Pending (win.frames) or else not CuBit.UI.Is_Empty (win.deferredDamage)))
            then
               Paint (dirty);
            end if;

            --  Events already received are taken first: sleeping with some
            --  still here would wait for an answer that is not coming.
            if running and then not win.inputStopped and then not hasPendingEvent and then
              Cached_Input_Count (win) = 0
            then
               --  Sleep until the ring answers (input, a frame's receipt or
               --  retirement), a completion of the program's own, or its
               --  deadline. Input already queued at Desktop answers the
               --  request at once; a busy window never sleeps and so never
               --  makes a call for its frames or input.
               declare
                  appDeadline : constant Unsigned_64 := Next_Deadline;
                  now : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds;
                  --  Back pressure: a frame waits for Desktop to let go of
                  --  a buffer (its answer is coming through the ring).
                  --  Timed work that is due only adds damage meanwhile, so
                  --  the loop sleeps for that answer instead of spinning.
                  blocked : constant Boolean := Frame_Pending (win) and then FP.Awaiting (win.frames);
                  --  A frame waiting on nothing the ring will answer (no
                  --  slot was free to ask) is retried shortly.
                  deadline : constant Unsigned_64 :=
                    (if blocked then 0
                     else Client_Frame_Wakeup.Deadline
                       (now, appDeadline,
                        Frame_Pending (win) and then Ring.Outstanding (win.ring, Wire.Present) = 0));
                  timerDirty : CuBit.UI.Rect := (others => 0);
                  woke : Wake_Result;
               begin
                  if Activity_Wait and then pendingActivity and then not blocked then
                     pendingActivity := False;
                     On_Activity (win, timerDirty, running);
                  elsif appDeadline /= 0 and then now >= appDeadline and then not blocked then
                     On_Deadline (win, timerDirty, running);
                  else
                     Request_Ring_Input (win);
                     declare
                        Health_At : constant Unsigned_64 := now + 500;
                        Sleep_At  : constant Unsigned_64 :=
                          (if deadline = 0 then Health_At else Unsigned_64'Min (deadline, Health_At));
                     begin
                        Sleep_For_Activity (win, Sleep_At, woke, Need_Frames => blocked);
                     end;
                     if woke = Unavailable then
                        Report_Stop (win, Activity_Unavailable);
                        abnormal := True;
                        running := False;
                     elsif not Ring.Is_Open (win.ring) or else Ring.Peer_Gone (win.ring) then
                        declare
                           Reconnected : Boolean;
                        begin
                           Reconnect_Window (win, Reconnected);
                           if Reconnected then
                              timerDirty := Full_Rect (win);
                           else
                              Report_Stop (win, Ring_Ended);
                              abnormal := True;
                              running := False;
                           end if;
                        end;
                     end if;
                     if Activity_Wait and then running and then woke = Work_Available then
                        if not blocked then
                           pendingActivity := False;
                           On_Activity (win, timerDirty, running);
                        else
                           pendingActivity := True;
                        end if;
                     end if;
                     if running and then appDeadline /= 0 and then
                       CuBit.Published_Clock.Milliseconds >= appDeadline and then not blocked
                     then
                        On_Deadline (win, timerDirty, running);
                     end if;
                  end if;
                  if running and then not CuBit.UI.Is_Empty (timerDirty) then Paint (timerDirty); end if;
               end;
            end if;
         end;
      end loop;
      --  A stop the user did not ask for was reported: let logstore take
      --  the record before the program exits.
      if abnormal or else win.inputStopped then CuBit.Log.Flush; end if;
   end Run;

   procedure Close (win : in out Window) is
      wireRep : DP.Wire_Message;
      outcome : DC.Call_Outcome;
      revoked : Boolean;
   begin
      Cancel_Paint (win);
      if win.sentBye then
         if win.protectedFrames then FP.Close (win.frames, revoked); end if;
         return;
      end if;

      -- Close this surface only; sibling windows share the process endpoint.
      -- Failure retains the window and every uncertain frame loan for retry.
      if win.surfaceId = 0 then return; end if;
      DC.Call_Wire
        (UI_Desktop_Service.Endpoint, CD.Op_Destroy_Surface,
         DP.Encode_Destroy ((Surface => DP.Surface_Name (win.surfaceId))),
         wireRep, outcome,
         Deadline_Ms  => F.Milliseconds (CALL_TIMEOUT_MS),
         Check_Status => False);
      if not DC.Succeeded (outcome) or else
        DP.Decode_Status (wireRep, DP.Destroy_Surface) /= DP.Success
      then
         debugPrint ("ui-app: surface destroy failed; retaining window state" & LF);
         return;
      end if;
      if win.protectedFrames then FP.Close (win.frames, revoked);
      elsif win.bufferPages /= 0 then CuBit.Memory_Loans.Close (win.bufferLoan);
      end if;
      win.bufferPages := 0;
      win.bufferAddr := System.Null_Address;
      win.surfaceId := 0;
      win.sentBye := True;
      Ring.Close (win.ring);
      win.ringCount := 0; win.ringNext := 0;
      win.presentBacklog := (others => 0);
   end Close;
end CuBit.UI.App;
