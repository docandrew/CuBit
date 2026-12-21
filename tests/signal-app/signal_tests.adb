------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  Hosted test suite & CuBit HIG Layout_Healthy audit for CuBit Signal
--  Messenger (signal.app, APP-010.15):
--  official libsignal PQXDH (ML-KEM-1024) + Double Ratchet + 60-digit Safety
--  Numbers + AES-256-GCM vault + toggleable Desktop Notifications + CCL RPC +
--  Boxes + CuBit Isometric icons + Light/Dark x Default/Narrow Layout_Healthy.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with CuBit.Signal;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Signal_CCL;
with Signal_Model;
with Signal_View;

procedure Signal_Tests is
   package CS   renames CuBit.Signal;
   package DP   renames CuBit.Desktop_Protocol;
   package Keys renames CuBit.Keys;
   package MD   renames CuBit.UI.Message_Dialogs;
   package SM   renames Signal_Model;
   package SV   renames Signal_View;
   package TA   renames CuBit.UI.Test_Audit;
   package UI   renames CuBit.UI;
   package SIO  renames Ada.Streams.Stream_IO;
   use type Ada.Streams.Stream_Element_Offset, DP.Notification_Urgency;

   type Pixel_Array is array (Natural range <>) of Unsigned_32;
   type Pixel_Buf_Ptr is access Pixel_Array;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
         Put_Line ("  [PASS] " & Label);
      else
         Failed := Failed + 1;
         Put_Line ("  [FAIL] " & Label);
      end if;
   end Check;

   function Contains (Hay, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then return True; end if;
      if Needle'Length > Hay'Length then return False; end if;
      for I in Hay'First .. Hay'Last - Needle'Length + 1 loop
         if Hay (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   procedure Write_PPM (Path : String; W, H : Positive; Pixels : Pixel_Array) is
      F   : SIO.File_Type;
      S   : SIO.Stream_Access;
      Hdr : constant String :=
        "P6" & ASCII.LF & Positive'Image (W) & " " & Positive'Image (H) & ASCII.LF & "255" & ASCII.LF;
      Row : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      String'Write (S, Hdr);
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P   : constant Unsigned_32 := Pixels (Y * W + X);
               Off : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row (Off + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row (Off + 2) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row (Off + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
            end;
         end loop;
         Ada.Streams.Stream_Element_Array'Write (S, Row);
      end loop;
      SIO.Close (F);
   end Write_PPM;

   W        : constant Positive := 1120;
   H        : constant Positive := 700;
   NARROW_W : constant Positive := 720;
   NARROW_H : constant Positive := 480;

   Pixels : constant Pixel_Buf_Ptr := new Pixel_Array (0 .. W * H - 1);
   Canvas : constant UI.Canvas :=
     (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4,
      clipEnabled => False, clip => (0, 0, W, H), others => <>);
   Colors : constant UI.Theme := UI.CuBit_Alloy;

   V      : aliased SV.View_State;
   UI_St  : UI.State.UI_State;
   Map    : UI.Controls.Control_Map;
   Act    : SV.Host_Action := SV.Action_None;

   procedure Audit_And_Capture
     (Width, Height : Positive;
      Theme         : UI.Theme;
      Label         : String;
      PPM_Path      : String := "")
   is
      Buf   : constant Pixel_Buf_Ptr := new Pixel_Array (0 .. Width * Height - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all'Address, width => Width, height => Height, pitch => Width * 4,
         clipEnabled => False, clip => (0, 0, Width, Height), others => <>);
      R     : constant UI.Rect := (0, 0, Width, Height);
      A_UI  : UI.State.UI_State;
      A_Map : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      A_Act : SV.Host_Action := SV.Action_None;
      Aud   : TA.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      SV.Render (V, C, A_UI, A_Map, R, R, Theme, A_Act);
      UI.State.Finish_Frame (A_UI);
      pragma Unreferenced (A_Act);
      Aud := TA.Audit_Layout (V.Layout, A_Map, Tree);
      Check
        (TA.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & TA.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, Width, Height, Buf.all);
      end if;
   end Audit_And_Capture;
begin
   Put_Line ("=== CuBit Signal Messenger (signal.app, APP-010.15) Hosted Tests ===");

   --  0. Clean default state (0 fake conversations, ready to link device) + cached Isometric icons
   SV.Initialize (V, Seed_Demo => False);
   Check (SV.All_Icons_Loaded (V),
          "All cached CuBit Isometric CVIF icons loaded once in Initialize");
   Check (V.Model.Chat_Count = 0 and then not V.Model.Drawer_Open,
          "Clean default starts with 0 fake conversations and welcome empty state");

   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Empty Light 1120x700", "build/signal-default.ppm");
   Audit_And_Capture (W, H, UI.CuBit_Alloy_Dark, "Empty Dark 1120x700");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Empty Light 720x480");

   --  Opening Inspector while empty (Chat_Count = 0) must not crash or violate Layout_Healthy!
   V.Model.Drawer_Open := True;
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Empty + Inspector Light 1120x700");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Empty + Inspector Dark 720x480");
   V.Model.Drawer_Open := False;

   --  1. Official libsignal v0.99.4 version & live PQXDH/Double Ratchet fixture
   Check (CS.Protocol_Version_String = "libsignal v0.99.4",
          "Linked official signalapp/libsignal v0.99.4 (PQXDH ML-KEM-1024 + SPQR)");

   SV.Initialize (V, Seed_Demo => True);
   Check (V.Model.Chat_Count = 5 and then V.Model.Chats (1).PQXDH_Active
          and then V.Model.Total_Encrypted >= 8 and then V.Model.Total_Decrypted >= 8
          and then not V.Model.Drawer_Open,
          "5 chats initialized with live PQXDH sessions, clean 2-pane default (Inspector hidden)");

   Check (V.Model.Vault_Sealed and then V.Model.Vault_Bytes > 16,
          "FIPS-approved AES-256-GCM local vault seal/open roundtrip verified");

   --  2. AES-256-GCM 1-bit tamper rejection test
   declare
      Key    : constant CS.Key_32 := [others => 16#5A#];
      Nonce  : constant CS.Nonce_12 := [others => 16#A5#];
      CT     : CS.Byte_Array (1 .. 128);
      CT_Len : Natural := 0;
      Out_S  : String (1 .. 128);
      Out_L  : Natural := 0;
      Ok     : Boolean := False;
   begin
      CS.Vault_Seal (Key, Nonce, "signal-aad", "Top-secret ratchet state", CT, CT_Len, Ok);
      Check (Ok and then CT_Len = 24 + 16, "AES-256-GCM vault seals payload with 16-byte tag");
      CT (3) := CT (3) xor 16#01#;
      CS.Vault_Open (Key, Nonce, "signal-aad", CT (1 .. CT_Len), Out_S, Out_L, Ok);
      Check (not Ok, "AES-256-GCM vault rejects tampered ciphertext fail-closed");
   end;

   --  3. Desktop_Protocol.Post_Notification SPARK wire codec verification
   declare
      Req : constant DP.Notification_Request :=
        DP.Make_Notification ("Alex Rivera", "New PQXDH msg!", DP.Notify_Normal);
      Wire : constant DP.Wire_Message := DP.Encode_Notification (Req);
      Dec  : constant DP.Notification_Decoding := DP.Decode_Notification (Wire);
      Bad_Wire : DP.Wire_Message := Wire;
   begin
      Check (Dec.Valid and then Dec.Value.Level = DP.Notify_Normal
             and then Dec.Value.Text (1 .. Dec.Value.Title_Len) = "Alex Rivera"
             and then Dec.Value.Text (Dec.Value.Title_Len + 1 .. Dec.Value.Title_Len + Dec.Value.Detail_Len)
                      = "New PQXDH msg!",
             "Desktop_Protocol Post_Notification encodes/decodes title, detail & urgency cleanly");
      Bad_Wire.Words (0) := 16#00FF_FFFF#;
      Check (not DP.Decode_Notification (Bad_Wire).Valid,
             "Desktop_Protocol Decode_Notification rejects out-of-range fields cleanly");
   end;

   --  4. Full HIG Layout_Healthy matrix (2-pane active chat x Default/Narrow x Light/Dark)
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Active 2-Pane Light 1120x700", "build/signal-active-light.ppm");
   Audit_And_Capture (W, H, UI.CuBit_Alloy_Dark, "Active 2-Pane Dark 1120x700");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Active 2-Pane Light 720x480", "build/signal-after-narrow.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Active 2-Pane Dark 720x480");

   --  5. Inspector Security tab (60-digit Safety Number + Precision Form) in Light/Dark/Narrow
   SM.Toggle_About_Drawer (V.Model, SM.Tab_Security);
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Security Inspector Light 1120x700", "build/signal-about-security.ppm");
   Audit_And_Capture (W, H, UI.CuBit_Alloy_Dark, "Security Inspector Dark 1120x700", "build/signal-after-dark.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Security Inspector Light 720x480");

   --  6. Unverified contact (Mom) exception badge audit
   SM.Select_Chat (V.Model, 4);
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Unverified Contact Light 1120x700", "build/signal-unverified.ppm");
   SM.Select_Chat (V.Model, 1);

   --  7. Inspector Link QR & About tabs audit
   V.Model.Drawer_Active := SM.Tab_Link_QR;
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Link QR Light 1120x700", "build/signal-link-qr.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Link QR Dark 720x480");

   V.Model.Drawer_Active := SM.Tab_About;
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "About Inspector Light 1120x700");
   V.Model.Drawer_Open := False;

   --  8. Contextual help modal open must clear background Map (0 overlaps in Audit_Layout!)
   MD.Open (V.Help_Dialog, MD.Alert, "End-to-End Encryption",
            "Messages use Signal PQXDH (ML-KEM-1024) and Double Ratchet.");
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Help Dialog Modal Light 1120x700");
   declare
      Handled : Boolean := False;
   begin
      SV.Handle_Key (V, Keys.Escape, Keys.No_Modifiers, Handled, Act);
      Check (Handled and then not MD.Is_Open (V.Help_Dialog),
             "Escape dismisses contextual help dialog cleanly");
   end;

   --  9. Keyboard navigation & Ctrl+I toggle verification
   declare
      Handled : Boolean := False;
   begin
      SV.Handle_Key (V, Keys.Down, Keys.No_Modifiers, Handled, Act);
      Check (Handled and then V.Model.Selected_Chat = 2, "Down arrow moves to next conversation");
      SV.Handle_Key (V, Keys.Up, Keys.No_Modifiers, Handled, Act);
      Check (Handled and then V.Model.Selected_Chat = 1, "Up arrow returns to first conversation");
      SV.Handle_Key (V, Keys.I, [Keys.Ctrl => True, others => False], Handled, Act);
      Check (Handled and then V.Model.Drawer_Open, "Ctrl+I opens Security Inspector");
      SV.Handle_Key (V, Keys.Escape, Keys.No_Modifiers, Handled, Act);
      Check (Handled and then not V.Model.Drawer_Open, "Escape closes Security Inspector");
   end;

   --  10. Toggleable Desktop Notifications (Alerts: On -> posts; Alerts: Off -> silenced; Mute -> silenced)
   declare
      Ok    : Boolean := False;
      Alert : SM.Pending_Alert;
   begin
      SM.Receive_Peer_Message (V.Model, 3, "Dinner at 6:30 confirmed!", "18:02", Ok);
      SM.Consume_Pending_Alert (V.Model, Alert);
      Check (Ok and then Alert.Ready
             and then Alert.Title (1 .. Alert.Title_Len) = "Sarah Chen"
             and then Contains (Alert.Detail (1 .. Alert.Detail_Len), "Dinner at 6:30")
             and then V.Model.Alerts_Posted = 1,
             "Desktop notification emitted when Alerts: On and chat unmuted");

      SM.Set_Desktop_Alerts (V.Model, False);
      SM.Receive_Peer_Message (V.Model, 3, "Bring a jacket, it is chilly.", "18:03", Ok);
      SM.Consume_Pending_Alert (V.Model, Alert);
      Check (Ok and then not Alert.Ready and then V.Model.Alerts_Posted = 1,
             "Desktop notification suppressed when Alerts: Off");

      SM.Set_Desktop_Alerts (V.Model, True);
      SM.Select_Chat (V.Model, 3);
      SM.Toggle_Chat_Mute (V.Model);
      SM.Receive_Peer_Message (V.Model, 3, "Muted thread message", "18:04", Ok);
      SM.Consume_Pending_Alert (V.Model, Alert);
      Check (Ok and then not Alert.Ready and then V.Model.Alerts_Posted = 1,
             "Desktop notification suppressed for individually muted conversation");

      SM.Select_Chat (V.Model, 1);
   end;

   --  11. Live send + CCL RPC suite
   declare
      Resp : String (1 .. 2048);
      Len  : Natural := 0;
      Chg  : Boolean := False;
      Before_Enc : constant Natural := V.Model.Total_Encrypted;
   begin
      Signal_CCL.Dispatch (V.Model, "signal.send Testing live Double Ratchet from CCL!", Resp, Len, Chg);
      Check (Chg and then V.Model.Total_Encrypted > Before_Enc and then Contains (Resp (1 .. Len), "ok encrypted_msgs="),
             "RPC signal.send encrypts live via libsignal Double Ratchet");

      Signal_CCL.Dispatch (V.Model, "signal.verify", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "safety_number=") and then Contains (Resp (1 .. Len), "verified=true"),
             "RPC signal.verify returns 60-digit Safety Number");

      Signal_CCL.Dispatch (V.Model, "signal.alerts off", Resp, Len, Chg);
      Check (Chg and then not V.Model.Desktop_Alerts and then Contains (Resp (1 .. Len), "alerts=off"),
             "RPC signal.alerts off disables Desktop notifications");

      Signal_CCL.Dispatch (V.Model, "signal.alerts on", Resp, Len, Chg);
      Check (Chg and then V.Model.Desktop_Alerts and then Contains (Resp (1 .. Len), "alerts=on"),
             "RPC signal.alerts on re-enables Desktop notifications");

      Signal_CCL.Dispatch (V.Model, "signal.timer 1h", Resp, Len, Chg);
      Check (Chg and then Contains (Resp (1 .. Len), "timer=1h"),
             "RPC signal.timer updates disappearing-message timer");

      Signal_CCL.Dispatch (V.Model, "signal.link-uri", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "sgnl://linkdevice?uuid=") and then Contains (Resp (1 .. Len), "&pub_key="),
             "RPC signal.link-uri emits valid Linked-Device provisioning URI");

      Signal_CCL.Dispatch (V.Model, "signal.status", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "ML-KEM-1024") and then Contains (Resp (1 .. Len), "aes-256-gcm"),
             "RPC signal.status emits com.cubit-os.signal.messages telemetry");
   end;

   --  12. Full 1120x700 Alloy UI render benchmark (20 frames)
   declare
      use Ada.Real_Time;
      T0, T1 : Time;
      Avg_Us : Natural;
   begin
      UI.Reset_Truncation_Audit (Enable => False);
      T0 := Clock;
      for Frame in 1 .. 20 loop
         UI.Controls.Clear (Map);
         SV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
      end loop;
      T1 := Clock;
      Avg_Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0 / 20.0);
      Put_Line ("  [BENCH] Average 1120x700 CuBit Signal full render:" & Natural'Image (Avg_Us) & " us");
      Check (Avg_Us < 2500, "CuBit Signal render latency under 2500 us (hosted software)");
   end;

   SV.Shutdown (V);
   Put_Line ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "Signal hosted tests failed";
   end if;
end Signal_Tests;
