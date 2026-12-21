--  Hosted regression for output mode changes: the Watch/Set_Mode/List_Mode/
--  Identify codecs, the Settings mode order, the backend's mode fitting and
--  Desktop's scale-preserving re-layout.
--  Linux-hosted: no GPU, no IPC.
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Desktop_Protocol;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;
with CuBit.Display_Layouts;
with CuBit.Display_Scenes;
with CuBit.Screen_Power;
with Compositor_Layout_Resize;

procedure Mode_Tests is
   package DP renames CuBit.Desktop_Protocol;
   package OD renames CuBit.Output_Discovery;
   package OM renames CuBit.Output_Modes;
   package L renames CuBit.Display_Layouts;
   package G renames L.G;
   package R renames Compositor_Layout_Resize;
   use type DP.Wire_Message, DP.Status_Code, OM.Mode, OM.Byte_Count, L.Layout, L.Admission_Status,
     OM.Revision_Decoding, OM.Request_Decoding, OM.Result_Decoding, OM.Mode_Request, G.UI_Scale,
     G.Scale_Component, G.Logical_Coordinate, G.Pixel_Edge;
   Checks, Failures : Natural := 0;
   type Request_List is array (Positive range <>) of OM.Mode_Request;
   type Identity_List is array (Positive range <>) of OM.Monitor_Identity;

   procedure Check (Condition : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   procedure Codecs is
      W : DP.Wire_Message;
   begin
      for Service in OD.Provider loop
         for Known in Unsigned_64'(1) .. 50 loop
            W := OM.Encode_Watch (Service, Known);
            Check (OM.Decode_Watch (Service, W) = (True, Known), "watch round trip");
         end loop;
         W := OM.Encode_Watch (Service, 7);
         W.Words (2) := 1;
         Check (not OM.Decode_Watch (Service, W).Valid, "watch reserved word");
         W := OM.Encode_Watch (Service, 7);
         W.Words (0) := 0;
         Check (not OM.Decode_Watch (Service, W).Valid, "watch revision zero");
         W := OM.Encode_Watch (Service, 7);
         W.Reserved := 1;
         Check (not OM.Decode_Watch (Service, W).Valid, "watch routing left in");
         declare
            Best : constant OM.Mode_Request := (OM.Best_Rate, (1920, 1080));
            Exact : constant OM.Mode_Request := (OM.Exact_Rate, (3840, 2160), 59_940);
         begin
            W := OM.Encode_Set_Mode (Service, Best);
            Check (OM.Decode_Set_Mode (Service, W) = (True, Best), "best-rate request round trip");
            W.Words (0) := 0;
            Check (not OM.Decode_Set_Mode (Service, W).Valid, "zero width");
            W := OM.Encode_Set_Mode (Service, Best);
            W.Words (1) := 65_536;
            Check (not OM.Decode_Set_Mode (Service, W).Valid, "oversized height");
            W := OM.Encode_Set_Mode (Service, Best);
            W.Words (3) := 60_000;
            Check (not OM.Decode_Set_Mode (Service, W).Valid, "best rate with a refresh");
            W := OM.Encode_Set_Mode (Service, Exact);
            Check (OM.Decode_Set_Mode (Service, W) = (True, Exact), "exact-rate request round trip");
            W.Words (3) := 0;
            Check (not OM.Decode_Set_Mode (Service, W).Valid, "exact rate of zero");
            W := OM.Encode_Set_Mode (Service, Exact);
            W.Words (3) := 2 ** 32;
            Check (not OM.Decode_Set_Mode (Service, W).Valid, "refresh past 32 bits");
            W := OM.Encode_Set_Mode (Service, Exact);
            W.Words (2) := 2;
            Check (not OM.Decode_Set_Mode (Service, W).Valid, "unknown rate choice");
            --  Every single-bit change decodes to nothing or to its own encoding.
            for Item of Request_List'(Best, Exact) loop
               for Word in W.Words'Range loop
                  for Bit in 0 .. 63 loop
                     W := OM.Encode_Set_Mode (Service, Item);
                     W.Words (Word) := W.Words (Word) xor Shift_Left (1, Bit);
                     declare
                        D : constant OM.Request_Decoding := OM.Decode_Set_Mode (Service, W);
                     begin
                        Check (not D.Valid or else OM.Encode_Set_Mode (Service, D.Value) = W,
                               "request canonical");
                     end;
                  end loop;
               end loop;
            end loop;
         end;
         for S in DP.Status_Code loop
            W := OM.Encode_Result (Service, (S, (1280, 800)));
            Check (OM.Decode_Result (Service, W) = (True, (S, (1280, 800))), "result round trip");
         end loop;
         W := OM.Encode_Result (Service, (DP.Success, (1280, 800)));
         W.Words (0) := 7;
         Check (not OM.Decode_Result (Service, W).Valid, "unknown status");
         --  The two services' labels differ: a GPU answer is not a display answer.
         Check (not OM.Decode_Watch
                  (OD.Provider'Val (1 - OD.Provider'Pos (Service)),
                   OM.Encode_Watch (Service, 3)).Valid, "service labels distinct");
      end loop;
   end Codecs;

   procedure Fitting is
      Minimum : constant OM.Mode := (800, 600);
      --  virtio-gpu: two buffers per 16 MiB bank after 64 KiB of rings.
      Budget : constant OM.Byte_Count := (16#100_0000# - 16#1_0000#) / 2 / 4096 * 4096;
      F : OM.Mode;
   begin
      Check (OM.Fit ((1920, 1080), Minimum, Budget) = (1920, 1080), "1080p fits");
      Check (OM.Fit ((1024, 768), Minimum, Budget) = (1024, 768), "XGA fits");
      Check (OM.Fit ((640, 480), Minimum, Budget) = (800, 600), "raised to minimum");
      Check (OM.Fit ((1600, 400), Minimum, Budget) = (1600, 600), "one axis raised");
      F := OM.Fit ((2560, 1440), Minimum, Budget);
      Check (OM.Bytes (F) <= Budget and then F.Width < 2560 and then F.Height < 1440,
             "1440p scaled down");
      --  Aspect within rounding.
      Check (abs (Integer (F.Width) * 1440 - Integer (F.Height) * 2560) <= 2560 * 2,
             "aspect kept" & F.Width'Image & F.Height'Image);
      F := OM.Fit ((65_535, 65_535), Minimum, Budget);
      Check (OM.Bytes (F) <= Budget and then F.Width >= 800 and then F.Height >= 600,
             "huge request bounded");
      F := OM.Fit ((65_535, 700), Minimum, Budget);
      Check (OM.Bytes (F) <= Budget and then F.Height >= 600, "wide request bounded");
      --  Exhaustive-ish sweep of the contract.
      for W in 1 .. 300 loop
         for H in 1 .. 50 loop
            F := OM.Fit ((W * 13, H * 61), Minimum, Budget);
            Check (OM.Bytes (F) <= Budget and then F.Width >= 800 and then F.Height >= 600,
                   "sweep");
         end loop;
      end loop;
   end Fitting;

   procedure Layouts is
      Minimum : constant R.Minimum_Extent := (800, 480);
      function One (W, H : G.Physical_Extent; N, D : G.Scale_Component := 1) return L.Layout is
        ((Count => 1,
          Items => [1 => (Display => 1,
                          Geometry => (Width => W, Height => H, Scale => (N, D), others => <>)),
                    others => <>]));
      Saved, Fresh, Result : L.Layout;
   begin
      --  A 2x scaled 1920x1080 output resized to 2560x1600: scale kept.
      Saved := One (1920, 1080, 2, 1);
      Fresh := One (2560, 1600);
      Result := R.Carry_Settings (Saved, Fresh, Minimum);
      Check (Result.Items (1).Geometry.Scale = (2, 1) and then
             Result.Items (1).Geometry.Width = 2560 and then
             L.Validate (Result).Status = L.Accepted, "scale carried");
      --  Shrunk below the minimum logical size at 2x: unscaled instead.
      Fresh := One (1280, 800);
      Result := R.Carry_Settings (Saved, Fresh, Minimum);
      Check (Result = Fresh, "too small for the scale: unscaled");
      --  Unscaled stays unscaled.
      Saved := One (1024, 768);
      Fresh := One (1280, 800);
      Check (R.Carry_Settings (Saved, Fresh, Minimum) = Fresh, "unscaled stays");
      --  Two outputs: packed left to right at the new logical widths.
      Saved := (Count => 2, Items => [1 => (1, (Width => 1024, Height => 768, others => <>)),
                                      2 => (2, (Width => 1600, Height => 1200, Scale => (2, 1),
                                                X => 1024, others => <>)),
                                      others => <>]);
      Fresh := (Count => 2, Items => [1 => (1, (Width => 1280, Height => 800, others => <>)),
                                      2 => (2, (Width => 1920, Height => 1200, X => 1280, others => <>)),
                                      others => <>]);
      Result := R.Carry_Settings (Saved, Fresh, Minimum);
      Check (Result.Items (2).Geometry.Scale = (2, 1) and then
             Result.Items (2).Geometry.X = 1280 and then
             Result.Items (1).Geometry.X = 0 and then
             L.Validate (Result).Status = L.Accepted, "two outputs packed");
      --  A different display at that position: nothing carried.
      Fresh.Items (2).Display := 3;
      Result := R.Carry_Settings (Saved, Fresh, Minimum);
      Check (Result.Items (2).Geometry.Scale = (1, 1), "different display not carried");
   end Layouts;
   --  List_Mode (DISP-005): round trips, every verdict, hostile bits.
   procedure Listings is
      use type OM.Listing_Decoding, OM.Index_Decoding, OM.Admission;
      Item : OM.Listing;
      W, Bad : DP.Wire_Message;
   begin
      for Service in OD.Provider loop
         Check (OM.Decode_List_Request (Service, OM.Encode_List_Request (Service, 7)) = (True, 7),
                "list request round trip");
         Bad := OM.Encode_List_Request (Service, 7);
         Bad.Words (0) := 0;
         Check (not OM.Decode_List_Request (Service, Bad).Valid, "list index zero refused");
         for V in OM.Admission loop
            Item := (Index => 3, Count => 9,
                     Item => (Size => (3840, 2160), Refresh_Millihertz => 60_000, Pixel_kHz => 594_000,
                              Verdict => V, Preferred => V = OM.Admitted, Current => True));
            W := OM.Encode_Listing (Service, Item);
            Check (OM.Decode_Listing (Service, W) = (True, Item), "listing round trip");
            for Word in W.Words'Range loop
               for Bit in 0 .. 63 loop
                  Bad := W;
                  Bad.Words (Word) := Bad.Words (Word) xor Shift_Left (1, Bit);
                  declare
                     D : constant OM.Listing_Decoding := OM.Decode_Listing (Service, Bad);
                  begin
                     Check (not D.Valid or else OM.Encode_Listing (Service, D.Value) = Bad,
                            "listing canonical");
                  end;
               end loop;
            end loop;
         end loop;
         Item.Index := 9;
         Item.Count := 8;
         Bad := W;
         Bad.Words (0) := (Bad.Words (0) and not 16#FFFF_FFFF#) or (9 + 8 * 2 ** 16);
         Check (not OM.Decode_Listing (Service, Bad).Valid, "index above count refused");
      end loop;
   end Listings;
   --  Identify (DISP-016): round trips, hostile bits, canonical names.
   procedure Identities is
      use type OM.Identity_Decoding;
      LG : constant OM.Monitor_Identity :=
        (Vendor => ['G', 'S', 'M'], Product => 16#5B9A#, Serial => 16#0001_E0E7#,
         Name_Last => 13, Name => ['L', 'G', ' ', 'U', 'l', 't', 'r', 'a', 'G', 'e', 'a', 'r', '+']);
      Unnamed : constant OM.Monitor_Identity :=
        (Vendor => ['?', 'A', 'Z'], Product => 0, Serial => 16#FFFF_FFFF#, Name_Last => 0,
         Name => [others => ' ']);
      W, Bad : DP.Wire_Message;
   begin
      for Service in OD.Provider loop
         for Item of Identity_List'(LG, Unnamed) loop
            W := OM.Encode_Identity (Service, Item);
            Check (OM.Decode_Identity (Service, W) = (True, Item), "identity round trip");
            for Word in W.Words'Range loop
               for Bit in 0 .. 63 loop
                  Bad := W;
                  Bad.Words (Word) := Bad.Words (Word) xor Shift_Left (1, Bit);
                  declare
                     D : constant OM.Identity_Decoding := OM.Decode_Identity (Service, Bad);
                  begin
                     Check (not D.Valid or else OM.Encode_Identity (Service, D.Value) = Bad,
                            "identity canonical");
                  end;
               end loop;
            end loop;
         end loop;
         --  A name character past the name's length is refused.
         Bad := OM.Encode_Identity (Service, LG);
         Bad.Words (0) := (Bad.Words (0) and not Shift_Left (16#FF#, 48)) or Shift_Left (12, 48);
         Check (not OM.Decode_Identity (Service, Bad).Valid, "name past its length refused");
         Bad := OM.Encode_Identity (Service, LG);
         Bad.Words (1) := (Bad.Words (1) and not 16#FF#) or Character'Pos ('a');
         Check (not OM.Decode_Identity (Service, Bad).Valid, "lower-case vendor refused");
         Bad := OM.Encode_Identity (Service, LG);
         Bad.Words (2) := (Bad.Words (2) and not 16#FF#) or 16#7F#;
         Check (not OM.Decode_Identity (Service, Bad).Valid, "control character refused");
         Check (OM.Identify_Request (Service).Label = OM.Code (Service, OM.Identify), "identify label");
      end loop;
   end Identities;

   --  Settings order: larger sizes first, then higher refresh rates; a
   --  strict weak order (irreflexive, asymmetric, transitive) over a grid.
   procedure Ordering is
      Sizes : constant array (1 .. 4) of OM.Mode := [(3840, 2160), (1920, 1200), (1920, 1080), (720, 576)];
      Rates : constant array (1 .. 3) of Unsigned_32 := [0, 50_000, 60_000];
      function Item (S, R : Positive) return OM.Listed_Mode is
        ((Size => Sizes (S), Refresh_Millihertz => Rates (R), others => <>));
   begin
      Check (OM.Before (Item (1, 1), Item (2, 3)), "a larger size first");
      Check (OM.Before (Item (2, 1), Item (3, 3)), "the taller of two widths first");
      Check (OM.Before (Item (3, 3), Item (3, 2)), "the higher rate first");
      Check (OM.Before (Item (3, 1), Item (4, 3)), "576p last");
      for A in Sizes'Range loop
         for RA in Rates'Range loop
            Check (not OM.Before (Item (A, RA), Item (A, RA)), "irreflexive");
            for B in Sizes'Range loop
               for RB in Rates'Range loop
                  Check (not (OM.Before (Item (A, RA), Item (B, RB)) and then
                              OM.Before (Item (B, RB), Item (A, RA))), "asymmetric");
                  for C in Sizes'Range loop
                     for RC in Rates'Range loop
                        Check (not (OM.Before (Item (A, RA), Item (B, RB)) and then
                                    OM.Before (Item (B, RB), Item (C, RC))) or else
                               OM.Before (Item (A, RA), Item (C, RC)), "transitive");
                     end loop;
                  end loop;
               end loop;
            end loop;
         end loop;
      end loop;
      Check (OM.Request_For (Item (1, 3)) = (OM.Exact_Rate, (3840, 2160), 60_000), "exact request for a rate");
      Check (OM.Request_For (Item (1, 1)) = (OM.Best_Rate, (3840, 2160)), "best request without a rate");
      Check (OM.Names ((OM.Exact_Rate, (3840, 2160), 60_000), Item (1, 3)), "exact names its mode");
      Check (not OM.Names ((OM.Exact_Rate, (3840, 2160), 60_000), Item (1, 2)), "exact names one rate");
      Check (OM.Names ((OM.Best_Rate, (3840, 2160)), Item (1, 2)), "best names any rate of its size");
   end Ordering;
   procedure Power_Codecs is
      use type OM.Power_Request_Decoding, OM.Power_Result_Decoding;
      W, Bad : DP.Wire_Message;
      Requests : constant array (1 .. 7) of OM.Power_Request :=
        [(With_Mode => False, Action => OM.Power_Off),
         (With_Mode => False, Action => OM.Power_On),
         (With_Mode => False, Action => OM.Power_Retrain),
         (With_Mode => False, Action => OM.Power_Mirror),
         (With_Mode => False, Action => OM.Power_Extend),
         (With_Mode => True, Action => OM.Power_On,
          Target => (OM.Best_Rate, (3_840, 2_160))),
         (With_Mode => True, Action => OM.Power_Retrain,
          Target => (OM.Exact_Rate, (3_840, 2_160), 120_000))];
      Results : constant array (1 .. 3) of OM.Power_Result :=
        [(DP.Success, OD.Lit, (3_840, 2_160)),
         (DP.Unsupported, OD.Connected_Not_Lit, (1_920, 1_080)),
         (DP.Bad_State, OD.Disconnected, (1, 1))];
   begin
      for Service in OD.Provider loop
         for Req of Requests loop
            W := OM.Encode_Set_Power (Service, Req);
            Check (OM.Decode_Set_Power (Service, W) = (True, Req), "set_power request round trip");
            for Word in W.Words'Range loop
               for Bit in 0 .. 63 loop
                  Bad := W;
                  Bad.Words (Word) := Bad.Words (Word) xor Shift_Left (1, Bit);
                  declare
                     D : constant OM.Power_Request_Decoding := OM.Decode_Set_Power (Service, Bad);
                  begin
                     Check (not D.Valid or else OM.Encode_Set_Power (Service, D.Value) = Bad,
                            "set_power request canonical");
                  end;
               end loop;
            end loop;
         end loop;
         for Res of Results loop
            W := OM.Encode_Power_Result (Service, Res);
            Check (OM.Decode_Power_Result (Service, W) = (True, Res), "set_power result round trip");
            for Word in W.Words'Range loop
               for Bit in 0 .. 63 loop
                  Bad := W;
                  Bad.Words (Word) := Bad.Words (Word) xor Shift_Left (1, Bit);
                  declare
                     D : constant OM.Power_Result_Decoding := OM.Decode_Power_Result (Service, Bad);
                  begin
                     Check (not D.Valid or else OM.Encode_Power_Result (Service, D.Value) = Bad,
                            "set_power result canonical");
                  end;
               end loop;
            end loop;
         end loop;
         --  Reject mode words when With_Mode = False and invalid action / connection values.
         Bad := OM.Encode_Set_Power (Service, Requests (2));
         Bad.Words (1) := 1_920;
         Check (not OM.Decode_Set_Power (Service, Bad).Valid, "set_power rejects stray width when With_Mode=False");
         Bad := OM.Encode_Set_Power (Service, Requests (2));
         Bad.Words (0) := 5;
         Check (not OM.Decode_Set_Power (Service, Bad).Valid, "set_power rejects out-of-range action");
         Bad := OM.Encode_Power_Result (Service, Results (1));
         Bad.Words (1) := 3;
         Check (not OM.Decode_Power_Result (Service, Bad).Valid, "set_power result rejects invalid connection");
      end loop;
   end Power_Codecs;

   procedure Display_Scenes_Tests is
      package DS renames CuBit.Display_Scenes;
      use type DS.Topology_Kind, DS.Scene;
      Panel_ID : constant OM.Monitor_Identity :=
        (Vendor => "BOE", Product => 16#0A2F#, Serial => 0, Name_Last => 0, Name => [others => ' ']);
      LG_ID : constant OM.Monitor_Identity :=
        (Vendor => "GSM", Product => 16#5C4F#, Serial => 16#0001_2345#, Name_Last => 0, Name => [others => ' ']);
      K_Panel : constant DS.Monitor_Key := DS.Make_Monitor_Key (Panel_ID);
      K_LG    : constant DS.Monitor_Key := DS.Make_Monitor_Key (LG_ID);
      S_Key_1 : constant DS.Scene_Key := DS.Make_Scene_Key ([K_Panel, K_LG, DS.Unknown_Monitor, DS.Unknown_Monitor], 2);
      S_Key_2 : constant DS.Scene_Key := DS.Make_Scene_Key ([K_LG, K_Panel, DS.Unknown_Monitor, DS.Unknown_Monitor], 2);
      Scene_In : DS.Scene :=
        (Topology => DS.Extend, Count => 2, Outputs => [others => <>], Saved_At => DS.No_Timestamp);
      Scene_Out : DS.Scene;
      Buf : DS.Encoded_Buffer;
      Last : Natural;
      OK : Boolean;
      Store : DS.Scene_Store;
      Found : Boolean;
      Home : DS.Window_Home;
   begin
      Check (K_Panel = "BOE-0A2F-00000000", "monitor key panel");
      Check (K_LG = "GSM-5C4F-00012345", "monitor key LG");
      Check (DS.Same_Key (S_Key_1, S_Key_2), "scene key order independent");
      Check (DS.Key_Text (S_Key_1) = "BOE-0A2F-00000000+GSM-5C4F-00012345", "scene key sorted text");

      Scene_In.Outputs (1) := (Key => K_Panel, X => 0, Y => 0, Primary => True, Scale_Num => 1, Scale_Den => 1);
      Scene_In.Outputs (2) := (Key => K_LG, X => 1920, Y => -120, Primary => False, Scale_Num => 3, Scale_Den => 2);
      DS.Encode (Scene_In, Buf, Last);
      DS.Decode (Buf (1 .. Last), Scene_Out, OK);
      Check (OK and then Scene_Out = Scene_In, "scene encode/decode extend round-trip");

      Scene_In.Topology := DS.Mirror;
      DS.Encode (Scene_In, Buf, Last);
      DS.Decode (Buf (1 .. Last), Scene_Out, OK);
      Check (OK and then Scene_Out = Scene_In, "scene encode/decode mirror round-trip");

      DS.Decode ("v2 extend 1 BOE-0A2F-00000000,0,0,1,1/1", Scene_Out, OK);
      Check (not OK, "scene decode rejects wrong version");
      DS.Decode ("v1 extend 1 BOE-0A2F-00000000,0,0,1,9/1", Scene_Out, OK);
      Check (not OK, "scene decode rejects out-of-range scale");

      DS.Save (Store, S_Key_1, Scene_In);
      DS.Lookup (Store, S_Key_2, Scene_Out, Found);
      Check (Found and then Scene_Out = Scene_In, "scene store save/lookup");
      DS.Delete (Store, S_Key_2);
      DS.Lookup (Store, S_Key_1, Scene_Out, Found);
      Check (not Found and then Store.Count = 0, "scene store delete");

      --  KVM-safe window home recall: original home preserved across secondary
      --  fallbacks, restored on monitor return, cleared on explicit user move.
      DS.Note_Displaced (Home, K_LG, 2, 140, 80, False);
      Check (Home.Displaced and then Home.Home_Key = K_LG and then Home.Local_X = 140, "note displaced");
      DS.Note_Displaced (Home, K_Panel, 1, 10, 10, True);
      Check (Home.Home_Key = K_LG and then Home.Local_X = 140 and then not Home.Was_Maximized,
             "second displacement never overwrites original home");
      Check (DS.Should_Restore (Home, K_LG, 2), "should restore when LG returns");
      Check (not DS.Should_Restore (Home, K_Panel, 1), "does not restore to wrong monitor");
      DS.Mark_Restored (Home);
      Check (not Home.Displaced, "mark restored clears displaced");
      DS.Note_Displaced (Home, K_LG, 2, 200, 100, False);
      DS.Note_User_Moved (Home);
      Check (not DS.Should_Restore (Home, K_LG, 2), "user move cancels auto-restore");

      --  Declarative display state reconciliation (Desired vs Observed -> Action).
      declare
         use type DS.Reconcile_Action, DS.Secondary_Action;
         D : DS.Desired_State;
         O : DS.Observed_State;
      begin
         O := (Key => S_Key_1, Busy => True, Secondary_Connected => True, others => False);
         Check (DS.Reconcile (D, O) = DS.Wait_Until_Ready, "reconcile waits while busy");

         O.Busy := False;
         Check (DS.Reconcile (D, O) = DS.Load_Scene, "reconcile loads scene on new monitor set");

         D := (Has_Scene => True, Key => S_Key_1, Topology => DS.Mirror, Modified => False);
         O := (Key => S_Key_1, Secondary_Connected => True, Secondary_Active => True,
               Compositor_Has_Two => True, others => False);
         Check (DS.Reconcile (D, O) = DS.Switch_To_Mirror, "reconcile switches extend -> mirror");

         D.Topology := DS.Extend;
         O := (Key => S_Key_1, Secondary_Connected => True, Secondary_Mirrored => True,
               others => False);
         Check (DS.Reconcile (D, O) = DS.Switch_To_Extend, "reconcile switches mirror -> extend");

         O.Secondary_Powered_Off := True;
         Check (DS.Reconcile (D, O) = DS.Converged, "reconcile respects explicit external power off");

         O := (Key => S_Key_1, Secondary_Connected => True, Secondary_Active => True,
               Compositor_Has_Two => False, others => False);
         Check (DS.Reconcile (D, O) = DS.Reload_Outputs, "reconcile reloads compositor when output count drifts");

         O.Compositor_Has_Two := True;
         Check (DS.Reconcile (D, O) = DS.Converged, "reconcile converges when observed matches desired");

         O.Mode_Change_Pending := True;
         Check (DS.Reconcile (D, O) = DS.Reload_Outputs, "reconcile reloads on mode change");

         --  display.svc secondary output reconciler.
         Check (DS.Reconcile_Secondary ((Lit => False, Width => 0, Height => 0),
                                        (Ready => False, Faulted => False, Width => 0, Height => 0)) = DS.No_Change,
                "secondary no_change when unlit and not ready");
         Check (DS.Reconcile_Secondary ((Lit => True, Width => 1920, Height => 1080),
                                        (Ready => False, Faulted => False, Width => 0, Height => 0)) = DS.Bring_Up,
                "secondary bring_up on cold boot or replug");
         Check (DS.Reconcile_Secondary ((Lit => False, Width => 0, Height => 0),
                                        (Ready => True, Faulted => False, Width => 1920, Height => 1080)) = DS.Teardown,
                "secondary teardown on unplug or mirror");
         Check (DS.Reconcile_Secondary ((Lit => True, Width => 2560, Height => 1440),
                                        (Ready => True, Faulted => False, Width => 1920, Height => 1080)) = DS.Rebuild,
                "secondary rebuild on mode change");
         Check (DS.Reconcile_Secondary ((Lit => True, Width => 1920, Height => 1080),
                                        (Ready => True, Faulted => True, Width => 1920, Height => 1080)) = DS.Rebuild,
                "secondary rebuild heals faulted output");
         Check (DS.Reconcile_Secondary ((Lit => True, Width => 1920, Height => 1080),
                                        (Ready => True, Faulted => False, Width => 1920, Height => 1080)) = DS.No_Change,
                "secondary converged when matching");
      end;
   end Display_Scenes_Tests;

   procedure Screen_Power_Tests is
      package SP renames CuBit.Screen_Power;
      use type SP.Monotonic_Millis, SP.Timeout_Seconds, SP.Screensaver_Kind,
               SP.Power_Phase, SP.Output_Power_Command,
               SP.Trigger_Kind, SP.Trigger_Sequence, SP.Policy;
      S        : SP.State;
      Cfg      : SP.Policy :=
        (Saver               => SP.Saver_Starfield,
         Saver_Delay         => 60,
         Blank_Delay         => 180,
         Retrain_On_KVM_Wake => True,
         Motion_Threshold    => 6);
      Cmd      : SP.Output_Power_Command := SP.Cmd_None;
      Follow   : SP.Output_Power_Command := SP.Cmd_None;
      Swallow  : Boolean := False;
      Buf      : SP.Encoded_Buffer;
      Last     : Natural := 0;
      Dec_Pol  : SP.Policy;
      Dec_Trig : SP.Trigger_Request;
      OK       : Boolean := False;
   begin
      SP.Init (S, 10_000);
      Check (S.Phase = SP.Phase_Active, "screen_power starts active");
      Check (SP.Next_Deadline_Ms (S, Cfg, 10_000) = 70_000, "next deadline hits saver delay");

      --  Small optical mouse jitter (< threshold) does not reset idle timer.
      SP.Observe_Input (S, Cfg, SP.Input_Pointer_Motion, 3, 50_000, Swallow, Cmd);
      Check (not Swallow and then Cmd = SP.Cmd_None and then S.Last_Input_Ms = 10_000,
             "sub-threshold pointer jitter ignored");

      --  Idle reaches saver delay (10s + 60s = 70s) -> Phase_Screensaver.
      SP.Tick (S, Cfg, 70_000, Cmd);
      Check (S.Phase = SP.Phase_Screensaver and then Cmd = SP.Cmd_None,
             "idle enters screensaver");
      Check (SP.Should_Render_Screensaver (S) and then SP.Cursor_Hidden (S),
             "screensaver renders and hides cursor");
      Check (SP.Next_Deadline_Ms (S, Cfg, 70_000) = 190_000,
             "next deadline advances to blank delay");

      --  Idle reaches blank delay (10s + 180s = 190s) -> Phase_Blanked + Cmd_Power_Off.
      SP.Tick (S, Cfg, 190_000, Cmd);
      Check (S.Phase = SP.Phase_Blanked and then Cmd = SP.Cmd_Power_Off,
             "idle enters blanked and issues power_off");
      SP.Record_Power_Result (S, Cfg, SP.Cmd_Power_Off, True, True, 190_000, Follow);
      Check (S.Hardware_Blanked and then SP.Should_Pause_Flips (S) and then Follow = SP.Cmd_None,
             "hardware blank pauses flips");

      --  Key release and tiny pointer jitter do NOT wake blanked display.
      SP.Observe_Input (S, Cfg, SP.Input_Key_Release, 0, 200_000, Swallow, Cmd);
      Check (Swallow and then Cmd = SP.Cmd_None and then S.Phase = SP.Phase_Blanked,
             "key release swallowed while blanked");
      SP.Observe_Input (S, Cfg, SP.Input_Pointer_Motion, 2, 201_000, Swallow, Cmd);
      Check (Swallow and then Cmd = SP.Cmd_None and then S.Phase = SP.Phase_Blanked,
             "tiny motion does not wake blanked display");

      --  Real keypress wakes blanked display, swallows the key, issues Power_On.
      SP.Observe_Input (S, Cfg, SP.Input_Key_Press, 0, 210_000, Swallow, Cmd);
      Check (Swallow and then Cmd = SP.Cmd_Power_On and then S.Phase = SP.Phase_Waking,
             "keypress wakes blanked display and is swallowed");

      --  KVM resilience: Power_On failure immediately escalates to Power_Retrain!
      SP.Record_Power_Result (S, Cfg, SP.Cmd_Power_On, False, True, 210_100, Follow);
      Check (Follow = SP.Cmd_Power_Retrain and then S.Phase = SP.Phase_Waking,
             "KVM failed Power_On escalates immediately to Power_Retrain");

      --  Impatient click while Waking is swallowed so it never hits an invisible app.
      SP.Observe_Input (S, Cfg, SP.Input_Pointer_Button, 0, 210_200, Swallow, Cmd);
      Check (Swallow and then Cmd = SP.Cmd_None and then S.Phase = SP.Phase_Waking,
             "button click swallowed during KVM wake");

      --  Retrain succeeds -> Active.
      SP.Record_Power_Result (S, Cfg, SP.Cmd_Power_Retrain, True, False, 210_500, Follow);
      Check (S.Phase = SP.Phase_Active and then not S.Hardware_Blanked and then Follow = SP.Cmd_None,
             "KVM retrain success returns to active");

      --  Inhibit blocks idle transitions.
      SP.Add_Inhibit (S);
      SP.Tick (S, Cfg, 999_000, Cmd);
      Check (S.Phase = SP.Phase_Active and then Cmd = SP.Cmd_None,
             "inhibit blocks screensaver and blanking");
      SP.Release_Inhibit (S);

      --  Software-black fallback (e.g. QEMU/GOP where hardware DPMS is unsupported).
      SP.Apply_Trigger (S, Cfg, (Sequence => 1, Kind => SP.Trigger_Blank_Now), 1_000_000, Cmd);
      Check (S.Phase = SP.Phase_Blanked and then Cmd = SP.Cmd_Power_Off,
             "blank_now trigger blanks immediately");
      SP.Record_Power_Result (S, Cfg, SP.Cmd_Power_Off, False, False, 1_000_050, Follow);
      Check (not S.Hardware_Blanked and then not SP.Should_Pause_Flips (S),
             "software blank waits for black frame paint before pausing flips");
      SP.Note_Software_Blank_Painted (S);
      Check (SP.Should_Pause_Flips (S), "software blank pauses flips once painted");
      --  Grace window protects against button release / jitter right after clicking Blank Now.
      SP.Observe_Input (S, Cfg, SP.Input_Pointer_Motion, 20, 1_000_500, Swallow, Cmd);
      Check (S.Phase = SP.Phase_Blanked and then Swallow, "blank_now grace window absorbs settle motion");
      SP.Observe_Input (S, Cfg, SP.Input_Key_Press, 0, 1_002_000, Swallow, Cmd);
      Check (S.Phase = SP.Phase_Active and then Swallow and then Cmd = SP.Cmd_None,
             "software blank wakes immediately to active");

      --  Duplicate trigger sequence is ignored.
      SP.Apply_Trigger (S, Cfg, (Sequence => 1, Kind => SP.Trigger_Preview), 1_003_000, Cmd);
      Check (S.Phase = SP.Phase_Active, "duplicate trigger sequence ignored");
      SP.Apply_Trigger (S, Cfg, (Sequence => 2, Kind => SP.Trigger_Preview), 1_003_000, Cmd);
      Check (S.Phase = SP.Phase_Screensaver and then S.Preview_Active, "preview trigger starts screensaver");

      --  Policy and trigger ASCII codec round-trip.
      for K in SP.Screensaver_Kind loop
         Cfg.Saver := K;
         Cfg.Retrain_On_KVM_Wake := (K /= SP.Saver_Blank);
         SP.Encode_Policy (Cfg, Buf, Last);
         SP.Decode_Policy (Buf (1 .. Last), Dec_Pol, OK);
         Check (OK and then Dec_Pol = Cfg, "policy codec round-trip " & SP.Saver_Tag (K));
      end loop;
      SP.Decode_Policy ("v1 saver=bogus saver_s=60 blank_s=120 kvm_retrain=1", Dec_Pol, OK);
      Check (not OK, "invalid saver tag rejected");

      SP.Encode_Trigger ((Sequence => 42, Kind => SP.Trigger_Retrain_Now), Buf, Last);
      SP.Decode_Trigger (Buf (1 .. Last), Dec_Trig, OK);
      Check (OK and then Dec_Trig.Sequence = 42 and then Dec_Trig.Kind = SP.Trigger_Retrain_Now,
             "trigger codec round-trip");
      SP.Decode_Trigger ("v1 42 bogus", Dec_Trig, OK);
      Check (not OK, "invalid trigger kind rejected");
   end Screen_Power_Tests;
begin
   Codecs;
   Power_Codecs;
   Display_Scenes_Tests;
   Screen_Power_Tests;
   Identities;
   Ordering;
   Fitting;
   Listings;
   Layouts;
   Put_Line ("output modes:" & Checks'Image & " checks," & Failures'Image & " failures");
   Put_Line (if Failures = 0 then "OUTPUT-MODES: PASS" else "OUTPUT-MODES: FAIL");
end Mode_Tests;
