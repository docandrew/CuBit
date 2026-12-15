pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Desktop_Protocol;
with CuBit.UI;
with CuBit.UI.Accessibility;
with OSK_Layouts;

procedure A11y_IME_Tests is
   package A11y renames CuBit.UI.Accessibility;
   package DP   renames CuBit.Desktop_Protocol;
   package L    renames OSK_Layouts;
   use type A11y.Role_Kind, A11y.Text_Direction, A11y.Text_Input_Hint,
            DP.Status_Code, DP.Input_Method_Hint, DP.IME_Action_Kind,
            DP.Surface_Name, DP.HID_Usage_ID, DP.Rectangle, L.Key_Kind;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   function Contains (Haystack : String; Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Needle'Length > Haystack'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         if Haystack (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   S        : A11y.Snapshot;
   Exported : A11y.Snapshot;
   Report   : A11y.IME_Report;
begin
   --  1. Locale & RTL direction support (i18n from day 0)
   A11y.Reset (S, Locale => A11y.Make_Locale ("ar-SA"), Direction => A11y.Direction_RTL);
   Check (S.Locale.Text (1 .. S.Locale.Length) = "ar-SA", "locale ar-SA preserved");
   Check (S.Direction = A11y.Direction_RTL, "direction RTL preserved");
   Check (A11y.Make_Locale ("bad;locale!").Text (1 .. 5) = "en-US", "invalid locale falls back to en-US");

   --  2. Password field NEVER stores raw secret bytes in Arena
   A11y.Reset (S, Locale => A11y.Make_Locale ("en-US"), Direction => A11y.Direction_LTR);
   A11y.Add_Node
     (S          => S,
      ID         => 10,
      Parent_ID  => 0,
      Role       => A11y.Role_Password_Field,
      Bounds     => (20, 40, 220, 28),
      Name       => "Vault Passphrase",
      Value      => "SuperSecret42!",
      State      => (Focused => True, others => False),
      Input_Hint => A11y.Hint_Password);
   Check (S.Count = 1, "password node added");
   Check (A11y.Name_Of (S, 1) = "Vault Passphrase", "password label preserved for screen reader");
   Check (A11y.Value_Of (S, 1) = "", "password value returns empty");
   Check (S.Nodes (1).State.Sensitive, "password node forced Sensitive=True");
   Check (not Contains (S.Arena, "SuperSecret42!"), "raw password NEVER written to Snapshot.Arena");

   --  3. Plain text field stores value in normal domain, scrubbed on Shielded export
   A11y.Add_Node
     (S          => S,
      ID         => 20,
      Parent_ID  => 0,
      Role       => A11y.Role_Text_Field,
      Bounds     => (20, 80, 300, 28),
      Name       => "Notes",
      Value      => "ConfidentialMemo99",
      State      => (Focused => True, others => False),
      Input_Hint => A11y.Hint_Plain_Text);
   Check (A11y.Value_Of (S, 2) = "ConfidentialMemo99", "normal text field readable in unshielded snapshot");
   Check (Contains (S.Arena, "ConfidentialMemo99"), "normal text present in local arena");

   A11y.Sanitize_For_Export (Source => S, Shielded => True, Exported => Exported);
   Check (Exported.Count = 2, "shielded export preserves node count");
   Check (A11y.Name_Of (Exported, 2) = "Notes", "shielded export preserves widget label");
   Check (A11y.Value_Of (Exported, 2) = "", "shielded export empties text field value");
   Check (Exported.Nodes (2).State.Sensitive, "shielded export marks text field Sensitive");
   Check (not Contains (Exported.Arena, "ConfidentialMemo99"),
          "shielded export physically scrubs value bytes from Arena");

   --  4. Shielded snapshot drops text values at ingestion time
   A11y.Reset (S, Shielded => True);
   A11y.Add_Node
     (S          => S,
      ID         => 30,
      Parent_ID  => 0,
      Role       => A11y.Role_Text_Field,
      Bounds     => (10, 10, 200, 24),
      Name       => "Secret Token",
      Value      => "tok_live_xyz123",
      Input_Hint => A11y.Hint_Plain_Text);
   Check (not Contains (S.Arena, "tok_live_xyz123"), "shielded snapshot rejects text value at Add_Node");

   --  5. Least-privilege IME_Report projection
   A11y.Note_Text_Input (S, Focused_ID => 30, Hint => A11y.Hint_Password, Caret => (50, 14, 2, 18));
   Report := A11y.Extract_IME_Report (S);
   Check (Report.Active and then Report.Hint = A11y.Hint_Password, "IME report active + password hint");
   Check (Report.Caret.x = 50 and then Report.Caret.h = 18, "IME report caret rect preserved");

   --  6. Desktop_Protocol: Report_Text_Input round-trip & malformed rejection
   declare
      Req : constant DP.Text_Input_Report_Request :=
        (Surface => 42,
         Hint    => DP.IME_Hint_Password,
         Caret   => (X => 120, Y => 340, Width => 2, Height => 18));
      W   : DP.Wire_Message := DP.Encode_Text_Input_Report (Req);
      D   : DP.Text_Input_Report_Decoding := DP.Decode_Text_Input_Report (W);
   begin
      Check (D.Valid and then D.Value.Surface = 42
             and then D.Value.Hint = DP.IME_Hint_Password
             and then D.Value.Caret = (120, 340, 2, 18),
             "Report_Text_Input round-trip");

      W.Words (0) := 0;
      D := DP.Decode_Text_Input_Report (W);
      Check (not D.Valid, "Report_Text_Input rejects surface 0");

      W := DP.Encode_Text_Input_Report (Req);
      W.Words (1) := 999;
      D := DP.Decode_Text_Input_Report (W);
      Check (not D.Valid, "Report_Text_Input rejects invalid hint tag");
   end;

   --  7. Desktop_Protocol: Inject_Input_Method security validation
   declare
      W : DP.Wire_Message;
      D : DP.IME_Inject_Decoding;
   begin
      --  Valid Emoji Unicode scalar (Rocket U+1F680)
      W := DP.Encode_IME_Inject
        ((Surface   => 7,
          Action    => DP.IME_Commit_Text,
          Codepoint => 16#1F680#,
          Key       => DP.No_HID_Usage,
          Modifiers => (others => <>)));
      D := DP.Decode_IME_Inject (W);
      Check (D.Valid and then D.Value.Action = DP.IME_Commit_Text
             and then D.Value.Codepoint = 16#1F680#,
             "IME_Commit_Text accepts Rocket emoji U+1F680");

      --  Valid accented Latin (ñ U+00F1)
      W := DP.Encode_IME_Inject
        ((Surface   => 7,
          Action    => DP.IME_Commit_Text,
          Codepoint => 16#00F1#,
          Key       => DP.No_HID_Usage,
          Modifiers => (others => <>)));
      D := DP.Decode_IME_Inject (W);
      Check (D.Valid and then D.Value.Action = DP.IME_Commit_Text
             and then D.Value.Codepoint = 16#00F1#,
             "IME_Commit_Text accepts accented Latin U+00F1");

      --  Reject control characters (< 0x20), DEL (0x7F), UTF-16 surrogates, > 0x10FFFF
      W.Words (2) := 16#000A#;
      Check (not DP.Decode_IME_Inject (W).Valid, "IME_Commit_Text rejects control char U+000A");

      W.Words (2) := 16#007F#;
      Check (not DP.Decode_IME_Inject (W).Valid, "IME_Commit_Text rejects DEL U+007F");

      W.Words (2) := 16#D800#;
      Check (not DP.Decode_IME_Inject (W).Valid, "IME_Commit_Text rejects surrogate U+D800");

      W.Words (2) := 16#110000#;
      Check (not DP.Decode_IME_Inject (W).Valid, "IME_Commit_Text rejects out-of-range U+110000");

      --  Valid HID key (Enter with Shift)
      W := DP.Encode_IME_Inject
        ((Surface   => 7,
          Action    => DP.IME_Commit_Key,
          Codepoint => 0,
          Key       => (16#0028#, DP.HID_Page_Keyboard),
          Modifiers => (Shift => True, others => <>)));
      D := DP.Decode_IME_Inject (W);
      Check (D.Valid and then D.Value.Action = DP.IME_Commit_Key
             and then D.Value.Key.Usage_ID = 16#0028#
             and then D.Value.Modifiers.Shift and then not D.Value.Modifiers.Super,
             "IME_Commit_Key accepts Enter+Shift without Super");

      --  CRITICAL SECURITY CHECK: forged wire Super modifier (bit 6 = 64) MUST be rejected!
      W.Words (3) := DP.Encode_Modifier_Payload ((Super => True, others => <>));
      Check (not DP.Decode_IME_Inject (W).Valid, "IME_Commit_Key rejects forged Super modifier");

      --  Repeat flag MUST also be rejected on IME injection
      W.Words (3) := DP.Encode_Modifier_Payload ((Repeat => True, others => <>));
      Check (not DP.Decode_IME_Inject (W).Valid, "IME_Commit_Key rejects forged Repeat modifier");
   end;

   --  8. Desktop_Protocol: Query_Input_Method reply round-trip
   declare
      Item : constant DP.IME_Query_Result :=
        (Status => DP.Success,
         Active => True,
         Hint   => DP.IME_Hint_Numeric,
         Caret  => (X => 200, Y => 150, Width => 2, Height => 16));
      W : constant DP.Wire_Message := DP.Encode_IME_Query_Result (Item);
      Q : constant DP.IME_Query_Result := DP.Decode_IME_Query_Result (W);
   begin
      Check (Q.Status = DP.Success and then Q.Active
             and then Q.Hint = DP.IME_Hint_Numeric
             and then Q.Caret = (200, 150, 2, 16),
             "Query_Input_Method reply round-trip");
   end;

   --  9. Validate every key across all 4 OSK_Layouts modes (ABC, Symbols, Intl, Emoji)
   declare
      All_Valid : Boolean := True;
   begin
      for Mode in L.Keyboard_Mode loop
         declare
            G : constant L.Key_Grid := L.Grid_For (Mode);
         begin
            for R in L.Row_Index loop
               for C in L.Col_Index loop
                  declare
                     K : constant L.Key_Def := G (R) (C);
                  begin
                     if K.Kind = L.Key_Char then
                        if not DP.Valid_IME_Codepoint (K.Codepoint)
                          or else not DP.Valid_IME_Codepoint (K.Shift_CP)
                        then
                           All_Valid := False;
                        end if;
                     elsif K.Kind = L.Key_HID then
                        if not DP.Valid_HID_Usage (K.HID) then
                           All_Valid := False;
                        end if;
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end loop;
      Check (All_Valid, "all OSK_Layouts keys have valid Unicode codepoints / HID usages");
   end;

   --  10. Desktop_Protocol.Valid_Input_Envelope accepts full Unicode scalars for Text_Entered
   Check (DP.Valid_Input_Envelope ((DP.Text_Entered, 1, 16#0142#, 0, False)),
          "Text_Entered accepts Latin Ext-A U+0142 (ł)");
   Check (DP.Valid_Input_Envelope ((DP.Text_Entered, 2, 16#03A9#, 0, False)),
          "Text_Entered accepts Greek U+03A9 (Ω)");
   Check (DP.Valid_Input_Envelope ((DP.Text_Entered, 3, 16#0416#, 0, False)),
          "Text_Entered accepts Cyrillic U+0416 (Ж)");
   Check (DP.Valid_Input_Envelope ((DP.Text_Entered, 4, 16#20AC#, 0, False)),
          "Text_Entered accepts Euro U+20AC (€)");
   Check (DP.Valid_Input_Envelope ((DP.Text_Entered, 5, 16#1F680#, 0, False)),
          "Text_Entered accepts Emoji U+1F680");
   Check (not DP.Valid_Input_Envelope ((DP.Text_Entered, 6, 16#D800#, 0, False)),
          "Text_Entered rejects surrogate U+D800");
   Check (not DP.Valid_Input_Envelope ((DP.Text_Entered, 7, 16#11_0000#, 0, False)),
          "Text_Entered rejects out-of-range U+110000");

   Ada.Text_IO.Put_Line ("a11y-ime tests: passed=" & Passed'Image & " failed=" & Failed'Image);
   if Failed > 0 then
      raise Program_Error with "a11y-ime tests failed";
   end if;
end A11y_IME_Tests;
