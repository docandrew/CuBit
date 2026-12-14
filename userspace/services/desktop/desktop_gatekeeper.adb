------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Compositor-owned Trust Gatekeeper & System Switch Confirmation modal
--  built strictly with native CuBit toolkit layout & widgets (CuBit.UI.Boxes,
--  CuBit.UI.Window_Chrome, CuBit.UI.Draw_Raised_Box/Draw_Sunken_Box/Draw_Pane,
--  CuBit.UI.Draw_Button_Frame, CuBit.UI.Keycaps, CuBit.UI.Trust_Chain_View).
------------------------------------------------------------------------------
pragma Ada_2022;

with Box_Distribution;
with CuBit.UI.Boxes;
with CuBit.UI.Keycaps;
with CuBit.UI.Window_Chrome;
with CuBit.UI_Metrics;

package body Desktop_Gatekeeper is

   package B  renames CuBit.UI.Boxes;
   package BD renames Box_Distribution;
   package KC renames CuBit.UI.Keycaps;
   package WC renames CuBit.UI.Window_Chrome;
   package M  renames CuBit.UI_Metrics;

   use type B.Text_Style;
   use type GK.Verification_Failure;

   --  Layout widget IDs inside CuBit.UI.Boxes.Tree.
   ID_Chain      : constant B.Widget_Id := 100;
   ID_Lookup_Box : constant B.Widget_Id := 101;
   ID_OS_Seal    : constant B.Widget_Id := 102;
   --  Buttons use IDs 1 .. Max_Buttons directly.

   subtype Modal_Tree is B.Tree (Capacity => 48, Text_Capacity => 1024);

   procedure Copy_Str (Src : String; Dst : out String; Len : out Natural) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Copy_Str;

   procedure Add_Btn
     (S     : in out State;
      Kind  : Button_Kind;
      Key   : CuBit.Keys.Key;
      Label : String)
   is
   begin
      if S.Button_Count = Max_Buttons then
         return;
      end if;
      S.Button_Count := S.Button_Count + 1;
      S.Buttons (S.Button_Count).Kind := Kind;
      S.Buttons (S.Button_Count).Key := Key;
      Copy_Str (Label, S.Buttons (S.Button_Count).Label, S.Buttons (S.Button_Count).Len);
   end Add_Btn;

   procedure Update_Details_Button_Label (S : in out State) is
   begin
      for I in 1 .. S.Button_Count loop
         if S.Buttons (I).Kind = Btn_Toggle_Details then
            Copy_Str
              ((if S.Show_Details then "Hide details" else "Technical details"),
               S.Buttons (I).Label, S.Buttons (I).Len);
         end if;
      end loop;
   end Update_Details_Button_Label;

   procedure Close (S : in out State) is
   begin
      S.Kind := Kind_None;
      S.Button_Count := 0;
      S.Focused := 0;
      S.Hovered := 0;
      S.Pressing := 0;
   end Close;

   function Has_Lookup_Box (S : State) return Boolean is
     (S.Kind = Kind_App_Gatekeeper
      and then S.Options.Allow_Lookup_Publisher
      and then S.Lookup_URL_Len > 0);

   function Has_OS_Seal (S : State) return Boolean is
     (S.Kind = Kind_System_Switch
      or else (S.Kind = Kind_App_Gatekeeper
               and then not S.Options.Hard_Block));

   procedure Open_App_Gatekeeper
     (S                      : out State;
      Failure                : GK.Verification_Failure;
      App_Title              : String;
      App_ID                 : String;
      Policy_Allows_Unsigned : Boolean := True;
      Publisher_Name         : String := "";
      Fingerprint            : String := "";
      Technical              : String := "")
   is
      URL_OK : Boolean := False;
      Status : TCV.Card_Status;
   begin
      S := (others => <>);
      S.Kind := Kind_App_Gatekeeper;
      S.Failure := Failure;
      Copy_Str (App_Title, S.App_Name, S.App_Name_Len);
      Copy_Str (App_ID, S.App_ID, S.App_ID_Len);

      GK.Derive_Publisher_URL (App_ID, S.Lookup_URL, S.Lookup_URL_Len, URL_OK);
      S.Options := GK.Evaluate
        (Failure                => Failure,
         Identity               => App_ID,
         Policy_Allows_Unsigned => Policy_Allows_Unsigned,
         Publisher_URL_Valid    => URL_OK);

      if S.Options.Hard_Block then
         Status := TCV.Blocked;
         Copy_Str ("App Blocked — Cannot Verify Integrity", S.Title, S.Title_Len);
         Copy_Str
           ("CuBit blocked """ & App_Title & """ because its signature is invalid, revoked, or tampered.",
            S.Subtitle, S.Subtitle_Len);
      elsif Failure = GK.Fail_Unsigned then
         Status := TCV.Dev_Build;
         Copy_Str ("Unsigned Development Build", S.Title, S.Title_Len);
         Copy_Str
           ("""" & App_Title & """ has no developer signature. You can run it once in a sandbox, or sign it with ccl-sign.",
            S.Subtitle, S.Subtitle_Len);
      else
         Status := TCV.Needs_Approval;
         Copy_Str ("Unknown Publisher — Approval Required", S.Title, S.Title_Len);
         Copy_Str
           ("""" & App_Title & """ has a valid signature, but its publisher is not yet in your trusted signers.",
            S.Subtitle, S.Subtitle_Len);
      end if;

      declare
         Card1_Summary : constant String :=
           (if S.Options.Hard_Block then
              "Blocked: failed cryptographic verification and cannot be trusted."
            elsif Failure = GK.Fail_Unsigned then
              "No signature attached (" & App_ID & "). Cannot be permanently trusted."
            else
              "Binary intact; signed by an unrecognized publisher (" & App_ID & ").");
      begin
         TCV.Set_Card
           (Model       => S.Chain,
            Index       => 1,
            Subject     => App_Title,
            Relation    => "",
            Summary     => Card1_Summary,
            Fingerprint => (if Publisher_Name'Length = 0 then Fingerprint else ""),
            Technical   => Technical,
            Status      => Status);
      end;

      if Publisher_Name'Length > 0 then
         declare
            Pub_Summary : constant String :=
              (if S.Options.Hard_Block then
                 "Signature or certificate chain rejected by SIGN-001."
               elsif Failure = GK.Fail_Unsigned then
                 "Unsigned local development artifact."
               else
                 "Not in your trusted signers yet (Apps only — cannot sign OS or drivers).");
         begin
            TCV.Set_Card
              (Model       => S.Chain,
               Index       => 2,
               Subject     => Publisher_Name,
               Relation    => "Signed by",
               Summary     => Pub_Summary,
               Fingerprint => Fingerprint,
               Technical   => (if S.Options.Allow_Lookup_Publisher and then S.Lookup_URL_Len > 0
                               then "Lookup: " & S.Lookup_URL (1 .. S.Lookup_URL_Len)
                               else "Ceiling: Application_Authority only"),
               Status      => Status);
         end;
      end if;

      Add_Btn (S, Btn_Toggle_Details, CuBit.Keys.D, "Technical details");
      if S.Options.Hard_Block then
         Add_Btn (S, Btn_Cancel, CuBit.Keys.Escape, "Close");
         S.Focused := 2;
      else
         Add_Btn (S, Btn_Cancel, CuBit.Keys.Escape, "Cancel");
         if S.Options.Allow_Run_Sandboxed then
            Add_Btn (S, Btn_Run_Sandboxed, CuBit.Keys.Digit_1, "Run Sandboxed");
         end if;
         if S.Options.Allow_Trust_This_App then
            Add_Btn (S, Btn_Trust_App, CuBit.Keys.Digit_2, "Trust This App");
         end if;
         if S.Options.Allow_Lookup_Publisher then
            Add_Btn (S, Btn_Lookup_Publisher, CuBit.Keys.Digit_3, "Look Up Publisher");
         end if;
         S.Focused := 2;
      end if;
   end Open_App_Gatekeeper;

   procedure Open_System_Switch
     (S          : out State;
      Title      : String;
      Subtitle   : String;
      Chain      : TCV.Chain_Model;
      Switch_Tag : Natural := 0)
   is
   begin
      S := (others => <>);
      S.Kind := Kind_System_Switch;
      S.Switch_Tag := Switch_Tag;
      Copy_Str (Title, S.Title, S.Title_Len);
      Copy_Str (Subtitle, S.Subtitle, S.Subtitle_Len);
      S.Chain := Chain;
      Add_Btn (S, Btn_Toggle_Details, CuBit.Keys.D, "Technical details");
      Add_Btn (S, Btn_Cancel, CuBit.Keys.Escape, "Cancel");
      Add_Btn (S, Btn_Confirm_Switch, CuBit.Keys.Enter, "Confirm Switch");
      S.Focused := 2;
   end Open_System_Switch;

   --  Button width matching CuBit.UI.Message_Dialogs / CuBit.UI.Widgets.Button_Width.
   function Button_Width (Slot : Button_Slot) return Natural is
      LW    : constant Natural := UI.UI_Text_Width (Slot.Label (1 .. Slot.Len));
      Cap_W : constant Natural := KC.Key_Width (Slot.Key);
   begin
      return Natural'Max
        (B.Button_Minimum_Width,
         2 * UI.BUTTON_TEXT_INSET + LW + M.Space_S + Cap_W);
   end Button_Width;

   --  Build the declarative CuBit.UI.Boxes tree for the dialog's client area.
   procedure Describe_Client (S : State; T : out Modal_Tree; Content_W : Natural) is
      LH       : constant Natural := Natural'Max (16, UI.UI_Text_Height);
      Chain_H  : constant Natural := Natural'Max (48, TCV.Measure_Height (S.Chain, S.Show_Details));
      Lookup_H : constant Natural := LH * 2 + M.Space_L + M.Space_S;
      Seal_H   : constant Natural := LH * 2 + M.Space_L + M.Space_M;
      Row_W    : Natural := 0;
      In_Row   : Boolean := False;
   begin
      B.Clear (T);
      B.Begin_Column
        (T, Spacing => M.Space_M, Margin => M.Space_L,
         Align => B.Align_Start, Width_Growth => B.Fill);

      --  Auto-wrapping native label (never cuts words with "...")
      B.Add_Wrapping_Label (T, S.Subtitle (1 .. S.Subtitle_Len), B.Body_Text);

      --  Reusable native Trust_Chain_View block
      B.Add_Block
        (T, ID_Chain,
         Width  => (Content_W, Content_W, BD.Expanding, 1),
         Height => (Chain_H, Chain_H, BD.Fixed, 1));

      if Has_Lookup_Box (S) then
         B.Add_Block
           (T, ID_Lookup_Box,
            Width  => (Content_W, Content_W, BD.Expanding, 1),
            Height => (Lookup_H, Lookup_H, BD.Fixed, 1));
      end if;

      if Has_OS_Seal (S) then
         B.Add_Block
           (T, ID_OS_Seal,
            Width  => (Content_W, Content_W, BD.Expanding, 1),
            Height => (Seal_H, Seal_H, BD.Fixed, 1));
      end if;

      --  Action buttons laid out in native CuBit.UI.Boxes rows (wrapping cleanly)
      for I in 1 .. S.Button_Count loop
         declare
            BW : constant Natural := Natural'Min (Content_W, Button_Width (S.Buttons (I)));
         begin
            if In_Row and then Row_W + M.Space_S + BW > Content_W then
               B.Add_Glue (T);
               B.End_Box (T);
               In_Row := False;
               Row_W := 0;
            end if;
            if not In_Row then
               B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               In_Row := True;
            end if;
            B.Add_Block
              (T, B.Widget_Id (I),
               Width  => (BW, BW, BD.Fixed, 1),
               Height => (M.Control_Height, M.Control_Height, BD.Fixed, 1));
            Row_W := (if Row_W = 0 then BW else Row_W + M.Space_S + BW);
         end;
      end loop;
      if In_Row then
         B.Add_Glue (T);
         B.End_Box (T);
      end if;

      B.End_Box (T);
   end Describe_Client;

   procedure Lay_Out_Dialog
     (S      : State;
      Screen : UI.Rect;
      Frame  : out UI.Rect;
      T      : out Modal_Tree)
   is
      Target_W  : constant Natural :=
        Natural'Min (42 * M.Base_Em, (if Screen.w > 2 * M.Space_L then Screen.w - 2 * M.Space_L else Screen.w));
      Dialog_W  : constant Natural := Natural'Max (28 * M.Base_Em, Target_W);
      Content_W : constant Natural :=
        (if Dialog_W > 2 * M.Space_L + 2 * WC.Border_Width
         then Dialog_W - 2 * M.Space_L - 2 * WC.Border_Width
         else 1);
      Least, Wanted : B.Size;
      Dialog_H  : Natural;
      X, Y      : Natural;
      Client_R  : UI.Rect;
   begin
      if S.Kind = Kind_None or else Screen.w = 0 or else Screen.h = 0 then
         Frame := (0, 0, 0, 0);
         B.Clear (T);
         return;
      end if;

      Describe_Client (S, T, Content_W);
      B.Measure (T, Least, Wanted);
      Dialog_H := WC.Client_Top + Natural'Max (Least.Height, Wanted.Height) + WC.Border_Width;
      if Screen.h > 2 * M.Space_L and then Dialog_H > Screen.h - 2 * M.Space_L then
         Dialog_H := Screen.h - 2 * M.Space_L;
      end if;

      X := Screen.x + (if Screen.w > Dialog_W then (Screen.w - Dialog_W) / 2 else 0);
      Y := Screen.y + (if Screen.h > Dialog_H then (Screen.h - Dialog_H) / 2 else 0);
      Frame := (X, Y, Dialog_W, Dialog_H);

      Client_R :=
        (x => X + WC.Border_Width,
         y => Y + WC.Client_Top,
         w => (if Dialog_W > 2 * WC.Border_Width then Dialog_W - 2 * WC.Border_Width else 0),
         h => (if Dialog_H > WC.Client_Top + WC.Border_Width then Dialog_H - WC.Client_Top - WC.Border_Width else 0));
      B.Arrange (T, Client_R);
   end Lay_Out_Dialog;

   function Modal_Rect (S : State; Screen : UI.Rect) return UI.Rect is
      Frame : UI.Rect;
      T     : Modal_Tree;
   begin
      Lay_Out_Dialog (S, Screen, Frame, T);
      return Frame;
   end Modal_Rect;

   function Button_Rect
     (S      : State;
      Screen : UI.Rect;
      Index  : Button_Index) return UI.Rect
   is
      Frame : UI.Rect;
      T     : Modal_Tree;
   begin
      if S.Kind = Kind_None or else Index > S.Button_Count then
         return (0, 0, 0, 0);
      end if;
      Lay_Out_Dialog (S, Screen, Frame, T);
      return B.Bounds (T, B.Widget_Id (Index));
   end Button_Rect;

   procedure Activate_Button
     (S        : in out State;
      Index    : Button_Index;
      Changed  : out Boolean;
      Resolved : out Action)
   is
   begin
      Changed := True;
      Resolved := Act_None;
      if Index > S.Button_Count then
         Changed := False;
         return;
      end if;
      case S.Buttons (Index).Kind is
         when Btn_Toggle_Details =>
            S.Show_Details := not S.Show_Details;
            Update_Details_Button_Label (S);
            return;
         when Btn_Cancel =>
            Resolved := Act_Cancel;
         when Btn_Run_Sandboxed =>
            Resolved := (if S.Options.Allow_Run_Sandboxed then Act_Run_Sandboxed else Act_Cancel);
         when Btn_Trust_App =>
            Resolved := (if S.Options.Allow_Trust_This_App then Act_Trust_This_App else Act_Cancel);
         when Btn_Lookup_Publisher =>
            Resolved := (if S.Options.Allow_Lookup_Publisher then Act_Lookup_Publisher else Act_Cancel);
         when Btn_Confirm_Switch =>
            Resolved := Act_Confirm_Switch;
      end case;
      Close (S);
   end Activate_Button;

   procedure Handle_Key
     (S        : in out State;
      Key      : CuBit.Keys.Key;
      Changed  : out Boolean;
      Resolved : out Action)
   is
      use type CuBit.Keys.Key;
   begin
      Changed := False;
      Resolved := Act_None;
      if S.Kind = Kind_None or else S.Button_Count = 0 then
         return;
      end if;

      if Key = CuBit.Keys.Escape then
         Close (S);
         Changed := True;
         Resolved := Act_Cancel;
         return;
      elsif Key = CuBit.Keys.Tab or else Key = CuBit.Keys.Right then
         S.Focused := (if S.Focused >= S.Button_Count then 1 else S.Focused + 1);
         Changed := True;
         return;
      elsif Key = CuBit.Keys.Left then
         S.Focused := (if S.Focused <= 1 then S.Button_Count else S.Focused - 1);
         Changed := True;
         return;
      elsif Key = CuBit.Keys.Enter or else Key = CuBit.Keys.Space then
         if S.Focused in 1 .. S.Button_Count then
            Activate_Button (S, S.Focused, Changed, Resolved);
         end if;
         return;
      end if;

      for I in 1 .. S.Button_Count loop
         if S.Buttons (I).Key = Key then
            Activate_Button (S, I, Changed, Resolved);
            return;
         end if;
      end loop;
   end Handle_Key;

   procedure Handle_Pointer
     (S        : in out State;
      Screen   : UI.Rect;
      X, Y     : Natural;
      Pressed  : Boolean;
      Released : Boolean;
      Changed  : out Boolean;
      Resolved : out Action)
   is
      Frame  : UI.Rect;
      T      : Modal_Tree;
      Hit_Id : B.Widget_Id;
      Hit    : Natural range 0 .. Max_Buttons := 0;
   begin
      Changed := False;
      Resolved := Act_None;
      if S.Kind = Kind_None or else S.Button_Count = 0 then
         return;
      end if;

      Lay_Out_Dialog (S, Screen, Frame, T);
      Hit_Id := B.Hit (T, X, Y);
      if Hit_Id >= 1 and then Hit_Id <= B.Widget_Id (S.Button_Count) then
         Hit := Natural (Hit_Id);
      end if;

      if Hit /= S.Hovered then
         S.Hovered := Hit;
         if Hit /= 0 then
            S.Focused := Hit;
         end if;
         Changed := True;
      end if;

      if Pressed then
         if Hit /= S.Pressing then
            S.Pressing := Hit;
            Changed := True;
         end if;
      elsif Released then
         declare
            Active : constant Natural range 0 .. Max_Buttons := S.Pressing;
         begin
            S.Pressing := 0;
            if Active /= 0 then
               Changed := True;
               if Active = Hit then
                  Activate_Button (S, Active, Changed, Resolved);
               end if;
            end if;
         end;
      end if;
   end Handle_Pointer;

   procedure Draw
     (S              : State;
      C              : UI.Canvas;
      Screen         : UI.Rect;
      Colors         : UI.Theme;
      OS_Code_Text   : String;
      OS_Paired      : Boolean;
      OS_Seconds_Rem : Natural)
   is
      Frame   : UI.Rect;
      T       : Modal_Tree;
      LH      : constant Natural := Natural'Max (16, UI.UI_Text_Height);
      Stripe  : UI.Color;

      procedure Paint_Text
        (X, Y  : Natural;
         Text  : String;
         Style : B.Text_Style;
         Id    : B.Widget_Id)
      is
         pragma Unreferenced (Id);
         Ink : constant UI.Color := (if Style = B.Muted_Text then Colors.muted else Colors.text);
      begin
         UI.Draw_UI_Text_Transparent (C, X, Y, Text, Ink);
      end Paint_Text;

      procedure Paint_Box_Button (R : UI.Rect; Label : String; Id : B.Widget_Id) is
         pragma Unreferenced (R, Label, Id);
      begin
         null;
      end Paint_Box_Button;

      procedure Draw_Layout_Labels is new B.Draw (Paint_Text, Paint_Box_Button);
   begin
      if S.Kind = Kind_None then
         return;
      end if;
      Lay_Out_Dialog (S, Screen, Frame, T);
      if Frame.w < 100 or else Frame.h < 100 then
         return;
      end if;

      if S.Kind = Kind_System_Switch then
         Stripe := Colors.good;
      elsif S.Options.Hard_Block then
         Stripe := Colors.danger;
      elsif S.Failure = GK.Fail_Unsigned then
         Stripe := Colors.selection;
      else
         Stripe := Colors.accent;
      end if;

      --  Native CuBit dialog frame: drop shadow + raised panel + Window_Chrome
      --  4px identity stripe + themed title bar + menu rule (light & dark native).
      UI.Fill_Rect (C, (Frame.x + 3, Frame.y + 3, Frame.w, Frame.h), Colors.darkShadow);
      UI.Draw_Raised_Box (C, Frame, Colors);
      UI.Fill_Rect (C, (Frame.x + WC.Border_Width, Frame.y + WC.Border_Width,
                        Frame.w - 2 * WC.Border_Width, WC.Stripe_Height), Stripe);
      UI.Fill_Rect (C, (Frame.x + WC.Border_Width, Frame.y + WC.Bar_Top,
                        Frame.w - 2 * WC.Border_Width, WC.Bar_Height), Colors.titleBar);
      UI.Fill_Rect (C, (Frame.x + WC.Border_Width, Frame.y + WC.Bar_Top + WC.Bar_Height,
                        Frame.w - 2 * WC.Border_Width, WC.Rule_Height), Colors.menuRule);
      UI.Draw_Emphasis_Text_Transparent
        (C, Frame.x + M.Space_L, Frame.y + WC.Bar_Top + (WC.Bar_Height - LH) / 2,
         UI.Fit_UI_Text (S.Title (1 .. S.Title_Len), Frame.w - 2 * M.Space_L),
         Colors.text);

      --  Native wrapped subtitle via CuBit.UI.Boxes
      Draw_Layout_Labels (T);

      --  Native Trust_Chain_View cards
      declare
         Chain_R : constant UI.Rect := B.Bounds (T, ID_Chain);
      begin
         if Chain_R.w >= 40 and then Chain_R.h > 0 then
            TCV.Draw_Chain
              (C            => UI.With_Clip (C, Chain_R),
               X            => Chain_R.x,
               Origin_Y     => Integer (Chain_R.y),
               Width        => Chain_R.w,
               Colors       => Colors,
               Model        => S.Chain,
               Show_Details => S.Show_Details);
         end if;
      end;

      --  Native Publisher Lookup pane (Draw_Pane + Draw_Sunken_Box)
      if Has_Lookup_Box (S) then
         declare
            Box   : constant UI.Rect := B.Bounds (T, ID_Lookup_Box);
            URL   : constant String := S.Lookup_URL (1 .. S.Lookup_URL_Len);
            Well  : constant UI.Rect :=
              (Box.x + M.Space_S, Box.y + LH + 2,
               (if Box.w > 2 * M.Space_S then Box.w - 2 * M.Space_S else 1),
               LH + M.Space_XS + 2);
         begin
            if Box.w >= 60 and then Box.h >= LH * 2 then
               UI.Draw_Pane (C, Box, Colors, "Publisher Lookup (Apps Only — Never OS or Drivers)");
               UI.Draw_Sunken_Box (C, Well, Colors.field, Colors);
               UI.Draw_Code_Text_Transparent
                 (UI.With_Clip (C, Well), Well.x + M.Space_S, Well.y + (Well.h - LH) / 2,
                  UI.Fit_Code_Text (URL, (if Well.w > 2 * M.Space_S then Well.w - 2 * M.Space_S else 1)),
                  Colors.text);
            end if;
         end;
      end if;

      --  Native OS-to-User Reverse-TOTP Verification Seal strip
      if Has_OS_Seal (S) then
         declare
            Seal_R : constant UI.Rect := B.Bounds (T, ID_OS_Seal);
         begin
            TCV.Draw_OS_Verify_Strip
              (C             => C,
               Bounds        => Seal_R,
               Colors        => Colors,
               Code_Text     => OS_Code_Text,
               Paired        => OS_Paired,
               Remaining_Sec => OS_Seconds_Rem);
         end;
      end if;

      --  Native CuBit dialog buttons matching CuBit.UI.Message_Dialogs
      --  (Draw_Button_Frame + CuBit.UI.Keycaps.Draw_Key + Draw_Focus_Ring).
      for I in 1 .. S.Button_Count loop
         declare
            BR      : constant UI.Rect := B.Bounds (T, B.Widget_Id (I));
            Slot    : Button_Slot renames S.Buttons (I);
            Style   : constant UI.Button_Style :=
              (if S.Pressing = I then UI.Button_Pressed
               elsif S.Hovered = I or else S.Focused = I then UI.Button_Hot
               else UI.Button_Normal);
            LW      : constant Natural := UI.UI_Text_Width (Slot.Label (1 .. Slot.Len));
            Cap_W   : constant Natural := KC.Key_Width (Slot.Key);
            Cap_H   : constant Natural := KC.Height;
            Tot_W   : constant Natural := LW + M.Space_S + Cap_W;
            SX      : constant Natural := BR.x + (if BR.w > Tot_W then (BR.w - Tot_W) / 2 else M.Space_S);
            Clipped : constant UI.Canvas := UI.With_Clip (C, BR);
            Tone    : constant KC.Tone :=
              (case Slot.Kind is
                 when Btn_Confirm_Switch | Btn_Lookup_Publisher => KC.Accent,
                 when Btn_Trust_App                             => KC.Danger,
                 when others                                    => KC.Neutral);
         begin
            if BR.w > 0 and then BR.h > 0 then
               UI.Draw_Button_Frame (C, BR, Colors, Style);
               UI.Draw_UI_Text_Transparent
                 (Clipped, SX, BR.y + (BR.h - Natural'Min (BR.h, LH)) / 2,
                  Slot.Label (1 .. Slot.Len), Colors.text);
               KC.Draw_Key
                 (Clipped, SX + LW + M.Space_S,
                  BR.y + (BR.h - Natural'Min (BR.h, Cap_H)) / 2,
                  Slot.Key, Colors, Shade => Tone);
               if S.Focused = I then
                  UI.Draw_Focus_Ring (C, BR, Colors);
               end if;
            end if;
         end;
      end loop;
   end Draw;

end Desktop_Gatekeeper;
