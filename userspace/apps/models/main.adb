------------------------------------------------------------------------------
--  CuBit Models (models.app) — AI Tasks, Model Library & Live Tester
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Machined Alloy desktop app for managing AI on CuBit:
--    1. Tasks   — choose which model powers each app task (Spam Filter,
--                 Email Priority, Text Summaries, General Assistant) with
--                 plain-English privacy tiers and automatic on-demand loading.
--    2. Library — scalable catalog with live search, Downloaded filter,
--                 List/Grid view, Name/Size/Interface sorting, and a
--                 View Details inspector (publisher, date, license, tech info).
--    3. Try It  — interactive playground with editable input fields, gray
--                 placeholder suggestions, example presets, and live output.
--
--  All IPC runs asynchronously on Models_Worker (CuBit.UI.Async_Worker) so
--  model loading and inference never block the UI thread.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Handles;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Busy_Bars;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Line_Edits;
with CuBit.UI.State;
with CuBit.UI.Status_Lines;
with CuBit.UI.Tables;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Models;
with Models.Adapter;
with Models.Policy;
with Models_Client;
with Models_Library;
with Models_Worker;
with Startup;
with CuBit.Messages; use CuBit.Messages;

procedure Main is
   use ASCII;
   package B    renames CuBit.UI.Boxes;
   package BB   renames CuBit.UI.Busy_Bars;
   package BR   renames CuBit.UI.Boxes.Render;
   package H    renames CuBit.Handles;
   package Keys renames CuBit.Keys;
   package M    renames CuBit.UI_Metrics;
   package MC   renames Models_Client;
   package ML   renames Models_Library;
   package MW      renames Models_Worker;
   package SL      renames CuBit.UI.Status_Lines;
   package Tables  renames CuBit.UI.Tables;
   package Widgets renames CuBit.UI.Widgets;

   package Short_Edit is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 128);
   package Long_Edit  is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 480);

   use type Keys.Key;
   use type MC.Client_Access;
   use type ML.Sort_Field;
   use type ML.View_Mode;
   use type Models.Adapter.Binding_Mode;
   use type Models.Policy.Admission_Verdict;
   use type Models.Policy.Locality;
   use type Models.Spam_Verdict;
   use type MW.Job_Kind;
   use type Tables.Sort_Order;

   INITIAL_WIDTH    : constant Positive := 1000;
   INITIAL_HEIGHT   : constant Positive := 680;
   MIN_WIDTH        : constant Positive := 780;
   MIN_HEIGHT       : constant Positive := 540;
   POLL_INTERVAL_MS : constant Unsigned_64 := 4_000;
   DEFAULT_GGUF     : constant String := "smollm2-135m-q8_0.gguf";

   --  Control IDs
   CTL_TAB_TASKS          : constant CuBit.UI.Controls.Control_ID := 1;
   CTL_TAB_LIBRARY        : constant CuBit.UI.Controls.Control_ID := 2;
   CTL_TAB_TRY            : constant CuBit.UI.Controls.Control_ID := 3;
   CTL_SPLIT              : constant CuBit.UI.Controls.Control_ID := 5;
   CTL_SCROLL_LEFT        : constant CuBit.UI.Controls.Control_ID := 6;
   CTL_SCROLL_RIGHT       : constant CuBit.UI.Controls.Control_ID := 7;
   LAYOUT_STATUS          : constant B.Widget_Id := 8;
   LAYOUT_TABS            : constant B.Widget_Id := 9;
   LAYOUT_BUSY            : constant B.Widget_Id := 10;
   CTL_TECH_TOGGLE        : constant CuBit.UI.Controls.Control_ID := 11;
   CTL_QUICK_LOAD         : constant CuBit.UI.Controls.Control_ID := 12;

   --  Library toolbar & details panel controls
   CTL_LIB_SEARCH          : constant CuBit.UI.Controls.Control_ID := 13;
   CTL_LIB_SORT_DL         : constant CuBit.UI.Controls.Control_ID := 14;
   CTL_LIB_VIEW_SEG        : constant CuBit.UI.Controls.Control_ID := 15; -- 15..16 (Table, Grid)
   CTL_LIB_SORT_NAME       : constant CuBit.UI.Controls.Control_ID := 17;
   CTL_LIB_SORT_SIZE       : constant CuBit.UI.Controls.Control_ID := 18;
   CTL_LIB_SORT_IFACE      : constant CuBit.UI.Controls.Control_ID := 19;
   CTL_LIB_CLOSE_DETAILS   : constant CuBit.UI.Controls.Control_ID := 29;
   CTL_LIB_DETAIL_LOAD     : constant CuBit.UI.Controls.Control_ID := 30;
   CTL_LIB_SPLIT           : constant CuBit.UI.Controls.Control_ID := 31;
   LAYOUT_LIB_TABLE        : constant B.Widget_Id := 32;
   CTL_LIB_TABLE_SURF      : constant CuBit.UI.Controls.Control_ID := 33;
   CTL_LIB_TABLE_SCROLL    : constant CuBit.UI.Controls.Control_ID := 34;
   CTL_LIB_TOOLBAR_DETAILS : constant CuBit.UI.Controls.Control_ID := 35;
   CTL_LIB_TOOLBAR_LOAD    : constant CuBit.UI.Controls.Control_ID := 36;
   LAYOUT_TRY_SEG          : constant B.Widget_Id := 37;
   CTL_LIB_COL_BASE        : constant Tables.Column_ID_Base := 500; -- 500..515

   CTL_TASK_FIRST         : constant CuBit.UI.Controls.Control_ID := 20;  -- 20..25
   CTL_MODEL_FIRST        : constant CuBit.UI.Controls.Control_ID := 40;  -- 40..49
   CTL_LIB_ROW_FIRST      : constant CuBit.UI.Controls.Control_ID := 100; -- 100..163
   CTL_LIB_DETAILS_FIRST  : constant CuBit.UI.Controls.Control_ID := 200; -- 200..263
   CTL_LIB_LOAD_FIRST     : constant CuBit.UI.Controls.Control_ID := 300; -- 300..363

   --  Try It controls
   CTL_TRY_TASK_SPAM      : constant CuBit.UI.Controls.Control_ID := 400;
   CTL_TRY_TASK_URGENCY   : constant CuBit.UI.Controls.Control_ID := 401;
   CTL_TRY_TASK_SUMMARIZE : constant CuBit.UI.Controls.Control_ID := 402;
   CTL_TRY_TASK_ASSISTANT : constant CuBit.UI.Controls.Control_ID := 403;
   CTL_TRY_TASK_PRIVACY   : constant CuBit.UI.Controls.Control_ID := 404;
   CTL_TRY_FROM           : constant CuBit.UI.Controls.Control_ID := 410;
   CTL_TRY_SUBJECT        : constant CuBit.UI.Controls.Control_ID := 411;
   CTL_TRY_BODY           : constant CuBit.UI.Controls.Control_ID := 412;
   CTL_TRY_RUN            : constant CuBit.UI.Controls.Control_ID := 415;
   CTL_TRY_EXAMPLE        : constant CuBit.UI.Controls.Control_ID := 416;
   CTL_TRY_CLEAR          : constant CuBit.UI.Controls.Control_ID := 417;

   type Tab_Kind is (Tab_Tasks, Tab_Library, Tab_Try);
   type Try_Task_Kind is (Try_Spam, Try_Urgency, Try_Summarize, Try_Assistant, Try_Privacy);
   type Focus_Field is (Focus_None, Focus_Lib_Search, Focus_Try_From, Focus_Try_Subject, Focus_Try_Body);

   type Model_Choice is record
      Id        : String (1 .. 36) := [others => ' '];
      Id_N      : Natural := 0;
      Label     : String (1 .. 64) := [others => ' '];
      Lb_N      : Natural := 0;
      Needs_LLM : Boolean := False;
   end record;

   function Make_Choice
     (Id, Label : String;
      Needs_LLM : Boolean := False) return Model_Choice
   is
      C  : Model_Choice;
      N1 : constant Natural := Natural'Min (Id'Length, C.Id'Length);
      N2 : constant Natural := Natural'Min (Label'Length, C.Label'Length);
   begin
      if N1 > 0 then C.Id (1 .. N1) := Id (Id'First .. Id'First + N1 - 1); end if;
      if N2 > 0 then C.Label (1 .. N2) := Label (Label'First .. Label'First + N2 - 1); end if;
      C.Id_N := N1;
      C.Lb_N := N2;
      C.Needs_LLM := Needs_LLM;
      return C;
   end Make_Choice;

   Spam_Choices : constant array (1 .. 6) of Model_Choice :=
     [1 => Make_Choice ("ada.transformer.spam-q8",      "Built-in Fast Filter  (On-device, instant, 4 MB RAM)"),
      2 => Make_Choice ("ada.linear.spam-f32",          "Built-in Classic Filter  (On-device, instant, 1 MB RAM)"),
      3 => Make_Choice ("ada.transformer.spam-q4-shld", "Built-in Shielded Filter  (Zero-trace, 2 MB RAM)"),
      4 => Make_Choice ("gguf.local",                   "SmolLM2 135M  (On-device language model, 320 MB RAM)", True),
      5 => Make_Choice ("gguf.local-shielded",          "SmolLM2 135M Shielded  (Zero-trace language model)", True),
      6 => Make_Choice ("cloud.llm-flagship",           "Cloud Assistant  (Internet, blocked in Shielded zones)")];

   Summ_Choices : constant array (1 .. 3) of Model_Choice :=
     [1 => Make_Choice ("gguf.local",          "SmolLM2 135M  (On-device language model, 320 MB RAM)", True),
      2 => Make_Choice ("gguf.local-shielded", "SmolLM2 135M Shielded  (Zero-trace language model)", True),
      3 => Make_Choice ("cloud.llm-flagship",  "Cloud Assistant  (Internet, blocked in Shielded zones)")];

   Layout   : B.Tree (Capacity => 512, Text_Capacity => 24_576);
   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Client   : MC.Client_Access;

   Active_Tab    : Tab_Kind := Tab_Tasks;
   Selected_Task : Positive := 1;
   Split_Pos     : Natural := 385;
   Lib_Split_Pos : Natural := 625;
   Scroll_Left   : Natural := 0;
   Scroll_Right  : Natural := 0;
   Show_Tech     : Boolean := False;
   Focused       : Focus_Field := Focus_None;

   --  Static labels for Segmented_Control widgets
   Lbl_Table     : aliased constant String := "Table";
   Lbl_Grid      : aliased constant String := "Grid";
   View_Labels   : constant Widgets.Tab_Title_List :=
     [1 => Lbl_Table'Unchecked_Access, 2 => Lbl_Grid'Unchecked_Access];

   Lbl_Try_Spam  : aliased constant String := "Spam Filter";
   Lbl_Try_Urg   : aliased constant String := "Email Priority";
   Lbl_Try_Summ  : aliased constant String := "Text Summaries";
   Lbl_Try_Asst  : aliased constant String := "General Assistant";
   Lbl_Try_Priv  : aliased constant String := "Privacy Check";
   Try_Labels    : constant Widgets.Tab_Title_List :=
     [1 => Lbl_Try_Spam'Unchecked_Access,
      2 => Lbl_Try_Urg'Unchecked_Access,
      3 => Lbl_Try_Summ'Unchecked_Access,
      4 => Lbl_Try_Asst'Unchecked_Access,
      5 => Lbl_Try_Priv'Unchecked_Access];

   --  Library state (scales to large catalogs)
   Lib_Items           : ML.Item_Array;
   Lib_Count           : Natural := 0;
   Lib_Visible         : ML.Index_Array := [others => 1];
   Lib_Visible_Count   : Natural := 0;
   Lib_Search_Edit     : Short_Edit.Edit_State;
   Lib_View            : ML.View_Mode := ML.View_Table;
   Lib_Sort            : ML.Sort_Field := ML.Sort_Name;
   Lib_Sort_Asc        : Boolean := True;
   Lib_Selected_Idx    : Positive := 1;
   Lib_Details_Open    : Boolean := False;
   Lib_Cols            : Tables.Column_Layout :=
     (Count        => 6,
      Width        => [1 => 158, 2 => 140, 3 => 128, 4 => 66, 5 => 76, 6 => 88, others => 80],
      Minimum      => [1 => 105, 2 => 84,  3 => 78,  4 => 54, 5 => 60, 6 => 74, others => 48],
      Flexible     => 2,
      Sortable     => True,
      Sort_Column  => 1,
      Order        => Tables.Ascending,
      Cell_Padding => 5);
   Lib_Table_Scroll    : Natural := 0;
   Lib_Table_Rows_Rect : CuBit.UI.Rect := (0, 0, 0, 0);
   Lib_Table_Page      : Positive := 1;
   Lib_Hover_Row       : Natural := 0;
   Lib_Last_Click_Row  : Natural := 0;
   Lib_Last_Click_Ms   : Unsigned_64 := 0;

   TABLE_HEADER_H : constant Positive := M.Row_Height + 2;
   TABLE_ROW_H    : constant Positive := M.Row_Height;
   TABLE_SB_W     : constant Positive := M.Glyph_Box;

   --  Try It interactive input state
   Try_Task         : Try_Task_Kind := Try_Spam;
   Try_Example_Idx  : Natural := 0;
   Try_From_Edit    : Short_Edit.Edit_State;
   Try_Subject_Edit : Short_Edit.Edit_State;
   Try_Body_Edit    : Long_Edit.Edit_State;
   Last_Prompt_Buf  : String (1 .. 180) := [others => ' '];
   Last_Prompt_Len  : Natural := 0;

   type Service_Snapshot is record
      Status        : MC.Status_Info;
      Bindings      : MC.Binding_List;
      Binding_Count : Natural := 0;
      Catalog       : MC.Catalog_List;
      Catalog_Count : Natural := 0;
      Adapters      : MC.Adapter_List;
      Adapter_Count : Natural := 0;
   end record;

   Snap         : Service_Snapshot;
   Last_Load    : MC.Load_Reply;
   Has_Load_Res : Boolean := False;

   --  Try It result state
   Try_Title  : String (1 .. 80)  := [others => ' '];
   Try_T_Len  : Natural := 0;
   Try_Badge  : String (1 .. 40)  := [others => ' '];
   Try_B_Len  : Natural := 0;
   Try_Tone   : B.Badge_Tone := B.Badge_Neutral;
   Try_Line1  : String (1 .. 180) := [others => ' '];
   Try_L1_Len : Natural := 0;
   Try_Line2  : String (1 .. 180) := [others => ' '];
   Try_L2_Len : Natural := 0;
   Try_Output : String (1 .. 380) := [others => ' '];
   Try_O_Len  : Natural := 0;
   Try_Tech   : String (1 .. 200) := [others => ' '];
   Try_K_Len  : Natural := 0;

   Status_Buf : String (1 .. 140) := [others => ' '];
   Status_Len : Natural := 0;
   Next_Poll  : Unsigned_64 := 0;

   function Trim_Nat (V : Natural) return String is
      S : constant String := Natural'Image (V);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   procedure Copy_To (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Copy_To;

   procedure Set_Status (S : String) is
   begin
      Copy_To (Status_Buf, Status_Len, S);
   end Set_Status;

   function Task_Title (Iface : String) return String is
   begin
      if Iface = "com.cubit-os.model.email-spam-classifier@1" then
         return "Spam Filter";
      elsif Iface = "com.cubit-os.model.email-urgency@1" then
         return "Email Priority";
      elsif Iface = "com.cubit-os.model.text-summarizer@1" then
         return "Text Summaries";
      elsif Iface = "com.cubit-os.model.generate@1" then
         return "General Assistant";
      else
         return Iface;
      end if;
   end Task_Title;

   function Task_Apps (Iface : String) return String is
   begin
      if Iface = "com.cubit-os.model.email-spam-classifier@1" then
         return "Mail";
      elsif Iface = "com.cubit-os.model.email-urgency@1" then
         return "Mail";
      elsif Iface = "com.cubit-os.model.text-summarizer@1" then
         return "Mail, Notes & Browser";
      elsif Iface = "com.cubit-os.model.generate@1" then
         return "Agent & Chat";
      else
         return "System";
      end if;
   end Task_Apps;

   function Task_Description (Iface : String) return String is
   begin
      if Iface = "com.cubit-os.model.email-spam-classifier@1" then
         return "Sorts incoming messages into Spam or Not Spam.";
      elsif Iface = "com.cubit-os.model.email-urgency@1" then
         return "Labels incoming mail as Urgent, Normal, or Low Priority.";
      elsif Iface = "com.cubit-os.model.text-summarizer@1" then
         return "Condenses long messages, notes, and articles into short summaries.";
      elsif Iface = "com.cubit-os.model.generate@1" then
         return "Answers questions and drafts text for assistant workflows.";
      else
         return "System AI capability.";
      end if;
   end Task_Description;

   function Friendly_Model_Name (Raw : String; Ext_Loaded : Boolean; Ext_Name : String) return String is
   begin
      if Raw = "ada.transformer.spam-q8" then
         return "Built-in Fast Filter";
      elsif Raw = "ada.linear.spam-f32" then
         return "Built-in Classic Filter";
      elsif Raw = "ada.transformer.spam-q4-shld" then
         return "Built-in Shielded Filter";
      elsif Raw = "gguf.local" or else Raw = "smollm2-135m-q8_0.gguf" then
         if Ext_Loaded and then Ext_Name = "qwen2.5-1.5b-instruct-q4_k_m.gguf" then
            return "Qwen 2.5 1.5B";
         elsif Ext_Loaded then
            return "SmolLM2 135M";
         else
            return "SmolLM2 135M (not loaded)";
         end if;
      elsif Raw = "gguf.local-shielded" then
         if Ext_Loaded and then Ext_Name = "qwen2.5-1.5b-instruct-q4_k_m.gguf" then
            return "Qwen 2.5 1.5B (Shielded)";
         elsif Ext_Loaded then
            return "SmolLM2 135M (Shielded)";
         else
            return "SmolLM2 135M Shielded (not loaded)";
         end if;
      elsif Raw = "qwen2.5-1.5b-instruct-q4_k_m.gguf" then
         return "Qwen 2.5 1.5B";
      elsif Raw = "cloud.llm-flagship" then
         return "Cloud Assistant";
      else
         return Raw;
      end if;
   end Friendly_Model_Name;

   function Privacy_Badge (L : Models.Policy.Locality) return String is
     (case L is
         when Models.Policy.Local_Shielded => "Shielded",
         when Models.Policy.Local_Standard => "On-Device",
         when Models.Policy.Remote_LAN     => "Local Network",
         when Models.Policy.Remote_Cloud   => "Cloud");

   function Privacy_Tone (L : Models.Policy.Locality) return B.Badge_Tone is
     (case L is
         when Models.Policy.Local_Shielded => B.Badge_Good,
         when Models.Policy.Local_Standard => B.Badge_Good,
         when Models.Policy.Remote_LAN     => B.Badge_Neutral,
         when Models.Policy.Remote_Cloud   => B.Badge_Danger);

   function Privacy_Detail (L : Models.Policy.Locality) return String is
     (case L is
         when Models.Policy.Local_Shielded => "On this device — zero-trace (clears memory after each use)",
         when Models.Policy.Local_Standard => "On this device — private, never leaves your computer",
         when Models.Policy.Remote_LAN     => "Local network server",
         when Models.Policy.Remote_Cloud   => "Cloud — requires internet (blocked in Shielded zones)");

   function Mode_Raw (Md : Models.Adapter.Binding_Mode) return String is
     (if Md = Models.Adapter.Direct_Native then "Direct_Native" else "LLM_Adapted");

   function Is_External_GGUF (Id : String) return Boolean is
     (Id'Length > 5 and then Id (Id'Last - 4 .. Id'Last) = ".gguf");

   --  Try It gray placeholder suggestions per task
   function Placeholder_From return String is
     (case Try_Task is
         when Try_Spam    => "promo@free-prize.top",
         when Try_Urgency => "ops@cubit.org",
         when others      => "");

   function Placeholder_Subject return String is
     (case Try_Task is
         when Try_Spam    => "WINNER! Claim your bitcoin prize now",
         when Try_Urgency => "Production database unreachable",
         when others      => "");

   function Placeholder_Body return String is
     (case Try_Task is
         when Try_Spam =>
            "Act now for wire transfer! Click here to verify your bank password immediately.",
         when Try_Urgency =>
            "Primary database is not responding across all replicas; customer sign-ins are failing.",
         when Try_Summarize =>
            "CuBit is a capability-based operating system designed around Trust Zones so banking, work, and everyday apps stay isolated. Local AI models run directly on your device without sending private text to the cloud.",
         when Try_Assistant =>
            "In two sentences, explain why keeping personal data on your own device improves privacy.",
         when Try_Privacy =>
            "");

   procedure Rebuild_Library_View is
   begin
      ML.Build_Items
        (Catalog       => Snap.Catalog,
         Catalog_Count => Snap.Catalog_Count,
         Ext_Loaded    => Snap.Status.Ext_Loaded,
         Ext_Model     => MC.Img (Snap.Status.Ext_Model),
         Items         => Lib_Items,
         Count         => Lib_Count);
      ML.Filter_And_Sort
        (Items           => Lib_Items,
         Count           => Lib_Count,
         Query           => Short_Edit.Content (Lib_Search_Edit),
         Sort_By         => Lib_Sort,
         Ascending       => Lib_Sort_Asc,
         Visible         => Lib_Visible,
         Visible_Count   => Lib_Visible_Count);
      if Lib_Selected_Idx > Lib_Count and then Lib_Count > 0 then
         Lib_Selected_Idx := 1;
      end if;
   end Rebuild_Library_View;

   procedure Refresh_All is
   begin
      if Client = null or else not Client.Ready or else MW.Is_Busy then
         return;
      end if;
      MC.Fetch_Status (Client.all, Snap.Status);
      MC.Fetch_Catalog (Client.all, Snap.Catalog, Snap.Catalog_Count);
      MC.Fetch_Adapters (Client.all, Snap.Adapters, Snap.Adapter_Count);
      MC.Fetch_Bindings (Client.all, Snap.Bindings, Snap.Binding_Count);
      if Selected_Task > Snap.Binding_Count and then Snap.Binding_Count > 0 then
         Selected_Task := 1;
      end if;
      Rebuild_Library_View;
   end Refresh_All;

   procedure Start_Async
     (Kind     : MW.Job_Kind;
      Target   : H.Endpoint;
      Run_Pre  : Boolean;
      Busy_Msg : String)
   is
      Accepted : Boolean := False;
   begin
      if Client = null or else not Client.Ready or else MW.Is_Busy then
         return;
      end if;
      if Run_Pre then
         MC.Prepare_Pre_Load_GGUF (DEFAULT_GGUF);
      end if;
      Set_Status (Busy_Msg);
      MW.Submit
        ((Kind       => Kind,
          Control_EP => Client.Control_EP,
          Run_Pre    => Run_Pre,
          Target     => Target),
         Accepted);
      if not Accepted then
         Set_Status ("Busy — please wait for the current request.");
      end if;
   end Start_Async;

   procedure Handle_Worker_Result (Res : MW.Job_Result) is
   begin
      if Client = null or else not Client.Ready then
         return;
      end if;

      case Res.Kind is
         when MW.Job_None =>
            null;

         when MW.Job_Bind =>
            declare
               R : MC.Bind_Reply;
            begin
               MC.Finish_Bind (Client.all, Res.Main_Ok, R);
               Refresh_All;
               if R.Ok and then R.Bound then
                  Set_Status
                    (Task_Title (MC.Img (R.Slot)) & " updated to " &
                     Friendly_Model_Name
                       (MC.Img (R.Provider), Snap.Status.Ext_Loaded, MC.Img (Snap.Status.Ext_Model)) &
                     (if R.Persisted then " (saved)." else "."));
               else
                  Set_Status ("Could not update model: " & MC.Img (R.Detail));
               end if;
            end;

         when MW.Job_Load_GGUF =>
            declare
               R : MC.Load_Reply;
            begin
               MC.Finish_Load_GGUF (Client.all, Res.Main_Ok, R);
               Last_Load := R;
               Has_Load_Res := True;
               Refresh_All;
               if R.Ok and then R.Loaded then
                  Set_Status
                    ("Loaded " & Friendly_Model_Name (MC.Img (R.Name), True, MC.Img (R.Name)) &
                     " (" & Trim_Nat (R.Elapsed_Ms) & " ms)");
                  debugPrint ("models-app: loaded gguf " & MC.Img (R.Name) &
                              " sha=" & MC.Img (R.Sha256) & LF);
               else
                  Set_Status ("Not installed locally: " & MC.Img (R.Detail));
               end if;
            end;

         when MW.Job_Try_Legit | MW.Job_Try_Phish =>
            declare
               R : MC.Spam_Reply;
            begin
               MC.Finish_Classify_Email (Client.all, Res.Main_Ok, R);
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len, "Spam Filter");
               if R.Ok then
                  if R.Verdict = Models.Probably_Spam then
                     Copy_To (Try_Badge, Try_B_Len, "Likely Spam (" & Trim_Nat (R.Confidence) & "%)");
                     Try_Tone := B.Badge_Danger;
                  else
                     Copy_To (Try_Badge, Try_B_Len, "Not Spam (" & Trim_Nat (R.Confidence) & "%)");
                     Try_Tone := B.Badge_Good;
                  end if;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Input: " & Last_Prompt_Buf (1 .. Last_Prompt_Len));
                  Copy_To (Try_Line2, Try_L2_Len,
                           "Model: " &
                           Friendly_Model_Name
                             (MC.Img (R.Provider), Snap.Status.Ext_Loaded, MC.Img (Snap.Status.Ext_Model)) &
                           "  ·  " & Trim_Nat (R.Elapsed_Ms) & " ms");
                  Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len,
                           "mode=" & Mode_Raw (R.Mode) &
                           " provider=" & MC.Img (R.Provider) &
                           " adapter=" & MC.Img (R.Adapter) &
                           " zeroized=" & (if R.Zeroized then "yes" else "no"));
                  if Res.Kind = MW.Job_Try_Phish then
                     debugPrint ("models-app: playground phish=" &
                                 (if R.Verdict = Models.Probably_Spam then "Probably_Spam"
                                  else "Probably_Not_Spam") & LF);
                  end if;
                  Set_Status ("Spam check complete.");
               else
                  Copy_To (Try_Badge, Try_B_Len, "Unavailable");
                  Try_Tone := B.Badge_Danger;
                  Copy_To (Try_Line1, Try_L1_Len, "Could not run Spam Filter: " & MC.Img (R.Detail));
                  Try_L2_Len := 0; Try_O_Len := 0; Try_K_Len := 0;
               end if;
            end;

         when MW.Job_Try_Urgency =>
            declare
               R : MC.Urgency_Reply;
               U_Lbl : constant String :=
                 (case R.Urgency_Idx is
                     when 1      => "Urgent",
                     when 2      => "Normal",
                     when others => "Low Priority");
            begin
               MC.Finish_Classify_Urgency (Client.all, Res.Main_Ok, R);
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len, "Email Priority");
               if R.Ok then
                  Copy_To (Try_Badge, Try_B_Len,
                           (case R.Urgency_Idx is
                               when 1      => "Urgent",
                               when 2      => "Normal",
                               when others => "Low Priority") &
                           " (" & Trim_Nat (R.Confidence) & "%)");
                  Try_Tone := (if R.Urgency_Idx = 1 then B.Badge_Danger else B.Badge_Good);
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Input: " & Last_Prompt_Buf (1 .. Last_Prompt_Len));
                  Copy_To (Try_Line2, Try_L2_Len,
                           "Model: " &
                           Friendly_Model_Name
                             (MC.Img (R.Provider), Snap.Status.Ext_Loaded, MC.Img (Snap.Status.Ext_Model)) &
                           "  ·  " & Trim_Nat (R.Elapsed_Ms) & " ms");
                  Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len,
                           "mode=" & Mode_Raw (R.Mode) &
                           " adapter=" & MC.Img (R.Adapter) &
                           " rows_scored=" & Trim_Nat (R.Rows_Scored) &
                           " vocab=" & Trim_Nat (R.Vocab_Size));
                  Set_Status ("Priority check complete.");
               else
                  Copy_To (Try_Badge, Try_B_Len, "Model Needed");
                  Try_Tone := B.Badge_Danger;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Load SmolLM2 135M in the Library tab to run Email Priority.");
                  Try_L2_Len := 0; Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len, MC.Img (R.Detail));
               end if;
               pragma Unreferenced (U_Lbl);
            end;

         when MW.Job_Try_Policy =>
            declare
               Ok : Boolean := False;
               V  : Models.Policy.Admission_Verdict := Models.Policy.Deny_Inactive_Provider;
            begin
               MC.Finish_Probe_Policy (Client.all, Res.Main_Ok, Ok, V);
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len, "Shielded Zone Privacy Check");
               if Ok and then V = Models.Policy.Deny_Shielded_Requires_Local then
                  Copy_To (Try_Badge, Try_B_Len, "Protected");
                  Try_Tone := B.Badge_Good;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Verified: Cloud models are blocked in Shielded zones.");
                  Copy_To (Try_Line2, Try_L2_Len,
                           "Private data in Shielded zones stays strictly on this device.");
                  Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len,
                           "verdict=Deny_Shielded_Requires_Local (shielded=true, target=Remote_Cloud)");
                  debugPrint ("models-app: playground policy=Deny_Shielded_Requires_Local" & LF);
                  Set_Status ("Shielded privacy check passed.");
               else
                  Copy_To (Try_Badge, Try_B_Len, "Check Failed");
                  Try_Tone := B.Badge_Danger;
                  Copy_To (Try_Line1, Try_L1_Len, "Unexpected policy result.");
                  Try_L2_Len := 0; Try_O_Len := 0; Try_K_Len := 0;
               end if;
            end;

         when MW.Job_Try_Summarize =>
            declare
               R : MC.Text_Reply;
            begin
               MC.Finish_Text_Reply (Client.all, Res.Main_Ok, R);
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len, "Text Summaries");
               if R.Ok and then R.Succeeded then
                  Copy_To (Try_Badge, Try_B_Len, Trim_Nat (R.Elapsed_Ms) & " ms");
                  Try_Tone := B.Badge_Good;
                  Copy_To (Try_Line1, Try_L1_Len, "Summary:");
                  Try_L2_Len := 0;
                  Copy_To (Try_Output, Try_O_Len, MC.Img (R.Text));
                  Copy_To (Try_Tech, Try_K_Len,
                           "mode=" & Mode_Raw (R.Mode) &
                           " tokens=" & Trim_Nat (R.Tokens) &
                           " elapsed_ms=" & Trim_Nat (R.Elapsed_Ms));
                  Set_Status ("Summary ready.");
               else
                  Copy_To (Try_Badge, Try_B_Len, "Model Needed");
                  Try_Tone := B.Badge_Danger;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Load SmolLM2 135M in the Library tab to summarize text.");
                  Try_L2_Len := 0; Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len, MC.Img (R.Detail));
               end if;
            end;

         when MW.Job_Try_Generate =>
            declare
               R : MC.Text_Reply;
            begin
               MC.Finish_Text_Reply (Client.all, Res.Main_Ok, R);
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len, "General Assistant");
               if R.Ok and then R.Succeeded then
                  Copy_To (Try_Badge, Try_B_Len, Trim_Nat (R.Elapsed_Ms) & " ms");
                  Try_Tone := B.Badge_Good;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Prompt: " & Last_Prompt_Buf (1 .. Last_Prompt_Len));
                  Copy_To (Try_Line2, Try_L2_Len, "Response:");
                  Copy_To (Try_Output, Try_O_Len, MC.Img (R.Text));
                  Copy_To (Try_Tech, Try_K_Len,
                           "tokens=" & Trim_Nat (R.Tokens) &
                           " elapsed_ms=" & Trim_Nat (R.Elapsed_Ms));
                  Set_Status ("Assistant reply ready.");
               else
                  Copy_To (Try_Badge, Try_B_Len, "Model Needed");
                  Try_Tone := B.Badge_Danger;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Load SmolLM2 135M in the Library tab to use General Assistant.");
                  Try_L2_Len := 0; Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len, MC.Img (R.Detail));
               end if;
            end;
      end case;
   end Handle_Worker_Result;

   procedure Drain_Worker (Changed : out Boolean) is
      Res   : MW.Job_Result;
      Avail : Boolean := False;
   begin
      Changed := False;
      loop
         MW.Take_Result (Res, Avail);
         exit when not Avail;
         Handle_Worker_Result (Res);
         Changed := True;
      end loop;
   end Drain_Worker;

   procedure Trigger_Load (Filename : String) is
      Target : H.Endpoint;
      Ok     : Boolean := False;
   begin
      if Client = null or else not Client.Ready or else MW.Is_Busy then return; end if;
      MC.Prepare_Load_GGUF (Client.all, Filename, Target, Ok);
      if Ok then
         Start_Async
           (MW.Job_Load_GGUF, Target, False,
            "Loading " & Friendly_Model_Name (Filename, True, Filename) & "...");
      end if;
   end Trigger_Load;

   procedure Trigger_Bind (Slot, Provider : String; Needs_LLM : Boolean; Task_Label : String) is
      Target : H.Endpoint;
      Ok     : Boolean := False;
      Need_P : constant Boolean := Needs_LLM and then not Snap.Status.Ext_Loaded;
   begin
      if Client = null or else not Client.Ready or else MW.Is_Busy then return; end if;
      MC.Prepare_Bind (Client.all, Slot, Provider, Target, Ok);
      if Ok then
         Start_Async
           (MW.Job_Bind, Target, Need_P,
            (if Need_P then "Loading SmolLM2 135M and updating " & Task_Label & "..."
             else "Updating " & Task_Label & "..."));
      end if;
   end Trigger_Bind;

   procedure Split_Email
     (Addr       : String;
      Local_Buf  : out String;
      Local_Len  : out Natural;
      Dom_Buf    : out String;
      Dom_Len    : out Natural)
   is
      At_Pos : Natural := 0;
   begin
      for I in Addr'Range loop
         if Addr (I) = '@' then
            At_Pos := I;
            exit;
         end if;
      end loop;
      if At_Pos > Addr'First and then At_Pos < Addr'Last then
         Copy_To (Local_Buf, Local_Len, Addr (Addr'First .. At_Pos - 1));
         Copy_To (Dom_Buf, Dom_Len, Addr (At_Pos + 1 .. Addr'Last));
      elsif Addr'Length > 0 then
         Copy_To (Local_Buf, Local_Len, Addr);
         Copy_To (Dom_Buf, Dom_Len, "example.com");
      else
         Copy_To (Local_Buf, Local_Len, "sender");
         Copy_To (Dom_Buf, Dom_Len, "example.com");
      end if;
   end Split_Email;

   procedure Fill_Try_Example is
      Acc : Boolean := False;
      pragma Warnings (Off, Acc);
   begin
      case Try_Task is
         when Try_Spam =>
            if Try_Example_Idx mod 2 = 0 then
               Short_Edit.Initialize (Try_From_Edit, "promo88421@free-prize.top", Acc);
               Short_Edit.Initialize (Try_Subject_Edit, "WINNER! Claim your bitcoin prize!", Acc);
               Long_Edit.Initialize
                 (Try_Body_Edit,
                  "Act now for wire transfer! Verify your password at free-prize.top right away.", Acc);
            else
               Short_Edit.Initialize (Try_From_Edit, "alice@cubit-os.org", Acc);
               Short_Edit.Initialize (Try_Subject_Edit, "Re: Project schedule for next week", Acc);
               Long_Edit.Initialize
                 (Try_Body_Edit,
                  "Hi team, let's meet Tuesday at 10am to go over the milestone plan.", Acc);
            end if;
            Try_Example_Idx := Try_Example_Idx + 1;
         when Try_Urgency =>
            Short_Edit.Initialize (Try_From_Edit, "ops@cubit.org", Acc);
            Short_Edit.Initialize (Try_Subject_Edit, "Production database unreachable", Acc);
            Long_Edit.Initialize
              (Try_Body_Edit,
               "Primary database is not responding across all replicas; customer sign-ins are failing.", Acc);
         when Try_Summarize =>
            Long_Edit.Initialize (Try_Body_Edit, Placeholder_Body, Acc);
         when Try_Assistant =>
            Long_Edit.Initialize (Try_Body_Edit, Placeholder_Body, Acc);
         when Try_Privacy =>
            null;
      end case;
   end Fill_Try_Example;

   procedure Clear_Try_Fields is
      Acc : Boolean := False;
      pragma Warnings (Off, Acc);
   begin
      Short_Edit.Initialize (Try_From_Edit, "", Acc);
      Short_Edit.Initialize (Try_Subject_Edit, "", Acc);
      Long_Edit.Initialize (Try_Body_Edit, "", Acc);
   end Clear_Try_Fields;

   procedure Run_Try_Current (Force_Phish_Marker : Boolean := False) is
      Target : H.Endpoint;
      Ok     : Boolean := False;
      Need_P : constant Boolean := not Snap.Status.Ext_Loaded;
      From_S : constant String :=
        (if Short_Edit.Length (Try_From_Edit) > 0 then Short_Edit.Content (Try_From_Edit)
         else Placeholder_From);
      Subj_S : constant String :=
        (if Short_Edit.Length (Try_Subject_Edit) > 0 then Short_Edit.Content (Try_Subject_Edit)
         else Placeholder_Subject);
      Body_S : constant String :=
        (if Long_Edit.Length (Try_Body_Edit) > 0 then Long_Edit.Content (Try_Body_Edit)
         else Placeholder_Body);
      Loc_B  : String (1 .. 64);
      Loc_N  : Natural := 0;
      Dom_B  : String (1 .. 64);
      Dom_N  : Natural := 0;
   begin
      if Client = null or else not Client.Ready or else MW.Is_Busy then return; end if;

      case Try_Task is
         when Try_Spam =>
            Split_Email (From_S, Loc_B, Loc_N, Dom_B, Dom_N);
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len,
                     """" & Subj_S & """ from " & From_S);
            MC.Prepare_Classify_Email
              (Client.all, Subj_S, Loc_B (1 .. Loc_N), Dom_B (1 .. Dom_N), Body_S, Target, Ok);
            if Ok then
               Start_Async
                 ((if Force_Phish_Marker then MW.Job_Try_Phish else MW.Job_Try_Legit),
                  Target, False, "Running Spam Filter...");
            end if;

         when Try_Urgency =>
            Split_Email (From_S, Loc_B, Loc_N, Dom_B, Dom_N);
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len,
                     """" & Subj_S & """ from " & From_S);
            MC.Prepare_Classify_Urgency
              (Client.all, Subj_S, Loc_B (1 .. Loc_N), Dom_B (1 .. Dom_N), Body_S, Target, Ok);
            if Ok then
               Start_Async
                 (MW.Job_Try_Urgency, Target, Need_P,
                  (if Need_P then "Loading SmolLM2 135M and checking priority..."
                   else "Checking email priority..."));
            end if;

         when Try_Summarize =>
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len, Body_S);
            MC.Prepare_Summarize (Client.all, Body_S, Target, Ok);
            if Ok then
               Start_Async
                 (MW.Job_Try_Summarize, Target, Need_P,
                  (if Need_P then "Loading SmolLM2 135M and summarizing..."
                   else "Summarizing text..."));
            end if;

         when Try_Assistant =>
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len, Body_S);
            MC.Prepare_Generate (Client.all, Models.Policy.Local_Standard, Body_S, Target, Ok);
            if Ok then
               Start_Async
                 (MW.Job_Try_Generate, Target, Need_P,
                  (if Need_P then "Loading SmolLM2 135M and generating reply..."
                   else "Generating reply..."));
            end if;

         when Try_Privacy =>
            MC.Prepare_Probe_Policy
              (Client.all, True, False, False, Models.Policy.Remote_Cloud, False, Target, Ok);
            if Ok then
               Start_Async (MW.Job_Try_Policy, Target, False, "Verifying Shielded zone privacy...");
            end if;
      end case;
   end Run_Try_Current;

   --  Multi-line editable box with word-wrapping, gray placeholder suggestion,
   --  cobalt focus outline, and live caret placement.
   procedure Draw_Multiline_Input
     (C           : CuBit.UI.Canvas;
      R           : CuBit.UI.Rect;
      Colors      : CuBit.UI.Theme;
      Edit        : Long_Edit.Edit_State;
      Placeholder : String;
      Is_Focused  : Boolean;
      Ctl_Id      : CuBit.UI.Controls.Control_ID)
   is
      Text      : constant String := Long_Edit.Content (Edit);
      Show_Ph   : constant Boolean := Text'Length = 0;
      Show      : constant String := (if Show_Ph then Placeholder else Text);
      Fg        : constant CuBit.UI.Color := (if Show_Ph then Colors.muted else Colors.text);
      Cur_Pos   : constant Positive := Long_Edit.Cursor (Edit);
      Pad_X     : constant Natural := 8;
      Pad_Y     : constant Natural := 6;
      Line_H    : constant Natural := 18;
      Inner_W   : constant Natural := (if R.w > 2 * Pad_X then R.w - 2 * Pad_X else 40);
      Max_Y     : constant Natural := (if R.y + R.h > 4 then R.y + R.h - 4 else 0);
      Y         : Natural := R.y + Pad_Y;
      Pos       : Natural := Show'First;
      Caret_X   : Natural := R.x + Pad_X;
      Caret_Y   : Natural := R.y + Pad_Y;
      Caret_Set : Boolean := False;
   begin
      if R.w < 16 or else R.h < 16 then
         return;
      end if;
      CuBit.UI.Draw_Sunken_Box (C, R, Colors.field, Colors);
      if Is_Focused then
         CuBit.UI.Stroke_Rect (C, R, Colors.accent, Colors.accent);
      end if;
      CuBit.UI.Controls.Add_Surface (Controls, Ctl_Id, R);

      if Show'Length = 0 then
         Caret_Set := True;
      else
         while Pos <= Show'Last and then Y + 14 <= Max_Y loop
            if Show (Pos) = LF then
               if not Show_Ph and then not Caret_Set and then Cur_Pos = Pos then
                  Caret_X := R.x + Pad_X;
                  Caret_Y := Y;
                  Caret_Set := True;
               end if;
               Y := Y + Line_H;
               Pos := Pos + 1;
            else
               declare
                  EOL : Natural := Pos;
               begin
                  while EOL <= Show'Last and then Show (EOL) /= LF loop
                     EOL := EOL + 1;
                  end loop;
                  declare
                     Seg_S : Natural := Pos;
                     Seg_E : constant Natural := EOL - 1;
                  begin
                     while Seg_S <= Seg_E and then Y + 14 <= Max_Y loop
                        declare
                           Best  : Natural := Seg_S;
                           Sp    : Natural := 0;
                           K     : Natural := Seg_S;
                        begin
                           while K <= Seg_E loop
                              exit when CuBit.UI.UI_Text_Width (Show (Seg_S .. K)) > Inner_W
                                and then K > Seg_S;
                              Best := K;
                              if Show (K) = ' ' then
                                 Sp := K;
                              end if;
                              K := K + 1;
                           end loop;
                           if Best < Seg_E and then Sp > Seg_S then
                              Best := Sp - 1;
                           end if;
                           CuBit.UI.Draw_UI_Text_Transparent
                             (C, R.x + Pad_X, Y, Show (Seg_S .. Best), Fg);
                           if not Show_Ph and then not Caret_Set then
                              if Cur_Pos >= Seg_S and then Cur_Pos <= Best + 1 then
                                 Caret_Y := Y;
                                 if Cur_Pos = Seg_S then
                                    Caret_X := R.x + Pad_X;
                                 else
                                    Caret_X := R.x + Pad_X +
                                      CuBit.UI.UI_Text_Width (Show (Seg_S .. Cur_Pos - 1));
                                 end if;
                                 Caret_Set := True;
                              end if;
                           end if;
                           Y := Y + Line_H;
                           Seg_S := Best + 1;
                           if Seg_S <= Seg_E and then Show (Seg_S) = ' ' then
                              Seg_S := Seg_S + 1;
                           end if;
                        end;
                     end loop;
                  end;
                  Pos := EOL;
                  if Pos <= Show'Last and then Show (Pos) = LF then
                     Pos := Pos + 1;
                  end if;
               end;
            end if;
         end loop;
      end if;

      if Is_Focused then
         if Show_Ph then
            Caret_X := R.x + Pad_X;
            Caret_Y := R.y + Pad_Y;
         elsif not Caret_Set then
            Caret_X := R.x + Pad_X;
            Caret_Y := Natural'Min (Y, (if Max_Y > 14 then Max_Y - 14 else 0));
         end if;
         if Caret_X + 2 < R.x + R.w and then Caret_Y + 14 <= R.y + R.h then
            CuBit.UI.Fill_Rect (C, (Caret_X, Caret_Y, 2, 15), Colors.accent);
         end if;
      end if;
   end Draw_Multiline_Input;

   function Sort_Label (F : ML.Sort_Field; Base : String) return String is
   begin
      if Lib_Sort = F then
         return Base & (if Lib_Sort_Asc then " ^" else " v");
      end if;
      return Base;
   end Sort_Label;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Full   : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      C      : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Repair_Clip (CuBit.UI.App.Canvas (Win_Arg), Damage);
      Status_Text : constant String :=
        (if Status_Len > 0 then Status_Buf (1 .. Status_Len) else "Ready");
      Busy  : constant Boolean := MW.Is_Busy;
      Ext_L : constant Boolean := Snap.Status.Ext_Loaded;
      Ext_N : constant String := MC.Img (Snap.Status.Ext_Model);
      Drawn_Lib_View : constant ML.View_Mode := Lib_View;
      Drawn_Try_Task : constant Try_Task_Kind := Try_Task;
      Ignored_Sync : Boolean;

      procedure Emit_Library_Grid is
      begin
         if Lib_Visible_Count = 0 then
            B.Begin_Card (Layout);
               B.Add_Label (Layout, "No models match your current filter.", B.Muted_Text, Fill => True);
            B.End_Box (Layout);
            return;
         end if;

         B.Begin_Grid
           (Layout, Columns => 2, Spacing => M.Space_S, Row_Spacing => M.Space_S,
            Width_Growth => B.Fill);
            for V in 1 .. Lib_Visible_Count loop
               declare
                  Idx : constant Positive := Lib_Visible (V);
                  E   : ML.Library_Item renames Lib_Items (Idx);
                  Sel : constant Boolean := (Idx = Lib_Selected_Idx);
               begin
                  B.Begin_Card
                    (Layout,
                     Id       => CTL_LIB_ROW_FIRST + CuBit.UI.Controls.Control_ID (Idx - 1),
                     Selected => Sel,
                     Padding  => M.Space_M,
                     Spacing  => M.Space_XS);
                     B.Begin_Row (Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                        B.Add_Label (Layout, ML.Name_Img (E), B.Heading_Text, Fill => True);
                        B.Add_Badge (Layout, Privacy_Badge (E.Locality), Privacy_Tone (E.Locality));
                     B.End_Box (Layout);
                     B.Add_Label
                       (Layout,
                        ML.Publisher_Img (E) & "  ·  " & ML.Size_Text (E) &
                        (if E.Ram_MiB > 0 then "  ·  " & Trim_Nat (E.Ram_MiB) & " MB RAM" else ""),
                        B.Muted_Text, Fill => True);
                     B.Add_Wrapping_Label (Layout, ML.Summary_Img (E), B.Body_Text);
                     B.Begin_Row (Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                        B.Add_Badge (Layout, ML.Primary_Img (E), B.Badge_Neutral);
                        if E.Loaded then
                           B.Add_Badge (Layout, "In Memory", B.Badge_Good);
                        elsif E.Downloaded then
                           B.Add_Badge (Layout, "Downloaded", B.Badge_Good);
                        end if;
                        B.Add_Label (Layout, "", B.Muted_Text, Fill => True);
                        B.Add_Button
                          (Layout, "View Details",
                           CTL_LIB_DETAILS_FIRST + CuBit.UI.Controls.Control_ID (Idx - 1));
                        if E.Loadable then
                           B.Add_Button
                             (Layout, (if E.Loaded then "Reload" else "Load"),
                              CTL_LIB_LOAD_FIRST + CuBit.UI.Controls.Control_ID (Idx - 1),
                              Tone    => (if E.Downloaded then B.Button_Accent else B.Button_Normal),
                              Enabled => not Busy);
                        end if;
                     B.End_Box (Layout);
                  B.End_Box (Layout);
               end;
            end loop;
         B.End_Box (Layout);
      end Emit_Library_Grid;

      procedure Draw_Library_Table (Frame : CuBit.UI.Rect) is
         Inner : constant CuBit.UI.Rect :=
           (x => Frame.x + 1,
            y => Frame.y + 1,
            w => (if Frame.w > 2 then Frame.w - 2 else 0),
            h => (if Frame.h > 2 then Frame.h - 2 else 0));
         Hdr_R : constant CuBit.UI.Rect :=
           (x => Inner.x, y => Inner.y,
            w => Inner.w, h => Natural'Min (TABLE_HEADER_H, Inner.h));
         Rows_H : constant Natural :=
           (if Inner.h > Hdr_R.h then Inner.h - Hdr_R.h else 0);
         Page : constant Positive := Positive'Max (1, Rows_H / TABLE_ROW_H);
         Need_SB : constant Boolean := Lib_Visible_Count > Page;
         SB_Room : constant Natural := (if Need_SB then TABLE_SB_W else 0);
         Rows_W : constant Natural :=
           (if Inner.w > SB_Room then Inner.w - SB_Room else 0);
         Rows_R : constant CuBit.UI.Rect :=
           (x => Inner.x, y => Inner.y + Hdr_R.h, w => Rows_W, h => Rows_H);
         SB_R : constant CuBit.UI.Rect :=
           (x => Inner.x + Rows_W, y => Rows_R.y, w => SB_Room, h => Rows_H);
         Right_Flags : constant Tables.Column_Flags :=
           [4 => True, others => False];

         function Col_Title (Col : Tables.Column_Index) return String is
           (case Col is
               when 1 => "Name",
               when 2 => "Interface",
               when 3 => "Publisher",
               when 4 => "Size",
               when 5 => "Privacy",
               when 6 => "Downloaded",
               when others => "");

         procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
      begin
         if Frame.w < 4 or else Frame.h < 4 then
            return;
         end if;

         Lib_Table_Page := Page;
         Lib_Table_Rows_Rect := Rows_R;
         if Lib_Visible_Count <= Page then
            Lib_Table_Scroll := 0;
         elsif Lib_Table_Scroll > Lib_Visible_Count - Page then
            Lib_Table_Scroll := Lib_Visible_Count - Page;
         end if;

         --  Keep column sort indicator synchronized with Models_Library sort state.
         Lib_Cols.Sort_Column :=
           (case Lib_Sort is
               when ML.Sort_Name       => 1,
               when ML.Sort_Interface  => 2,
               when ML.Sort_Publisher  => 3,
               when ML.Sort_Size       => 4,
               when ML.Sort_Privacy    => 5,
               when ML.Sort_Downloaded => 6);
         Lib_Cols.Order := (if Lib_Sort_Asc then Tables.Ascending else Tables.Descending);

         --  Sunken 3D spreadsheet well.
         CuBit.UI.Fill_Rect (C, Frame, Colors.field);
         CuBit.UI.Stroke_Rect (C, Frame, Colors.shadow, Colors.highlight);
         CuBit.UI.Controls.Add_Surface (Controls, CTL_LIB_TABLE_SURF, Rows_R);

         Draw_Hdr
           (C, UI, Controls, CTL_LIB_COL_BASE, Hdr_R, Full, Colors,
            Lib_Cols, Scrollbar_Room => SB_Room, Right_Aligned => Right_Flags);

         if Lib_Visible_Count = 0 then
            Widgets.Label
              (C,
               (x => Rows_R.x + 12, y => Rows_R.y + 12,
                w => (if Rows_R.w > 24 then Rows_R.w - 24 else 0),
                h => CuBit.UI.UI_Text_Height + 4),
               Colors, "No models match your current filter.", muted => True);
         else
            declare
               First_R : constant Positive := Lib_Table_Scroll + 1;
               Last_R  : constant Natural :=
                 Natural'Min (Lib_Visible_Count, Lib_Table_Scroll + Page);
            begin
               for Row in First_R .. Last_R loop
                  declare
                     Vis_Off : constant Natural := Row - First_R;
                     Idx     : constant Positive := Lib_Visible (Row);
                     E       : ML.Library_Item renames Lib_Items (Idx);
                     Row_Box : constant CuBit.UI.Rect :=
                       (x => Rows_R.x,
                        y => Rows_R.y + Vis_Off * TABLE_ROW_H,
                        w => Rows_R.w,
                        h => TABLE_ROW_H);
                     Is_Sel  : constant Boolean := (Idx = Lib_Selected_Idx);
                     Is_Hot  : constant Boolean := (Row = Lib_Hover_Row);

                     function Cell (Col : Tables.Column_Index) return String is
                       (case Col is
                           when 1 => ML.Name_Img (E),
                           when 2 => ML.Tasks_Img (E),
                           when 3 => ML.Publisher_Img (E),
                           when 4 => ML.Size_Text (E),
                           when 5 => Privacy_Badge (E.Locality),
                           when 6 => (if E.Downloaded then "Yes" else "No"),
                           when others => "");

                     function Ink (Col : Tables.Column_Index; Default : CuBit.UI.Color)
                       return CuBit.UI.Color
                     is
                     begin
                        if Is_Sel then
                           return Default;
                        elsif Col = 5 then
                           return (if E.Locality = Models.Policy.Remote_Cloud then Colors.danger
                                   else Colors.good);
                        elsif Col = 6 then
                           return (if E.Downloaded then Colors.good else Colors.muted);
                        elsif Col in 3 | 4 then
                           return Colors.muted;
                        else
                           return Default;
                        end if;
                     end Ink;

                     procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
                  begin
                     Draw_Row
                       (C, Row_Box, Colors, Lib_Cols,
                        selected => Is_Sel, hot => Is_Hot,
                        Right_Aligned => Right_Flags);
                  end;
               end loop;
            end;
         end if;

         if Need_SB then
            declare
               Max_Sc : constant Natural := Lib_Visible_Count - Page;
               SB_Res : CuBit.UI.Widget_Result;
               pragma Warnings (Off, SB_Res);
            begin
               Widgets.Vertical_Scrollbar
                 (C, UI, Controls, CTL_LIB_TABLE_SCROLL, SB_R, Full, Colors,
                  minValue => 0, maxValue => Max_Sc,
                  value => Lib_Table_Scroll, result => SB_Res,
                  pageSize => Page, wheelArea => Rows_R);
            end;
         end if;
      end Draw_Library_Table;

      procedure Emit_Model_Details_Pane is
         E : ML.Library_Item renames Lib_Items (Lib_Selected_Idx);
         Data_Stays : constant String :=
           (case E.Locality is
               when Models.Policy.Local_Shielded => "On-device, zero-trace (memory wiped after use)",
               when Models.Policy.Local_Standard => "On this device only (never leaves computer)",
               when Models.Policy.Remote_LAN     => "Local network server",
               when Models.Policy.Remote_Cloud   => "External cloud provider");
         Net_Access : constant String :=
           (case E.Locality is
               when Models.Policy.Local_Shielded | Models.Policy.Local_Standard =>
                  "None (100% offline)",
               when Models.Policy.Remote_LAN =>
                  "Local network only",
               when Models.Policy.Remote_Cloud =>
                  "Internet required (blocked in Shielded zones)");
         Out_Safety : constant String :=
           (if E.Mode = Models.Adapter.Direct_Native then
               "Closed enum (prompt-injection resistant)"
            else
               "Typed adapter + open text generation");
         Integrity : constant String :=
           (if E.Locality = Models.Policy.Remote_Cloud then
               "TLS 1.3 transport, Secrets API key"
            elsif E.Loadable then
               "SHA-256 pinned, read-only weights"
            else
               "Signed with CuBit OS image");
      begin
         B.Begin_Scroll (Layout, CTL_SCROLL_RIGHT, Scroll_Right, Sunken => False);
            B.Begin_Section (Layout, ML.Name_Img (E));
               B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                  B.Add_Badge (Layout, Privacy_Badge (E.Locality), Privacy_Tone (E.Locality));
                  if E.Downloaded then
                     B.Add_Badge (Layout, "Downloaded", B.Badge_Good);
                  else
                     B.Add_Badge (Layout, "Not Downloaded", B.Badge_Neutral);
                  end if;
                  if E.Loaded and then E.Loadable then
                     B.Add_Badge (Layout, "In Memory", B.Badge_Good);
                  end if;
                  B.Add_Label (Layout, "", B.Muted_Text, Fill => True);
                  if E.Loadable and then E.Downloaded then
                     B.Add_Button
                       (Layout, (if E.Loaded then "Reload" else "Load"),
                        CTL_LIB_DETAIL_LOAD, Tone => B.Button_Accent, Enabled => not Busy);
                  end if;
               B.End_Box (Layout);
               B.Add_Wrapping_Label (Layout, ML.Summary_Img (E), B.Body_Text);
            B.End_Box (Layout);

            B.Begin_Section (Layout, "Model Nutrition Facts");
               B.Add_Key_Value (Layout, "Data Stays", Data_Stays, Key_Width => 112);
               B.Add_Key_Value (Layout, "Network", Net_Access, Key_Width => 112);
               B.Add_Key_Value (Layout, "Disk Space", ML.Size_Text (E), Key_Width => 112);
               B.Add_Key_Value
                 (Layout, "Memory",
                  (if E.Ram_MiB > 0 then Trim_Nat (E.Ram_MiB) & " MB RAM" else "Remote"),
                  Key_Width => 112);
               B.Add_Key_Value (Layout, "Output Guard", Out_Safety, Key_Width => 112);
               B.Add_Key_Value (Layout, "Integrity", Integrity, Key_Width => 112);
            B.End_Box (Layout);

            B.Begin_Section (Layout, "Provenance & License");
               B.Add_Key_Value (Layout, "Publisher", ML.Publisher_Img (E), Key_Width => 112);
               B.Add_Key_Value (Layout, "Released", ML.Date_Img (E), Key_Width => 112);
               B.Add_Key_Value (Layout, "License", ML.License_Img (E), Key_Width => 112);
               B.Add_Key_Value (Layout, "Interfaces", ML.Tasks_Img (E), Key_Width => 112);
               B.Add_Key_Value
                 (Layout, "Downloaded", (if E.Downloaded then "Yes" else "No"), Key_Width => 112);
            B.End_Box (Layout);

            B.Begin_Section (Layout, "Technical Specifications");
               B.Add_Key_Value (Layout, "Model ID", ML.Raw_Id_Img (E), Key_Width => 112);
               B.Add_Key_Value (Layout, "Quantization", ML.Quant_Img (E), Key_Width => 112);
               B.Add_Key_Value (Layout, "Runtime Mode", Mode_Raw (E.Mode), Key_Width => 112);
               if ML.Pin_Img (E)'Length > 0 then
                  B.Add_Key_Value (Layout, "Integrity Pin", ML.Pin_Img (E), Key_Width => 112);
               end if;
               if E.Loaded and then Has_Load_Res and then Last_Load.Loaded
                 and then MC.Img (Last_Load.Name) = ML.Raw_Id_Img (E)
               then
                  B.Add_Key_Value
                    (Layout, "Architecture",
                     MC.Img (Last_Load.Arch) & " (" &
                     Trim_Nat (Last_Load.Layers) & "L, dim=" &
                     Trim_Nat (Last_Load.Dim) & ", vocab=" &
                     Trim_Nat (Last_Load.Vocab) & ")", Key_Width => 112);
                  B.Add_Key_Value
                    (Layout, "SHA-256",
                     MC.Img (Last_Load.Sha256) &
                     (if Last_Load.Pin_Verified then " (verified)" else ""), Key_Width => 112);
                  B.Add_Key_Value
                    (Layout, "Load Time",
                     Trim_Nat (Last_Load.Elapsed_Ms) & " ms (" &
                     Trim_Nat (Last_Load.Threads) & " threads)", Key_Width => 112);
               end if;
               B.Add_Key_Value
                 (Layout, "Worker Pool",
                  "hits=" & Trim_Nat (Snap.Status.Pool_Hits) &
                  " misses=" & Trim_Nat (Snap.Status.Pool_Misses) &
                  " zeroizes=" & Trim_Nat (Snap.Status.Zeroizes), Key_Width => 112);
            B.End_Box (Layout);
         B.End_Box (Layout);
      end Emit_Model_Details_Pane;
   begin
      CuBit.UI.State.Begin_Frame (UI);
      Ignored_Sync := BR.Pull_Value (Controls, CTL_SPLIT, Split_Pos);
      Ignored_Sync := BR.Pull_Value (Controls, CTL_LIB_SPLIT, Lib_Split_Pos);
      Ignored_Sync := BR.Pull_Value (Controls, CTL_SCROLL_LEFT, Scroll_Left);
      Ignored_Sync := BR.Pull_Value (Controls, CTL_SCROLL_RIGHT, Scroll_Right);
      pragma Unreferenced (Ignored_Sync);
      CuBit.UI.Controls.Clear (Controls);
      CuBit.UI.Fill_Rect (C, Full, Colors.face);
      B.Clear (Layout);

      B.Begin_App_Shell (Layout);
         --  1. Clean Native Machined Alloy Horizontal Tab Strip (Tasks | Library | Try It)
         B.Add_Block
           (Layout,
            Id     => LAYOUT_TABS,
            Width  => B.Expand_Hint (Minimum => 320, Preferred => 720),
            Height => B.Fixed_Hint (M.Control_Height + 8));

         --  2. Animated busy indicator strip when loading or generating
         if Busy then
            B.Add_Block
              (Layout,
               Id     => LAYOUT_BUSY,
               Width  => B.Expand_Hint (Minimum => 320, Preferred => 720),
               Height => B.Fixed_Hint (BB.HEIGHT));
         end if;

         --  3. Active Tab Page
         case Active_Tab is
            when Tab_Tasks =>
               B.Begin_Split (Layout, CTL_SPLIT, Split_Pos, Vertical => True,
                              Min_First => 290, Min_Second => 340);
                  B.Begin_Scroll (Layout, CTL_SCROLL_LEFT, Scroll_Left, Sunken => True);
                     B.Add_Label (Layout, "AI Tasks", B.Heading_Text);
                     for I in 1 .. Snap.Binding_Count loop
                        declare
                           Item    : MC.Binding_Item renames Snap.Bindings (I);
                           Iface_S : constant String := MC.Img (Item.Iface);
                           Prov_S  : constant String := MC.Img (Item.Provider);
                        begin
                           B.Begin_Card
                             (Layout,
                              Id       => CTL_TASK_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                              Selected => (I = Selected_Task));
                              B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                                 B.Add_Label (Layout, Task_Title (Iface_S), B.Heading_Text, Fill => True);
                                 B.Add_Badge (Layout, Privacy_Badge (Item.Locality), Privacy_Tone (Item.Locality));
                              B.End_Box (Layout);
                              B.Add_Label
                                (Layout,
                                 Friendly_Model_Name (Prov_S, Ext_L, Ext_N) & "  ·  " & Task_Apps (Iface_S),
                                 B.Muted_Text, Fill => True);
                           B.End_Box (Layout);
                        end;
                     end loop;
                  B.End_Box (Layout);

                  B.Begin_Scroll (Layout, CTL_SCROLL_RIGHT, Scroll_Right, Sunken => False);
                     if Selected_Task <= Snap.Binding_Count then
                        declare
                           Sel     : MC.Binding_Item renames Snap.Bindings (Selected_Task);
                           Iface_S : constant String := MC.Img (Sel.Iface);
                           Prov_S  : constant String := MC.Img (Sel.Provider);
                        begin
                           B.Begin_Section (Layout, Task_Title (Iface_S));
                              B.Add_Wrapping_Label (Layout, Task_Description (Iface_S), B.Body_Text);
                              B.Add_Key_Value (Layout, "Used By", Task_Apps (Iface_S), Key_Width => 96);
                              B.Add_Key_Value
                                (Layout, "Active Model",
                                 Friendly_Model_Name (Prov_S, Ext_L, Ext_N), Key_Width => 96);
                              B.Add_Key_Value
                                (Layout, "Privacy", Privacy_Detail (Sel.Locality), Key_Width => 96);
                           B.End_Box (Layout);

                           B.Begin_Section (Layout, "Choose Model");
                              if Selected_Task = 1 then
                                 for J in Spam_Choices'Range loop
                                    declare
                                       Ch   : Model_Choice renames Spam_Choices (J);
                                       Id_S : constant String := Ch.Id (1 .. Ch.Id_N);
                                       Is_Sel : constant Boolean :=
                                         (Prov_S = Id_S)
                                         or else (Id_S = "gguf.local" and then Is_External_GGUF (Prov_S));
                                    begin
                                       B.Add_Radio
                                         (Layout, Ch.Label (1 .. Ch.Lb_N),
                                          Selected => Is_Sel,
                                          Id       => CTL_MODEL_FIRST + CuBit.UI.Controls.Control_ID (J - 1),
                                          Enabled  => not Busy);
                                    end;
                                 end loop;
                              elsif Selected_Task = 3 then
                                 for J in Summ_Choices'Range loop
                                    declare
                                       Ch   : Model_Choice renames Summ_Choices (J);
                                       Id_S : constant String := Ch.Id (1 .. Ch.Id_N);
                                       Is_Sel : constant Boolean :=
                                         (Prov_S = Id_S)
                                         or else (Id_S = "gguf.local" and then Is_External_GGUF (Prov_S));
                                    begin
                                       B.Add_Radio
                                         (Layout, Ch.Label (1 .. Ch.Lb_N),
                                          Selected => Is_Sel,
                                          Id       => CTL_MODEL_FIRST + CuBit.UI.Controls.Control_ID (J - 1),
                                          Enabled  => not Busy);
                                    end;
                                 end loop;
                              else
                                 if Ext_L then
                                    B.Add_Wrapping_Label
                                      (Layout,
                                       "Powered on this device by " &
                                       Friendly_Model_Name (Ext_N, True, Ext_N) &
                                       ". Switch or load another language model from the Library tab.",
                                       B.Body_Text);
                                 else
                                    B.Add_Wrapping_Label
                                      (Layout,
                                       "This task uses a local language model. Load SmolLM2 135M to enable it on this device.",
                                       B.Muted_Text);
                                    B.Add_Button
                                      (Layout, "Load SmolLM2 135M", CTL_QUICK_LOAD,
                                       Tone => B.Button_Accent, Enabled => not Busy);
                                 end if;
                              end if;
                           B.End_Box (Layout);

                           B.Begin_Section (Layout, "Trust Zone Privacy");
                              B.Add_Wrapping_Label
                                (Layout,
                                 "Shielded zones always keep your data on this device and clear memory after each request. Cloud models are never allowed in Shielded zones.",
                                 B.Muted_Text);
                           B.End_Box (Layout);

                           B.Add_Checkbox
                             (Layout, "Show technical details", Checked => Show_Tech, Id => CTL_TECH_TOGGLE);

                           if Show_Tech then
                              B.Begin_Section (Layout, "Technical Details");
                                 B.Add_Key_Value (Layout, "Interface", Iface_S, Key_Width => 96);
                                 B.Add_Key_Value (Layout, "Provider ID", Prov_S, Key_Width => 96);
                                 B.Add_Key_Value (Layout, "Mode", Mode_Raw (Sel.Mode), Key_Width => 96);
                                 B.Add_Key_Value
                                   (Layout, "Config",
                                    (if Sel.Persisted then "Saved (models.slot.*)" else "Default"),
                                    Key_Width => 96);
                                 for A in 1 .. Snap.Adapter_Count loop
                                    declare
                                       Ad : MC.Adapter_Item renames Snap.Adapters (A);
                                    begin
                                       if MC.Img (Ad.Iface) = Iface_S then
                                          B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                                             B.Add_Label (Layout, "adapter: " & MC.Img (Ad.Model_Hint),
                                                          B.Code_Text, Fill => True);
                                             B.Add_Badge
                                               (Layout,
                                                (if Ad.Constrained_Enum
                                                 then "Enum(" & Trim_Nat (Ad.Variants) & ")"
                                                 else "Text"),
                                                (if Ad.Constrained_Enum then B.Badge_Good else B.Badge_Neutral));
                                             B.Add_Badge
                                               (Layout,
                                                (if Ad.Closed_Narrow then "Closed" else "Open"),
                                                (if Ad.Closed_Narrow then B.Badge_Good else B.Badge_Neutral));
                                          B.End_Box (Layout);
                                       end if;
                                    end;
                                 end loop;
                              B.End_Box (Layout);
                           end if;
                        end;
                     end if;
                  B.End_Box (Layout);
               B.End_Box (Layout);

            when Tab_Library =>
               --  Compact single-row Library toolbar: Search + Table/Grid + View Details toggle + Load
               declare
                  Has_Sel  : constant Boolean := Lib_Visible_Count > 0 and then Lib_Selected_Idx <= Lib_Count;
                  Can_Load : constant Boolean :=
                    Has_Sel and then Lib_Items (Lib_Selected_Idx).Loadable
                    and then Lib_Items (Lib_Selected_Idx).Downloaded;
                  Sel_Load : constant Boolean := Has_Sel and then Lib_Items (Lib_Selected_Idx).Loaded;
                  Det_W    : constant Natural := Widgets.Toggle_Button_Width ("View Details");
               begin
                  B.Begin_Toolbar (Layout, Spacing => M.Space_S);
                     B.Add_Block
                       (Layout,
                        Id     => CTL_LIB_SEARCH,
                        Width  => B.Expand_Hint (Minimum => 180, Preferred => 380),
                        Height => B.Fixed_Hint (M.Control_Height));
                     B.Add_Separator (Layout);
                     B.Add_Block
                       (Layout,
                        Id     => CTL_LIB_VIEW_SEG,
                        Width  => B.Fixed_Hint (124),
                        Height => B.Fixed_Hint (M.Control_Height));
                     B.Add_Separator (Layout);
                     B.Add_Block
                       (Layout,
                        Id     => CTL_LIB_TOOLBAR_DETAILS,
                        Width  => B.Fixed_Hint (Det_W),
                        Height => B.Fixed_Hint (M.Control_Height));
                     if Can_Load then
                        B.Add_Button
                          (Layout, (if Sel_Load then "Reload" else "Load"),
                           CTL_LIB_TOOLBAR_LOAD, Tone => B.Button_Accent, Enabled => not Busy);
                     end if;
                  B.End_Box (Layout);
               end;

               --  In Grid view, show compact sort buttons (in Table view, column headers sort directly)
               if Lib_View = ML.View_Grid then
                  B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                     B.Add_Label (Layout, "Sort by:", B.Muted_Text);
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Name, "Name"),
                        CTL_LIB_SORT_NAME, Selected => (Lib_Sort = ML.Sort_Name));
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Interface, "Interface"),
                        CTL_LIB_SORT_IFACE, Selected => (Lib_Sort = ML.Sort_Interface));
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Size, "Size"),
                        CTL_LIB_SORT_SIZE, Selected => (Lib_Sort = ML.Sort_Size));
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Downloaded, "Downloaded"),
                        CTL_LIB_SORT_DL, Selected => (Lib_Sort = ML.Sort_Downloaded));
                     B.Add_Label (Layout, "", B.Muted_Text, Fill => True);
                     B.Add_Label
                       (Layout,
                        Trim_Nat (Lib_Visible_Count) & " of " & Trim_Nat (Lib_Count) & " models",
                        B.Muted_Text);
                  B.End_Box (Layout);
               end if;

               --  Library browser (Spreadsheet Table or Card Grid) + optional View Details split
               if Lib_Details_Open and then Lib_Selected_Idx <= Lib_Count then
                  B.Begin_Split (Layout, CTL_LIB_SPLIT, Lib_Split_Pos, Vertical => True,
                                 Min_First => 380, Min_Second => 320);
                     if Lib_View = ML.View_Table then
                        B.Add_Block
                          (Layout, Id => LAYOUT_LIB_TABLE,
                           Width  => B.Expand_Hint (Minimum => 380, Preferred => 625),
                           Height => B.Expand_Hint (Minimum => 180, Preferred => 440));
                     else
                        B.Begin_Scroll (Layout, CTL_SCROLL_LEFT, Scroll_Left, Sunken => True);
                           Emit_Library_Grid;
                        B.End_Box (Layout);
                     end if;
                     Emit_Model_Details_Pane;
                  B.End_Box (Layout);
               else
                  if Lib_View = ML.View_Table then
                     B.Add_Block
                       (Layout, Id => LAYOUT_LIB_TABLE,
                        Width  => B.Expand_Hint (Minimum => 420, Preferred => 920),
                        Height => B.Expand_Hint (Minimum => 180, Preferred => 480));
                  else
                     B.Begin_Scroll (Layout, CTL_SCROLL_LEFT, Scroll_Left, Sunken => True);
                        Emit_Library_Grid;
                     B.End_Box (Layout);
                  end if;
               end if;

            when Tab_Try =>
               --  Task selector segmented toolbar
               B.Begin_Toolbar (Layout, Spacing => M.Space_S);
                  B.Add_Block
                    (Layout,
                     Id     => LAYOUT_TRY_SEG,
                     Width  => B.Expand_Hint (Minimum => 520, Preferred => 680),
                     Height => B.Fixed_Hint (M.Control_Height));
               B.End_Box (Layout);

               --  Interactive editable input form (fixed at top so inputs never clip)
               B.Begin_Section (Layout, "Input");
                  if Try_Task in Try_Spam | Try_Urgency then
                     B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                        B.Add_Label (Layout, "From:", B.Muted_Text);
                        B.Add_Block
                          (Layout, Id => CTL_TRY_FROM,
                           Width  => B.Expand_Hint (Minimum => 180, Preferred => 320),
                           Height => B.Fixed_Hint (M.Control_Height));
                        B.Add_Label (Layout, "Subject:", B.Muted_Text);
                        B.Add_Block
                          (Layout, Id => CTL_TRY_SUBJECT,
                           Width  => B.Expand_Hint (Minimum => 200, Preferred => 380),
                           Height => B.Fixed_Hint (M.Control_Height));
                     B.End_Box (Layout);
                     B.Add_Label (Layout, "Message:", B.Muted_Text);
                     B.Add_Block
                       (Layout, Id => CTL_TRY_BODY,
                        Width  => B.Expand_Hint (Minimum => 320, Preferred => 720),
                        Height => B.Fixed_Hint (82));
                  elsif Try_Task = Try_Summarize then
                     B.Add_Label (Layout, "Text to summarize:", B.Muted_Text);
                     B.Add_Block
                       (Layout, Id => CTL_TRY_BODY,
                        Width  => B.Expand_Hint (Minimum => 320, Preferred => 720),
                        Height => B.Fixed_Hint (104));
                  elsif Try_Task = Try_Assistant then
                     B.Add_Label (Layout, "Prompt:", B.Muted_Text);
                     B.Add_Block
                       (Layout, Id => CTL_TRY_BODY,
                        Width  => B.Expand_Hint (Minimum => 320, Preferred => 720),
                        Height => B.Fixed_Hint (104));
                  else
                     B.Add_Wrapping_Label
                       (Layout,
                        "Verifies that models.svc blocks external Cloud models whenever an app runs inside a Shielded Trust Zone.",
                        B.Body_Text);
                  end if;

                  B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                     B.Add_Button
                       (Layout,
                        (if Try_Task = Try_Privacy then "Verify Shielded Zone Privacy" else "Run"),
                        CTL_TRY_RUN, Tone => B.Button_Accent, Enabled => not Busy);
                     if Try_Task /= Try_Privacy then
                        B.Add_Button (Layout, "Fill Example", CTL_TRY_EXAMPLE, Enabled => not Busy);
                        B.Add_Button (Layout, "Clear", CTL_TRY_CLEAR, Enabled => not Busy);
                        B.Add_Label
                          (Layout, "Leave blank to run with the gray suggestion, or type your own.",
                           B.Muted_Text, Fill => True);
                     end if;
                  B.End_Box (Layout);
               B.End_Box (Layout);

               --  Scrollable Result panel
               B.Begin_Scroll (Layout, CTL_SCROLL_LEFT, Scroll_Left, Sunken => False);
                  B.Begin_Section (Layout, "Result");
                     if Try_T_Len > 0 then
                        B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                           B.Add_Label (Layout, Try_Title (1 .. Try_T_Len), B.Heading_Text, Fill => True);
                           if Try_B_Len > 0 then
                              B.Add_Badge (Layout, Try_Badge (1 .. Try_B_Len), Try_Tone);
                           end if;
                        B.End_Box (Layout);
                        if Try_L1_Len > 0 then
                           B.Add_Wrapping_Label (Layout, Try_Line1 (1 .. Try_L1_Len), B.Body_Text);
                        end if;
                        if Try_L2_Len > 0 then
                           B.Add_Wrapping_Label (Layout, Try_Line2 (1 .. Try_L2_Len), B.Muted_Text);
                        end if;
                        if Try_O_Len > 0 then
                           B.Add_Wrapping_Label (Layout, Try_Output (1 .. Try_O_Len), B.Body_Text);
                        end if;
                        if Show_Tech and then Try_K_Len > 0 then
                           B.Add_Wrapping_Label (Layout, Try_Tech (1 .. Try_K_Len), B.Code_Text);
                        end if;
                     else
                        B.Add_Label
                          (Layout, "Type your own text above or press Run to test with the suggestion.",
                           B.Muted_Text);
                     end if;
                  B.End_Box (Layout);

                  B.Add_Checkbox
                    (Layout, "Show technical details", Checked => Show_Tech, Id => CTL_TECH_TOGGLE);
               B.End_Box (Layout);
         end case;

         --  4. Status Bar
         B.Add_Status_Bar (Layout, LAYOUT_STATUS);
      B.End_Box (Layout);

      B.Arrange (Layout, Full);
      BR.Clamp_Scroll (Layout, CTL_SCROLL_LEFT, Scroll_Left);
      BR.Clamp_Scroll (Layout, CTL_SCROLL_RIGHT, Scroll_Right);
      BR.Draw (C, UI, Controls, Layout, Colors, Full, Retained_Input => True);

      --  Paint animated busy bar if background work is in flight.
      if Busy then
         declare
            Busy_R : constant CuBit.UI.Rect := B.Bounds (Layout, LAYOUT_BUSY);
         begin
            if Busy_R.w > 0 and then Busy_R.h > 0 then
               BB.Draw (C, Busy_R, Colors, CuBit.Monotonic.Milliseconds);
            end if;
         end;
      end if;

      --  Paint editable text inputs, toggle/segmented controls, and spreadsheet table.
      if Active_Tab = Tab_Library then
         declare
            R   : constant CuBit.UI.Rect := B.Bounds (Layout, CTL_LIB_SEARCH);
            Hot : constant Boolean :=
              UI.pointer.enabled and then CuBit.UI.Point_In_Rect (UI.pointer.x, UI.pointer.y, R);
            View_Idx     : Natural := (if Lib_View = ML.View_Table then 0 else 1);
            View_Changed : Boolean := False;
            Det_Res      : CuBit.UI.Widget_Result;
            Seg_R        : constant CuBit.UI.Rect := B.Bounds (Layout, CTL_LIB_VIEW_SEG);
            Det_R        : constant CuBit.UI.Rect := B.Bounds (Layout, CTL_LIB_TOOLBAR_DETAILS);
         begin
            if R.w > 0 and then R.h > 0 then
               CuBit.UI.Draw_Text_Edit_Field
                 (C, R, Colors,
                  text           => Short_Edit.Content (Lib_Search_Edit),
                  cursor         => Short_Edit.Cursor (Lib_Search_Edit) - 1,
                  selectionStart => Short_Edit.Selection_First (Lib_Search_Edit) - 1,
                  selectionEnd   => Short_Edit.Selection_Last (Lib_Search_Edit) - 1,
                  focused        => (Focused = Focus_Lib_Search),
                  hot            => Hot,
                  placeholder    => "Filter by name, interface, publisher, or downloaded...");
               CuBit.UI.Controls.Add_Surface (Controls, CTL_LIB_SEARCH, R);
            end if;

            if Seg_R.w > 0 and then Seg_R.h > 0 then
               Widgets.Segmented_Control
                 (C, UI, Controls, CTL_LIB_VIEW_SEG, Seg_R, Full, Colors,
                  View_Labels, View_Idx, View_Changed);
               if View_Changed then
                  Lib_View := (if View_Idx = 0 then ML.View_Table else ML.View_Grid);
                  Scroll_Left := 0;
               end if;
            end if;

            if Det_R.w > 0 and then Det_R.h > 0 then
               Widgets.Toggle_Button
                 (C, UI, Controls, CTL_LIB_TOOLBAR_DETAILS, Det_R, Full, Colors,
                  "View Details", active => Lib_Details_Open, result => Det_Res);
               if Det_Res.activated and then Lib_Visible_Count > 0 and then Lib_Selected_Idx <= Lib_Count then
                  Lib_Details_Open := not Lib_Details_Open;
                  Scroll_Right := 0;
               end if;
            end if;
         end;
         if Drawn_Lib_View = ML.View_Table then
            Draw_Library_Table (B.Bounds (Layout, LAYOUT_LIB_TABLE));
         end if;
      elsif Active_Tab = Tab_Try then
         declare
            Seg_R       : constant CuBit.UI.Rect := B.Bounds (Layout, LAYOUT_TRY_SEG);
            Task_Idx    : Natural := Try_Task_Kind'Pos (Try_Task);
            Task_Change : Boolean := False;
         begin
            if Seg_R.w > 0 and then Seg_R.h > 0 then
               Widgets.Segmented_Control
                 (C, UI, Controls, CTL_TRY_TASK_SPAM, Seg_R, Full, Colors,
                  Try_Labels, Task_Idx, Task_Change);
               if Task_Change and then Task_Idx <= Try_Task_Kind'Pos (Try_Task_Kind'Last) then
                  Try_Task := Try_Task_Kind'Val (Task_Idx);
                  Focused := Focus_None;
               end if;
            end if;
         end;
         if Drawn_Try_Task in Try_Spam | Try_Urgency then
            declare
               RF  : constant CuBit.UI.Rect := B.Bounds (Layout, CTL_TRY_FROM);
               RS  : constant CuBit.UI.Rect := B.Bounds (Layout, CTL_TRY_SUBJECT);
               HF  : constant Boolean :=
                 UI.pointer.enabled and then CuBit.UI.Point_In_Rect (UI.pointer.x, UI.pointer.y, RF);
               HS  : constant Boolean :=
                 UI.pointer.enabled and then CuBit.UI.Point_In_Rect (UI.pointer.x, UI.pointer.y, RS);
            begin
               if RF.w > 0 and then RF.h > 0 then
                  CuBit.UI.Draw_Text_Edit_Field
                    (C, RF, Colors,
                     text           => Short_Edit.Content (Try_From_Edit),
                     cursor         => Short_Edit.Cursor (Try_From_Edit) - 1,
                     selectionStart => Short_Edit.Selection_First (Try_From_Edit) - 1,
                     selectionEnd   => Short_Edit.Selection_Last (Try_From_Edit) - 1,
                     focused        => (Focused = Focus_Try_From),
                     hot            => HF,
                     placeholder    => Placeholder_From);
                  CuBit.UI.Controls.Add_Surface (Controls, CTL_TRY_FROM, RF);
               end if;
               if RS.w > 0 and then RS.h > 0 then
                  CuBit.UI.Draw_Text_Edit_Field
                    (C, RS, Colors,
                     text           => Short_Edit.Content (Try_Subject_Edit),
                     cursor         => Short_Edit.Cursor (Try_Subject_Edit) - 1,
                     selectionStart => Short_Edit.Selection_First (Try_Subject_Edit) - 1,
                     selectionEnd   => Short_Edit.Selection_Last (Try_Subject_Edit) - 1,
                     focused        => (Focused = Focus_Try_Subject),
                     hot            => HS,
                     placeholder    => Placeholder_Subject);
                  CuBit.UI.Controls.Add_Surface (Controls, CTL_TRY_SUBJECT, RS);
               end if;
            end;
         end if;

         if Drawn_Try_Task /= Try_Privacy then
            Draw_Multiline_Input
              (C, B.Bounds (Layout, CTL_TRY_BODY), Colors,
               Try_Body_Edit, Placeholder_Body,
               Is_Focused => (Focused = Focus_Try_Body),
               Ctl_Id     => CTL_TRY_BODY);
         end if;
      end if;

      --  Paint the clean native Machined Alloy tab strip (no Refresh, no Built-in Ready noise)
      declare
         Strip   : constant CuBit.UI.Rect := B.Bounds (Layout, LAYOUT_TABS);
         Tab_H   : constant Natural := (if Strip.h > 6 then Strip.h - 6 else Strip.h);
         Tab_Y   : constant Natural := Strip.y + Strip.h - Tab_H;
         Tab_X   : Natural := Strip.x + M.Space_S;
         Tab_Gap : constant Natural := 4;

         procedure Paint_Tab
           (Label  : String;
            Kind   : Tab_Kind;
            Ctl_Id : CuBit.UI.Controls.Control_ID)
         is
            W : constant Natural :=
              CuBit.UI.UI_Text_Width (Label) + CuBit.UI.TAB_TEXT_LEFT + CuBit.UI.TAB_TEXT_INSET + 12;
            R : constant CuBit.UI.Rect := (x => Tab_X, y => Tab_Y, w => W, h => Tab_H);
            Hot : constant Boolean :=
              UI.pointer.enabled and then CuBit.UI.Point_In_Rect (UI.pointer.x, UI.pointer.y, R);
            Act : constant Boolean := CuBit.UI.Controls.Is_Active (Controls, Ctl_Id);
         begin
            CuBit.UI.Draw_Tab
              (C, R, Colors,
               selected    => (Active_Tab = Kind),
               hot         => Hot,
               active      => Act,
               label       => Label,
               orientation => CuBit.UI.Horizontal);
            CuBit.UI.Controls.Add_Button (Controls, Ctl_Id, R, Full);
            Tab_X := Tab_X + W + Tab_Gap;
         end Paint_Tab;
      begin
         if Strip.w > 0 and then Strip.h > 0 then
            CuBit.UI.Draw_Tab_Strip (C, Strip, Colors);
            Paint_Tab ("Tasks", Tab_Tasks, CTL_TAB_TASKS);
            Paint_Tab ("Library", Tab_Library, CTL_TAB_LIBRARY);
            Paint_Tab ("Try It", Tab_Try, CTL_TAB_TRY);

            --  Only show a right-side status pill if the service is offline.
            if not (Snap.Status.Valid and then Snap.Status.Ready) then
               declare
                  Txt    : constant String := "Service Offline";
                  Pill_W : constant Natural := CuBit.UI.UI_Text_Width (Txt) + 16;
                  Pill_H : constant Natural := M.Control_Height - 2;
                  Pill_Y : constant Natural :=
                    Strip.y + (if Strip.h > Pill_H + 1 then (Strip.h - 1 - Pill_H) / 2 else 0);
               begin
                  if Strip.x + Strip.w > Tab_X + Pill_W + M.Space_M then
                     declare
                        Pill_R : constant CuBit.UI.Rect :=
                          (x => Strip.x + Strip.w - Pill_W - M.Space_S,
                           y => Pill_Y, w => Pill_W, h => Pill_H);
                        Fill   : constant CuBit.UI.Color :=
                          CuBit.UI.Blend (Colors.danger, Colors.panel, 36);
                        Ty     : constant Natural :=
                          Pill_R.y + (if Pill_R.h > 16 then (Pill_R.h - 16) / 2 else 0);
                     begin
                        CuBit.UI.Fill_Rect (C, Pill_R, Fill);
                        CuBit.UI.Stroke_Rect (C, Pill_R, Colors.danger, Colors.danger);
                        CuBit.UI.Draw_UI_Text (C, Pill_R.x + 8, Ty, Txt, Colors.text, Fill);
                     end;
                  end if;
               end;
            end if;
         end if;
      end;

      declare
         Hints : SL.Line;
      begin
         SL.Clear (Hints);
         if Focused /= Focus_None then
            SL.Add_Hint (Hints, Keys."+" (Keys.Escape), "Done Typing");
            if Active_Tab = Tab_Try then
               SL.Add_Hint (Hints, Keys."+" (Keys.Tab), "Next Field");
               SL.Add_Hint (Hints, (Modifiers => [Keys.Ctrl => True, others => False],
                                    Pressed   => Keys.Enter), "Run");
            end if;
         else
            SL.Add_Hint (Hints, Keys."+" (Keys.Digit_1), "Tasks");
            SL.Add_Hint (Hints, Keys."+" (Keys.Digit_2), "Library");
            SL.Add_Hint (Hints, Keys."+" (Keys.Digit_3), "Try It");
         end if;
         declare
            Right_Status : constant String :=
              (if Active_Tab = Tab_Library then
                  Trim_Nat (Lib_Visible_Count) & " of " & Trim_Nat (Lib_Count) & " models"
               else "");
         begin
            SL.Draw (C, B.Bounds (Layout, LAYOUT_STATUS), Colors, Status_Text, Hints, Right_Status);
         end;
      end;

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Handle_Short_Edit_Key
     (State   : in out Short_Edit.Edit_State;
      Pressed : Keys.Key;
      Mods    : Keys.Modifier_Set;
      Changed : out Boolean)
   is
      Shift_On : constant Boolean := Mods (Keys.Shift);
      Ctrl_On  : constant Boolean := Mods (Keys.Ctrl);
   begin
      Changed := False;
      if Ctrl_On and then Pressed = Keys.A then
         Short_Edit.Select_All (State);
         Changed := True;
      elsif Pressed = Keys.Backspace then
         Short_Edit.Backspace (State, Changed);
      elsif Pressed = Keys.Delete then
         Short_Edit.Delete_Forward (State, Changed);
      elsif Pressed = Keys.Left then
         Short_Edit.Move (State, (if Ctrl_On then Short_Edit.Move_Word_Left else Short_Edit.Move_Left), Shift_On);
         Changed := True;
      elsif Pressed = Keys.Right then
         Short_Edit.Move (State, (if Ctrl_On then Short_Edit.Move_Word_Right else Short_Edit.Move_Right), Shift_On);
         Changed := True;
      elsif Pressed = Keys.Home then
         Short_Edit.Move (State, Short_Edit.Move_Start, Shift_On);
         Changed := True;
      elsif Pressed = Keys.End_Key then
         Short_Edit.Move (State, Short_Edit.Move_End, Shift_On);
         Changed := True;
      end if;
   end Handle_Short_Edit_Key;

   procedure Handle_Long_Edit_Key
     (State   : in out Long_Edit.Edit_State;
      Pressed : Keys.Key;
      Mods    : Keys.Modifier_Set;
      Changed : out Boolean)
   is
      Shift_On : constant Boolean := Mods (Keys.Shift);
      Ctrl_On  : constant Boolean := Mods (Keys.Ctrl);
   begin
      Changed := False;
      if Ctrl_On and then Pressed = Keys.A then
         Long_Edit.Select_All (State);
         Changed := True;
      elsif Pressed = Keys.Backspace then
         Long_Edit.Backspace (State, Changed);
      elsif Pressed = Keys.Delete then
         Long_Edit.Delete_Forward (State, Changed);
      elsif Pressed = Keys.Left then
         Long_Edit.Move (State, (if Ctrl_On then Long_Edit.Move_Word_Left else Long_Edit.Move_Left), Shift_On);
         Changed := True;
      elsif Pressed = Keys.Right then
         Long_Edit.Move (State, (if Ctrl_On then Long_Edit.Move_Word_Right else Long_Edit.Move_Right), Shift_On);
         Changed := True;
      elsif Pressed = Keys.Home then
         Long_Edit.Move (State, Long_Edit.Move_Start, Shift_On);
         Changed := True;
      elsif Pressed = Keys.End_Key then
         Long_Edit.Move (State, Long_Edit.Move_End, Shift_On);
         Changed := True;
      elsif Pressed = Keys.Enter and then not Ctrl_On then
         Long_Edit.Insert (State, [1 => LF], Changed);
      end if;
   end Handle_Long_Edit_Key;

   procedure Switch_Tab (Next : Tab_Kind) is
   begin
      Active_Tab := Next;
      Focused := Focus_None;
      Scroll_Left := 0;
      Scroll_Right := 0;
      Refresh_All;
      case Next is
         when Tab_Tasks   => debugPrint ("models-app: tab=bindings" & LF);
         when Tab_Library => debugPrint ("models-app: tab=catalog" & LF);
         when Tab_Try     => debugPrint ("models-app: tab=playground" & LF);
      end case;
   end Switch_Tab;

   procedure Toggle_Sort (Field : ML.Sort_Field) is
   begin
      if Lib_Sort = Field then
         Lib_Sort_Asc := not Lib_Sort_Asc;
      else
         Lib_Sort := Field;
         Lib_Sort_Asc := True;
      end if;
      Scroll_Left := 0;
      Rebuild_Library_View;
   end Toggle_Sort;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      X, Y : Natural;
      Hit  : CuBit.UI.Controls.Control_ID;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Focused /= Focus_None and then Event.payload0 in 32 .. 126 then
            declare
               Ch      : constant String := [1 => Character'Val (Natural (Event.payload0))];
               Changed : Boolean := False;
            begin
               case Focused is
                  when Focus_Lib_Search =>
                     Short_Edit.Insert (Lib_Search_Edit, Ch, Changed);
                     if Changed then
                        Scroll_Left := 0;
                        Rebuild_Library_View;
                     end if;
                  when Focus_Try_From =>
                     Short_Edit.Insert (Try_From_Edit, Ch, Changed);
                  when Focus_Try_Subject =>
                     Short_Edit.Insert (Try_Subject_Edit, Ch, Changed);
                  when Focus_Try_Body =>
                     Long_Edit.Insert (Try_Body_Edit, Ch, Changed);
                  when Focus_None =>
                     null;
               end case;
               if Changed then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
            Mods    : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
            Changed : Boolean := False;
         begin
            if Focused /= Focus_None then
               if Pressed = Keys.Escape then
                  Focused := Focus_None;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               elsif Pressed = Keys.Tab and then Active_Tab = Tab_Try then
                  if Try_Task in Try_Spam | Try_Urgency then
                     case Focused is
                        when Focus_Try_From    => Focused := Focus_Try_Subject;
                        when Focus_Try_Subject => Focused := Focus_Try_Body;
                        when others            => Focused := Focus_Try_From;
                     end case;
                  end if;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               elsif Pressed = Keys.Enter and then Mods (Keys.Ctrl) and then Active_Tab = Tab_Try then
                  if not MW.Is_Busy then
                     Run_Try_Current;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               elsif Pressed = Keys.Enter and then Focused in Focus_Try_From | Focus_Try_Subject then
                  Focused := (if Focused = Focus_Try_From then Focus_Try_Subject else Focus_Try_Body);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               else
                  case Focused is
                     when Focus_Lib_Search =>
                        Handle_Short_Edit_Key (Lib_Search_Edit, Pressed, Mods, Changed);
                        if Changed then
                           Scroll_Left := 0;
                           Rebuild_Library_View;
                        end if;
                     when Focus_Try_From =>
                        Handle_Short_Edit_Key (Try_From_Edit, Pressed, Mods, Changed);
                     when Focus_Try_Subject =>
                        Handle_Short_Edit_Key (Try_Subject_Edit, Pressed, Mods, Changed);
                     when Focus_Try_Body =>
                        Handle_Long_Edit_Key (Try_Body_Edit, Pressed, Mods, Changed);
                     when Focus_None =>
                        null;
                  end case;
                  if Changed then
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end if;
            else
               case Pressed is
                  when Keys.Escape =>
                     if Active_Tab = Tab_Library and then Lib_Details_Open then
                        Lib_Details_Open := False;
                        Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                     else
                        Running := False;
                     end if;
                  when Keys.Digit_1 =>
                     Switch_Tab (Tab_Tasks);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  when Keys.Digit_2 =>
                     Switch_Tab (Tab_Library);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  when Keys.Digit_3 =>
                     Switch_Tab (Tab_Try);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  when Keys.L =>
                     if Active_Tab = Tab_Library and then not MW.Is_Busy then
                        Trigger_Load (DEFAULT_GGUF);
                        Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                     end if;
                  when Keys.P =>
                     if Active_Tab = Tab_Try and then not MW.Is_Busy then
                        Try_Task := Try_Spam;
                        Run_Try_Current (Force_Phish_Marker => True);
                        Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                     end if;
                  when Keys.S =>
                     if Active_Tab = Tab_Try and then not MW.Is_Busy then
                        Try_Task := Try_Privacy;
                        Run_Try_Current;
                        Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                     end if;
                  when Keys.Up =>
                     if Active_Tab = Tab_Library and then Lib_Visible_Count > 0 then
                        declare
                           Cur_Row : Natural := 1;
                        begin
                           for R in 1 .. Lib_Visible_Count loop
                              if Lib_Visible (R) = Lib_Selected_Idx then
                                 Cur_Row := R;
                                 exit;
                              end if;
                           end loop;
                           if Cur_Row > 1 then
                              Cur_Row := Cur_Row - 1;
                              Lib_Selected_Idx := Lib_Visible (Cur_Row);
                              if Cur_Row - 1 < Lib_Table_Scroll then
                                 Lib_Table_Scroll := Cur_Row - 1;
                              end if;
                              Scroll_Right := 0;
                              Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                           end if;
                        end;
                     end if;
                  when Keys.Down =>
                     if Active_Tab = Tab_Library and then Lib_Visible_Count > 0 then
                        declare
                           Cur_Row : Natural := 0;
                        begin
                           for R in 1 .. Lib_Visible_Count loop
                              if Lib_Visible (R) = Lib_Selected_Idx then
                                 Cur_Row := R;
                                 exit;
                              end if;
                           end loop;
                           if Cur_Row < Lib_Visible_Count then
                              Cur_Row := Cur_Row + 1;
                              Lib_Selected_Idx := Lib_Visible (Cur_Row);
                              if Cur_Row > Lib_Table_Scroll + Lib_Table_Page then
                                 Lib_Table_Scroll := Cur_Row - Lib_Table_Page;
                              end if;
                              Scroll_Right := 0;
                              Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                           end if;
                        end;
                     end if;
                  when Keys.Enter =>
                     if Active_Tab = Tab_Library and then Lib_Visible_Count > 0 then
                        Lib_Details_Open := not Lib_Details_Open;
                        Scroll_Right := 0;
                        Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                     end if;
                  when others =>
                     null;
               end case;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         if Active_Tab = Tab_Library and then Lib_View = ML.View_Table then
            X := Natural (Event.payload0 and 16#FFFF_FFFF#);
            Y := Natural (Shift_Right (Event.payload0, 32));
            declare
               Next_Hover : Natural := 0;
            begin
               if CuBit.UI.Point_In_Rect (X, Y, Lib_Table_Rows_Rect) and then Lib_Visible_Count > 0 then
                  declare
                     Row_Num : constant Positive :=
                       Lib_Table_Scroll + ((Y - Lib_Table_Rows_Rect.y) / TABLE_ROW_H) + 1;
                  begin
                     if Row_Num <= Lib_Visible_Count then
                        Next_Hover := Row_Num;
                     end if;
                  end;
               end if;
               if Next_Hover /= Lib_Hover_Row then
                  Lib_Hover_Row := Next_Hover;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         if Active_Tab = Tab_Library and then Lib_View = ML.View_Table
           and then Lib_Visible_Count > Lib_Table_Page
         then
            declare
               Delta_Raw : constant Integer :=
                 (if (Event.payload0 and 16#8000_0000#) /= 0 then -3 else 3);
               Max_Sc : constant Natural := Lib_Visible_Count - Lib_Table_Page;
               Next_Sc : Integer := Integer (Lib_Table_Scroll) - Delta_Raw;
            begin
               if Next_Sc < 0 then
                  Next_Sc := 0;
               elsif Next_Sc > Integer (Max_Sc) then
                  Next_Sc := Integer (Max_Sc);
               end if;
               if Natural (Next_Sc) /= Lib_Table_Scroll then
                  Lib_Table_Scroll := Natural (Next_Sc);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         Hit := CuBit.UI.Controls.Hit (Controls, X, Y);
         declare
            Next_Focus : constant Focus_Field :=
              (if Hit = CTL_LIB_SEARCH then Focus_Lib_Search
               elsif Hit = CTL_TRY_FROM then Focus_Try_From
               elsif Hit = CTL_TRY_SUBJECT then Focus_Try_Subject
               elsif Hit = CTL_TRY_BODY then Focus_Try_Body
               else Focus_None);
         begin
            if Next_Focus /= Focused then
               Focused := Next_Focus;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;

         if Active_Tab = Tab_Library and then Lib_View = ML.View_Table
           and then Hit = CTL_LIB_TABLE_SURF
           and then CuBit.UI.Point_In_Rect (X, Y, Lib_Table_Rows_Rect)
           and then Lib_Visible_Count > 0
         then
            declare
               Row_Num : constant Positive :=
                 Lib_Table_Scroll + ((Y - Lib_Table_Rows_Rect.y) / TABLE_ROW_H) + 1;
               Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            begin
               if Row_Num <= Lib_Visible_Count then
                  Lib_Selected_Idx := Lib_Visible (Row_Num);
                  if Row_Num = Lib_Last_Click_Row and then Now_Ms - Lib_Last_Click_Ms <= 450 then
                     Lib_Details_Open := not Lib_Details_Open;
                     Lib_Last_Click_Row := 0;
                  else
                     Lib_Last_Click_Row := Row_Num;
                     Lib_Last_Click_Ms := Now_Ms;
                  end if;
                  Scroll_Right := 0;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         Hit := CuBit.UI.Controls.Hit (Controls, X, Y);

         --  Spreadsheet column header sort click
         if Active_Tab = Tab_Library and then Lib_View = ML.View_Table
           and then Hit /= CuBit.UI.Controls.NO_CONTROL
         then
            declare
               Hdr_Changed : Boolean := False;
            begin
               Tables.Handle_Header_Release
                 (Lib_Cols, Controls, CTL_LIB_COL_BASE, Hit, Hdr_Changed);
               if Hdr_Changed then
                  Lib_Sort :=
                    (case Lib_Cols.Sort_Column is
                        when 1 => ML.Sort_Name,
                        when 2 => ML.Sort_Interface,
                        when 3 => ML.Sort_Publisher,
                        when 4 => ML.Sort_Size,
                        when 5 => ML.Sort_Privacy,
                        when 6 => ML.Sort_Downloaded,
                        when others => ML.Sort_Name);
                  Lib_Sort_Asc := (Lib_Cols.Order = Tables.Ascending);
                  Lib_Table_Scroll := 0;
                  Rebuild_Library_View;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
            end;
         end if;

         if Hit /= CuBit.UI.Controls.NO_CONTROL
           and then CuBit.UI.Controls.Take_Activated (Controls, Hit)
         then
            if Hit = CTL_TAB_TASKS then
               Switch_Tab (Tab_Tasks);
            elsif Hit = CTL_TAB_LIBRARY then
               Switch_Tab (Tab_Library);
            elsif Hit = CTL_TAB_TRY then
               Switch_Tab (Tab_Try);
            elsif Hit = CTL_TECH_TOGGLE then
               Show_Tech := not Show_Tech;
            elsif Hit = CTL_QUICK_LOAD then
               Trigger_Load (DEFAULT_GGUF);
            elsif Hit = CTL_LIB_SORT_DL then
               Toggle_Sort (ML.Sort_Downloaded);
            elsif Hit = CTL_LIB_TOOLBAR_LOAD then
               if Lib_Selected_Idx <= Lib_Count and then Lib_Items (Lib_Selected_Idx).Loadable then
                  Trigger_Load (ML.Raw_Id_Img (Lib_Items (Lib_Selected_Idx)));
               end if;
            elsif Hit = CTL_LIB_SORT_NAME then
               Toggle_Sort (ML.Sort_Name);
            elsif Hit = CTL_LIB_SORT_SIZE then
               Toggle_Sort (ML.Sort_Size);
            elsif Hit = CTL_LIB_SORT_IFACE then
               Toggle_Sort (ML.Sort_Interface);
            elsif Hit = CTL_LIB_CLOSE_DETAILS then
               Lib_Details_Open := False;
            elsif Hit = CTL_LIB_DETAIL_LOAD then
               if Lib_Selected_Idx <= Lib_Count and then Lib_Items (Lib_Selected_Idx).Loadable then
                  Trigger_Load (ML.Raw_Id_Img (Lib_Items (Lib_Selected_Idx)));
               end if;
            elsif Hit >= CTL_TASK_FIRST and then Hit < CTL_TASK_FIRST + 6 then
               declare
                  Idx : constant Positive := Natural (Hit - CTL_TASK_FIRST) + 1;
               begin
                  if Idx <= Snap.Binding_Count then
                     Selected_Task := Idx;
                     Scroll_Right := 0;
                  end if;
               end;
            elsif Hit >= CTL_MODEL_FIRST and then Hit < CTL_MODEL_FIRST + 10 then
               declare
                  Idx : constant Positive := Natural (Hit - CTL_MODEL_FIRST) + 1;
               begin
                  if Selected_Task = 1 and then Idx in Spam_Choices'Range then
                     declare
                        Ch : Model_Choice renames Spam_Choices (Idx);
                     begin
                        Trigger_Bind
                          ("com.cubit-os.model.email-spam-classifier@1",
                           Ch.Id (1 .. Ch.Id_N), Ch.Needs_LLM, "Spam Filter");
                     end;
                  elsif Selected_Task = 3 and then Idx in Summ_Choices'Range then
                     declare
                        Ch : Model_Choice renames Summ_Choices (Idx);
                     begin
                        Trigger_Bind
                          ("com.cubit-os.model.text-summarizer@1",
                           Ch.Id (1 .. Ch.Id_N), Ch.Needs_LLM, "Text Summaries");
                     end;
                  end if;
               end;
            elsif Hit >= CTL_LIB_ROW_FIRST and then Hit < CTL_LIB_ROW_FIRST + ML.Max_Items then
               declare
                  Idx : constant Positive := Natural (Hit - CTL_LIB_ROW_FIRST) + 1;
               begin
                  if Idx <= Lib_Count then
                     Lib_Selected_Idx := Idx;
                     Lib_Details_Open := True;
                     Scroll_Right := 0;
                  end if;
               end;
            elsif Hit >= CTL_LIB_DETAILS_FIRST and then Hit < CTL_LIB_DETAILS_FIRST + ML.Max_Items then
               declare
                  Idx : constant Positive := Natural (Hit - CTL_LIB_DETAILS_FIRST) + 1;
               begin
                  if Idx <= Lib_Count then
                     if Lib_Details_Open and then Lib_Selected_Idx = Idx then
                        Lib_Details_Open := False;
                     else
                        Lib_Selected_Idx := Idx;
                        Lib_Details_Open := True;
                        Scroll_Right := 0;
                     end if;
                  end if;
               end;
            elsif Hit >= CTL_LIB_LOAD_FIRST and then Hit < CTL_LIB_LOAD_FIRST + ML.Max_Items then
               declare
                  Idx : constant Positive := Natural (Hit - CTL_LIB_LOAD_FIRST) + 1;
               begin
                  if Idx <= Lib_Count and then Lib_Items (Idx).Loadable then
                     Lib_Selected_Idx := Idx;
                     Trigger_Load (ML.Raw_Id_Img (Lib_Items (Idx)));
                  end if;
               end;
            elsif Hit = CTL_TRY_TASK_SPAM then
               Try_Task := Try_Spam;
               Focused := Focus_None;
            elsif Hit = CTL_TRY_TASK_URGENCY then
               Try_Task := Try_Urgency;
               Focused := Focus_None;
            elsif Hit = CTL_TRY_TASK_SUMMARIZE then
               Try_Task := Try_Summarize;
               Focused := Focus_None;
            elsif Hit = CTL_TRY_TASK_ASSISTANT then
               Try_Task := Try_Assistant;
               Focused := Focus_None;
            elsif Hit = CTL_TRY_TASK_PRIVACY then
               Try_Task := Try_Privacy;
               Focused := Focus_None;
            elsif Hit = CTL_TRY_RUN then
               Run_Try_Current;
            elsif Hit = CTL_TRY_EXAMPLE then
               Fill_Try_Example;
            elsif Hit = CTL_TRY_CLEAR then
               Clear_Try_Fields;
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if MW.Is_Busy then
         return BB.Next_Frame (Now_Ms);
      end if;
      return Next_Poll;
   end Next_Deadline;

   procedure On_Tick
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Changed : Boolean := False;
   begin
      Drain_Worker (Changed);
      if Changed or else MW.Is_Busy then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if not MW.Is_Busy and then Now_Ms >= Next_Poll then
         Refresh_All;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         Next_Poll := Now_Ms + POLL_INTERVAL_MS;
      end if;
   end On_Tick;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Tick,
      Activity_Wait => True,
      On_Activity   => On_Tick);

   Announced      : Boolean;
   Init_Ok        : Boolean := False;
   Worker_Started : Boolean := False;
   Edit_Acc       : Boolean := False;
   pragma Warnings (Off, Edit_Acc);
   Open_Outcome   : CuBit.UI.App.Open_Result;
   Flags          : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("models-app: starting Models GUI" & LF);
   if Startup.Logstore.Present then
      CuBit.Logging.Announce ("models-app: started", Announced, Startup.Logstore.Value);
   end if;

   Short_Edit.Initialize (Lib_Search_Edit, "", Edit_Acc);
   Short_Edit.Initialize (Try_From_Edit, "", Edit_Acc);
   Short_Edit.Initialize (Try_Subject_Edit, "", Edit_Acc);
   Long_Edit.Initialize (Try_Body_Edit, "", Edit_Acc);

   Client := new MC.Client_State;
   if Startup.Models.Present and then H.Valid (Startup.Models.Value) then
      MC.Init (Client.all, Startup.Models.Value, Init_Ok);
      if Init_Ok then
         Refresh_All;
         MW.Start (Worker_Started);
         pragma Unreferenced (Worker_Started);
         Set_Status ("Ready");
         debugPrint ("models-app: connected (bindings=" & Trim_Nat (Snap.Binding_Count) &
                     " catalog=" & Trim_Nat (Snap.Catalog_Count) &
                     " adapters=" & Trim_Nat (Snap.Adapter_Count) & ")" & LF);
      else
         Rebuild_Library_View;
         Set_Status ("Could not connect to model service.");
         debugPrint ("models-app: schema binding failed" & LF);
      end if;
   else
      Rebuild_Library_View;
      Set_Status ("Model service unavailable in this Trust Zone.");
      debugPrint ("models-app: models.svc endpoint not granted" & LF);
   end if;

   Next_Poll := CuBit.Monotonic.Milliseconds + POLL_INTERVAL_MS;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      title            => "Models",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      MW.Stop;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   debugPrint ("models-app: native window ready" & LF);
   Run_UI (Win);
   MW.Stop;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
