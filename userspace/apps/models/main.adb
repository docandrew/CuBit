------------------------------------------------------------------------------
--  CuBit Models (models.app) — AI Tasks, Model Library & Live Tester
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Machined Alloy desktop app built on the unified UI-066 primitives:
--    - Declarative CuBit.UI.Boxes controls (Add_Tab_Strip, Add_Segmented,
--      Add_Toggle_Button, Add_Text_Input, Add_Multiline_Input, Add_Table)
--    - Strict single-phase retained Event -> Update -> Layout -> Paint
--    - Toolkit-owned CuBit.UI.Focus + CuBit.UI.Boxes.Events routing
--    - Typed CuBit.UI.Controls.Widget_Key handles (zero integer-slab math)
--    - Direct typed CCL.Objects IPC on stack-safe CuBit.UI.Async_Worker
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.IPC.Models_Contract;
with CuBit.Console_Route;
with CuBit.CVIF.Codec;
with CuBit.Handles;
with CuBit.Keys;
with CuBit.Launch_Arguments;
with CuBit.Launching;
with CuBit.Logging;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Events;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Busy_Bars;
with CuBit.UI.Clipboard;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Focus;
with CuBit.UI.Icons;
with CuBit.UI.Input;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.Multiline_Edits;
with CuBit.UI.State;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with CuBit.UI_Metrics;
with Models;
with Models.Adapter;
with Models.Catalog;
with Models.Policy;
with Models_Client;
with Models_Library;
with Models_Worker;
with Startup;
with CuBit.Messages; use CuBit.Messages;

procedure Main is
   use ASCII;
   package B       renames CuBit.UI.Boxes;
   package BB      renames CuBit.UI.Busy_Bars;
   package BE      renames CuBit.UI.Boxes.Events;
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package Ctl     renames CuBit.UI.Controls;
   package Dialogs renames CuBit.UI.Message_Dialogs;
   package Ed      renames CuBit.UI.Editor;
   package Foc     renames CuBit.UI.Focus;
   package H       renames CuBit.Handles;
   package Help    renames CuBit.UI.Context_Help;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package M       renames CuBit.UI_Metrics;
   package MC      renames Models_Client;
   package MEd     renames CuBit.UI.Multiline_Edits;
   package ML      renames Models_Library;
   package MW      renames Models_Worker;
   package SL      renames CuBit.UI.Status_Lines;
   package Tables  renames CuBit.UI.Tables;
   package TipsPkg renames CuBit.UI.Tooltips;

   use type BE.Semantic_Kind;
   use type Codec.Decode_Status;
   use type Ctl.Key_Index;
   use type Dialogs.Answer;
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
   use type CCL.IPC.Models_Contract.Stream_Stop_Reason;

   INITIAL_WIDTH    : constant Positive := 1000;
   INITIAL_HEIGHT   : constant Positive := 680;
   MIN_WIDTH        : constant Positive := 780;
   MIN_HEIGHT       : constant Positive := 540;
   POLL_INTERVAL_MS : constant Unsigned_64 := 4_000;
   DEFAULT_GGUF     : constant String := "smollm2-135m-q8_0.gguf";

   --  UI-066.5: Strongly typed Action_Groups replacing raw integer slabs.
   GRP_TABS         : constant Ctl.Action_Group := 1;
   GRP_LAYOUT       : constant Ctl.Action_Group := 2;
   GRP_ACTIONS      : constant Ctl.Action_Group := 3;
   GRP_TASK_CARD    : constant Ctl.Action_Group := 4;
   GRP_MODEL_CHOICE : constant Ctl.Action_Group := 5;
   GRP_LIB_VIEW     : constant Ctl.Action_Group := 6;
   GRP_LIB_SORT     : constant Ctl.Action_Group := 7;
   GRP_LIB_ROW      : constant Ctl.Action_Group := 8;
   GRP_LIB_DETAILS  : constant Ctl.Action_Group := 9;
   GRP_LIB_LOAD     : constant Ctl.Action_Group := 10;
   GRP_LIB_TABLE    : constant Ctl.Action_Group := 11;
   GRP_TRY_TASK     : constant Ctl.Action_Group := 12;
   GRP_INPUTS       : constant Ctl.Action_Group := 13;
   GRP_LIB_DOWNLOAD : constant Ctl.Action_Group := 14;
   GRP_HELP         : constant Ctl.Action_Group := 15;

   ID_TABS_BASE        : constant B.Widget_Id := BR.Key_Id (GRP_TABS, 0);
   ID_SPLIT            : constant B.Widget_Id := BR.Key_Id (GRP_LAYOUT, 1);
   ID_SCROLL_LEFT      : constant B.Widget_Id := BR.Key_Id (GRP_LAYOUT, 2);
   ID_SCROLL_RIGHT     : constant B.Widget_Id := BR.Key_Id (GRP_LAYOUT, 3);
   ID_LIB_SPLIT        : constant B.Widget_Id := BR.Key_Id (GRP_LAYOUT, 4);
   ID_STATUS           : constant B.Widget_Id := BR.Key_Id (GRP_LAYOUT, 5);
   ID_BUSY             : constant B.Widget_Id := BR.Key_Id (GRP_LAYOUT, 6);

   ACT_QUICK_LOAD      : constant Ctl.Key_Index := 2;
   ACT_LIB_DETAILS     : constant Ctl.Key_Index := 3;
   ACT_LIB_LOAD        : constant Ctl.Key_Index := 4;
   ACT_LIB_DETAIL_LOAD : constant Ctl.Key_Index := 5;
   ACT_TRY_RUN         : constant Ctl.Key_Index := 6;
   ACT_TRY_EXAMPLE     : constant Ctl.Key_Index := 7;
   ACT_TRY_CLEAR       : constant Ctl.Key_Index := 8;
   ACT_LIB_DOWNLOAD    : constant Ctl.Key_Index := 9;
   ACT_LIB_DETAIL_DL   : constant Ctl.Key_Index := 10;
   ACT_TRY_CANCEL      : constant Ctl.Key_Index := 11;
   ACT_TRY_REASONING   : constant Ctl.Key_Index := 12;

   ID_HELP_TASK_MODEL  : constant B.Widget_Id := BR.Key_Id (GRP_HELP, 1);
   ID_HELP_TASK_TECH   : constant B.Widget_Id := BR.Key_Id (GRP_HELP, 2);
   ID_HELP_TRY_RESULT  : constant B.Widget_Id := BR.Key_Id (GRP_HELP, 3);

   ID_LIB_VIEW_SEG     : constant B.Widget_Id := BR.Key_Id (GRP_LIB_VIEW, 0);
   ID_TRY_TASK_SEG     : constant B.Widget_Id := BR.Key_Id (GRP_TRY_TASK, 0);

   ID_LIB_TABLE        : constant B.Widget_Id := BR.Key_Id (GRP_LIB_TABLE, 0);
   ID_LIB_TABLE_SCROLL : constant B.Widget_Id := BR.Key_Id (GRP_LIB_TABLE, 1);
   ID_LIB_TABLE_HDR    : constant B.Widget_Id := BR.Key_Id (GRP_LIB_TABLE, 16);

   ID_LIB_SEARCH       : constant B.Widget_Id := BR.Key_Id (GRP_INPUTS, 1);
   ID_TRY_FROM         : constant B.Widget_Id := BR.Key_Id (GRP_INPUTS, 2);
   ID_TRY_SUBJECT      : constant B.Widget_Id := BR.Key_Id (GRP_INPUTS, 3);
   ID_TRY_BODY         : constant B.Widget_Id := BR.Key_Id (GRP_INPUTS, 4);

   type Tab_Kind is (Tab_Tasks, Tab_Library, Tab_Try);
   type Try_Task_Kind is (Try_Spam, Try_Urgency, Try_Summarize, Try_Assistant, Try_Privacy);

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

   Layout      : B.Tree (Capacity => 512, Text_Capacity => 24_576);
   Win         : CuBit.UI.App.Window;
   UI          : CuBit.UI.State.UI_State;
   Controls    : Ctl.Control_Map;
   Focus_Mgr   : aliased Foc.Focus_State;
   Tips        : aliased TipsPkg.Tip_Table;
   Tip_State   : TipsPkg.Tooltip;
   Help_Dlg    : aliased Dialogs.Dialog;
   Help_Art    : aliased Help.Cache;
   Activate_Help_ID : Ctl.Control_ID := Ctl.NO_CONTROL;
   Last_Mouse_X : Natural := 0;
   Last_Mouse_Y : Natural := 0;
   Client      : MC.Client_Access;

   --  Cached CuBit Isometric CVIF symbols (loaded once from CuBit.UI.Symbols).
   type Sym_Kind is
     (Sym_Mail, Sym_Docs, Sym_Try, Sym_Local, Sym_Shield, Sym_Cloud);
   type Icon_24_Array is array (Sym_Kind) of aliased Icons.Icon_Object (24);
   type Icon_32_Array is array (Sym_Kind) of aliased Icons.Icon_Object (32);
   Sym_Icons_24 : Icon_24_Array;
   Sym_Icons_32 : Icon_32_Array;

   Active_Tab    : Tab_Kind := Tab_Tasks;
   Selected_Task : Positive := 1;
   Split_Pos     : Natural := 385;
   Lib_Split_Pos : Natural := 625;
   Scroll_Left   : Natural := 0;
   Scroll_Right  : Natural := 0;

   --  Background model download polling state
   Fetch_Poll_Active   : Boolean := False;
   Fetch_Pending_Model : String (1 .. MC.Max_Str) := [others => ' '];
   Fetch_Pending_Len   : Natural := 0;
   Fetch_Started_Ms    : Unsigned_64 := 0;

   --  Library state
   Lib_Items           : ML.Item_Array;
   Lib_Count           : Natural := 0;
   Lib_Visible         : ML.Index_Array := [others => 1];
   Lib_Visible_Count   : Natural := 0;
   Lib_Search_Edit     : aliased Ed.Edit_State;
   Lib_View            : ML.View_Mode := ML.View_Table;
   Lib_Sort            : ML.Sort_Field := ML.Sort_Name;
   Lib_Sort_Asc        : Boolean := True;
   Lib_Selected_Idx    : Positive := 1;
   Lib_Details_Open    : Boolean := False;
   Lib_Cols            : aliased Tables.Column_Layout :=
     (Count        => 6,
      Width        => [1 => 158, 2 => 140, 3 => 128, 4 => 66, 5 => 76, 6 => 88, others => 80],
      Minimum      => [1 => 105, 2 => 84,  3 => 78,  4 => 54, 5 => 60, 6 => 74, others => 48],
      Flexible     => 2,
      Sortable     => True,
      Sort_Column  => 1,
      Order        => Tables.Ascending,
      Cell_Padding => 5);
   Lib_Table_Scroll    : Natural := 0;
   Lib_Last_Click_Row  : Natural := 0;
   Lib_Last_Click_Ms   : Unsigned_64 := 0;

   --  Try It interactive input state
   Try_Task         : Try_Task_Kind := Try_Spam;
   Try_Example_Idx  : Natural := 0;
   Try_From_Edit    : aliased Ed.Edit_State;
   Try_Subject_Edit : aliased Ed.Edit_State;
   Try_Body_Edit    : aliased MEd.Edit_State;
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

   --  Try It result & live streaming state
   Try_Title          : String (1 .. 80)  := [others => ' '];
   Try_T_Len          : Natural := 0;
   Try_Badge          : String (1 .. 48)  := [others => ' '];
   Try_B_Len          : Natural := 0;
   Try_Tone           : B.Badge_Tone := B.Badge_Neutral;
   Try_Line1          : String (1 .. 180) := [others => ' '];
   Try_L1_Len         : Natural := 0;
   Try_Line2          : String (1 .. 180) := [others => ' '];
   Try_L2_Len         : Natural := 0;
   Try_Output         : String (1 .. MC.Max_Stream) := [others => ' '];
   Try_O_Len          : Natural := 0;
   Try_Tech           : String (1 .. 240) := [others => ' '];
   Try_K_Len          : Natural := 0;
   Stream_Active      : Boolean := False;
   Stream_Last_Chunks : Natural := 0;
   Show_Reasoning     : Boolean := False;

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

   function Make_BStr (S : String) return MC.Bounded_Str is
      R : MC.Bounded_Str;
   begin
      Copy_To (R.Data, R.Len, S);
      return R;
   end Make_BStr;

   function Make_BText (S : String) return MC.Bounded_Text is
      R : MC.Bounded_Text;
   begin
      Copy_To (R.Data, R.Len, S);
      return R;
   end Make_BText;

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

   function Friendly_GGUF_Name (Name : String) return String is
   begin
      if Name = "smollm2-135m-q8_0.gguf" or else Name = "SmolLM2-135M-Instruct-Q8_0.gguf" then
         return "SmolLM2 135M";
      elsif Name = "qwen2.5-1.5b-instruct-q4_k_m.gguf" then
         return "Qwen 2.5 1.5B";
      elsif Name = "qwen2.5-3b-instruct-q4_k_m.gguf" then
         return "Qwen 2.5 3B";
      elsif Name = "Qwen3-4B-Q4_K_M.gguf" or else Name = "qwen3-4b-q4_k_m.gguf" then
         return "Qwen 3 4B";
      elsif Name = "gemma-2-2b-it-Q4_K_M.gguf" or else Name = "gemma-2-2b-it-q4_k_m.gguf" then
         return "Gemma 2 2B";
      elsif Name = "gemma-3-4b-it-Q4_K_M.gguf" or else Name = "gemma-3-4b-it-q4_k_m.gguf" then
         return "Gemma 3 4B";
      elsif Name = "Inkling-2-Mini-Q4_K_M.gguf" or else Name = "inkling-2-mini-q4_k_m.gguf" then
         return "Inkling 2 Mini 26B MoE";
      else
         return Name;
      end if;
   end Friendly_GGUF_Name;

   function Is_External_GGUF (Id : String) return Boolean is
     (Id'Length > 5 and then Id (Id'Last - 4 .. Id'Last) = ".gguf");

   function Friendly_Model_Name (Raw : String; Ext_Loaded : Boolean; Ext_Name : String) return String is
   begin
      if Raw = "ada.transformer.spam-q8" then
         return "Built-in Fast Filter";
      elsif Raw = "ada.linear.spam-f32" then
         return "Built-in Classic Filter";
      elsif Raw = "ada.transformer.spam-q4-shld" then
         return "Built-in Shielded Filter";
      elsif Raw = "gguf.local" or else Raw = "smollm2-135m-q8_0.gguf" then
         if Ext_Loaded then
            return Friendly_GGUF_Name (Ext_Name);
         else
            return "SmolLM2 135M (not loaded)";
         end if;
      elsif Raw = "gguf.local-shielded" then
         if Ext_Loaded then
            return Friendly_GGUF_Name (Ext_Name) & " (Shielded)";
         else
            return "SmolLM2 135M Shielded (not loaded)";
         end if;
      elsif Is_External_GGUF (Raw) then
         return Friendly_GGUF_Name (Raw);
      elsif Raw = "cloud.llm-flagship" then
         return "Cloud Assistant";
      else
         return Raw;
      end if;
   end Friendly_Model_Name;

   function Backend_Short (Is_Cloud : Boolean := False) return String is
   begin
      if Is_Cloud then
         return "Cloud";
      elsif Snap.Status.GPU_Ready then
         if Snap.Status.GPU_Backend.Len > 0 then
            return "GPU · " & MC.Img (Snap.Status.GPU_Backend);
         else
            return "GPU";
         end if;
      else
         return "CPU";
      end if;
   end Backend_Short;

   function Playground_Model_Label
     (Task_K   : Try_Task_Kind;
      Is_Cloud : Boolean := False) return String
   is
      Ext_L : constant Boolean := Snap.Status.Ext_Loaded;
      Ext_N : constant String  := MC.Img (Snap.Status.Ext_Model);
   begin
      if Is_Cloud then
         return "Cloud Assistant";
      end if;
      case Task_K is
         when Try_Spam =>
            return Friendly_Model_Name (MC.Img (Snap.Status.Spam_Provider), Ext_L, Ext_N);
         when Try_Urgency =>
            return Friendly_Model_Name ("gguf.local", Ext_L, Ext_N);
         when Try_Summarize =>
            return Friendly_Model_Name (MC.Img (Snap.Status.Summ_Provider), Ext_L, Ext_N);
         when Try_Assistant =>
            return Friendly_Model_Name ("gguf.local", Ext_L, Ext_N);
         when Try_Privacy =>
            return "Policy Gate";
      end case;
   end Playground_Model_Label;

   procedure Load_Symbols is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_One (Item : Sym_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         Icons.Load_From_Pack_Name
           (Sym_Icons_24 (Item), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
         if not (Found and then St = Codec.OK) then
            Icons.Clear (Sym_Icons_24 (Item));
         end if;
         Icons.Load_From_Pack_Name
           (Sym_Icons_32 (Item), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
         if not (Found and then St = Codec.OK) then
            Icons.Clear (Sym_Icons_32 (Item));
         end if;
      end Load_One;
   begin
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      if Status /= Codec.OK then
         return;
      end if;
      Load_One (Sym_Mail,   "mail-server");
      Load_One (Sym_Docs,   "object-store");
      Load_One (Sym_Try,    "terminal");
      Load_One (Sym_Local,  "server");
      Load_One (Sym_Shield, "secure");
      Load_One (Sym_Cloud,  "gateway");
   end Load_Symbols;

   --  Slots 0..5 = 24px symbols, slots 10..15 = 32px symbols.
   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Slot <= Sym_Kind'Pos (Sym_Kind'Last) then
         return Sym_Icons_24 (Sym_Kind'Val (Slot))'Unchecked_Access;
      elsif Slot >= 10 and then Slot - 10 <= Sym_Kind'Pos (Sym_Kind'Last) then
         return Sym_Icons_32 (Sym_Kind'Val (Slot - 10))'Unchecked_Access;
      end if;
      return null;
   end Lookup_Icon;

   function Task_Icon_Slot (Iface : String; Large : Boolean := False) return Natural is
      S : constant Sym_Kind :=
        (if Iface = "com.cubit-os.model.email-spam-classifier@1"
            or else Iface = "com.cubit-os.model.email-urgency@1"
         then Sym_Mail
         elsif Iface = "com.cubit-os.model.text-summarizer@1"
         then Sym_Docs
         else Sym_Try);
   begin
      return Sym_Kind'Pos (S) + (if Large then 10 else 0);
   end Task_Icon_Slot;

   function Locality_Icon_Slot
     (L : Models.Policy.Locality; Large : Boolean := False) return Natural
   is
      S : constant Sym_Kind :=
        (case L is
            when Models.Policy.Local_Shielded => Sym_Shield,
            when Models.Policy.Local_Standard => Sym_Local,
            when Models.Policy.Remote_LAN     => Sym_Local,
            when Models.Policy.Remote_Cloud   => Sym_Cloud);
   begin
      return Sym_Kind'Pos (S) + (if Large then 10 else 0);
   end Locality_Icon_Slot;

   function Fmt_MiB_Str (MiB : Natural) return String is
   begin
      if MiB >= 1024 then
         declare
            Whole : constant Natural := MiB / 1024;
            Tenth : constant Natural := ((MiB mod 1024) * 10) / 1024;
         begin
            return Trim_Nat (Whole) & "." & Trim_Nat (Tenth) & " GB";
         end;
      else
         return Trim_Nat (MiB) & " MB";
      end if;
   end Fmt_MiB_Str;

   function Is_Model_Fetching
     (Raw_Id    : String;
      Pct       : out Natural;
      Verifying : out Boolean) return Boolean
   is
      Stage : constant String := MC.Img (Snap.Status.Fetch_Stage);
      FMod  : constant String := MC.Img (Snap.Status.Fetch_Model);
   begin
      Pct       := 0;
      Verifying := False;
      if (Stage = "downloading" or else Stage = "verifying")
        and then FMod = Raw_Id
      then
         Pct       := Snap.Status.Fetch_Pct;
         Verifying := (Stage = "verifying");
         return True;
      end if;
      if Fetch_Poll_Active
        and then Fetch_Pending_Len > 0
        and then Fetch_Pending_Model (1 .. Fetch_Pending_Len) = Raw_Id
      then
         Pct       := 0;
         Verifying := False;
         return True;
      end if;
      return False;
   end Is_Model_Fetching;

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

   --  Render_Extras lookup callbacks for declarative Boxes text inputs & table
   function Lookup_Text_Input (ID : Ctl.Control_ID) return BR.Text_Input_Access is
   begin
      if ID = Ctl.Control_ID (ID_LIB_SEARCH) then
         return Lib_Search_Edit'Unchecked_Access;
      elsif ID = Ctl.Control_ID (ID_TRY_FROM) then
         return Try_From_Edit'Unchecked_Access;
      elsif ID = Ctl.Control_ID (ID_TRY_SUBJECT) then
         return Try_Subject_Edit'Unchecked_Access;
      end if;
      return null;
   end Lookup_Text_Input;

   function Lookup_Multiline_Input (ID : Ctl.Control_ID) return BR.Multiline_Input_Access is
   begin
      if ID = Ctl.Control_ID (ID_TRY_BODY) then
         return Try_Body_Edit'Unchecked_Access;
      end if;
      return null;
   end Lookup_Multiline_Input;

   function Lookup_Table_Layout (ID : Ctl.Control_ID) return BR.Table_Layout_Access is
   begin
      if ID = Ctl.Control_ID (ID_LIB_TABLE) then
         return Lib_Cols'Unchecked_Access;
      end if;
      return null;
   end Lookup_Table_Layout;

   function Lib_Table_Title
     (Table_ID : Ctl.Control_ID;
      Col      : Tables.Column_Index) return String
   is
      pragma Unreferenced (Table_ID);
   begin
      return
        (case Col is
            when 1 => "Name",
            when 2 => "Interface",
            when 3 => "Publisher",
            when 4 => "Size",
            when 5 => "Privacy",
            when 6 => "Downloaded",
            when others => "");
   end Lib_Table_Title;

   function Lib_Table_Cell
     (Table_ID : Ctl.Control_ID;
      Row      : Positive;
      Col      : Tables.Column_Index) return String
   is
      pragma Unreferenced (Table_ID);
   begin
      if Row > Lib_Visible_Count then
         return "";
      end if;
      declare
         Idx  : constant Positive := Lib_Visible (Row);
         E    : ML.Library_Item renames Lib_Items (Idx);
         Pct  : Natural := 0;
         Verf : Boolean := False;
      begin
         if Col = 6 and then Is_Model_Fetching (ML.Raw_Id_Img (E), Pct, Verf) then
            return (if Verf then "Verifying..." else Trim_Nat (Pct) & "%");
         end if;
         return
           (case Col is
               when 1 => ML.Name_Img (E),
               when 2 => ML.Tasks_Img (E),
               when 3 => ML.Publisher_Img (E),
               when 4 => ML.Size_Text (E),
               when 5 => Privacy_Badge (E.Locality),
               when 6 => (if E.Downloaded then "Yes" else "No"),
               when others => "");
      end;
   end Lib_Table_Cell;

   function Lib_Table_Ink
     (Table_ID : Ctl.Control_ID;
      Row      : Positive;
      Col      : Tables.Column_Index;
      Default  : CuBit.UI.Color) return CuBit.UI.Color
   is
      pragma Unreferenced (Table_ID);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
   begin
      if Row > Lib_Visible_Count then
         return Default;
      end if;
      declare
         Idx  : constant Positive := Lib_Visible (Row);
         E    : ML.Library_Item renames Lib_Items (Idx);
         Pct  : Natural := 0;
         Verf : Boolean := False;
      begin
         if Idx = Lib_Selected_Idx then
            return Default;
         elsif Col = 5 then
            return (if E.Locality = Models.Policy.Remote_Cloud then Colors.danger else Colors.good);
         elsif Col = 6 then
            if Is_Model_Fetching (ML.Raw_Id_Img (E), Pct, Verf) then
               return Colors.accent;
            end if;
            return (if E.Downloaded then Colors.good else Colors.muted);
         elsif Col in 3 | 4 then
            return Colors.muted;
         end if;
         return Default;
      end;
   end Lib_Table_Ink;

   function Lib_Table_Aligns (Table_ID : Ctl.Control_ID) return Tables.Column_Flags is
      pragma Unreferenced (Table_ID);
   begin
      return [4 => True, others => False];
   end Lib_Table_Aligns;

   procedure Clip_Copy (Text : String) is
      Outcome : CuBit.UI.Clipboard.Outcome;
      pragma Unreferenced (Outcome);
   begin
      if CuBit.UI.App.Surface_ID (Win) /= 0 and then Text'Length > 0 then
         CuBit.UI.Clipboard.Copy_Text
           (CuBit.UI.App.Surface_ID (Win), Text, CuBit.UI.Clipboard.Ordinary, Outcome);
      end if;
   end Clip_Copy;

   procedure Clip_Paste (Text : out String; Length : out Natural) is
      Outcome  : CuBit.UI.Clipboard.Outcome;
      Got_Kind : CuBit.UI.Clipboard.Sensitivity;
      Last     : Natural := 0;
      pragma Unreferenced (Got_Kind);
   begin
      Text := [others => ' '];
      Length := 0;
      if CuBit.UI.App.Surface_ID (Win) /= 0 then
         CuBit.UI.Clipboard.Paste_Text
           (CuBit.UI.App.Surface_ID (Win), CuBit.UI.Clipboard.Ordinary,
            Text, Last, Got_Kind, Outcome);
         if Outcome in CuBit.UI.Clipboard.Done and then Last >= Text'First then
            Length := Last - Text'First + 1;
         end if;
      end if;
   end Clip_Paste;

   function Current_Extras
     (Full_Bounds : CuBit.UI.Rect := (others => 0)) return BR.Render_Extras is
     ((Icons            => Lookup_Icon'Unrestricted_Access,
       Tips             => Tips'Unchecked_Access,
       Dialog           => Help_Dlg'Unchecked_Access,
       Help_Art         => Help_Art'Unchecked_Access,
       Focus            => Focus_Mgr'Unchecked_Access,
       Text_Inputs      => Lookup_Text_Input'Unrestricted_Access,
       Multiline_Inputs => Lookup_Multiline_Input'Unrestricted_Access,
       Table_Layouts    => Lookup_Table_Layout'Unrestricted_Access,
       Table_Titles     => Lib_Table_Title'Unrestricted_Access,
       Table_Cells      => Lib_Table_Cell'Unrestricted_Access,
       Table_Inks       => Lib_Table_Ink'Unrestricted_Access,
       Table_Aligns     => Lib_Table_Aligns'Unrestricted_Access,
       Full_Bounds      => Full_Bounds,
       Activate_Help_ID => Activate_Help_ID,
       others           => <>));

   function Current_Hooks return BE.Event_Hooks is
     ((Extras          => Current_Extras,
       Clipboard_Copy  => Clip_Copy'Unrestricted_Access,
       Clipboard_Paste => Clip_Paste'Unrestricted_Access));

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
         Query           => Ed.Content (Lib_Search_Edit),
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

   procedure Submit_Job (Job : MW.Job_Request; Busy_Msg : String) is
      Accepted : Boolean := False;
   begin
      if Client = null or else not Client.Ready or else MW.Is_Busy then
         return;
      end if;
      Stream_Active      := Job.Kind in MW.Job_Stream_Summarize | MW.Job_Stream_Generate;
      Stream_Last_Chunks := 0;
      Set_Status (Busy_Msg);
      MW.Submit (Job, Accepted);
      if not Accepted then
         Stream_Active := False;
         Set_Status ("Busy — please wait for the current request.");
      end if;
   end Submit_Job;

   procedure Trigger_Cancel_Stream is
      Cancelled : Boolean := False;
   begin
      if not Stream_Active then
         return;
      end if;
      MC.Cancel_Active_Stream (Cancelled);
      if Cancelled then
         Set_Status ("Stopping generation...");
      end if;
   end Trigger_Cancel_Stream;

   procedure Sync_Live_Stream (Changed : out Boolean) is
      Buf    : String (1 .. MC.Max_Stream);
      Len    : Natural := 0;
      Toks   : Natural := 0;
      Ms     : Natural := 0;
      Chunks : Natural := 0;
      Act    : Boolean := False;
   begin
      Changed := False;
      if not Stream_Active then
         return;
      end if;
      MC.Snapshot_Live_Stream (Buf, Len, Toks, Ms, Chunks, Act);
      if Chunks /= Stream_Last_Chunks or else Len /= Try_O_Len then
         Stream_Last_Chunks := Chunks;
         Copy_To (Try_Title, Try_T_Len,
                  (if Try_Task = Try_Summarize then "Text Summaries" else "General Assistant"));
         Copy_To (Try_Badge, Try_B_Len,
                  "Streaming · " & Trim_Nat (Toks) & " tok · " & Backend_Short);
         Try_Tone := B.Badge_Good;
         Copy_To (Try_Line1, Try_L1_Len,
                  "Model: " & Playground_Model_Label (Try_Task) & " (" & Backend_Short & ")");
         Copy_To (Try_Line2, Try_L2_Len,
                  (if Try_Task = Try_Summarize then "Summary:" else "Response:"));
         Copy_To (Try_Output, Try_O_Len, (if Len > 0 then Buf (1 .. Len) else ""));
         Changed := True;
      end if;
   end Sync_Live_Stream;

   procedure Trigger_Download (Filename : String) is
      Found : Boolean := False;
      Idx   : Models.Catalog.Entry_Index := 1;
   begin
      Models.Catalog.Find_GGUF_Entry (Filename, Found, Idx);
      if not Found then
         Set_Status ("Model is not in the curated verified catalog.");
         return;
      end if;
      declare
         Model_Id : constant String  := Models.Catalog.Entry_Id (Idx);
         Disp     : constant String  := Models.Catalog.Entry_Display_Name (Idx);
         Host     : constant String  := Models.Catalog.Entry_Download_Host (Idx);
         Path     : constant String  := Models.Catalog.Entry_Download_Path (Idx);
         Pin      : constant String  := Models.Catalog.Entry_Pin (Idx);
         Size_MiB : constant Natural := Models.Catalog.Entry_Size_MiB (Idx);
         Need_MiB : constant Natural := Size_MiB + 64;
         Free_MiB : constant Natural := Snap.Status.Free_Disk_MiB;
         Size_S   : constant String  := Fmt_MiB_Str (Size_MiB);
         Ram_S    : constant String  := Fmt_MiB_Str (Models.Catalog.Entry_Ram_MiB (Idx));
      begin
         if Snap.Status.Valid and then Free_MiB < Need_MiB then
            Dialogs.Open
              (Help_Dlg,
               Kind    => Dialogs.Alert,
               Title   => "Not Enough Disk Space",
               Message =>
                 Disp & " requires " & Fmt_MiB_Str (Need_MiB) &
                 " on @system/models/, but only " & Fmt_MiB_Str (Free_MiB) &
                 " is available." & LF & LF &
                 "Install CuBitOS onto an internal SSD or free up disk space before downloading.");
            Set_Status
              ("Not enough disk space for " & Disp & " (needs " &
               Fmt_MiB_Str (Need_MiB) & ", " & Fmt_MiB_Str (Free_MiB) & " free).");
            return;
         end if;

         if Startup.Launch.Present then
            declare
               LB      : CuBit.Launch_Arguments.Builder;
               B_Len   : CuBit.Launch_Arguments.Present_Length;
               Acc     : Boolean := False;
               Started : CuBit.Launching.Child;
               Outcome : CuBit.Launching.Launch_Result;
               Failure : CuBit.Launch_Arguments.Launch_Failure;
               use type CuBit.Launching.Launch_Result;
            begin
               CuBit.Launch_Arguments.Start (LB);
               CuBit.Launch_Arguments.Add_Argument (LB, "models-fetch.app", Acc);
               if Acc then
                  CuBit.Launch_Arguments.Add_Argument (LB, Model_Id, Acc);
               end if;
               if Acc then
                  CuBit.Launch_Arguments.Finish (LB, B_Len, Acc);
               end if;
               if Acc then
                  CuBit.Launching.Launch
                    (CuBit.Launching.Using (Startup.Launch),
                     "models-fetch.app", LB.Data (1 .. B_Len), [], Started, Outcome, Failure);
                  pragma Unreferenced (Started, Failure);
                  if Outcome = CuBit.Launching.Launched then
                     Fetch_Poll_Active := True;
                     Copy_To (Fetch_Pending_Model, Fetch_Pending_Len, Model_Id);
                     Fetch_Started_Ms  := CuBit.Monotonic.Milliseconds;
                     Next_Poll         := Fetch_Started_Ms + 250;
                     Set_Status
                       ("Downloading " & Disp & " (" & Size_S &
                        ") — FIPS 140-3 SHA-256 verified...");
                     debugPrint ("models-app: launched models-fetch.app " & Model_Id & LF);
                     return;
                  end if;
               end if;
            end;
         end if;

         Dialogs.Open
           (Help_Dlg,
            Kind    => Dialogs.Alert,
            Title   => "Download " & Disp,
            Message =>
              Disp & " (" & Size_S & " disk · " & Ram_S & " RAM)" & LF &
              "Source: https://" & Host & Path & LF &
              "FIPS 140-3 SHA-256 pin: " & Pin & "..." & LF & LF &
              "Run in a network-enabled session:" & LF &
              "  models-fetch.app " & Model_Id);
         Set_Status ("Download guide opened for " & Disp & ".");
      end;
   end Trigger_Download;

   procedure Split_Reasoning
     (Text        : String;
      Has_Think   : out Boolean;
      Think_First : out Positive;
      Think_Last  : out Natural;
      Ans_First   : out Positive;
      Ans_Last    : out Natural)
   is
      Open_A  : constant String := "<think>";
      Close_A : constant String := "</think>";
      Open_B  : constant String := "<|content_thought|>";
      Close_B : constant String := "<|content_text|>";

      function Find_Sub (Hay, Needle : String; From : Positive) return Natural is
      begin
         if Needle'Length = 0 or else Hay'Length < Needle'Length or else From > Hay'Last then
            return 0;
         end if;
         for I in From .. Hay'Last - Needle'Length + 1 loop
            if Hay (I .. I + Needle'Length - 1) = Needle then
               return I;
            end if;
         end loop;
         return 0;
      end Find_Sub;

      procedure Try_Tags (Op, Cl : String) is
         P_Op : constant Natural := Find_Sub (Text, Op, Text'First);
         P_Cl : Natural;
      begin
         if P_Op = 0 then return; end if;
         Has_Think   := True;
         Think_First := P_Op + Op'Length;
         P_Cl        := Find_Sub (Text, Cl, Think_First);
         if P_Cl > 0 then
            Think_Last := P_Cl - 1;
            Ans_First  := P_Cl + Cl'Length;
            while Ans_First <= Text'Last
              and then Text (Ans_First) in ' ' | LF | CR | HT
            loop
               Ans_First := Ans_First + 1;
            end loop;
            Ans_Last := Text'Last;
         else
            Think_Last := Text'Last;
            Ans_First  := Text'Last + 1;
            Ans_Last   := Text'Last;
         end if;
      end Try_Tags;
   begin
      Has_Think   := False;
      Think_First := Text'First;
      Think_Last  := 0;
      Ans_First   := Text'First;
      Ans_Last    := Text'Last;
      if Text'Length = 0 then return; end if;
      Try_Tags (Open_A, Close_A);
      if not Has_Think then
         Try_Tags (Open_B, Close_B);
      end if;
   end Split_Reasoning;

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
               R : MC.Bind_Reply renames Res.Bind_Res;
            begin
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
               R : MC.Load_Reply renames Res.Load_Res;
            begin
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
               R : MC.Spam_Reply renames Res.Spam_Res;
            begin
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
               R : MC.Urgency_Reply renames Res.Urgency_Res;
            begin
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
            end;

         when MW.Job_Try_Policy =>
            Refresh_All;
            Copy_To (Try_Title, Try_T_Len, "Shielded Zone Privacy Check");
            if Res.Policy_Ok and then Res.Verdict = Models.Policy.Deny_Shielded_Requires_Local then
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

         when MW.Job_Try_Summarize =>
            declare
               R : MC.Text_Reply renames Res.Text_Res;
            begin
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len, "Text Summaries");
               if R.Ok and then R.Succeeded then
                  Copy_To (Try_Badge, Try_B_Len, Trim_Nat (R.Elapsed_Ms) & " ms");
                  Try_Tone := B.Badge_Good;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Model: " & Playground_Model_Label (Try_Summarize) &
                           " (" & Backend_Short & ")  ·  " & Trim_Nat (R.Tokens) & " tok");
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
                           "Load a local language model in the Library tab to summarize text.");
                  Try_L2_Len := 0; Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len, MC.Img (R.Detail));
               end if;
            end;

         when MW.Job_Try_Generate =>
            declare
               R : MC.Text_Reply renames Res.Text_Res;
            begin
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len, "General Assistant");
               if R.Ok and then R.Succeeded then
                  Copy_To (Try_Badge, Try_B_Len, Trim_Nat (R.Elapsed_Ms) & " ms");
                  Try_Tone := B.Badge_Good;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Model: " & Playground_Model_Label (Try_Assistant) &
                           " (" & Backend_Short & ")  ·  " & Trim_Nat (R.Tokens) & " tok");
                  Copy_To (Try_Line2, Try_L2_Len,
                           "Prompt: " & Last_Prompt_Buf (1 .. Last_Prompt_Len));
                  Copy_To (Try_Output, Try_O_Len, MC.Img (R.Text));
                  Copy_To (Try_Tech, Try_K_Len,
                           "tokens=" & Trim_Nat (R.Tokens) &
                           " elapsed_ms=" & Trim_Nat (R.Elapsed_Ms));
                  Set_Status ("Assistant reply ready.");
               else
                  Copy_To (Try_Badge, Try_B_Len, "Model Needed");
                  Try_Tone := B.Badge_Danger;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Load a local language model in the Library tab to use General Assistant.");
                  Try_L2_Len := 0; Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len, MC.Img (R.Detail));
               end if;
            end;

         when MW.Job_Stream_Summarize | MW.Job_Stream_Generate =>
            declare
               R      : MC.Stream_Summary renames Res.Stream_Res;
               Is_Sum : constant Boolean := (Res.Kind = MW.Job_Stream_Summarize);
               Task_K : constant Try_Task_Kind := (if Is_Sum then Try_Summarize else Try_Assistant);
               B_Str  : constant String := Backend_Short (R.Cloud);
            begin
               Stream_Active := False;
               Refresh_All;
               Copy_To (Try_Title, Try_T_Len,
                        (if Is_Sum then "Text Summaries" else "General Assistant"));
               if R.Ok then
                  if R.Stop_Reason = CCL.IPC.Models_Contract.Stop_Cancelled then
                     Copy_To (Try_Badge, Try_B_Len,
                              "Stopped · " & Trim_Nat (R.Tokens) & " tok");
                     Try_Tone := B.Badge_Neutral;
                     Set_Status ("Generation stopped.");
                  else
                     Copy_To (Try_Badge, Try_B_Len,
                              Trim_Nat (R.Tokens) & " tok · " & Trim_Nat (R.Elapsed_Ms) & " ms");
                     Try_Tone := B.Badge_Good;
                     Set_Status ((if Is_Sum then "Summary ready." else "Assistant reply ready."));
                  end if;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Model: " & Playground_Model_Label (Task_K, R.Cloud) &
                           " (" & B_Str & ")");
                  Copy_To (Try_Line2, Try_L2_Len,
                           "Prompt: " & Last_Prompt_Buf (1 .. Last_Prompt_Len));
                  Copy_To (Try_Output, Try_O_Len,
                           (if R.Text_Len > 0 then R.Text (1 .. R.Text_Len) else ""));
                  Copy_To (Try_Tech, Try_K_Len,
                           "stream chunks=" & Trim_Nat (R.Chunks) &
                           " tokens=" & Trim_Nat (R.Tokens) &
                           " elapsed_ms=" & Trim_Nat (R.Elapsed_Ms) &
                           " zeroized=" & (if R.Zeroized then "yes" else "no") &
                           " stop=" & MC.Img (R.Detail));
               else
                  Copy_To (Try_Badge, Try_B_Len, "Model Needed");
                  Try_Tone := B.Badge_Danger;
                  Copy_To (Try_Line1, Try_L1_Len,
                           "Load a local language model in the Library tab first.");
                  Try_L2_Len := 0; Try_O_Len := 0;
                  Copy_To (Try_Tech, Try_K_Len, MC.Img (R.Detail));
                  Set_Status ("Request could not complete: " & MC.Img (R.Detail));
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
   begin
      Submit_Job
        ((Kind   => MW.Job_Load_GGUF,
          Client => Client,
          Arg1   => Make_BStr (Filename),
          others => <>),
         "Loading " & Friendly_Model_Name (Filename, True, Filename) & "...");
   end Trigger_Load;

   procedure Trigger_Bind (Slot, Provider : String; Needs_LLM : Boolean; Task_Label : String) is
      Need_P : constant Boolean := Needs_LLM and then not Snap.Status.Ext_Loaded;
   begin
      Submit_Job
        ((Kind         => MW.Job_Bind,
          Client       => Client,
          Preload_GGUF => Need_P,
          Arg1         => Make_BStr (Slot),
          Arg2         => Make_BStr (Provider),
          others       => <>),
         (if Need_P then "Loading SmolLM2 135M and updating " & Task_Label & "..."
          else "Updating " & Task_Label & "..."));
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
               Ed.Initialize (Try_From_Edit, "promo88421@free-prize.top", Acc);
               Ed.Initialize (Try_Subject_Edit, "WINNER! Claim your bitcoin prize!", Acc);
               MEd.Initialize
                 (Try_Body_Edit,
                  "Act now for wire transfer! Verify your password at free-prize.top right away.", Acc);
            else
               Ed.Initialize (Try_From_Edit, "alice@cubit-os.org", Acc);
               Ed.Initialize (Try_Subject_Edit, "Re: Project schedule for next week", Acc);
               MEd.Initialize
                 (Try_Body_Edit,
                  "Hi team, let's meet Tuesday at 10am to go over the milestone plan.", Acc);
            end if;
            Try_Example_Idx := Try_Example_Idx + 1;
         when Try_Urgency =>
            Ed.Initialize (Try_From_Edit, "ops@cubit.org", Acc);
            Ed.Initialize (Try_Subject_Edit, "Production database unreachable", Acc);
            MEd.Initialize
              (Try_Body_Edit,
               "Primary database is not responding across all replicas; customer sign-ins are failing.", Acc);
         when Try_Summarize =>
            MEd.Initialize (Try_Body_Edit, Placeholder_Body, Acc);
         when Try_Assistant =>
            MEd.Initialize (Try_Body_Edit, Placeholder_Body, Acc);
         when Try_Privacy =>
            null;
      end case;
   end Fill_Try_Example;

   procedure Clear_Try_Fields is
      Acc : Boolean := False;
      pragma Warnings (Off, Acc);
   begin
      Ed.Initialize (Try_From_Edit, "", Acc);
      Ed.Initialize (Try_Subject_Edit, "", Acc);
      MEd.Initialize (Try_Body_Edit, "", Acc);
   end Clear_Try_Fields;

   procedure Run_Try_Current (Force_Phish_Marker : Boolean := False) is
      Need_P : constant Boolean := not Snap.Status.Ext_Loaded;
      From_S : constant String :=
        (if Ed.Length (Try_From_Edit) > 0 then Ed.Content (Try_From_Edit)
         else Placeholder_From);
      Subj_S : constant String :=
        (if Ed.Length (Try_Subject_Edit) > 0 then Ed.Content (Try_Subject_Edit)
         else Placeholder_Subject);
      Body_S : constant String :=
        (if MEd.Length (Try_Body_Edit) > 0 then MEd.Content (Try_Body_Edit)
         else Placeholder_Body);
      Loc_B  : String (1 .. 64);
      Loc_N  : Natural := 0;
      Dom_B  : String (1 .. 64);
      Dom_N  : Natural := 0;
   begin
      case Try_Task is
         when Try_Spam =>
            Split_Email (From_S, Loc_B, Loc_N, Dom_B, Dom_N);
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len, """" & Subj_S & """ from " & From_S);
            Submit_Job
              ((Kind      => (if Force_Phish_Marker then MW.Job_Try_Phish else MW.Job_Try_Legit),
                Client    => Client,
                Arg1      => Make_BStr (Subj_S),
                Arg2      => Make_BStr (Loc_B (1 .. Loc_N)),
                Arg3      => Make_BStr (Dom_B (1 .. Dom_N)),
                Body_Text => Make_BText (Body_S),
                others    => <>),
               "Running Spam Filter...");

         when Try_Urgency =>
            Split_Email (From_S, Loc_B, Loc_N, Dom_B, Dom_N);
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len, """" & Subj_S & """ from " & From_S);
            Submit_Job
              ((Kind         => MW.Job_Try_Urgency,
                Client       => Client,
                Preload_GGUF => Need_P,
                Arg1         => Make_BStr (Subj_S),
                Arg2         => Make_BStr (Loc_B (1 .. Loc_N)),
                Arg3         => Make_BStr (Dom_B (1 .. Dom_N)),
                Body_Text    => Make_BText (Body_S),
                others       => <>),
               (if Need_P then "Loading SmolLM2 135M and checking priority..."
                else "Checking email priority..."));

         when Try_Summarize =>
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len, Body_S);
            Submit_Job
              ((Kind         => MW.Job_Stream_Summarize,
                Client       => Client,
                Preload_GGUF => Need_P,
                Max_Tokens   => 96,
                Body_Text    => Make_BText (Body_S),
                others       => <>),
               (if Need_P then "Loading SmolLM2 135M and summarizing..."
                else "Summarizing text..."));

         when Try_Assistant =>
            Copy_To (Last_Prompt_Buf, Last_Prompt_Len, Body_S);
            Submit_Job
              ((Kind         => MW.Job_Stream_Generate,
                Client       => Client,
                Preload_GGUF => Need_P,
                Max_Tokens   => 128,
                Body_Text    => Make_BText (Body_S),
                Locality     => Models.Policy.Local_Standard,
                others       => <>),
               (if Need_P then "Loading SmolLM2 135M and generating reply..."
                else "Generating reply..."));

         when Try_Privacy =>
            Submit_Job
              ((Kind   => MW.Job_Try_Policy,
                Client => Client,
                others => <>),
               "Verifying Shielded zone privacy...");
      end case;
   end Run_Try_Current;

   function Sort_Label (F : ML.Sort_Field; Base : String) return String is
   begin
      if Lib_Sort = F then
         return Base & (if Lib_Sort_Asc then " ^" else " v");
      end if;
      return Base;
   end Sort_Label;

   function Selected_Visible_Row return Natural is
   begin
      for R in 1 .. Lib_Visible_Count loop
         if Lib_Visible (R) = Lib_Selected_Idx then
            return R;
         end if;
      end loop;
      return 0;
   end Selected_Visible_Row;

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
                  Idx  : constant Positive := Lib_Visible (V);
                  E    : ML.Library_Item renames Lib_Items (Idx);
                  Sel  : constant Boolean := (Idx = Lib_Selected_Idx);
                  Pct  : Natural := 0;
                  Verf : Boolean := False;
                  Fetching : constant Boolean := Is_Model_Fetching (ML.Raw_Id_Img (E), Pct, Verf);
               begin
                  B.Begin_Card
                    (Layout,
                     Id       => BR.Key_Id (GRP_LIB_ROW, Ctl.Key_Index (Idx)),
                     Selected => Sel,
                     Padding  => M.Space_M,
                     Spacing  => M.Space_XS);
                     B.Begin_Row (Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                        B.Add_Icon (Layout, Locality_Icon_Slot (E.Locality), Edge => 24);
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
                        if Fetching then
                           B.Add_Badge
                             (Layout,
                              (if Verf then "Verifying..." else "Downloading " & Trim_Nat (Pct) & "%"),
                              B.Badge_Neutral);
                        elsif E.Loaded then
                           B.Add_Badge (Layout, "In Memory", B.Badge_Good);
                        elsif E.Downloaded then
                           B.Add_Badge (Layout, "Downloaded", B.Badge_Good);
                        end if;
                        B.Add_Label (Layout, "", B.Muted_Text, Fill => True);
                        B.Add_Button
                          (Layout, "Details",
                           BR.Key_Id (GRP_LIB_DETAILS, Ctl.Key_Index (Idx)));
                        if E.Loadable and then E.Downloaded then
                           B.Add_Button
                             (Layout, (if E.Loaded then "Reload" else "Load"),
                              BR.Key_Id (GRP_LIB_LOAD, Ctl.Key_Index (Idx)),
                              Tone    => B.Button_Accent,
                              Enabled => not Busy);
                        elsif E.Loadable and then not E.Downloaded then
                           B.Add_Button
                             (Layout, (if Fetching then "Downloading..." else "Download"),
                              BR.Key_Id (GRP_LIB_DOWNLOAD, Ctl.Key_Index (Idx)),
                              Tone    => B.Button_Normal,
                              Enabled => not Busy and then not Fetching);
                        end if;
                     B.End_Box (Layout);
                  B.End_Box (Layout);
               end;
            end loop;
         B.End_Box (Layout);
      end Emit_Library_Grid;

      procedure Emit_Model_Details_Pane is
         E    : ML.Library_Item renames Lib_Items (Lib_Selected_Idx);
         Pct  : Natural := 0;
         Verf : Boolean := False;
         Fetching : constant Boolean := Is_Model_Fetching (ML.Raw_Id_Img (E), Pct, Verf);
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
         B.Begin_Scroll (Layout, ID_SCROLL_RIGHT, Scroll_Right, Sunken => False);
            B.Begin_Section (Layout, ML.Name_Img (E));
               B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                  B.Add_Icon (Layout, Locality_Icon_Slot (E.Locality, Large => True), Edge => 32);
                  B.Add_Badge (Layout, Privacy_Badge (E.Locality), Privacy_Tone (E.Locality));
                  if Fetching then
                     B.Add_Badge
                       (Layout,
                        (if Verf then "Verifying..." else "Downloading " & Trim_Nat (Pct) & "%"),
                        B.Badge_Neutral);
                  elsif E.Downloaded then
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
                        BR.Key_Id (GRP_ACTIONS, ACT_LIB_DETAIL_LOAD),
                        Tone => B.Button_Accent, Enabled => not Busy);
                  elsif E.Loadable and then not E.Downloaded then
                     B.Add_Button
                       (Layout, (if Fetching then "Downloading..." else "Download"),
                        BR.Key_Id (GRP_ACTIONS, ACT_LIB_DETAIL_DL),
                        Tone => B.Button_Accent, Enabled => not Busy and then not Fetching);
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
      --  Strict read-only Render: pull retained scroll/split positions first,
      --  never mutate application mode/selection state mid-Render.
      CuBit.UI.State.Begin_Frame (UI);
      Ignored_Sync := BR.Pull_Value (Controls, ID_SPLIT, Split_Pos);
      Ignored_Sync := BR.Pull_Value (Controls, ID_LIB_SPLIT, Lib_Split_Pos);
      Ignored_Sync := BR.Pull_Value (Controls, ID_SCROLL_LEFT, Scroll_Left);
      Ignored_Sync := BR.Pull_Value (Controls, ID_SCROLL_RIGHT, Scroll_Right);
      Ignored_Sync := BR.Pull_Value (Controls, ID_LIB_TABLE_SCROLL, Lib_Table_Scroll);
      pragma Unreferenced (Ignored_Sync);

      Lib_Cols.Sort_Column :=
        (case Lib_Sort is
            when ML.Sort_Name       => 1,
            when ML.Sort_Interface  => 2,
            when ML.Sort_Publisher  => 3,
            when ML.Sort_Size       => 4,
            when ML.Sort_Privacy    => 5,
            when ML.Sort_Downloaded => 6);
      Lib_Cols.Order := (if Lib_Sort_Asc then Tables.Ascending else Tables.Descending);

      Ctl.Clear (Controls);
      TipsPkg.Clear (Tips);
      CuBit.UI.Fill_Rect (C, Full, Colors.face);
      B.Clear (Layout);

      B.Begin_App_Shell (Layout);
         --  1. Declarative Machined Alloy Horizontal Tab Strip + live GPU/status badges
         B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
            B.Add_Tab_Strip
              (Layout, "Tasks|Library|Try It",
               Selected_Index => Tab_Kind'Pos (Active_Tab),
               First_Id       => ID_TABS_BASE,
               Fill           => True);
            if Snap.Status.Valid and then Snap.Status.Ready then
               if Snap.Status.GPU_Ready then
                  B.Add_Badge (Layout, Backend_Short, B.Badge_Good);
                  if Snap.Status.GPU_Shield_Exclusive then
                     B.Add_Badge (Layout, "Shielded GPU", B.Badge_Good);
                  end if;
               else
                  B.Add_Badge (Layout, "CPU", B.Badge_Neutral);
               end if;
            else
               B.Add_Badge (Layout, "Service Offline", B.Badge_Danger);
            end if;
         B.End_Box (Layout);

         --  2. Animated busy indicator strip when loading or generating
         if Busy then
            B.Add_Block
              (Layout,
               Id     => ID_BUSY,
               Width  => B.Expand_Hint (Minimum => 320, Preferred => 720),
               Height => B.Fixed_Hint (BB.HEIGHT));
         end if;

         --  3. Active Tab Page
         case Active_Tab is
            when Tab_Tasks =>
               B.Begin_Split (Layout, ID_SPLIT, Split_Pos, Vertical => True,
                              Min_First => 290, Min_Second => 340);
                  B.Begin_Scroll (Layout, ID_SCROLL_LEFT, Scroll_Left, Sunken => True);
                     B.Add_Label (Layout, "AI Tasks", B.Heading_Text);
                     for I in 1 .. Snap.Binding_Count loop
                        declare
                           Item    : MC.Binding_Item renames Snap.Bindings (I);
                           Iface_S : constant String := MC.Img (Item.Iface);
                           Prov_S  : constant String := MC.Img (Item.Provider);
                        begin
                           B.Begin_Card
                             (Layout,
                              Id       => BR.Key_Id (GRP_TASK_CARD, Ctl.Key_Index (I)),
                              Selected => (I = Selected_Task));
                              B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                                 B.Add_Icon (Layout, Task_Icon_Slot (Iface_S), Edge => 24);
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

                  B.Begin_Scroll (Layout, ID_SCROLL_RIGHT, Scroll_Right, Sunken => False);
                     if Selected_Task <= Snap.Binding_Count then
                        declare
                           Sel     : MC.Binding_Item renames Snap.Bindings (Selected_Task);
                           Iface_S : constant String := MC.Img (Sel.Iface);
                           Prov_S  : constant String := MC.Img (Sel.Provider);
                           Tech_Info : constant String :=
                             "Interface & runtime binding details" & LF &
                             "Interface: " & Iface_S & LF &
                             "Provider: " & Prov_S & LF &
                             "Mode: " & Mode_Raw (Sel.Mode) & LF &
                             "Config: " & (if Sel.Persisted then "Saved (models.slot.*)" else "Default") & LF &
                             "Backend: " & Backend_Short &
                             (if Snap.Status.GPU_Device.Len > 0
                              then " (" & MC.Img (Snap.Status.GPU_Device) & ")" else "");
                        begin
                           B.Begin_Section (Layout, Task_Title (Iface_S));
                              B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                                 B.Add_Icon (Layout, Task_Icon_Slot (Iface_S, Large => True), Edge => 32);
                                 B.Add_Wrapping_Label (Layout, Task_Description (Iface_S), B.Body_Text);
                                 B.Add_Context_Help
                                   (Layout, ID_HELP_TASK_TECH,
                                    Title => Task_Title (Iface_S) & " — Technical Details",
                                    Text  => Tech_Info);
                              B.End_Box (Layout);
                              B.Add_Key_Value (Layout, "Used By", Task_Apps (Iface_S), Key_Width => 96);
                              B.Add_Key_Value
                                (Layout, "Active Model",
                                 Friendly_Model_Name (Prov_S, Ext_L, Ext_N), Key_Width => 96);
                              B.Add_Key_Value
                                (Layout, "Privacy", Privacy_Detail (Sel.Locality), Key_Width => 96);
                           B.End_Box (Layout);

                           B.Begin_Section (Layout, "Choose Model");
                              B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                                 B.Add_Label
                                   (Layout, "Cloud models are always blocked in Shielded zones.",
                                    B.Muted_Text, Fill => True);
                                 B.Add_Context_Help
                                   (Layout, ID_HELP_TASK_MODEL,
                                    Title => "Trust Zone Privacy",
                                    Text  =>
                                      "Shielded zones stay strictly on-device." & LF &
                                      "Shielded Trust Zones never permit external Cloud models and wipe inference buffers (CPU & GPU) after each request.");
                              B.End_Box (Layout);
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
                                          Id       => BR.Key_Id (GRP_MODEL_CHOICE, Ctl.Key_Index (J)),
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
                                          Id       => BR.Key_Id (GRP_MODEL_CHOICE, Ctl.Key_Index (J)),
                                          Enabled  => not Busy);
                                    end;
                                 end loop;
                              else
                                 if Ext_L then
                                    B.Add_Wrapping_Label
                                      (Layout,
                                       "Powered by " & Friendly_Model_Name (Ext_N, True, Ext_N) &
                                       " (" & Backend_Short & "). Switch models in Library.",
                                       B.Body_Text);
                                 else
                                    B.Add_Wrapping_Label
                                      (Layout,
                                       "Load a local language model to enable this task.",
                                       B.Muted_Text);
                                    B.Add_Button
                                      (Layout, "Load SmolLM2 135M",
                                       BR.Key_Id (GRP_ACTIONS, ACT_QUICK_LOAD),
                                       Tone => B.Button_Accent, Enabled => not Busy);
                                 end if;
                              end if;
                           B.End_Box (Layout);
                        end;
                     end if;
                  B.End_Box (Layout);
               B.End_Box (Layout);

            when Tab_Library =>
               declare
                  Has_Sel  : constant Boolean := Lib_Visible_Count > 0 and then Lib_Selected_Idx <= Lib_Count;
                  Can_Load : constant Boolean :=
                    Has_Sel and then Lib_Items (Lib_Selected_Idx).Loadable
                    and then Lib_Items (Lib_Selected_Idx).Downloaded;
                  Can_DL   : constant Boolean :=
                    Has_Sel and then Lib_Items (Lib_Selected_Idx).Loadable
                    and then not Lib_Items (Lib_Selected_Idx).Downloaded;
                  Sel_Load : constant Boolean := Has_Sel and then Lib_Items (Lib_Selected_Idx).Loaded;
                  Sel_Pct  : Natural := 0;
                  Sel_Verf : Boolean := False;
                  Sel_Fetching : constant Boolean :=
                    Has_Sel and then Is_Model_Fetching
                      (ML.Raw_Id_Img (Lib_Items (Lib_Selected_Idx)), Sel_Pct, Sel_Verf);
               begin
                  B.Begin_Toolbar (Layout, Spacing => M.Space_S);
                     B.Add_Text_Input
                       (Layout,
                        Placeholder     => "Filter by name, interface, publisher, or downloaded...",
                        Id              => ID_LIB_SEARCH,
                        Min_Width       => 180,
                        Pref_Width      => 380,
                        Fill            => True,
                        Accessible_Name => "Filter models");
                     B.Add_Separator (Layout);
                     B.Add_Segmented
                       (Layout, "Table|Grid",
                        Selected_Index => (if Lib_View = ML.View_Table then 0 else 1),
                        First_Id       => ID_LIB_VIEW_SEG);
                     B.Add_Separator (Layout);
                     BR.Add_Toggle_Button
                       (Layout, "Details",
                        Active => Lib_Details_Open,
                        Id     => BR.Key_Id (GRP_ACTIONS, ACT_LIB_DETAILS));
                     if Can_Load then
                        B.Add_Button
                          (Layout, (if Sel_Load then "Reload" else "Load"),
                           BR.Key_Id (GRP_ACTIONS, ACT_LIB_LOAD),
                           Tone => B.Button_Accent, Enabled => not Busy);
                     elsif Can_DL then
                        B.Add_Button
                          (Layout,
                           (if Sel_Fetching then "Downloading..." else "Download"),
                           BR.Key_Id (GRP_ACTIONS, ACT_LIB_DOWNLOAD),
                           Tone => B.Button_Accent,
                           Enabled => not Busy and then not Sel_Fetching);
                     end if;
                  B.End_Box (Layout);
               end;

               if Lib_View = ML.View_Grid then
                  B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                     B.Add_Label (Layout, "Sort by:", B.Muted_Text);
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Name, "Name"),
                        BR.Key_Id (GRP_LIB_SORT, Ctl.Key_Index (ML.Sort_Field'Pos (ML.Sort_Name))),
                        Selected => (Lib_Sort = ML.Sort_Name));
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Interface, "Interface"),
                        BR.Key_Id (GRP_LIB_SORT, Ctl.Key_Index (ML.Sort_Field'Pos (ML.Sort_Interface))),
                        Selected => (Lib_Sort = ML.Sort_Interface));
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Size, "Size"),
                        BR.Key_Id (GRP_LIB_SORT, Ctl.Key_Index (ML.Sort_Field'Pos (ML.Sort_Size))),
                        Selected => (Lib_Sort = ML.Sort_Size));
                     B.Add_Button
                       (Layout, Sort_Label (ML.Sort_Downloaded, "Downloaded"),
                        BR.Key_Id (GRP_LIB_SORT, Ctl.Key_Index (ML.Sort_Field'Pos (ML.Sort_Downloaded))),
                        Selected => (Lib_Sort = ML.Sort_Downloaded));
                     B.Add_Label (Layout, "", B.Muted_Text, Fill => True);
                     B.Add_Label
                       (Layout,
                        Trim_Nat (Lib_Visible_Count) & " of " & Trim_Nat (Lib_Count) & " models",
                        B.Muted_Text);
                  B.End_Box (Layout);
               end if;

               if Lib_Details_Open and then Lib_Selected_Idx <= Lib_Count then
                  B.Begin_Split (Layout, ID_LIB_SPLIT, Lib_Split_Pos, Vertical => True,
                                 Min_First => 380, Min_Second => 320);
                     if Lib_View = ML.View_Table then
                        B.Add_Table
                          (Layout, Id => ID_LIB_TABLE,
                           Row_Count      => Lib_Visible_Count,
                           Selected_Row   => Selected_Visible_Row,
                           Scroll_Row     => Lib_Table_Scroll,
                           Row_Height     => M.Row_Height,
                           Min_Height     => 180,
                           Header_Base_Id => ID_LIB_TABLE_HDR,
                           Scrollbar_Id   => ID_LIB_TABLE_SCROLL);
                     else
                        B.Begin_Scroll (Layout, ID_SCROLL_LEFT, Scroll_Left, Sunken => True);
                           Emit_Library_Grid;
                        B.End_Box (Layout);
                     end if;
                     Emit_Model_Details_Pane;
                  B.End_Box (Layout);
               else
                  if Lib_View = ML.View_Table then
                     B.Add_Table
                       (Layout, Id => ID_LIB_TABLE,
                        Row_Count      => Lib_Visible_Count,
                        Selected_Row   => Selected_Visible_Row,
                        Scroll_Row     => Lib_Table_Scroll,
                        Row_Height     => M.Row_Height,
                        Min_Height     => 180,
                        Header_Base_Id => ID_LIB_TABLE_HDR,
                        Scrollbar_Id   => ID_LIB_TABLE_SCROLL);
                  else
                     B.Begin_Scroll (Layout, ID_SCROLL_LEFT, Scroll_Left, Sunken => True);
                        Emit_Library_Grid;
                     B.End_Box (Layout);
                  end if;
               end if;

            when Tab_Try =>
               B.Begin_Toolbar (Layout, Spacing => M.Space_S);
                  B.Add_Segmented
                    (Layout,
                     "Spam Filter|Email Priority|Text Summaries|General Assistant|Privacy Check",
                     Selected_Index => Try_Task_Kind'Pos (Try_Task),
                     First_Id       => ID_TRY_TASK_SEG);
               B.End_Box (Layout);

               B.Begin_Section (Layout, "Input");
                  if Try_Task in Try_Spam | Try_Urgency then
                     B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                        B.Add_Label (Layout, "From:", B.Muted_Text);
                        B.Add_Text_Input
                          (Layout, Placeholder => Placeholder_From, Id => ID_TRY_FROM,
                           Min_Width => 160, Pref_Width => 280, Fill => True,
                           Accessible_Name => "From address");
                        B.Add_Label (Layout, "Subject:", B.Muted_Text);
                        B.Add_Text_Input
                          (Layout, Placeholder => Placeholder_Subject, Id => ID_TRY_SUBJECT,
                           Min_Width => 180, Pref_Width => 340, Fill => True,
                           Accessible_Name => "Subject");
                     B.End_Box (Layout);
                     B.Add_Label (Layout, "Message:", B.Muted_Text);
                     B.Add_Multiline_Input
                       (Layout, Placeholder => Placeholder_Body, Id => ID_TRY_BODY,
                        Min_Height => 76, Pref_Height => 86, Fill_Height => False,
                        Accessible_Name => "Message body");
                  elsif Try_Task = Try_Summarize then
                     B.Add_Label (Layout, "Text to summarize:", B.Muted_Text);
                     B.Add_Multiline_Input
                       (Layout, Placeholder => Placeholder_Body, Id => ID_TRY_BODY,
                        Min_Height => 96, Pref_Height => 108, Fill_Height => False,
                        Accessible_Name => "Text to summarize");
                  elsif Try_Task = Try_Assistant then
                     B.Add_Label (Layout, "Prompt:", B.Muted_Text);
                     B.Add_Multiline_Input
                       (Layout, Placeholder => Placeholder_Body, Id => ID_TRY_BODY,
                        Min_Height => 96, Pref_Height => 108, Fill_Height => False,
                        Accessible_Name => "Assistant prompt");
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
                        BR.Key_Id (GRP_ACTIONS, ACT_TRY_RUN),
                        Tone => B.Button_Accent, Enabled => not Busy);
                     if Stream_Active then
                        B.Add_Button
                          (Layout, "Stop",
                           BR.Key_Id (GRP_ACTIONS, ACT_TRY_CANCEL),
                           Tone => B.Button_Danger);
                     end if;
                     if Try_Task /= Try_Privacy then
                        B.Add_Button
                          (Layout, "Example",
                           BR.Key_Id (GRP_ACTIONS, ACT_TRY_EXAMPLE), Enabled => not Busy);
                        B.Add_Button
                          (Layout, "Clear",
                           BR.Key_Id (GRP_ACTIONS, ACT_TRY_CLEAR), Enabled => not Busy);
                        B.Add_Label
                          (Layout,
                           "Active: " & Playground_Model_Label (Try_Task) &
                           " (" & Backend_Short & ")",
                           B.Muted_Text, Fill => True);
                     end if;
                  B.End_Box (Layout);
               B.End_Box (Layout);

               B.Begin_Scroll (Layout, ID_SCROLL_LEFT, Scroll_Left, Sunken => False);
                  B.Begin_Section (Layout, "Result");
                     if Try_T_Len > 0 then
                        B.Begin_Row (Layout, Spacing => M.Space_S, Width_Growth => B.Fill);
                           B.Add_Label (Layout, Try_Title (1 .. Try_T_Len), B.Heading_Text, Fill => True);
                           if Try_B_Len > 0 then
                              B.Add_Badge (Layout, Try_Badge (1 .. Try_B_Len), Try_Tone);
                           end if;
                           if Try_K_Len > 0 then
                              B.Add_Context_Help
                                (Layout, ID_HELP_TRY_RESULT,
                                 Title => "Inference Details",
                                 Text  => "Execution telemetry" & LF & Try_Tech (1 .. Try_K_Len));
                           end if;
                        B.End_Box (Layout);
                        if Try_L1_Len > 0 then
                           B.Add_Wrapping_Label (Layout, Try_Line1 (1 .. Try_L1_Len), B.Body_Text);
                        end if;
                        if Try_L2_Len > 0 then
                           B.Add_Wrapping_Label (Layout, Try_Line2 (1 .. Try_L2_Len), B.Muted_Text);
                        end if;
                        if Try_O_Len > 0 then
                           declare
                              Has_Think   : Boolean;
                              Think_First : Positive;
                              Think_Last  : Natural;
                              Ans_First   : Positive;
                              Ans_Last    : Natural;
                              Out_S       : constant String := Try_Output (1 .. Try_O_Len);
                           begin
                              Split_Reasoning
                                (Out_S, Has_Think, Think_First, Think_Last, Ans_First, Ans_Last);
                              if Has_Think then
                                 if Ans_Last >= Ans_First then
                                    B.Add_Wrapping_Label (Layout, Out_S (Ans_First .. Ans_Last), B.Body_Text);
                                 end if;
                                 BR.Add_Toggle_Button
                                   (Layout,
                                    (if Show_Reasoning then "Hide Reasoning" else "Show Reasoning"),
                                    Active => Show_Reasoning,
                                    Id     => BR.Key_Id (GRP_ACTIONS, ACT_TRY_REASONING));
                                 if Show_Reasoning and then Think_Last >= Think_First then
                                    B.Add_Wrapping_Label (Layout, Out_S (Think_First .. Think_Last), B.Muted_Text);
                                 end if;
                              else
                                 B.Add_Wrapping_Label (Layout, Out_S, B.Body_Text);
                              end if;
                           end;
                        end if;
                     else
                        B.Add_Label
                          (Layout, "Enter text above or press Run to test.",
                           B.Muted_Text);
                     end if;
                  B.End_Box (Layout);
               B.End_Box (Layout);
         end case;

         --  4. Status Bar
         B.Add_Status_Bar (Layout, ID_STATUS);
      B.End_Box (Layout);

      B.Arrange (Layout, Full);
      BR.Clamp_Scroll (Layout, ID_SCROLL_LEFT, Scroll_Left);
      BR.Clamp_Scroll (Layout, ID_SCROLL_RIGHT, Scroll_Right);
      BR.Draw (C, UI, Controls, Layout, Colors, Full,
               Retained_Input => True, Extras => Current_Extras (Full));
      Activate_Help_ID := Ctl.NO_CONTROL;

      if Busy then
         declare
            Busy_R : constant CuBit.UI.Rect := B.Bounds (Layout, ID_BUSY);
         begin
            if not CuBit.UI.Is_Empty (Busy_R) then
               BB.Draw (C, Busy_R, Colors, CuBit.Monotonic.Milliseconds);
            end if;
         end;
      end if;

      declare
         Hints : SL.Line;
      begin
         SL.Clear (Hints);
         if Foc.Has_Text_Focus (Focus_Mgr) then
            SL.Add_Hint (Hints, Keys."+" (Keys.Escape), "Done Typing");
            SL.Add_Hint (Hints, Keys."+" (Keys.Tab), "Next Field");
            if Active_Tab = Tab_Try then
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
            SL.Draw (C, B.Bounds (Layout, ID_STATUS), Colors, Status_Text, Hints, Right_Status);
         end;
      end;

      if Dialogs.Is_Open (Help_Dlg) then
         Dialogs.Draw (C, Help_Dlg, Full, Colors, Last_Mouse_X, Last_Mouse_Y);
      else
         TipsPkg.Draw (C, Tip_State, Tips, Full, Colors);
      end if;

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Switch_Tab (Next : Tab_Kind) is
   begin
      Active_Tab := Next;
      Foc.Clear (Focus_Mgr);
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

   procedure Dispatch_Activated_Key (Key : Ctl.Widget_Key) is
   begin
      case Key.Group is
         when GRP_TABS =>
            if Natural (Key.Index) <= Tab_Kind'Pos (Tab_Kind'Last) then
               Switch_Tab (Tab_Kind'Val (Natural (Key.Index)));
            end if;

         when GRP_LIB_VIEW =>
            Lib_View := (if Key.Index = 0 then ML.View_Table else ML.View_Grid);
            Scroll_Left := 0;

         when GRP_TRY_TASK =>
            if Natural (Key.Index) <= Try_Task_Kind'Pos (Try_Task_Kind'Last) then
               Try_Task := Try_Task_Kind'Val (Natural (Key.Index));
               Foc.Clear (Focus_Mgr);
            end if;

         when GRP_LIB_SORT =>
            if Natural (Key.Index) <= ML.Sort_Field'Pos (ML.Sort_Field'Last) then
               Toggle_Sort (ML.Sort_Field'Val (Natural (Key.Index)));
            end if;

         when GRP_ACTIONS =>
            case Key.Index is
               when ACT_QUICK_LOAD =>
                  Trigger_Load (DEFAULT_GGUF);
               when ACT_LIB_DETAILS =>
                  if Lib_Visible_Count > 0 and then Lib_Selected_Idx <= Lib_Count then
                     Lib_Details_Open := not Lib_Details_Open;
                     Scroll_Right := 0;
                  end if;
               when ACT_LIB_LOAD | ACT_LIB_DETAIL_LOAD =>
                  if Lib_Selected_Idx <= Lib_Count and then Lib_Items (Lib_Selected_Idx).Loadable then
                     Trigger_Load (ML.Raw_Id_Img (Lib_Items (Lib_Selected_Idx)));
                  end if;
               when ACT_LIB_DOWNLOAD | ACT_LIB_DETAIL_DL =>
                  if Lib_Selected_Idx <= Lib_Count and then Lib_Items (Lib_Selected_Idx).Loadable then
                     Trigger_Download (ML.Raw_Id_Img (Lib_Items (Lib_Selected_Idx)));
                  end if;
               when ACT_TRY_RUN =>
                  Run_Try_Current;
               when ACT_TRY_CANCEL =>
                  Trigger_Cancel_Stream;
               when ACT_TRY_REASONING =>
                  Show_Reasoning := not Show_Reasoning;
               when ACT_TRY_EXAMPLE =>
                  Fill_Try_Example;
               when ACT_TRY_CLEAR =>
                  Clear_Try_Fields;
               when others =>
                  null;
            end case;

         when GRP_HELP =>
            Activate_Help_ID := Ctl.To_Control_ID (Key);

         when GRP_TASK_CARD =>
            if Natural (Key.Index) in 1 .. Snap.Binding_Count then
               Selected_Task := Positive (Key.Index);
               Scroll_Right := 0;
            end if;

         when GRP_MODEL_CHOICE =>
            declare
               Idx : constant Natural := Natural (Key.Index);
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

         when GRP_LIB_ROW =>
            if Natural (Key.Index) in 1 .. Lib_Count then
               Lib_Selected_Idx := Positive (Key.Index);
               Lib_Details_Open := True;
               Scroll_Right := 0;
            end if;

         when GRP_LIB_DETAILS =>
            if Natural (Key.Index) in 1 .. Lib_Count then
               if Lib_Details_Open and then Lib_Selected_Idx = Positive (Key.Index) then
                  Lib_Details_Open := False;
               else
                  Lib_Selected_Idx := Positive (Key.Index);
                  Lib_Details_Open := True;
                  Scroll_Right := 0;
               end if;
            end if;

         when GRP_LIB_LOAD =>
            if Natural (Key.Index) in 1 .. Lib_Count
              and then Lib_Items (Positive (Key.Index)).Loadable
            then
               Lib_Selected_Idx := Positive (Key.Index);
               Trigger_Load (ML.Raw_Id_Img (Lib_Items (Positive (Key.Index))));
            end if;

         when GRP_LIB_DOWNLOAD =>
            if Natural (Key.Index) in 1 .. Lib_Count
              and then Lib_Items (Positive (Key.Index)).Loadable
            then
               Lib_Selected_Idx := Positive (Key.Index);
               Trigger_Download (ML.Raw_Id_Img (Lib_Items (Positive (Key.Index))));
            end if;

         when others =>
            null;
      end case;
   end Dispatch_Activated_Key;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Ev_Res : BE.Event_Result;
      Act_ID : Ctl.Control_ID;
      Found  : Boolean;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      end if;

      if Event.kind in CuBit.UI.Input.INPUT_POINTER_MOVE
                     | CuBit.UI.Input.INPUT_POINTER_DOWN
                     | CuBit.UI.Input.INPUT_POINTER_UP
      then
         Last_Mouse_X := Natural (Event.payload0 and 16#FFFF#);
         Last_Mouse_Y := Natural (Shift_Right (Event.payload0, 32) and 16#FFFF#);
      end if;

      if Dialogs.Is_Open (Help_Dlg) then
         declare
            Ans  : Dialogs.Answer := Dialogs.No_Answer;
            Full : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
         begin
            Dialogs.Layout (Help_Dlg, Full);
            if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
               Dialogs.Handle_Key
                 (Help_Dlg,
                  (Modifiers => Event.modifiers, Pressed => CuBit.UI.Input.Key_Of (Event)),
                  Ans);
            elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_MOVE then
               Dialogs.Handle_Pointer (Help_Dlg, Ctl.Pointer_Move, Last_Mouse_X, Last_Mouse_Y, Ans);
            elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN then
               Dialogs.Handle_Pointer (Help_Dlg, Ctl.Pointer_Press, Last_Mouse_X, Last_Mouse_Y, Ans);
            elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_UP then
               Dialogs.Handle_Pointer (Help_Dlg, Ctl.Pointer_Release, Last_Mouse_X, Last_Mouse_Y, Ans);
            end if;
            pragma Unreferenced (Ans);
            Dirty := Full;
            return;
         end;
      end if;

      if Event.kind = CuBit.UI.Input.INPUT_POINTER_MOVE then
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            TipsPkg.Pointer_At
              (Tip_State, Tips, Controls, Last_Mouse_X, Last_Mouse_Y,
               CuBit.Monotonic.Milliseconds, Tip_Dmg);
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
      elsif Event.kind in CuBit.UI.Input.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            TipsPkg.Dismiss (Tip_State, Tip_Dmg);
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
      end if;

      --  1. Toolkit-owned focus, text editing, clipboard, wheel, and table routing.
      BE.Process_Event (Layout, Controls, Focus_Mgr, Event, Current_Hooks, Ev_Res);
      if Ev_Res.Needs_Repaint then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      case Ev_Res.Kind is
         when BE.Semantic_Text_Changed =>
            if Ev_Res.Target_ID = Ctl.Control_ID (ID_LIB_SEARCH) then
               Scroll_Left := 0;
               Lib_Table_Scroll := 0;
               Rebuild_Library_View;
            end if;
         when BE.Semantic_Submitted =>
            if Active_Tab = Tab_Try and then not MW.Is_Busy then
               Run_Try_Current;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         when BE.Semantic_Selection_Changed =>
            if Ev_Res.Target_ID = Ctl.Control_ID (ID_LIB_TABLE)
              and then Ev_Res.Row_Index in 1 .. Lib_Visible_Count
            then
               declare
                  Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
               begin
                  Lib_Selected_Idx := Lib_Visible (Ev_Res.Row_Index);
                  if Ev_Res.Row_Index = Lib_Last_Click_Row
                    and then Now_Ms - Lib_Last_Click_Ms <= 450
                  then
                     Lib_Details_Open := not Lib_Details_Open;
                     Lib_Last_Click_Row := 0;
                  else
                     Lib_Last_Click_Row := Ev_Res.Row_Index;
                     Lib_Last_Click_Ms := Now_Ms;
                  end if;
                  Scroll_Right := 0;
               end;
            end if;
         when BE.Semantic_Sort_Changed =>
            if Ev_Res.Target_ID = Ctl.Control_ID (ID_LIB_TABLE) then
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
            end if;
         when others =>
            null;
      end case;

      --  2. Drain all retained button/tab/segmented/toggle/checkbox/radio activations.
      loop
         Ctl.Take_Any_Activated (Controls, Act_ID, Found);
         exit when not Found;
         Dispatch_Activated_Key (Ctl.From_Control_ID (Act_ID));
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end loop;

      --  3. App-level shortcuts (never fire while a text input holds focus).
      if not Ev_Res.Consumed and then Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
         begin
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
                        Cur : constant Natural := Selected_Visible_Row;
                     begin
                        if Cur > 1 then
                           Lib_Selected_Idx := Lib_Visible (Cur - 1);
                           if Cur - 2 < Lib_Table_Scroll then
                              Lib_Table_Scroll := Cur - 2;
                           end if;
                           Scroll_Right := 0;
                           Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                        end if;
                     end;
                  end if;
               when Keys.Down =>
                  if Active_Tab = Tab_Library and then Lib_Visible_Count > 0 then
                     declare
                        Cur : constant Natural := Selected_Visible_Row;
                     begin
                        if Cur in 1 .. Lib_Visible_Count - 1 then
                           Lib_Selected_Idx := Lib_Visible (Cur + 1);
                           Scroll_Right := 0;
                           Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                        end if;
                     end;
                  end if;
               when others =>
                  null;
            end case;
         end;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due : constant Unsigned_64 := TipsPkg.Next_Deadline (Tip_State);
      Due     : Unsigned_64 := Next_Poll;
   begin
      if MW.Is_Busy then
         Due := Unsigned_64'Min (Due, BB.Next_Frame (Now_Ms));
      elsif Fetch_Poll_Active then
         Due := Unsigned_64'Min (Due, Now_Ms + 250);
      end if;
      if Tip_Due > 0 and then Tip_Due < Due then
         Due := Tip_Due;
      end if;
      return Due;
   end Next_Deadline;

   procedure On_Tick
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms         : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Changed        : Boolean := False;
      Stream_Changed : Boolean := False;
      Tip_Dmg        : CuBit.UI.Rect;
   begin
      Sync_Live_Stream (Stream_Changed);
      Drain_Worker (Changed);
      TipsPkg.Tick (Tip_State, Tips, Now_Ms, Tip_Dmg);
      if Changed or else Stream_Changed or else MW.Is_Busy or else not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if not MW.Is_Busy and then Now_Ms >= Next_Poll then
         Refresh_All;
         if Fetch_Poll_Active then
            declare
               Stage : constant String := MC.Img (Snap.Status.Fetch_Stage);
            begin
               if Stage = "downloading" then
                  Set_Status
                    ("Downloading " & Friendly_GGUF_Name (MC.Img (Snap.Status.Fetch_Model)) &
                     " (" & Trim_Nat (Snap.Status.Fetch_Pct) & "% · " &
                     Fmt_MiB_Str (Snap.Status.Fetch_Done_MiB) & ")...");
               elsif Stage = "verifying" then
                  Set_Status
                    ("Verifying SHA-256 for " &
                     Friendly_GGUF_Name (MC.Img (Snap.Status.Fetch_Model)) & "...");
               elsif Stage = "complete" then
                  Fetch_Poll_Active := False;
                  Fetch_Pending_Len := 0;
                  Set_Status
                    ("Downloaded " & Friendly_GGUF_Name (MC.Img (Snap.Status.Fetch_Model)) &
                     " — ready to load.");
               elsif Stage = "failed" then
                  Fetch_Poll_Active := False;
                  Fetch_Pending_Len := 0;
                  Set_Status ("Download failed: " & MC.Img (Snap.Status.Fetch_Detail));
               elsif Now_Ms > Fetch_Started_Ms + 15_000 and then Stage /= "downloading" then
                  Fetch_Poll_Active := False;
                  Fetch_Pending_Len := 0;
                  Set_Status ("Ready");
               end if;
            end;
            Next_Poll := Now_Ms + 250;
         else
            Next_Poll := Now_Ms + POLL_INTERVAL_MS;
         end if;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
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

   Load_Symbols;
   Ed.Initialize (Lib_Search_Edit, "", Edit_Acc);
   Ed.Initialize (Try_From_Edit, "", Edit_Acc);
   Ed.Initialize (Try_Subject_Edit, "", Edit_Acc);
   MEd.Initialize (Try_Body_Edit, "", Edit_Acc);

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
