------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  3-pane theme-aware CuBit.UI view for CuBit Mail & Contacts (mail.app).
--  Includes Account Setup modal (Fastmail/Gmail/iCloud/Local Test presets),
--  multi-line scrollable Compose editor, scrollable thread list & reader,
--  clickable isolated attachment previews, and Contacts Add/Delete modal.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Mail_Model;

package Mail_View is
   package Field_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 160);
   package Port_Edits  is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 8);

   type Host_Action is
     (Action_None,
      Action_State_Changed,
      Action_Sync,
      Action_Save_Account,
      Action_Enroll_Password,
      Action_Save_State,
      Action_Send_Pending,
      Action_Copy_URL,
      Action_Preview_Attachment,
      Action_AI_Triage,
      Action_Close);

   type Focus_Field is
     (Focus_None,
      Focus_Search,
      Focus_Compose_To,
      Focus_Compose_Subj,
      Focus_Compose_Body,
      --  Account setup modal fields
      Focus_Acc_Name,
      Focus_Acc_Addr,
      Focus_Acc_User,
      Focus_Acc_IMAP_Host,
      Focus_Acc_IMAP_Port,
      Focus_Acc_SMTP_Host,
      Focus_Acc_SMTP_Port,
      --  Add contact modal fields
      Focus_Ctc_Name,
      Focus_Ctc_Email,
      Focus_Ctc_Org,
      Focus_Ctc_Note);

   type Modal_Kind is (Modal_None, Modal_Account, Modal_Contact, Modal_Preview);

   type View_State is record
      Model        : Mail_Model.App_State;
      Menu_State   : CuBit.UI.Menus.Menu_State;

      --  Cached CVIF vector icons for toolbar & per-message icon buttons (22 px)
      Ico_Compose      : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Reply        : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Reply_All    : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Forward      : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Archive      : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Delete       : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Star_Off     : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Star_On      : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Todo         : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Calendar     : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Quarantine   : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Contacts     : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Alerts       : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Alerts_Off   : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_Sync         : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);
      Ico_AI_Triage    : CuBit.UI.Icons.Icon_Object (Max_Edge => 22);

      --  Native hover tooltips for icon buttons
      Tips         : CuBit.UI.Tooltips.Tip_Table;
      Tip          : CuBit.UI.Tooltips.Tooltip;

      --  Main single-line editors
      Search_Edit  : Field_Edits.Edit_State;
      Comp_To_Edit : Field_Edits.Edit_State;
      Comp_Subj    : Field_Edits.Edit_State;

      --  Multi-line Compose body editor buffer (up to 2048 chars with newlines)
      Comp_Body_Buf    : String (1 .. 2048) := [others => ' '];
      Comp_Body_Len    : Natural range 0 .. 2048 := 0;
      Comp_Body_Cursor : Natural range 0 .. 2048 := 0;
      Comp_Body_Scroll : Natural := 0;

      --  Scroll offsets & cached rects for wheel scrolling
      List_Scroll       : Natural := 0;
      List_Total_H      : Natural := 0;
      List_View_H       : Natural := 0;
      List_Rect         : CuBit.UI.Rect := (others => 0);

      Reader_Scroll     : Natural := 0;
      Reader_Total_H    : Natural := 0;
      Reader_View_H     : Natural := 0;
      Reader_Rect       : CuBit.UI.Rect := (others => 0);
      Last_Thread_ID    : Mail_Model.Email_Count := Mail_Model.No_Email;

      --  Embedded links table scroll state
      Links_Scroll      : Natural := 0;
      Links_Rect        : CuBit.UI.Rect := (others => 0);

      --  Active modal dialog state
      Active_Modal      : Modal_Kind := Modal_None;
      Edit_Account_Idx  : Mail_Model.Account_Count_Type := Mail_Model.No_Account;
      Last_Saved_Slot   : Mail_Model.Account_Count_Type := Mail_Model.No_Account;
      Acc_Name_Edit     : Field_Edits.Edit_State;
      Acc_Addr_Edit     : Field_Edits.Edit_State;
      Acc_User_Edit     : Field_Edits.Edit_State;
      Acc_IMAP_Edit     : Field_Edits.Edit_State;
      Acc_IPort_Edit    : Port_Edits.Edit_State;
      Acc_SMTP_Edit     : Field_Edits.Edit_State;
      Acc_SPort_Edit    : Port_Edits.Edit_State;

      --  Add Contact modal fields
      Ctc_Name_Edit     : Field_Edits.Edit_State;
      Ctc_Email_Edit    : Field_Edits.Edit_State;
      Ctc_Org_Edit      : Field_Edits.Edit_State;
      Ctc_Note_Edit     : Field_Edits.Edit_State;
      Ctc_VIP           : Boolean := False;

      --  Attachment index requested for Per_Caller docs.app preview
      Preview_Attach_Idx : Natural := 0;

      Focus        : Focus_Field := Focus_None;
   end record;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False);

   procedure Open_Account_Modal
     (V        : in out View_State;
      Edit_Idx : Mail_Model.Account_Count_Type := Mail_Model.No_Account);
   procedure Open_Contact_Modal (V : in out View_State);
   procedure Open_Reply_Compose (V : in out View_State; Reply_All : Boolean := False);
   procedure Open_Forward_Compose (V : in out View_State);

   procedure Render
     (V        : in out View_State;
      C        : CuBit.UI.Canvas;
      UI_St    : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Bounds   : CuBit.UI.Rect;
      Damage   : CuBit.UI.Rect;
      Colors   : CuBit.UI.Theme;
      Action   : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Ch      : Character;
      Handled : out Boolean);

   procedure Paste_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean);

   procedure Handle_Pointer
     (V        : in out View_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Hit      : CuBit.UI.Controls.Control_ID;
      Act      : CuBit.UI.Controls.Pointer_Action;
      X, Y     : Natural;
      Handled  : out Boolean;
      Host_Act : out Host_Action);

end Mail_View;
