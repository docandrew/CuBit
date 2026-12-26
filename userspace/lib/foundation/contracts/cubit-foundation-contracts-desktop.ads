------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for desktop.svc
--  (CuBit.Desktop_Protocol, Publication, Display_Capture, Clipboard, Input).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Desktop_Protocol;
with CuBit.Desktop_Protocol.Publication;
with CuBit.Display_Capture;
with Compositor_Clipboard_Protocol;
with Compositor_Input_Protocol;

package CuBit.Foundation.Contracts.Desktop with
   Pure,
   SPARK_Mode => On
is
   package DP  renames CuBit.Desktop_Protocol;
   package Pub renames CuBit.Desktop_Protocol.Publication;
   package DC  renames CuBit.Display_Capture;
   package CCP renames Compositor_Clipboard_Protocol;
   package CIP renames Compositor_Input_Protocol;

   type Op_Kind is
     (Op_Hello,
      Op_Goodbye,
      Op_Get_Information,
      Op_Create_Surface,
      Op_Destroy_Surface,
      Op_Present_Surface,
      Op_Resize_Surface,
      Op_Attach_Buffer,
      Op_Set_Pointer_Cursor,
      Op_Poll_Input,
      Op_Wait_Input,
      Op_Input_Batch,
      Op_Set_Window_Limits,
      Op_Set_Window_Title,
      Op_Append_Window_Title,
      Op_Configure_Layer,
      Op_Set_Input_Regions,
      Op_Report_Text_Input,
      Op_Inject_Input_Method,
      Op_Query_Input_Method,
      Op_Get_Appearance,
      Op_Post_Notification,
      Op_Set_Taskbar_Item,
      Op_Set_Deskbar_Widget,
      Op_Clear_Deskbar_Widget,
      Op_Pub_Configuration,
      Op_Pub_Stage,
      Op_Pub_Publish,
      Op_Pub_Retirement,
      Op_Clipboard_Offer,
      Op_Clipboard_Paste,
      Op_Capture_Announce,
      Op_Capture_Frame);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Hello =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Hello)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Goodbye =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Goodbye)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Get_Information =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Get_Information)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Create_Surface =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Create_Surface)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Destroy_Surface =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Destroy_Surface)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Present_Surface =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Present_Surface)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Resize_Surface =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Resize_Surface)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Attach_Buffer =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Attach_Buffer)),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Set_Pointer_Cursor =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Set_Pointer_Cursor)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Poll_Input =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Poll_Input)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Wait_Input =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Wait_Input)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Input_Batch =>
        (Label          => Operation_Label (CIP.Label),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (CIP.W.Byte_Count),
         Wipe_Loan      => False),
      Op_Set_Window_Limits =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Set_Window_Limits)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Window_Title =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Set_Window_Title)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Append_Window_Title =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Append_Window_Title)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Configure_Layer =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Configure_Layer)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Input_Regions =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Set_Input_Regions)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Report_Text_Input =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Report_Text_Input)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Inject_Input_Method =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Inject_Input_Method)),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Query_Input_Method =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Query_Input_Method)),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Get_Appearance =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Get_Appearance)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Post_Notification =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Post_Notification)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Taskbar_Item =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Set_Taskbar_Item)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Deskbar_Widget =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Set_Deskbar_Widget)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Clear_Deskbar_Widget =>
        (Label          => Operation_Label (DP.Operation'Enum_Rep (DP.Clear_Deskbar_Widget)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Pub_Configuration =>
        (Label          => Operation_Label (Pub.Configuration_Label),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Pub_Stage =>
        (Label          => Operation_Label (Pub.Stage_Label),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Pub_Publish =>
        (Label          => Operation_Label (Pub.Publish_Label),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Pub_Retirement =>
        (Label          => Operation_Label (Pub.Retirement_Label),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Clipboard_Offer =>
        (Label          => Operation_Label (CCP.Offer_Label),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Clipboard_Paste =>
        (Label          => Operation_Label (CCP.Paste_Label),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (CCP.Maximum_Payload),
         Wipe_Loan      => True),
      Op_Capture_Announce =>
        (Label          => Operation_Label (DC.Announce_Label),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Capture_Frame =>
        (Label          => Operation_Label (DC.Capture_Label),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False)];

   function Badge_Matches_Capture (Raw_Tag : Unsigned_64) return Boolean is
     (Raw_Tag = DC.Authority_Tag);

   procedure Lookup_Op
     (Label : Operation_Label;
      Found : out Boolean;
      Op    : out Op_Kind)
   with
      Global => null,
      Post   => (if Found then Contract (Op).Label = Label);

   procedure Lemma_All_Contracts_Valid_And_Unique
   with
      Ghost,
      Global => null,
      Post   =>
        (for all Op in Op_Kind => Contract_Valid (Contract (Op)))
        and then (for all A in Op_Kind =>
                    (for all B in Op_Kind =>
                       (if A /= B then Contract (A).Label /= Contract (B).Label)))
        and then Badge_Matches_Capture (DC.Authority_Tag)
        and then not Badge_Matches_Capture (0);

end CuBit.Foundation.Contracts.Desktop;
