------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for display.svc
--  (CuBit.Display_Protocol, Display_Pool_Protocol, Display_Plane_Protocol,
--  Output_Discovery, Output_Modes).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Display_Protocol;
with CuBit.Display_Pool_Protocol;
with CuBit.Display_Plane_Protocol;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;

package CuBit.Foundation.Contracts.Display with
   SPARK_Mode => On
is
   package DSP renames CuBit.Display_Protocol;
   package DPP renames CuBit.Display_Pool_Protocol;
   package PPL renames CuBit.Display_Plane_Protocol;
   package OD  renames CuBit.Output_Discovery;
   package OM  renames CuBit.Output_Modes;

   type Op_Kind is
     (Op_Get_Information,
      Op_Attach_Buffer,
      Op_Present_Rectangle,
      Op_Clear,
      Op_Get_Status,
      Op_Acquire_Display,
      Op_Release_Display,
      Op_Map_Backbuffer,
      Op_Present_Immediate_Rectangle,
      Op_Present_Region,
      Op_Present_Immediate_Region,
      Op_Open_Presentation_Session,
      Op_Submit_Frame,
      Op_Get_Catalog,
      Op_Get_Description,
      Op_Pool_Attach_Buffer,
      Op_Pool_Open_Session,
      Op_Pool_Submit_Frame,
      Op_Pool_Lend_Buffer,
      Op_Pool_Get_Scanout_Token,
      Op_Mode_Watch,
      Op_Mode_Set,
      Op_Mode_List,
      Op_Mode_Identify,
      Op_Mode_Set_Power,
      Op_Plane_Query_Output,
      Op_Plane_Create_Request,
      Op_Plane_Destroy_Request,
      Op_Plane_Set_Cursor_Image,
      Op_Plane_Set_Anchor,
      Op_Plane_Move_Request,
      Op_Plane_Set_Visibility,
      Op_Plane_Set_Priority,
      Op_Plane_Place_Output,
      Op_Plane_Get_Plan,
      Op_Plane_Submit_Plan_Frame);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Get_Information =>
        (Label          => Operation_Label (DSP.Code (DSP.Get_Information)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Attach_Buffer =>
        (Label          => Operation_Label (DSP.Code (DSP.Attach_Buffer)),
         Required_Auth  => Auth_Client,
         Loan           => Read_Only,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Present_Rectangle =>
        (Label          => Operation_Label (DSP.Code (DSP.Present_Rectangle)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Clear =>
        (Label          => Operation_Label (DSP.Code (DSP.Clear)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Get_Status =>
        (Label          => Operation_Label (DSP.Code (DSP.Get_Status)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Acquire_Display =>
        (Label          => Operation_Label (DSP.Code (DSP.Acquire_Display)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Release_Display =>
        (Label          => Operation_Label (DSP.Code (DSP.Release_Display)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Map_Backbuffer =>
        (Label          => Operation_Label (DSP.Code (DSP.Map_Backbuffer)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Present_Immediate_Rectangle =>
        (Label          => Operation_Label (DSP.Code (DSP.Present_Immediate_Rectangle)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Present_Region =>
        (Label          => Operation_Label (DSP.Code (DSP.Present_Region)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Present_Immediate_Region =>
        (Label          => Operation_Label (DSP.Code (DSP.Present_Immediate_Region)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Open_Presentation_Session =>
        (Label          => Operation_Label (DSP.Code (DSP.Open_Presentation_Session)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Submit_Frame =>
        (Label          => Operation_Label (DSP.Code (DSP.Submit_Frame)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Get_Catalog =>
        (Label          => Operation_Label (OD.Code (OD.Display_Broker, OD.Get_Catalog)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Get_Description =>
        (Label          => Operation_Label (OD.Code (OD.Display_Broker, OD.Get_Description)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Pool_Attach_Buffer =>
        (Label          => Operation_Label (DPP.Attach_Buffer),
         Required_Auth  => Auth_Client,
         Loan           => Read_Only,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Pool_Open_Session =>
        (Label          => Operation_Label (DPP.Open_Session),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Pool_Submit_Frame =>
        (Label          => Operation_Label (DPP.Submit_Frame),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Pool_Lend_Buffer =>
        (Label          => Operation_Label (DPP.Lend_Buffer),
         Required_Auth  => Auth_Client,
         Loan           => Read_Only,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Pool_Get_Scanout_Token =>
        (Label          => Operation_Label (DPP.Get_Scanout_Token),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Mode_Watch =>
        (Label          => Operation_Label (OM.Code (OD.Display_Broker, OM.Watch)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Mode_Set =>
        (Label          => Operation_Label (OM.Code (OD.Display_Broker, OM.Set_Mode)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Mode_List =>
        (Label          => Operation_Label (OM.Code (OD.Display_Broker, OM.List_Mode)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Mode_Identify =>
        (Label          => Operation_Label (OM.Code (OD.Display_Broker, OM.Identify)),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Mode_Set_Power =>
        (Label          => Operation_Label (OM.Code (OD.Display_Broker, OM.Set_Power)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Query_Output =>
        (Label          => Operation_Label (PPL.Code (PPL.Query_Output)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Create_Request =>
        (Label          => Operation_Label (PPL.Code (PPL.Create_Request)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Destroy_Request =>
        (Label          => Operation_Label (PPL.Code (PPL.Destroy_Request)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Set_Cursor_Image =>
        (Label          => Operation_Label (PPL.Code (PPL.Set_Cursor_Image)),
         Required_Auth  => Auth_Client,
         Loan           => Read_Only,
         Min_Loan_Bytes => 4,
         Wipe_Loan      => False),
      Op_Plane_Set_Anchor =>
        (Label          => Operation_Label (PPL.Code (PPL.Set_Anchor)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Move_Request =>
        (Label          => Operation_Label (PPL.Code (PPL.Move_Request)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Set_Visibility =>
        (Label          => Operation_Label (PPL.Code (PPL.Set_Visibility)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Set_Priority =>
        (Label          => Operation_Label (PPL.Code (PPL.Set_Priority)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Place_Output =>
        (Label          => Operation_Label (PPL.Code (PPL.Place_Output)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Get_Plan =>
        (Label          => Operation_Label (PPL.Code (PPL.Get_Plan)),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Plane_Submit_Plan_Frame =>
        (Label          => Operation_Label (PPL.Submit_Plan_Frame),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False)];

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
                       (if A /= B then Contract (A).Label /= Contract (B).Label)));

end CuBit.Foundation.Contracts.Display;
