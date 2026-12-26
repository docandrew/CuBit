------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for acpi.svc
--  (CuBit.Power_Event_Exchange, CuBit.ACPI_Devices, ACPI_Power_Watch_Protocol).
--
--  @description
--  Note: ACPI_Power_Observation_Protocol.Read_Metrics_Label = 0 is handled
--  explicitly by CuBit.ACPI.Client.Read_Metrics_Page because Operation_Contract
--  requires non-zero labels (Contract_Valid).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Power_Event_Exchange;
with CuBit.ACPI_Devices;
with ACPI_Power_Watch_Protocol;
with ACPI_Protocol;

package CuBit.Foundation.Contracts.ACPI with
   Pure,
   SPARK_Mode => On
is
   package PE renames CuBit.Power_Event_Exchange;
   package DV renames CuBit.ACPI_Devices;
   package PW renames ACPI_Power_Watch_Protocol;
   package AP renames ACPI_Protocol;

   type Op_Kind is
     (Op_Button_Watch,
      Op_Prepare_To_Sleep,
      Op_Enter_Sleep_State,
      Op_Power_Watch,
      Op_Devices_Subscribe,
      Op_Devices_Setup_Status,
      Op_Devices_Read_GPIO,
      Op_Devices_Release_GPIO,
      Op_Devices_Read_HID_Offer,
      Op_Devices_Read_Host_Bridge);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Button_Watch =>
        (Label          => Operation_Label (PE.Button_Watch),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Prepare_To_Sleep =>
        (Label          => Operation_Label (PE.Prepare_To_Sleep),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Enter_Sleep_State =>
        (Label          => Operation_Label (PE.Enter_Sleep_State),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Power_Watch =>
        (Label          => Operation_Label (PW.Watch),
         Required_Auth  => Auth_Observer,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Devices_Subscribe =>
        (Label          => Operation_Label (DV.Subscribe),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Devices_Setup_Status =>
        (Label          => Operation_Label (DV.Setup_Status),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Devices_Read_GPIO =>
        (Label          => Operation_Label (DV.Read_GPIO),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Devices_Release_GPIO =>
        (Label          => Operation_Label (DV.Release_GPIO),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Devices_Read_HID_Offer =>
        (Label          => Operation_Label (DV.Read_HID_Offer),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Devices_Read_Host_Bridge =>
        (Label          => Operation_Label (DV.Read_Host_Bridge),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (DV.Max_Bridge_Bytes),
         Wipe_Loan      => False)];

   function Badge_Matches_Level
     (Raw_Tag  : Unsigned_64;
      Required : Authority_Level) return Boolean is
     (case Required is
         when Auth_Any        => True,
         when Auth_Observer   => Raw_Tag = Unsigned_64 (AP.Observer_Tag),
         when Auth_System_TCB =>
           Raw_Tag = PE.Authority_Tag or else Raw_Tag = DV.Authority_Tag,
         when Auth_Client | Auth_Admin | Auth_Builder | Auth_Login_Helper | Auth_Policy =>
           False);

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
        and then Badge_Matches_Level (Unsigned_64 (AP.Observer_Tag), Auth_Observer)
        and then not Badge_Matches_Level (Unsigned_64 (AP.Observer_Tag), Auth_System_TCB)
        and then Badge_Matches_Level (PE.Authority_Tag, Auth_System_TCB)
        and then Badge_Matches_Level (DV.Authority_Tag, Auth_System_TCB);

end CuBit.Foundation.Contracts.ACPI;
