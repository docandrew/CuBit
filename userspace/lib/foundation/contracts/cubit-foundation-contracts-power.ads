------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for power.svc
--  (CuBit.Power_Requests, CuBit.Power_Sources, CuBit.CPU_Power).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Power_Requests;
with CuBit.Power_Sources;
with CuBit.CPU_Power;

package CuBit.Foundation.Contracts.Power with
   Pure,
   SPARK_Mode => On
is
   package PR renames CuBit.Power_Requests;
   package PS renames CuBit.Power_Sources;
   package CP renames CuBit.CPU_Power;

   type Op_Kind is
     (Op_Shutdown_Request,
      Op_Shutdown_Status,
      Op_Sources_Summary,
      Op_Sources_Read,
      Op_CPU_Set_Profile,
      Op_CPU_Get_Performance,
      Op_CPU_Reload_Policy);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Shutdown_Request =>
        (Label          => Operation_Label (PR.Request_Label),
         Required_Auth  => Auth_Admin,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Shutdown_Status =>
        (Label          => Operation_Label (PR.Status_Label),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Sources_Summary =>
        (Label          => Operation_Label (PS.Summary_Label),
         Required_Auth  => Auth_Observer,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Sources_Read =>
        (Label          => Operation_Label (PS.Source_Label),
         Required_Auth  => Auth_Observer,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_CPU_Set_Profile =>
        (Label          => Operation_Label (CP.Set_Profile_Label),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_CPU_Get_Performance =>
        (Label          => Operation_Label (CP.Get_Performance_Label),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_CPU_Reload_Policy =>
        (Label          => Operation_Label (CP.Reload_Policy_Label),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False)];

   function Badge_Matches_Level
     (Raw_Tag  : Unsigned_64;
      Required : Authority_Level) return Boolean is
     (case Required is
         when Auth_Any        => True,
         when Auth_Observer   => Raw_Tag = PS.Observer_Tag,
         when Auth_Client     =>
           Raw_Tag = CP.Profile_Tag
           or else Raw_Tag = PR.Desktop_Tag
           or else Raw_Tag = PR.Console_Tag,
         when Auth_Admin      =>
           Raw_Tag = PR.Desktop_Tag or else Raw_Tag = PR.Console_Tag,
         when Auth_System_TCB => Raw_Tag = PR.Desktop_Tag,
         when Auth_Builder | Auth_Login_Helper | Auth_Policy => False);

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
        and then Badge_Matches_Level (PS.Observer_Tag, Auth_Observer)
        and then not Badge_Matches_Level (PS.Observer_Tag, Auth_Admin)
        and then Badge_Matches_Level (PR.Desktop_Tag, Auth_Admin);

end CuBit.Foundation.Contracts.Power;
