------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for mixer.svc
--  (CuBit.Audio_Control, mixer stream ops, and Bluetooth A2DP sink attach).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Audio_Control;
with CuBit.Bluetooth_Protocol;

package CuBit.Foundation.Contracts.Mixer with
   SPARK_Mode => On
is
   package AC renames CuBit.Audio_Control;
   package BP renames CuBit.Bluetooth_Protocol;

   Op_Audio_Open_Label     : constant Operation_Label := 16#0500#;
   Op_Audio_Close_Label    : constant Operation_Label := 16#0501#;
   Op_Audio_Set_Vol_Label  : constant Operation_Label := 16#0502#;
   Op_Audio_Get_Vol_Label  : constant Operation_Label := 16#0503#;
   Op_Audio_Set_Pan_Label  : constant Operation_Label := 16#0504#;
   Op_Audio_Set_Fmt_Label  : constant Operation_Label := 16#0505#;
   Op_Audio_Wake_Label     : constant Operation_Label := 16#0506#;
   Op_Audio_Playback_Label : constant Operation_Label := 16#0509#;

   type Op_Kind is
     (Op_Audio_Open,
      Op_Audio_Close,
      Op_Audio_Set_Vol,
      Op_Audio_Get_Vol,
      Op_Audio_Set_Pan,
      Op_Audio_Set_Fmt,
      Op_Audio_Wake,
      Op_Get_Master_State,
      Op_Set_Master_State,
      Op_Audio_Playback,
      Op_Set_Output,
      Op_Attach_BT_Sink,
      Op_Detach_BT_Sink);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Audio_Open =>
        (Label          => Op_Audio_Open_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Audio_Close =>
        (Label          => Op_Audio_Close_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Audio_Set_Vol =>
        (Label          => Op_Audio_Set_Vol_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Audio_Get_Vol =>
        (Label          => Op_Audio_Get_Vol_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Audio_Set_Pan =>
        (Label          => Op_Audio_Set_Pan_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Audio_Set_Fmt =>
        (Label          => Op_Audio_Set_Fmt_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Audio_Wake =>
        (Label          => Op_Audio_Wake_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Get_Master_State =>
        (Label          => Operation_Label (AC.Get_State),
         Required_Auth  => Auth_Admin,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Master_State =>
        (Label          => Operation_Label (AC.Set_State),
         Required_Auth  => Auth_Admin,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Audio_Playback =>
        (Label          => Op_Audio_Playback_Label,
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Output =>
        (Label          => Operation_Label (AC.Set_Output),
         Required_Auth  => Auth_Admin,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Attach_BT_Sink =>
        (Label          => Operation_Label (BP.Op_Mixer_Attach_BT_Sink),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Detach_BT_Sink =>
        (Label          => Operation_Label (BP.Op_Mixer_Detach_BT_Sink),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False)];

   function Badge_Matches_Level
     (Raw_Tag  : Unsigned_64;
      Required : Authority_Level) return Boolean is
     (case Required is
         when Auth_Any        => Raw_Tag /= 0,
         when Auth_Client     =>
           Raw_Tag = AC.Playback_Authority_Tag or else Raw_Tag = AC.Capture_Authority_Tag,
         when Auth_Admin      => Raw_Tag = AC.Authority_Tag,
         when Auth_System_TCB => Raw_Tag = BP.BT_Sink_Authority_Tag,
         when Auth_Observer | Auth_Builder | Auth_Login_Helper | Auth_Policy => False);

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
        and then not Badge_Matches_Level (0, Auth_Any)
        and then not Badge_Matches_Level (AC.Playback_Authority_Tag, Auth_Admin)
        and then Badge_Matches_Level (AC.Authority_Tag, Auth_Admin)
        and then Badge_Matches_Level (BP.BT_Sink_Authority_Tag, Auth_System_TCB);

end CuBit.Foundation.Contracts.Mixer;
