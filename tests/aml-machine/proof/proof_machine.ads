-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The proof instance of the AML machine, at unknown stack depths.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma SPARK_Mode;

with AML.Core.Machine;
with Proof_Core;
with Proof_Sizes;

package Proof_Machine is new Proof_Core.Machine
    (Pending_Depth => Proof_Sizes.Pending_Depth,
     Block_Depth   => Proof_Sizes.Block_Depth,
     Call_Depth    => Proof_Sizes.Call_Depth,
     Notice_Depth  => Proof_Sizes.Notice_Depth,
     Executions    => Proof_Sizes.Executions,
     Global_Lock   => Proof_Sizes.Global_Lock,
     Has_Handler   => Proof_Sizes.Has_Handler,
     Read_Timer    => Proof_Sizes.Timer,
     Read_Region   => Proof_Sizes.Read_Region,
     Write_Region  => Proof_Sizes.Write_Region,
     Debug_Output  => Proof_Sizes.Debug_Output,
     Report_Fatal       => Proof_Sizes.Report_Fatal,
     Supports_Interface => Proof_Sizes.Supports_Interface);
