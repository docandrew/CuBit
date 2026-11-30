-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The proof instance of the AML core, at unknown capacities.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma SPARK_Mode;

with AML.Core;
with Proof_Sizes;

package Proof_Core is new AML.Core
    (Object_Count     => Proof_Sizes.Objects,
     Node_Count       => Proof_Sizes.Nodes,
     Byte_Granules    => Proof_Sizes.Byte_Granules,
     Element_Granules => Proof_Sizes.Element_Granules,
     Code_Bytes       => Proof_Sizes.Code_Bytes);
