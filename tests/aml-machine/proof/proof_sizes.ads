-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Capacities for the proof instance of the AML core. They are imported,
-- so the prover knows only their ranges: proving the instance proves the
-- core for every capacity a service could choose.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML;

package Proof_Sizes with SPARK_Mode is

    Objects : constant AML.Object_Capacity
        with Import, Convention => C, External_Name => "proof_sizes_objects";

    Nodes : constant AML.Node_Capacity
        with Import, Convention => C, External_Name => "proof_sizes_nodes";

    Byte_Granules : constant AML.Granule_Capacity
        with Import, Convention => C, External_Name => "proof_sizes_byte_granules";

    Element_Granules : constant AML.Granule_Capacity
        with Import, Convention => C, External_Name => "proof_sizes_element_granules";

    Code_Bytes : constant AML.Code_Capacity
        with Import, Convention => C, External_Name => "proof_sizes_code_bytes";

    Pending_Depth : constant Positive
        with Import, Convention => C, External_Name => "proof_sizes_pending_depth";

    Block_Depth : constant Positive
        with Import, Convention => C, External_Name => "proof_sizes_block_depth";

    Call_Depth : constant Positive
        with Import, Convention => C, External_Name => "proof_sizes_call_depth";

    function Timer return AML.Word
        with Import, Convention => C, External_Name => "proof_sizes_timer", Global => null;

end Proof_Sizes;
