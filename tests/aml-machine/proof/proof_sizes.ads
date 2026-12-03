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

with ACPI_FADT.Transactions;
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

    Notice_Depth : constant Positive
        with Import, Convention => C, External_Name => "proof_sizes_notice_depth";

    Executions : constant AML.Execution_Id
        with Import, Convention => C, External_Name => "proof_sizes_executions";

    --  The platform the FACS Global Lock lives in: taking and releasing it
    --  changes it, which the machine must not treat as doing nothing.
    Platform : Integer
        with Import, Convention => C, External_Name => "proof_sizes_platform", Volatile, Async_Writers,
             Async_Readers, Effective_Reads, Effective_Writes;

    procedure Global_Lock (Take : Boolean; Outcome : out AML.Region_Outcome)
        with Import, Convention => C, External_Name => "proof_sizes_global_lock",
             Global => (In_Out => Platform), Always_Terminates;

    function Timer return AML.Word
        with Import, Convention => C, External_Name => "proof_sizes_timer", Global => null;

    function Has_Handler (Space : AML.Byte) return Boolean
        with Import, Convention => C, External_Name => "proof_sizes_has_handler", Global => null;

    procedure Read_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Outcome : out AML.Region_Outcome)
        with Import, Convention => C, External_Name => "proof_sizes_read_region", Global => null,
             Always_Terminates;

    procedure Write_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Outcome : out AML.Region_Outcome)
        with Import, Convention => C, External_Name => "proof_sizes_write_region", Global => null,
             Always_Terminates;

    procedure Debug_Output (Text : String)
        with Import, Convention => C, External_Name => "proof_sizes_debug_output", Global => null,
             Always_Terminates;

    procedure Report_Fatal (Kind : AML.Byte; Code : AML.Word; Argument : AML.Word)
        with Import, Convention => C, External_Name => "proof_sizes_report_fatal", Global => null,
             Always_Terminates;

    function Supports_Interface (Name : String) return Boolean
        with Import, Convention => C, External_Name => "proof_sizes_supports_interface", Global => null;

end Proof_Sizes;
