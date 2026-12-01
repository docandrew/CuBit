-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Outcomes of AML execution, one-for-one with the ACPICA exceptions an AML
-- interpreter raises (ACPICA source/include/acexcep.h), with ACPICA's codes
-- and names. Firmware written and tested against ACPICA, and ASLTS's
-- exception tests, see exactly the code ACPICA would report.
-------------------------------------------------------------------------------
pragma Ada_2022;

package AML.Exceptions with SPARK_Mode, Pure is

    use type Word;

    type Exception_Kind is
        (Ok,

         --  Environmental (AE_CODE_ENVIRONMENTAL, 16#0000#).
         Error,
         No_Memory,
         Not_Found,
         Not_Exist,
         Already_Exists,
         Type_Error,
         Stack_Overflow,
         Not_Implemented,
         Support,
         Limit,
         Time,
         Not_Acquired,
         Already_Acquired,
         Abort_Method,
         No_Handler,
         Access_Denied,
         IO_Error,

         --  Internal to the machine, never reported: a region access found
         --  its provider Busy, so the step waits and is taken up again.
         Region_Busy,

         --  Programmer (AE_CODE_PROGRAMMER, 16#1000#): what LoadTable reports.
         Bad_Character,
         Bad_Pathname,

         --  ACPI tables (AE_CODE_ACPI_TABLES, 16#2000#).
         Bad_Signature,
         Invalid_Table_Length,

         --  AML (AE_CODE_AML, 16#3000#).
         AML_Bad_Opcode,
         AML_No_Operand,
         AML_Operand_Type,
         AML_Operand_Value,
         AML_Uninitialized_Local,
         AML_Uninitialized_Arg,
         AML_Uninitialized_Element,
         AML_Numeric_Overflow,
         AML_Region_Limit,
         AML_Buffer_Limit,
         AML_Package_Limit,
         AML_Divide_By_Zero,
         AML_Bad_Name,
         AML_Name_Not_Found,
         AML_Internal,
         AML_Invalid_Space_ID,
         AML_String_Limit,
         AML_No_Return_Value,
         AML_Method_Limit,
         AML_Not_Owner,
         AML_Mutex_Order,
         AML_Mutex_Not_Acquired,
         AML_Invalid_Resource_Type,
         AML_Invalid_Index,
         AML_Register_Limit,
         AML_No_While,
         AML_Alignment,
         AML_No_Resource_End_Tag,
         AML_Bad_Resource_Value,
         AML_Circular_Reference,
         AML_Bad_Resource_Length,
         AML_Illegal_Address,
         AML_Loop_Timeout,
         AML_Uninitialized_Node,
         AML_Target_Type,
         AML_Protocol,
         AML_Buffer_Length,
         AML_Too_Few_Arguments,
         AML_Too_Many_Arguments);

    subtype Failure is Exception_Kind range Error .. Exception_Kind'Last;

    Environmental_Base : constant Word := 16#0000#;

    --  The code of a status the machine keeps to itself (Region_Busy): in
    --  the environmental range, above any code ACPICA defines there.
    Internal_Code : constant Word := Environmental_Base + 16#FF#;
    Programmer_Base    : constant Word := 16#1000#;
    Tables_Base        : constant Word := 16#2000#;
    AML_Base           : constant Word := 16#3000#;

    type Code_Table is array (Exception_Kind) of Word;

    --  ACPICA's value for each exception.
    Codes : constant Code_Table :=
        [Ok                        => 16#0000#,
         Error                     => Environmental_Base + 16#01#,
         No_Memory                 => Environmental_Base + 16#04#,
         Not_Found                 => Environmental_Base + 16#05#,
         Not_Exist                 => Environmental_Base + 16#06#,
         Already_Exists            => Environmental_Base + 16#07#,
         Type_Error                => Environmental_Base + 16#08#,
         Stack_Overflow            => Environmental_Base + 16#0C#,
         Not_Implemented           => Environmental_Base + 16#0E#,
         Support                   => Environmental_Base + 16#0F#,
         Limit                     => Environmental_Base + 16#10#,
         Time                      => Environmental_Base + 16#11#,
         Not_Acquired              => Environmental_Base + 16#14#,
         Already_Acquired          => Environmental_Base + 16#15#,
         Abort_Method              => Environmental_Base + 16#18#,
         No_Handler                => Environmental_Base + 16#1A#,
         Access_Denied             => Environmental_Base + 16#1D#,
         IO_Error                  => Environmental_Base + 16#1E#,
         Region_Busy               => Internal_Code,
         Bad_Character             => Programmer_Base + 16#02#,
         Bad_Pathname              => Programmer_Base + 16#03#,
         Bad_Signature             => Tables_Base + 16#01#,
         Invalid_Table_Length      => Tables_Base + 16#05#,
         AML_Bad_Opcode            => AML_Base + 16#01#,
         AML_No_Operand            => AML_Base + 16#02#,
         AML_Operand_Type          => AML_Base + 16#03#,
         AML_Operand_Value         => AML_Base + 16#04#,
         AML_Uninitialized_Local   => AML_Base + 16#05#,
         AML_Uninitialized_Arg     => AML_Base + 16#06#,
         AML_Uninitialized_Element => AML_Base + 16#07#,
         AML_Numeric_Overflow      => AML_Base + 16#08#,
         AML_Region_Limit          => AML_Base + 16#09#,
         AML_Buffer_Limit          => AML_Base + 16#0A#,
         AML_Package_Limit         => AML_Base + 16#0B#,
         AML_Divide_By_Zero        => AML_Base + 16#0C#,
         AML_Bad_Name              => AML_Base + 16#0D#,
         AML_Name_Not_Found        => AML_Base + 16#0E#,
         AML_Internal              => AML_Base + 16#0F#,
         AML_Invalid_Space_ID      => AML_Base + 16#10#,
         AML_String_Limit          => AML_Base + 16#11#,
         AML_No_Return_Value       => AML_Base + 16#12#,
         AML_Method_Limit          => AML_Base + 16#13#,
         AML_Not_Owner             => AML_Base + 16#14#,
         AML_Mutex_Order           => AML_Base + 16#15#,
         AML_Mutex_Not_Acquired    => AML_Base + 16#16#,
         AML_Invalid_Resource_Type => AML_Base + 16#17#,
         AML_Invalid_Index         => AML_Base + 16#18#,
         AML_Register_Limit        => AML_Base + 16#19#,
         AML_No_While              => AML_Base + 16#1A#,
         AML_Alignment             => AML_Base + 16#1B#,
         AML_No_Resource_End_Tag   => AML_Base + 16#1C#,
         AML_Bad_Resource_Value    => AML_Base + 16#1D#,
         AML_Circular_Reference    => AML_Base + 16#1E#,
         AML_Bad_Resource_Length   => AML_Base + 16#1F#,
         AML_Illegal_Address       => AML_Base + 16#20#,
         AML_Loop_Timeout          => AML_Base + 16#21#,
         AML_Uninitialized_Node    => AML_Base + 16#22#,
         AML_Target_Type           => AML_Base + 16#23#,
         AML_Protocol              => AML_Base + 16#24#,
         AML_Buffer_Length         => AML_Base + 16#25#,
         AML_Too_Few_Arguments     => AML_Base + 16#26#,
         AML_Too_Many_Arguments    => AML_Base + 16#27#];

    function Code (Item : Exception_Kind) return Word is
        (Codes (Item));

    --  ACPICA's name for an exception, as AcpiFormatException gives it.
    function Name (Item : Exception_Kind) return String is
        (case Item is
            when Ok                        => "AE_OK",
            when Error                     => "AE_ERROR",
            when No_Memory                 => "AE_NO_MEMORY",
            when Not_Found                 => "AE_NOT_FOUND",
            when Not_Exist                 => "AE_NOT_EXIST",
            when Already_Exists            => "AE_ALREADY_EXISTS",
            when Type_Error                => "AE_TYPE",
            when Stack_Overflow            => "AE_STACK_OVERFLOW",
            when Not_Implemented           => "AE_NOT_IMPLEMENTED",
            when Support                   => "AE_SUPPORT",
            when Limit                     => "AE_LIMIT",
            when Time                      => "AE_TIME",
            when Not_Acquired              => "AE_NOT_ACQUIRED",
            when Already_Acquired          => "AE_ALREADY_ACQUIRED",
            when Abort_Method              => "AE_ABORT_METHOD",
            when No_Handler                => "AE_NO_HANDLER",
            when Access_Denied             => "AE_ACCESS",
            when IO_Error                  => "AE_IO_ERROR",
            when Region_Busy               => "AE_CUBIT_REGION_BUSY",
            when Bad_Character             => "AE_BAD_CHARACTER",
            when Bad_Pathname              => "AE_BAD_PATHNAME",
            when Bad_Signature             => "AE_BAD_SIGNATURE",
            when Invalid_Table_Length      => "AE_INVALID_TABLE_LENGTH",
            when AML_Bad_Opcode            => "AE_AML_BAD_OPCODE",
            when AML_No_Operand            => "AE_AML_NO_OPERAND",
            when AML_Operand_Type          => "AE_AML_OPERAND_TYPE",
            when AML_Operand_Value         => "AE_AML_OPERAND_VALUE",
            when AML_Uninitialized_Local   => "AE_AML_UNINITIALIZED_LOCAL",
            when AML_Uninitialized_Arg     => "AE_AML_UNINITIALIZED_ARG",
            when AML_Uninitialized_Element => "AE_AML_UNINITIALIZED_ELEMENT",
            when AML_Numeric_Overflow      => "AE_AML_NUMERIC_OVERFLOW",
            when AML_Region_Limit          => "AE_AML_REGION_LIMIT",
            when AML_Buffer_Limit          => "AE_AML_BUFFER_LIMIT",
            when AML_Package_Limit         => "AE_AML_PACKAGE_LIMIT",
            when AML_Divide_By_Zero        => "AE_AML_DIVIDE_BY_ZERO",
            when AML_Bad_Name              => "AE_AML_BAD_NAME",
            when AML_Name_Not_Found        => "AE_AML_NAME_NOT_FOUND",
            when AML_Internal              => "AE_AML_INTERNAL",
            when AML_Invalid_Space_ID      => "AE_AML_INVALID_SPACE_ID",
            when AML_String_Limit          => "AE_AML_STRING_LIMIT",
            when AML_No_Return_Value       => "AE_AML_NO_RETURN_VALUE",
            when AML_Method_Limit          => "AE_AML_METHOD_LIMIT",
            when AML_Not_Owner             => "AE_AML_NOT_OWNER",
            when AML_Mutex_Order           => "AE_AML_MUTEX_ORDER",
            when AML_Mutex_Not_Acquired    => "AE_AML_MUTEX_NOT_ACQUIRED",
            when AML_Invalid_Resource_Type => "AE_AML_INVALID_RESOURCE_TYPE",
            when AML_Invalid_Index         => "AE_AML_INVALID_INDEX",
            when AML_Register_Limit        => "AE_AML_REGISTER_LIMIT",
            when AML_No_While              => "AE_AML_NO_WHILE",
            when AML_Alignment             => "AE_AML_ALIGNMENT",
            when AML_No_Resource_End_Tag   => "AE_AML_NO_RESOURCE_END_TAG",
            when AML_Bad_Resource_Value    => "AE_AML_BAD_RESOURCE_VALUE",
            when AML_Circular_Reference    => "AE_AML_CIRCULAR_REFERENCE",
            when AML_Bad_Resource_Length   => "AE_AML_BAD_RESOURCE_LENGTH",
            when AML_Illegal_Address       => "AE_AML_ILLEGAL_ADDRESS",
            when AML_Loop_Timeout          => "AE_AML_LOOP_TIMEOUT",
            when AML_Uninitialized_Node    => "AE_AML_UNINITIALIZED_NODE",
            when AML_Target_Type           => "AE_AML_TARGET_TYPE",
            when AML_Protocol              => "AE_AML_PROTOCOL",
            when AML_Buffer_Length         => "AE_AML_BUFFER_LENGTH",
            when AML_Too_Few_Arguments     => "AE_AML_TOO_FEW_ARGUMENTS",
            when AML_Too_Many_Arguments    => "AE_AML_TOO_MANY_ARGUMENTS");

    --  The exception whose code is Value; a code this interpreter does not
    --  raise (a handler may return any) is Error.
    function From_Code (Value : Word) return Exception_Kind
        with Post => (if Value = 0 then From_Code'Result = Ok);

end AML.Exceptions;
