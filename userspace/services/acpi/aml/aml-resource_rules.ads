-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Resource descriptor rules (ACPI 6.5, 6.4): which descriptor types exist
-- and the lengths each may have, as ACPICA's AcpiUtValidateResource checks
-- them (AcpiGbl_ResourceTypes and AcpiGbl_ResourceAmlSizes).
-------------------------------------------------------------------------------
pragma Ada_2022;

package AML.Resource_Rules with SPARK_Mode, Pure is

    Small_Header : constant := 1;
    Large_Header : constant := 3;
    End_Tag_Size : constant := 2;

    --  A large descriptor needs this many bytes before its length is read
    --  (ACPICA reads a SerialBus descriptor's type at offset 5).
    Serial_Type_Offset : constant := 5;
    Large_Window       : constant := Serial_Type_Offset + 1;

    Large_Bit         : constant Byte := 16#80#;
    Large_Name_Mask   : constant Byte := 16#7F#;
    Small_Length_Mask : constant Byte := 16#07#;
    Small_Name_Shift  : constant := 3;

    Serial_First_Type : constant Byte := 1;
    Serial_Last_Type  : constant Byte := 4;

    subtype Small_Name     is Natural range 0 .. 15;
    subtype Large_Name     is Natural range 0 .. 127;
    subtype Payload_Length is Natural range 0 .. 65_535;

    --  How a descriptor's stated length is checked: Reserved types do not
    --  exist; Optional_Last allows the last byte to be left out.
    type Length_Policy is (Reserved, Exact, Minimum, Optional_Last);

    type Rule is record
        Policy : Length_Policy  := Reserved;
        Size   : Payload_Length := 0;
    end record;

    End_Tag_Name : constant Small_Name := 15;
    Serial_Name  : constant Large_Name := 14;

    Small_Rules : constant array (Small_Name) of Rule :=
        [4      => (Optional_Last, 3),   --  IRQ
         5      => (Exact, 2),           --  DMA
         6      => (Optional_Last, 1),   --  StartDependentFn
         7      => (Exact, 0),           --  EndDependentFn
         8      => (Exact, 7),           --  IO
         9      => (Exact, 3),           --  FixedIO
         10     => (Exact, 5),           --  FixedDMA
         14     => (Minimum, 0),         --  VendorShort
         15     => (Exact, 1),           --  EndTag
         others => (Reserved, 0)];

    Large_Rules : constant array (Large_Name) of Rule :=
        [1      => (Exact, 9),           --  Memory24
         2      => (Exact, 12),          --  GenericRegister
         4      => (Minimum, 0),         --  VendorLong
         5      => (Exact, 17),          --  Memory32
         6      => (Exact, 9),           --  Memory32Fixed
         7      => (Minimum, 23),        --  DWordSpace
         8      => (Minimum, 13),        --  WordSpace
         9      => (Minimum, 6),         --  Interrupt
         10     => (Minimum, 43),        --  QWordSpace
         11     => (Exact, 53),          --  ExtendedSpace
         12     => (Minimum, 20),        --  GpioInt/GpioIo
         13     => (Minimum, 15),        --  PinFunction
         14     => (Minimum, 9),         --  SerialBus
         15     => (Minimum, 17),        --  PinConfig
         16     => (Minimum, 11),        --  PinGroup
         17     => (Minimum, 14),        --  PinGroupFunction
         18     => (Minimum, 17),        --  PinGroupConfig
         19     => (Minimum, 9),         --  ClockInput
         others => (Reserved, 0)];

    function Length_Valid (Item : Rule; Size : Payload_Length) return Boolean is
        (case Item.Policy is
            when Reserved      => False,
            when Exact         => Size = Item.Size,
            when Minimum       => Size >= Item.Size,
            when Optional_Last => Size = Item.Size or else Size + 1 = Item.Size);

end AML.Resource_Rules;
