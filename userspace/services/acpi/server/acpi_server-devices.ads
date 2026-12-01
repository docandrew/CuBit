-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's device table: every Device, Processor and Thermal zone in the
-- namespace with its identification (_HID, _CID, _UID, _ADR) and status
-- (_STA), built after startup and found by ID.
--
-- @description
-- IDs are kept as text, as ACPICA gives them (AcpiUtExecute_HID/_CID/_UID):
-- an EISA ID integer as its seven characters ("PNP0C09"), an integer _UID
-- in decimal, a string as it is (up to Max_Id characters; a longer one is
-- cut and marked). _STA absent is 16#0F# (present, enabled, shown,
-- functioning); one that fails is 0. A data object is read where it
-- stands; a method is an ordinary execution (Setup_Work), so the build can
-- wait like the startup walk. Advance is the service loop's.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Executions;

package ACPI_Server.Devices
    with SPARK_Mode,
         Abstract_State => Device_State,   --  the table, and the build's place
         Initializes    => Device_State
is

    Max_Devices : constant := 1_024;
    Max_Id      : constant := 16;   --  ACPI IDs: 7 (EISA), 8 (ACPI), more for PCI-style
    Max_Cids    : constant := 4;

    subtype Id_Length is Natural range 0 .. Max_Id;

    type Id_Text is record
        Length : Id_Length := 0;
        Text   : String (1 .. Max_Id) := [others => ' '];
        Cut    : Boolean := False;   --  the ID was longer than Max_Id
    end record;

    No_Id : constant Id_Text := (Length => 0, Text => [others => ' '], Cut => False);

    function Image (Item : Id_Text) return String is
        (Item.Text (1 .. Item.Length));

    subtype Cid_Count is Natural range 0 .. Max_Cids;

    type Cid_List is array (1 .. Max_Cids) of Id_Text;

    type Device is record
        Node       : Core.Node_Index := Core.No_Node;
        Generation : AML.Word := 0;
        Kind       : AML.Value_Kind := AML.Device_Kind;
        Hid        : Id_Text := No_Id;
        Cids       : Cid_List := [others => No_Id];
        Cid_Total  : Cid_Count := 0;
        Uid        : Id_Text := No_Id;
        Has_Adr    : Boolean := False;
        Adr        : AML.Word := 0;
        Status     : AML.Word := 0;
    end record;

    subtype Device_Count is Natural range 0 .. Max_Devices;
    subtype Device_Index is Positive range 1 .. Max_Devices;

    --  Builds the table (again, from the start, when called after it was
    --  built: a Bus Check refreshes it).
    procedure Rebuild
        with Global => (In_Out => Device_State);

    procedure Advance (Finished : out Boolean)
        with Global => (In_Out => (Device_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    function Built return Boolean
        with Global => (Input => Device_State);

    function Count return Device_Count
        with Global => (Input => Device_State);

    function Get (Index : Device_Index) return Device
        with Global => (Input => Device_State),
             Pre    => Index <= Count;

    --  Whether a device has Id as its _HID or one of its _CIDs.
    function Has (Item : Device; Id : String) return Boolean is
        (Image (Item.Hid) = Id or else (for some I in 1 .. Item.Cid_Total => Image (Item.Cids (I)) = Id));

    --  Whether the table ran out of room (devices past Max_Devices are not in it).
    function Overflowed return Boolean
        with Global => (Input => Device_State);

end ACPI_Server.Devices;
