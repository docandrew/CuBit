--  Linux preview stand-in for bluetooth.* (no bluetooth.svc on host Linux).
package body CCL_Bluetooth is
   function Available return Boolean is (False);

   procedure Read_Devices
     (Devices : out CCL.Interfaces.Bluetooth.Device_Array;
      Count   : out CCL.Interfaces.Bluetooth.Device_Count;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure) is
   begin
      Devices := [others => (others => <>)];
      Count := 0;
      Success := False;
      Why := CuBit.Failures.Failed
        (CuBit.Failures.Unavailable, "bluetooth: the Linux preview has no bluetooth.svc");
   end Read_Devices;

   procedure Read_Beacons
     (Filter_Company : Boolean;
      Company_ID     : Natural;
      Beacons        : out CCL.Interfaces.Bluetooth.Beacon_Array;
      Count          : out CCL.Interfaces.Bluetooth.Beacon_Count;
      Success        : out Boolean;
      Why            : out CuBit.Failures.Failure)
   is
      pragma Unreferenced (Filter_Company, Company_ID);
   begin
      Beacons := [others => (others => <>)];
      Count := 0;
      Success := False;
      Why := CuBit.Failures.Failed
        (CuBit.Failures.Unavailable, "bluetooth: the Linux preview has no bluetooth.svc");
   end Read_Beacons;

   procedure Start_Scan
     (Success : out Boolean;
      Why     : out CuBit.Failures.Failure) is
   begin
      Success := False;
      Why := CuBit.Failures.Failed
        (CuBit.Failures.Unavailable, "bluetooth: the Linux preview has no bluetooth.svc");
   end Start_Scan;
end CCL_Bluetooth;
