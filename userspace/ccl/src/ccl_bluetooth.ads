------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Platform bridge for bluetooth.* (CCL.Interfaces.Bluetooth).
------------------------------------------------------------------------------
with CCL.Interfaces.Bluetooth;
with CuBit.Failures;

package CCL_Bluetooth is
   function Available return Boolean;

   procedure Read_Devices
     (Devices : out CCL.Interfaces.Bluetooth.Device_Array;
      Count   : out CCL.Interfaces.Bluetooth.Device_Count;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Read_Beacons
     (Filter_Company : Boolean;
      Company_ID     : Natural;
      Beacons        : out CCL.Interfaces.Bluetooth.Beacon_Array;
      Count          : out CCL.Interfaces.Bluetooth.Beacon_Count;
      Success        : out Boolean;
      Why            : out CuBit.Failures.Failure);

   procedure Start_Scan
     (Success : out Boolean;
      Why     : out CuBit.Failures.Failure);
end CCL_Bluetooth;
