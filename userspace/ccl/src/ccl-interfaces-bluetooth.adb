------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CCL.Host_Values;
with CCL.Language;
with CCL.Objects.Catalog;
with CCL.Types;
with CCL.VM;

package body CCL.Interfaces.Bluetooth with SPARK_Mode is
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Language.Analysis_Status;
   use type CCL.Types.List_Result;
   use type CCL.Objects.Catalog.Publication_Result;
   use type CCL.Objects.Build_Result;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean) is
      Checked     : CCL.Language.Analysis_Result;
      Types       : CCL.Types.Registry;
      Dev_Type    : CCL.Types.Type_Reference;
      Devs_Type   : CCL.Types.Type_Reference;
      Beacon_Type : CCL.Types.Type_Reference;
      Beacons_T   : CCL.Types.Type_Reference;
      Listed      : CCL.Types.List_Result;
   begin
      Bound := (others => <>);
      CCL.Language.Analyze (TYPE_SOURCE & "0", Checked);
      Accepted := CCL.Language.Analysis_Status_Of (Checked) = CCL.Language.Analysis_Succeeded;
      if not Accepted then return; end if;
      Types := CCL.Language.Analysis_Types (Checked);
      Dev_Type := CCL.Types.Find (Types, CCL.Types.Named ("Bluetooth_Device"));
      Beacon_Type := CCL.Types.Find (Types, CCL.Types.Named ("Bluetooth_Beacon"));
      CCL.Types.Specialize_List (Types, Dev_Type, Devs_Type, Listed);
      Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      if Accepted then
         CCL.Types.Specialize_List (Types, Beacon_Type, Beacons_T, Listed);
         Accepted := Listed in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized;
      end if;
      if Accepted then CCL.Objects.Bind (Types, Dev_Type, DEVICE_KEY, Bound.Device, Accepted); end if;
      if Accepted then CCL.Objects.Bind (Types, Devs_Type, DEVICES_KEY, Bound.Devices, Accepted); end if;
      if Accepted then CCL.Objects.Bind (Types, Beacon_Type, BEACON_KEY, Bound.Beacon, Accepted); end if;
      if Accepted then CCL.Objects.Bind (Types, Beacons_T, BEACONS_KEY, Bound.Beacons, Accepted); end if;
   end Define_Types;

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error)
   is
      Bound           : Contracts;
      Accepted        : Boolean;
      Result          : CCL.Objects.Catalog.Publication_Result;
      Descriptor      : CCL.Catalog.Interface_Descriptor;
      Entry_Operation : CCL.Catalog.Operation_Descriptor;

      DEVICES_CONTRACT : constant CCL.Host_Values.Import_Declaration :=
        (Argument => CCL.Host_Values.Integer_Value,
         Result => CCL.Host_Values.Object_Value, Result_Schema => DEVICES_KEY,
         Authority => CCL.VM.Observe_Authority, others => <>);
      BEACONS_CONTRACT : constant CCL.Host_Values.Import_Declaration :=
        (Argument => CCL.Host_Values.Integer_Value,
         Result => CCL.Host_Values.Object_Value, Result_Schema => BEACONS_KEY,
         Authority => CCL.VM.Observe_Authority, others => <>);
      SCAN_CONTRACT : constant CCL.Host_Values.Import_Declaration :=
        (Argument => CCL.Host_Values.Integer_Value,
         Result => CCL.Host_Values.Boolean_Value,
         Authority => CCL.VM.Control_Authority, others => <>);

      procedure Publish_Schema (Contract : CCL.Objects.Binding) is
      begin
         if Accepted then
            CCL.Catalog.Publish_Schema (Item, Contract, Result);
            Accepted := Result in CCL.Objects.Catalog.Published | CCL.Objects.Catalog.Already_Published;
         end if;
      end Publish_Schema;

      procedure Add (Op : Operation; Params : Natural; Contract : CCL.Host_Values.Import_Declaration) is
      begin
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Define_Host_Operation (Name (Op), Params, Contract, Entry_Operation, Error);
         end if;
         if Error = CCL.Catalog.Catalog_Valid then
            CCL.Catalog.Add_Operation (Descriptor, Entry_Operation, Error);
         end if;
      end Add;
   begin
      Error := CCL.Catalog.Invalid_Host_Contract;
      Define_Types (Bound, Accepted);
      Publish_Schema (Bound.Device);
      Publish_Schema (Bound.Devices);
      Publish_Schema (Bound.Beacon);
      Publish_Schema (Bound.Beacons);
      if not Accepted then return; end if;
      CCL.Catalog.Define_Interface ("bluetooth", 1, 0, DIGEST, Descriptor, Error);
      Add (Devices, 0, DEVICES_CONTRACT);
      Add (Beacons, 0, BEACONS_CONTRACT);
      Add (Beacons_By_Company, 1, BEACONS_CONTRACT);
      Add (Scan, 0, SCAN_CONTRACT);
      if Error = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Publish (Item, Descriptor, Error);
      end if;
   end Publish;

   procedure Devices_Value
     (Contract : CCL.Objects.Binding;
      Items    : Device_Array;
      Count    : Device_Count;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append (Result, Cell, Step); end if;
      end Put;
      procedure Text (Value : String) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append_Text (Result, Value, Step); end if;
      end Text;
      procedure Member (Position : Natural) is
      begin
         Put (CCL.Objects.Variant_Cell (Position + 1));
         Put (CCL.Objects.Unit_Cell);
      end Member;
   begin
      Result := CCL.Objects.Empty (Contract);
      Put (CCL.Objects.Sequence_Cell (Count));
      for I in 1 .. Count loop
         declare
            D : Device_Info renames Items (I);
         begin
            Put (CCL.Objects.Product_Cell (DEVICE_FIELDS));
            Text (D.Address);
            Text (D.Name (1 .. D.Name_Len));
            Member (Device_Kind'Pos (D.Kind));
            Put (CCL.Objects.Integer_Cell (Integer_64 (D.RSSI_dBm)));
            Put (CCL.Objects.Integer_Cell (Integer_64 (D.Battery_Pct)));
            Put (CCL.Objects.Boolean_Cell (D.Paired));
            Put (CCL.Objects.Boolean_Cell (D.Connected));
            Put (CCL.Objects.Integer_Cell (Integer_64 (D.Company_ID)));
            Put (CCL.Objects.Integer_Cell (Integer_64 (D.Mfg_Len)));
         end;
      end loop;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Devices_Value;

   procedure Beacons_Value
     (Contract : CCL.Objects.Binding;
      Items    : Beacon_Array;
      Count    : Beacon_Count;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
   is
      Step : CCL.Objects.Build_Result := CCL.Objects.Added;
      procedure Put (Cell : CCL.Objects.Cell) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append (Result, Cell, Step); end if;
      end Put;
      procedure Text (Value : String) is
      begin
         if Step = CCL.Objects.Added then CCL.Objects.Append_Text (Result, Value, Step); end if;
      end Text;
   begin
      Result := CCL.Objects.Empty (Contract);
      Put (CCL.Objects.Sequence_Cell (Count));
      for I in 1 .. Count loop
         declare
            B : Beacon_Info renames Items (I);
         begin
            Put (CCL.Objects.Product_Cell (BEACON_FIELDS));
            Text (B.Address);
            Text (B.Name (1 .. B.Name_Len));
            Put (CCL.Objects.Integer_Cell (Integer_64 (B.RSSI_dBm)));
            Put (CCL.Objects.Integer_Cell (Integer_64 (B.Company_ID)));
            Put (CCL.Objects.Sequence_Cell (B.Length));
            for J in 1 .. B.Length loop
               Put (CCL.Objects.Integer_Cell (Integer_64 (B.Bytes (J))));
            end loop;
         end;
      end loop;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contract);
   end Beacons_Value;
end CCL.Interfaces.Bluetooth;
