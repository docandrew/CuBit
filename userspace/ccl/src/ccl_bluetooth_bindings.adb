------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CCL.CuBit_Failures;
with CCL.Failures;
with CCL.Interfaces.Bluetooth;
with CCL.Objects;
with CCL_Bluetooth;
with CuBit.Failures;

package body CCL_Bluetooth_Bindings is
   use type Interfaces.Unsigned_32;
   use type Interfaces.Integer_64;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;
   package B renames CCL.Interfaces.Bluetooth;

   Devices_Contract : CCL.Objects.Binding;
   Beacons_Contract : CCL.Objects.Binding;

   function Handles (Binding : Interfaces.Unsigned_32) return Boolean is
     (for some Op in B.Operation => Binding = B.Binding_Of (Op));

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean)
   is
      Error    : CCL.Catalog.Catalog_Error;
      Grant    : CCL.Catalog.Grant_Result;
      Resolved : CCL.Catalog.Resolved_Operation;
      Found    : Boolean;
   begin
      Success := True;
      if not CCL_Bluetooth.Available then return; end if;
      B.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then return; end if;
      CCL.Catalog.Resolve_Schema (Catalog, B.DEVICES_KEY, Devices_Contract);
      CCL.Catalog.Resolve_Schema (Catalog, B.BEACONS_KEY, Beacons_Contract);
      Success := CCL.Objects.Is_Bound (Devices_Contract)
        and then CCL.Objects.Is_Bound (Beacons_Contract);
      for Op in B.Operation loop
         exit when not Success;
         CCL.Catalog.Resolve (Catalog, "bluetooth." & B.Name (Op), Resolved, Found);
         Success := Found;
         if Success then
            CCL.Catalog.Install (Grants, Resolved, B.Binding_Of (Op), Grant);
            Success := Grant = CCL.Catalog.Grant_Added;
         end if;
      end loop;
   end Install;

   procedure Invoke
     (Binding  : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      Image : CCL.Objects.Image;
      Built : Boolean;
      Why   : CuBit.Failures.Failure;
   begin
      Reply := (Value => CCL.Host_Values.Integer_Constant (0), Success => False, Why => <>);
      if Binding = B.Binding_Of (B.Devices) then
         declare
            Devs  : B.Device_Array;
            Count : B.Device_Count;
         begin
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            CCL_Bluetooth.Read_Devices (Devs, Count, Reply.Success, Why);
            if not Reply.Success then
               Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
               return;
            end if;
            B.Devices_Value (Devices_Contract, Devs, Count, Image, Built);
            Reply.Success := Built;
            if Built then
               Reply.Value := CCL.Host_Values.Object_Constant (Image);
            else
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Exhausted, "bluetooth: device list did not fit one result");
            end if;
         end;
      elsif Binding = B.Binding_Of (B.Beacons)
        or else Binding = B.Binding_Of (B.Beacons_By_Company)
      then
         declare
            Filter  : constant Boolean := Binding = B.Binding_Of (B.Beacons_By_Company);
            Company : Natural := 0;
            Items   : B.Beacon_Array;
            Count   : B.Beacon_Count;
         begin
            if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
            if Filter then
               if Argument.Integer < 0 or else Argument.Integer > 65_535 then
                  Reply.Why := CCL.Failures.Failed
                    (CCL.Failures.Invalid_Argument,
                     "bluetooth: company_id must be in 0..65535 (e.g. 1794 for 0x0702 Aranet)");
                  return;
               end if;
               Company := Natural (Argument.Integer);
            end if;
            CCL_Bluetooth.Read_Beacons (Filter, Company, Items, Count, Reply.Success, Why);
            if not Reply.Success then
               Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
               return;
            end if;
            B.Beacons_Value (Beacons_Contract, Items, Count, Image, Built);
            Reply.Success := Built;
            if Built then
               Reply.Value := CCL.Host_Values.Object_Constant (Image);
            else
               Reply.Why := CCL.Failures.Failed
                 (CCL.Failures.Exhausted, "bluetooth: beacon list did not fit one result");
            end if;
         end;
      elsif Binding = B.Binding_Of (B.Scan) then
         if Argument.Kind /= CCL.Host_Values.Integer_Value then return; end if;
         CCL_Bluetooth.Start_Scan (Reply.Success, Why);
         if Reply.Success then
            Reply.Value := CCL.Host_Values.Boolean_Constant (True);
         else
            Reply.Why := CCL.CuBit_Failures.To_CCL (Why);
         end if;
      end if;
   end Invoke;
end CCL_Bluetooth_Bindings;
