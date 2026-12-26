with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Foundation.Block_Endpoint;
with CuBit.Foundation.Runtime;
with CuBit.String;
with Boot_Log;
with USB_Optical;
with XHCI;

package body Optical_Service is
   use type USB_Optical.Status_Result;

   type Slot is (Only_Slot);

   Command_Microseconds : constant CuBit.Foundation.Runtime.Microseconds := 300_000_000;

   Optical_Block_Size : constant Logical_Block_Size :=
     Logical_Block_Size (USB_Optical.Optical_Block_Bytes);

   Optical_Identity : constant CuBit.Device_Identities.Identity :=
     (Model  => CuBit.Device_Identities.To_Text ("USB Optical"),
      Serial => CuBit.Device_Identities.To_Text (""));

   Last_Accepted   : Boolean := False;
   Last_Done       : Boolean := False;
   Last_Result     : USB_Optical.Status_Result := USB_Optical.Invalid_Status;
   Step_Progressed : Boolean := False;

   function State return Device_State is
     (if not XHCI.Optical_Selected or else XHCI.Optical_Block_Count = 0 then
        (Presence => Faulted)
      else
        (Presence      => Available,
         Blocks        => XHCI.Optical_Block_Count,
         Logical_Size  => Optical_Block_Size,
         Physical_Size => Optical_Block_Size,
         Max_Transfer  =>
           Unsigned_64 (USB_Optical.Read_Block_Count'Last),
         Features      => FEATURE_READ_ONLY or FEATURE_REMOVABLE,
         Media         => Optical_Media));

   procedure Post (Item : Slot; Work : Work_Order) is
   begin
      case Item is
         when Only_Slot =>
            null;
      end case;
      Last_Done := False;
      Last_Result := USB_Optical.Invalid_Status;
      if Work.Kind /= Block_Transfer
        or else Work.Granted.Item.Direction /= Device_Read
        or else Work.Granted.Item.First_Block > Unsigned_64 (Unsigned_32'Last)
        or else Work.Granted.Item.Count > Unsigned_64 (USB_Optical.Read_Block_Count'Last)
      then
         Last_Accepted := False;
         Last_Done := True;
         return;
      end if;
      --  Block_Endpoint guarantees the block fits Optical_Block_Count and
      --  the count fits Max_Transfer (Read_Block_Count'Last).
      XHCI.Start_Optical_Read
        (Unsigned_32 (Work.Granted.Item.First_Block),
         USB_Optical.Read_Block_Count (Work.Granted.Item.Count),
         Last_Accepted);
      if not Last_Accepted then
         Last_Done := True;
      end if;
   end Post;

   function Finished (Item : Slot) return Boolean is
      pragma Unreferenced (Item);
      Progressed : Boolean := False;
   begin
      if Last_Done then
         return True;
      end if;
      XHCI.Poll_Optical_Read (Last_Done, Last_Result, Progressed);
      if Progressed then
         Step_Progressed := True;
      end if;
      return Last_Done;
   end Finished;

   procedure Collect (Item : Slot; Work : Work_Order; Outcome : out Work_Outcome) is
      pragma Unreferenced (Item);
   begin
      if not Last_Accepted then
         Outcome := (Passed => False, Moved => 0);
         return;
      end if;
      case Work.Kind is
         when Cache_Flush =>
            Outcome := (Passed => False, Moved => 0);
         when Block_Transfer =>
            if Work.Granted.Item.Direction = Device_Read
              and then Last_Result = USB_Optical.Command_Passed
            then
               --  The controller never sees caller memory. Only a completely
               --  validated data phase + CSW may be copied into the loan/ring.
               declare
                  Copied : System.Address;
                  pragma Unreferenced (Copied);
               begin
                  Copied := CuBit.String.memcpy
                    (Work.Granted.Buffer, XHCI.Optical_Read_Buffer,
                     System.Storage_Elements.Storage_Count
                       (Bytes (Work.Granted.Item)));
               end;
               Outcome := (Passed => True, Moved => Bytes (Work.Granted.Item));
            else
               Outcome := (Passed => False, Moved => 0);
            end if;
            XHCI.Release_Optical_Read;
      end case;
      Last_Accepted := False;
      Last_Done := False;
      Last_Result := USB_Optical.Invalid_Status;
   end Collect;

   procedure Cancel (Item : Slot) is
      pragma Unreferenced (Item);
   begin
      if Last_Accepted then
         XHCI.Release_Optical_Read;
      end if;
      Last_Accepted := False;
      Last_Done := False;
      Last_Result := USB_Optical.Invalid_Status;
   end Cancel;

   procedure Note (Event : Driver_Event; Count : Unsigned_64) is
   begin
      Boot_Log.Line ("xhci: optical " &
                     (case Event is
                        when Command_Expired => "command expired",
                        when Write_Refused   => "write refused: read-only medium") &
                     " count=" & Unsigned_64'Image (Count));
   end Note;

   package Endpoint is new CuBit.Foundation.Block_Endpoint
     (Slot                  => Slot,
      Writes                => Write_Grant_Required,
      Deadline_Microseconds => Command_Microseconds,
      Post                  => Post,
      Finished              => Finished,
      Collect               => Collect,
      Cancel                => Cancel,
      Note                  => Note,
      Enable_Ring           => True);

   procedure Start is
   begin
      Last_Accepted := False;
      Last_Done := False;
      Last_Result := USB_Optical.Invalid_Status;
      Step_Progressed := False;
      Endpoint.Start
        ((Presence => Faulted),
         Optical_Identity);
   end Start;

   function Busy return Boolean is (Endpoint.Outstanding);

   function Any_Ring_Work_Pending return Boolean is
     (Endpoint.Any_Ring_Work_Pending);

   procedure Arm_Rings (Work_Pending : out Boolean) is
   begin
      Endpoint.Arm_Rings (Work_Pending);
   end Arm_Rings;

   procedure Disarm_Rings is
   begin
      Endpoint.Disarm_Rings;
   end Disarm_Rings;

   procedure Close_All_Rings is
   begin
      Endpoint.Close_All_Rings;
   end Close_All_Rings;

   procedure Complete (Progressed : out Boolean) is
      Comp_Progressed : Boolean := False;
      Ring_Progressed : Boolean := False;
   begin
      Step_Progressed := False;
      Endpoint.Collect_Finished (Comp_Progressed);
      if not XHCI.Optical_Selected or else XHCI.Optical_Block_Count = 0 then
         Close_All_Rings;
      end if;
      if not Busy
        and then not XHCI.Storage_Busy
        and then XHCI.Optical_Selected
        and then XHCI.Optical_Block_Count > 0
      then
         Endpoint.Poll_Rings (Ring_Progressed);
      end if;
      Progressed := Comp_Progressed or else Step_Progressed or else Ring_Progressed;
   end Complete;

   procedure Serve (Sender : Process_ID; Request : Message) is
      Owner       : constant Process_ID := Registered_Driver (DRIVER_FS);
      Device_View : constant Device_State := State;
   begin
      if Owner = No_Process
        or else Sender /= Owner
        or else Request.authorityTag /= 0
        or else not Endpoint.Slot_Free
      then
         CuBit.Foundation.Runtime.Send_Reply (Sender, Status_Reply (False, 0));
         return;
      end if;
      Endpoint.Serve_As
        (Sender          => Sender,
         Request         => Request,
         State           => Device_View,
         Identity        => Optical_Identity,
         Authority       => Read_Only_Access,
         Authority_Badge => 0);
   end Serve;

   function Expired_Commands return Unsigned_64 is (Endpoint.Expired_Commands);
   function Refused_Writes return Unsigned_64 is (Endpoint.Refused_Writes);
end Optical_Service;
