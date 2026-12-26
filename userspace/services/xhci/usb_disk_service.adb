------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Block_Ring_Layout;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Foundation.Block_Endpoint;
with CuBit.Foundation.Runtime;
with CuBit.Device_Identities;
with CuBit.String;
with Boot_Log;
with Optical_Service;
with SCSI;
with SCSI_Disks;
with XHCI;

package body USB_Disk_Service is
   use type XHCI.Disk_Presence;
   use type XHCI.Disk_Outcome;

   --  Bulk-only transport runs one command at a time.
   type Slot is (Only_Slot);

   --  A backstop only: xhci bounds every stage of a command, its REQUEST
   --  SENSE and a reset recovery (about three minutes at the very worst).
   Command_Microseconds : constant CuBit.Foundation.Runtime.Microseconds := 300_000_000;

   --  What a holder of the write grant sees: a stick may hold completed
   --  writes in a cache, SYNCHRONIZE CACHE commits them. No FUA: many
   --  bridges mishandle it.
   Disk_Features : constant Device_Features :=
     FEATURE_FLUSH or FEATURE_VOLATILE_CACHE or FEATURE_REMOVABLE;

   --  The unit the request in the (only) slot is for.
   Current : CuBit.Block_Unit_Badges.Unit := CuBit.Block_Unit_Badges.Unit'First;

   function Read_Command (Item : Transfer_Request) return SCSI.Command_Block is
     (if Item.First_Block <= Unsigned_64 (Unsigned_32'Last)
         and then Item.Count <= Unsigned_64 (Unsigned_16'Last)
      then SCSI.Read_10 (Unsigned_32 (Item.First_Block),
                         SCSI.Block_Count_10 (Item.Count), Item.Block_Bytes)
      else SCSI.Read_16 (Item.First_Block, SCSI.Block_Count_16 (Item.Count),
                         Item.Block_Bytes));

   function Write_Command (Item : Transfer_Request) return SCSI.Command_Block is
     (if Item.First_Block <= Unsigned_64 (Unsigned_32'Last)
         and then Item.Count <= Unsigned_64 (Unsigned_16'Last)
      then SCSI.Write_10 (Unsigned_32 (Item.First_Block),
                          SCSI.Block_Count_10 (Item.Count), Item.Block_Bytes, False)
      else SCSI.Write_16 (Item.First_Block, SCSI.Block_Count_16 (Item.Count),
                          Item.Block_Bytes, False));

   procedure Copy (Target, Source : System.Address; Count : Unsigned_64) is
      Copied : System.Address;
      pragma Unreferenced (Copied);
   begin
      Copied := CuBit.String.memcpy
        (Target, Source, System.Storage_Elements.Storage_Count (Count));
   end Copy;

   --  The command each busy slot carries.
   Commands : array (Slot) of SCSI.Command_Block;

   procedure Post (Item : Slot; Work : Work_Order) is
   begin
      case Work.Kind is
         when Cache_Flush =>
            Commands (Item) := SCSI.Synchronize_Cache;
         when Block_Transfer =>
            --  Valid_Transfer: at most Max_Transfer blocks, the buffer's size.
            if Work.Granted.Item.Direction = Device_Write then
               --  The controller only sees xhci's private bounce buffer.
               Copy (XHCI.Disk_Buffer, Work.Granted.Buffer, Bytes (Work.Granted.Item));
               Commands (Item) := Write_Command (Work.Granted.Item);
            else
               Commands (Item) := Read_Command (Work.Granted.Item);
            end if;
      end case;
      XHCI.Start_Disk_Command (Current, Commands (Item));
   end Post;

   function Finished (Item : Slot) return Boolean is
   begin
      case Item is
         when Only_Slot =>
            return XHCI.Disk_Command_Done;
      end case;
   end Finished;

   procedure Collect (Item : Slot; Work : Work_Order; Outcome : out Work_Outcome) is
      Result : constant XHCI.Disk_Result := XHCI.Disk_Command_Result;
      Passed : constant Boolean := Result.Outcome = XHCI.Disk_Passed;
   begin
      case Work.Kind is
         when Cache_Flush =>
            Outcome := (Passed => Passed, Moved => 0);
         when Block_Transfer =>
            if Passed and then Unsigned_64 (Result.Moved) = Bytes (Work.Granted.Item) then
               --  Only a whole, successful read reaches the caller's grant.
               if Work.Granted.Item.Direction = Device_Read then
                  Copy (Work.Granted.Buffer, XHCI.Disk_Buffer, Bytes (Work.Granted.Item));
               end if;
               Outcome := (Passed => True, Moved => Bytes (Work.Granted.Item));
            else
               Outcome := (Passed => False, Moved => 0);
            end if;
      end case;
      if not Passed then
         Boot_Log.Line ("xhci: usb disk unit" & CuBit.Block_Unit_Badges.Unit'Image (Current) & " " &
                     SCSI.Operation_Code'Image (Commands (Item).Operation) &
                        " failed: " & XHCI.Disk_Outcome'Image (Result.Outcome) & " sense=" &
                        SCSI_Disks.Sense_Meaning'Image (Result.Sense));
      end if;
   end Collect;

   procedure Cancel (Item : Slot) is
      pragma Unreferenced (Item);
   begin
      XHCI.Cancel_Disk_Command;
   end Cancel;

   procedure Note (Event : Driver_Event; Count : Unsigned_64) is
   begin
      Boot_Log.Line ("xhci: usb disk " &
                     (case Event is
                        when Command_Expired => "command expired",
                        when Write_Refused => "write refused: no write grant") &
                     " count=" & Unsigned_64'Image (Count));
   end Note;

   procedure Select_Unit (Badge : Unsigned_64) is
      U : constant CuBit.Block_Unit_Badges.Maybe_Unit :=
        CuBit.Block_Unit_Badges.Unit_Of (Badge);
   begin
      if U /= CuBit.Block_Unit_Badges.No_Unit then
         Current := U;
      end if;
   end Select_Unit;

   package Endpoint is new CuBit.Foundation.Block_Endpoint
     (Slot                  => Slot,
      Writes                => Write_Grant_Required,
      Deadline_Microseconds => Command_Microseconds,
      Post                  => Post,
      Finished              => Finished,
      Collect               => Collect,
      Cancel                => Cancel,
      Note                  => Note,
      Enable_Ring           => True,
      Select_Ring_Unit      => Select_Unit);

   Max_Tracked_Units : constant := 16;
   subtype Tracked_Index is Positive range 1 .. Max_Tracked_Units;
   Tracked_Units : array (Tracked_Index) of CuBit.Block_Unit_Badges.Maybe_Unit :=
     [others => CuBit.Block_Unit_Badges.No_Unit];

   procedure Forget_Ring_Unit (Unit : CuBit.Block_Unit_Badges.Unit) is
   begin
      for I in Tracked_Index loop
         if Tracked_Units (I) = Unit then
            Tracked_Units (I) := CuBit.Block_Unit_Badges.No_Unit;
         end if;
      end loop;
   end Forget_Ring_Unit;

   procedure Close_Rings_For_Unit (Unit : CuBit.Block_Unit_Badges.Unit) is
   begin
      Endpoint.Close_Rings_For_Badge (CuBit.Block_Unit_Badges.Badge (Unit));
      Forget_Ring_Unit (Unit);
   end Close_Rings_For_Unit;

   procedure Close_All_Rings is
   begin
      Endpoint.Close_All_Rings;
      Tracked_Units := [others => CuBit.Block_Unit_Badges.No_Unit];
   end Close_All_Rings;

   procedure Sweep_Detached_Units is
      U : CuBit.Block_Unit_Badges.Maybe_Unit;
   begin
      for I in Tracked_Index loop
         U := Tracked_Units (I);
         if U /= CuBit.Block_Unit_Badges.No_Unit
           and then XHCI.Disk (U).Presence /= XHCI.Disk_Ready
         then
            Close_Rings_For_Unit (U);
         end if;
      end loop;
   end Sweep_Detached_Units;

   procedure Remember_Ring_Unit (Unit : CuBit.Block_Unit_Badges.Unit) is
      Free_Idx : Natural := 0;
   begin
      Sweep_Detached_Units;
      for I in Tracked_Index loop
         if Tracked_Units (I) = Unit then
            return;
         elsif Tracked_Units (I) = CuBit.Block_Unit_Badges.No_Unit and then Free_Idx = 0 then
            Free_Idx := I;
         end if;
      end loop;
      if Free_Idx /= 0 then
         Tracked_Units (Free_Idx) := Unit;
      end if;
   end Remember_Ring_Unit;

   function State (Disk : XHCI.Disk_Status) return Device_State is
   begin
      if Disk.Presence /= XHCI.Disk_Ready then
         return (Presence => No_Device);
      end if;
      declare
         Size : constant Logical_Block_Size :=
           Logical_Block_Size (SCSI_Disks.Bytes_Of (Disk.Geometry.Size));
      begin
         return (Presence      => Available,
                 Blocks        => Disk.Geometry.Blocks,
                 Logical_Size  => Size,
                 Physical_Size => Size,
                 Max_Transfer  => XHCI.Disk_Buffer_Bytes / Unsigned_64 (Size),
                 Features      => Disk_Features or
                                  (if Disk.Write_Protected then FEATURE_READ_ONLY else 0),
                 Media         => Removable_Media);
      end;
   end State;

   function Trimmed (Text : String) return String is
      Last : Natural := Text'Last;
   begin
      while Last >= Text'First and then Text (Last) = ' ' loop
         Last := Last - 1;
      end loop;
      return Text (Text'First .. Last);
   end Trimmed;

   procedure Start is
   begin
      Tracked_Units := [others => CuBit.Block_Unit_Badges.No_Unit];
      Endpoint.Start
        ((Presence => No_Device),
         CuBit.Device_Identities.No_Identity);
   end Start;

   procedure Complete (Progressed : out Boolean) is
      Ring_Progressed : Boolean := False;
   begin
      Endpoint.Collect_Finished (Progressed);
      Sweep_Detached_Units;
      if not Busy
        and then not Optical_Service.Busy
        and then not XHCI.Storage_Busy
        and then not (Progressed and then Optical_Service.Any_Ring_Work_Pending)
      then
         Endpoint.Poll_Rings (Ring_Progressed);
         Progressed := Progressed or else Ring_Progressed;
      end if;
   end Complete;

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

   procedure Serve
     (Sender : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Unit : CuBit.Block_Unit_Badges.Unit)
   is
      use type CuBit.Messages.Protocol_Flags;
      Disk       : constant XHCI.Disk_Status := XHCI.Disk (Unit);
      Disk_State : constant Device_State := State (Disk);
      Authority  : constant Write_Authority :=
        (if CuBit.Block_Unit_Badges.Unit_Of (Request.authorityTag) = Unit
         then Writes_Granted else Read_Only_Access);
   begin
      if not Endpoint.Slot_Free
        or else CuBit.Block_Unit_Badges.Unit_Of (Request.authorityTag) /= Unit
      then
         CuBit.Foundation.Runtime.Send_Reply (Sender, Status_Reply (False, 0));
         return;
      end if;
      if Disk.Presence /= XHCI.Disk_Ready then
         Close_Rings_For_Unit (Unit);
      end if;
      if Request.tag.label = OP_OPEN_RING
        and then Disk_State.Presence = Available
        and then Authority = Writes_Granted
        and then Request.tag.length = 4
        and then Request.tag.protocol = 0
        and then Request.tag.reserved = 0
        and then Request.tag.ipc.Capability_Offered
        and then Request.words (0) in 1 .. Unsigned_64 (CuBit.Block_Ring_Layout.Max_Data_Pages)
        and then Request.words (1) = 0
        and then Request.words (2) = 0
        and then Request.words (3) = 0
      then
         Remember_Ring_Unit (Unit);
      elsif Request.tag.label = OP_CLOSE_RING then
         Forget_Ring_Unit (Unit);
      end if;
      Current := Unit;
      --  The unit's badge is its write grant (devmgr minted it for the
      --  filesystem alone); a write-protected medium still refuses writes.
      Endpoint.Serve_As
        (Sender          => Sender,
         Request         => Request,
         State           => Disk_State,
         Identity        =>
           (Model  => CuBit.Device_Identities.To_Text
                        (Trimmed (Disk.Identity.Vendor) & " " & Trimmed (Disk.Identity.Product)),
            Serial => CuBit.Device_Identities.To_Text ("")),
         Authority       => Authority,
         Authority_Badge => Request.authorityTag);
   end Serve;

   function Expired_Commands return Unsigned_64 is (Endpoint.Expired_Commands);
   function Refused_Writes return Unsigned_64 is (Endpoint.Refused_Writes);
end USB_Disk_Service;
