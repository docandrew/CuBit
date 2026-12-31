------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Block_Unit_Badges;
with CuBit.Block_Requests;
with Domain_Identities;
with USB_CCID_Protocol;
with USB_HID_Raw_Protocol;
with USB_Music_Protocol;
with CuBit.USB_Video_Protocol;
with CuBit.USB_BT_Protocol;
with CCID_Service;
with FIDO_Service;
with HID_Power_Service;
with USB_Music_Service;
with USB_Video_Service;
with BT_Service;
with Optical_Service;
with USB_Disk_Service;
with XHCI;

package body Storage_Requests is
   package Units renames CuBit.Block_Unit_Badges;
   package DI renames Domain_Identities;

   procedure Refuse (Sender : Process_ID) is
      Ignored : Unsigned_64;
   begin
      Ignored := reply (Sender, CuBit.Block_Requests.Status_Reply (False, 0));
   end Refuse;

   procedure Tick (Progressed : out Boolean) is
      Optical_Progress, Disk_Progress, CCID_Progress, FIDO_Progress,
      HID_Power_Progress, Music_Progress, Video_Progress, BT_Progress : Boolean;
   begin
      Disarm_Rings;
      Optical_Progress := False;
      Disk_Progress := False;
      if Optical_Service.Busy then
         Optical_Service.Complete (Optical_Progress);
         USB_Disk_Service.Complete (Disk_Progress);
      else
         USB_Disk_Service.Complete (Disk_Progress);
         if not USB_Disk_Service.Busy then
            Optical_Service.Complete (Optical_Progress);
         end if;
      end if;
      CCID_Service.Complete (CCID_Progress);
      FIDO_Service.Complete (FIDO_Progress);
      HID_Power_Service.Complete (HID_Power_Progress);
      USB_Music_Service.Poll (Music_Progress);
      USB_Video_Service.Poll (Video_Progress);
      BT_Service.Complete (BT_Progress);
      Progressed := Optical_Progress or else Disk_Progress
        or else CCID_Progress or else FIDO_Progress
        or else HID_Power_Progress or else Music_Progress
        or else Video_Progress or else BT_Progress;
   end Tick;

   function Any_Ring_Work_Pending return Boolean is
     (Optical_Service.Any_Ring_Work_Pending
      or else USB_Disk_Service.Any_Ring_Work_Pending);

   procedure Arm_Rings (Work_Pending : out Boolean) is
      Optical_Pending : Boolean := False;
      Disk_Pending    : Boolean := False;
   begin
      Work_Pending := False;
      Optical_Service.Arm_Rings (Optical_Pending);
      if Optical_Pending then
         Work_Pending := True;
         return;
      end if;
      USB_Disk_Service.Arm_Rings (Disk_Pending);
      if Disk_Pending then
         Optical_Service.Disarm_Rings;
         Work_Pending := True;
      end if;
   end Arm_Rings;

   procedure Disarm_Rings is
   begin
      Optical_Service.Disarm_Rings;
      USB_Disk_Service.Disarm_Rings;
   end Disarm_Rings;

   procedure Quiesce is
   begin
      Disarm_Rings;
      USB_Disk_Service.Close_All_Rings;
      Optical_Service.Close_All_Rings;
   end Quiesce;

   function Can_Poll return Boolean is
      --  BT_Service and USB_Video_Service enforce per-service busy checks inside
      --  their own Serve handlers (allowing non-blocking status/poll ops while a
      --  TX or UVC control transfer is in flight, preventing cross-service HOL stalls).
     (not (Optical_Service.Busy or else USB_Disk_Service.Busy
           or else CCID_Service.Busy or else FIDO_Service.Busy
           or else HID_Power_Service.Busy
           or else XHCI.Storage_Busy));

   procedure Handle_Request
     (Sender  : Process_ID;
      Request : Message)
   is
      Owner : Process_ID;
   begin
      if Request.authorityTag = CuBit.USB_BT_Protocol.BT_Badge
        and then Request.senderDomain = DI.System_Domain
      then
         BT_Service.Serve (Sender, Request);
         return;
      end if;
      if Request.authorityTag = USB_HID_Raw_Protocol.HID_Power_Badge
        and then Request.senderDomain = DI.System_Domain
      then
         HID_Power_Service.Serve (Sender, Request);
         return;
      end if;
      if Request.authorityTag = USB_Music_Protocol.Music_Badge
        and then Request.senderDomain = DI.System_Domain
      then
         USB_Music_Service.Serve (Sender, Request);
         return;
      end if;
      if Request.authorityTag = CuBit.USB_Video_Protocol.Video_Badge
        and then Request.senderDomain = DI.System_Domain
      then
         USB_Video_Service.Serve (Sender, Request);
         return;
      end if;
      if Request.authorityTag = USB_CCID_Protocol.CCID_Badge
        and then Request.senderDomain = DI.System_Domain
      then
         if Request.tag.label in
           USB_CCID_Protocol.Op_FIDO_Status
           | USB_CCID_Protocol.Op_FIDO_Out
           | USB_CCID_Protocol.Op_FIDO_In
         then
            FIDO_Service.Serve (Sender, Request);
         else
            CCID_Service.Serve (Sender, Request);
         end if;
         return;
      end if;
      if Units.Unit_Of (Request.authorityTag) /= Units.No_Unit
        and then Request.senderDomain = DI.System_Domain
      then
         --  USB disk endpoints carry a per-unit write-grant badge minted by
         --  devmgr for filesystem.svc, which may delegate that badged endpoint
         --  to an isolated system-domain volume backend (extfs, fat32, bcachefs).
         if USB_Disk_Service.Busy then
            Refuse (Sender);
         else
            USB_Disk_Service.Serve (Sender, Request, Units.Unit_Of (Request.authorityTag));
         end if;
      elsif Request.authorityTag = 0 and then XHCI.Optical_Selected then
         Owner := Registered_Driver (DRIVER_FS);
         if Owner = No_Process or else Sender /= Owner or else Optical_Service.Busy then
            Refuse (Sender);
         else
            Optical_Service.Serve (Sender, Request);
         end if;
      else
         --  Any other badge (the whole-device grant is never minted on
         --  this endpoint), or no boot medium: nothing to reach.
         Refuse (Sender);
      end if;
   end Handle_Request;
end Storage_Requests;
