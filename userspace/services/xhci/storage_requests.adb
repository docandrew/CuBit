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

   procedure Poll (Progressed : out Boolean) is
      Optical_Progress, Disk_Progress, CCID_Progress, FIDO_Progress,
      HID_Power_Progress, Music_Progress, Video_Progress, BT_Progress, Found : Boolean;
      Sender : Process_ID;
      Request : Message;
      Owner : Process_ID;
   begin
      Optical_Service.Complete (Optical_Progress);
      USB_Disk_Service.Complete (Disk_Progress);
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
      --  BT_Service and USB_Video_Service enforce per-service busy checks inside
      --  their own Serve handlers (allowing non-blocking status/poll ops while a
      --  TX or UVC control transfer is in flight, preventing cross-service HOL stalls).
      if Optical_Service.Busy or else USB_Disk_Service.Busy
        or else CCID_Service.Busy or else FIDO_Service.Busy
        or else HID_Power_Service.Busy
        or else XHCI.Storage_Busy
      then
         return;
      end if;
      Poll_Service_Request (Sender, Request, Found);
      if not Found then
         return;
      end if;
      Progressed := True;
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
      Owner := Registered_Driver (DRIVER_FS);
      if Owner = No_Process or else Sender /= Owner then
         Refuse (Sender);
      elsif Units.Unit_Of (Request.authorityTag) /= Units.No_Unit then
         USB_Disk_Service.Serve (Sender, Request, Units.Unit_Of (Request.authorityTag));
      elsif Request.authorityTag = 0 and then XHCI.Optical_Selected then
         Optical_Service.Serve (Sender, Request);
      else
         --  Any other badge (the whole-device grant is never minted on
         --  this endpoint), or no boot medium: nothing to reach.
         Refuse (Sender);
      end if;
   end Poll;
end Storage_Requests;
