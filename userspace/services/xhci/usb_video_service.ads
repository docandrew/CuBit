------------------------------------------------------------------------------
--  CuBit System-Only USB Video Class (UVC 1.1 / 1.5) Service inside xhci.drv
--
--  Accepts requests carrying CuBit.USB_Video_Protocol.Video_Badge from
--  System_Domain (camera.svc). Exposes bounded config-descriptor readout,
--  VC/VS class-interface Probe/Commit control transfers, shared CAP_MEMORY
--  UVC_Packet_Ring delivery, and explicit Alt-setting start / Alt-0 teardown
--  (so the laptop camera LED turns OFF immediately when streaming stops).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Messages; use CuBit.Messages;

package USB_Video_Service is
   function Busy return Boolean;
   procedure Poll (Progressed : out Boolean);
   procedure Serve (Sender : Process_ID; Request : Message);
end USB_Video_Service;
