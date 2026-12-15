------------------------------------------------------------------------------
--  CuBit System-Only USB Audio (UAC1/UAC2) & USB MIDI 1.0 Service inside xhci
--
--  Accepts requests carrying USB_Music_Protocol.Music_Badge from System_Domain
--  (usb-audio.svc). Maps shared CAP_MEMORY MIDI & Audio rings once and signals
--  wake notifications as xHCI Bulk/Isochronous completions arrive.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Messages; use CuBit.Messages;

package USB_Music_Service is
   procedure Poll (Progressed : out Boolean);
   procedure Serve (Sender : Process_ID; Request : Message);
end USB_Music_Service;
