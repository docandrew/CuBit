pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with Memory_Object_ABI;
with USB_MIDI_Ring;
with USB_Music_Protocol;
with VST_Audio_Ring;
with XHCI;

package body USB_Music_Service is
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;
   use type Memory_Object_ABI.Outcome;

   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   MIDI_Mem      : MO.Memory := MO.No_Memory;
   MIDI_Addr     : System.Address := System.Null_Address;
   MIDI_Wake     : Notif.Waker := Notif.No_Waker;

   Audio_In_Mem  : MO.Memory := MO.No_Memory;
   Audio_In_Addr : System.Address := System.Null_Address;
   Audio_In_Wake : Notif.Waker := Notif.No_Waker;

   Audio_Out_Mem  : MO.Memory := MO.No_Memory;
   Audio_Out_Addr : System.Address := System.Null_Address;

   Mixer_Out_Mem  : MO.Memory := MO.No_Memory;
   Mixer_Out_Addr : System.Address := System.Null_Address;

   procedure Reply_Simple
     (To    : Process_ID;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0;
      W1    : Unsigned_64 := 0;
      W2    : Unsigned_64 := 0;
      W3    : Unsigned_64 := 0)
   is
      Ignore : Unsigned_64;
   begin
      Ignore := reply
        (To,
         (tag          => (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words        => [0 => W0, 1 => W1, 2 => W2, 3 => W3],
          senderDomain => <>));
   end Reply_Simple;

   procedure Retire_Ring
     (Mem  : in out MO.Memory;
      Addr : in out System.Address;
      Wake : in out Notif.Waker)
   is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if MO.Valid (Mem) then
         Ignore_MO := MO.Unmap (Mem);
         Ignore_MO := MO.Unadopt (Mem);
         Ignore_B := MO.Close (Mem);
         Mem := MO.No_Memory;
      end if;
      Addr := System.Null_Address;
      if Notif.Valid (Wake) then
         Ignore_B := Notif.Close (Wake);
         Wake := Notif.No_Waker;
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_Ring;

   procedure Attach_Carried_Ring
     (Sender   : Process_ID;
      Pages    : Positive;
      Writable : Boolean;
      Mem      : in out MO.Memory;
      Addr     : in out System.Address;
      Wake     : in out Notif.Waker;
      Has_Wake : Boolean;
      OK       : out Boolean)
   is
      Want     : constant Positive := (if Has_Wake then 2 else 1);
      Offered  : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, Want);
      Acc_Mem  : constant HIPC.Accepted_Memory :=
        (if Offered.Count >= 1 then HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1))
         else (OK => False, Why => <>));
      Acc_Wake : constant HIPC.Accepted_Waker :=
        (if Has_Wake and then Offered.Count >= 2 then HIPC.Accept_Waker (HIPC.Carried_At (Offered, 2))
         else (OK => False, Why => <>));
      Mapped    : System.Address := System.Null_Address;
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      pragma Unreferenced (Pages);
      OK := False;
      if not Acc_Mem.OK then
         if Acc_Wake.OK then
            Ignore_B := Notif.Close (Acc_Wake.Value);
         end if;
         return;
      end if;
      if MO.Adopt (Acc_Mem.Value) /= Memory_Object_ABI.Done then
         Ignore_B := MO.Close (Acc_Mem.Value);
         if Acc_Wake.OK then
            Ignore_B := Notif.Close (Acc_Wake.Value);
         end if;
         return;
      end if;
      if MO.Map (Acc_Mem.Value, Writable => Writable, Address => Mapped) /= Memory_Object_ABI.Done
        or else System."=" (Mapped, System.Null_Address)
      then
         Ignore_MO := MO.Unadopt (Acc_Mem.Value);
         Ignore_B := MO.Close (Acc_Mem.Value);
         if Acc_Wake.OK then
            Ignore_B := Notif.Close (Acc_Wake.Value);
         end if;
         return;
      end if;

      Retire_Ring (Mem, Addr, Wake);
      Mem := Acc_Mem.Value;
      Addr := Mapped;
      if Has_Wake and then Acc_Wake.OK then
         Wake := Acc_Wake.Value;
      end if;
      OK := True;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Attach_Carried_Ring;

   procedure Poll (Progressed : out Boolean) is
      MIDI_Pushed, Audio_Pushed : Boolean;
      Ignore_N : Unsigned_64;
   begin
      XHCI.Poll_USB_Music (MIDI_Pushed, Audio_Pushed, Progressed);
      if MIDI_Pushed and then Notif.Valid (MIDI_Wake) then
         Ignore_N := Notif.Wake (MIDI_Wake);
      end if;
      if Audio_Pushed and then Notif.Valid (Audio_In_Wake) then
         Ignore_N := Notif.Wake (Audio_In_Wake);
      end if;
      pragma Unreferenced (Ignore_N);
   end Poll;

   procedure Serve (Sender : Process_ID; Request : Message) is
      OK : Boolean := False;
   begin
      if Request.tag.label = USB_Music_Protocol.Op_USB_Music_Status then
         declare
            Flags : Unsigned_64 := 0;
         begin
            if XHCI.Has_MIDI then
               Flags := Flags or USB_Music_Protocol.Flag_Has_MIDI;
            end if;
            if XHCI.Has_Audio_In then
               Flags := Flags or USB_Music_Protocol.Flag_Has_Audio_In;
            end if;
            if XHCI.Has_Audio_Out then
               Flags := Flags or USB_Music_Protocol.Flag_Has_Audio_Out;
            end if;
            Reply_Simple
              (Sender, REPLY_OK, Flags,
               XHCI.MIDI_Generation, XHCI.Audio_Generation,
               XHCI.Audio_Capture_Format_Word);
         end;

      elsif Request.tag.label = USB_Music_Protocol.Op_USB_Music_Attach_MIDI_Ring then
         Attach_Carried_Ring
           (Sender, USB_MIDI_Ring.Ring_Pages, Writable => True,
            Mem => MIDI_Mem, Addr => MIDI_Addr, Wake => MIDI_Wake,
            Has_Wake => True, OK => OK);
         if OK then
            XHCI.Set_MIDI_Target (MIDI_Addr);
            Reply_Simple (Sender, REPLY_OK);
         else
            Reply_Simple (Sender, REPLY_ERR, USB_Music_Protocol.Err_Bad_Ring);
         end if;

      elsif Request.tag.label = USB_Music_Protocol.Op_USB_Music_Attach_Audio_In then
         Attach_Carried_Ring
           (Sender, VST_Audio_Ring.Ring_Pages, Writable => True,
            Mem => Audio_In_Mem, Addr => Audio_In_Addr, Wake => Audio_In_Wake,
            Has_Wake => True, OK => OK);
         if OK then
            XHCI.Set_Audio_In_Target (Audio_In_Addr);
            Reply_Simple (Sender, REPLY_OK);
         else
            Reply_Simple (Sender, REPLY_ERR, USB_Music_Protocol.Err_Bad_Ring);
         end if;

      elsif Request.tag.label = USB_Music_Protocol.Op_USB_Music_Attach_Audio_Out then
         declare
            Dummy_Wake : Notif.Waker := Notif.No_Waker;
         begin
            Attach_Carried_Ring
              (Sender, VST_Audio_Ring.Ring_Pages, Writable => True,
               Mem => Audio_Out_Mem, Addr => Audio_Out_Addr, Wake => Dummy_Wake,
               Has_Wake => False, OK => OK);
            if OK then
               XHCI.Set_Audio_Out_Target (Audio_Out_Addr);
               Reply_Simple (Sender, REPLY_OK);
            else
               Reply_Simple (Sender, REPLY_ERR, USB_Music_Protocol.Err_Bad_Ring);
            end if;
         end;

      elsif Request.tag.label = USB_Music_Protocol.Op_USB_Music_Attach_Mixer_Out then
         declare
            Dummy_Wake : Notif.Waker := Notif.No_Waker;
         begin
            Attach_Carried_Ring
              (Sender, VST_Audio_Ring.Ring_Pages, Writable => True,
               Mem => Mixer_Out_Mem, Addr => Mixer_Out_Addr, Wake => Dummy_Wake,
               Has_Wake => False, OK => OK);
            if OK then
               XHCI.Set_Mixer_Audio_Out_Target (Mixer_Out_Addr);
               Reply_Simple (Sender, REPLY_OK);
            else
               Reply_Simple (Sender, REPLY_ERR, USB_Music_Protocol.Err_Bad_Ring);
            end if;
         end;

      elsif Request.tag.label = USB_Music_Protocol.Op_USB_Music_Set_Capture_Params then
         XHCI.Set_Audio_Capture_Params (Request.words (0), Request.words (1));
         Reply_Simple (Sender, REPLY_OK);

      else
         Reply_Simple (Sender, REPLY_ERR, USB_Music_Protocol.Err_Unauthorized);
      end if;
   end Serve;
end USB_Music_Service;
