------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace PS/2 keyboard + mouse driver (CuBit.Foundation.Input_Driver).
--
--  Handles both PS/2 keyboard (IRQ 33) and mouse (IRQ 44) in a single
--  process. Receives IRQ events from the kernel, reads PS/2 ports via
--  port I/O syscalls, and forwards decoded events to Desktop via
--  Input_Sources.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

with CuBit.Control_Events;
with CuBit.Foundation;
with CuBit.Foundation.Input_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Handles;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with Input_Sources;
with Pointer_Pending;
with PS2_Boot_Probe;
with Startup;

procedure main is
   use ASCII;

   --  PS/2 controller ports
   DATA_PORT    : constant Unsigned_16 := 16#60#;
   STATUS_PORT  : constant Unsigned_16 := 16#64#;
   COMMAND_PORT : constant Unsigned_16 := 16#64#;

   --  Mouse packet state
   packetBuf : array (0 .. 3) of Unsigned_8 := [others => 0];
   byteIdx   : Natural := 0;
   hasWheel  : Boolean := False;
   packetLen : Natural := 3;

   --  PS/2 keyboard lock LED state (INPUT-001.3)
   --  PS/2 0xED LED bitmask: bit 0 = Scroll Lock, bit 1 = Num Lock, bit 2 = Caps Lock.
   kbdCapsLock   : Boolean := False;
   kbdNumLock    : Boolean := False;
   kbdScrollLock : Boolean := False;
   kbdCapsHeld   : Boolean := False;
   kbdNumHeld    : Boolean := False;
   kbdScrollHeld : Boolean := False;
   kbdExtPrefix  : Boolean := False;

   --  The two input sources (DEV-002): each its own ring to Desktop.
   package Keyboards renames Input_Sources.Keyboards;
   package Pointers renames Input_Sources.Relative_Pointers;
   Keyboard : Keyboards.Source;
   Mouse    : Pointers.Source;
   --  Device flag carried in pointer reports: the mouse negotiated a wheel.
   POINTER_HAS_WHEEL : constant Pointer_Pending.Device_Flags := 1;

   Rings_Announced : Boolean := False;

   --  Work is drained in bounded decode batches; if a batch fills, the
   --  controller is checked again before blocking so coalesced IRQs cannot
   --  strand a partial mouse packet in port 0x60.
   MAX_INPUT_BYTES_PER_BATCH : constant Positive := 64;

   ---------------------------------------------------------------------------
   --  outb / inb wrappers
   ---------------------------------------------------------------------------
   function Ports_For (port : Unsigned_16) return CuBit.Handles.IO_Ports is
     (if port = DATA_PORT then Startup.Data else Startup.Command);

   procedure outb (port : Unsigned_16; val : Unsigned_8) is
      ignore : Unsigned_64;
   begin
      ignore := portOutp8 (Ports_For (port), port, val);
   end outb;

   function inb (port : Unsigned_16) return Unsigned_8 is
   begin
      return Unsigned_8 (portInp8 (Ports_For (port), port) and 16#FF#);
   end inb;

   ---------------------------------------------------------------------------
   --  waitForInput - poll until controller input buffer is empty
   ---------------------------------------------------------------------------
   procedure waitForInput is
      status : Unsigned_8;
   begin
      for i in 1 .. 10_000 loop
         status := inb (STATUS_PORT);
         if (status and 2) = 0 then
            return;
         end if;
      end loop;
   end waitForInput;

   ---------------------------------------------------------------------------
   --  waitForOutput - poll until controller output buffer has data
   ---------------------------------------------------------------------------
   procedure waitForOutput is
      status : Unsigned_8;
   begin
      for i in 1 .. 10_000 loop
         status := inb (STATUS_PORT);
         if (status and 1) /= 0 then
            return;
         end if;
      end loop;
   end waitForOutput;

   ---------------------------------------------------------------------------
   --  mouseWrite - send a byte to the mouse via the PS/2 controller
   ---------------------------------------------------------------------------
   procedure mouseWrite (val : Unsigned_8) is
      ack : Unsigned_8;
      pragma Unreferenced (ack);
   begin
      --  Tell controller: next byte goes to auxiliary device (mouse)
      waitForInput;
      outb (COMMAND_PORT, 16#D4#);

      --  Send the byte
      waitForInput;
      outb (DATA_PORT, val);

      --  Read ACK (0xFA)
      waitForOutput;
      ack := inb (DATA_PORT);
   end mouseWrite;

   ---------------------------------------------------------------------------
   --  mouseRead - read a byte from the mouse
   ---------------------------------------------------------------------------
   function mouseRead return Unsigned_8 is
   begin
      waitForOutput;
      return inb (DATA_PORT);
   end mouseRead;

   ---------------------------------------------------------------------------
   --  setSampleRate - set mouse sample rate (used for wheel detection)
   ---------------------------------------------------------------------------
   procedure setSampleRate (rate : Unsigned_8) is
   begin
      mouseWrite (16#F3#);  --  Set Sample Rate command
      mouseWrite (rate);
   end setSampleRate;

   ---------------------------------------------------------------------------
   --  initMouse - enable auxiliary PS/2 port and configure mouse
   ---------------------------------------------------------------------------
   procedure initMouse is
      config   : Unsigned_8;
      deviceID : Unsigned_8;
   begin
      --  Enable auxiliary device (mouse port)
      waitForInput;
      outb (COMMAND_PORT, 16#A8#);

      --  Read controller configuration byte
      waitForInput;
      outb (COMMAND_PORT, 16#20#);
      waitForOutput;
      config := inb (DATA_PORT);

      --  Enable IRQ12 (bit 1) and clear auxiliary disable (bit 5)
      config := (config or 2) and (not 16#20#);

      --  Write updated configuration
      waitForInput;
      outb (COMMAND_PORT, 16#60#);
      waitForInput;
      outb (DATA_PORT, config);

      --  Reset mouse to defaults
      mouseWrite (16#F6#);

      --  Try to enable Intellimouse wheel extension:
      --  Magic sequence: sample rates 200, 100, 80, then read device ID
      setSampleRate (200);
      setSampleRate (100);
      setSampleRate (80);

      --  Read device ID to check for wheel support
      mouseWrite (16#F2#);
      deviceID := mouseRead;

      --  The protocol selected by the magic sequence determines the packet
      --  length.  Record it before enabling streaming: querying the ID again
      --  after F4 races with live motion bytes and can make a four-byte wheel
      --  mouse look like a three-byte mouse, corrupting all later framing.
      hasWheel := deviceID = 3 or else deviceID = 4;
      packetLen := (if hasWheel then 4 else 3);

      --  Enable data reporting
      mouseWrite (16#F4#);

      if deviceID = 3 or else deviceID = 4 then
         debugPrint ("ps2: Intellimouse detected (wheel support)" & LF);
      else
         debugPrint ("ps2: Standard PS/2 mouse detected" & LF);
      end if;
   end initMouse;

   package Boot_Probe is new PS2_Boot_Probe (inb);

   ---------------------------------------------------------------------------
   --  Source ring upkeep: establish, disarm room-wait, flush retained events
   ---------------------------------------------------------------------------
   procedure serviceDueSources is
      Now_Ms   : Unsigned_64 := 0;
      Have_Now : Boolean := False;

      function Current_Ms return Unsigned_64 is
      begin
         if not Have_Now then
            Now_Ms   := CuBit.Monotonic.Milliseconds;
            Have_Now := True;
         end if;
         return Now_Ms;
      end Current_Ms;
   begin
      if (if Keyboards.Established (Keyboard) then
             Keyboards.Next_Deadline (Keyboard) /= Unsigned_64'Last
          else
             Current_Ms >= Keyboards.Next_Deadline (Keyboard))
      then
         Keyboards.Service (Keyboard, Startup.Ready);
      end if;

      if (if Pointers.Established (Mouse) then
             Pointers.Next_Deadline (Mouse) /= Unsigned_64'Last
          else
             Current_Ms >= Pointers.Next_Deadline (Mouse))
      then
         Pointers.Service (Mouse, Startup.Ready);
      end if;
   end serviceDueSources;

   function sourcesDeadline return Unsigned_64 is
     (Unsigned_64'Min (Keyboards.Next_Deadline (Keyboard), Pointers.Next_Deadline (Mouse)));

   ---------------------------------------------------------------------------
   --  keyboardWrite / updateKeyboardLEDs - PS/2 0xED Set-LED command
   ---------------------------------------------------------------------------
   procedure keyboardWrite (val : Unsigned_8) is
      status : Unsigned_8;
      ack    : Unsigned_8;
   begin
      waitForInput;
      outb (DATA_PORT, val);
      --  Wait boundedly for keyboard ACK (0xFA) without consuming mouse data
      --  (status bit 5 = auxiliary/mouse output buffer full).
      for i in 1 .. 10_000 loop
         status := inb (STATUS_PORT);
         if (status and 16#21#) = 16#01# then
            ack := inb (DATA_PORT);
            if ack = 16#FA# or else ack = 16#FE# then
               return;
            end if;
            --  A key byte arrived before ACK: forward it so no key is lost.
            Keyboards.Publish (Keyboard, ack, CuBit.Monotonic.Microseconds);
         end if;
      end loop;
   end keyboardWrite;

   procedure updateKeyboardLEDs is
      mask : constant Unsigned_8 :=
        (if kbdScrollLock then 1 else 0)
        or (if kbdNumLock then 2 else 0)
        or (if kbdCapsLock then 4 else 0);
   begin
      keyboardWrite (16#ED#);
      keyboardWrite (mask);
   end updateKeyboardLEDs;

   procedure handleKeyboard (code : Unsigned_8) is
   begin
      --  Ignore standalone PS/2 command acknowledgements.
      if code = 16#FA# or else code = 16#FE# then
         return;
      end if;
      --  The acquisition stamp (LAT-002): the byte was read just now.
      Keyboards.Publish (Keyboard, code, CuBit.Monotonic.Microseconds);

      --  Synchronize hardware Caps/Num/Scroll Lock LEDs on initial press only
      --  (ignore typematic auto-repeats while the lock key is held).
      if code = 16#E0# then
         kbdExtPrefix := True;
      else
         declare
            extended : constant Boolean := kbdExtPrefix;
         begin
            kbdExtPrefix := False;
            if not extended then
               case code is
                  when 16#3A# =>
                     if not kbdCapsHeld then
                        kbdCapsHeld := True;
                        kbdCapsLock := not kbdCapsLock;
                        updateKeyboardLEDs;
                     end if;
                  when 16#BA# =>
                     kbdCapsHeld := False;
                  when 16#45# =>
                     if not kbdNumHeld then
                        kbdNumHeld := True;
                        kbdNumLock := not kbdNumLock;
                        updateKeyboardLEDs;
                     end if;
                  when 16#C5# =>
                     kbdNumHeld := False;
                  when 16#46# =>
                     if not kbdScrollHeld then
                        kbdScrollHeld := True;
                        kbdScrollLock := not kbdScrollLock;
                        updateKeyboardLEDs;
                     end if;
                  when 16#C6# =>
                     kbdScrollHeld := False;
                  when others =>
                     null;
               end case;
            end if;
         end;
      end if;
   end handleKeyboard;

   ---------------------------------------------------------------------------
   --  handleMouse - accumulate mouse bytes into packet, forward when complete
   ---------------------------------------------------------------------------
   procedure handleMouse (code : Unsigned_8) is
      --  Nine-bit two's complement: the packet's sign bits extend byte 1/2.
      SIGN_EXTENSION : constant Integer := 256;
      X_SIGN : constant Unsigned_8 := 16#10#;
      Y_SIGN : constant Unsigned_8 := 16#20#;
      WHEEL_MASK : constant Unsigned_8 := 16#0F#;
      WHEEL_NEGATIVE_FIRST : constant Unsigned_8 := 8;
      WHEEL_FIELD : constant Integer := 16;
      BUTTON_MASK : constant Unsigned_8 := 7;
      wheelRaw : Unsigned_8;
      report : Pointer_Pending.Report;
   begin
      --  Sync check: byte 0 has an always-one bit.  Overflow reports cannot
      --  express a trustworthy displacement, so discard them as well.
      if byteIdx = 0 then
         if (code and 8) = 0 or else (code and 16#C0#) /= 0 then
            return;
         end if;
      end if;

      packetBuf (byteIdx) := code;
      byteIdx := byteIdx + 1;

      if byteIdx >= packetLen then
         --  Complete packet received, decode and forward
         byteIdx := 0;

         if Pointers.Established (Mouse) then
            report.Buttons := packetBuf (0) and BUTTON_MASK;
            report.X := Integer (packetBuf (1)) -
              (if (packetBuf (0) and X_SIGN) /= 0 then SIGN_EXTENSION else 0);
            report.Y := Integer (packetBuf (2)) -
              (if (packetBuf (0) and Y_SIGN) /= 0 then SIGN_EXTENSION else 0);

            if hasWheel then
               wheelRaw := packetBuf (3) and WHEEL_MASK;
               report.Wheel :=
                 (if wheelRaw >= WHEEL_NEGATIVE_FIRST
                  then WHEEL_FIELD - Integer (wheelRaw)
                  else -Integer (wheelRaw));
               report.Flags := POINTER_HAS_WHEEL;
            else
               report.Wheel := 0;
               report.Flags := 0;
            end if;

            Pointers.Publish (Mouse, report, CuBit.Monotonic.Microseconds);
         end if;
      end if;
   end handleMouse;

   ---------------------------------------------------------------------------
   --  CuBit.Foundation.Input_Driver callbacks
   ---------------------------------------------------------------------------
   procedure Probe_PS2
     (Present     : out Boolean;
      IRQ_1       : out CuBit.Handles.Interrupt;
      IRQ_1_Count : out Positive;
      IRQ_2       : out CuBit.Handles.Interrupt;
      IRQ_2_Badge : out CuBit.Foundation.Runtime.IRQ_Badge)
   is
      use type Boot_Probe.Probe_Result;
      Probe : Boot_Probe.Probe_Result;
   begin
      Present     := False;
      IRQ_1       := CuBit.Handles.No_Interrupt;
      IRQ_1_Count := 1;
      IRQ_2       := CuBit.Handles.No_Interrupt;
      IRQ_2_Badge := CuBit.Foundation.Runtime.Default_IRQ_Badge;

      debugPrint ("ps2: starting" & LF);
      if Startup.Urgency.Present then
         debugPrint ("ps2: urgency reserved for the input path" & LF);
      end if;

      --  Discard firmware/bootloader residue before enabling live reports.
      Boot_Probe.Drain (Probe);
      if Probe /= Boot_Probe.Quiescent then
         if Probe = Boot_Probe.Controller_Unavailable then
            debugPrint ("ps2: controller unavailable (status FF); skipping" & LF);
         else
            debugPrint ("ps2: controller drain limit reached; skipping" & LF);
         end if;
         return;
      end if;

      initMouse;

      IRQ_1       := Startup.Keyboard_Line;
      IRQ_1_Count := 1;
      IRQ_2       := Startup.Mouse_Line;
      IRQ_2_Badge := 2;
      Present     := True;
   end Probe_PS2;

   procedure On_PS2_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      Ended : Boolean;
   begin
      Keyboards.Note_Event (Keyboard, Item, Ended);
      Pointers.Note_Event (Mouse, Item, Ended);
   end On_PS2_Event;

   procedure Poll_PS2_Input
     (Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Done);
      status : Unsigned_8;
      code   : Unsigned_8;
   begin
      Did_Work := False;
      if not Rings_Announced then
         return;
      end if;

      serviceDueSources;

      loop
         for i in 1 .. MAX_INPUT_BYTES_PER_BATCH loop
            status := inb (STATUS_PORT);
            exit when (status and 16#01#) = 0;

            Did_Work := True;
            --  Read each byte exactly once, then route it according to the
            --  auxiliary-data bit in the same status sample.
            code := inb (DATA_PORT);
            if (status and 16#20#) = 0 then
               handleKeyboard (code);
            else
               handleMouse (code);
            end if;
         end loop;

         status := inb (STATUS_PORT);
         exit when (status and 16#01#) = 0;
      end loop;
   end Poll_PS2_Input;

   procedure Tick_PS2
     (Now      : CuBit.Foundation.Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      Did_Work := False;
      if Rings_Announced then
         return;
      end if;

      serviceDueSources;
      if Keyboards.Established (Keyboard)
        or else Pointers.Established (Mouse)
      then
         Rings_Announced := True;
         debugPrint ("ps2: input source rings open, entering event loop" & LF);
         Did_Work := True;
      end if;
   end Tick_PS2;

   procedure Handle_PS2_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
     renames CuBit.Foundation.Lifecycle.Refuse_Unexpected_Request;

   function PS2_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      pragma Unreferenced (Now);
   begin
      return CuBit.Foundation.Milliseconds (sourcesDeadline);
   end PS2_Deadline;

   procedure Quiesce_PS2 is
   begin
      Keyboards.Withdraw (Keyboard);
      Pointers.Withdraw (Mouse);
   end Quiesce_PS2;

   package PS2_Driver is new CuBit.Foundation.Input_Driver
     (Route_Console_To_Logstore => True,
      Deliver_Control_Events    => True,
      Reserve_Urgency           => True,
      Serve_Requests            => False,
      Needs_Tick_Clock          => False,
      Needs_Deadline_Clock      => False,
      Sleep_After_Work          => True,
      Sleep_Fallback_Ms         => 1,
      Readiness                 => CuBit.Foundation.Lifecycle.Immediate_Zero_Word,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Probe_And_Init            => Probe_PS2,
      Poll_Input                => Poll_PS2_Input,
      Handle_Request            => Handle_PS2_Request,
      On_Event                  => On_PS2_Event,
      Tick                      => Tick_PS2,
      Next_Deadline             => PS2_Deadline,
      Quiesce                   => Quiesce_PS2);

begin
   PS2_Driver.Run
     (Devmgr            => Startup.Ready,
      Urgency_Authority =>
        (if Startup.Urgency.Present then Startup.Urgency.Value
         else CuBit.Handles.No_Scheduling));
end main;
