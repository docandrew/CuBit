------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The ACPI launch regression's stand-in for acpi.svc (docs/device-
--  matching.md "ACPI launch"; tests/headless, gpio-launch).
--
--  @description
--  On the gpio-launch test profile (q35 + edu with the CBTEST/GPIOBOOT
--  firmware identity: devmgr's quirk table runs P2SB discovery, which does
--  not find on q35, and names the test controller CBIT1057), it serves
--  acpi.svc's Devices role (CuBit.ACPI_Devices) as acpi.svc would: it
--  registers the acpi role, so procmgr offers devmgr its endpoint; devmgr
--  subscribes and pulls. The setup state goes:
--    GPIO_Waiting: the controller \_SB_.GPI0, _HID CBIT1057, two 64 KiB
--      Memory32Fixed spans in a device-memory root; devmgr must read it
--      and release it Admitted;
--    Initializing: "device _INI" runs for Initialization_Pause_Ms (logstore
--      is up by then, so a launch not held back would show);
--    Complete, with the HID offers below: devmgr pulls each and decides it
--      (its own log lines say how; the harness checks them), then releases
--      the controller's driver launch.
--  devmgr then launches gpio-launch-check.drv from its service loop with
--  exactly those spans; the harness checks the order and the driver's lines.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Monotonic;
with CuBit.Console_Route;
with CuBit.ACPI_Devices;
with GPIO_Bootstrap_Payload;
with HID_Offer_Payload;
with Startup;

procedure Main is
   use ASCII;
   package IPC renames CuBit.Handles.IPC;
   package N renames CuBit.Handles.Notifications;
   package DV renames CuBit.ACPI_Devices;
   package GP renames GPIO_Bootstrap_Payload;
   package HP renames HID_Offer_Payload;
   use type DV.Phase;
   use type DV.GPIO_State;

   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      if Condition then
         debugPrint ("gpio-bootstrap-check: " & Name & " PASS" & LF);
      else
         Failures := Failures + 1;
         debugPrint ("gpio-bootstrap-check: " & Name & " FAIL" & LF);
      end if;
   end Check;

   Span_Count : constant := 2;
   --  Two 64 KiB spans in a device-memory root of the 256 MiB q35 guest,
   --  above RAM and below ECAM (0xB0000000) and the PCI window, so they
   --  touch no RAM, BAR, bridge window or pool member (descending, as the
   --  IdeaPad's communities 0 and 1).
   Span_Bytes  : constant := 16#1_0000#;
   First_Base  : constant := 16#2001_0000#;
   Second_Base : constant := 16#2000_0000#;
   --  How long "device _INI" takes here: long enough for logstore to run,
   --  so a launch not held back by the completion would show before it.
   Initialization_Pause_Ms : constant := 3_000;

   Controller_ADR  : constant := 16#15_0000#;   --  edu at 00:15.0
   Absent_ADR      : constant := 16#1E_0000#;   --  no function at 00:1E.0 on q35
   Host_Bridge_ADR : constant := 0;             --  00:00.0: present, no driver
   Touchpad_Address : constant := 16#15#;
   Touchpad_Hz      : constant := 400_000;
   Touchpad_Pin     : constant := 16#4C#;
   Descriptor_Register : constant := 16#20#;
   Bad_Version : constant := 2;

   --  acpi.svc's epoch is its own process word; devmgr releases what was
   --  observed in that epoch only.
   function Epoch return Unsigned_64 is (To_Word (Own_Process));

   function Controller return GP.Request is
      R : GP.Request;
   begin
      R.Spans := Span_Count;
      R.Segments := 2;
      R.HID := "CBIT1057";
      R.UID_Type := GP.Integer_UID;
      R.UID := 0;
      R.STA := 16#0F#;
      R.Table := "DSDT";
      R.Table_ID := "GPIOBOOT";
      R.Epoch := Epoch;
      R.Path (1) := "_SB_";
      R.Path (2) := "GPI0";
      --  The controller's parent line: GSI 10 (free on q35), level, active
      --  low, shared, as a GPIO controller's _CRS Interrupt declares it.
      R.IRQ := (Present => True, Mode => GP.Level, Level_Of => GP.Active_Low, Share => GP.Shared,
                Wakes => GP.Not_Wake_Capable, GSI => 10);
      R.Items (1) := (Base => First_Base, Length => Span_Bytes, From => GP.Memory32_Fixed, Writable => True);
      R.Items (2) := (Base => Second_Base, Length => Span_Bytes, From => GP.Memory32_Fixed, Writable => True);
      return R;
   end Controller;

   function Segments (A, B : String; C : String := ""; D : String := "") return HP.Canonical_Path is
      Result : HP.Canonical_Path;
   begin
      Result.Names (1) := A;
      Result.Names (2) := B;
      Result.Count := 2;
      if C'Length /= 0 then
         Result.Names (3) := C;
         Result.Count := 3;
      end if;
      if D'Length /= 0 then
         Result.Names (4) := D;
         Result.Count := 4;
      end if;
      return Result;
   end Segments;

   function Touchpad return HP.Request is
      T : HP.Request;
   begin
      T.Epoch := Epoch;
      T.Catalog_Revision := 1;
      T.Observation_Sequence := 1;
      T.PCI := (Has_SEG => True, Has_BBN => True, Has_ADR => True, SEG => 0, BBN => 0, ADR => Controller_ADR);
      T.Maximum_Hz := Touchpad_Hz;
      T.Address := Touchpad_Address;
      T.Descriptor_Register := Descriptor_Register;
      T.Pin := Touchpad_Pin;
      T.IRQ_Polarity := HP.Active_Low;
      T.GPIO_UID_Kind := HP.Integer_UID;
      T.GPIO_UID := 0;
      T.GPIO_HID := "CBIT1057";
      T.Table := "SSDT";
      T.Table_ID := "GPIOBOOT";
      T.Device_Path := Segments ("_SB_", "PCI0", "I2C1", "TPD0");
      T.I2C_Path := Segments ("_SB_", "PCI0", "I2C1");
      T.GPIO_Path := Segments ("_SB_", "GPI0");
      return T;
   end Touchpad;

   --  The offers served once setup is Complete, in this order; devmgr logs
   --  its decision for each (run.sh's markers).
   Offer_Count : constant := 7;
   subtype Offer_Index is Positive range 1 .. Offer_Count;

   function Offer (I : Offer_Index) return HP.Request is
      T : HP.Request := Touchpad;
   begin
      case I is
         when 1 => null;   --  served with its version byte damaged: MALFORMED at byte 0
         when 2 => T.PCI := (Has_SEG => True, Has_BBN => True, Has_ADR => False, SEG => 0, BBN => 0, ADR => 0);
         when 3 => T.PCI.ADR := Absent_ADR;
         when 4 => T.PCI.ADR := Host_Bridge_ADR;
         when 5 => T.GPIO_HID := "CBIT1058";
         when 6 => null;   --  the touchpad: QUEUED
         when 7 => null;   --  the touchpad again: DUPLICATE_DEVICE
      end case;
      T.Observation_Sequence := Unsigned_64 (I);
      return T;
   end Offer;

   --  The stand-in's setup state, as acpi.svc's.
   Phase      : DV.Phase := DV.GPIO_Waiting;
   GPIO       : DV.GPIO_State := DV.Described;
   Generation : Unsigned_64 := 1;
   Waker      : N.Waker := N.No_Waker;
   Paused_Until : Unsigned_64 := 0;
   GPIO_Read, Offers_Read : Natural := 0;

   procedure Change (To : DV.Phase) is
      Ignore : Unsigned_64;
   begin
      Phase := To;
      Generation := Generation + 1;
      if N.Valid (Waker) then
         Ignore := N.Wake (Waker);
      end if;
   end Change;

   function Answer (Request : Message; Status : DV.Status; Third : Unsigned_64 := 0) return Message is
     ((tag => (label => Request.tag.label,
               length => (if Request.tag.label in DV.Read_GPIO | DV.Read_HID_Offer then DV.Read_Reply_Words
                          else DV.Reply_Words),
               protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0,
       words => [DV.Reply_Request_Word => Request.words (DV.Request_Word),
                 DV.Status_Word => Unsigned_64 (DV.Status'Enum_Rep (Status)),
                 DV.Length_Word => Third, others => 0],
       senderDomain => <>));

   --  Writes Bytes into the memory From lent with the request.
   procedure Write (From : Process_ID; Bytes : GP.Byte_Array; OK : out Boolean) is
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Base : System.Address;
      Mapped : Unsigned_64;
   begin
      CuBit.Memory_Loans.Map_Offered (From, Unsigned_64 (Bytes'Length), Writable => True,
                                      Mem => Mem, Base => Base, Mapped_Bytes => Mapped, OK => OK);
      if OK then
         declare
            --  SEC-025: own write-only output into the loan devmgr made for this call.
            Window : GP.Byte_Array (0 .. Bytes'Length - 1) with Import, Address => Base;
         begin
            Window := Bytes;
         end;
         CuBit.Memory_Loans.Close_Mapped (Mem);
      end if;
   end Write;

   procedure Serve (From : Process_ID; Request : Message; Reply : out Message) is
      Label : constant Unsigned_32 := Request.tag.label;
      Index : constant Unsigned_64 := Request.words (DV.Index_Word);
      OK : Boolean;
   begin
      Check (Request.authorityTag = DV.Authority_Tag, "devmgr calls under the Devices badge");
      if Label = DV.Subscribe then
         declare
            Taken : constant IPC.Received_Handles := IPC.Take_Offered (From, 1);
            Accepted : IPC.Accepted_Waker;
            Subscribed : Boolean := False;
         begin
            if Taken.Count = 1 then
               Accepted := IPC.Accept_Waker (IPC.Carried_At (Taken, 1));
               Subscribed := Accepted.OK;
               if Subscribed then
                  Waker := Accepted.Value;
               end if;
            end if;
            Check (Subscribed, "devmgr subscribes with a waker");
            Reply := Answer (Request, (if Subscribed then DV.OK else DV.Malformed));
         end;
      elsif Label = DV.Setup_Status then
         Reply := Answer (Request, DV.OK);
         Reply.tag.length := DV.Status_Reply_Words;
         Reply.words (DV.State_Word) :=
           DV.Pack (Phase, GPIO, (if Phase = DV.Complete then Offer_Count else 0), 0);
         Reply.words (DV.Generation_Word) := Generation;
      elsif Label = DV.Read_GPIO then
         declare
            R : constant GP.Request := Controller;
            Bytes : GP.Byte_Array (0 .. GP.Encoded_Length (R.Spans) - 1);
         begin
            GP.Encode (R, Bytes);
            Write (From, Bytes, OK);
            GPIO_Read := GPIO_Read + 1;
            Check (OK and then GPIO_Read = 1, "devmgr reads the controller, once");
            Reply := Answer (Request, (if OK then DV.OK else DV.Copy_Failed), Unsigned_64 (Bytes'Length));
         end;
      elsif Label = DV.Release_GPIO then
         Check (Index = Unsigned_64 (DV.GPIO_Answer'Enum_Rep (DV.Admitted)),
                "devmgr admits the test controller's two spans");
         Check (Phase = DV.GPIO_Waiting, "the release comes before device _INI");
         GPIO := DV.Released;
         Paused_Until := CuBit.Monotonic.Milliseconds + Initialization_Pause_Ms;
         Change (DV.Initializing);
         Reply := Answer (Request, DV.OK);
      elsif Label = DV.Read_HID_Offer and then Index in 1 .. Offer_Count and then Phase = DV.Complete then
         declare
            T : constant HP.Request := Offer (Offer_Index (Index));
            Bytes : HP.Byte_Array (0 .. HP.Encoded_Length (T) - 1);
         begin
            HP.Encode (T, Bytes);
            if Index = 1 then
               Bytes (HP.Version_Offset) := Bad_Version;
            end if;
            Write (From, GP.Byte_Array (Bytes), OK);
            Offers_Read := Offers_Read + 1;
            Reply := Answer (Request, (if OK then DV.OK else DV.Copy_Failed), Unsigned_64 (Bytes'Length));
            if Offers_Read = Offer_Count then
               Check (True, "devmgr reads every offer after setup completed");
               debugPrint ("gpio-bootstrap-check: admitted, released and offered; devmgr launches the driver" & LF);
            end if;
         end;
      else
         Reply := Answer (Request, DV.Not_Ready);
      end if;
   end Serve;

   From : Process_ID;
   Request, Answer_Msg : Message;
   Found : Boolean;
   Ignore : Unsigned_64;
   Activity : Activity_Result;
   pragma Unreferenced (Activity);
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("gpio-bootstrap-check: starting" & LF);
   CuBit.Handles.IPC.Accept_Handles (1);
   Ignore := registerDriver (DRIVER_ACPI, Startup.Registration);
   debugPrint ("gpio-bootstrap-check: serving the Devices role (GPIO_WAITING)" & LF);
   loop
      Poll_Service_Request (From, Request, Found);
      if Found then
         Serve (From, Request, Answer_Msg);
         Ignore := reply (From, Answer_Msg);
      elsif Phase = DV.Initializing and then CuBit.Monotonic.Milliseconds >= Paused_Until then
         --  "Device _INI" is over: the offers are readable, setup complete.
         debugPrint ("gpio-bootstrap-check: device setup complete" & LF);
         Change (DV.Complete);
      else
         Activity := Wait_For_Activity_Until
           (if Phase = DV.Initializing then Paused_Until else Wait_Forever);
      end if;
      exit when Failures > 0;
   end loop;
   debugPrint ("TEST: FAIL gpio-launch" & LF);
end Main;
