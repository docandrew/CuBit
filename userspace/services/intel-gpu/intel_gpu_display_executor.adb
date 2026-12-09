with Intel_GPU_Physical_Extents;
with Intel_GPU_Buffer_Backing;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.System_Facts;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Handles.Startup;
with Memory_Object_ABI;
with Intel_GPU_Replies;
with Startup;
with CuBit.Desktop_Messages;
with CuBit.Display_Protocol;
with CuBit.Display_Planes;
with CuBit.GPU_Plane_Protocol;
with Intel_GPU_Cursor_Program;
with Intel_GPU_Cursor_Surfaces;
with Intel_GPU_Cursor_Plane;
with Intel_GPU_Cursor_DDB;
with Intel_GPU_Primary_Flip;
with Intel_GPU_Vblank_Clock;
with CuBit.Present_Timing;
with CuBit.Monotonic;
with Intel_GPU_Display_Topology;
with Intel_GPU_DMA_Cache;
with Intel_GPU_GGTT;
with Intel_GPU_GGTT_Mapping;
with Intel_GPU_GGTT_Publish;
with Intel_GPU_Native_Cursor_Program;
with Intel_GPU_Native_GGTT;
with Intel_GPU_Pipe_Mapping;
with Intel_GPU_Pipe_Pages;
with CuBit.Monitor_EDID;
with CuBit.Monitor_EDID.Catalog;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;
with Intel_GPU_Display_Registers;
with Intel_GPU_Display_Decode;
with Intel_GPU_Display_Readout;
with Intel_GPU_Display_Mapping;
with Intel_GPU_GMBUS;
with Intel_GPU_DP_AUX;
with Intel_GPU_HDMI_Modeset;
with Intel_GPU_Mode_Admission;
with Intel_GPU_Modeset_Mapping;
with Intel_GPU_Modeset_Pages;
with Intel_GPU_Modeset_Plan;
with Intel_GPU_PHY_Mapping;
with Intel_GPU_PHY_Pages;
with Intel_GPU_Transcoder_Timing;
with Intel_GPU_Port_Scan;
with Intel_GPU_GMBUS_Outcome;
with Intel_GPU_Hotplug_Debounce;
with Intel_GPU_Hotplug_IRQ;
with Intel_GPU_Reset_Pages;
with Intel_GPU_Display_Pages;
with Ada.Unchecked_Deallocation;
package body Intel_GPU_Display_Executor is
   package FO renames Intel_GPU_Firmware_Output;
   package PP renames Intel_GPU_Pipe_Pages;
   package CP renames Intel_GPU_Cursor_Program;
   package CS renames Intel_GPU_Cursor_Surfaces;
   package GP renames CuBit.GPU_Plane_Protocol;
   package DPL renames CuBit.Display_Planes;
   package Topology renames Intel_GPU_Display_Topology;
   use type FO.Outcome, CS.Readiness, Topology.Pipe, DPL.Plane_Count;
   use type CuBit.Display_Protocol.Wire_Message;

   Framebuffer_Bits  : constant Unsigned_64 := 32;

   --  Scanout protocol labels display.svc sends a native GPU (0x0A03 Clear,
   --  0x0A04 Get_Status, 0x0A05 Map_Framebuffer, 0x0A07 Present_Buffer,
   --  0x0A08/0x0A09 the output catalog).
   Scanout_First : constant Unsigned_32 := 16#0A03#;
   OP_GPU_Clear : constant Unsigned_32 := 16#0A03#;
   OP_GPU_Get_Status : constant Unsigned_32 := 16#0A04#;
   OP_GPU_Map_Framebuffer : constant Unsigned_32 := 16#0A05#;
   OP_GPU_Present_Buffer : constant Unsigned_32 := 16#0A07#;
   Half_Word : constant := 2 ** 32;
   Scanout_Last  : constant Unsigned_32 := 16#0A09#;
   GPU_Error_Unsupported : constant Unsigned_64 := 5;

   Cursor_Plane_Number : constant DPL.Plane_Number := 1;
   Cursor_Planes : constant DPL.Plane_Number := 1;
   --  Above the five universal planes (i915: cursor zpos num_sprites + 1).
   Cursor_Z : constant DPL.Plane_Z := 6;
   Staging_Bytes : constant := CS.Surface_Bytes;
   Surfaces_Bytes : constant := CS.Surface_Count * CS.Surface_Bytes;
   Guard_Bytes : constant := 4_096;
   Page_Bytes : constant := 4_096;

   Selection : FO.Selection;
   Page : PP.Page_Index := 0;

   function Selected_Held return Boolean is
     (Selection.State = FO.Selected and then
        (case Selection.Pipe is
           when Topology.A => Pipe_A_Held, when Topology.B => Pipe_B_Held,
           when Topology.C => Pipe_C_Held, when Topology.D => Pipe_D_Held));
   function Page_Ready return Boolean is
     (Selection.State = FO.Selected and then Intel_GPU_Pipe_Mapping.Ready (Page) and then
      Display_Owner and then Selected_Held);

   function Page_Address (Index : PP.Page_Index) return System.Address is
     (To_Address (Integer_Address (PP.Address (Index))));
   package Cursor_A is new Intel_GPU_Native_Cursor_Program (Page_Address (0), Pipe_A_Held);
   package Cursor_B is new Intel_GPU_Native_Cursor_Program (Page_Address (1), Pipe_B_Held);
   package Cursor_C is new Intel_GPU_Native_Cursor_Program (Page_Address (2), Pipe_C_Held);
   package Cursor_D is new Intel_GPU_Native_Cursor_Program (Page_Address (3), Pipe_D_Held);

   type Update_Kind is (Full, Position_Only);
   function Apply (Kind : Update_Kind; Values : CP.Register_Values) return Boolean is
      Owner : constant Boolean := Page_Ready;
   begin
      if Selection.State /= FO.Selected then return False; end if;
      case Selection.Pipe is
         when Topology.A =>
            return Cursor_A."=" ((if Kind = Full then Cursor_A.Program (Owner, Values)
                                  else Cursor_A.Move (Owner, Values)), Cursor_A.Written);
         when Topology.B =>
            return Cursor_B."=" ((if Kind = Full then Cursor_B.Program (Owner, Values)
                                  else Cursor_B.Move (Owner, Values)), Cursor_B.Written);
         when Topology.C =>
            return Cursor_C."=" ((if Kind = Full then Cursor_C.Program (Owner, Values)
                                  else Cursor_C.Move (Owner, Values)), Cursor_C.Written);
         when Topology.D =>
            return Cursor_D."=" ((if Kind = Full then Cursor_D.Program (Owner, Values)
                                  else Cursor_D.Move (Owner, Values)), Cursor_D.Written);
      end case;
   end Apply;
   function Program_Cursor (Values : CP.Register_Values) return Boolean is
     (Apply (Full, Values));
   function Move_Cursor (Values : CP.Register_Values) return Boolean is
     (Apply (Position_Only, Values));

   function Read_Register (Offset : Unsigned_32) return Unsigned_32 is
   begin
      if not Page_Ready or else Offset >= Page_Bytes or else Offset mod 4 /= 0 then
         return Unsigned_32'Last;
      end if;
      declare
         Register : Unsigned_32 with Import, Volatile_Full_Access,
           Address => Page_Address (Page) + Storage_Offset (Offset);
      begin
         return Register;
      end;
   end Read_Register;
   procedure Write_Register (Offset, Value : Unsigned_32; Written : out Boolean) is
   begin
      Written := False;
      if not Page_Ready or else Offset >= Page_Bytes or else Offset mod 4 /= 0 then
         return;
      end if;
      declare
         Register : Unsigned_32 with Import, Volatile_Full_Access,
           Address => Page_Address (Page) + Storage_Offset (Offset);
      begin
         Register := Value;
         Written := True;
      end;
   end Write_Register;

   function Clock_Ms return Unsigned_64 is (CuBit.Monotonic.Milliseconds);
   procedure Pause_One_Ms is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Activity : Activity_Result;
      pragma Unreferenced (Activity);
   begin
      if Now /= Unsigned_64'Last then
         Activity := Wait_For_Activity_Until (Now + 1);
      end if;
   end Pause_One_Ms;
   package Cursor is new Intel_GPU_Cursor_Plane
     (Program_Cursor, Move_Cursor, Read_Register, Write_Register,
      Intel_GPU_DMA_Cache.Flush_Range, Clock_Ms, Pause_One_Ms);
   package DDB renames Intel_GPU_Cursor_DDB;

   function Monotonic_Us return Unsigned_64 is
      Reading : constant CuBit.Monotonic.Reading := CuBit.Monotonic.Read;
   begin
      return (if Reading.Available then Reading.Microseconds else Unsigned_64'Last);
   end Monotonic_Us;
   package Flip is new Intel_GPU_Primary_Flip
     (Read_Register, Write_Register, Intel_GPU_DMA_Cache.Flush_Range,
      Monotonic_Us, Pause_One_Ms);
   use type Flip.Takeover_Result, Flip.Submit_Result;
   --  display.svc's boot clear colour (it clears to it right after).
   Boot_Color : constant Unsigned_32 := 16#0013_1518#;
   --  A Present superseded by a newer one (mailbox) is answered with this.
   GPU_Status_Superseded : constant Unsigned_64 := 6;
   GPU_Status_OK : constant Unsigned_64 := 0;
   GPU_Error_Bad_State : constant Unsigned_64 := 3;
   --  The owed Present's saved reply, answered when its flip latches
   --  (CAP-002: a Reply handle, no slot to choose or collide; the NUC
   --  freeze 2026-10-12 had slot 13 already holding the GT frequency page).
   Present_Reply : Intel_GPU_Replies.Owed;
   Present_Reply_Owed : Boolean := False;
   --  Map_Framebuffer word 1: a forwardable CAP_MEMORY handle (UI-020).
   Map_Forwardable : constant Unsigned_64 := 1;
   package MO renames CuBit.Handles.Memory_Objects;
   package MO_ABI renames Memory_Object_ABI;
   use type MO_ABI.Outcome;
   --  Each buffer's wrapped CAP_MEMORY object (ordinary and forwardable), plus cursor staging.
   Scanout_Mem : array (Flip.Index) of MO.Memory := [others => MO.No_Memory];
   Lent_Mem : array (Flip.Index) of MO.Memory := [others => MO.No_Memory];
   Cursor_Mem : MO.Memory := MO.No_Memory;
   --  Presents answered before their flip latched (no reply could be kept).
   Unpaced_Presents : Natural := 0;
   Scanout_Status : Flip.Takeover_Result := Flip.Not_Configured;
   Scanout_Arena_Pages : constant := Intel_GPU_Buffer_Backing.Page_Count'Last;

   --  DBUF_CTL_S0..S3 (i915 skl_watermark_regs.h), logged only.
   type DBUF_Slice is range 0 .. 3;
   DBUF_Control : constant array (DBUF_Slice) of Unsigned_32 :=
     [16#45008#, 16#44FE8#, 16#44300#, 16#44304#];
   Active_Pipes : Natural := 0;
   Plane_Enable_Bit : constant Unsigned_32 := 16#8000_0000#;

   ---------------------------------------------------------------------------
   --  GGTT publication of display surfaces in the runtime range, outside the
   --  firmware's live scanout. One transaction at a time; the write binding
   --  exists only while Publish runs.
   ---------------------------------------------------------------------------
   Active : Intel_GPU_Buffer_Reply.Backing;
   Active_Key, Active_GPU : Unsigned_64 := 0;
   Bound : Boolean := False;

   function Surface_Range_Allowed (First, Bytes : Unsigned_64) return Boolean is
     (Publication_Ready and then Bytes > 0 and then
      First >= Runtime_First and then First < Runtime_Limit and then
      Bytes <= Runtime_Limit - First and then Scanout_Clear (First, Bytes));
   function Surface_Page (Base, Offset : Unsigned_64) return Unsigned_64 is
     (if not Active.Ready or else Base /= Active_Key or else Offset mod Page_Bytes /= 0 or else
         Offset >= Active.Bytes
      then 0 else Intel_GPU_Buffer_Reply.Page_Address (Active, Offset));
   function Surface_Write_Allowed (Index, Value : Unsigned_64) return Boolean is
     (Bound and then Active.Ready and then Index >= Active_GPU / Page_Bytes and then
      Index - Active_GPU / Page_Bytes < Active.Bytes / Page_Bytes and then
      Surface_Range_Allowed (Index * Page_Bytes, Page_Bytes) and then
      Value = Intel_GPU_GGTT.Encode_System_Page
        (Surface_Page (Active_Key, (Index - Active_GPU / Page_Bytes) * Page_Bytes)));
   package Surface_IO is new Intel_GPU_Native_GGTT
     (Publication_Ready, Intel_GPU_GGTT_Mapping.Bytes, Surface_Write_Allowed);
   procedure Prepare_Surface (First, Bytes : Unsigned_64; Success : out Boolean) is
   begin
      Success := False;
      if Bound or else not Active.Ready or else Bytes /= Active.Bytes or else
        not Surface_Range_Allowed (First, Bytes)
      then return; end if;
      --  The display engine does not snoop the CPU caches.
      if not Intel_GPU_DMA_Cache.Flush_Range (Active.CPU_Address, Bytes) then return; end if;
      Active_GPU := First;
      Bound := True;
      Success := True;
   end Prepare_Surface;
   Surface_Limit_Bytes : constant := Intel_GPU_Physical_Extents.Capacity;
   package Surface_Publication is new Intel_GPU_GGTT_Publish
     (Surface_Range_Allowed, Prepare_Surface, Surface_IO.Read_PTE,
      Surface_IO.Write_PTE, Invalidate, Surface_Limit_Bytes,
      Resolve_Page => Surface_Page);
   use type Surface_Publication.Result;
   --  VT-d scanout alignment, which also covers plane 1's 16 KiB.
   Surface_Alignment : constant := CP.VTd_Base_Alignment;

   procedure Publish
     (Attempt : in out Surface_Publication.Attempt;
      Ledger : in out Intel_GPU_GGTT_Reservations.Ledger;
      Backing : Intel_GPU_Buffer_Reply.Backing; GPU : out Unsigned_64;
      Status : out Surface_Publication.Result) is
   begin
      GPU := 0;
      Active := Backing;
      Active_Key := (if Backing.Ready then Intel_GPU_Buffer_Reply.Page_Address (Backing, 0) else 0);
      Bound := False;
      Surface_Publication.Publish_Available
        (Attempt, Ledger, Active_Key, (if Backing.Ready then Backing.Bytes else 0),
         Surface_Alignment, GPU, Status);
      Bound := False;
      Active := (Ready => False);
      Active_Key := 0;
   end Publish;

   function Describe (Value : Surface_Publication.Result) return String is
     (case Value is
        when Surface_Publication.Published => "PUBLISHED",
        when Surface_Publication.Quarantined => "QUARANTINED",
        when Surface_Publication.Protected_Range => "PROTECTED-RANGE",
        when Surface_Publication.Reservation_Failed => "NO-FREE-RUNTIME-RANGE",
        when Surface_Publication.Read_Failed => "READ-FAILED",
        when Surface_Publication.Prepare_Failed => "PREPARE-FAILED",
        when Surface_Publication.Rejected => "REJECTED");

   function Hex (Value : Unsigned_64) return String is
      Digits_Text : constant String := "0123456789ABCDEF";
      Text : String (1 .. 8);
      Rest : Unsigned_64 := Value;
   begin
      for I in reverse Text'Range loop
         Text (I) := Digits_Text (Natural (Rest and 15) + 1);
         Rest := Shift_Right (Rest, 4);
      end loop;
      return Text;
   end Hex;

   ---------------------------------------------------------------------------
   procedure Register_Service is
      Authority : constant CuBit.Handles.Startup.Optional_Notification :=
        Startup.Registration;
      Result : constant Unsigned_64 :=
        (if Authority.Present then registerDriver (DRIVER_GPU, Authority.Value)
         else Unsigned_64'Last);
   begin
      Log ("intel-gpu: GPU service registration " &
           (if not Authority.Present then "not granted (another GPU service)"
            elsif Result = Unsigned_64'Last then "REFUSED" else "accepted") &
           " (display executor answers display.svc only)");
   end Register_Service;

   ---------------------------------------------------------------------------
   --  DISP-002/004/005: what the firmware lit, the monitor on it (EDID over
   --  GMBUS), and which of its modes this engine can drive. Boot only,
   --  before the request loop (the page grants poll the broker).
   ---------------------------------------------------------------------------
   package R renames Intel_GPU_Display_Registers;
   package DD renames Intel_GPU_Display_Decode;
   package C renames CuBit.Monitor_EDID.Catalog;
   package MA renames Intel_GPU_Mode_Admission;
   package MP renames Intel_GPU_Modeset_Plan;
   package MPages renames Intel_GPU_Modeset_Pages;
   package OD renames CuBit.Output_Discovery;
   package OM renames CuBit.Output_Modes;
   package TT renames Intel_GPU_Transcoder_Timing;
   use type DD.Signal_Mode, DD.Crystal, MA.Verdict, R.DDI_Port, OM.Rate_Choice;
   package Readout is new Intel_GPU_Display_Readout (Read_MMIO, Log);
   Display_State : Readout.Snapshot;
   Lit : Readout.Lit_Output;

   function Transcoder_Of (Item : Topology.Pipe) return R.Transcoder is
     (R.Transcoder'Val (Topology.Pipe'Pos (Item)));
   function Modeset_Page_Of (Item : R.Transcoder) return MPages.Transcoder_Page is
     (MPages.Page'Val (MPages.Page'Pos (MPages.Transcoder_A) + R.Transcoder'Pos (Item)));

   --  A register through one of the modeset pages, when it is mapped.
   function Modeset_Address (Item : MPages.Page; Offset : Unsigned_32) return Unsigned_64 is
     (if Display_Owner and then Intel_GPU_Modeset_Mapping.Ready (Item) and then
         Unsigned_64 (Offset) >= MPages.Offset (Item) and then
         Unsigned_64 (Offset) < MPages.Offset (Item) + MPages.Page_Bytes and then Offset mod 4 = 0
      then MPages.Address (Item) + (Unsigned_64 (Offset) - MPages.Offset (Item)) else 0);

   procedure Store (Address : Unsigned_64; Value : Unsigned_32; Written : out Boolean) is
   begin
      Written := False;
      if Address = 0 then return; end if;
      declare
         Register : Unsigned_32 with Import, Volatile_Full_Access,
           Address => To_Address (Integer_Address (Address));
      begin
         Register := Value;
         Written := True;
      end;
   end Store;

   procedure GMBUS_Read (Offset : R.Register_Offset; Value : out Unsigned_32) is
      Address : constant Unsigned_64 := Modeset_Address (MPages.GMBUS, Offset);
   begin
      if Address = 0 then
         Value := Unsigned_32'Last;
         return;
      end if;
      declare
         Register : Unsigned_32 with Import, Volatile_Full_Access,
           Address => To_Address (Integer_Address (Address));
      begin
         Value := Register;
      end;
   end GMBUS_Read;
   procedure GMBUS_Write (Offset : R.Register_Offset; Value : Unsigned_32; Written : out Boolean) is
   begin
      Store (Modeset_Address (MPages.GMBUS, Offset), Value, Written);
   end GMBUS_Write;
   procedure GMBUS_Clock (Value : out Unsigned_64) is
      Reading : constant CuBit.Monotonic.Reading := CuBit.Monotonic.Read;
   begin
      Value := (if Reading.Available then Reading.Microseconds else Unsigned_64'Last);
   end GMBUS_Clock;
   package DDC is new Intel_GPU_GMBUS (GMBUS_Read, GMBUS_Write, GMBUS_Clock);
   use type DDC.Status;

   --  DP/eDP: the AUX channel of the lit port, through PHY page 0 (0x64000,
   --  Intel_GPU_PHY_Pages), only that channel's control and data words.
   AUX_First : constant := 16#6_4010#;
   AUX_Stride : constant := 16#100#;
   AUX_Words : constant := 6;
   function AUX_Address (Offset : Unsigned_32) return Unsigned_64 is
     (if Display_Owner and then Intel_GPU_PHY_Mapping.Ready and then Lit.Found and then
         Offset >= AUX_First + AUX_Stride * R.DDI_Port'Pos (Lit.Port) and then
         Offset < AUX_First + AUX_Stride * R.DDI_Port'Pos (Lit.Port) + 4 * AUX_Words and then
         Offset mod 4 = 0
      then Intel_GPU_PHY_Pages.Virtual_Base + Unsigned_64 (Offset - R.DDI_BUF_CTL_A) else 0);
   procedure AUX_Read (Offset : R.Register_Offset; Value : out Unsigned_32) is
      Address : constant Unsigned_64 := AUX_Address (Offset);
   begin
      if Address = 0 then
         Value := Unsigned_32'Last;
         return;
      end if;
      declare
         Register : Unsigned_32 with Import, Volatile_Full_Access,
           Address => To_Address (Integer_Address (Address));
      begin
         Value := Register;
      end;
   end AUX_Read;
   procedure AUX_Write (Offset : R.Register_Offset; Value : Unsigned_32; Written : out Boolean) is
   begin
      Store (AUX_Address (Offset), Value, Written);
   end AUX_Write;
   package AUX is new Intel_GPU_DP_AUX (AUX_Read, AUX_Write, GMBUS_Clock);
   use type AUX.Status;
   function Channel_Of (Port : R.DDI_Port) return AUX.Channel is
     (AUX.Channel'Val (R.DDI_Port'Pos (Port)));

   function Pin_Of (Port : R.DDI_Port) return DDC.Pin is
     (case Port is
        when R.Port_A | R.Port_C => DDC.Pin_DDI_A, when R.Port_B => DDC.Pin_DDI_B,
        when R.Port_TC1 => DDC.Pin_TC1, when R.Port_TC2 => DDC.Pin_TC2,
        when R.Port_TC3 => DDC.Pin_TC3, when R.Port_TC4 => DDC.Pin_TC4);

   --  The monitor's EDID: the base block and every extension it declares.
   EDID_Attempts : constant := 3;
   EDID_Base : C.Block := [others => 0];
   EDID_Extensions : C.Block_Array (1 .. C.Extension_Count'Last) := [others => [others => 0]];
   Extensions_Read : C.Extension_Count := 0;
   Monitor_Known : Boolean := False;
   Monitor : C.Identity;
   Monitor_Size : C.Physical_Size;
   Sink : C.Sink_Limits;
   type Mode_List_Access is access C.Mode_List;
   type Verdict_Array_Access is access MA.Verdict_Array;
   Modes : Mode_List_Access;
   Verdicts : Verdict_Array_Access;
   --  The mode to offer (Intel_GPU_Mode_Admission.Best); zero when none.
   Best_Mode : Natural := 0;
   --  The listed mode the pipe runs (Intel_GPU_Mode_Admission.Running on the
   --  readout, then each applied change) and the one the firmware left;
   --  zero when the timing is not one the monitor lists.
   Live_Mode, Firmware_Mode : Natural := 0;
   Facts : MA.Facts;
   --  Catalog revision: bumped by every applied mode change.
   Output_Revision : OD.Catalog_Revision := 1;

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;
   function Millihertz_Text (Value : Unsigned_64) return String is
      Whole : constant String := Unsigned_64'Image (Value / 1000);
      Fraction : constant String := Unsigned_64'Image (1000 + Value mod 1000);
   begin
      return Whole (Whole'First + 1 .. Whole'Last) & "." & Fraction (Fraction'First + 2 .. Fraction'Last);
   end Millihertz_Text;
   function Mode_Text (Mode : CuBit.Monitor_EDID.Timing) return String is
     (Image (Mode.Width) & "x" & Image (Mode.Height) & "@" &
      Millihertz_Text (CuBit.Monitor_EDID.Refresh_Millihertz (Mode)) & " " &
      Image (Natural (Mode.Clock) * 10) & " kHz");
   function Source_Name (Item : C.Mode_Source) return String is
     (case Item is
        when C.Base_Detailed => "base-dtd", when C.Extension_Detailed => "cta-dtd",
        when C.DisplayID_Detailed => "displayid",
        when C.Video_Code => "cta-vic", when C.Established => "established",
        when C.Standard => "standard");

   procedure Log_Block (Index : Natural; Data : C.Block) is
      Digits_Text : constant String := "0123456789abcdef";
      Line : String (1 .. 64);
   begin
      for Row in 0 .. 3 loop
         for Col in 0 .. 31 loop
            Line (2 * Col + 1) := Digits_Text (Natural (Data (Row * 32 + Col) / 16) + 1);
            Line (2 * Col + 2) := Digits_Text (Natural (Data (Row * 32 + Col) mod 16) + 1);
         end loop;
         Log ("intel-gpu: EDID block " & Image (Index) & " row " & Image (Row) & " " & Line);
      end loop;
   end Log_Block;

   package PD renames Intel_GPU_Port_Detection;
   use type PD.Port_State, PD.Sense, PD.EDID_Outcome, PD.EDID_Channel, PD.Connector;

   --  The typed outcome of one GMBUS or AUX block read.
   function Outcome_Of is new Intel_GPU_GMBUS_Outcome (DDC);
   function Outcome_Of (Status : AUX.Status; Good : Boolean) return PD.EDID_Outcome is
     (case Status is
        when AUX.OK => (if Good then PD.Read_Valid else PD.Bad_Checksum),
        when AUX.NAK | AUX.Short_Reply | AUX.Receive_Error => PD.No_Answer,
        when AUX.Not_Writable => PD.Not_Permitted,
        when AUX.Busy | AUX.Timeout | AUX.Defer_Exhausted => PD.Timed_Out);

   --  One EDID block of Port over GMBUS (HDMI/DVI, the port's default DDC
   --  pin) or AUX (DP/eDP, the lit port only), with retries.
   procedure Read_Block (Port : R.DDI_Port; Over_AUX : Boolean; Index : DDC.EDID_Block_Index;
                         Data : out C.Block; Outcome : out PD.EDID_Outcome) is
      Buffer : DDC.Bytes (1 .. DDC.EDID_Block_Bytes);
      Wire : AUX.Bytes (1 .. AUX.EDID_Block_Bytes);
      Status : DDC.Status := DDC.NAK;
      AUX_Status : AUX.Status := AUX.NAK;
      Fatal : Boolean;
      Good : Boolean := False;
   begin
      Data := [others => 0];
      Outcome := PD.Not_Read;
      for Attempt in 1 .. EDID_Attempts loop
         Good := False;
         if Over_AUX then
            AUX.Read_EDID_Block (Channel_Of (Port), Index, Wire, AUX_Status);
            if AUX_Status = AUX.OK then
               for I in Data'Range loop
                  Data (I) := Wire (I + 1);
               end loop;
               Good := C.Valid_Checksum (Data);
            end if;
            Fatal := AUX_Status = AUX.Not_Writable;
            Outcome := Outcome_Of (AUX_Status, Good);
            Log ("intel-gpu: EDID block " & Image (Index) & " attempt " & Image (Attempt) & " aux " &
                 AUX.Name (AUX_Status) & (if AUX_Status = AUX.OK then " checksum " &
                   (if Good then "ok" else "BAD") else ""));
         else
            DDC.Read_EDID_Block (Pin_Of (Port), Index, Buffer, Status);
            if Status = DDC.OK then
               for I in Data'Range loop
                  Data (I) := Buffer (I + 1);
               end loop;
               Good := C.Valid_Checksum (Data);
            end if;
            Fatal := Status = DDC.Not_Writable;
            Outcome := Outcome_Of (Status, Good);
            Log ("intel-gpu: EDID block " & Image (Index) & " attempt " & Image (Attempt) & " gmbus " &
                 DDC.Name (Status) & (if Status = DDC.OK then " checksum " &
                   (if Good then "ok" else "BAD") else ""));
         end if;
         exit when Good or else Fatal;
      end loop;
   end Read_Block;

   function To_Admission (Item : MA.Verdict) return OM.Admission is
     (case Item is
        when MA.Admitted => OM.Admitted,
        when MA.Not_Digital_Separate_Sync => OM.Sync_Unsupported,
        when MA.Type_C_Port => OM.Port_Unsupported,
        when MA.DisplayPort_Link_Unsupported => OM.Link_Unsupported,
        when MA.Above_Source_TMDS => OM.Above_Source_Clock,
        when MA.Above_Sink_TMDS => OM.Above_Sink_Clock,
        when MA.In_Combo_Clock_Hole => OM.Clock_Hole,
        when MA.Needs_Scrambling_Without_SCDC => OM.Needs_Scrambling,
        when MA.Needs_Higher_CDCLK => OM.Needs_Higher_CD_Clock);

   --  The scanout row bytes for a width (64-byte aligned, PLANE_STRIDE).
   function Pitch_For (Width : Positive) return Positive is
     ((Width * 4 + MP.Stride_Unit - 1) / MP.Stride_Unit * MP.Stride_Unit);

   --  The flip clock's scan geometry (LAT-002) for a transcoder timing: the
   --  scanline lead is i915's intel_crtc_scanline_offset (2 for HDMI).
   function Scan_Geometry_Of (Item : TT.Timing; Mode : DD.Signal_Mode)
     return Intel_GPU_Vblank_Clock.Scan_Geometry is
     ((Total => Natural'Min (Item.Vertical.Total, Intel_GPU_Vblank_Clock.Maximum_Lines),
       Blank_Start => Natural'Min (Item.Vertical.Blank_Start, Intel_GPU_Vblank_Clock.Maximum_Lines - 1),
       Lead => (if Mode = DD.HDMI then Intel_GPU_Vblank_Clock.Scanline_Lead_HDMI
                else Intel_GPU_Vblank_Clock.Scanline_Lead_Other)));

   procedure Identify (Register_Base : Unsigned_64) is
      Pixel : DD.Clock_kHz := 0;
   begin
      Readout.Capture (Display_State);
      Readout.Describe (Display_State);
      Lit := Readout.Lit (Display_State, Transcoder_Of (Selection.Pipe));
      if not Lit.Found then
         Log ("intel-gpu: lit output: transcoder " & FO.Pipe_Name (Selection.Pipe) &
              " has no enabled DDI function; no EDID read");
         return;
      end if;
      Pixel := Lit.Pixel_kHz;
      Log ("intel-gpu: lit output pipe " & FO.Pipe_Name (Selection.Pipe) & " port " &
           Readout.Port_Name (Lit.Port) & " " & Readout.Mode_Name (Lit.Mode) & " " &
           Image (Lit.Timing.Horizontal.Active) & "x" & Image (Lit.Timing.Vertical.Active) &
           " pixel_khz=" & Image (Pixel) &
           (if Pixel /= 0 then " refresh=" & Millihertz_Text (TT.Refresh_Millihertz (Lit.Timing, Pixel))
            else "") &
           " " & R.Combo_PLL'Image (Lit.PLL) & " cdclk_khz=" & Image (Display_State.CDCLK_kHz));
      --  Pages for DDC now and a mode change later: GMBUS, the lit
      --  transcoder, the combo PLL configuration.
      Log ("intel-gpu: modeset page GMBUS " &
           Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Register_Base, MPages.GMBUS));
      if R.Is_Combo (Lit.Port) then
         Log ("intel-gpu: modeset page transcoder " & R.Transcoder'Image (Transcoder_Of (Selection.Pipe)) &
              " " & Intel_GPU_Modeset_Mapping.Prepare
                (Display_Owner, Register_Base, Modeset_Page_Of (Transcoder_Of (Selection.Pipe))));
         Log ("intel-gpu: modeset page PLL configuration " &
              Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Register_Base, MPages.PLL_Configuration));
      end if;
      declare
         Outcome : PD.EDID_Outcome;
         Over_AUX : constant Boolean := Lit.Mode in DD.DP_SST | DD.DP_MST;
      begin
         if Over_AUX then
            declare
               Caps : AUX.Bytes (1 .. 3);
               Status : AUX.Status;
            begin
               AUX.Read_DPCD (Channel_Of (Lit.Port), 0, Caps, Status);
               Log ("intel-gpu: DPCD port " & Readout.Port_Name (Lit.Port) & " aux " & AUX.Name (Status) &
                    " rev=" & Readout.Hex (Unsigned_32 (Caps (1))) &
                    " max_link_rate=" & Readout.Hex (Unsigned_32 (Caps (2))) &
                    " max_lanes=" & Readout.Hex (Unsigned_32 (Caps (3))));
            end;
            Log ("intel-gpu: EDID port " & Readout.Port_Name (Lit.Port) & " over AUX (I2C-over-AUX)");
         else
            Log ("intel-gpu: EDID port " & Readout.Port_Name (Lit.Port) & " GMBUS pin " &
                 Image (Natural (DDC.Pin_Code (Pin_Of (Lit.Port)))) & " (i915 default DDC pin; no VBT)");
         end if;
         Read_Block (Lit.Port, Over_AUX, 0, EDID_Base, Outcome);
         if Outcome /= PD.Read_Valid then
            Log ("intel-gpu: EDID unavailable; the firmware mode stays");
            return;
         end if;
         Log_Block (0, EDID_Base);
         for E in 1 .. C.Extensions_Declared (EDID_Base) loop
            Read_Block (Lit.Port, Over_AUX, E, EDID_Extensions (E), Outcome);
            exit when Outcome /= PD.Read_Valid;
            Log_Block (E, EDID_Extensions (E));
            Extensions_Read := E;
         end loop;
      end;
      Monitor_Known := True;
      Monitor := C.Identify (EDID_Base);
      Monitor_Size := C.Size_Of (EDID_Base);
      Sink := C.Limits (EDID_Base, EDID_Extensions (1 .. Extensions_Read));
      Modes := new C.Mode_List (C.Capacity (Extensions_Read));
      C.Collect (EDID_Base, EDID_Extensions (1 .. Extensions_Read), Modes.all);
      Log ("intel-gpu: monitor name=" & Monitor.Name.Text (1 .. Monitor.Name.Length) & " vendor=" &
           Monitor.Vendor & " product=" & Readout.Hex (Unsigned_32 (Monitor.Product)) &
           " serial=" & Readout.Hex (Monitor.Serial) & " year=" & Image (Monitor.Year) &
           " size=" & Image (Monitor_Size.Width_MM) & "x" & Image (Monitor_Size.Height_MM) & "mm" &
           " extensions=" & Image (Extensions_Read) & "/" & Image (C.Extensions_Declared (EDID_Base)));
      Log ("intel-gpu: monitor sink hdmi=" & Boolean'Image (Sink.HDMI) & " max_tmds_khz=" &
           Image (Sink.Max_TMDS) & " scdc=" & Boolean'Image (Sink.SCDC) & " max_pixel_khz=" &
           Image (Sink.Max_Pixel_Clock));
      Facts := (Port => Lit.Port,
                Link => (case Lit.Mode is
                           when DD.DP_SST | DD.DP_MST => MA.DisplayPort_Link,
                           when others => MA.TMDS_Link (Sink)),
                Sink => Sink,
                CDCLK => Natural'Min (Display_State.CDCLK_kHz, MA.CD_Clock_kHz'Last));
      Verdicts := new MA.Verdict_Array'(MA.Judge_All (Modes.all, Facts));
      for I in 1 .. Modes.Count loop
         Log ("intel-gpu: mode " & Image (I) & " " & Mode_Text (Modes.Items (I).Timing) & " " &
              Source_Name (Modes.Items (I).Source) &
              (if Modes.Items (I).Code /= 0 then " vic " & Image (Modes.Items (I).Code) else "") &
              (if Modes.Items (I).Preferred then " preferred" else "") &
              (if Modes.Items (I).Native then " native" else "") &
              " -> " & MA.Name (Verdicts (I)));
      end loop;
      Live_Mode := MA.Running
        (Modes.all, (Width => Lit.Timing.Horizontal.Active, Height => Lit.Timing.Vertical.Active,
                     Total_Width => Lit.Timing.Horizontal.Total, Total_Height => Lit.Timing.Vertical.Total,
                     Pixel => Natural'Min (Pixel, MA.Clock_kHz'Last)));
      Firmware_Mode := Live_Mode;
      Log ("intel-gpu: running mode " &
           (if Live_Mode = 0 then "not listed by the monitor"
            else Image (Live_Mode) & " " & Mode_Text (Modes.Items (Live_Mode).Timing)));
      Best_Mode := MA.Best (Modes.all, Verdicts.all);
      if Best_Mode = 0 then
         Log ("intel-gpu: no admitted mode; the firmware mode stays");
      else
         declare
            M : CuBit.Monitor_EDID.Timing renames Modes.Items (Best_Mode).Timing;
            DPI : constant Natural :=
              (if Monitor_Size.Width_MM = 0 then 0
               else (M.Width * 254 + Monitor_Size.Width_MM * 5) / (Monitor_Size.Width_MM * 10));
         begin
            Log ("intel-gpu: best mode " & Mode_Text (M) & " firmware=" &
                 Image (Selection.Shape.Width) & "x" & Image (Selection.Shape.Height) &
                 (if DPI /= 0 then " dpi=" & Image (DPI) else "") &
                 (if M.Width = Selection.Shape.Width and then M.Height = Selection.Shape.Height
                  then " (the firmware size)" else " (a mode change can switch to it)"));
         end;
      end if;
   end Identify;

   ---------------------------------------------------------------------------
   --  DISP-009/010 step 1: every port the platform has, whether a monitor
   --  is attached (hot-plug live state, read only) and, for one that is
   --  attached but not lit, its EDID over the port's default DDC pin. No
   --  port is lit here: lighting one is DISP-010.
   ---------------------------------------------------------------------------
   type Port_Record is record
      Sense : PD.Port_Sense;
      Channel : PD.EDID_Channel := PD.No_Channel;
      Outcome : PD.EDID_Outcome := PD.Not_Read;
      State : PD.Port_State := PD.Disconnected;
      Kind : PD.Connector := PD.Unknown_Connector;
      Identity : C.Identity;
      Size : C.Physical_Size;
      Modes : Mode_List_Access;
      Verdicts : Verdict_Array_Access;
      --  The mode to advertise: the best admitted one, else the monitor's
      --  first listed (its preferred); zero when it lists none.
      Advertised : Natural := 0;
   end record;
   Ports : array (PD.Port) of Port_Record;
   Hotplug_Words : PD.Hotplug_Words;

   --  The port the firmware lit, when it is one of the platform's.
   function Lit_Port (Item : PD.Port) return Boolean is
     (Lit.Found and then Lit.Port = PD.DDI_Of (Item));
   --  The lit port's connector from its DDI function. Port A carries the
   --  panel (eDP) on mobile ADL-P/N boards; the VBT would say so for sure.
   function Lit_Connector return PD.Connector is
     (if not Lit.Found then PD.Unknown_Connector
      else (case Lit.Mode is
              when DD.HDMI => PD.HDMI, when DD.DVI => PD.DVI,
              when DD.DP_SST | DD.DP_MST =>
                (if Lit.Port = R.Port_A then PD.Embedded_DisplayPort else PD.DisplayPort),
              when DD.Unknown => PD.Unknown_Connector));
   --  An unlit port's output number on the GPU endpoint (the lit output is
   --  zero): fixed per port, so it survives a re-detection.
   function Native_Of (Item : PD.Port) return OD.Native_Output_Number is
     (OD.Native_Output_Number (PD.Port'Pos (Item) + 1));
   function To_Connector (Item : PD.Connector) return OD.Connector_Kind is
     (case Item is
        when PD.Unknown_Connector => OD.Unknown_Connector, when PD.HDMI => OD.HDMI,
        when PD.DVI => OD.DVI, when PD.DisplayPort => OD.DisplayPort,
        when PD.Embedded_DisplayPort => OD.Embedded_DisplayPort);

   function Identity_Text (Item : C.Identity; Size : C.Physical_Size) return String is
     (Item.Vendor & "-" & Readout.Hex (Unsigned_32 (Item.Product)) & " '" &
      Item.Name.Text (1 .. Item.Name.Length) & "' " &
      Image (Size.Width_MM) & "x" & Image (Size.Height_MM) & "mm");

   --  The base block over Item's default DDC pin (Intel_GPU_Port_Scan).
   Scan_Register_Base : Unsigned_64 := 0;
   procedure Read_DDC_Base (Item : PD.Port; Base : out C.Block; Outcome : out PD.EDID_Outcome) is
   begin
      if not Intel_GPU_Modeset_Mapping.Ready (MPages.GMBUS) then
         Log ("intel-gpu: modeset page GMBUS " &
              Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.GMBUS));
      end if;
      Log ("intel-gpu: EDID port " & PD.Port_Name (Item) & " GMBUS pin " &
           Image (Natural (DDC.Pin_Code (Pin_Of (PD.DDI_Of (Item))))) & " (i915 default DDC pin; no VBT)");
      Read_Block (PD.DDI_Of (Item), False, 0, Base, Outcome);
   end Read_DDC_Base;
   package Scan is new Intel_GPU_Port_Scan (Read_MMIO, Lit_Port, Read_DDC_Base);

   --  An attached unlit port's monitor (its base block read): the
   --  extensions, then its modes with this engine's verdicts (shown in
   --  Settings, never applied).
   procedure Read_Port_Monitor (Item : PD.Port; Base : C.Block) is
      Entry_Of : Port_Record renames Ports (Item);
      Extensions : C.Block_Array (1 .. C.Extension_Count'Last);
      Read_Count : C.Extension_Count := 0;
      Sink_Of : C.Sink_Limits;
      Outcome : PD.EDID_Outcome;
   begin
      Log_Block (0, Base);
      for E in 1 .. C.Extensions_Declared (Base) loop
         Read_Block (PD.DDI_Of (Item), False, E, Extensions (E), Outcome);
         exit when Outcome /= PD.Read_Valid;
         Log_Block (E, Extensions (E));
         Read_Count := E;
      end loop;
      Entry_Of.Identity := C.Identify (Base);
      Entry_Of.Size := C.Size_Of (Base);
      Sink_Of := C.Limits (Base, Extensions (1 .. Read_Count));
      Entry_Of.Kind := PD.Connector_Of
        (Entry_Of.Sense, Entry_Of.Outcome,
         PD.Interface_Of (Base (PD.EDID_Revision_Byte), Base (PD.EDID_Video_Input_Byte)), Sink_Of.HDMI);
      Entry_Of.Modes := new C.Mode_List (C.Capacity (Read_Count));
      C.Collect (Base, Extensions (1 .. Read_Count), Entry_Of.Modes.all);
      Entry_Of.Verdicts := new MA.Verdict_Array'(MA.Judge_All
        (Entry_Of.Modes.all,
         (Port => PD.DDI_Of (Item), Link => MA.TMDS_Link (Sink_Of), Sink => Sink_Of,
          CDCLK => Natural'Min (Display_State.CDCLK_kHz, MA.CD_Clock_kHz'Last))));
      Entry_Of.Advertised := MA.Best (Entry_Of.Modes.all, Entry_Of.Verdicts.all);
      if Entry_Of.Advertised = 0 and then Entry_Of.Modes.Count > 0 then
         Entry_Of.Advertised := 1;
      end if;
      for I in 1 .. Entry_Of.Modes.Count loop
         Log ("intel-gpu: port " & PD.Port_Name (Item) & " mode " & Image (I) & " " &
              Mode_Text (Entry_Of.Modes.Items (I).Timing) &
              (if Entry_Of.Modes.Items (I).Preferred then " preferred" else "") &
              " -> " & MA.Name (Entry_Of.Verdicts (I)) & " (not lit)");
      end loop;
   end Read_Port_Monitor;

   procedure Detect_Ports (Register_Base : Unsigned_64) is
      Counts : array (PD.Port_State) of Natural := [others => 0];
      Found : Scan.Results;
      Blocks : Scan.Bases;
   begin
      Scan_Register_Base := Register_Base;
      Scan.Capture (Hotplug_Words);
      Log ("intel-gpu: hotplug SDEISR=" & Readout.Hex (Hotplug_Words.South_Live) &
           " SHOTPLUG_CTL_DDI=" & Readout.Hex (Hotplug_Words.South_DDI_Control) &
           " SHOTPLUG_CTL_TC=" & Readout.Hex (Hotplug_Words.South_TC_Control) &
           " DE_HPD_ISR=" & Readout.Hex (Hotplug_Words.North_Live) &
           " TC_HOTPLUG_CTL=" & Readout.Hex (Hotplug_Words.North_TC_Control) &
           " TBT_HOTPLUG_CTL=" & Readout.Hex (Hotplug_Words.North_TBT_Control));
      Scan.Scan (Hotplug_Words, Found, Blocks);
      for P in PD.Port loop
         declare
            Entry_Of : Port_Record renames Ports (P);
         begin
            Entry_Of := (Sense => Found (P).Sense, Channel => Found (P).Channel,
                         Outcome => Found (P).Outcome, State => Found (P).State, others => <>);
            if Entry_Of.Outcome = PD.Read_Valid then
               Read_Port_Monitor (P, Blocks (P));
            end if;
            if Entry_Of.State = PD.Lit then
               Entry_Of.Kind := Lit_Connector;
            elsif Entry_Of.Kind = PD.Unknown_Connector then
               Entry_Of.Kind := PD.Connector_Of
                 (Entry_Of.Sense, Entry_Of.Outcome, PD.Undefined_Interface, False);
            end if;
            Counts (Entry_Of.State) := Counts (Entry_Of.State) + 1;
            Log ("intel-gpu: port " & PD.Port_Name (P) & " (" & PD.PHY_Name (P) & ") " &
                 (if Entry_Of.State = PD.Disconnected then ""
                  else PD.Connector_Name (Entry_Of.Kind) & " ") &
                 (case Entry_Of.State is
                    when PD.Lit => "lit (firmware)",
                    when PD.Connected_Not_Lit => "connected (not lit)",
                    when PD.Disconnected => "disconnected") &
                 (if Entry_Of.State = PD.Lit and then Monitor_Known
                  then " edid=" & Identity_Text (Monitor, Monitor_Size)
                  elsif Entry_Of.Outcome = PD.Read_Valid
                  then " edid=" & Identity_Text (Entry_Of.Identity, Entry_Of.Size)
                  elsif Entry_Of.Outcome /= PD.Not_Read
                  then " edid=" & PD.Outcome_Name (Entry_Of.Outcome)
                  else "") &
                 " live=" & PD.Sense_Name (Entry_Of.Sense.Live) &
                 (if Entry_Of.Sense.Live = PD.Sink then "/" & PD.Path_Name (Entry_Of.Sense.Path) else ""));
         end;
      end loop;
      Log ("intel-gpu: ports" & Natural'Image (PD.Port'Pos (PD.Port'Last) + 1) &
           ": lit" & Natural'Image (Counts (PD.Lit)) &
           ", connected-not-lit" & Natural'Image (Counts (PD.Connected_Not_Lit)) &
           ", disconnected" & Natural'Image (Counts (PD.Disconnected)) &
           " (detection only: no port is lit; default DDC pins, no VBT)");
   end Detect_Ports;

   procedure Select_Output
     (Planes : FO.Primaries; Table_Bytes, Register_Base : Unsigned_64)
   is
      --  The firmware framebuffer (kernel system facts publication).
      Firmware : constant CuBit.System_Facts.SP.Framebuffer_Geometry :=
        CuBit.System_Facts.Framebuffer;
      Bits : constant Unsigned_64 := Firmware.Bits_Per_Pixel;
   begin
      Active_Pipes := 0;
      for P in Topology.Pipe loop
         if Planes (P).Collected and then
           (Planes (P).Before.Control and Plane_Enable_Bit) /= 0
         then
            Active_Pipes := Active_Pipes + 1;
         end if;
      end loop;
      Selection := FO.Select_Output
        (Planes, Table_Bytes, Firmware.Width, Firmware.Height, Firmware.Pitch);
      if Selection.State = FO.Selected and then Bits /= Framebuffer_Bits then
         Selection := (State => FO.Invalid_Framebuffer);
      end if;
      if Selection.State /= FO.Selected then
         Log ("intel-gpu: firmware output " & FO.Name (Selection.State) &
              "; display keeps the firmware framebuffer without planes");
         Detect_Ports (Register_Base);
         return;
      end if;
      Page := Topology.Pipe'Pos (Selection.Pipe);
      Log ("intel-gpu: firmware output pipe " & FO.Pipe_Name (Selection.Pipe) &
           Positive'Image (Selection.Shape.Width) & " x" &
           Positive'Image (Selection.Shape.Height) & " pitch" &
           Natural'Image (Selection.Shape.Pitch) & " surface=" &
           Hex (Unsigned_64 (Selection.Surface)) & " ctl=" &
           Hex (Unsigned_64 (Selection.Control)));
      Log ("intel-gpu: pipe " & FO.Pipe_Name (Selection.Pipe) & " register page " &
           Intel_GPU_Pipe_Mapping.Prepare (Display_Owner, Register_Base, Page));
      Identify (Register_Base);
      Detect_Ports (Register_Base);
   end Select_Output;

   function Output_Selected return Boolean is (Selection.State = FO.Selected);

   procedure Log_DDB (Label : String; Item : Cursor.DDB_Snapshot) is
      function Words (W : DDB.Watermarks) return String is
        (Hex (Unsigned_64 (W (DDB.Level_0))) & " " & Hex (Unsigned_64 (W (DDB.Level_1))) & " " &
         Hex (Unsigned_64 (W (DDB.Level_2))) & " " & Hex (Unsigned_64 (W (DDB.Level_3))) & " " &
         Hex (Unsigned_64 (W (DDB.Level_4))) & " " & Hex (Unsigned_64 (W (DDB.Level_5))) &
         " sagv=" & Hex (Unsigned_64 (W (DDB.SAGV))) &
         " sagv-trans=" & Hex (Unsigned_64 (W (DDB.SAGV_Transition))) &
         " trans=" & Hex (Unsigned_64 (W (DDB.Transition))));
   begin
      Log ("intel-gpu: DDB " & Label & " plane1 buf=" & Hex (Unsigned_64 (Item.Plane_Buffer)) &
           " planes2-5=" & Hex (Unsigned_64 (Item.Other_Buffers (2))) & " " &
           Hex (Unsigned_64 (Item.Other_Buffers (3))) & " " &
           Hex (Unsigned_64 (Item.Other_Buffers (4))) & " " &
           Hex (Unsigned_64 (Item.Other_Buffers (5))) &
           " cursor buf=" & Hex (Unsigned_64 (Item.Cursor_Buffer)) &
           " surf=" & Hex (Unsigned_64 (Item.Plane_Surface)));
      Log ("intel-gpu: DDB " & Label & " plane1 wm=" & Words (Item.Plane_WM));
      Log ("intel-gpu: DDB " & Label & " cursor wm=" & Words (Item.Cursor_WM));
   end Log_DDB;

   Cursor_Attempt : Surface_Publication.Attempt;
   Cursor_Staging : Intel_GPU_Buffer_Reply.Backing;
   Cursor_Active_Logged : Boolean := False;

   procedure Setup_Cursor
     (Ledger : in out Intel_GPU_GGTT_Reservations.Ledger;
      Backing : Intel_GPU_Buffer_Reply.Backing)
   is
      Surfaces : Intel_GPU_Buffer_Reply.Backing;
      GPU : Unsigned_64;
      Status : Surface_Publication.Result;
      Readiness : CS.Readiness;
   begin
      if not Output_Selected or else not Page_Ready then
         Log ("intel-gpu: hardware cursor unavailable (no firmware output page)");
         return;
      end if;
      if not Backing.Ready or else
        Backing.Bytes /= Staging_Bytes + Surfaces_Bytes + Guard_Bytes
      then
         Log ("intel-gpu: hardware cursor unavailable (backing)");
         return;
      end if;
      Surfaces := Intel_GPU_Buffer_Reply.Slice
        (Backing, Staging_Bytes, Surfaces_Bytes + Guard_Bytes);
      Publish (Cursor_Attempt, Ledger, Surfaces, GPU, Status);
      Log ("intel-gpu: cursor surfaces " & Describe (Status) & " gpu=" & Hex (GPU));
      if Status /= Surface_Publication.Published or else GPU > Unsigned_64 (Unsigned_32'Last) then
         return;
      end if;
      Cursor.Configure
        (Staging => Backing.CPU_Address,
         Surfaces_CPU => Backing.CPU_Address + Staging_Bytes,
         Surfaces_GGTT => Unsigned_32 (GPU),
         Pipe_Width => Selection.Shape.Width, Pipe_Height => Selection.Shape.Height,
         Single_Pipe => Active_Pipes <= 1, Result => Readiness);
      Log ("intel-gpu: DBUF S0..S3=" & Hex (Unsigned_64 (Read_MMIO (DBUF_Control (0)))) & " " &
           Hex (Unsigned_64 (Read_MMIO (DBUF_Control (1)))) & " " &
           Hex (Unsigned_64 (Read_MMIO (DBUF_Control (2)))) & " " &
           Hex (Unsigned_64 (Read_MMIO (DBUF_Control (3)))) &
           " active-pipes=" & Natural'Image (Active_Pipes));
      Log_DDB ("before", Cursor.Before);
      Log ("intel-gpu: cursor DDB plan " & DDB.Name (Cursor.Plan_State) &
           " plane-1 levels disabled=" & Natural'Image (Cursor.Plane_Levels_Disabled) &
           " -> " & CS.Readiness_Name (Readiness) &
           (if Readiness = CS.Ready_Driver_Allocation
            then " (cursor watermarks derived from plane-1 lines, method 2)"
            elsif Readiness = CS.Ready_Fallback_Watermark
            then " (fallback level-0 watermark)" else ""));
      if Readiness /= CS.Ready_Firmware_Watermark then
         Log_DDB ("after", Cursor.After);
      end if;
      if Cursor.Ready then
         Cursor_Staging := Intel_GPU_Buffer_Reply.Slice (Backing, 0, Staging_Bytes);
         Log ("intel-gpu: hardware cursor ready on pipe " & FO.Pipe_Name (Selection.Pipe) &
              " (scanout plane; relative pointers allowed)");
      else
         Log ("intel-gpu: hardware cursor unavailable (" & CS.Readiness_Name (Readiness) &
              "); pointer stays composited");
      end if;
   end Setup_Cursor;

   --  The largest frame the buffers must hold: the firmware mode's, or the
   --  largest admitted mode's that one scanout buffer can hold, when that
   --  is larger (a mode change, to any mode Settings offers, reuses them;
   --  a larger one is refused when asked for).
   function Frame_Bytes_Needed return Unsigned_64 is
      Largest : Unsigned_64 :=
        Unsigned_64 (Selection.Shape.Pitch) * Unsigned_64 (Selection.Shape.Height);
      Candidate : Unsigned_64;
   begin
      if Modes = null or else Verdicts = null then
         return Largest;
      end if;
      for I in 1 .. Modes.Count loop
         Candidate := Unsigned_64 (Pitch_For (Modes.Items (I).Timing.Width)) *
                      Unsigned_64 (Modes.Items (I).Timing.Height);
         if Verdicts (I) = MA.Admitted and then
           (Candidate + Page_Bytes - 1) / Page_Bytes + 1 <= Scanout_Arena_Pages
         then
            Largest := Unsigned_64'Max (Largest, Candidate);
         end if;
      end loop;
      return Largest;
   end Frame_Bytes_Needed;
   function Scanout_Pages return Natural is
     (if not Output_Selected then 0
      elsif (Frame_Bytes_Needed + Page_Bytes - 1) / Page_Bytes + 1 > Scanout_Arena_Pages then 0
      else Natural ((Frame_Bytes_Needed + Page_Bytes - 1) / Page_Bytes + 1));

   ---------------------------------------------------------------------------
   --  The output catalog, mode list and mode changes for display.svc
   --  (CuBit.Output_Discovery / CuBit.Output_Modes on the GPU endpoint).
   ---------------------------------------------------------------------------
   OP_Catalog : constant Unsigned_32 := OD.Code (OD.GPU_Backend, OD.Get_Catalog);
   OP_Description : constant Unsigned_32 := OD.Code (OD.GPU_Backend, OD.Get_Description);
   OP_Watch : constant Unsigned_32 := OM.Code (OD.GPU_Backend, OM.Watch);
   OP_Set_Mode : constant Unsigned_32 := OM.Code (OD.GPU_Backend, OM.Set_Mode);
   OP_List_Mode : constant Unsigned_32 := OM.Code (OD.GPU_Backend, OM.List_Mode);
   OP_Identify : constant Unsigned_32 := OM.Code (OD.GPU_Backend, OM.Identify);
   function Mode_Label (Label : Unsigned_32) return Boolean is
     (Label in OP_Catalog | OP_Description | OP_Watch | OP_Set_Mode | OP_List_Mode | OP_Identify);

   --  The EDID identity as Identify carries it (the catalog already maps a
   --  bad vendor letter or a non-printable name character to '?').
   function Identity_Of (Item : C.Identity) return OM.Monitor_Identity is
      Result : OM.Monitor_Identity;
   begin
      for I in 1 .. 3 loop
         if Item.Vendor (I) in 'A' .. 'Z' then
            Result.Vendor (I) := Item.Vendor (I);
         end if;
      end loop;
      Result.Product := Item.Product;
      Result.Serial := Item.Serial;
      Result.Name_Last := Item.Name.Length;
      for I in 1 .. Item.Name.Length loop
         if Item.Name.Text (I) in OM.Name_Character then
            Result.Name (I) := Item.Name.Text (I);
         else
            Result.Name (I) := '?';
         end if;
      end loop;
      return Result;
   end Identity_Of;

   --  Bytes each scanout buffer holds (frame plus guard), fixed at boot.
   Scanout_Buffer_Bytes : Unsigned_64 := 0;

   function Catalog_Now return OD.Catalog is
      Result : OD.Catalog;
      Advertised_W : OD.Extent := OD.Extent (Flip.Width);
      Advertised_H : OD.Extent := OD.Extent (Flip.Height);
   begin
      if not Output_Selected then
         return Result;
      end if;
      if Best_Mode /= 0 then
         Advertised_W := OD.Extent (Modes.Items (Best_Mode).Timing.Width);
         Advertised_H := OD.Extent (Modes.Items (Best_Mode).Timing.Height);
      end if;
      Result.Count := 1;
      Result.Items (1) :=
        (if Flip.Ready
         then (OD.Backend_Ready, OD.Intel_Display, 0, Advertised_W, Advertised_H,
               OD.Millimetres (Monitor_Size.Width_MM), OD.Millimetres (Monitor_Size.Height_MM),
               OD.Lit, To_Connector (Lit_Connector),
               OD.Extent (Flip.Width), OD.Extent (Flip.Height))
         else (OD.Detected_Only, OD.Intel_Display, 0, Advertised_W, Advertised_H,
               OD.Millimetres (Monitor_Size.Width_MM), OD.Millimetres (Monitor_Size.Height_MM),
               OD.Lit, To_Connector (Lit_Connector)));
      --  DISP-009/010: the attached monitors no pipe drives, after it.
      for P in PD.Port loop
         if Ports (P).State = PD.Connected_Not_Lit and then Result.Count < OD.Output_Count'Last then
            declare
               Item : Port_Record renames Ports (P);
               Width, Height : OD.Extent := OD.Extent'First;
            begin
               if Item.Advertised /= 0 then
                  Width := OD.Extent (Natural'Min (Item.Modes.Items (Item.Advertised).Timing.Width,
                                                   OD.Extent'Last));
                  Height := OD.Extent (Natural'Min (Item.Modes.Items (Item.Advertised).Timing.Height,
                                                    OD.Extent'Last));
               end if;
               Result.Count := Result.Count + 1;
               Result.Items (Result.Count) :=
                 (OD.Detected_Only, OD.Intel_Display, Native_Of (P), Width, Height,
                  OD.Millimetres (Item.Size.Width_MM), OD.Millimetres (Item.Size.Height_MM),
                  OD.Connected_Not_Lit, To_Connector (Item.Kind));
            end;
         end if;
      end loop;
      return Result;
   end Catalog_Now;

   --  The refresh rate List_Mode reports for a mode (and an Exact_Rate
   --  Set_Mode names it by).
   function Listed_Refresh (Mode : CuBit.Monitor_EDID.Timing) return Unsigned_32 is
     (Unsigned_32 (Unsigned_64'Min (CuBit.Monitor_EDID.Refresh_Millihertz (Mode), Unsigned_64 (Unsigned_32'Last))));

   --  The admitted mode a request names: for Exact_Rate the mode of that
   --  size and listed rate; for Best_Rate the preferred mode of that size,
   --  else its highest pixel clock. Zero when none.
   function Admitted_Mode (Request : OM.Mode_Request) return Natural is
      Chosen : Natural := 0;
   begin
      if Modes = null or else Verdicts = null then
         return 0;
      end if;
      for I in 1 .. Modes.Count loop
         declare
            M : CuBit.Monitor_EDID.Timing renames Modes.Items (I).Timing;
         begin
            if Verdicts (I) = MA.Admitted and then M.Width = Natural (Request.Size.Width) and then
              M.Height = Natural (Request.Size.Height)
            then
               case Request.Rate is
                  when OM.Exact_Rate =>
                     if Listed_Refresh (M) = Request.Refresh then
                        return I;
                     end if;
                  when OM.Best_Rate =>
                     if Modes.Items (I).Preferred then
                        return I;
                     elsif Chosen = 0 or else M.Clock > Modes.Items (Chosen).Timing.Clock then
                        Chosen := I;
                     end if;
               end case;
            end if;
         end;
      end loop;
      return Chosen;
   end Admitted_Mode;

   --  Writes a mode change may make: this output's registers only.
   function Modeset_Target (Offset : Unsigned_32) return Unsigned_64 is
      X : constant R.Transcoder := Transcoder_Of (Selection.Pipe);
      Pipe_First : constant Unsigned_32 := 16#7_0000# + R.Pipe_Stride * R.Transcoder'Pos (X);
      DE_Pipe_IIR : constant Unsigned_32 := 16#4_4408# + 16#10# * R.Transcoder'Pos (X);
      DE_Page : constant Unsigned_32 := 16#4_4000#;
      Clock_Page : constant Unsigned_32 := 16#4_6000#;
      DE_Page_Slot : constant := 2;
      Clock_Page_Slot : constant := 1;
   begin
      if not Display_Owner or else not Lit.Found or else Offset mod 4 /= 0 then
         return 0;
      elsif Offset >= Pipe_First and then Offset < Pipe_First + Page_Bytes then
         return (if Page_Ready then PP.Address (Page) + Unsigned_64 (Offset - Pipe_First) else 0);
      elsif Offset in R.DPLL_CFGCR0 (Lit.PLL) | R.DPLL_CFGCR1 (Lit.PLL) | R.ICL_DPCLKA_CFGCR0 then
         return Modeset_Address (MPages.PLL_Configuration, Offset);
      elsif Unsigned_64 (Offset) >= MPages.Offset (Modeset_Page_Of (X)) and then
        Unsigned_64 (Offset) < MPages.Offset (Modeset_Page_Of (X)) + Page_Bytes
      then
         return Modeset_Address (Modeset_Page_Of (X), Offset);
      elsif Offset = R.DPLL_Enable (Lit.PLL) or else
        Offset = R.TRANS_CLK_SEL_A + R.Clock_Select_Stride * R.Transcoder'Pos (X)
      then
         return (if Intel_GPU_Display_Mapping.Ready
                 then Intel_GPU_Display_Mapping.Virtual_Base + Clock_Page_Slot * Page_Bytes +
                      Unsigned_64 (Offset - Clock_Page)
                 else 0);
      elsif Offset = DE_Pipe_IIR then
         return (if Intel_GPU_Display_Mapping.Ready
                 then Intel_GPU_Display_Mapping.Virtual_Base + DE_Page_Slot * Page_Bytes +
                      Unsigned_64 (Offset - DE_Page)
                 else 0);
      elsif Offset = R.DDI_Buffer_Control (Lit.Port) and then R.Is_Combo (Lit.Port) then
         --  PHY page 0 is 0x64000 (Intel_GPU_PHY_Pages).
         return (if Intel_GPU_PHY_Mapping.Ready
                 then Intel_GPU_PHY_Pages.Virtual_Base + Unsigned_64 (Offset - R.DDI_BUF_CTL_A)
                 else 0);
      end if;
      return 0;
   end Modeset_Target;

   procedure Modeset_Write (Offset, Value : Unsigned_32; Written : out Boolean) is
   begin
      Store (Modeset_Target (Offset), Value, Written);
   end Modeset_Write;
   procedure Modeset_Pause renames Pause_One_Ms;
   procedure Write_TMDS_Config (Value : Unsigned_8; Done : out Boolean) is
      Status : DDC.Status;
   begin
      DDC.Write_Bytes (Pin_Of (Lit.Port), DDC.SCDC, [Unsigned_8 (MP.SCDC_TMDS_Config), Value], Status);
      Done := Status = DDC.OK;
      if not Done then
         Log ("intel-gpu: SCDC write " & DDC.Name (Status));
      end if;
   end Write_TMDS_Config;
   package Modeset is new Intel_GPU_HDMI_Modeset
     (Read_MMIO, Modeset_Write, Monotonic_Us, Modeset_Pause, Write_TMDS_Config, Log);
   use type Modeset.Outcome;

   --  The firmware's configuration (captured at the first change) and what
   --  is live now.
   Firmware_Known : Boolean := False;
   Firmware_Config, Live_Config : MP.Configuration;
   Firmware_Width, Firmware_Height, Firmware_Pitch : Positive := 1;

   procedure Change_Mode (Request : OM.Mode_Request; Status : out CuBit.Display_Protocol.DP.Status_Code) is
      package DP renames CuBit.Display_Protocol.DP;
      Width : constant Natural := Natural (Request.Size.Width);
      Height : constant Natural := Natural (Request.Size.Height);
      Index : constant Natural := Admitted_Mode (Request);
      Output : MP.Output;
   begin
      Status := DP.Bad_State;
      --  Already there: the listed mode it names, or (Best_Rate) its size.
      if (Index /= 0 and then Index = Live_Mode) or else
        (Request.Rate = OM.Best_Rate and then Width = Flip.Width and then Height = Flip.Height)
      then
         Status := DP.Success;
         return;
      end if;
      if not Lit.Found or else not Flip.Ready or else Flip.Owed or else
        not R.Is_Combo (Lit.Port) or else Lit.Mode not in DD.HDMI | DD.DVI or else
        Display_State.Crystal = DD.Unknown
      then
         Log ("intel-gpu: mode change refused (no flip-ready combo HDMI output, or a flip is owed)");
         return;
      end if;
      Output := (Transcoder_Of (Selection.Pipe), Lit.Port, Lit.PLL);
      if not Firmware_Known then
         Firmware_Config := Modeset.Capture (Output);
         Live_Config := Firmware_Config;
         Firmware_Width := Flip.Width;
         Firmware_Height := Flip.Height;
         Firmware_Pitch := Flip.Pitch;
         Firmware_Known := True;
      end if;
      declare
         --  The firmware's own configuration comes back exactly: its listed
         --  mode, or (Best_Rate) its size when the monitor does not list it.
         Back_To_Firmware : constant Boolean :=
           (if Index /= 0 then Index = Firmware_Mode
            else Request.Rate = OM.Best_Rate and then Width = Firmware_Width and then
                 Height = Firmware_Height);
         Wanted : MP.Configuration;
         Pitch : Positive;
         Result : Modeset.Outcome;
         Failed : Modeset.Step;
         Resized : Boolean;
      begin
         if Back_To_Firmware then
            Wanted := Firmware_Config;
            Pitch := Firmware_Pitch;
         else
            if Index = 0 then
               Log ("intel-gpu: mode change refused:" & Natural'Image (Width) & " x" &
                    Natural'Image (Height) &
                    (case Request.Rate is
                       when OM.Exact_Rate => " at " & Millihertz_Text (Unsigned_64 (Request.Refresh)) & " Hz",
                       when OM.Best_Rate => "") & " is not an admitted mode");
               Status := DP.Invalid_Request;
               return;
            end if;
            Pitch := Pitch_For (Width);
            if Unsigned_64 (Pitch) * Unsigned_64 (Height) + Guard_Bytes > Scanout_Buffer_Bytes then
               Log ("intel-gpu: mode change refused: scanout buffers hold" &
                    Unsigned_64'Image (Scanout_Buffer_Bytes) & " bytes");
               Status := DP.Resources_Exhausted;
               return;
            end if;
            declare
               Planned : constant MP.Target_Result :=
                 MP.Target (Firmware_Config, Modes.Items (Index).Timing, Pitch,
                            DD.PLL_Reference (Display_State.Crystal),
                            DD.Fraction_Halved (Display_State.Crystal), Sink.SCDC, Sink.HDMI);
            begin
               if not Planned.Ready then
                  Log ("intel-gpu: mode change refused: no PLL plan for " &
                       Mode_Text (Modes.Items (Index).Timing));
                  return;
               end if;
               Wanted := Planned.Value;
            end;
            --  The plane keeps scanning the live flip buffer.
            Wanted.Plane_Surface := Live_Config.Plane_Surface;
            Log ("intel-gpu: mode change to " & Mode_Text (Modes.Items (Index).Timing));
         end if;
         Modeset.Change (Output, Live_Config, Wanted, Result, Failed);
         case Result is
            when Modeset.Applied =>
               Live_Config := Wanted;
               Live_Mode := (if Back_To_Firmware then Firmware_Mode else Index);
               Flip.Resize (Width, Height, Pitch, Resized);
               Flip.Set_Geometry (Scan_Geometry_Of (TT.Decode (Live_Config.Timing), Lit.Mode));
               if Output_Revision < OD.Catalog_Revision'Last then
                  Output_Revision := Output_Revision + 1;
               end if;
               Status := (if Resized then DP.Success else DP.Bad_State);
            when Modeset.Rolled_Back =>
               Log ("intel-gpu: mode change failed at " & Modeset.Name (Failed) &
                    "; the previous configuration is restored");
            when Modeset.Rollback_Failed =>
               Log ("intel-gpu: mode change failed at " & Modeset.Name (Failed) &
                    " and the restore failed too");
         end case;
      end;
   end Change_Mode;

   --  The unlit port routed to Output (CuBit.Display_Protocol.With_Output:
   --  its catalog native number), if it has a monitor attached.
   type Routed_Port (Found : Boolean := False) is record
      case Found is
         when True => Port : PD.Port;
         when False => null;
      end case;
   end record;
   function Route (Output : CuBit.Display_Protocol.Output_Number) return Routed_Port is
   begin
      for P in PD.Port loop
         if Natural (Output) = Native_Of (P) and then Ports (P).State = PD.Connected_Not_Lit then
            return (True, P);
         end if;
      end loop;
      return (Found => False);
   end Route;

   --  DISP-009/010: an attached monitor no pipe drives answers Identify and
   --  List_Mode (its EDID modes with this engine's verdicts, none current);
   --  Set_Mode is refused until lighting a port exists (DISP-010).
   procedure Answer_Unlit
     (Item : PD.Port; Label : Unsigned_32; Wire : CuBit.Display_Protocol.Wire_Message;
      Result : out CuBit.Display_Protocol.Wire_Message)
   is
      package DP renames CuBit.Display_Protocol.DP;
      Port_Of : Port_Record renames Ports (Item);
      Refused : constant CuBit.Display_Protocol.Wire_Message :=
        (Label => Label, Length => 1,
         Words => [DP.Status_Code'Enum_Rep (DP.Unsupported), 0, 0, 0], others => <>);
   begin
      Result := Refused;
      if Label = OP_Identify then
         if Port_Of.Outcome = PD.Read_Valid and then Wire = OM.Identify_Request (OD.GPU_Backend) then
            Result := OM.Encode_Identity (OD.GPU_Backend, Identity_Of (Port_Of.Identity));
         end if;
      elsif Label = OP_List_Mode then
         declare
            Wanted : constant OM.Index_Decoding := OM.Decode_List_Request (OD.GPU_Backend, Wire);
         begin
            if Wanted.Valid and then Port_Of.Modes /= null and then Port_Of.Verdicts /= null and then
              Natural (Wanted.Value) <= Port_Of.Modes.Count and then
              Port_Of.Modes.Count <= Natural (OM.Mode_Count'Last)
            then
               declare
                  M : CuBit.Monitor_EDID.Timing renames Port_Of.Modes.Items (Natural (Wanted.Value)).Timing;
               begin
                  Result := OM.Encode_Listing
                    (OD.GPU_Backend,
                     (Index => Wanted.Value, Count => OM.Mode_Count (Port_Of.Modes.Count),
                      Item => ((OD.Extent (M.Width), OD.Extent (M.Height)),
                               Listed_Refresh (M),
                               Unsigned_32 (M.Clock) * 10,
                               To_Admission (Port_Of.Verdicts (Natural (Wanted.Value))),
                               Port_Of.Modes.Items (Natural (Wanted.Value)).Preferred,
                               False)));
               end;
            else
               Result := (Label => Label, Length => 1,
                          Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0], others => <>);
            end if;
         end;
      elsif Label = OP_Set_Mode then
         Log ("intel-gpu: mode change refused on port " & PD.Port_Name (Item) &
              ": connected but not lit (lighting an output is DISP-010)");
      end if;
   end Answer_Unlit;

   --  display.svc's kept catalog watch (DISP-009).
   Watch_Reply : Intel_GPU_Replies.Owed;
   Watch_Waker : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
   procedure Answer_Watch is
      Delivered : Unsigned_64;
      pragma Unreferenced (Delivered);
   begin
      if Intel_GPU_Replies.Held (Watch_Reply) then
         Delivered := Intel_GPU_Replies.Answer
           (Watch_Reply, CuBit.Desktop_Messages.From_Wire (OM.Encode_Watch (OD.GPU_Backend, Output_Revision)));
      end if;
      if CuBit.Handles.Notifications.Valid (Watch_Waker) then
         Delivered := CuBit.Handles.Notifications.Wake (Watch_Waker);
      end if;
   end Answer_Watch;

   ---------------------------------------------------------------------------
   --  DISP-009: hot-plug events. The interrupt handler (not wired: MSI
   --  stays disabled until devmgr's Enable request and the HPD register
   --  pages exist, docs/msi-interrupts.md) reports each pulse with
   --  Note_Hotplug; Service runs the debounced re-detection and, when the
   --  catalog changed, bumps its revision and answers display.svc's watch:
   --  an asynchronous event up the layering, never a call into display.svc.
   ---------------------------------------------------------------------------
   package Debounce renames Intel_GPU_Hotplug_Debounce;
   Hotplug_State : Debounce.State := Debounce.Initial;
   procedure Free_Modes is new Ada.Unchecked_Deallocation (C.Mode_List, Mode_List_Access);
   procedure Free_Verdicts is new Ada.Unchecked_Deallocation (MA.Verdict_Array, Verdict_Array_Access);

   --  The hot-plug interrupt registers, written through the three pages
   --  intel-gpu holds (Intel_GPU_Hotplug_IRQ), read through the read-only
   --  BAR mapping. Zero: not mapped (the write is refused and counted).
   GT_Interrupt_Page : constant := 16#19_0000#;
   DE_Interrupt_Page : constant := 16#4_4000#;
   function Interrupt_Address (Offset : R.Register_Offset) return Unsigned_64 is
      Page : constant Unsigned_64 := Unsigned_64 (Offset) - Unsigned_64 (Offset) mod Page_Bytes;
      Within : constant Unsigned_64 := Unsigned_64 (Offset) mod Page_Bytes;
   begin
      if Offset mod 4 /= 0 or else not Display_Owner then
         return 0;
      elsif Page = GT_Interrupt_Page and then Reset_Pages_Ready then
         for Index in Intel_GPU_Reset_Pages.Page_Index loop
            if Intel_GPU_Reset_Pages.Offset (Index) = GT_Interrupt_Page then
               return Intel_GPU_Reset_Pages.Virtual_Base + Page_Bytes * Unsigned_64 (Index) + Within;
            end if;
         end loop;
      elsif Page = DE_Interrupt_Page and then Intel_GPU_Display_Mapping.Ready then
         for Index in Intel_GPU_Display_Pages.Page_Index loop
            if Intel_GPU_Display_Pages.Offset (Index) = DE_Interrupt_Page then
               return Intel_GPU_Display_Mapping.Virtual_Base + Page_Bytes * Unsigned_64 (Index) + Within;
            end if;
         end loop;
      elsif Page = MPages.South_Hotplug_Offset then
         return Modeset_Address (MPages.South_Hotplug, Offset);
      end if;
      return 0;
   end Interrupt_Address;
   IRQ_Write_Refusals : Natural := 0;
   procedure IRQ_Read (Offset : R.Register_Offset; Value : out Unsigned_32) is
   begin
      Value := Read_MMIO (Offset);
   end IRQ_Read;
   procedure IRQ_Write (Offset : R.Register_Offset; Value : Unsigned_32) is
      Written : Boolean;
   begin
      Store (Interrupt_Address (Offset), Value, Written);
      if not Written then
         IRQ_Write_Refusals := IRQ_Write_Refusals + 1;
      end if;
   end IRQ_Write;
   package IRQ is new Intel_GPU_Hotplug_IRQ (IRQ_Read, IRQ_Write);
   use type IRQ.Pulse;
   Hotplug_Armed : Boolean := False;
   Interrupts_Taken, Hotplug_Pulses, Unexpected_Interrupts : Natural := 0;

   procedure Note_Hotplug (Port : Intel_GPU_Port_Detection.Port; Now_Ms : Unsigned_64; Masked : out Boolean) is
   begin
      Masked := False;
      if Now_Ms < Debounce.Never - Debounce.Storm_Reenable_Ms then
         Debounce.Pulse (Hotplug_State, Port, Now_Ms, Masked);
      end if;
      if Masked then
         if Hotplug_Armed then
            IRQ.Mask (Port);
         end if;
         Log ("intel-gpu: hotplug storm on port " & PD.Port_Name (Port) & "; masked for" &
              Unsigned_64'Image (Debounce.Storm_Reenable_Ms / 1_000) & " s");
      end if;
   end Note_Hotplug;

   procedure Quiesce_Interrupts (Quiet : out Boolean) is
   begin
      Quiet := False;
      if Scan_Register_Base = 0 or else not Display_Owner then
         Log ("intel-gpu: interrupts: no display ownership; MSI stays off");
         return;
      end if;
      if not Intel_GPU_Modeset_Mapping.Ready (MPages.South_Hotplug) then
         Log ("intel-gpu: modeset page south hot-plug (0xC4000) " &
              Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.South_Hotplug));
      end if;
      IRQ_Write_Refusals := 0;
      IRQ.Quiesce ([R.A => Pipe_A_Held, R.B => Pipe_B_Held, R.C => Pipe_C_Held, R.D => Pipe_D_Held], Quiet);
      Quiet := Quiet and then IRQ_Write_Refusals = 0 and then
        Intel_GPU_Modeset_Mapping.Ready (MPages.South_Hotplug);
      Log ("intel-gpu: interrupts quiesced=" & Boolean'Image (Quiet) &
           " (GFX_MSTR_IRQ off; GT, pipe, DE port/misc/HPD and SDE enables zero) refused-writes=" &
           Image (IRQ_Write_Refusals));
   end Quiesce_Interrupts;

   procedure Arm_Hotplug is
   begin
      IRQ_Write_Refusals := 0;
      IRQ.Arm ([PD.Port => True]);
      Hotplug_Armed := IRQ_Write_Refusals = 0;
      Log ("intel-gpu: hotplug interrupts " & (if Hotplug_Armed then "armed" else "NOT armed") &
           " (SDE DDI-A/B and TC1-4 legacy pins, DE HPD TC1-4 DP-alt/TBT; every other source masked)" &
           " refused-writes=" & Image (IRQ_Write_Refusals));
   end Arm_Hotplug;

   procedure Hotplug_Interrupt (Now_Ms : Unsigned_64) is
      Fired : IRQ.Pulses;
      Unexpected : Boolean;
      Masked : Boolean;
   begin
      if not Hotplug_Armed then
         return;
      end if;
      IRQ.Handle (Fired, Unexpected);
      Interrupts_Taken := Interrupts_Taken + 1;
      if Unexpected then
         Unexpected_Interrupts := Unexpected_Interrupts + 1;
         Log ("intel-gpu: interrupt with a non-hot-plug source pending (unexpected" &
              Natural'Image (Unexpected_Interrupts) & " of" & Natural'Image (Interrupts_Taken) & ")");
      end if;
      for P in PD.Port loop
         if Fired (P) /= IRQ.No_Pulse then
            Hotplug_Pulses := Hotplug_Pulses + 1;
            Log ("intel-gpu: hotplug pulse port " & PD.Port_Name (P) & " " &
                 (if Fired (P) = IRQ.Long_Pulse then "long" else "short"));
            Note_Hotplug (P, Now_Ms, Masked);
         end if;
      end loop;
   end Hotplug_Interrupt;

   --  Detection again (every port: the words are read at once), the old
   --  monitors' lists freed; True when the catalog display.svc reads changed.
   procedure Redetect (Changed : out Boolean) is
      Before : constant OD.Catalog := Catalog_Now;
      After : OD.Catalog;
      use type OD.Description;
   begin
      for P in PD.Port loop
         Free_Modes (Ports (P).Modes);
         Free_Verdicts (Ports (P).Verdicts);
      end loop;
      Detect_Ports (Scan_Register_Base);
      After := Catalog_Now;
      Changed := After.Count /= Before.Count or else
        (for some I in 1 .. After.Count => After.Items (I) /= Before.Items (I));
      if Changed and then Output_Revision < OD.Catalog_Revision'Last then
         Output_Revision := Output_Revision + 1;
         Log ("intel-gpu: hotplug catalog revision" & Unsigned_64'Image (Output_Revision));
         Answer_Watch;
      end if;
   end Redetect;

   procedure Service_Hotplug (Now_Ms : Unsigned_64) is
      Due, Ready : Debounce.Port_Set;
      Changed : Boolean;
      use type Debounce.Port_Set;
   begin
      Debounce.Take_Due (Hotplug_State, Now_Ms, Due);
      Debounce.Take_Reenabled (Hotplug_State, Now_Ms, Ready);
      for P in PD.Port loop
         if Ready (P) and then Hotplug_Armed then
            IRQ.Unmask (P);
            Log ("intel-gpu: hotplug storm over on port " & PD.Port_Name (P) & "; unmasked");
         end if;
      end loop;
      if Due = [PD.Port => False] and then Ready = [PD.Port => False] then
         return;
      end if;
      Redetect (Changed);
      if Now_Ms < Debounce.Never - Debounce.Retry_Ms then
         for P in PD.Port loop
            if Due (P) then
               Debounce.Detected
                 (Hotplug_State, P, Now_Ms,
                  Sink_Without_EDID => Ports (P).State = PD.Connected_Not_Lit and then
                                       Ports (P).Outcome /= PD.Read_Valid);
            end if;
         end loop;
      end if;
   end Service_Hotplug;

   procedure Handle_Modes (Sender : Process_ID; Request : Message) is
      package DP renames CuBit.Display_Protocol.DP;
      Routed_Wire : constant CuBit.Display_Protocol.Wire_Message := CuBit.Desktop_Messages.To_Wire (Request);
      Output : constant CuBit.Display_Protocol.Output_Number :=
        (if CuBit.Display_Protocol.Valid_Output (Routed_Wire)
         then CuBit.Display_Protocol.Output_Of (Routed_Wire) else 0);
      Unlit : constant Routed_Port := Route (Output);
      Wire : constant CuBit.Display_Protocol.Wire_Message :=
        (if Unlit.Found then CuBit.Display_Protocol.Without_Output (Routed_Wire) else Routed_Wire);
      Result : CuBit.Display_Protocol.Wire_Message;
      Delivered : Unsigned_64;
      pragma Unreferenced (Delivered);
   begin
      if Unlit.Found and then Request.tag.label in OP_Identify | OP_List_Mode | OP_Set_Mode then
         Answer_Unlit (Unlit.Port, Request.tag.label, Wire, Result);
      elsif Request.tag.label in OP_Catalog | OP_Description then
         Result := OD.Respond (OD.GPU_Backend, Catalog_Now, Output_Revision, Wire);
      elsif Request.tag.label = OP_List_Mode then
         declare
            Wanted : constant OM.Index_Decoding := OM.Decode_List_Request (OD.GPU_Backend, Wire);
         begin
            if Wanted.Valid and then Modes /= null and then Verdicts /= null and then
              Natural (Wanted.Value) <= Modes.Count and then Modes.Count <= Natural (OM.Mode_Count'Last)
            then
               declare
                  M : CuBit.Monitor_EDID.Timing renames Modes.Items (Natural (Wanted.Value)).Timing;
               begin
                  Result := OM.Encode_Listing
                    (OD.GPU_Backend,
                     (Index => Wanted.Value, Count => OM.Mode_Count (Modes.Count),
                      Item => ((OD.Extent (M.Width), OD.Extent (M.Height)),
                               Listed_Refresh (M),
                               Unsigned_32 (M.Clock) * 10,
                               To_Admission (Verdicts (Natural (Wanted.Value))),
                               Modes.Items (Natural (Wanted.Value)).Preferred,
                               Natural (Wanted.Value) = Live_Mode)));
               end;
            else
               Result := (Label => Request.tag.label, Length => 1,
                          Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0], others => <>);
            end if;
         end;
      elsif Request.tag.label = OP_Identify then
         if Monitor_Known and then Wire = OM.Identify_Request (OD.GPU_Backend) then
            Result := OM.Encode_Identity (OD.GPU_Backend, Identity_Of (Monitor));
         else
            Result := (Label => Request.tag.label, Length => 1,
                       Words => [DP.Status_Code'Enum_Rep (DP.Unsupported), 0, 0, 0], others => <>);
         end if;
      elsif Request.tag.label = OP_Set_Mode then
         declare
            Wanted : constant OM.Request_Decoding := OM.Decode_Set_Mode (OD.GPU_Backend, Wire);
            Status : DP.Status_Code := DP.Invalid_Request;
         begin
            if Wanted.Valid then
               Change_Mode (Wanted.Value, Status);
            end if;
            Result := OM.Encode_Result
              (OD.GPU_Backend, (Status, (OD.Extent (Flip.Width), OD.Extent (Flip.Height))));
         end;
      elsif Request.tag.label = OP_Watch then
         --  DISP-009: the back-flow of display.svc's catalog reads. Answered
         --  at once when the catalog moved past Known, else kept until a
         --  re-detection changes it (a newer watch replaces an older one).
         declare
            package HIPC renames CuBit.Handles.IPC;
            package N renames CuBit.Handles.Notifications;
            Known : constant OM.Revision_Decoding := OM.Decode_Watch (OD.GPU_Backend, Wire);
            Kept : Boolean;
         begin
            if HIPC.Offers (Request) then
               declare
                  Taken : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 1);
                  Accepted : HIPC.Accepted_Waker;
                  Ignore_Close : Boolean;
                  Ignore_C : HIPC.Close_Result;
                  pragma Unreferenced (Ignore_Close, Ignore_C);
               begin
                  if Taken.Count = 1 then
                     Accepted := HIPC.Accept_Waker (HIPC.Carried_At (Taken, 1));
                     if Accepted.OK then
                        if N.Valid (Watch_Waker) then
                           Ignore_Close := N.Close (Watch_Waker);
                        end if;
                        Watch_Waker := Accepted.Value;
                     else
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Taken, 1));
                     end if;
                  end if;
               end;
               if not Known.Valid then
                  Result := (Label => Request.tag.label, Length => 1,
                             Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0], others => <>);
               else
                  Result := OM.Encode_Watch (OD.GPU_Backend, Output_Revision);
               end if;
            elsif not Known.Valid then
               Result := (Label => Request.tag.label, Length => 1,
                          Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0], others => <>);
            elsif Known.Value /= Output_Revision then
               Result := OM.Encode_Watch (OD.GPU_Backend, Output_Revision);
            else
               Answer_Watch;
               Intel_GPU_Replies.Keep (Watch_Reply, Kept);
               if Kept then
                  return;
               end if;
               Result := (Label => Request.tag.label, Length => 1,
                          Words => [DP.Status_Code'Enum_Rep (DP.Bad_State), 0, 0, 0], others => <>);
            end if;
         end;
      end if;
      Delivered := Intel_GPU_Replies.Respond (Sender, CuBit.Desktop_Messages.From_Wire (Result));
   end Handle_Modes;

   Scanout_Attempts : array (Flip.Index) of Surface_Publication.Attempt;
   Scanout_Memory : Scanout_Backings;
   pragma Unreferenced (Scanout_Memory);

   procedure Setup_Scanout
     (Ledger : in out Intel_GPU_GGTT_Reservations.Ledger;
      Backings : Scanout_Backings)
   is
      Bases : Flip.GGTT_Bases := [others => 0];
      CPU : Flip.CPU_Addresses := [others => 0];
      GPU : Unsigned_64;
      Status : Surface_Publication.Result;
      Pages : constant Natural := Scanout_Pages;
   begin
      if Pages = 0 or else not Page_Ready then
         Log ("intel-gpu: scanout flips unavailable (" &
              (if not Output_Selected then "no firmware output"
               elsif Pages = 0 then "frame larger than one scanout buffer"
               else "no pipe register page") & "); display keeps the firmware framebuffer");
         return;
      end if;
      for I in Flip.Index loop
         if not Backings (Integer (I)).Ready or else
           Backings (Integer (I)).Bytes /= Unsigned_64 (Pages) * Page_Bytes
         then
            Log ("intel-gpu: scanout flips unavailable (buffer" & Flip.Index'Image (I) &
                 " backing); display keeps the firmware framebuffer");
            return;
         end if;
         Publish (Scanout_Attempts (I), Ledger, Backings (Integer (I)), GPU, Status);
         Log ("intel-gpu: scanout buffer" & Flip.Index'Image (I) & " " & Describe (Status) &
              " gpu=" & Hex (GPU));
         if Status /= Surface_Publication.Published or else GPU > Unsigned_64 (Unsigned_32'Last) then
            Log ("intel-gpu: scanout flips unavailable (GGTT publication); display keeps the firmware framebuffer");
            return;
         end if;
         Bases (I) := Unsigned_32 (GPU);
         CPU (I) := Backings (Integer (I)).CPU_Address;
      end loop;
      Scanout_Memory := Backings;
      Scanout_Buffer_Bytes := Unsigned_64 (Pages) * Page_Bytes;
      Flip.Configure (Bases, CPU, Selection.Shape.Width, Selection.Shape.Height,
                      Selection.Shape.Pitch, Selection.Surface);
      if Lit.Found then
         Flip.Set_Geometry (Scan_Geometry_Of (Lit.Timing, Lit.Mode));
      end if;
      Log ("intel-gpu: scanout configure " & Flip.Problem_Text);
      Flip.Take_Over (Boot_Color, Scanout_Status);
      if Scanout_Status = Flip.Taken then
         Log ("intel-gpu: scanout takeover latched on pipe " & FO.Pipe_Name (Selection.Pipe) &
              ": buffer 0 live, firmware framebuffer retired (never written)");
      else
         Log ("intel-gpu: scanout takeover " & Flip.Result_Name (Scanout_Status) &
              "; firmware surface re-armed, display keeps the firmware framebuffer");
      end if;
   end Setup_Scanout;

   procedure Handle_Scanout (Sender : Process_ID; Request : Message) is
      Reply_Message : Message := NULL_MESSAGE;
      Delivered : Unsigned_64;
      pragma Unreferenced (Delivered);
      W : constant Unsigned_64 := Unsigned_64 (Flip.Width);
      H : constant Unsigned_64 := Unsigned_64 (Flip.Height);
      procedure Answer (Code : Unsigned_64) is
      begin
         Reply_Message.tag := (label => Request.tag.label, length => 1,
                               protocol => 0, ipc => <>, reserved => 0);
         Reply_Message.words := [Code, 0, 0, 0];
         Delivered := Intel_GPU_Replies.Respond (Sender, Reply_Message);
      end Answer;
   begin
      if Request.tag.label = OP_GPU_Get_Status then
         Reply_Message.tag := (label => OP_GPU_Get_Status, length => 4,
                               protocol => 0, ipc => <>, reserved => 0);
         Reply_Message.words :=
           [GPU_Status_OK, (if Flip.Ready then 1 else 0), W, H];
         Delivered := Intel_GPU_Replies.Respond (Sender, Reply_Message);
      elsif not Flip.Ready then
         Answer (GPU_Error_Unsupported);
      elsif Request.tag.label = OP_GPU_Map_Framebuffer then
         declare
            Item : constant Unsigned_64 := Request.words (0);
            Granted : Boolean := False;
            --  Word 1: 1 asks for a forwardable CAP_MEMORY handle (UI-020: display.svc
            --  forwards a copy to the compositor); 0 an ordinary one.
            Forwardable : constant Boolean := Request.words (1) = Map_Forwardable;
            Pages : constant Unsigned_64 := (Flip.Frame_Bytes + Page_Bytes - 1) / Page_Bytes;
            Root : MO.Memory := MO.No_Memory;
            Ignore_Rev : MO_ABI.Outcome;
            Ignore_Close : Boolean;
            pragma Unreferenced (Ignore_Rev, Ignore_Close);
         begin
            if Item <= Unsigned_64 (Flip.Index'Last) and then Request.tag.length = 4 and then
              Request.words (1) in 0 | Map_Forwardable and then Request.words (2 .. 3) = [0, 0]
            then
               declare
                  Idx : constant Flip.Index := Flip.Index (Item);
               begin
                  if Forwardable then
                     if MO.Valid (Lent_Mem (Idx)) then
                        Ignore_Rev := MO.Revoke (Lent_Mem (Idx));
                        Ignore_Close := MO.Close (Lent_Mem (Idx));
                        Lent_Mem (Idx) := MO.No_Memory;
                     end if;
                     if MO.Wrap_Owned
                       (MO.Own_Process,
                        To_Address (Integer_Address (Flip.CPU_Of (Idx))),
                        Pages, Writable => True, Item => Lent_Mem (Idx), Grant => True) = MO_ABI.Done
                     then
                        Root := Lent_Mem (Idx);
                        Granted := True;
                     end if;
                  else
                     if not MO.Valid (Scanout_Mem (Idx)) then
                        if MO.Wrap_Owned
                          (MO.Own_Process,
                           To_Address (Integer_Address (Flip.CPU_Of (Idx))),
                           Pages, Writable => True, Item => Scanout_Mem (Idx), Grant => True) /= MO_ABI.Done
                        then
                           Scanout_Mem (Idx) := MO.No_Memory;
                        end if;
                     end if;
                     if MO.Valid (Scanout_Mem (Idx)) then
                        Root := Scanout_Mem (Idx);
                        Granted := True;
                     end if;
                  end if;
               end;
            end if;
            if Granted then
               Reply_Message.tag := (label => OP_GPU_Map_Framebuffer, length => 4,
                                     protocol => 0, ipc => <>, reserved => 0);
               Reply_Message.words :=
                 [Item + 1, 0, W + H * Half_Word, Unsigned_64 (Flip.Pitch)];
               Delivered := Intel_GPU_Replies.Respond_With_Derivation
                 (Sender, Reply_Message,
                  MO.Copy (Root,
                           (if Forwardable
                            then (Read => True, Write => True, Grant => True, others => False)
                            else CuBit.Handles.Read_Write)));
            else
               Answer (GPU_Error_Bad_State);
            end if;
         end;
      elsif Request.tag.label = OP_GPU_Clear then
         declare
            Done : Boolean := False;
         begin
            if not Flip.Owed and then Request.tag.length = 4 and then
              Request.words (0) <= Unsigned_64 (Unsigned_32'Last)
            then
               Flip.Clear (Unsigned_32 (Request.words (0)), Done);
            end if;
            Answer (if Done then GPU_Status_OK else GPU_Error_Bad_State);
         end;
      elsif Request.tag.label = OP_GPU_Present_Buffer then
         declare
            Item : constant Unsigned_64 := Request.words (0);
            XY : constant Unsigned_64 := Request.words (1);
            WH : constant Unsigned_64 := Request.words (2);
            Y : constant Unsigned_64 := XY / Half_Word;
            Rows : constant Unsigned_64 := WH / Half_Word;
            Result : Flip.Submit_Result;
            Superseded : Boolean;
            Replied : Unsigned_64;
            pragma Unreferenced (Replied);
         begin
            if Request.tag.length /= 4 or else Item > Unsigned_64 (Flip.Index'Last) or else
              Request.words (3) /= 0 or else XY mod Half_Word >= W or else Y >= H or else
              WH mod Half_Word not in 1 .. W or else Rows not in 1 .. H
            then
               Answer (GPU_Error_Unsupported);
               return;
            end if;
            Flip.Submit (Flip.Index (Item), Natural (Y), Natural (Unsigned_64'Min (Rows, H - Y)),
                         Result, Superseded);
            if Result /= Flip.Armed then
               --  display.svc reads 3 as "not shown, buffer free": it drops
               --  the frame and redraws (never a quarantine).
               Log ("intel-gpu: present refused result=" & Flip.Submit_Result'Image (Result) &
                    " buffer=" & Unsigned_64'Image (Item));
               Answer (GPU_Error_Bad_State);
               return;
            end if;
            if Superseded and then Present_Reply_Owed then
               --  Mailbox: the replaced frame is answered now, never lost.
               Reply_Message.tag := (label => OP_GPU_Present_Buffer, length => 1,
                                     protocol => 0, ipc => <>, reserved => 0);
               Reply_Message.words := [GPU_Status_Superseded, 0, 0, 0];
               Replied := Intel_GPU_Replies.Answer (Present_Reply, Reply_Message);
               Present_Reply_Owed := False;
            end if;
            --  Answered when the flip has latched (Service).
            Present_Reply_Owed := Intel_GPU_Replies.Keep (Present_Reply);
            if not Present_Reply_Owed then
               --  Unpaced: the reply precedes the latch. Logged on the first
               --  and every 1024th, never silent.
               if Unpaced_Presents mod 1024 = 0 then
                  Log ("intel-gpu: present answered before latch (reply not saved)" &
                       " count=" & Natural'Image (Unpaced_Presents + 1));
               end if;
               if Unpaced_Presents < Natural'Last then Unpaced_Presents := Unpaced_Presents + 1; end if;
               Answer (GPU_Status_OK);
            end if;
         end;
      else
         Answer (GPU_Error_Unsupported);
      end if;
   end Handle_Scanout;

   --  Every Present is answered within Present_Deadline_Us: at latch, or
   --  as a failure with a logged reason (flips faulted, or no latch seen).
   Stall_Report_Us : constant := 100_000;
   Present_Deadline_Us : constant := 1_000_000;
   Stall_Log_Interval_Us : constant := 1_000_000;
   GPU_Status_Stalled : constant Unsigned_64 := 7;
   Last_Stall_Log_Us : Unsigned_64 := 0;

   --  Timing: the latched frame's (LAT-002), in words 1 .. 3.
   procedure Answer_Present (Code : Unsigned_64;
                             Timing : CuBit.Present_Timing.Timing := CuBit.Present_Timing.No_Timing) is
      Reply_Message : Message := NULL_MESSAGE;
      Replied : Unsigned_64;
      pragma Unreferenced (Replied);
      use type CuBit.Present_Timing.Latch_Source;
      Timed : constant Boolean :=
        Timing.Source /= CuBit.Present_Timing.None and then CuBit.Present_Timing.Valid (Timing);
      Words : constant CuBit.Present_Timing.Reply_Words :=
        (if Timed then CuBit.Present_Timing.Encode_Reply (Timing) else [0, 0, 0]);
   begin
      Reply_Message.tag := (label => OP_GPU_Present_Buffer,
                            length => (if Timed then 4 else 1),
                            protocol => 0, ipc => <>, reserved => 0);
      Reply_Message.words := [Code, Words (1), Words (2), Words (3)];
      Replied := Intel_GPU_Replies.Answer (Present_Reply, Reply_Message);
      Present_Reply_Owed := False;
   end Answer_Present;

   procedure Log_Stall (Reason : String; View : Flip.Stall_View) is
   begin
      Log ("intel-gpu: flips stalled reason=" & Reason &
           " owed=" & Boolean'Image (View.Owed) &
           " armed=" & Flip.Index'Image (View.Armed) &
           " owed_ms=" & Unsigned_64'Image (View.Owed_Us / 1_000) &
           " surf=" & Hex (Unsigned_64 (View.Surface_Word)) &
           " surflive=" & Hex (Unsigned_64 (View.Live_Word)) &
           " frame=" & Unsigned_32'Image (View.Frame_Count) &
           " reply_owed=" & Boolean'Image (Present_Reply_Owed));
   end Log_Stall;

   procedure Service is
      Latched : Boolean;
      Now : constant Unsigned_64 := Monotonic_Us;
   begin
      Service_Hotplug (Clock_Ms);
      Flip.Service (Latched);
      if Latched and then Present_Reply_Owed then
         Answer_Present (GPU_Status_OK, Flip.Last_Latch);
      end if;
      if not Present_Reply_Owed or else Now = Unsigned_64'Last then
         return;
      end if;
      declare
         View : constant Flip.Stall_View := Flip.Stall;
      begin
         if not Flip.Ready then
            --  Faulted (an impossible PLANE_SURFLIVE): flips have stopped.
            Log_Stall ("flips-faulted", View);
            Answer_Present (GPU_Error_Bad_State);
         elsif View.Owed and then View.Owed_Us >= Present_Deadline_Us then
            Log_Stall ("no-latch-within-deadline", View);
            Answer_Present (GPU_Status_Stalled);
         elsif View.Owed and then View.Owed_Us >= Stall_Report_Us and then
           Now - Last_Stall_Log_Us >= Stall_Log_Interval_Us
         then
            Last_Stall_Log_Us := Now;
            Log_Stall ("latch-late", View);
         end if;
      end;
   end Service;

   function Wake_Ms (Now_Ms : Unsigned_64) return Unsigned_64 is
      Poll : constant Unsigned_64 := Flip.Next_Poll_Us;
      Now : constant Unsigned_64 := Monotonic_Us;
      --  A debounced hot-plug detection or a storm re-enable due.
      Hotplug : constant Unsigned_64 := Debounce.Next_Wake (Hotplug_State);
   begin
      if Poll = Unsigned_64'Last or else Now = Unsigned_64'Last or else
        Now_Ms > Unsigned_64'Last - 1_000
      then
         return Hotplug;
      end if;
      return Unsigned_64'Min (Hotplug, Now_Ms + (if Poll <= Now then 0 else (Poll - Now + 999) / 1_000));
   end Wake_Ms;

   function Owns_Label (Label : Unsigned_32) return Boolean is
     (Label in Scanout_First .. Scanout_Last or else Mode_Label (Label) or else
      Label in GP.Code (GP.Query) .. GP.Code (GP.Describe_Scanout));

   procedure Handle (Sender : Process_ID; Request : Message) is
      Wire : constant CuBit.Display_Protocol.Wire_Message :=
        CuBit.Desktop_Messages.To_Wire (Request);
      Result : CuBit.Display_Protocol.Wire_Message;
      Delivered : Unsigned_64;
      pragma Unreferenced (Delivered);
      Display_Process : constant Process_ID := Registered_Driver (DRIVER_DISPLAY);
      function Status (Kind : GP.Operation; Item : GP.Status)
        return CuBit.Display_Protocol.Wire_Message renames GP.Encode_Status;
      Outcome : Cursor.Status;
      use type Cursor.Status;
      function Plane_Status (Kind : GP.Operation) return CuBit.Display_Protocol.Wire_Message is
        (Status (Kind, (if Outcome = Cursor.Accepted then GP.Accepted else GP.Bad_State)));
   begin
      --  The display executor serves display.svc alone, for output zero;
      --  Identify, List_Mode and Set_Mode may also name an attached unlit
      --  port (DISP-009/010, Route).
      if Display_Process = No_Process or else Sender /= Display_Process or else
        (Request.tag.reserved /= 0 and then
         not (Request.tag.label in OP_Identify | OP_List_Mode | OP_Set_Mode and then
              CuBit.Display_Protocol.Valid_Output (Wire) and then
              Route (CuBit.Display_Protocol.Output_Of (Wire)).Found))
      then
         if Request.tag.label in Scanout_First .. Scanout_Last then
            Result := (Label => Request.tag.label, Length => 1,
                       Words => [GPU_Error_Unsupported, 0, 0, 0], others => <>);
         else
            Result := Status (GP.Query, GP.Unsupported);
            Result.Label := Request.tag.label;
         end if;
         Delivered := Intel_GPU_Replies.Respond (Sender, CuBit.Desktop_Messages.From_Wire (Result));
         return;
      end if;
      if Mode_Label (Request.tag.label) then
         Handle_Modes (Sender, Request);
         return;
      end if;
      if Request.tag.label in Scanout_First .. Scanout_Last then
         Handle_Scanout (Sender, Request);
         return;
      end if;
      if Wire = GP.Describe_Request then
         Result := (if Output_Selected and then (Cursor.Ready or else Flip.Ready)
                    then GP.Encode (GP.Scanout'(GP.Firmware_Framebuffer,
                                    CuBit.Display_Protocol.DP.Positive_Extent (Selection.Shape.Width),
                                    CuBit.Display_Protocol.DP.Positive_Extent (Selection.Shape.Height),
                                    Selection.Shape.Pitch))
                    else Status (GP.Describe_Scanout, GP.Unsupported));
      elsif Request.tag.label = GP.Code (GP.Query) then
         declare
            D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Query, Wire);
         begin
            if D.Valid and then D.Value = Cursor_Plane_Number and then Cursor.Ready then
               Result := GP.Encode (GP.Description'
                 (Count => Cursor_Planes,
                  Descriptor =>
                    (Kinds => [DPL.Cursor => True, others => False],
                     Formats => [DPL.ARGB8888 => True, others => False],
                     Max_Width => CS.Edge, Max_Height => CS.Edge,
                     Scaler => False, Z => Cursor_Z,
                     --  Scanned out by the display engine: relative pointers too.
                     Host_Pointer => False)));
            else
               Result := Status (GP.Query, GP.Unsupported);
            end if;
         end;
      elsif Request.tag.label = GP.Code (GP.Map_Plane) then
         declare
            D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Map_Plane, Wire);
            Granted : Boolean := False;
         begin
            if D.Valid and then D.Value = Cursor_Plane_Number and then Cursor.Ready and then
              Cursor_Staging.Ready
            then
               if not MO.Valid (Cursor_Mem) then
                  if MO.Wrap_Owned
                    (MO.Own_Process,
                     To_Address (Integer_Address (Cursor_Staging.CPU_Address)),
                     Unsigned_64 (Staging_Bytes / Page_Bytes),
                     Writable => True, Item => Cursor_Mem, Grant => True) /= MO_ABI.Done
                  then
                     Cursor_Mem := MO.No_Memory;
                  end if;
               end if;
               Granted := MO.Valid (Cursor_Mem);
            end if;
            if Granted then
               Result := GP.Encode (GP.Buffer'(CS.Edge, CS.Edge));
               Delivered := Intel_GPU_Replies.Respond_With_Derivation
                 (Sender, CuBit.Desktop_Messages.From_Wire (Result),
                  MO.Copy (Cursor_Mem, CuBit.Handles.Read_Write));
               return;
            end if;
            Result := Status (GP.Map_Plane, GP.Bad_State);
         end;
      elsif Request.tag.label = GP.Code (GP.Show_Plane) then
         declare
            D : constant GP.Show_Decoding := GP.Decode_Show (Wire);
         begin
            Outcome := Cursor.Bad_State;
            if D.Valid and then D.Value.Plane = Cursor_Plane_Number then
               Cursor.Show (Integer (D.Value.At_Position.X), Integer (D.Value.At_Position.Y),
                            Outcome);
               if Outcome = Cursor.Accepted and then not Cursor_Active_Logged then
                  Cursor_Active_Logged := True;
                  Log ("intel-gpu: hardware cursor active pipe " & FO.Pipe_Name (Selection.Pipe) &
                       " " & Positive'Image (CP.Pixels (Cursor.Image.Width)) & " x" &
                       Positive'Image (Cursor.Image.Height) & " at" &
                       Integer'Image (Integer (D.Value.At_Position.X)) & "," &
                       Integer'Image (Integer (D.Value.At_Position.Y)) &
                       " enabled=" & Boolean'Image (Cursor.Enabled));
               end if;
            end if;
            Result := Plane_Status (GP.Show_Plane);
         end;
      elsif Request.tag.label = GP.Code (GP.Move_Plane) then
         declare
            D : constant GP.Move_Decoding := GP.Decode_Move (Wire);
         begin
            Outcome := Cursor.Bad_State;
            if D.Valid and then D.Value.Plane = Cursor_Plane_Number then
               Cursor.Move_To (Integer (D.Value.At_Position.X), Integer (D.Value.At_Position.Y),
                               Outcome);
            end if;
            Result := Plane_Status (GP.Move_Plane);
         end;
      elsif Request.tag.label = GP.Code (GP.Hide_Plane) then
         declare
            D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Hide_Plane, Wire);
         begin
            Outcome := Cursor.Bad_State;
            if D.Valid and then D.Value = Cursor_Plane_Number then
               Cursor.Hide (Outcome);
            end if;
            Result := Plane_Status (GP.Hide_Plane);
         end;
      else
         Result := Status (GP.Query, GP.Unsupported);
         Result.Label := Request.tag.label;
      end if;
      Delivered := Intel_GPU_Replies.Respond (Sender, CuBit.Desktop_Messages.From_Wire (Result));
   end Handle;

   Report_Interval_Ms : constant := 1_000;
   Reported_At : Unsigned_64 := 0;
   procedure Report (Now_Ms : Unsigned_64) is
      Item : Cursor.Counters;
   begin
      if Now_Ms = Unsigned_64'Last or else Now_Ms < Reported_At + Report_Interval_Ms then
         return;
      end if;
      Reported_At := Now_Ms;
      if Flip.Ready then
         declare
            F : Flip.Counters;
         begin
            Flip.Take (F);
            if F.Armed + F.Latched + F.Writes_To_Live + F.Faults > 0 then
               Log ("intel-gpu: flips per-second vblanks=" & Unsigned_32'Image (F.Vblanks) &
                    " armed=" & Natural'Image (F.Armed) &
                    " latched=" & Natural'Image (F.Latched) &
                    " superseded=" & Natural'Image (F.Superseded) &
                    " late=" & Natural'Image (F.Late) &
                    " writes_to_live=" & Natural'Image (F.Writes_To_Live) &
                    " faults=" & Natural'Image (F.Faults) &
                    " latch_us_avg=" & Unsigned_64'Image
                      (if F.Latched = 0 then 0 else F.Latency_Total_Us / Unsigned_64 (F.Latched)) &
                    " latch_us_max=" & Unsigned_64'Image (F.Latency_Max_Us) &
                    " slack_us_avg=" & Unsigned_64'Image
                      (if F.Latched = 0 then 0 else F.Slack_Total_Us / Unsigned_64 (F.Latched)) &
                    " slack_us_max=" & Unsigned_64'Image (F.Slack_Max_Us) &
                    " lag_us_avg=" & Unsigned_64'Image
                      (if F.Latched = 0 then 0 else F.Lag_Total_Us / Unsigned_64 (F.Latched)) &
                    " lag_us_max=" & Unsigned_64'Image (F.Lag_Max_Us) &
                    " flip_timed=" & Natural'Image (F.Flip_Timed) &
                    " count_timed=" & Natural'Image (F.Count_Timed) &
                    " disagreed=" & Natural'Image (F.Disagreed) &
                    " clamped=" & Natural'Image (F.Clamped) &
                    " period_us=" & Unsigned_64'Image (F.Period_Us));
            end if;
         end;
      end if;
      Cursor.Take (Item);
      if Item.Shows + Item.Moves + Item.Hides + Item.Failures = 0 then
         return;
      end if;
      Log ("intel-gpu: cursor per-second moves=" & Natural'Image (Item.Moves) &
           " move-writes=" & Natural'Image (Item.Move_Writes) &
           " shows=" & Natural'Image (Item.Shows) &
           " hides=" & Natural'Image (Item.Hides) &
           " off-pipe=" & Natural'Image (Item.Off_Pipe) &
           " failures=" & Natural'Image (Item.Failures));
   end Report;
end Intel_GPU_Display_Executor;
