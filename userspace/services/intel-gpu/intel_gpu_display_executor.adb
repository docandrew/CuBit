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
with CuBit.Waits;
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
with Intel_GPU_Dekel_PLL;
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
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Ignored := CuBit.Waits.Sleep_For (1);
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
   package DKL renames Intel_GPU_Dekel_PLL;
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
   function Dekel_Page_Of (TC : R.TC_Index) return MPages.Dekel_Page is
     (MPages.Page'Val (MPages.Page'Pos (MPages.Dekel_TC1) + TC));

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
   use type PD.Port_State, PD.Sense, PD.EDID_Outcome, PD.EDID_Channel, PD.Connector,
            PD.PHY_Kind, PD.Sink_Path, PD.Port;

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
                CDCLK => Natural'Min (Display_State.CDCLK_kHz, MA.CD_Clock_kHz'Last),
                Legacy_Type_C => False);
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
      Sink : C.Sink_Limits;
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
      Entry_Of.Sink := Sink_Of;
      Entry_Of.Kind := PD.Connector_Of
        (Entry_Of.Sense, Entry_Of.Outcome,
         PD.Interface_Of (Base (PD.EDID_Revision_Byte), Base (PD.EDID_Video_Input_Byte)), Sink_Of.HDMI);
      Entry_Of.Modes := new C.Mode_List (C.Capacity (Read_Count));
      C.Collect (Base, Extensions (1 .. Read_Count), Entry_Of.Modes.all);
      Entry_Of.Verdicts := new MA.Verdict_Array'(MA.Judge_All
        (Entry_Of.Modes.all,
         (Port => PD.DDI_Of (Item), Link => MA.TMDS_Link (Sink_Of), Sink => Sink_Of,
          CDCLK => Natural'Min (Display_State.CDCLK_kHz, MA.CD_Clock_kHz'Last),
          Legacy_Type_C => PD.PHY_Of (Item) = PD.Type_C_PHY
                           and then Entry_Of.Sense.Live = PD.Sink
                           and then Entry_Of.Sense.Path = PD.Legacy)));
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
   OP_Set_Power : constant Unsigned_32 := OM.Code (OD.GPU_Backend, OM.Set_Power);
   function Mode_Label (Label : Unsigned_32) return Boolean is
     (Label in OP_Catalog | OP_Description | OP_Watch | OP_Set_Mode | OP_List_Mode | OP_Identify | OP_Set_Power);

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

   ---------------------------------------------------------------------------
   --  DISP-010: External Legacy Type-C HDMI (Dekel PHY + DKL PLL + free pipe)
   --  light-up, teardown, hardware mirror fallback, and independent Output 1
   --  scanout + hardware cursor for extended desktop.
   ---------------------------------------------------------------------------
   type External_State is record
      Active          : Boolean        := False;
      Port            : PD.Port        := PD.DDI_TC2;
      Pipe            : Topology.Pipe  := Topology.B;
      Transcoder      : R.Transcoder   := R.B;
      Width           : Positive       := 1920;
      Height          : Positive       := 1080;
      Refresh_mHz     : Unsigned_32    := 60_000;
      Write_SCDC      : Boolean        := False;
      TMDS_Config     : Unsigned_8     := 0;
      Mirrors_Primary : Boolean        := False;
      Cursor_Mirrored : Boolean        := False;
      Plane_DDB       : Unsigned_32    := 0;
      Cursor_DDB      : Unsigned_32    := 0;
   end record;
   Ext          : External_State;
   Ext_User_Off : Boolean := False;
   Ext_DPMS_Off : Boolean := False;
   Ext_Saved_Plane_Ctl  : Unsigned_32 := 0;
   Ext_Saved_Trans_Conf : Unsigned_32 := 0;
   Ext_Saved_DDI_Func   : Unsigned_32 := 0;
   Ext_Saved_DDI_Buf    : Unsigned_32 := 0;
   Ext_Saved_Video_Dip  : Unsigned_32 := 0;
   Ext_Saved_DPMS_Valid : Boolean     := False;

   --  Primary pipe (Output 0, eDP / firmware primary) DPMS blanking state.
   --  Turns off PCH eDP backlight enable + PWM enable while keeping PLANE_CTL,
   --  panel power, and pipe/vblank timing 100% alive so Intel_GPU_Primary_Flip
   --  never stalls or faults and wake is instant (< 1 ms, zero flicker).
   Primary_DPMS_Off          : Boolean     := False;
   Primary_Saved_PP_Ctl      : Unsigned_32 := 0;
   Primary_Saved_PP_Valid    : Boolean     := False;
   Primary_Saved_BLC1        : Unsigned_32 := 0;
   Primary_Saved_BLC1_Valid  : Boolean     := False;
   Primary_Saved_BLC2        : Unsigned_32 := 0;
   Primary_Saved_BLC2_Valid  : Boolean     := False;

   --  Output 1 independent scanout & cursor backing (published once at boot).
   --  Exact 1920x1080x4 + 1 guard page (2026 pages = 7.91 MiB per buffer,
   --  24 MiB total for 3 buffers) to keep below-4-GiB order-9 DMA usage compact.
   Ext_Max_Scanout_Pages : constant Natural := 2_026;
   Ext_Scanout_Ready     : Boolean := False;
   Ext_Scanout_Bases     : Flip.GGTT_Bases := [others => 0];
   Ext_Scanout_CPU       : Flip.CPU_Addresses := [others => 0];
   Ext_Scanout_Bytes     : Unsigned_64 := 0;
   Ext_Scanout_Attempts  : array (Flip.Index) of Surface_Publication.Attempt;
   Ext_Scanout_Mem       : array (Flip.Index) of MO.Memory := [others => MO.No_Memory];
   Ext_Lent_Mem          : array (Flip.Index) of MO.Memory := [others => MO.No_Memory];
   Ext_Cursor_Ready      : Boolean := False;
   Ext_Cursor_Attempt    : Surface_Publication.Attempt;
   Ext_Cursor_Staging    : Intel_GPU_Buffer_Reply.Backing;
   Ext_Cursor_Surf_CPU   : Unsigned_64 := 0;
   Ext_Cursor_Bases      : CS.Bases := [others => 0];
   Ext_Cursor_Armed      : Unsigned_32 := 0;
   Ext_Cursor_Img        : CP.Image := (CP.Width_64, 64, CP.VTd_Base_Alignment);
   Ext_Cursor_Defined    : Boolean := False;
   Ext_Cursor_Empty      : Boolean := False;
   Ext_Cursor_Enabled    : Boolean := False;
   Ext_Cursor_X          : Integer := 0;
   Ext_Cursor_Y          : Integer := 0;
   Ext_Cursor_Mem        : MO.Memory := MO.No_Memory;
   Ext_Present_Reply     : Intel_GPU_Replies.Owed;
   Ext_Present_Owed      : Boolean := False;
   Ext_Armed_Base        : Unsigned_32 := 0;
   Ext_Armed_At_Us       : Unsigned_64 := 0;
   --  True once display.svc has claimed Output 1 for independent extended
   --  desktop scanout; preserved across HDMI unplug/replug / KVM switches so
   --  re-plugging restores Pipe B straight into Extend mode (not mirror).
   Ext_Claimed           : Boolean := False;
   Ext_Last_Buf          : Flip.Index := 0;
   --  True when the user or display scene explicitly chose hardware Mirror
   --  mode on the external output (Pipe B scans out Pipe A with zero copy and
   --  is reported as Detected_Only + Lit so desktop.svc uses 1 viewport).
   Ext_Mirror_Mode       : Boolean := False;

   procedure Answer_Watch;
   procedure Answer_Ext_Present (Code : Unsigned_64);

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
               (if Primary_DPMS_Off then OD.Connected_Not_Lit else OD.Lit),
               To_Connector (Lit_Connector),
               OD.Extent (Flip.Width), OD.Extent (Flip.Height))
         else (OD.Detected_Only, OD.Intel_Display, 0, Advertised_W, Advertised_H,
               OD.Millimetres (Monitor_Size.Width_MM), OD.Millimetres (Monitor_Size.Height_MM),
               (if Primary_DPMS_Off then OD.Connected_Not_Lit else OD.Lit),
               To_Connector (Lit_Connector)));
      --  Output 1: lit external HDMI with independent Pipe B scanout buffers
      --  (Extend mode). In Mirror mode, Pipe B scans out Pipe A directly and
      --  is reported below as Detected_Only + Lit so desktop.svc uses 1 viewport
      --  while Settings can still identify it and switch back to Extend.
      if Ext.Active and then not Ext_Mirror_Mode and then Ext_Scanout_Ready
        and then Result.Count < OD.Output_Count'Last
      then
         declare
            Item : Port_Record renames Ports (Ext.Port);
            Adv_W : OD.Extent := OD.Extent (Natural'Min (Ext.Width, OD.Extent'Last));
            Adv_H : OD.Extent := OD.Extent (Natural'Min (Ext.Height, OD.Extent'Last));
         begin
            if Item.Advertised /= 0 and then Item.Modes /= null
              and then Item.Advertised <= Item.Modes.Count
            then
               Adv_W := OD.Extent (Natural'Min (Item.Modes.Items (Item.Advertised).Timing.Width,
                                                OD.Extent'Last));
               Adv_H := OD.Extent (Natural'Min (Item.Modes.Items (Item.Advertised).Timing.Height,
                                                OD.Extent'Last));
            end if;
            Result.Count := Result.Count + 1;
            Result.Items (Result.Count) :=
              (OD.Backend_Ready, OD.Intel_Display, 1, Adv_W, Adv_H,
               OD.Millimetres (Item.Size.Width_MM), OD.Millimetres (Item.Size.Height_MM),
               OD.Lit, To_Connector (Item.Kind),
               OD.Extent (Natural'Min (Ext.Width, OD.Extent'Last)),
               OD.Extent (Natural'Min (Ext.Height, OD.Extent'Last)));
         end;
      end if;
      --  DISP-009/010: attached monitors not driving an independent desktop
      --  output (either Connected_Not_Lit or hardware-mirrored Detected_Only + Lit).
      for P in PD.Port loop
         if Ports (P).State = PD.Connected_Not_Lit
           and then not (Ext.Active and then not Ext_Mirror_Mode and then Ext_Scanout_Ready and then P = Ext.Port)
           and then Result.Count < OD.Output_Count'Last
         then
            declare
               Item : Port_Record renames Ports (P);
               Width, Height : OD.Extent := OD.Extent'First;
               Conn : constant OD.Connection_State :=
                 (if Ext.Active and then Ext_Mirror_Mode and then P = Ext.Port
                  then OD.Lit else OD.Connected_Not_Lit);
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
                  Conn, To_Connector (Item.Kind));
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
      if Natural (Output) = 1 and then Ext.Active and then not Ext_Mirror_Mode
        and then Ext_Scanout_Ready
      then
         return (True, Ext.Port);
      end if;
      for P in PD.Port loop
         if Natural (Output) = Native_Of (P) and then Ports (P).State = PD.Connected_Not_Lit then
            return (True, P);
         end if;
      end loop;
      return (Found => False);
   end Route;

   --  GGTT bases of the primary pipe's three scanout buffers (populated by
   --  Setup_Scanout) and the most recently armed buffer index, so an active
   --  mirrored external HDMI pipe tracks every primary flip with zero copy.
   Scanout_Bases    : Flip.GGTT_Bases := [others => 0];
   Current_Flip_Idx : Flip.Index := 0;

   procedure Blank_Primary_Display (OK : out Boolean) is
      W_OK      : Boolean := False;
      Cur_Val   : Unsigned_32;
      BL_Status : Boolean := False;
   begin
      OK := False;
      if not Output_Selected or else not Page_Ready then
         return;
      end if;
      if Primary_DPMS_Off then
         OK := True;
         return;
      end if;

      --  Best-effort map of PCH panel & backlight pages (works gracefully even
      --  during a live driver hot-swap against an older devmgr).
      if Scan_Register_Base /= 0 and then Display_Owner then
         if not Intel_GPU_Modeset_Mapping.Ready (MPages.South_Panel) then
            Log ("intel-gpu: South_Panel page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.South_Panel));
         end if;
         if not Intel_GPU_Modeset_Mapping.Ready (MPages.South_Backlight) then
            Log ("intel-gpu: South_Backlight page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.South_Backlight));
         end if;
      end if;

      --  Disable PCH backlight PWM and panel backlight enable if active.
      --  Keep PLANE_CTL & TRANSCONF alive so primary flips never stall/fault.
      Primary_Saved_BLC1_Valid := False;
      Primary_Saved_BLC2_Valid := False;
      Primary_Saved_PP_Valid   := False;
      if Intel_GPU_Modeset_Mapping.Ready (MPages.South_Backlight) then
         Cur_Val := Read_MMIO (R.BXT_BLC_PWM_CTL1);
         if Cur_Val /= Unsigned_32'Last and then (Cur_Val and R.BXT_BLC_PWM_Enable) /= 0 then
            Primary_Saved_BLC1       := Cur_Val;
            Primary_Saved_BLC1_Valid := True;
            Store (Modeset_Address (MPages.South_Backlight, R.BXT_BLC_PWM_CTL1),
                   Cur_Val and not R.BXT_BLC_PWM_Enable, W_OK);
            BL_Status := BL_Status or W_OK;
         end if;
         Cur_Val := Read_MMIO (R.BXT_BLC_PWM_CTL2);
         if Cur_Val /= Unsigned_32'Last and then (Cur_Val and R.BXT_BLC_PWM_Enable) /= 0 then
            Primary_Saved_BLC2       := Cur_Val;
            Primary_Saved_BLC2_Valid := True;
            Store (Modeset_Address (MPages.South_Backlight, R.BXT_BLC_PWM_CTL2),
                   Cur_Val and not R.BXT_BLC_PWM_Enable, W_OK);
            BL_Status := BL_Status or W_OK;
         end if;
      end if;
      if Intel_GPU_Modeset_Mapping.Ready (MPages.South_Panel) then
         Cur_Val := Read_MMIO (R.PCH_PP_CONTROL);
         if Cur_Val /= Unsigned_32'Last and then (Cur_Val and R.PP_Backlight_Enable) /= 0 then
            Primary_Saved_PP_Ctl   := Cur_Val;
            Primary_Saved_PP_Valid := True;
            Store (Modeset_Address (MPages.South_Panel, R.PCH_PP_CONTROL),
                   Cur_Val and not R.PP_Backlight_Enable, W_OK);
            BL_Status := BL_Status or W_OK;
         end if;
      end if;

      Primary_DPMS_Off := True;
      OK := True;
      Log ("intel-gpu: primary DPMS Power_Off (backlight_off=" &
           Boolean'Image (BL_Status) & "; plane/vblank alive)");
   end Blank_Primary_Display;

   procedure Unblank_Primary_Display (OK : out Boolean) is
      W_OK    : Boolean := False;
      BL_Rest : Boolean := False;
   begin
      OK := False;
      if not Output_Selected or else not Page_Ready then
         return;
      end if;

      --  Restore PCH panel backlight enable and backlight PWM.
      if Primary_Saved_PP_Valid and then Intel_GPU_Modeset_Mapping.Ready (MPages.South_Panel) then
         Store (Modeset_Address (MPages.South_Panel, R.PCH_PP_CONTROL),
                Primary_Saved_PP_Ctl or R.PP_Backlight_Enable, W_OK);
         BL_Rest := BL_Rest or W_OK;
         Primary_Saved_PP_Valid := False;
      end if;
      if Primary_Saved_BLC1_Valid and then Intel_GPU_Modeset_Mapping.Ready (MPages.South_Backlight) then
         Store (Modeset_Address (MPages.South_Backlight, R.BXT_BLC_PWM_CTL1),
                Primary_Saved_BLC1 or R.BXT_BLC_PWM_Enable, W_OK);
         BL_Rest := BL_Rest or W_OK;
         Primary_Saved_BLC1_Valid := False;
      end if;
      if Primary_Saved_BLC2_Valid and then Intel_GPU_Modeset_Mapping.Ready (MPages.South_Backlight) then
         Store (Modeset_Address (MPages.South_Backlight, R.BXT_BLC_PWM_CTL2),
                Primary_Saved_BLC2 or R.BXT_BLC_PWM_Enable, W_OK);
         BL_Rest := BL_Rest or W_OK;
         Primary_Saved_BLC2_Valid := False;
      end if;

      if Primary_DPMS_Off then
         Primary_DPMS_Off := False;
         Log ("intel-gpu: primary DPMS Power_On (backlight_on=" &
              Boolean'Image (BL_Rest) & ")");
      end if;
      OK := True;
   end Unblank_Primary_Display;

   function Ext_Display_Address (Offset : Unsigned_32) return Unsigned_64 is
      Page_Off : constant Unsigned_32 := Offset and not Unsigned_32'(Page_Bytes - 1);
      In_Page  : constant Unsigned_32 := Offset mod Page_Bytes;
   begin
      if not Display_Owner or else not Intel_GPU_Display_Mapping.Ready or else Offset mod 4 /= 0 then
         return 0;
      end if;
      for Slot in Intel_GPU_Display_Pages.Page_Index loop
         if Intel_GPU_Display_Pages.Offset (Slot) = Unsigned_64 (Page_Off) then
            return Intel_GPU_Display_Mapping.Virtual_Base
                   + Unsigned_64 (Slot) * Page_Bytes
                   + Unsigned_64 (In_Page);
         end if;
      end loop;
      return 0;
   end Ext_Display_Address;

   procedure Ext_Write_Display (Offset, Value : Unsigned_32; OK : out Boolean) is
   begin
      Store (Ext_Display_Address (Offset), Value, OK);
   end Ext_Write_Display;

   procedure Ext_Write_Pipe (P : Topology.Pipe; Off_In_Pipe, Value : Unsigned_32; OK : out Boolean) is
      Idx : constant PP.Page_Index := Topology.Pipe'Pos (P);
   begin
      if not Display_Owner or else not Intel_GPU_Pipe_Mapping.Ready (Idx)
        or else Off_In_Pipe >= Page_Bytes or else Off_In_Pipe mod 4 /= 0
      then
         OK := False;
         return;
      end if;
      Store (PP.Address (Idx) + Unsigned_64 (Off_In_Pipe), Value, OK);
   end Ext_Write_Pipe;

   procedure Ext_Write_Trans (X : R.Transcoder; Off_In_Trans, Value : Unsigned_32; OK : out Boolean) is
      MP_Page : constant MPages.Transcoder_Page := Modeset_Page_Of (X);
      Abs_Off : constant Unsigned_32 := R.Transcoder_Base (X) + Off_In_Trans;
   begin
      Store (Modeset_Address (MP_Page, Abs_Off), Value, OK);
   end Ext_Write_Trans;

   procedure Ext_Write_DDI_Buf (Port : R.DDI_Port; Value : Unsigned_32; OK : out Boolean) is
      Off : constant Unsigned_32 := R.DDI_Buffer_Control (Port);
   begin
      if not Display_Owner or else not Intel_GPU_PHY_Mapping.Ready then
         OK := False;
         return;
      end if;
      Store (Intel_GPU_PHY_Pages.Virtual_Base + Unsigned_64 (Off - R.DDI_BUF_CTL_A), Value, OK);
   end Ext_Write_DDI_Buf;

   procedure DKL_Read_Reg (TC : R.TC_Index; Reg : DKL.Reg_Address; Value : out Unsigned_32; OK : out Boolean) is
      W_OK : Boolean;
   begin
      Value := 0;
      OK := False;
      Store (Modeset_Address (MPages.HIP_Index, R.HIP_INDEX_REG0), DKL.HIP_Value (TC, Reg.Bank), W_OK);
      if not W_OK then
         return;
      end if;
      Value := Read_MMIO (DKL.MMIO_Offset (TC, Reg));
      OK := True;
   end DKL_Read_Reg;

   procedure DKL_Write_Reg (TC : R.TC_Index; Reg : DKL.Reg_Address; Value : Unsigned_32; OK : out Boolean) is
      W_OK : Boolean;
   begin
      OK := False;
      Store (Modeset_Address (MPages.HIP_Index, R.HIP_INDEX_REG0), DKL.HIP_Value (TC, Reg.Bank), W_OK);
      if not W_OK then
         return;
      end if;
      Store (Modeset_Address (Dekel_Page_Of (TC), DKL.MMIO_Offset (TC, Reg)), Value, OK);
   end DKL_Write_Reg;

   procedure DKL_RMW_Reg
     (TC : R.TC_Index; Reg : DKL.Reg_Address; Clear_Mask, Set_Bits : Unsigned_32; OK : out Boolean)
   is
      Cur : Unsigned_32;
      R_OK : Boolean;
   begin
      DKL_Read_Reg (TC, Reg, Cur, R_OK);
      if not R_OK then
         OK := False;
         return;
      end if;
      DKL_Write_Reg (TC, Reg, (Cur and not Clear_Mask) or (Set_Bits and Clear_Mask), OK);
   end DKL_RMW_Reg;

   function Wait_MMIO_Mask
     (Offset, Mask : Unsigned_32; Want_Set : Boolean; Budget_Ms : Positive) return Boolean
   is
      Start : constant Unsigned_64 := Monotonic_Us;
      Limit : constant Unsigned_64 := Unsigned_64 (Budget_Ms) * 1_000;
      Now   : Unsigned_64;
   begin
      loop
         if ((Read_MMIO (Offset) and Mask) /= 0) = Want_Set then
            return True;
         end if;
         Now := Monotonic_Us;
         if Start = Unsigned_64'Last or else Now = Unsigned_64'Last
           or else Now < Start or else Now - Start >= Limit
         then
            return False;
         end if;
         Pause_One_Ms;
      end loop;
   end Wait_MMIO_Mask;

   procedure Sync_External_Flip (Surface_GGTT : Unsigned_32) is
      OK : Boolean := True;
   begin
      if Ext.Active and then not Ext_DPMS_Off and then Ext.Mirrors_Primary and then Surface_GGTT /= 0 then
         Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Surface_GGTT, OK);
         if not OK then
            null;
         end if;
      end if;
   end Sync_External_Flip;

   procedure Sync_External_Cursor is
      Prim_Base : constant Unsigned_32 :=
        16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Selection.Pipe);
      OK : Boolean := True;
   begin
      if not Ext.Active or else Ext_DPMS_Off or else not Ext.Cursor_Mirrored or else not Cursor.Ready then
         return;
      end if;
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.FBC_Control), 0, OK);
      Ext_Write_Pipe
        (Ext.Pipe, CP.Page_Offset (CP.Control),
         Read_MMIO (Prim_Base + CP.Page_Offset (CP.Control)) and not 16#0500_0000#, OK);
      Ext_Write_Pipe
        (Ext.Pipe, CP.Page_Offset (CP.Position_Field),
         Read_MMIO (Prim_Base + CP.Page_Offset (CP.Position_Field)), OK);
      Ext_Write_Pipe
        (Ext.Pipe, CP.Page_Offset (CP.Base),
         Read_MMIO (Prim_Base + CP.Page_Offset (CP.Base)), OK);
      if not OK then
         null;
      end if;
   end Sync_External_Cursor;

   --  Non-disruptive DPMS standby on active external HDMI (Pipe B): turns off
   --  plane, transcoder, and DDI transmitter so the monitor enters true DPMS
   --  standby while keeping Dekel PLL, power wells, and Output 1's catalog/pool
   --  intact (zero display.svc teardown, zero desktop.svc reopen, instant wake).
   procedure Blank_External_HDMI_DPMS is
      DDI_Port : constant R.DDI_Port := PD.DDI_Of (Ext.Port);
      P_Base   : constant Unsigned_32 := 16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Ext.Pipe);
      T_Base   : constant Unsigned_32 := R.Transcoder_Base (Ext.Transcoder);
      OK       : Boolean := True;
      Done     : Boolean := True;
      S_Stat   : DDC.Status := DDC.OK;
   begin
      if not Ext.Active or else Ext_DPMS_Off or else not R.Is_Type_C (DDI_Port) then
         return;
      end if;
      if Ext_Present_Owed then
         Answer_Ext_Present (GPU_Status_OK);
      end if;
      Ext_Saved_Plane_Ctl  := Read_MMIO (P_Base + MP.PLANE_CTL);
      Ext_Saved_Trans_Conf := Read_MMIO (P_Base + (R.TRANSCONF - 16#7_0000#));
      Ext_Saved_DDI_Func   := Read_MMIO (T_Base + R.TRANS_DDI_FUNC_CTL);
      Ext_Saved_DDI_Buf    := Read_MMIO (R.DDI_Buffer_Control (DDI_Port));
      Ext_Saved_Video_Dip  := Read_MMIO (T_Base + MP.VIDEO_DIP_CTL);
      Ext_Saved_DPMS_Valid := True;

      --  1. Disable Pipe B cursor and primary plane, wait 1 vblank.
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Control), 0, OK);
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Base), 0, OK);
      Ext_Write_Pipe (Ext.Pipe, MP.PLANE_CTL, Ext_Saved_Plane_Ctl and not MP.Plane_Enable, OK);
      Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Read_MMIO (P_Base + MP.PLANE_SURF), OK);
      for Wait_I in 1 .. 25 loop
         Pause_One_Ms;
      end loop;

      --  2. Disable transcoder, DDI function, DIP infoframes, SCDC, and DDI TX buffer.
      Ext_Write_Pipe (Ext.Pipe, R.TRANSCONF - 16#7_0000#,
                      Ext_Saved_Trans_Conf and not R.Transcoder_Enable, OK);
      Done := Wait_MMIO_Mask (P_Base + (R.TRANSCONF - 16#7_0000#), R.Transcoder_State, False, 100);
      Ext_Write_Trans (Ext.Transcoder, R.TRANS_DDI_FUNC_CTL,
                       Ext_Saved_DDI_Func and not R.DDI_Function_Enable, OK);
      if Ext.Write_SCDC and then Ext.TMDS_Config /= 0 then
         DDC.Write_Bytes (Pin_Of (DDI_Port), DDC.SCDC, [Unsigned_8 (MP.SCDC_TMDS_Config), 0], S_Stat);
      end if;
      Ext_Write_Trans (Ext.Transcoder, MP.VIDEO_DIP_CTL, 0, OK);
      Ext_Write_DDI_Buf (DDI_Port, Ext_Saved_DDI_Buf and not R.DDI_Buffer_Enable, OK);
      Done := Wait_MMIO_Mask (R.DDI_Buffer_Control (DDI_Port), R.DDI_Buffer_Idle, True, 20);
      pragma Unreferenced (OK, Done, S_Stat);

      Ext_DPMS_Off := True;
      Log ("intel-gpu: external HDMI DPMS Power_Off on " & PD.Port_Name (Ext.Port) &
           " (TX blanked; Pipe " & FO.Pipe_Name (Ext.Pipe) & " & Output 1 kept attached)");
   end Blank_External_HDMI_DPMS;

   procedure Unblank_External_HDMI_DPMS (Success : out Boolean) is
      DDI_Port : constant R.DDI_Port := PD.DDI_Of (Ext.Port);
      P_Base   : constant Unsigned_32 := 16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Ext.Pipe);
      W_OK     : Boolean := True;
      Started  : Boolean := False;
      S_Stat   : DDC.Status := DDC.OK;
      Surf     : Unsigned_32;
   begin
      Success := False;
      if not Ext.Active or else not Ext_DPMS_Off or else not Ext_Saved_DPMS_Valid
        or else not R.Is_Type_C (DDI_Port)
      then
         return;
      end if;

      --  Match Intel Display 13 enable order (same as Light_Up_External_HDMI):
      --  1. Re-enable Pipe B primary plane & arm current scanout buffer.
      Surf :=
        (if Ext.Mirrors_Primary then
           (if Scanout_Bases (Current_Flip_Idx) /= 0
            then Scanout_Bases (Current_Flip_Idx) else Selection.Surface)
         else Ext_Scanout_Bases (Ext_Last_Buf));
      Ext_Write_Pipe (Ext.Pipe, MP.PLANE_CTL, Ext_Saved_Plane_Ctl or MP.Plane_Enable, W_OK);
      Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Surf, W_OK);

      --  2. Re-enable TRANS_DDI_FUNC_CTL and TRANSCONF, wait for transcoder state.
      Ext_Write_Trans (Ext.Transcoder, R.TRANS_DDI_FUNC_CTL,
                       Ext_Saved_DDI_Func or R.DDI_Function_Enable, W_OK);
      Ext_Write_Pipe (Ext.Pipe, R.TRANSCONF - 16#7_0000#,
                      Ext_Saved_Trans_Conf or R.Transcoder_Enable, W_OK);
      Started := Wait_MMIO_Mask (P_Base + (R.TRANSCONF - 16#7_0000#), R.Transcoder_State, True, 100);
      if not Started then
         Log ("intel-gpu: external HDMI fast DPMS wake failed (TRANSCONF did not start)");
         return;
      end if;

      --  3. Re-arm SCDC (if >340 MHz) and enable DDI_BUF_CTL with TC ownership.
      if Ext.Write_SCDC and then Ext.TMDS_Config /= 0 then
         DDC.Write_Bytes (Pin_Of (DDI_Port), DDC.SCDC,
                          [Unsigned_8 (MP.SCDC_TMDS_Config), Ext.TMDS_Config], S_Stat);
         Pause_One_Ms;
         Pause_One_Ms;
      end if;
      Ext_Write_DDI_Buf
        (DDI_Port, Ext_Saved_DDI_Buf or R.DDI_Buffer_Enable or R.DDI_Buffer_TC_PHY_Ownership, W_OK);
      Started := Wait_MMIO_Mask (R.DDI_Buffer_Control (DDI_Port), R.DDI_Buffer_Idle, False, 20);
      if not Started then
         Log ("intel-gpu: external HDMI fast DPMS wake failed (DDI_BUF_CTL stayed idle)");
         return;
      end if;
      if Ext_Saved_Video_Dip /= 0 then
         Ext_Write_Trans (Ext.Transcoder, MP.VIDEO_DIP_CTL, Ext_Saved_Video_Dip, W_OK);
      end if;
      pragma Unreferenced (W_OK, S_Stat);

      Ext_DPMS_Off         := False;
      Ext_Saved_DPMS_Valid := False;
      Success              := True;
      Log ("intel-gpu: external HDMI fast DPMS Power_On on " & PD.Port_Name (Ext.Port));
   end Unblank_External_HDMI_DPMS;

   procedure Tear_Down_External_HDMI is
      DDI_Port : constant R.DDI_Port := PD.DDI_Of (Ext.Port);
      TC       : R.TC_Index;
      P_Base   : constant Unsigned_32 := 16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Ext.Pipe);
      T_Base   : constant Unsigned_32 := R.Transcoder_Base (Ext.Transcoder);
      OK       : Boolean := True;
      Done     : Boolean := True;
      S_Stat   : DDC.Status := DDC.OK;
      Cur_Val  : Unsigned_32;
   begin
      Ext_DPMS_Off         := False;
      Ext_Saved_DPMS_Valid := False;
      if Ext_Present_Owed then
         Answer_Ext_Present (GPU_Status_OK);
      end if;
      if not Ext.Active or else not R.Is_Type_C (DDI_Port) then
         Ext.Active := False;
         return;
      end if;
      TC := R.TC_Of (DDI_Port);
      Log ("intel-gpu: tearing down external HDMI on port " & PD.Port_Name (Ext.Port) &
           " pipe " & FO.Pipe_Name (Ext.Pipe));

      --  1. Disable cursor and primary plane on external pipe, wait 1 vblank.
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Control), 0, OK);
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Base), 0, OK);
      Cur_Val := Read_MMIO (P_Base + MP.PLANE_CTL);
      Ext_Write_Pipe (Ext.Pipe, MP.PLANE_CTL, Cur_Val and not MP.Plane_Enable, OK);
      Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Read_MMIO (P_Base + MP.PLANE_SURF), OK);
      for Wait_I in 1 .. 25 loop
         Pause_One_Ms;
      end loop;

      --  2. Disable transcoder, wait for pipe state to clear, disable DDI function.
      Cur_Val := Read_MMIO (P_Base + (R.TRANSCONF - 16#7_0000#));
      Ext_Write_Pipe (Ext.Pipe, R.TRANSCONF - 16#7_0000#, Cur_Val and not R.Transcoder_Enable, OK);
      Done := Wait_MMIO_Mask (P_Base + (R.TRANSCONF - 16#7_0000#), R.Transcoder_State, False, 100);
      Cur_Val := Read_MMIO (T_Base + R.TRANS_DDI_FUNC_CTL);
      Ext_Write_Trans
        (Ext.Transcoder, R.TRANS_DDI_FUNC_CTL,
         Cur_Val and not (R.DDI_Function_Enable
                          or Shift_Left (R.DDI_Select_Mask, R.DDI_Select_Shift)
                          or Shift_Left (R.DDI_Mode_Mask, R.DDI_Mode_Shift)),
         OK);

      --  3. Clear SCDC scrambling if active, disable DIP infoframes, disable DDI buffer.
      if Ext.Write_SCDC and then Ext.TMDS_Config /= 0 then
         DDC.Write_Bytes (Pin_Of (DDI_Port), DDC.SCDC, [Unsigned_8 (MP.SCDC_TMDS_Config), 0], S_Stat);
      end if;
      Ext_Write_Trans (Ext.Transcoder, MP.VIDEO_DIP_CTL, 0, OK);
      Cur_Val := Read_MMIO (R.DDI_Buffer_Control (DDI_Port));
      Ext_Write_DDI_Buf (DDI_Port, Cur_Val and not R.DDI_Buffer_Enable, OK);
      Done := Wait_MMIO_Mask (R.DDI_Buffer_Control (DDI_Port), R.DDI_Buffer_Idle, True, 20);

      --  4. Disconnect transcoder clock, disable DDI_IO, gate DPCLKA TC clock, clear DDI_CLK_SEL.
      Ext_Write_Display
        (R.TRANS_CLK_SEL_A + R.Clock_Select_Stride * R.Transcoder'Pos (Ext.Transcoder), 0, OK);
      Cur_Val := Read_MMIO (R.ICL_PWR_WELL_CTL_DDI2);
      Ext_Write_Display (R.ICL_PWR_WELL_CTL_DDI2, Cur_Val and not R.TC_Power_Well_Request (TC), OK);
      Done := Wait_MMIO_Mask (R.ICL_PWR_WELL_CTL_DDI2, R.TC_Power_Well_State (TC), False, 20);
      Store (Modeset_Address (MPages.PLL_Configuration, R.ICL_DPCLKA_CFGCR0),
             Read_MMIO (R.ICL_DPCLKA_CFGCR0) or R.DPCLKA_TC_Clock_Off (TC), OK);
      Ext_Write_Display (R.DDI_Clock_Select (DDI_Port), R.DDI_CLK_SEL_None, OK);

      --  5. Disable and power off Dekel PLL, clear FIA TX lane enable.
      Cur_Val := Read_MMIO (R.ADLP_TC_PLL_Enable (TC));
      Ext_Write_Display (R.ADLP_TC_PLL_Enable (TC), Cur_Val and not R.PLL_Enable, OK);
      Done := Wait_MMIO_Mask (R.ADLP_TC_PLL_Enable (TC), R.PLL_Lock, False, 10);
      Cur_Val := Read_MMIO (R.ADLP_TC_PLL_Enable (TC));
      Ext_Write_Display (R.ADLP_TC_PLL_Enable (TC), Cur_Val and not R.PLL_Power_Enable, OK);
      Done := Wait_MMIO_Mask (R.ADLP_TC_PLL_Enable (TC), R.PLL_Power_State, False, 10);
      declare
         Modular  : constant Boolean :=
           (Read_MMIO (R.FIA1_Base + R.FIA_DFLEXDPSP_Offset) and R.MODULAR_FIA_Mask) /= 0;
         FIA_Page : constant MPages.Page :=
           (if Modular and then TC >= 2 then MPages.FIA2 else MPages.FIA1);
         FIA_Base : constant Unsigned_32 :=
           (if Modular and then TC >= 2 then R.FIA2_Base else R.FIA1_Base);
         FIA_Idx  : constant R.TC_Index := (if Modular then TC mod 2 else TC);
         DPMLE1   : constant Unsigned_32 := FIA_Base + R.FIA_DFLEXDPMLE1_Offset;
      begin
         if Intel_GPU_Modeset_Mapping.Ready (FIA_Page) then
            Store (Modeset_Address (FIA_Page, DPMLE1),
                   Read_MMIO (DPMLE1) and not R.DFLEXDPMLE1_Mask (FIA_Idx), OK);
         end if;
      end;

      --  6. Release AUX_USBC power well and TC PHY ownership (matching adlp_tc_phy_disconnect).
      Cur_Val := Read_MMIO (R.ICL_PWR_WELL_CTL_AUX2);
      Ext_Write_Display (R.ICL_PWR_WELL_CTL_AUX2, Cur_Val and not R.TC_Power_Well_Request (TC), OK);
      Cur_Val := Read_MMIO (R.DDI_Buffer_Control (DDI_Port));
      Ext_Write_DDI_Buf (DDI_Port, Cur_Val and not R.DDI_Buffer_TC_PHY_Ownership, OK);

      Ext.Active          := False;
      Ext.Mirrors_Primary := False;
      Ext.Cursor_Mirrored := False;
      if not OK or else not Done or else S_Stat /= DDC.OK then
         null;
      end if;
   end Tear_Down_External_HDMI;

   procedure Light_Up_External_HDMI
     (Item      : PD.Port;
      With_Mode : Boolean;
      Target    : OM.Mode_Request;
      Success   : out Boolean)
   is
      Port_Of   : Port_Record renames Ports (Item);
      DDI_Port  : constant R.DDI_Port := PD.DDI_Of (Item);
      TC        : R.TC_Index;
      Free_Pipe : Topology.Pipe;
      Have_Pipe : Boolean := False;
      Mode_Idx  : Natural := 0;
      Crystal   : DKL.Crystal_kHz;
   begin
      Success := False;
      if not Display_Owner or else not Output_Selected or else not Flip.Ready
        or else not R.Is_Type_C (DDI_Port)
        or else Port_Of.State /= PD.Connected_Not_Lit
        or else Port_Of.Outcome /= PD.Read_Valid
        or else Port_Of.Sense.Path /= PD.Legacy
        or else Port_Of.Modes = null or else Port_Of.Verdicts = null
        or else Display_State.Crystal = DD.Unknown
      then
         Log ("intel-gpu: external HDMI light-up refused on " & PD.Port_Name (Item) &
              " (precondition not met)");
         return;
      end if;

      TC := R.TC_Of (DDI_Port);
      case Display_State.Crystal is
         when DD.Crystal_19_2_MHz => Crystal := DKL.Ref_19_200;
         when DD.Crystal_24_MHz   => Crystal := DKL.Ref_24_000;
         when DD.Crystal_38_4_MHz => Crystal := DKL.Ref_38_400;
         when DD.Unknown          => return;
      end case;

      --  Pick a held display pipe other than the primary pipe (Pipe B on ADL-N eDP).
      if Selection.Pipe /= Topology.B and then Pipe_B_Held then
         Free_Pipe := Topology.B;
         Have_Pipe := True;
      elsif Selection.Pipe /= Topology.C and then Pipe_C_Held then
         Free_Pipe := Topology.C;
         Have_Pipe := True;
      elsif Selection.Pipe /= Topology.A and then Pipe_A_Held then
         Free_Pipe := Topology.A;
         Have_Pipe := True;
      end if;
      if not Have_Pipe then
         Log ("intel-gpu: external HDMI light-up refused: no free held pipe");
         return;
      end if;

      --  Select an admitted mode: explicit Target if requested, otherwise prefer
      --  an exact match to the primary scanout geometry closest to 60 Hz for 1:1
      --  hardware mirroring, falling back to any larger admitted mode (centered).
      declare
         Best_Diff : Unsigned_32 := Unsigned_32'Last;
         Best_Area : Unsigned_64 := Unsigned_64'Last;
      begin
         if With_Mode then
            for I in 1 .. Port_Of.Modes.Count loop
               declare
                  M : CuBit.Monitor_EDID.Timing renames Port_Of.Modes.Items (I).Timing;
                  R_mHz : constant Unsigned_32 := Listed_Refresh (M);
               begin
                  if Port_Of.Verdicts (I) = MA.Admitted
                    and then M.Width = Natural (Target.Size.Width)
                    and then M.Height = Natural (Target.Size.Height)
                    and then (Target.Rate = OM.Best_Rate or else R_mHz = Target.Refresh)
                  then
                     if Mode_Idx = 0 or else R_mHz > Listed_Refresh (Port_Of.Modes.Items (Mode_Idx).Timing) then
                        Mode_Idx := I;
                     end if;
                  end if;
               end;
            end loop;
         else
            --  Pass 1: exact 1:1 geometry match with primary scanout, closest to 60 Hz.
            for I in 1 .. Port_Of.Modes.Count loop
               declare
                  M     : CuBit.Monitor_EDID.Timing renames Port_Of.Modes.Items (I).Timing;
                  R_mHz : constant Unsigned_32 := Listed_Refresh (M);
                  Diff  : constant Unsigned_32 :=
                    (if R_mHz >= 60_000 then R_mHz - 60_000 else 60_000 - R_mHz);
               begin
                  if Port_Of.Verdicts (I) = MA.Admitted
                    and then M.Width = Flip.Width and then M.Height = Flip.Height
                    and then Diff < Best_Diff
                  then
                     Best_Diff := Diff;
                     Mode_Idx  := I;
                  end if;
               end;
            end loop;
            --  Pass 2: smallest admitted mode >= primary scanout (centered mirror).
            if Mode_Idx = 0 then
               for I in 1 .. Port_Of.Modes.Count loop
                  declare
                     M    : CuBit.Monitor_EDID.Timing renames Port_Of.Modes.Items (I).Timing;
                     Area : constant Unsigned_64 := Unsigned_64 (M.Width) * Unsigned_64 (M.Height);
                  begin
                     if Port_Of.Verdicts (I) = MA.Admitted
                       and then M.Width >= Flip.Width and then M.Height >= Flip.Height
                       and then Area < Best_Area
                     then
                        Best_Area := Area;
                        Mode_Idx  := I;
                     end if;
                  end;
               end loop;
            end if;
            --  Pass 3: best admitted mode overall.
            if Mode_Idx = 0 and then Port_Of.Advertised in 1 .. Port_Of.Modes.Count
              and then Port_Of.Verdicts (Port_Of.Advertised) = MA.Admitted
            then
               Mode_Idx := Port_Of.Advertised;
            end if;
         end if;
      end;

      if Mode_Idx = 0 then
         Log ("intel-gpu: external HDMI light-up refused on " & PD.Port_Name (Item) &
              ": no admitted mode");
         return;
      end if;

      if Ext.Active then
         Tear_Down_External_HDMI;
      end if;

      declare
         M          : CuBit.Monitor_EDID.Timing renames Port_Of.Modes.Items (Mode_Idx).Timing;
         Clock_kHz  : constant Natural := MA.Pixel_kHz (M);
         Trans      : constant R.Transcoder := Transcoder_Of (Free_Pipe);
         Pipe_Idx   : constant PP.Page_Index := Topology.Pipe'Pos (Free_Pipe);
         T_Page     : constant MPages.Transcoder_Page := Modeset_Page_Of (Trans);
         D_Page     : constant MPages.Dekel_Page := Dekel_Page_Of (TC);
         Prim_Base  : constant Unsigned_32 :=
           16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Selection.Pipe);
         Ext_P_Base : constant Unsigned_32 :=
           16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Free_Pipe);
         DE_Pipe_IIR : constant Unsigned_32 :=
           16#4_4408# + 16#10# * R.Transcoder'Pos (Trans);
         FIFO_Underrun : constant Unsigned_32 := 16#8000_0000#;
         PLL_Calc   : DKL.Compute_Result;
         Prim_P_DDB : constant DDB.Range_Decoding := DDB.Decode (Read_MMIO (Prim_Base + MP.PLANE_BUF_CFG));
         Prim_C_DDB : constant DDB.Range_Decoding := DDB.Decode (Read_MMIO (Prim_Base + CS.Buffer_Config_Offset));
         Prim_Stop  : DDB.Block := 0;
         Plane_DDB_R : DDB.Entry_Range := (0, 0);
         Cur_DDB_R   : DDB.Entry_Range := (0, 0);
         Plane_W     : constant Positive := Positive'Min (Flip.Width, M.Width);
         Plane_H     : constant Positive := Positive'Min (Flip.Height, M.Height);
         Off_X       : constant Natural := (if M.Width > Plane_W then (M.Width - Plane_W) / 2 else 0);
         Off_Y       : constant Natural := (if M.Height > Plane_H then (M.Height - Plane_H) / 2 else 0);
         Timing_W    : constant TT.Words := TT.Encode (TT.From_EDID (M));
         Scrambled   : constant Boolean := Clock_kHz > MA.Scrambling_Threshold;
         Func_Rec    : DD.DDI_Function :=
           (Enabled        => True,
            Port           => (Selected => True, Port => DDI_Port),
            Mode           => (if Port_Of.Sink.HDMI then DD.HDMI else DD.DVI),
            Depth          => DD.BPC_8,
            Hsync_High     => M.Sync.Horizontal_Positive,
            Vsync_High     => M.Sync.Vertical_Positive,
            High_TMDS_Rate => Scrambled,
            Scrambling     => Scrambled,
            Lanes          => 1);
         Surf_GGTT   : constant Unsigned_32 :=
           (if Scanout_Bases (Current_Flip_Idx) /= 0
            then Scanout_Bases (Current_Flip_Idx)
            else Selection.Surface);
         Plane_Ctl_W : constant Unsigned_32 :=
           Read_MMIO (Prim_Base + MP.PLANE_CTL) or MP.Plane_Enable;
         OK          : Boolean := True;
         W_OK        : Boolean;
         Cur_Val     : Unsigned_32;
         S_Stat      : DDC.Status;
         Frm_Before  : Unsigned_32;
         DSL_Before  : Unsigned_32;
         DSL_After   : Unsigned_32;
         PLL_W       : DKL.PLL_Words;
      begin
         if Clock_kHz not in DKL.HDMI_Clock_kHz then
            Log ("intel-gpu: external HDMI light-up refused: clock out of range");
            return;
         end if;

         PLL_Calc := DKL.Compute_HDMI (Clock_kHz, Crystal);
         if not PLL_Calc.Found then
            Log ("intel-gpu: external HDMI light-up refused: no Dekel PLL dividers for " &
                 Image (Clock_kHz) & " kHz");
            return;
         end if;
         PLL_W := PLL_Calc.Value;

         --  Ensure Pipe B, Transcoder B, PLL_Configuration, HIP_Index, Dekel_TC, FIA, GMBUS are mapped.
         if not Intel_GPU_Pipe_Mapping.Ready (Pipe_Idx) then
            Log ("intel-gpu: pipe " & FO.Pipe_Name (Free_Pipe) & " register page " &
                 Intel_GPU_Pipe_Mapping.Prepare (Display_Owner, Scan_Register_Base, Pipe_Idx));
         end if;
         if not Intel_GPU_Modeset_Mapping.Ready (T_Page) then
            Log ("intel-gpu: transcoder " & R.Transcoder'Image (Trans) & " page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, T_Page));
         end if;
         if not Intel_GPU_Modeset_Mapping.Ready (MPages.PLL_Configuration) then
            Log ("intel-gpu: PLL_Configuration page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.PLL_Configuration));
         end if;
         if not Intel_GPU_Modeset_Mapping.Ready (MPages.HIP_Index) then
            Log ("intel-gpu: HIP_Index page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.HIP_Index));
         end if;
         if not Intel_GPU_Modeset_Mapping.Ready (D_Page) then
            Log ("intel-gpu: Dekel TC page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, D_Page));
         end if;
         if not Intel_GPU_Modeset_Mapping.Ready (MPages.FIA1) then
            Log ("intel-gpu: FIA1 page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.FIA1));
         end if;
         if TC >= 2 and then not Intel_GPU_Modeset_Mapping.Ready (MPages.FIA2) then
            Log ("intel-gpu: FIA2 page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.FIA2));
         end if;
         if not Intel_GPU_Modeset_Mapping.Ready (MPages.GMBUS) then
            Log ("intel-gpu: GMBUS page " &
                 Intel_GPU_Modeset_Mapping.Prepare (Display_Owner, Scan_Register_Base, MPages.GMBUS));
         end if;

         if not Intel_GPU_Pipe_Mapping.Ready (Pipe_Idx)
           or else not Intel_GPU_Modeset_Mapping.Ready (T_Page)
           or else not Intel_GPU_Modeset_Mapping.Ready (MPages.PLL_Configuration)
           or else not Intel_GPU_Modeset_Mapping.Ready (MPages.HIP_Index)
           or else not Intel_GPU_Modeset_Mapping.Ready (D_Page)
           or else not Intel_GPU_Modeset_Mapping.Ready (MPages.FIA1)
           or else (TC >= 2 and then not Intel_GPU_Modeset_Mapping.Ready (MPages.FIA2))
           or else not Intel_GPU_Display_Mapping.Ready
           or else not Intel_GPU_PHY_Mapping.Ready
         then
            Log ("intel-gpu: external HDMI light-up refused: required MMIO pages not mapped");
            return;
         end if;

         --  On ADL-P/N (Display v13, Linux v6.16 skl_watermark.c adlp_allowed_dbufs +
         --  mbus_ddb_offset), 2 active pipes split into two independent MBUS banks:
         --    Pipe A -> MBUS1 (DBUF S0+S1, hardware PLANE_BUF_CFG 0..2047)
         --    Pipe B/C -> MBUS2 (DBUF S2+S3, hardware PLANE_BUF_CFG ALSO 0..2047,
         --                       MBUS-relative to S2!).
         --  Verify Pipe A stays inside MBUS1 (<= 2048 blocks) and S2 is powered.
         if Prim_P_DDB.Valid and then Prim_P_DDB.Value.Stop > Prim_Stop then
            Prim_Stop := Prim_P_DDB.Value.Stop;
         end if;
         if Prim_C_DDB.Valid and then Prim_C_DDB.Value.Stop > Prim_Stop then
            Prim_Stop := Prim_C_DDB.Value.Stop;
         end if;
         if Prim_Stop <= 2_048
           and then (Read_MMIO (R.DBUF_CTL_S2) and R.DBUF_Power_State) /= 0
         then
            if (Read_MMIO (R.DBUF_CTL_S3) and R.DBUF_Power_State) /= 0 then
               Plane_DDB_R := (0, 1_984);
               Cur_DDB_R   := (1_984, 2_048);
            else
               Plane_DDB_R := (0, 960);
               Cur_DDB_R   := (960, 1_024);
            end if;
         else
            Log ("intel-gpu: external HDMI light-up refused: MBUS2 DBUF unavailable" &
                 " (primary stop=" & Image (Prim_Stop) &
                 " s2=" & Readout.Hex (Read_MMIO (R.DBUF_CTL_S2)) & ")");
            return;
         end if;

         Log ("intel-gpu: lighting up external HDMI " & PD.Port_Name (Item) &
              " on pipe " & FO.Pipe_Name (Free_Pipe) & " " & Mode_Text (M) &
              " dco=" & Unsigned_32'Image (PLL_W.DCO_kHz) &
              "kHz div=" & Image (PLL_W.Div1) & "x" & Image (PLL_W.Div2) &
              " ddb=" & Image (Plane_DDB_R.First) & ".." & Image (Plane_DDB_R.Stop - 1));

         --  Mark Ext active early with chosen Pipe/Port so Tear_Down cleans up on any error.
         --  If display.svc already claimed Output 1 (extended desktop), keep
         --  Mirrors_Primary = False so unplug/replug or KVM switch restores the
         --  extended desktop directly instead of reverting to mirror mode.
         declare
            Ext_Pitch_M  : constant Positive := Pitch_For (M.Width);
            Use_Ext_Buf  : constant Boolean :=
              (not Ext_Mirror_Mode) and then Ext_Claimed and then Ext_Scanout_Ready
              and then Unsigned_64 (Ext_Pitch_M) * Unsigned_64 (M.Height) + Guard_Bytes <= Ext_Scanout_Bytes;
         begin
         Ext :=
           (Active          => True,
            Port            => Item,
            Pipe            => Free_Pipe,
            Transcoder      => Trans,
            Width           => M.Width,
            Height          => M.Height,
            Refresh_mHz     => Listed_Refresh (M),
            Write_SCDC      => Port_Of.Sink.SCDC,
            TMDS_Config     => (if Scrambled then MP.TMDS_Ratio_1_40 or MP.TMDS_Scrambling else 0),
            Mirrors_Primary => not Use_Ext_Buf,
            Cursor_Mirrored => (not Use_Ext_Buf) and then
                               (Off_X = 0 and then Off_Y = 0 and then Plane_W = Flip.Width and then Plane_H = Flip.Height),
            Plane_DDB       => DDB.Encode (Plane_DDB_R),
            Cursor_DDB      => DDB.Encode (Cur_DDB_R));

         --  Step 1 (adlp_tc_phy_connect): Take TC PHY ownership via DDI_BUF_CTL bit 6,
         --          verify TCSS_DDI_STATUS ready, enable AUX_USBC (blocks TC-Cold, WA_14017248603),
         --          wait for Dekel PHY uC health (DKL_CMN_UC_DW_27), and enable 4 FIA TX lanes
         --          in PORT_TX_DFLEXDPMLE1 (intel_tc_port_set_fia_lane_count).
         Cur_Val := Read_MMIO (R.DDI_Buffer_Control (DDI_Port));
         Ext_Write_DDI_Buf (DDI_Port, Cur_Val or R.DDI_Buffer_TC_PHY_Ownership, W_OK);
         Cur_Val := Read_MMIO (R.TCSS_DDI_Status (TC));
         Log ("intel-gpu: external HDMI TCSS_DDI_STATUS=" & Readout.Hex (Cur_Val) &
              " ready=" & Boolean'Image ((Cur_Val and R.TCSS_DDI_Status_Ready) /= 0));

         Cur_Val := Read_MMIO (R.ICL_PWR_WELL_CTL_AUX2);
         Ext_Write_Display (R.ICL_PWR_WELL_CTL_AUX2, Cur_Val or R.TC_Power_Well_Request (TC), W_OK);
         OK := W_OK and then Wait_MMIO_Mask (R.ICL_PWR_WELL_CTL_AUX2, R.TC_Power_Well_State (TC), True, 500);
         if not OK then
            Log ("intel-gpu: external HDMI failed: AUX_USBC power well timeout ctl=" &
                 Readout.Hex (Read_MMIO (R.ICL_PWR_WELL_CTL_AUX2)));
            Tear_Down_External_HDMI;
            return;
         end if;

         --  Wait for Dekel PHY microcontroller health (icl_tc_phy_aux_power_well_enable).
         declare
            UC_Val : Unsigned_32 := 0;
         begin
            for Wait_I in 1 .. 10 loop
               DKL_Read_Reg (TC, DKL.DKL_CMN_UC_DW_27, UC_Val, W_OK);
               exit when W_OK and then (UC_Val and DKL.UC_Health_Bit) /= 0;
               Pause_One_Ms;
            end loop;
            Log ("intel-gpu: external HDMI DKL_CMN_UC_DW_27=" & Readout.Hex (UC_Val) &
                 " healthy=" & Boolean'Image ((UC_Val and DKL.UC_Health_Bit) /= 0));
         end;

         --  Step 2 (intel_ddi_pre_pll_enable -> intel_tc_port_set_fia_lane_count):
         --          Enable all 4 TX data lanes (ML3..0) in Modular FIA PORT_TX_DFLEXDPMLE1.
         declare
            DPSP     : constant Unsigned_32 := Read_MMIO (R.FIA1_Base + R.FIA_DFLEXDPSP_Offset);
            Modular  : constant Boolean := (DPSP and R.MODULAR_FIA_Mask) /= 0;
            FIA_Page : constant MPages.Page :=
              (if Modular and then TC >= 2 then MPages.FIA2 else MPages.FIA1);
            FIA_Base : constant Unsigned_32 :=
              (if Modular and then TC >= 2 then R.FIA2_Base else R.FIA1_Base);
            FIA_Idx  : constant R.TC_Index := (if Modular then TC mod 2 else TC);
            DPMLE1   : constant Unsigned_32 := FIA_Base + R.FIA_DFLEXDPMLE1_Offset;
            Before   : constant Unsigned_32 := Read_MMIO (DPMLE1);
         begin
            Store (Modeset_Address (FIA_Page, DPMLE1),
                   Before or R.DFLEXDPMLE1_Mask (FIA_Idx), W_OK);
            Log ("intel-gpu: external HDMI FIA dpsp=" & Readout.Hex (DPSP) &
                 " modular=" & Boolean'Image (Modular) &
                 " dpmle1=" & Readout.Hex (Before) & "->" & Readout.Hex (Read_MMIO (DPMLE1)));
            if not W_OK then
               Log ("intel-gpu: external HDMI failed: FIA DFLEXDPMLE1 write refused");
               Tear_Down_External_HDMI;
               return;
            end if;
         end;

         --  Step 3: Power on Dekel PLL, write all 8 Dekel PLL registers, enable and wait lock.
         Cur_Val := Read_MMIO (R.ADLP_TC_PLL_Enable (TC));
         Ext_Write_Display (R.ADLP_TC_PLL_Enable (TC), Cur_Val or R.PLL_Power_Enable, W_OK);
         OK := W_OK and then Wait_MMIO_Mask (R.ADLP_TC_PLL_Enable (TC), R.PLL_Power_State, True, 20);
         if OK then
            DKL_RMW_Reg (TC, DKL.DKL_REFCLKIN_CTL, DKL.REFCLKIN_CTL_Mask, PLL_W.Refclkin_Ctl, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_CLKTOP2_CORECLKCTL1, DKL.CORECLKCTL1_Mask, PLL_W.Coreclkctl1, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_CLKTOP2_HSCLKCTL, DKL.HSCLKCTL_Mask, PLL_W.Hsclkctl, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_PLL_DIV0, DKL.PLL_DIV0_Mask, PLL_W.PLL_Div0, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_PLL_DIV1, DKL.PLL_DIV1_Mask, PLL_W.PLL_Div1, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_PLL_SSC, DKL.PLL_SSC_Mask, PLL_W.PLL_SSC, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_PLL_BIAS, DKL.PLL_BIAS_Mask, PLL_W.PLL_Bias, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_PLL_TDC_COLDST_BIAS, DKL.PLL_TDC_COLDST_Mask, PLL_W.PLL_TDC_Coldst, W_OK);
            OK := OK and then W_OK;
            --  Posting read before enabling PLL.
            DKL_Read_Reg (TC, DKL.DKL_PLL_TDC_COLDST_BIAS, Cur_Val, W_OK);
            Cur_Val := Read_MMIO (R.ADLP_TC_PLL_Enable (TC));
            Ext_Write_Display (R.ADLP_TC_PLL_Enable (TC), Cur_Val or R.PLL_Enable, W_OK);
            OK := OK and then W_OK and then Wait_MMIO_Mask (R.ADLP_TC_PLL_Enable (TC), R.PLL_Lock, True, 20);
         end if;
         if not OK then
            Log ("intel-gpu: external HDMI failed: Dekel PLL did not lock en=" &
                 Readout.Hex (Read_MMIO (R.ADLP_TC_PLL_Enable (TC))));
            Tear_Down_External_HDMI;
            return;
         end if;
         Log ("intel-gpu: external HDMI Dekel PLL locked en=" &
              Readout.Hex (Read_MMIO (R.ADLP_TC_PLL_Enable (TC))));

         --  Step 4: Route MG/Dekel clock to DDI, ungate DPCLKA TC clock, power DDI_IO,
         --          clear PCS softreset WA, configure Dekel DP_MODE (4-lane legacy X2),
         --          and route transcoder clock.
         Ext_Write_Display (R.DDI_Clock_Select (DDI_Port), R.DDI_CLK_SEL_MG, W_OK);
         OK := OK and then W_OK;
         Store (Modeset_Address (MPages.PLL_Configuration, R.ICL_DPCLKA_CFGCR0),
                Read_MMIO (R.ICL_DPCLKA_CFGCR0) and not R.DPCLKA_TC_Clock_Off (TC), W_OK);
         OK := OK and then W_OK;
         Cur_Val := Read_MMIO (R.ICL_PWR_WELL_CTL_DDI2);
         Ext_Write_Display (R.ICL_PWR_WELL_CTL_DDI2, Cur_Val or R.TC_Power_Well_Request (TC), W_OK);
         OK := OK and then W_OK;
         if not Wait_MMIO_Mask (R.ICL_PWR_WELL_CTL_DDI2, R.TC_Power_Well_State (TC), True, 50) then
            --  Match Linux v6.16 hsw_wait_for_power_well_enable: log full diagnostics and
            --  continue; Steps 6-8 still validate TRANSCONF, DDI_BUF_CTL, and scanlines.
            Log ("intel-gpu: external HDMI warning: DDI_IO state timeout ddi2=" &
                 Readout.Hex (Read_MMIO (R.ICL_PWR_WELL_CTL_DDI2)) &
                 " aux2=" & Readout.Hex (Read_MMIO (R.ICL_PWR_WELL_CTL_AUX2)) &
                 " dpclka=" & Readout.Hex (Read_MMIO (R.ICL_DPCLKA_CFGCR0)) &
                 " ddi_clk=" & Readout.Hex (Read_MMIO (R.DDI_Clock_Select (DDI_Port))));
         else
            Log ("intel-gpu: external HDMI DDI_IO enabled ddi2=" &
                 Readout.Hex (Read_MMIO (R.ICL_PWR_WELL_CTL_DDI2)) &
                 " dpclka=" & Readout.Hex (Read_MMIO (R.ICL_DPCLKA_CFGCR0)));
         end if;
         for Ln in DKL.Lane_Index loop
            DKL_RMW_Reg (TC, DKL.DKL_PCS_DW5 (Ln), DKL.PCS_DW5_Core_Softreset, 0, W_OK);
            OK := OK and then W_OK;
            DKL_RMW_Reg (TC, DKL.DKL_DP_MODE (Ln), DKL.DP_MODE_Mask, DKL.DP_MODE_X2_Bit, W_OK);
            OK := OK and then W_OK;
         end loop;
         Ext_Write_Display
           (R.TRANS_CLK_SEL_A + R.Clock_Select_Stride * R.Transcoder'Pos (Trans),
            Shift_Left (R.ADLP_Transcoder_Clock_Code (DDI_Port), R.Transcoder_Clock_Shift), W_OK);
         OK := OK and then W_OK;
         if not OK then
            Log ("intel-gpu: external HDMI failed: port/DDI_IO clock setup");
            Tear_Down_External_HDMI;
            return;
         end if;

         --  Step 5: Unjoin MBUS if BIOS left MBUS_JOIN=1 for single-pipe Pipe A,
         --          update PIPE_MBUS_DBOX_CTL on both pipes to ADL-P unjoined credits,
         --          and program transcoder timings, PIPE_MISC, plane 1, cursor.
         Cur_Val := Read_MMIO (R.MBUS_CTL);
         if (Cur_Val and R.MBUS_Join) /= 0 then
            declare
               Unjoined : constant Unsigned_32 :=
                 (Cur_Val and not (R.MBUS_Join or R.MBUS_Hashing_1x4 or R.MBUS_Join_Pipe_Mask))
                 or R.MBUS_Join_Pipe_None;
            begin
               Ext_Write_Display (R.MBUS_CTL, Unjoined, W_OK);
               Ext_Write_Pipe (Selection.Pipe, R.PIPE_MBUS_DBOX_CTL - 16#7_0000#,
                               R.ADLP_MBUS_DBOX_Unjoined, W_OK);
               Log ("intel-gpu: unjoined MBUS_CTL " & Readout.Hex (Cur_Val) &
                    " -> " & Readout.Hex (Read_MMIO (R.MBUS_CTL)));
            end;
         end if;
         Ext_Write_Pipe (Free_Pipe, R.PIPE_MBUS_DBOX_CTL - 16#7_0000#,
                         R.ADLP_MBUS_DBOX_Unjoined, W_OK);
         Ext_Write_Trans (Trans, MP.VIDEO_DIP_CTL, 0, W_OK);
         Ext_Write_Trans (Trans, R.PIPESRC, Timing_W.Source, W_OK);
         Ext_Write_Trans (Trans, R.TRANS_HTOTAL, Timing_W.H_Total, W_OK);
         Ext_Write_Trans (Trans, R.TRANS_HBLANK, Timing_W.H_Blank, W_OK);
         Ext_Write_Trans (Trans, R.TRANS_HSYNC, Timing_W.H_Sync, W_OK);
         Ext_Write_Trans (Trans, R.TRANS_VTOTAL, Timing_W.V_Total, W_OK);
         Ext_Write_Trans (Trans, R.TRANS_VBLANK, Timing_W.V_Blank, W_OK);
         Ext_Write_Trans (Trans, R.TRANS_VSYNC, Timing_W.V_Sync, W_OK);
         Ext_Write_Pipe (Free_Pipe, R.PIPE_MISC - 16#7_0000#, 0, W_OK);

         --  Plane 1 DDB, conservative watermarks, stride/pos/size/ctl/surface.
         Ext_Write_Pipe (Free_Pipe, MP.PLANE_BUF_CFG, Ext.Plane_DDB, W_OK);
         declare
            Pitch_Use : constant Positive := (if Use_Ext_Buf then Ext_Pitch_M else Flip.Pitch);
            WMs : constant MP.Watermarks :=
              MP.Conservative_Watermarks (Ext.Plane_DDB, Pitch_Use);
         begin
            for Slot in MP.Watermark_Slot loop
               Ext_Write_Pipe (Free_Pipe, MP.Watermark_Offset (Slot), WMs (Slot), W_OK);
            end loop;
            Ext_Write_Pipe (Free_Pipe, MP.PLANE_STRIDE, Unsigned_32 (Pitch_Use / MP.Stride_Unit), W_OK);
         end;
         if Use_Ext_Buf then
            Ext_Write_Pipe (Free_Pipe, MP.PLANE_POS, 0, W_OK);
            Ext_Write_Pipe (Free_Pipe, MP.PLANE_SIZE,
                            Shift_Left (Unsigned_32 (M.Height - 1), 16) or Unsigned_32 (M.Width - 1), W_OK);
         else
            Ext_Write_Pipe (Free_Pipe, MP.PLANE_POS,
                            Shift_Left (Unsigned_32 (Off_Y), 16) or Unsigned_32 (Off_X), W_OK);
            Ext_Write_Pipe (Free_Pipe, MP.PLANE_SIZE,
                            Shift_Left (Unsigned_32 (Plane_H - 1), 16) or Unsigned_32 (Plane_W - 1), W_OK);
         end if;
         Ext_Write_Pipe (Free_Pipe, MP.PLANE_OFFSET, 0, W_OK);
         --  Disable Pipe B per-plane gamma & CSC (skl_universal_plane_regs.h:
         --  PLANE_COLOR_CTL at +0x1CC resets to 0 = per-plane gamma ENABLED on
         --  uninitialized LUT SRAM; bit 13 = PLANE_COLOR_PLANE_GAMMA_DISABLE).
         Ext_Write_Pipe (Free_Pipe, 16#1C0#, 0, W_OK);
         Ext_Write_Pipe (Free_Pipe, 16#1CC#, 16#0000_2000#, W_OK);
         Ext_Write_Pipe (Free_Pipe, MP.PLANE_CTL, Plane_Ctl_W, W_OK);
         Ext_Write_Pipe (Free_Pipe, MP.PLANE_SURF,
                         (if Use_Ext_Buf then Ext_Scanout_Bases (Ext_Last_Buf) else Surf_GGTT), W_OK);

         --  Cursor DDB and watermarks on Pipe B (mirroring Pipe A cursor if 1:1,
         --  or restoring Output 1's independent hardware cursor on reconnect).
         Ext_Write_Pipe (Free_Pipe, CS.Buffer_Config_Offset, Ext.Cursor_DDB, W_OK);
         for Lvl in 0 .. 5 loop
            Ext_Write_Pipe
              (Free_Pipe, CS.Watermark_Offset + 4 * Unsigned_32 (Lvl),
               Read_MMIO (Prim_Base + CS.Watermark_Offset + 4 * Unsigned_32 (Lvl)), W_OK);
         end loop;
         Ext_Write_Pipe (Free_Pipe, 16#158#, Read_MMIO (Prim_Base + 16#158#), W_OK);
         Ext_Write_Pipe (Free_Pipe, 16#15C#, Read_MMIO (Prim_Base + 16#15C#), W_OK);
         Ext_Write_Pipe (Free_Pipe, 16#168#, Read_MMIO (Prim_Base + 16#168#), W_OK);
         if Ext.Cursor_Mirrored then
            Sync_External_Cursor;
         elsif Use_Ext_Buf and then Ext_Cursor_Enabled and then Ext_Cursor_Defined
           and then not Ext_Cursor_Empty
           and then Ext_Cursor_X in Integer (CP.Position'First) .. Integer (CP.Position'Last)
           and then Ext_Cursor_Y in Integer (CP.Position'First) .. Integer (CP.Position'Last)
           and then CP.Valid_Position (Ext_Cursor_Img, CP.Position (Ext_Cursor_X),
                                       CP.Position (Ext_Cursor_Y), M.Width, M.Height)
         then
            declare
               V : constant CP.Register_Values :=
                 CP.Encode (Ext_Cursor_Img, CP.Position (Ext_Cursor_X),
                            CP.Position (Ext_Cursor_Y), 13, True);
            begin
               Ext_Write_Pipe (Free_Pipe, CP.Page_Offset (CP.FBC_Control), V.FBC_Control, W_OK);
               Ext_Write_Pipe (Free_Pipe, CP.Page_Offset (CP.Control), V.Control, W_OK);
               Ext_Write_Pipe (Free_Pipe, CP.Page_Offset (CP.Position_Field), V.Position_Word, W_OK);
               Ext_Write_Pipe (Free_Pipe, CP.Page_Offset (CP.Base), V.Base, W_OK);
            end;
         else
            Ext_Write_Pipe (Free_Pipe, CP.Page_Offset (CP.Control), 0, W_OK);
            Ext_Write_Pipe (Free_Pipe, CP.Page_Offset (CP.Base), 0, W_OK);
         end if;

         --  Step 6: Enable TRANS_DDI_FUNC_CTL and TRANSCONF (clearing stale underrun first).
         Ext_Write_Trans (Trans, R.TRANS_DDI_FUNC_CTL2, 0, W_OK);
         Ext_Write_Trans (Trans, R.TRANS_DDI_FUNC_CTL, DD.Encode_Function (Func_Rec), W_OK);
         Ext_Write_Display (DE_Pipe_IIR, FIFO_Underrun, W_OK);
         Ext_Write_Pipe (Free_Pipe, R.TRANSCONF - 16#7_0000#, R.Transcoder_Enable, W_OK);
         OK := W_OK and then Wait_MMIO_Mask (Ext_P_Base + (R.TRANSCONF - 16#7_0000#), R.Transcoder_State, True, 100);
         if not OK then
            Log ("intel-gpu: external HDMI failed: TRANSCONF did not start val=" &
                 Readout.Hex (Read_MMIO (Ext_P_Base + (R.TRANSCONF - 16#7_0000#))));
            Tear_Down_External_HDMI;
            return;
         end if;

         --  Step 7: Write sink SCDC TMDS_Config, program Dekel TX signal levels (ADL-P HDMI),
         --          and enable DDI_BUF_CTL with TC_PHY_OWNERSHIP preserved.
         if Ext.Write_SCDC then
            DDC.Write_Bytes
              (Pin_Of (DDI_Port), DDC.SCDC,
               [Unsigned_8 (MP.SCDC_TMDS_Config), Ext.TMDS_Config], S_Stat);
            Log ("intel-gpu: external HDMI SCDC tmds_config=" & Unsigned_8'Image (Ext.TMDS_Config) &
                 " status=" & DDC.Name (S_Stat));
            Pause_One_Ms;
            Pause_One_Ms;
         end if;

         for Ln in DKL.Lane_Index loop
            DKL_Write_Reg (TC, DKL.DKL_TX_PMD_LANE_SUS (Ln), 0, W_OK);
            DKL_RMW_Reg (TC, DKL.DKL_TX_DPCNTL0 (Ln), DKL.TX_DPCNTL01_Mask, DKL.TX_DPCNTL01_HDMI_Default, W_OK);
            DKL_RMW_Reg (TC, DKL.DKL_TX_DPCNTL1 (Ln), DKL.TX_DPCNTL01_Mask, DKL.TX_DPCNTL01_HDMI_Default, W_OK);
            DKL_RMW_Reg
              (TC, DKL.DKL_TX_DPCNTL2 (Ln),
               DKL.TX_DPCNTL2_DP20_Bit or DKL.TX_DPCNTL2_Loadgen_Mask,
               DKL.TX_DPCNTL2_HDMI_ADLP (Ln), W_OK);
         end loop;

         Ext_Write_DDI_Buf (DDI_Port, R.DDI_Buffer_Enable or R.DDI_Buffer_TC_PHY_Ownership, W_OK);
         OK := W_OK and then Wait_MMIO_Mask (R.DDI_Buffer_Control (DDI_Port), R.DDI_Buffer_Idle, False, 20);
         if not OK then
            Log ("intel-gpu: external HDMI failed: DDI_BUF_CTL stayed idle val=" &
                 Readout.Hex (Read_MMIO (R.DDI_Buffer_Control (DDI_Port))));
            Tear_Down_External_HDMI;
            return;
         end if;

         --  Step 8: Verify frame counter and scanline advance cleanly.
         Frm_Before := Read_MMIO (Ext_P_Base + MP.PIPE_FRMCOUNT);
         for Wait_I in 1 .. 80 loop
            exit when Read_MMIO (Ext_P_Base + MP.PIPE_FRMCOUNT) - Frm_Before >= 2;
            Pause_One_Ms;
         end loop;
         DSL_Before := Read_MMIO (Ext_P_Base + MP.PIPEDSL);
         Pause_One_Ms;
         DSL_After := Read_MMIO (Ext_P_Base + MP.PIPEDSL);
         if Read_MMIO (Ext_P_Base + MP.PIPE_FRMCOUNT) - Frm_Before < 1 or else DSL_Before = DSL_After then
            Log ("intel-gpu: external HDMI failed: pipe not scanning frm=" &
                 Readout.Hex (Read_MMIO (Ext_P_Base + MP.PIPE_FRMCOUNT)) &
                 " dsl=" & Readout.Hex (DSL_Before) & "->" & Readout.Hex (DSL_After));
            Tear_Down_External_HDMI;
            return;
         end if;

         Log ("intel-gpu: external HDMI LIVE on " & PD.Port_Name (Item) &
              " pipe " & FO.Pipe_Name (Free_Pipe) & " " & Mode_Text (M) &
              " mirror=" & Boolean'Image (Ext.Mirrors_Primary) &
              " cursor=" & Boolean'Image (Ext.Cursor_Mirrored) &
              " surf=" & Readout.Hex (Read_MMIO (Ext_P_Base + MP.PLANE_SURFLIVE)) &
              " dsl=" & Readout.Hex (DSL_Before) & "->" & Readout.Hex (DSL_After) &
              " underrun=" & Boolean'Image ((Read_MMIO (DE_Pipe_IIR) and FIFO_Underrun) /= 0));
         Success := True;
         end;
      end;
   end Light_Up_External_HDMI;

   procedure Maybe_Auto_Light_Up_External is
      Lit_OK : Boolean;
      Dummy  : constant OM.Mode_Request := (Rate => OM.Best_Rate, Size => (1, 1));
   begin
      if Ext.Active and then Ports (Ext.Port).State = PD.Disconnected then
         Tear_Down_External_HDMI;
      end if;
      if Ext.Active or else Ext_User_Off or else not Flip.Ready then
         return;
      end if;
      for P in PD.Type_C_Port loop
         if Ports (P).State = PD.Connected_Not_Lit
           and then Ports (P).Outcome = PD.Read_Valid
           and then Ports (P).Sense.Live = PD.Sink
           and then Ports (P).Sense.Path = PD.Legacy
         then
            Light_Up_External_HDMI (P, With_Mode => False, Target => Dummy, Success => Lit_OK);
            exit when Lit_OK;
         end if;
      end loop;
   end Maybe_Auto_Light_Up_External;

   --  DISP-009/010: an attached monitor no pipe drives answers Identify,
   --  List_Mode, and Set_Power (lighting up Legacy Type-C HDMI via Dekel PHY).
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
                               OM.Kilohertz (Unsigned_32 (M.Clock) * 10),
                               To_Admission (Port_Of.Verdicts (Natural (Wanted.Value))),
                               Port_Of.Modes.Items (Natural (Wanted.Value)).Preferred,
                               Ext.Active and then Ext.Port = Item
                               and then M.Width = Ext.Width and then M.Height = Ext.Height
                               and then Listed_Refresh (M) = Ext.Refresh_mHz)));
               end;
            else
               Result := (Label => Label, Length => 1,
                          Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0], others => <>);
            end if;
         end;
      elsif Label = OP_Set_Mode then
         Log ("intel-gpu: mode change on port " & PD.Port_Name (Item) &
              ": use Set_Power with target mode");
      elsif Label = OP_Set_Power then
         declare
            use type OM.Power_Action;
            Wanted : constant OM.Power_Request_Decoding := OM.Decode_Set_Power (OD.GPU_Backend, Wire);
            Best   : constant OM.Mode :=
              (if Ext.Active and then Ext.Port = Item
               then (OD.Extent (Ext.Width), OD.Extent (Ext.Height))
               elsif Port_Of.Modes /= null and then Port_Of.Advertised in 1 .. Port_Of.Modes.Count
               then (OD.Extent (Port_Of.Modes.Items (Port_Of.Advertised).Timing.Width),
                     OD.Extent (Port_Of.Modes.Items (Port_Of.Advertised).Timing.Height))
               else (1, 1));
            Res    : OM.Power_Result :=
              (Status     => DP.Invalid_Request,
               Connection => (if Ext.Active and then Ext.Port = Item then OD.Lit else OD.Connected_Not_Lit),
               Current    => Best);
            Lit_OK : Boolean := False;
            Dummy  : constant OM.Mode_Request := (Rate => OM.Best_Rate, Size => (1, 1));
         begin
            if Wanted.Valid then
               declare
                  Bump : Boolean := False;
                  W_OK : Boolean := False;
               begin
                  case Wanted.Value.Action is
                     when OM.Power_Off =>
                        Ext_User_Off := True;
                        if Ext.Active and then Ext.Port = Item then
                           Blank_External_HDMI_DPMS;
                        end if;
                        Res.Status     := DP.Success;
                        Res.Connection := OD.Connected_Not_Lit;
                     when OM.Power_On =>
                        Ext_User_Off := False;
                        if Ext.Active and then Ext.Port = Item and then Ext_DPMS_Off
                          and then not Wanted.Value.With_Mode
                        then
                           Unblank_External_HDMI_DPMS (Lit_OK);
                           if not Lit_OK then
                              --  Fast wake failed (e.g. KVM link drop): full retrain fallback.
                              Tear_Down_External_HDMI;
                              Light_Up_External_HDMI
                                (Item, With_Mode => False, Target => Dummy, Success => Lit_OK);
                              Bump := True;
                           end if;
                           Res.Status     := (if Lit_OK then DP.Success else DP.Bad_State);
                           Res.Connection := (if Lit_OK then OD.Lit else OD.Connected_Not_Lit);
                        elsif Ext.Active and then Ext.Port = Item and then not Wanted.Value.With_Mode then
                           Res.Status     := DP.Success;
                           Res.Connection := OD.Lit;
                        else
                           Light_Up_External_HDMI
                             (Item,
                              With_Mode => Wanted.Value.With_Mode,
                              Target    => (if Wanted.Value.With_Mode then Wanted.Value.Target else Dummy),
                              Success   => Lit_OK);
                           Res.Status     := (if Lit_OK then DP.Success else DP.Bad_State);
                           Res.Connection := (if Lit_OK then OD.Lit else OD.Connected_Not_Lit);
                           Bump := Lit_OK;
                        end if;
                     when OM.Power_Retrain =>
                        Ext_User_Off := False;
                        if Ext.Active and then Ext.Port = Item then
                           Tear_Down_External_HDMI;
                        end if;
                        Light_Up_External_HDMI
                          (Item,
                           With_Mode => Wanted.Value.With_Mode,
                           Target    => (if Wanted.Value.With_Mode then Wanted.Value.Target else Dummy),
                           Success   => Lit_OK);
                        Res.Status     := (if Lit_OK then DP.Success else DP.Bad_State);
                        Res.Connection := (if Lit_OK then OD.Lit else OD.Connected_Not_Lit);
                        Bump := True;
                     when OM.Power_Mirror =>
                        Ext_User_Off := False;
                        if not Ext_Mirror_Mode then
                           Bump := True;
                        end if;
                        Ext_Mirror_Mode := True;
                        if Ext.Active and then Ext.Port = Item then
                           declare
                              Plane_W : constant Positive := Positive'Min (Flip.Width, Ext.Width);
                              Plane_H : constant Positive := Positive'Min (Flip.Height, Ext.Height);
                              Off_X   : constant Natural := (Ext.Width - Plane_W) / 2;
                              Off_Y   : constant Natural := (Ext.Height - Plane_H) / 2;
                              Surf    : constant Unsigned_32 :=
                                (if Scanout_Bases (Current_Flip_Idx) /= 0
                                 then Scanout_Bases (Current_Flip_Idx) else Selection.Surface);
                           begin
                              if Ext_Present_Owed then
                                 Answer_Ext_Present (GPU_Status_OK);
                              end if;
                              Ext.Mirrors_Primary := True;
                              Ext.Cursor_Mirrored :=
                                (Off_X = 0 and then Off_Y = 0
                                 and then Plane_W = Flip.Width and then Plane_H = Flip.Height);
                              Ext_Write_Pipe (Ext.Pipe, MP.PLANE_STRIDE,
                                              Unsigned_32 (Flip.Pitch / MP.Stride_Unit), W_OK);
                              Ext_Write_Pipe (Ext.Pipe, MP.PLANE_POS,
                                              Shift_Left (Unsigned_32 (Off_Y), 16) or Unsigned_32 (Off_X), W_OK);
                              Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SIZE,
                                              Shift_Left (Unsigned_32 (Plane_H - 1), 16) or Unsigned_32 (Plane_W - 1), W_OK);
                              Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Surf, W_OK);
                              if Ext.Cursor_Mirrored then
                                 Sync_External_Cursor;
                              else
                                 Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Control), 0, W_OK);
                                 Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Base), 0, W_OK);
                              end if;
                           end;
                           Log ("intel-gpu: output 1 pipe B switched to hardware mirror mode");
                           Res.Status     := DP.Success;
                           Res.Connection := OD.Lit;
                        else
                           Light_Up_External_HDMI
                             (Item,
                              With_Mode => Wanted.Value.With_Mode,
                              Target    => (if Wanted.Value.With_Mode then Wanted.Value.Target else Dummy),
                              Success   => Lit_OK);
                           Res.Status     := (if Lit_OK then DP.Success else DP.Bad_State);
                           Res.Connection := (if Lit_OK then OD.Lit else OD.Connected_Not_Lit);
                           Bump := Bump or else Lit_OK;
                        end if;
                     when OM.Power_Extend =>
                        Ext_User_Off := False;
                        if not Ext_Scanout_Ready then
                           Res.Status := DP.Unsupported;
                        else
                           if Ext_Mirror_Mode then
                              Bump := True;
                           end if;
                           Ext_Mirror_Mode := False;
                           if Ext.Active and then Ext.Port = Item then
                              if Ext_Claimed then
                                 declare
                                    Ext_Pitch_M : constant Positive := Pitch_For (Ext.Width);
                                 begin
                                    Ext.Mirrors_Primary := False;
                                    Ext.Cursor_Mirrored := False;
                                    Ext_Write_Pipe (Ext.Pipe, MP.PLANE_POS, 0, W_OK);
                                    Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SIZE,
                                                    Unsigned_32 (Ext.Width - 1) or Shift_Left (Unsigned_32 (Ext.Height - 1), 16), W_OK);
                                    Ext_Write_Pipe (Ext.Pipe, MP.PLANE_STRIDE, Unsigned_32 (Ext_Pitch_M / MP.Stride_Unit), W_OK);
                                    Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Ext_Scanout_Bases (Ext_Last_Buf), W_OK);
                                 end;
                              end if;
                              Log ("intel-gpu: output 1 pipe B switched to extended desktop mode");
                              Res.Status     := DP.Success;
                              Res.Connection := OD.Lit;
                           else
                              Light_Up_External_HDMI
                                (Item,
                                 With_Mode => Wanted.Value.With_Mode,
                                 Target    => (if Wanted.Value.With_Mode then Wanted.Value.Target else Dummy),
                                 Success   => Lit_OK);
                              Res.Status     := (if Lit_OK then DP.Success else DP.Bad_State);
                              Res.Connection := (if Lit_OK then OD.Lit else OD.Connected_Not_Lit);
                              Bump := Bump or else Lit_OK;
                           end if;
                        end if;
                  end case;
                  if Bump then
                     if Output_Revision < OD.Catalog_Revision'Last then
                        Output_Revision := Output_Revision + 1;
                     end if;
                     Answer_Watch;
                  end if;
                  if Ext.Active and then Ext.Port = Item then
                     Res.Current := (OD.Extent (Ext.Width), OD.Extent (Ext.Height));
                  end if;
               end;
            end if;
            Result := OM.Encode_Power_Result (OD.GPU_Backend, Res);
         end;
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
      Maybe_Auto_Light_Up_External;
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
      if Unlit.Found and then Request.tag.label in OP_Identify | OP_List_Mode | OP_Set_Mode | OP_Set_Power then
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
                               OM.Kilohertz (Unsigned_32 (M.Clock) * 10),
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
      elsif Request.tag.label = OP_Set_Power then
         declare
            use type OM.Power_Action, CuBit.Display_Protocol.Output_Number;
            Wanted : constant OM.Power_Request_Decoding :=
              OM.Decode_Set_Power (OD.GPU_Backend, CuBit.Display_Protocol.Without_Output (Routed_Wire));
            Cur    : constant OM.Mode :=
              (if Flip.Width in OD.Extent and then Flip.Height in OD.Extent
               then (OD.Extent (Flip.Width), OD.Extent (Flip.Height))
               else (1, 1));
            Status : DP.Status_Code := DP.Invalid_Request;
            Conn   : OD.Connection_State :=
              (if not Flip.Ready then OD.Disconnected
               elsif Primary_DPMS_Off then OD.Connected_Not_Lit
               else OD.Lit);
            Op_OK  : Boolean := False;
         begin
            if Output /= 0 then
               --  External output currently disconnected (e.g., KVM switched
               --  away while asleep): clear Ext_User_Off on wake so HPD return
               --  auto-relights it cleanly.
               if Wanted.Valid then
                  case Wanted.Value.Action is
                     when OM.Power_Off =>
                        Ext_User_Off := True;
                        Status       := DP.Success;
                        Conn         := OD.Disconnected;
                     when OM.Power_On | OM.Power_Retrain | OM.Power_Mirror | OM.Power_Extend =>
                        Ext_User_Off := False;
                        Status       := DP.Bad_State;
                        Conn         := OD.Disconnected;
                  end case;
               end if;
            elsif Wanted.Valid then
               case Wanted.Value.Action is
                  when OM.Power_Off =>
                     Blank_Primary_Display (Op_OK);
                     Status := (if Op_OK then DP.Success else DP.Bad_State);
                     Conn   := (if Primary_DPMS_Off then OD.Connected_Not_Lit else OD.Lit);
                  when OM.Power_On | OM.Power_Retrain =>
                     Unblank_Primary_Display (Op_OK);
                     Status := (if Op_OK then DP.Success else DP.Bad_State);
                     Conn   := (if Flip.Ready and then not Primary_DPMS_Off then OD.Lit else OD.Disconnected);
                  when OM.Power_Mirror | OM.Power_Extend =>
                     Status := DP.Unsupported;
               end case;
            end if;
            Result := OM.Encode_Power_Result
              (OD.GPU_Backend,
               (Status     => Status,
                Connection => Conn,
                Current    => Cur));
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
      Scanout_Bases := Bases;
      Current_Flip_Idx := 0;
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

   function External_Scanout_Pages return Natural is
     (if Output_Selected then Ext_Max_Scanout_Pages else 0);

   procedure Setup_External_Scanout
     (Ledger   : in out Intel_GPU_GGTT_Reservations.Ledger;
      Backings : Scanout_Backings;
      Cursor_B : Intel_GPU_Buffer_Reply.Backing)
   is
      GPU    : Unsigned_64;
      Status : Surface_Publication.Result;
      Pages  : constant Natural := External_Scanout_Pages;
      All_OK : Boolean := Pages > 0;
   begin
      if not Output_Selected then
         return;
      end if;
      --  Publish Output 1 cursor surfaces into GGTT.
      if Cursor_B.Ready and then Cursor_B.Bytes = Staging_Bytes + Surfaces_Bytes + Guard_Bytes then
         declare
            Surfaces : constant Intel_GPU_Buffer_Reply.Backing :=
              Intel_GPU_Buffer_Reply.Slice (Cursor_B, Staging_Bytes, Surfaces_Bytes + Guard_Bytes);
         begin
            Publish (Ext_Cursor_Attempt, Ledger, Surfaces, GPU, Status);
            if Status = Surface_Publication.Published
              and then GPU <= Unsigned_64 (Unsigned_32'Last)
              and then GPU mod CP.VTd_Base_Alignment = 0
              and then GPU <= Unsigned_64 (Unsigned_32'Last) - Unsigned_64 (CS.Surface_Count) * CS.Surface_Bytes
            then
               Ext_Cursor_Staging := Intel_GPU_Buffer_Reply.Slice (Cursor_B, 0, Staging_Bytes);
               Ext_Cursor_Surf_CPU := Cursor_B.CPU_Address + Staging_Bytes;
               for I in CS.Surface_Index loop
                  Ext_Cursor_Bases (I) := Unsigned_32 (GPU) +
                    Unsigned_32 (CS.Surface_Index'Pos (I) - CS.Surface_Index'Pos (CS.Surface_Index'First))
                    * CS.Surface_Bytes;
               end loop;
               Ext_Cursor_Ready := True;
               Log ("intel-gpu: output 1 cursor surfaces PUBLISHED gpu=" & Hex (GPU));
            end if;
         end;
      end if;
      --  Publish Output 1's three independent scanout buffers into GGTT.
      for I in Flip.Index loop
         if not Backings (Integer (I)).Ready
           or else Backings (Integer (I)).Bytes /= Unsigned_64 (Pages) * Page_Bytes
         then
            All_OK := False;
            exit;
         end if;
         Publish (Ext_Scanout_Attempts (I), Ledger, Backings (Integer (I)), GPU, Status);
         if Status /= Surface_Publication.Published or else GPU > Unsigned_64 (Unsigned_32'Last) then
            All_OK := False;
            exit;
         end if;
         Ext_Scanout_Bases (I) := Unsigned_32 (GPU);
         Ext_Scanout_CPU (I) := Backings (Integer (I)).CPU_Address;
      end loop;
      if All_OK then
         Ext_Scanout_Bytes := Unsigned_64 (Pages) * Page_Bytes;
         Ext_Scanout_Ready := True;
         Log ("intel-gpu: output 1 independent scanout PUBLISHED (3 buffers, " &
              Image (Pages) & " pages each, bases=" &
              Hex (Unsigned_64 (Ext_Scanout_Bases (0))) & "/" &
              Hex (Unsigned_64 (Ext_Scanout_Bases (1))) & "/" &
              Hex (Unsigned_64 (Ext_Scanout_Bases (2))) & ")");
      end if;
      if Scanout_Status = Flip.Taken then
         Maybe_Auto_Light_Up_External;
      end if;
   end Setup_External_Scanout;

   procedure Answer_Ext_Present (Code : Unsigned_64) is
      Reply_Message : Message := NULL_MESSAGE;
      Replied : Unsigned_64;
      pragma Unreferenced (Replied);
   begin
      if not Ext_Present_Owed then
         return;
      end if;
      Reply_Message.tag := (label => OP_GPU_Present_Buffer, length => 1,
                            protocol => 0, ipc => <>, reserved => 0);
      Reply_Message.words := [Code, 0, 0, 0];
      Replied := Intel_GPU_Replies.Answer (Ext_Present_Reply, Reply_Message);
      Ext_Present_Owed := False;
   end Answer_Ext_Present;

   procedure Handle_Ext_Scanout (Sender : Process_ID; Request : Message) is
      Reply_Message : Message := NULL_MESSAGE;
      Delivered     : Unsigned_64;
      pragma Unreferenced (Delivered);
      W          : constant Unsigned_64 := Unsigned_64 (Ext.Width);
      H          : constant Unsigned_64 := Unsigned_64 (Ext.Height);
      Ext_Pitch  : constant Positive := Pitch_For (Ext.Width);
      Frame_Bytes : constant Unsigned_64 := Unsigned_64 (Ext_Pitch) * Unsigned_64 (Ext.Height);
      Ext_P_Base : constant Unsigned_32 :=
        16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Ext.Pipe);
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
           [GPU_Status_OK,
            (if Ext.Active and then Ext_Scanout_Ready and then Frame_Bytes + Guard_Bytes <= Ext_Scanout_Bytes
             then 1 else 0),
            W, H];
         Delivered := Intel_GPU_Replies.Respond (Sender, Reply_Message);
      elsif not ((Ext.Active or else Ext_Claimed) and then Ext_Scanout_Ready
                 and then Frame_Bytes + Guard_Bytes <= Ext_Scanout_Bytes)
      then
         Answer (GPU_Error_Unsupported);
      elsif Request.tag.label = OP_GPU_Map_Framebuffer then
         declare
            Item        : constant Unsigned_64 := Request.words (0);
            Granted     : Boolean := False;
            Forwardable : constant Boolean := Request.words (1) = Map_Forwardable;
            Pages       : constant Unsigned_64 := (Frame_Bytes + Page_Bytes - 1) / Page_Bytes;
            Root        : MO.Memory := MO.No_Memory;
            Ignore_Rev  : MO_ABI.Outcome;
            Ignore_Close : Boolean;
            pragma Unreferenced (Ignore_Rev, Ignore_Close);
         begin
            if Item <= Unsigned_64 (Flip.Index'Last) and then Request.tag.length = 4
              and then Request.words (1) in 0 | Map_Forwardable
              and then Request.words (2 .. 3) = [0, 0]
            then
               declare
                  Idx : constant Flip.Index := Flip.Index (Item);
               begin
                  if Forwardable then
                     if MO.Valid (Ext_Lent_Mem (Idx)) then
                        Ignore_Rev := MO.Revoke (Ext_Lent_Mem (Idx));
                        Ignore_Close := MO.Close (Ext_Lent_Mem (Idx));
                        Ext_Lent_Mem (Idx) := MO.No_Memory;
                     end if;
                     if MO.Wrap_Owned
                       (MO.Own_Process,
                        To_Address (Integer_Address (Ext_Scanout_CPU (Idx))),
                        Pages, Writable => True, Item => Ext_Lent_Mem (Idx), Grant => True) = MO_ABI.Done
                     then
                        Root := Ext_Lent_Mem (Idx);
                        Granted := True;
                     end if;
                  else
                     if not MO.Valid (Ext_Scanout_Mem (Idx)) then
                        if MO.Wrap_Owned
                          (MO.Own_Process,
                           To_Address (Integer_Address (Ext_Scanout_CPU (Idx))),
                           Pages, Writable => True, Item => Ext_Scanout_Mem (Idx), Grant => True) /= MO_ABI.Done
                        then
                           Ext_Scanout_Mem (Idx) := MO.No_Memory;
                        end if;
                     end if;
                     if MO.Valid (Ext_Scanout_Mem (Idx)) then
                        Root := Ext_Scanout_Mem (Idx);
                        Granted := True;
                     end if;
                  end if;
               end;
            end if;
            if Granted then
               Ext_Claimed := True;
               if Ext.Mirrors_Primary then
                  Ext.Mirrors_Primary := False;
                  Ext.Cursor_Mirrored := False;
                  Log ("intel-gpu: output 1 pipe " & FO.Pipe_Name (Ext.Pipe) &
                       " switched from mirror to independent extended desktop (" &
                       Image (Ext.Width) & "x" & Image (Ext.Height) & " pitch=" & Image (Ext_Pitch) & ")");
               end if;
               Reply_Message.tag := (label => OP_GPU_Map_Framebuffer, length => 4,
                                     protocol => 0, ipc => <>, reserved => 0);
               Reply_Message.words :=
                 [Item + 1, 0, W + H * Half_Word, Unsigned_64 (Ext_Pitch)];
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
            Color   : constant Unsigned_32 := Unsigned_32 (Request.words (0) and 16#FFFF_FFFF#);
            Words_N : constant Natural := Natural (Frame_Bytes / 4);
            W1, W2, W3, W4, W5 : Boolean := False;
            Flush_OK : Boolean := True;
         begin
            if Request.tag.length = 4 and then Request.words (0) <= Unsigned_64 (Unsigned_32'Last) then
               for I in Flip.Index loop
                  declare
                     type Pixel_Arr is array (0 .. Words_N - 1) of Unsigned_32;
                     Buf : Pixel_Arr with Import, Address => To_Address (Integer_Address (Ext_Scanout_CPU (I)));
                  begin
                     Buf := [others => Color];
                  end;
                  Flush_OK := Flush_OK and then Intel_GPU_DMA_Cache.Flush_Range (Ext_Scanout_CPU (I), Frame_Bytes);
               end loop;
               Ext_Claimed := True;
               Ext_Last_Buf := 0;
               Ext.Mirrors_Primary := False;
               Ext.Cursor_Mirrored := False;
               if Ext.Active then
                  Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Control), 0, W1);
                  Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Base), 0, W2);
                  Ext_Write_Pipe (Ext.Pipe, MP.PLANE_POS, 0, W3);
                  Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SIZE,
                                  Unsigned_32 (Ext.Width - 1) or Shift_Left (Unsigned_32 (Ext.Height - 1), 16), W4);
                  Ext_Write_Pipe (Ext.Pipe, MP.PLANE_STRIDE, Unsigned_32 (Ext_Pitch / MP.Stride_Unit), W5);
                  Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Ext_Scanout_Bases (0), W1);
                  for Wait_I in 1 .. 40 loop
                     exit when (Read_MMIO (Ext_P_Base + Flip.Live_Surface_Offset) and Flip.Surface_Page_Mask) =
                       (Ext_Scanout_Bases (0) and Flip.Surface_Page_Mask);
                     Pause_One_Ms;
                  end loop;
                  Answer (if Flush_OK and then W1 and then W2 and then W3 and then W4 and then W5
                          then GPU_Status_OK else GPU_Error_Bad_State);
               else
                  Answer (if Flush_OK then GPU_Status_OK else GPU_Error_Bad_State);
               end if;
            else
               Answer (GPU_Error_Bad_State);
            end if;
         end;
      elsif Request.tag.label = OP_GPU_Present_Buffer then
         declare
            Item : constant Unsigned_64 := Request.words (0);
            XY   : constant Unsigned_64 := Request.words (1);
            WH   : constant Unsigned_64 := Request.words (2);
            Y    : constant Unsigned_64 := XY / Half_Word;
            Rows : constant Unsigned_64 := WH / Half_Word;
            Clamped_Rows : Unsigned_64;
            W1, W2, W3, W4 : Boolean := False;
            Flush_OK : Boolean := False;
         begin
            if Request.tag.length /= 4 or else Item > Unsigned_64 (Flip.Index'Last)
              or else Request.words (3) not in 0 | 1
              or else XY mod Half_Word >= W or else Y >= H
              or else WH mod Half_Word not in 1 .. W or else Rows not in 1 .. H
            then
               Answer (GPU_Error_Unsupported);
               return;
            end if;
            Clamped_Rows := Unsigned_64'Min (Rows, H - Y);
            Flush_OK := Intel_GPU_DMA_Cache.Flush_Range
              (Ext_Scanout_CPU (Flip.Index (Item)) + Y * Unsigned_64 (Ext_Pitch),
               Clamped_Rows * Unsigned_64 (Ext_Pitch));
            if not Flush_OK then
               Answer (GPU_Error_Bad_State);
               return;
            end if;
            Ext_Claimed := True;
            Ext_Last_Buf := Flip.Index (Item);
            if not Ext.Active or else Ext_DPMS_Off or else Ext_Mirror_Mode then
               --  Monitor temporarily unplugged / KVM switched away or in
               --  hardware mirror mode: buffer is updated & flushed so Pipe B
               --  restores it immediately on replug or switch back to Extend.
               Answer (GPU_Status_OK);
               return;
            end if;
            Ext.Mirrors_Primary := False;
            Ext.Cursor_Mirrored := False;
            Ext_Write_Pipe (Ext.Pipe, MP.PLANE_POS, 0, W1);
            Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SIZE,
                            Unsigned_32 (Ext.Width - 1) or Shift_Left (Unsigned_32 (Ext.Height - 1), 16), W2);
            Ext_Write_Pipe (Ext.Pipe, MP.PLANE_STRIDE, Unsigned_32 (Ext_Pitch / MP.Stride_Unit), W3);
            Ext_Write_Pipe (Ext.Pipe, MP.PLANE_SURF, Ext_Scanout_Bases (Flip.Index (Item)), W4);
            if not (W1 and then W2 and then W3 and then W4) then
               Answer (GPU_Error_Bad_State);
               return;
            end if;
            if Ext_Present_Owed then
               Answer_Ext_Present (GPU_Status_Superseded);
            end if;
            Ext_Armed_Base := Ext_Scanout_Bases (Flip.Index (Item));
            Ext_Armed_At_Us := Monotonic_Us;
            Ext_Present_Owed := Intel_GPU_Replies.Keep (Ext_Present_Reply);
            if not Ext_Present_Owed then
               Answer (GPU_Status_OK);
            end if;
         end;
      else
         Answer (GPU_Error_Unsupported);
      end if;
   end Handle_Ext_Scanout;

   procedure Ext_Program_Cursor (Values : CP.Register_Values; OK : out Boolean) is
      W1, W2, W3, W4 : Boolean := False;
   begin
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.FBC_Control), Values.FBC_Control, W1);
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Control), Values.Control, W2);
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Position_Field), Values.Position_Word, W3);
      Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Base), Values.Base, W4);
      OK := W1 and then W2 and then W3 and then W4;
   end Ext_Program_Cursor;

   procedure Handle_Ext_Plane (Sender : Process_ID; Request : Message) is
      Plain : constant CuBit.Display_Protocol.Wire_Message :=
        CuBit.Display_Protocol.Without_Output (CuBit.Desktop_Messages.To_Wire (Request));
      Result : CuBit.Display_Protocol.Wire_Message;
      Delivered : Unsigned_64;
      pragma Unreferenced (Delivered);
      Ext_Pitch : constant Positive := Pitch_For (Ext.Width);
      Ext_P_Base : constant Unsigned_32 :=
        16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Ext.Pipe);
      function Status (Kind : GP.Operation; Item : GP.Status)
        return CuBit.Display_Protocol.Wire_Message renames GP.Encode_Status;
      function Ext_On_Pipe (X, Y : Integer) return Boolean is
        (X in Integer (CP.Position'First) .. Integer (CP.Position'Last) and then
         Y in Integer (CP.Position'First) .. Integer (CP.Position'Last) and then
         CP.Valid_Position (Ext_Cursor_Img, CP.Position (X), CP.Position (Y), Ext.Width, Ext.Height));
   begin
      if Plain = GP.Describe_Request then
         Result := (if Ext.Active and then Ext_Scanout_Ready
                    then GP.Encode (GP.Scanout'(GP.Driver_Output,
                                    CuBit.Display_Protocol.DP.Positive_Extent (Ext.Width),
                                    CuBit.Display_Protocol.DP.Positive_Extent (Ext.Height),
                                    Ext_Pitch))
                    else Status (GP.Describe_Scanout, GP.Unsupported));
      elsif Request.tag.label = GP.Code (GP.Query) then
         declare
            D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Query, Plain);
         begin
            if D.Valid and then D.Value = Cursor_Plane_Number and then Ext.Active and then Ext_Cursor_Ready then
               Result := GP.Encode (GP.Description'
                 (Count => Cursor_Planes,
                  Descriptor =>
                    (Kinds => [DPL.Cursor => True, others => False],
                     Formats => [DPL.ARGB8888 => True, others => False],
                     Max_Width => CS.Edge, Max_Height => CS.Edge,
                     Scaler => False, Z => Cursor_Z,
                     Host_Pointer => False)));
            else
               Result := Status (GP.Query, GP.Unsupported);
            end if;
         end;
      elsif Request.tag.label = GP.Code (GP.Map_Plane) then
         declare
            D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Map_Plane, Plain);
            Granted : Boolean := False;
         begin
            if D.Valid and then D.Value = Cursor_Plane_Number and then Ext.Active
              and then Ext_Cursor_Ready and then Ext_Cursor_Staging.Ready
            then
               if not MO.Valid (Ext_Cursor_Mem) then
                  if MO.Wrap_Owned
                    (MO.Own_Process,
                     To_Address (Integer_Address (Ext_Cursor_Staging.CPU_Address)),
                     Unsigned_64 (Staging_Bytes / Page_Bytes),
                     Writable => True, Item => Ext_Cursor_Mem, Grant => True) /= MO_ABI.Done
                  then
                     Ext_Cursor_Mem := MO.No_Memory;
                  end if;
               end if;
               Granted := MO.Valid (Ext_Cursor_Mem);
            end if;
            if Granted then
               Result := GP.Encode (GP.Buffer'(CS.Edge, CS.Edge));
               Delivered := Intel_GPU_Replies.Respond_With_Derivation
                 (Sender, CuBit.Desktop_Messages.From_Wire (Result),
                  MO.Copy (Ext_Cursor_Mem, CuBit.Handles.Read_Write));
               return;
            end if;
            Result := Status (GP.Map_Plane, GP.Bad_State);
         end;
      elsif Request.tag.label = GP.Code (GP.Show_Plane) then
         declare
            D : constant GP.Show_Decoding := GP.Decode_Show (Plain);
            type Staged_Pixels is array (0 .. CS.Edge * CS.Edge - 1) of Unsigned_32;
            Bounds : CS.Extent;
            Live   : Unsigned_32;
            Target : CS.Surface_Index;
            Next   : CP.Image;
            OK     : Boolean := False;
         begin
            if D.Valid and then D.Value.Plane = Cursor_Plane_Number
              and then (Ext.Active or else Ext_Claimed) and then Ext_Cursor_Ready
            then
               declare
                  Staged : Staged_Pixels with Import, Volatile,
                    Address => To_Address (Integer_Address (Ext_Cursor_Staging.CPU_Address));
               begin
                  for Row in 0 .. CS.Edge - 1 loop
                     for Col in 0 .. CS.Edge - 1 loop
                        if Staged (Row * CS.Edge + Col) /= 0 then
                           Bounds.Width := Integer'Max (Bounds.Width, Col + 1);
                           Bounds.Height := Integer'Max (Bounds.Height, Row + 1);
                        end if;
                     end loop;
                  end loop;
                  Ext_Cursor_X := Integer (D.Value.At_Position.X);
                  Ext_Cursor_Y := Integer (D.Value.At_Position.Y);
                  if Bounds.Width = 0 or else Bounds.Height = 0 then
                     if Ext.Active then
                        Ext_Program_Cursor (CP.Disabled, OK);
                     else
                        OK := True;
                     end if;
                     if OK then
                        Ext_Cursor_Defined := True;
                        Ext_Cursor_Empty := True;
                        Ext_Cursor_Enabled := False;
                        Ext_Cursor_Armed := 0;
                     end if;
                  else
                     Live := (if Ext.Active then Read_MMIO (Ext_P_Base + CS.Live_Base_Offset) else 0);
                     if Live /= Unsigned_32'Last then
                        Target := CS.Pick (Ext_Cursor_Bases, Ext_Cursor_Armed, Live);
                        Next := CS.Fit (Bounds);
                        Next.Base := Ext_Cursor_Bases (Target);
                        declare
                           Pitch : constant Natural := CP.Pixels (Next.Width);
                           First : constant Unsigned_64 := Ext_Cursor_Surf_CPU +
                             Unsigned_64 (CS.Surface_Index'Pos (Target) -
                                          CS.Surface_Index'Pos (CS.Surface_Index'First)) * CS.Surface_Bytes;
                           type Surface_Pixels is array (0 .. Pitch * Next.Height - 1) of Unsigned_32;
                           Surface : Surface_Pixels with Import, Volatile,
                             Address => To_Address (Integer_Address (First));
                        begin
                           for Row in 0 .. Next.Height - 1 loop
                              for Col in 0 .. Pitch - 1 loop
                                 Surface (Row * Pitch + Col) := Staged (Row * CS.Edge + Col);
                              end loop;
                           end loop;
                           if Intel_GPU_DMA_Cache.Flush_Range
                             (First, Unsigned_64 (Surface_Pixels'Length) * CS.Bytes_Per_Pixel)
                           then
                              Ext_Cursor_Img := Next;
                              Ext_Cursor_Defined := True;
                              Ext_Cursor_Empty := False;
                              if not Ext.Active then
                                 Ext_Cursor_Enabled := Ext_On_Pipe (Ext_Cursor_X, Ext_Cursor_Y);
                                 Ext_Cursor_Armed := (if Ext_Cursor_Enabled then Ext_Cursor_Img.Base else 0);
                                 OK := True;
                              elsif Ext_On_Pipe (Ext_Cursor_X, Ext_Cursor_Y) then
                                 Ext_Program_Cursor
                                   (CP.Encode (Ext_Cursor_Img, CP.Position (Ext_Cursor_X),
                                               CP.Position (Ext_Cursor_Y), 13, True), OK);
                                 if OK then
                                    Ext_Cursor_Enabled := True;
                                    Ext_Cursor_Armed := Ext_Cursor_Img.Base;
                                 end if;
                              else
                                 Ext_Program_Cursor (CP.Disabled, OK);
                                 if OK then
                                    Ext_Cursor_Enabled := False;
                                    Ext_Cursor_Armed := 0;
                                 end if;
                              end if;
                           end if;
                        end;
                     end if;
                  end if;
               end;
            end if;
            Result := Status (GP.Show_Plane, (if OK then GP.Accepted else GP.Bad_State));
         end;
      elsif Request.tag.label = GP.Code (GP.Move_Plane) then
         declare
            D  : constant GP.Move_Decoding := GP.Decode_Move (Plain);
            OK : Boolean := False;
         begin
            if D.Valid and then D.Value.Plane = Cursor_Plane_Number
              and then (Ext.Active or else Ext_Claimed) and then Ext_Cursor_Ready and then Ext_Cursor_Defined
            then
               Ext_Cursor_X := Integer (D.Value.At_Position.X);
               Ext_Cursor_Y := Integer (D.Value.At_Position.Y);
               if not Ext.Active then
                  Ext_Cursor_Enabled := (not Ext_Cursor_Empty) and then Ext_On_Pipe (Ext_Cursor_X, Ext_Cursor_Y);
                  OK := True;
               elsif Ext_Cursor_Empty or else not Ext_On_Pipe (Ext_Cursor_X, Ext_Cursor_Y) then
                  if Ext_Cursor_Enabled then
                     Ext_Program_Cursor (CP.Disabled, OK);
                     if OK then
                        Ext_Cursor_Enabled := False;
                        Ext_Cursor_Armed := 0;
                     end if;
                  else
                     OK := True;
                  end if;
               elsif Ext_Cursor_Enabled then
                  declare
                     V : constant CP.Register_Values :=
                       CP.Encode (Ext_Cursor_Img, CP.Position (Ext_Cursor_X),
                                  CP.Position (Ext_Cursor_Y), 13, True);
                     W1, W2 : Boolean := False;
                  begin
                     Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Position_Field), V.Position_Word, W1);
                     Ext_Write_Pipe (Ext.Pipe, CP.Page_Offset (CP.Base), V.Base, W2);
                     OK := W1 and then W2;
                  end;
               else
                  Ext_Program_Cursor
                    (CP.Encode (Ext_Cursor_Img, CP.Position (Ext_Cursor_X),
                                CP.Position (Ext_Cursor_Y), 13, True), OK);
                  if OK then
                     Ext_Cursor_Enabled := True;
                     Ext_Cursor_Armed := Ext_Cursor_Img.Base;
                  end if;
               end if;
            end if;
            Result := Status (GP.Move_Plane, (if OK then GP.Accepted else GP.Bad_State));
         end;
      elsif Request.tag.label = GP.Code (GP.Hide_Plane) then
         declare
            D  : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Hide_Plane, Plain);
            OK : Boolean := False;
         begin
            if D.Valid and then D.Value = Cursor_Plane_Number and then (Ext.Active or else Ext_Claimed) and then Ext_Cursor_Ready then
               if Ext.Active then
                  Ext_Program_Cursor (CP.Disabled, OK);
               else
                  OK := True;
               end if;
               if OK then
                  Ext_Cursor_Enabled := False;
                  Ext_Cursor_Armed := 0;
               end if;
            end if;
            Result := Status (GP.Hide_Plane, (if OK then GP.Accepted else GP.Bad_State));
         end;
      else
         Result := Status (GP.Query, GP.Unsupported);
         Result.Label := Request.tag.label;
      end if;
      Delivered := Intel_GPU_Replies.Respond (Sender, CuBit.Desktop_Messages.From_Wire (Result));
   end Handle_Ext_Plane;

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
            Current_Flip_Idx := Flip.Index (Item);
            Sync_External_Flip (Scanout_Bases (Current_Flip_Idx));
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
      --  Output 1 (Pipe B) independent flip latch completion.
      if Ext_Present_Owed then
         if not Ext.Active then
            Answer_Ext_Present (if Ext_Claimed then GPU_Status_OK else GPU_Error_Bad_State);
         else
            declare
               Ext_P_Base : constant Unsigned_32 :=
                 16#7_0000# + R.Pipe_Stride * Topology.Pipe'Pos (Ext.Pipe);
               Live_B : constant Unsigned_32 := Read_MMIO (Ext_P_Base + Flip.Live_Surface_Offset);
            begin
               if (Live_B and Flip.Surface_Page_Mask) = (Ext_Armed_Base and Flip.Surface_Page_Mask) then
                  Answer_Ext_Present (GPU_Status_OK);
               elsif Now /= Unsigned_64'Last and then Ext_Armed_At_Us /= Unsigned_64'Last
                 and then Now >= Ext_Armed_At_Us
                 and then Now - Ext_Armed_At_Us >= Flip.Latch_Deadline_Us
               then
                  Answer_Ext_Present (GPU_Status_OK);
               end if;
            end;
         end if;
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
      Best : Unsigned_64 := Hotplug;
   begin
      if Ext_Present_Owed and then Now_Ms <= Unsigned_64'Last - 2 then
         Best := Unsigned_64'Min (Best, Now_Ms + 2);
      end if;
      if Poll = Unsigned_64'Last or else Now = Unsigned_64'Last or else
        Now_Ms > Unsigned_64'Last - 1_000
      then
         return Best;
      end if;
      return Unsigned_64'Min (Best, Now_Ms + (if Poll <= Now then 0 else (Poll - Now + 999) / 1_000));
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
      --  The display executor serves display.svc alone, for output 0 (primary
      --  pipe), output 1 (active external HDMI pipe with independent scanout),
      --  and attached unlit ports (Identify/List_Mode/Set_Mode/Set_Power).
      if Display_Process = No_Process or else Sender /= Display_Process or else
        (Request.tag.reserved /= 0 and then
         not (Request.tag.reserved = 1 and then (Ext.Active or else Ext_Claimed) and then Ext_Scanout_Ready) and then
         not (Request.tag.label = OP_Set_Power and then CuBit.Display_Protocol.Valid_Output (Wire)) and then
         not (Request.tag.label in OP_Identify | OP_List_Mode | OP_Set_Mode | OP_Set_Power and then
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
      if Request.tag.reserved = 1 then
         if Request.tag.label in Scanout_First .. Scanout_Last then
            Handle_Ext_Scanout (Sender, Request);
         else
            Handle_Ext_Plane (Sender, Request);
         end if;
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
               if Outcome = Cursor.Accepted then
                  Sync_External_Cursor;
               end if;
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
               if Outcome = Cursor.Accepted then
                  Sync_External_Cursor;
               end if;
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
               if Outcome = Cursor.Accepted then
                  Sync_External_Cursor;
               end if;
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

   procedure Prepare_Hot_Swap is
      W_Ctl, W_Base, W_Surf, Quiet : Boolean := False;
      Latched   : Boolean := False;
      Live_Surf : Unsigned_32 := 0;
   begin
      if Present_Reply_Owed then
         Answer_Present (GPU_Error_Bad_State);
      end if;
      if Ext_Present_Owed then
         Answer_Ext_Present (GPU_Error_Bad_State);
      end if;
      if Ext.Active then
         Tear_Down_External_HDMI;
      end if;
      if Primary_DPMS_Off then
         declare
            Unblank_OK : Boolean := False;
         begin
            Unblank_Primary_Display (Unblank_OK);
            pragma Unreferenced (Unblank_OK);
         end;
      end if;
      if Output_Selected and then Page_Ready then
         --  Park hardware cursor on the primary pipe so it stops reading
         --  this process's DMA cursor buffers before exit.
         Write_Register (CP.Page_Offset (CP.Control), 0, W_Ctl);
         Write_Register (CP.Page_Offset (CP.Base), 0, W_Base);
         --  Restore primary plane PLANE_SURF back to the persistent UEFI GOP
         --  framebuffer surface so Pipe A never scans out freed DMA buffers
         --  while the successor intel-gpu.drv boots.
         if Flip.Ready then
            Write_Register (Flip.Surface_Offset, Selection.Surface, W_Surf);
            for Wait_I in 1 .. 80 loop
               Live_Surf := Read_Register (Flip.Live_Surface_Offset);
               if (Live_Surf and Flip.Surface_Page_Mask) =
                 (Selection.Surface and Flip.Surface_Page_Mask)
               then
                  Latched := True;
                  exit;
               end if;
               Pause_One_Ms;
            end loop;
         end if;
         --  One extra vblank margin so cursor-disable is guaranteed latched.
         for Wait_I in 1 .. 25 loop
            Pause_One_Ms;
         end loop;
         Log ("intel-gpu: hot-swap display quiesced (primary surf=" &
              Hex (Unsigned_64 (Live_Surf)) & " expected=" &
              Hex (Unsigned_64 (Selection.Surface)) &
              " latched=" & Boolean'Image (Latched) &
              " writes=" & Boolean'Image (W_Ctl and W_Base and W_Surf) & ")");
      end if;
      Hotplug_Armed := False;
      if Scan_Register_Base /= 0 and then Display_Owner then
         Quiesce_Interrupts (Quiet);
         if not Quiet then
            Log ("intel-gpu: hot-swap interrupt quiesce incomplete");
         end if;
      end if;
   end Prepare_Hot_Swap;
end Intel_GPU_Display_Executor;
