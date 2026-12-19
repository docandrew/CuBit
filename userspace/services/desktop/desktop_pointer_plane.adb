pragma Ada_2022;
with Ada.Exceptions;
with Desktop_Endpoints;
with Startup;
with Interfaces; use Interfaces;
with CuBit.Atomics;
with CuBit.Deadlines.Clock;
with CuBit.Futex_Locks;
with CuBit.Handles;
with CuBit.Handles.Devices;
with CuBit.Handles.Notifications;
with CuBit.Handles.Startup;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Loans;
with CuBit.Desktop_Messages;
with CuBit.Display_Protocol;
with CuBit.Display_Plane_Protocol;
with CuBit.Startup_Tables;
with CuBit.Threads;
with CuBit.Newest_Wins;
with Desktop_Pointer_Scaling;

package body Desktop_Pointer_Plane is
   package PP  renames CuBit.Display_Plane_Protocol;
   package DSP renames CuBit.Display_Protocol;
   package DPS renames Desktop_Pointer_Scaling;
   package N   renames CuBit.Handles.Notifications;
   use type N.ABI.Outcome;
   use type DPL.Plane_Count;
   use type DSP.DP.Status_Code;

   Pointer : constant DPL.Request_Id := 1;
   --  Same bound as display: a synchronous plane call never hangs desktop.
   Call_Deadline_Ms : constant := 1_000;
   Page_Bytes : constant := 4_096;
   Staging_Pixels : constant :=
     DPL.Cursor_Extent_Limit * DPL.Cursor_Extent_Limit;
   Staging_Pages : constant := Staging_Pixels * PP.Bytes_Per_Pixel / Page_Bytes;
   type Pixel_Array is array (0 .. Staging_Pixels - 1) of Unsigned_32;

   Started, Enabled, Shaped : Boolean := False;
   Max_Width, Max_Height : Natural := 0;
   Staging_Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Latest : PP.Report;
   Composed_Hardware_State : Boolean := False;
   Composed_Epoch : DPL.Plan_Epoch := DPL.No_Epoch;
   Changed : Boolean := False;
   package NW renames CuBit.Newest_Wins;
   --  Pointer position: newest wins, one move in flight (proved rule).
   Moves : NW.State;
   Exact_Outputs : Boolean := True;
   Output_Scale_Num : DPS.Scale_Part := 1;
   Output_Scale_Den : DPS.Scale_Part := 1;
   --  Input mode wanted by the desktop, and the mode the live request has.
   Absolute_Wanted, Absolute_Created : Boolean := False;
   Scanout_Cursors, Host_Cursors : DPL.Plane_Count := 0;

   --  Asynchronous Band-0 hardware-cursor worker: offloads Move_Request IPCs
   --  off Desktop's main loop and allows mid-repaint visual cursor preview.
   Cursor_Budget_Us   : constant := 500;
   Cursor_Period_Us   : constant := 10_000;
   Quiesce_Timeout_Ms : constant := 5;

   --  Packed 64-bit atomic cursor state (zero locks and zero tearing in RT):
   --    bits  0..17 : signed X (-131_072 .. 131_071)
   --    bits 18..35 : signed Y (-131_072 .. 131_071)
   --    bits 36..43 : Style (Unsigned_8)
   --    bits 44..63 : Gen (20-bit wrapping counter)
   Coord_Span : constant Integer := 2 ** 18;
   Coord_Min  : constant Integer := -(2 ** 17);
   Coord_Max  : constant Integer := (2 ** 17) - 1;
   Coord_Mask : constant Unsigned_64 := Unsigned_64 (Coord_Span - 1);
   Gen_Mask   : constant Unsigned_64 := (2 ** 20) - 1;

   Work_Notif         : N.Waitable := N.No_Waitable;
   Work_Waker         : N.Waker := N.No_Waker;
   Worker_Handle      : CuBit.Threads.Thread_Handle := CuBit.Threads.No_Thread;
   Worker_Ready       : Boolean := False;

   Pending_Packed     : aliased Unsigned_64 := 0;
   Sent_Gen_Word      : aliased Unsigned_32 := 0;
   Stop_Flag_Word     : aliased Unsigned_32 := 0;
   Pause_Req_Word     : aliased Unsigned_32 := 0;
   Worker_Busy_Word   : aliased Unsigned_32 := 0;

   Quiesce_Lock       : CuBit.Futex_Locks.Mutex;
   Quiesced_CV        : CuBit.Futex_Locks.Condvar;
   Pause_Requested    : Boolean := False;
   Worker_Busy        : Boolean := False;
   Stop_Flag          : Boolean := False;

   Reply_Lock         : CuBit.Futex_Locks.Mutex;
   Last_Worker_Reply  : DSP.Wire_Message := (others => <>);
   Worker_Reply_Fresh : Boolean := False;
   Reply_Fresh_Word   : aliased Unsigned_32 := 0;

   Last_Posted_Valid  : Boolean := False;
   Last_Posted_X      : Integer := 0;
   Last_Posted_Y      : Integer := 0;

   function Pack_State
     (X, Y  : Integer;
      Style : Unsigned_8;
      Gen   : Unsigned_64) return Unsigned_64
   is
      CX : constant Integer := Integer'Max (Coord_Min, Integer'Min (Coord_Max, X));
      CY : constant Integer := Integer'Max (Coord_Min, Integer'Min (Coord_Max, Y));
      UX : constant Unsigned_64 :=
        (if CX >= 0 then Unsigned_64 (CX) else Unsigned_64 (Coord_Span + CX)) and Coord_Mask;
      UY : constant Unsigned_64 :=
        (if CY >= 0 then Unsigned_64 (CY) else Unsigned_64 (Coord_Span + CY)) and Coord_Mask;
   begin
      return UX
        or Shift_Left (UY, 18)
        or Shift_Left (Unsigned_64 (Style), 36)
        or Shift_Left (Gen and Gen_Mask, 44);
   end Pack_State;

   procedure Unpack_State
     (Word  : Unsigned_64;
      X     : out Integer;
      Y     : out Integer;
      Style : out Unsigned_8;
      Gen   : out Unsigned_64)
   is
      Raw_X : constant Unsigned_64 := Word and Coord_Mask;
      Raw_Y : constant Unsigned_64 := Shift_Right (Word, 18) and Coord_Mask;
      Sign_Bit : constant Unsigned_64 := 2 ** 17;
   begin
      X := (if (Raw_X and Sign_Bit) /= 0 then Integer (Raw_X) - Coord_Span else Integer (Raw_X));
      Y := (if (Raw_Y and Sign_Bit) /= 0 then Integer (Raw_Y) - Coord_Span else Integer (Raw_Y));
      Style := Unsigned_8 (Shift_Right (Word, 36) and 16#FF#);
      Gen := Shift_Right (Word, 44) and Gen_Mask;
   end Unpack_State;

   function Unpack_Gen (Word : Unsigned_64) return Unsigned_64 is
     (Shift_Right (Word, 44) and Gen_Mask);

   function Call (Request : DSP.Wire_Message) return DSP.Wire_Message is
      Msg : Message := CuBit.Desktop_Messages.From_Wire (Request);
   begin
      Msg.tag := capCall (Desktop_Endpoints.Display_Service, Msg,
                          Deadline_After (Call_Deadline_Ms));
      return CuBit.Desktop_Messages.To_Wire (Msg);
   end Call;

   procedure Worker_Loop (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if Startup.Urgency.Present then
         Ignored := CuBit.Handles.Devices.Reserve_Realtime
           (Period_Us => Cursor_Period_Us, Budget_Us => Cursor_Budget_Us,
            Flags => 0, Authority => Startup.Urgency.Value);
      end if;
      loop
         Ignored := N.Wait (Work_Notif, N.Forever);
         exit when CuBit.Atomics.Load_Acquire_32 (Stop_Flag_Word'Address) /= 0;
         while CuBit.Atomics.Load_Acquire_32 (Pause_Req_Word'Address) = 0
           and then CuBit.Atomics.Load_Acquire_32 (Stop_Flag_Word'Address) = 0
         loop
            declare
               Packed : constant Unsigned_64 :=
                 CuBit.Atomics.Load_Acquire_64 (Pending_Packed'Address);
               X, Y  : Integer;
               Style : Unsigned_8;
               Gen   : Unsigned_64;
               Sent_G : constant Unsigned_64 :=
                 Unsigned_64 (CuBit.Atomics.Load_Acquire_32 (Sent_Gen_Word'Address));
               Paused_Now : Boolean := False;
               pragma Warnings (Off, Style);
            begin
               Unpack_State (Packed, X, Y, Style, Gen);
               exit when Gen = Sent_G;

               CuBit.Futex_Locks.Lock (Quiesce_Lock);
               if Pause_Requested or else Stop_Flag then
                  Worker_Busy := False;
                  CuBit.Atomics.Store_Release_32 (Worker_Busy_Word'Address, 0);
                  CuBit.Futex_Locks.Broadcast (Quiesced_CV);
                  Paused_Now := True;
               else
                  Worker_Busy := True;
                  CuBit.Atomics.Store_Release_32 (Worker_Busy_Word'Address, 1);
               end if;
               CuBit.Futex_Locks.Unlock (Quiesce_Lock);

               exit when Paused_Now;

               if abs X <= DPL.Space_Limit and then abs Y <= DPL.Space_Limit then
                  declare
                     Reply : constant DSP.Wire_Message :=
                       Call (PP.Encode (PP.Move'
                         (Pointer, DPL.Space_Coordinate (X), DPL.Space_Coordinate (Y))));
                  begin
                     CuBit.Futex_Locks.Lock (Reply_Lock);
                     Last_Worker_Reply := Reply;
                     Worker_Reply_Fresh := True;
                     CuBit.Atomics.Store_Release_32 (Reply_Fresh_Word'Address, 1);
                     CuBit.Futex_Locks.Unlock (Reply_Lock);
                  end;
               end if;

               CuBit.Atomics.Store_Release_32 (Sent_Gen_Word'Address, Unsigned_32 (Gen));

               CuBit.Futex_Locks.Lock (Quiesce_Lock);
               Worker_Busy := False;
               CuBit.Atomics.Store_Release_32 (Worker_Busy_Word'Address, 0);
               if Pause_Requested or else Stop_Flag then
                  CuBit.Futex_Locks.Broadcast (Quiesced_CV);
               end if;
               CuBit.Futex_Locks.Unlock (Quiesce_Lock);
            end;
         end loop;
      end loop;
   exception
      when E : others =>
         begin
            CuBit.Futex_Locks.Lock (Quiesce_Lock);
            Worker_Busy := False;
            CuBit.Atomics.Store_Release_32 (Worker_Busy_Word'Address, 0);
            CuBit.Futex_Locks.Broadcast (Quiesced_CV);
            CuBit.Futex_Locks.Unlock (Quiesce_Lock);
            debugPrint
              ("desktop: pointer plane worker exception: " &
               Ada.Exceptions.Exception_Information (E) & ASCII.LF);
         exception
            when others =>
               null;
         end;
   end Worker_Loop;

   procedure Ensure_Worker is
      Self_Proc : constant CuBit.Handles.Process :=
        CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text);
      OK : Boolean := False;
   begin
      if Worker_Ready or else not CuBit.Handles.Valid (Self_Proc) then
         return;
      end if;
      if N.Create (Self_Proc, Work_Notif) /= N.ABI.Ok
        or else N.Mint_Waker (Work_Notif, 1, Grant => False, Result => Work_Waker) /= N.ABI.Ok
      then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Quiesce_Lock);
      Stop_Flag := False;
      Pause_Requested := False;
      Worker_Busy := False;
      CuBit.Atomics.Store_Release_32 (Stop_Flag_Word'Address, 0);
      CuBit.Atomics.Store_Release_32 (Pause_Req_Word'Address, 0);
      CuBit.Atomics.Store_Release_32 (Worker_Busy_Word'Address, 0);
      CuBit.Futex_Locks.Unlock (Quiesce_Lock);

      CuBit.Threads.Start_Managed
        (Worker_Loop'Access, 0, Worker_Handle, OK, Isolate_Exceptions => True);
      Worker_Ready := OK;
   end Ensure_Worker;

   procedure Observe (Kind : PP.Operation; Wire : DSP.Wire_Message);

   procedure Quiesce_Worker is
      Deadline : CuBit.Deadlines.Deadline;
      Woken    : Boolean;
      Has_Reply : Boolean := False;
      Reply_Copy : DSP.Wire_Message;
   begin
      if not Worker_Ready then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Quiesce_Lock);
      Pause_Requested := True;
      CuBit.Atomics.Store_Release_32 (Pause_Req_Word'Address, 1);
      if Worker_Busy then
         Deadline := CuBit.Deadlines.Clock.After (Quiesce_Timeout_Ms);
         while Worker_Busy loop
            CuBit.Futex_Locks.Timed_Wait (Quiesced_CV, Quiesce_Lock, Deadline, Woken);
            exit when not Woken;
         end loop;
      end if;
      CuBit.Futex_Locks.Unlock (Quiesce_Lock);

      CuBit.Futex_Locks.Lock (Reply_Lock);
      if Worker_Reply_Fresh then
         Worker_Reply_Fresh := False;
         CuBit.Atomics.Store_Release_32 (Reply_Fresh_Word'Address, 0);
         Reply_Copy := Last_Worker_Reply;
         Has_Reply := True;
      end if;
      CuBit.Futex_Locks.Unlock (Reply_Lock);

      if Has_Reply then
         Observe (PP.Move_Request, Reply_Copy);
      end if;
      Last_Posted_Valid := False;
   end Quiesce_Worker;

   procedure Resume_Worker is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
      Packed : Unsigned_64;
      Gen, Sent_G : Unsigned_64;
   begin
      if not Worker_Ready then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Quiesce_Lock);
      Pause_Requested := False;
      CuBit.Atomics.Store_Release_32 (Pause_Req_Word'Address, 0);
      CuBit.Futex_Locks.Unlock (Quiesce_Lock);

      Packed := CuBit.Atomics.Load_Acquire_64 (Pending_Packed'Address);
      Gen := Unpack_Gen (Packed);
      Sent_G := Unsigned_64 (CuBit.Atomics.Load_Acquire_32 (Sent_Gen_Word'Address));
      if Gen /= Sent_G then
         Ignored := N.Wake (Work_Waker);
      end if;
   end Resume_Worker;

   procedure Sync_Pending_Gen_To_Sent is
      Packed : constant Unsigned_64 :=
        CuBit.Atomics.Load_Acquire_64 (Pending_Packed'Address);
      Gen : constant Unsigned_64 := Unpack_Gen (Packed);
   begin
      CuBit.Atomics.Store_Release_32 (Sent_Gen_Word'Address, Unsigned_32 (Gen));
   end Sync_Pending_Gen_To_Sent;

   procedure Post_Worker_Move (X, Y : Integer; Style : Unsigned_8 := 0) is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
      Expected, Desired : Unsigned_64;
      Old_Gen : Unsigned_64;
   begin
      if Last_Posted_Valid and then X = Last_Posted_X and then Y = Last_Posted_Y then
         return;
      end if;
      Last_Posted_X := X;
      Last_Posted_Y := Y;
      Last_Posted_Valid := True;

      Expected := CuBit.Atomics.Load_Acquire_64 (Pending_Packed'Address);
      loop
         Old_Gen := Unpack_Gen (Expected);
         Desired := Pack_State (X, Y, Style, (Old_Gen + 1) and Gen_Mask);
         exit when CuBit.Atomics.Compare_Exchange_64
           (Pending_Packed'Address, Expected, Desired,
            CuBit.Atomics.Release, CuBit.Atomics.Acquire);
      end loop;
      Ignored := N.Wake (Work_Waker);
   end Post_Worker_Move;

   procedure Observe (Kind : PP.Operation; Wire : DSP.Wire_Message) is
      Decoded : constant PP.Report_Decoding := PP.Decode_Report (Kind, Wire);
      Was : constant Boolean := Hardware;
   begin
      if not Decoded.Valid then
         --  Keep the last known plan; display state did not change for us.
         return;
      end if;
      Latest := Decoded.Value;
      if Hardware /= Was then
         Changed := True;
      end if;
      --  A newer plan with the same pointer composition is the same frame.
      if Hardware = Composed_Hardware_State then
         Composed_Epoch := Latest.Epoch;
      end if;
   end Observe;

   function Hardware return Boolean is
     (Enabled and then Shaped and then Exact_Outputs and then
      Latest.Proposed_Hardware (Pointer));

   function Active return Boolean is (Enabled);

   procedure Note_Composed is
   begin
      Composed_Hardware_State := Hardware;
      Composed_Epoch := Latest.Epoch;
   end Note_Composed;

   function Composed_Hardware return Boolean is (Composed_Hardware_State);

   function Frame_Epoch return DPL.Plan_Epoch is
     (if Enabled then Composed_Epoch else DPL.No_Epoch);

   function Take_Change return Boolean is
      Result : constant Boolean := Changed;
   begin
      Changed := False;
      return Result;
   end Take_Change;

   procedure Announce_Mode is
   begin
      if Absolute_Created then
         debugPrint ("desktop: pointer absolute (host-pointer cursor planes eligible: " &
           (if Host_Cursors > 0 then "yes" else "none") & ")" & ASCII.LF);
      elsif Scanout_Cursors = 0 and then Host_Cursors > 0 then
         debugPrint ("desktop: pointer composited (host-pointer cursor planes need absolute input)" & ASCII.LF);
      end if;
   end Announce_Mode;

   procedure Start is
      Capability : PP.Capability_Decoding;
      Ok : Boolean;
   begin
      if Started then return; end if;
      Started := True;
      Capability := PP.Decode_Capability (Call (PP.Encode_Empty (PP.Query_Output)));
      --  Relative mice (PS/2, USB) can use scanout cursor planes only:
      --  host-pointer planes need absolute input (Set_Absolute). The request
      --  exists whenever either kind exists; the planner decides.
      if not Capability.Valid or else
        (Capability.Value.Planes (DPL.Cursor) = 0 and then
         Capability.Value.Host_Pointer_Cursors = 0)
      then
         return;
      end if;
      Scanout_Cursors := Capability.Value.Planes (DPL.Cursor);
      Host_Cursors := Capability.Value.Host_Pointer_Cursors;
      Max_Width := Natural (Capability.Value.Max_Width);
      Max_Height := Natural (Capability.Value.Max_Height);
      if not CuBit.Memory_Loans.Ready (Staging_Loan) then
         CuBit.Memory_Loans.Create_Mapped (Staging_Pages, Staging_Loan, Ok);
         if not Ok then return; end if;
      end if;
      Absolute_Created := Absolute_Wanted;
      Observe (PP.Create_Request, Call (PP.Encode
        (PP.Create_Request, PP.Identity'
           (Pointer, DPL.Cursor, DPL.Primary_Pointer, Absolute => Absolute_Created))));
      Enabled := Latest.Status = DSP.DP.Success;
      if Enabled then
         Ensure_Worker;
      end if;
      Announce_Mode;
   end Start;

   function Absolute return Boolean is (Absolute_Wanted);

   --  Shape state lives below; Reset is completed there (Forget_Shape).
   procedure Forget_Shape;

   procedure Reset is
   begin
      Quiesce_Worker;
      Started := False;
      Enabled := False;
      Shaped := False;
      Latest := (others => <>);
      Composed_Hardware_State := False;
      Composed_Epoch := DPL.No_Epoch;
      Changed := True;
      NW.Completed (Moves);
      NW.Resend (Moves);
      Exact_Outputs := True;
      Output_Scale_Num := 1;
      Output_Scale_Den := 1;
      Forget_Shape;
      Sync_Pending_Gen_To_Sent;
      Resume_Worker;
   end Reset;

   procedure Place
     (Output    : Natural;
      X, Y      : Integer;
      Exact     : Boolean;
      Scale_Num : Positive := 1;
      Scale_Den : Positive := 1)
   is
      Was : constant Boolean := Hardware;
      Valid_Scale : constant Boolean :=
        Exact and then
        Scale_Num in DPS.Scale_Part and then
        Scale_Den in DPS.Scale_Part and then
        DPS.Is_Upscale (Scale_Num, Scale_Den);
      Phys_X, Phys_Y : Integer;
   begin
      if not Enabled then return; end if;
      Quiesce_Worker;
      if Output = 0 then
         if Valid_Scale then
            Exact_Outputs := True;
            Output_Scale_Num := Scale_Num;
            Output_Scale_Den := Scale_Den;
         else
            Exact_Outputs := False;
            Output_Scale_Num := 1;
            Output_Scale_Den := 1;
         end if;
      else
         Exact_Outputs := Exact_Outputs and then Valid_Scale and then
           DPS.Same_Scale (Output_Scale_Num, Output_Scale_Den, Scale_Num, Scale_Den);
      end if;
      if X in -1_000_000 .. 1_000_000 and then Y in -1_000_000 .. 1_000_000 then
         Phys_X := DPS.Scale_Coord (X, Output_Scale_Num, Output_Scale_Den);
         Phys_Y := DPS.Scale_Coord (Y, Output_Scale_Num, Output_Scale_Den);
      else
         Phys_X := X;
         Phys_Y := Y;
      end if;
      if Output <= Natural (DSP.Output_Number'Last) and then
        abs Phys_X <= DPL.Space_Limit and then abs Phys_Y <= DPL.Space_Limit
      then
         Observe (PP.Place_Output, Call (DSP.With_Output (PP.Encode
           (PP.Origin'(DPL.Space_Coordinate (Phys_X), DPL.Space_Coordinate (Phys_Y))),
            DSP.Output_Number (Output))));
      end if;
      Changed := Changed or else Hardware /= Was;
      Resume_Worker;
   end Place;

   --  Shape requests: the newest wanted image (copied at Set_Shape) and
   --  visibility, sent one at a time. Staging is rewritten only while no
   --  image request is in flight, since display reads it until the reply.
   Wanted : DPS.Pixel_Buffer (0 .. Staging_Pixels - 1) := [others => 0];
   Wanted_Width, Wanted_Height, Wanted_Hot_X, Wanted_Hot_Y : Natural := 0;
   Image_Wanted : Boolean := False;
   Visible_Wanted, Visible_Sent : Boolean := False;

   procedure Forget_Shape is
   begin
      Visible_Wanted := False;
      Visible_Sent := False;
      Image_Wanted := Wanted_Width > 0;
   end Forget_Shape;

   procedure Pump_Shape (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Was : constant Boolean := Hardware;
      Reply : DSP.Wire_Message;
   begin
      if not Enabled then return; end if;
      if Image_Wanted and then CuBit.Memory_Loans.Ready (Staging_Loan) then
         declare
            Staging : Pixel_Array with Import, Address => Staging_Loan.Base;
            Msg : Message;
            Tag : MessageTag;
            pragma Unreferenced (Tag);
         begin
            for I in 0 .. Wanted_Width * Wanted_Height - 1 loop
               Staging (I) := Wanted (I);
            end loop;
            Image_Wanted := False;
            Msg := CuBit.Desktop_Messages.From_Wire (PP.Encode (PP.Cursor_Image'
              (Pointer, DPL.Cursor_Extent (Wanted_Width), DPL.Cursor_Extent (Wanted_Height),
               DPL.Hotspot_Coordinate (Wanted_Hot_X), DPL.Hotspot_Coordinate (Wanted_Hot_Y))));
            Tag := CuBit.Memory_Loans.Call_Lending
              (Desktop_Endpoints.Display_Service, Msg, Staging_Loan, Writable => False,
               Deadline => Deadline_After (Call_Deadline_Ms));
            Reply := CuBit.Desktop_Messages.To_Wire (Msg);
         end;
         Observe (PP.Set_Cursor_Image, Reply);
         if Latest.Status = DSP.DP.Success then
            Shaped := True;
            Visible_Wanted := True;
         end if;
      end if;
      if Visible_Wanted /= Visible_Sent then
         Visible_Sent := Visible_Wanted;
         Reply := Call (PP.Encode (PP.Visibility'(Pointer, Visible_Wanted)));
         Observe (PP.Set_Visibility, Reply);
      end if;
      Changed := Changed or else Hardware /= Was;
   end Pump_Shape;

   procedure Set_Shape
     (Pixels : System.Address; Width, Height, Hot_X, Hot_Y : Natural;
      Sequence : in out Unsigned_64)
   is
      Was : constant Boolean := Hardware;
      Limit_W : constant Natural := Natural'Min (Max_Width, DPL.Cursor_Extent_Limit);
      Limit_H : constant Natural := Natural'Min (Max_Height, DPL.Cursor_Extent_Limit);
      Dst_W, Dst_H : Natural;
   begin
      if not Enabled then return; end if;
      Quiesce_Worker;
      if Width not in 1 .. DPL.Cursor_Extent_Limit or else
        Height not in 1 .. DPL.Cursor_Extent_Limit or else
        Hot_X >= Width or else Hot_Y >= Height or else
        Limit_W = 0 or else Limit_H = 0
      then
         --  Too large for any plane here: keep it composited.
         Image_Wanted := False;
         Visible_Wanted := False;
         Shaped := False;
         Changed := Changed or else Was;
         Pump_Shape (Sequence);
         Resume_Worker;
         return;
      end if;
      Dst_W := DPS.Scaled_Dim (Width, Output_Scale_Num, Output_Scale_Den, Limit_W);
      Dst_H := DPS.Scaled_Dim (Height, Output_Scale_Num, Output_Scale_Den, Limit_H);
      if Dst_W = 0 or else Dst_H = 0 then
         Image_Wanted := False;
         Visible_Wanted := False;
         Shaped := False;
         Changed := Changed or else Was;
         Pump_Shape (Sequence);
         Resume_Worker;
         return;
      end if;
      if Dst_W = Width and then Dst_H = Height then
         declare
            Source : array (0 .. Width * Height - 1) of Unsigned_32
              with Import, Address => Pixels;
         begin
            for I in Source'Range loop
               Wanted (I) := Source (I);
            end loop;
         end;
         Wanted_Hot_X := Hot_X;
         Wanted_Hot_Y := Hot_Y;
      else
         declare
            Source : DPS.Pixel_Buffer (0 .. Width * Height - 1)
              with Import, Address => Pixels;
         begin
            DPS.Scale_Sprite (Source, Width, Height, Wanted, Dst_W, Dst_H);
         end;
         Wanted_Hot_X := DPS.Scaled_Hotspot (Hot_X, Width, Dst_W);
         Wanted_Hot_Y := DPS.Scaled_Hotspot (Hot_Y, Height, Dst_H);
      end if;
      Wanted_Width := Dst_W;
      Wanted_Height := Dst_H;
      Image_Wanted := True;
      Pump_Shape (Sequence);
      Resume_Worker;
   end Set_Shape;

   procedure Send (Sequence : in out Unsigned_64) is
      pragma Unreferenced (Sequence);
      Reply : DSP.Wire_Message;
      WX, WY : Integer;
   begin
      if not Enabled or else not NW.Due (Moves) then
         return;
      end if;
      WX := NW.Wanted (Moves).X;
      WY := NW.Wanted (Moves).Y;
      if Worker_Ready and then Hardware
        and then WX in Coord_Min .. Coord_Max
        and then WY in Coord_Min .. Coord_Max
      then
         NW.Submitted (Moves);
         NW.Completed (Moves);
         Post_Worker_Move (WX, WY);
         return;
      end if;
      Quiesce_Worker;
      NW.Submitted (Moves);
      Reply := Call (PP.Encode (PP.Move'
        (Pointer, DPL.Space_Coordinate (WX), DPL.Space_Coordinate (WY))));
      NW.Completed (Moves);
      Observe (PP.Move_Request, Reply);
      Resume_Worker;
   end Send;

   --  Re-create the request in the wanted input mode once nothing is in
   --  flight (completions for the old request must not be read as the new
   --  one's). The new request starts without an image: resend the newest
   --  shape, visibility and position.
   procedure Apply_Mode (Sequence : in out Unsigned_64) is
      Was : constant Boolean := Hardware;
   begin
      if not Enabled or else Absolute_Wanted = Absolute_Created then
         return;
      end if;
      Quiesce_Worker;
      Observe (PP.Destroy_Request, Call (PP.Encode_Destroy (Pointer)));
      Absolute_Created := Absolute_Wanted;
      Observe (PP.Create_Request, Call (PP.Encode
        (PP.Create_Request, PP.Identity'
           (Pointer, DPL.Cursor, DPL.Primary_Pointer, Absolute => Absolute_Created))));
      Enabled := Latest.Status = DSP.DP.Success;
      Shaped := False;
      Visible_Wanted := False;
      Visible_Sent := False;
      Image_Wanted := Wanted_Width > 0;
      --  Force the position out again.
      NW.Resend (Moves);
      Changed := Changed or else Hardware /= Was;
      Announce_Mode;
      Pump_Shape (Sequence);
      Sync_Pending_Gen_To_Sent;
      Resume_Worker;
      Send (Sequence);
   end Apply_Mode;

   procedure Set_Absolute (Absolute : Boolean; Sequence : in out Unsigned_64) is
   begin
      Absolute_Wanted := Absolute;
      Apply_Mode (Sequence);
   end Set_Absolute;

   procedure Move (X, Y : Integer; Sequence : in out Unsigned_64) is
      PX, PY : Integer;
   begin
      if not Enabled or else X not in -1_000_000 .. 1_000_000
        or else Y not in -1_000_000 .. 1_000_000
      then
         return;
      end if;
      PX := DPS.Scale_Coord (X, Output_Scale_Num, Output_Scale_Den);
      PY := DPS.Scale_Coord (Y, Output_Scale_Num, Output_Scale_Den);
      if abs PX > DPL.Space_Limit or else abs PY > DPL.Space_Limit then
         return;
      end if;
      NW.Want (Moves, (PX, PY));
      Send (Sequence);
   end Move;

   procedure Preview_Move (X, Y : Integer) is
      PX, PY : Integer;
   begin
      if not Enabled or else not Worker_Ready or else not Hardware
        or else X not in -1_000_000 .. 1_000_000
        or else Y not in -1_000_000 .. 1_000_000
      then
         return;
      end if;
      PX := DPS.Scale_Coord (X, Output_Scale_Num, Output_Scale_Den);
      PY := DPS.Scale_Coord (Y, Output_Scale_Num, Output_Scale_Den);
      if abs PX > DPL.Space_Limit or else abs PY > DPL.Space_Limit then
         return;
      end if;
      Post_Worker_Move (PX, PY);
   end Preview_Move;

   procedure Retry (Sequence : in out Unsigned_64) is
      Has_Reply  : Boolean := False;
      Reply_Copy : DSP.Wire_Message;
   begin
      if Worker_Ready
        and then CuBit.Atomics.Load_Acquire_32 (Worker_Busy_Word'Address) = 0
        and then CuBit.Atomics.Load_Acquire_32 (Reply_Fresh_Word'Address) /= 0
      then
         CuBit.Futex_Locks.Lock (Reply_Lock);
         if Worker_Reply_Fresh then
            Worker_Reply_Fresh := False;
            CuBit.Atomics.Store_Release_32 (Reply_Fresh_Word'Address, 0);
            Reply_Copy := Last_Worker_Reply;
            Has_Reply := True;
         end if;
         CuBit.Futex_Locks.Unlock (Reply_Lock);
         if Has_Reply then
            Observe (PP.Move_Request, Reply_Copy);
         end if;
      end if;
      Send (Sequence);
   end Retry;

   procedure Stop is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
      Exited  : Boolean := False;
   begin
      if not Worker_Ready then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Quiesce_Lock);
      Stop_Flag := True;
      Pause_Requested := True;
      CuBit.Atomics.Store_Release_32 (Stop_Flag_Word'Address, 1);
      CuBit.Atomics.Store_Release_32 (Pause_Req_Word'Address, 1);
      CuBit.Futex_Locks.Broadcast (Quiesced_CV);
      CuBit.Futex_Locks.Unlock (Quiesce_Lock);

      if N.Valid (Work_Waker) then
         Ignored := N.Wake (Work_Waker);
      end if;
      CuBit.Threads.Join (Worker_Handle, CuBit.Deadlines.Clock.After (100), Exited);
      if not Exited then
         CuBit.Threads.Detach (Worker_Handle);
      end if;
      Worker_Ready := False;
   end Stop;
end Desktop_Pointer_Plane;
