------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Control - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;
with Bootstrap_ABI;
with CuBit.Futex_Locks;
with CuBit.Handles.IPC;
with CuBit.Handles.Kernel;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Startup_State;
with CuBit.Kernel_ABI;
with CuBit.Launch_Handles;
with DMA_Allocation_ABI;
with Interrupt_Binding_ABI;
with Memory_Object_ABI;
with Process_Event_ABI;
with Process_List_ABI;
with CuBit.Messages;

package body CuBit.Handles.Control is

   package K renames CuBit.Handles.Kernel;
   package ST renames CuBit.Startup_Tables;
   use type ST.Limit_Kind;

   --  A process name's length in the kernel (Process.ProcessName).
   Name_Bytes : constant := 16;

   function Address_Word (A : System.Address) return Unsigned_64;
   function Address_Word (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (A)));

   function Spawn
     (Authority : Process;
      Image     : System.Address;
      Bytes     : Unsigned_64;
      Name      : String;
      Parent    : Process_ID;
      Limit     : CuBit.Startup_Tables.Handle_Limit) return Spawn_Result
   is
      Text    : aliased String (1 .. Name_Bytes + 1) := [others => ASCII.NUL];
      Request : aliased ABI.Spawn_Request := [others => 0];
      Result  : aliased ABI.Spawn_Result := [others => 0];
      Answer  : Unsigned_64;
   begin
      for I in 1 .. Natural'Min (Name'Length, Name_Bytes) loop
         Text (I) := Name (Name'First + I - 1);
      end loop;
      Request :=
        [ABI.Image       => Address_Word (Image),
         ABI.Image_Bytes => Bytes,
         ABI.Name        => (if Name'Length = 0 then 0 else Address_Word (Text'Address)),
         ABI.Parent      => CuBit.Process_IDs.To_Word (Parent),
         ABI.Limit       =>
           (if Limit.Kind = ST.Kernel_Limit
            then ABI.Limit_Kind'Enum_Rep (ABI.Kernel_Limit)
            else ABI.Limit_Kind'Enum_Rep (ABI.Bounded)),
         ABI.Limit_Count =>
           (if Limit.Kind = ST.Kernel_Limit then 0
            else Unsigned_64 (ST.Effective_Limit (Limit)))];
      declare
         Msg : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
         Tag : Unsigned_64;
      begin
         Msg.tag.label := ABI.Spawn_Process_Label;
         Msg.tag.length := 2;
         Msg.words := [Address_Word (Request'Address), Address_Word (Result'Address), 0, 0];
         Tag := K.Call_Registers (K.Word (Authority), Msg'Address);
         if Tag = 0 or else Tag = Unsigned_64'Last
           or else Msg.tag.label /= ABI.Spawn_Process_Label
         then
            return (Spawned => False, Why => ABI.Not_Permitted);
         end if;
         Answer := Msg.words (0);
      end;
      if Answer /= 0 then
         return (Spawned => False, Why => K.Refusal_Of (Answer));
      end if;
      return
        (Spawned => True,
         Value   =>
           (Child              => CuBit.Process_IDs.From_Word (Result (ABI.Child)),
            Control            => K.To_Process (Result (ABI.Process)),
            Mailbox            => K.To_Endpoint (Result (ABI.Endpoint)),
            Child_Self         => K.To_Foreign (Result (ABI.Child_Self)),
            Child_Self_Process => K.To_Foreign (Result (ABI.Child_Self_Process)),
            Child_Self_Recv    => K.To_Foreign (Result (ABI.Child_Self_Recv))));
   end Spawn;

   --  The handle word Derive_Label placed, or the refusal.
   function Self_Process_Word return Unsigned_64;

   function Derive_Handle (Copy : Derivation) return Derive_Result is
      Self_Word : constant Unsigned_64 := Self_Process_Word;
      Words     : aliased ABI.Derivation := K.Derivation_Words (Copy);
      Msg       : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag       : Unsigned_64;
   begin
      if not ABI.Is_Handle_Word (Self_Word) then
         return (Derived => False, Why => ABI.Invalid_Handle);
      end if;
      Msg.tag.label := ABI.Derive_Label;
      Msg.tag.length := 1;
      Msg.words := [Address_Word (Words'Address), 0, 0, 0];
      Tag := K.Call (K.Call_Endpoint, Self_Word, Address_Word (Msg'Address),
                     0, CuBit.Messages.Wait_Forever);
      if Tag = 0 or else Tag = Unsigned_64'Last or else Msg.tag.label /= ABI.Derive_Label then
         return (Derived => False, Why => ABI.Invalid_Handle);
      end if;
      if ABI.Is_Handle_Word (Msg.words (0)) then
         return (Derived => True, Word => Msg.words (0));
      end if;
      return (Derived => False, Why => K.Refusal_Of (Msg.words (0)));
   end Derive_Handle;

   procedure Make_Envelope_Memory
     (Block    : System.Address;
      Bytes    : Unsigned_64;
      Mem_Word : out Unsigned_64;
      OK       : out Boolean)
   is
      package MO renames CuBit.Handles.Memory_Objects;
      package MA renames Memory_Object_ABI;
      use type MA.Outcome;
      Pages  : Unsigned_64;
      Mem    : MO.Memory := MO.No_Memory;
      Mapped : System.Address := System.Null_Address;
      Ignore_Unmap : MA.Outcome;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Unmap, Ignore_Close);
   begin
      Mem_Word := ABI.No_Handle;
      OK := False;
      if Bytes = 0 then
         OK := True;
         return;
      end if;
      Pages := (Bytes + MA.Page_Bytes - 1) / MA.Page_Bytes;
      if Pages not in MA.Page_Count then
         return;
      end if;
      if MO.Create (MO.Own_Process, MA.Page_Count (Pages), Writable => True,
                    Item => Mem, Grant => True) /= MA.Done
        or else not MO.Valid (Mem)
      then
         return;
      end if;
      if MO.Map (Mem, Writable => True, Address => Mapped) /= MA.Done
        or else System."=" (Mapped, System.Null_Address)
      then
         Ignore_Close := MO.Close (Mem);
         return;
      end if;
      declare
         type Byte_Array is array (1 .. Natural (Bytes)) of Unsigned_8;
         Src : constant Byte_Array with Import, Address => Block;
         Dst : Byte_Array with Import, Address => Mapped;
      begin
         Dst := Src;
      end;
      Ignore_Unmap := MO.Unmap (Mem);
      Mem_Word := MO.Word_Of (Mem);
      OK := True;
   end Make_Envelope_Memory;

   procedure Close_Envelope_Memory (Mem_Word : in out Unsigned_64) is
      Ignore : CuBit.Handles.IPC.Close_Result;
      pragma Unreferenced (Ignore);
   begin
      if ABI.Is_Handle_Word (Mem_Word) then
         Ignore := CuBit.Handles.IPC.Close_Word (Mem_Word);
         Mem_Word := ABI.No_Handle;
      end if;
   end Close_Envelope_Memory;

   procedure Close_Bootstrap (Words : in out Bootstrap_Words; Count : Natural) is
      Ignore : CuBit.Handles.IPC.Close_Result;
   begin
      for I in 1 .. Count loop
         if ABI.Is_Handle_Word (Words (Words'First + I - 1)) then
            Ignore := CuBit.Handles.IPC.Close_Word (Words (Words'First + I - 1));
            Words (Words'First + I - 1) := ABI.No_Handle;
         end if;
      end loop;
   end Close_Bootstrap;

   function Deliver_Bootstrap
     (Target          : Endpoint;
      Words           : in out Bootstrap_Words;
      Count           : Natural;
      Deadline_Ms     : Unsigned_64;
      Max_Batch       : Positive := ABI.Max_Message_Handles;
      Envelope_Mem    : Unsigned_64 := ABI.No_Handle;
      Envelope_Bytes  : Unsigned_64 := 0;
      Expect_Envelope : Boolean := False) return Boolean
   is
      package MO renames CuBit.Handles.Memory_Objects;
      Offset : Natural := 0;
      Step   : constant Positive := Positive'Min (Max_Batch, ABI.Max_Message_Handles);
      Batch  : Natural;
   begin
      if Expect_Envelope then
         declare
            Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
            Res : CuBit.Handles.IPC.Call_Result;
         begin
            Msg.tag.label := Bootstrap_ABI.Envelope_Label;
            Msg.tag.length := 1;
            Msg.words := [Envelope_Bytes, 0, 0, 0];
            if Envelope_Bytes > 0 and then ABI.Is_Handle_Word (Envelope_Mem) then
               Res := CuBit.Handles.IPC.Call_With
                 (Target   => Target,
                  Msg      => Msg,
                  Deadline => Deadline_Ms,
                  Handles  =>
                    [1 => CuBit.Handles.IPC.Copied
                       (MO.Copy (MO.From_Word (Envelope_Mem), Read_Only))],
                  Capacity => 0);
            else
               Res := CuBit.Handles.IPC.Call_With
                 (Target   => Target,
                  Msg      => Msg,
                  Deadline => Deadline_Ms,
                  Handles  => CuBit.Handles.IPC.Sent_Handles'(1 .. 0 => <>),
                  Capacity => 0);
            end if;
            if not Res.Answered
              or else (Envelope_Bytes > 0 and then not Res.Sent_Taken)
              or else Res.Tag.label /= Bootstrap_ABI.Envelope_Label
            then
               Close_Bootstrap (Words, Count);
               return False;
            end if;
         end;
      end if;
      if Count = 0 then
         return True;
      end if;
      while Offset < Count loop
         Batch := Natural'Min (Count - Offset, Step);
         declare
            Handles : CuBit.Handles.IPC.Sent_Handles (1 .. Batch);
            Msg     : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
            Res     : CuBit.Handles.IPC.Call_Result;
         begin
            for K in 1 .. Batch loop
               Handles (K) := CuBit.Handles.IPC.Moved_Word
                 (Words (Words'First + Offset + K - 1));
            end loop;
            Msg.tag.label := Bootstrap_ABI.Bootstrap_Label;
            Msg.tag.length := 2;
            Msg.words := [Unsigned_64 (Offset + 1), Unsigned_64 (Batch), 0, 0];
            Res := CuBit.Handles.IPC.Call_With
              (Target => Target, Msg => Msg, Deadline => Deadline_Ms,
               Handles => Handles, Capacity => 0);
            if Res.Sent_Taken then
               for K in 1 .. Batch loop
                  Words (Words'First + Offset + K - 1) := ABI.No_Handle;
               end loop;
            end if;
            if not Res.Answered or else not Res.Sent_Taken
              or else Res.Tag.label /= Bootstrap_ABI.Bootstrap_Label
            then
               Close_Bootstrap (Words, Count);
               return False;
            end if;
         end;
         Offset := Offset + Batch;
      end loop;
      return True;
   end Deliver_Bootstrap;

   function Interrupt_Word (Item : Interrupt) return Unsigned_64 is (K.Word (Item));

   function Derived_Word (Copy : Derivation; Expected : ABI.Kind) return Unsigned_64;
   function Derived_Word (Copy : Derivation; Expected : ABI.Kind) return Unsigned_64 is
      use type ABI.Kind;
      Res : Derive_Result;
   begin
      if Kind_Of (Copy) /= Expected then
         return ABI.No_Handle;
      end if;
      Res := Derive_Handle (Copy);
      return (if Res.Derived then Res.Word else ABI.No_Handle);
   end Derived_Word;

   function Derive (Copy : Derivation) return Endpoint is
     (K.To_Endpoint (Derived_Word (Copy, ABI.Endpoint)));
   function Derive (Copy : Derivation) return Notification is
     (K.To_Notification (Derived_Word (Copy, ABI.Notification)));
   function Derive (Copy : Derivation) return Device_Memory is
     (K.To_Device_Memory (Derived_Word (Copy, ABI.Device_Memory)));
   function Derive (Copy : Derivation) return IO_Ports is
     (K.To_IO_Ports (Derived_Word (Copy, ABI.IO_Ports)));
   function Derive (Copy : Derivation) return Interrupt is
     (K.To_Interrupt (Derived_Word (Copy, ABI.Interrupt)));
   function Derive (Copy : Derivation) return Scheduling is
     (K.To_Scheduling (Derived_Word (Copy, ABI.Scheduling)));
   function Derive (Copy : Derivation) return Process is
     (K.To_Process (Derived_Word (Copy, ABI.Process)));

   function Table_Word (Item : Foreign_Handle) return Unsigned_64 is (K.Word (Item));

   function Resume
     (Target          : Process_ID;
      Authority       : Process;
      Max_Frames, CPU_Quota : Unsigned_64;
      Publications    : Unsigned_64 := System_Publications.No_Publications;
      Expect_Envelope : Boolean := False;
      Owned_Execute   : Boolean := False) return Boolean
   is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := ABI.Resume_Process_Label;
      Msg.tag.length := 4;
      Msg.words :=
        [CuBit.Process_IDs.To_Word (Target),
         Max_Frames,
         CPU_Quota,
         Publications
           or (if Expect_Envelope then ABI.Resume_Envelope_Bit else 0)
           or (if Owned_Execute then ABI.Resume_Owned_Execute_Bit else 0)];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = ABI.Resume_Process_Label
        and then Msg.words (0) = 0;
   end Resume;

   function Kill (Target : Process_ID; Authority : Process) return Boolean is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := ABI.Kill_Process_Label;
      Msg.tag.length := 1;
      Msg.words := [CuBit.Process_IDs.To_Word (Target), 0, 0, 0];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = ABI.Kill_Process_Label
        and then Msg.words (0) = 0;
   end Kill;

   Cached_Self_Word : Unsigned_64 := Capability_ABI.No_Handle with Atomic;

   procedure Use_Self_Process (Authority : Process) is
   begin
      if Valid (Authority) then
         Cached_Self_Word := K.Word (Authority);
         CuBit.Handles.IPC.Use_Self_Process (Cached_Self_Word);
         CuBit.Handles.Notifications.Use_Self_Process (Authority);
         CuBit.Handles.Memory_Objects.Use_Self_Process (Authority);
      end if;
   end Use_Self_Process;

   function Self_Process_Word return Unsigned_64 is
   begin
      if not Capability_ABI.Is_Handle_Word (Cached_Self_Word) then
         Cached_Self_Word := CuBit.Startup_State.Self_Process;
      end if;
      return Cached_Self_Word;
   end Self_Process_Word;

   function Send_Control
     (Target : Process_ID; Kind : Unsigned_64; Authority : Process) return Unsigned_64
   is
      Auth_Word : Unsigned_64 := K.Word (Authority);
      Msg       : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Status    : Unsigned_64;
   begin
      if not Capability_ABI.Is_Handle_Word (Auth_Word) then
         Auth_Word := Self_Process_Word;
      end if;
      if not Capability_ABI.Is_Handle_Word (Auth_Word) then
         return Unsigned_64'Last;
      end if;
      Msg.tag.label := Unsigned_32 (Process_Event_ABI.Send_Control_Label);
      Msg.tag.length := 4;
      Msg.words := [CuBit.Process_IDs.To_Word (Target), Kind, 0, 0];
      Status := K.Call (K.Call_Endpoint, Auth_Word, Address_Word (Msg'Address),
                        0, CuBit.Messages.Wait_Forever);
      if Status = 0 or else Status = Unsigned_64'Last or else Msg.tag.length /= 4 then
         return Unsigned_64'Last;
      end if;
      case Process_Event_ABI.To_Outcome (Msg.words (0)) is
         when Process_Event_ABI.Ok   => return 0;
         when Process_Event_ABI.Busy => return Busy_Word;
         when others                 => return Unsigned_64'Last;
      end case;
   end Send_Control;

   procedure Take_Control
     (Kind   : out Unsigned_64;
      Sender : out Process_ID;
      Found  : out Boolean)
   is
      Self_Word : constant Unsigned_64 := Self_Process_Word;
      Msg       : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Status    : Unsigned_64;
   begin
      Kind := 0;
      Sender := CuBit.Process_IDs.No_Process;
      Found := False;
      if not Capability_ABI.Is_Handle_Word (Self_Word) then
         return;
      end if;
      Msg.tag.label := Unsigned_32 (Process_Event_ABI.Take_Control_Label);
      Msg.tag.length := 0;
      Status := K.Call (K.Call_Endpoint, Self_Word, Address_Word (Msg'Address),
                        0, CuBit.Messages.Wait_Forever);
      if Status /= 0 and then Status /= Unsigned_64'Last
        and then Msg.tag.length = 4 and then Msg.words (0) = 1
      then
         Kind := Msg.words (1);
         Sender := CuBit.Process_IDs.From_Word (Msg.words (2));
         Found := True;
      end if;
   end Take_Control;

   procedure Take_Next_Report
     (Label          : out Unsigned_32;
      Length         : out Unsigned_8;
      W0, W1, W2, W3 : out Unsigned_64;
      Found          : out Boolean)
   is
      Self_Word : constant Unsigned_64 := Self_Process_Word;
      Msg       : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Status    : Unsigned_64;
   begin
      Label := 0;
      Length := 0;
      W0 := 0; W1 := 0; W2 := 0; W3 := 0;
      Found := False;
      if not Capability_ABI.Is_Handle_Word (Self_Word) then
         return;
      end if;
      Msg.tag.label := Unsigned_32 (Process_Event_ABI.Take_Next_Report_Label);
      Msg.tag.length := 0;
      Status := K.Call (K.Call_Endpoint, Self_Word, Address_Word (Msg'Address),
                        0, CuBit.Messages.Wait_Forever);
      if Status /= 0 and then Status /= Unsigned_64'Last
        and then Msg.tag.label /= 0 and then Msg.tag.length > 0
      then
         Label := Msg.tag.label;
         Length := Msg.tag.length;
         W0 := Msg.words (0);
         W1 := Msg.words (1);
         W2 := Msg.words (2);
         W3 := Msg.words (3);
         Found := True;
      end if;
   end Take_Next_Report;

   function Bind_Process_Notification (Label, Waker_Word : Unsigned_64) return Boolean;
   function Bind_Process_Notification (Label, Waker_Word : Unsigned_64) return Boolean is
      Self_Word : constant Unsigned_64 := Self_Process_Word;
      Msg       : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Status    : Unsigned_64;
   begin
      if not Capability_ABI.Is_Handle_Word (Self_Word) then
         return False;
      end if;
      Msg.tag.label := Unsigned_32 (Label);
      Msg.tag.length := 4;
      Msg.words := [Waker_Word, 0, 0, 0];
      Status := K.Call (K.Call_Endpoint, Self_Word, Address_Word (Msg'Address),
                        0, CuBit.Messages.Wait_Forever);
      return Status /= 0 and then Status /= Unsigned_64'Last
        and then Msg.tag.length = 4
        and then Msg.words (0) = Process_Event_ABI.Outcome_Word (Process_Event_ABI.Ok);
   end Bind_Process_Notification;

   function Bind_Control_Notification (Waker_Word : Unsigned_64) return Boolean is
     (Bind_Process_Notification (Process_Event_ABI.Bind_Control_Notification_Label, Waker_Word));

   function Bind_Reports_Notification (Waker_Word : Unsigned_64) return Boolean is
     (Bind_Process_Notification (Process_Event_ABI.Bind_Reports_Notification_Label, Waker_Word));

   Notice_Lock          : aliased CuBit.Futex_Locks.Word := 0;
   Notice_Service       : Endpoint := No_Endpoint;
   Notice_Waitable      : CuBit.Handles.Notifications.Waitable :=
     CuBit.Handles.Notifications.No_Waitable;
   Notice_Wake_Bound    : Boolean := False;
   Notice_Binding       : Boolean := False;
   Notice_Drain_Pending : Boolean := False;
   Notice_Deferred      : Boolean := False;

   procedure Lock_Notice_State;
   procedure Lock_Notice_State is
   begin
      CuBit.Futex_Locks.Lock_Word (Notice_Lock'Address);
   end Lock_Notice_State;

   procedure Unlock_Notice_State;
   procedure Unlock_Notice_State is
   begin
      CuBit.Futex_Locks.Unlock_Word (Notice_Lock'Address);
   end Unlock_Notice_State;

   procedure Resolve_Notice_Service_Locked;
   procedure Resolve_Notice_Service_Locked is
   begin
      if not Valid (Notice_Service) then
         declare
            Found : Unsigned_64 :=
              CuBit.Startup_State.Granted ("launch", ST.Endpoint);
         begin
            if not Capability_ABI.Is_Handle_Word (Found) then
               Found := CuBit.Startup_State.Granted ("process-manager", ST.Endpoint);
            end if;
            if Capability_ABI.Is_Handle_Word (Found) then
               Notice_Service := K.To_Endpoint (Found);
            end if;
         end;
      end if;
   end Resolve_Notice_Service_Locked;

   procedure Bind_Launch_Notices (Service : Endpoint; With_Wake : Boolean := False) is
      package N renames CuBit.Handles.Notifications;
      package LH renames CuBit.Launch_Handles;
      use type N.ABI.Outcome;
      Should_Bind    : Boolean := False;
      Local_Waitable : N.Waitable := N.No_Waitable;
   begin
      if not Valid (Service) then
         return;
      end if;
      Lock_Notice_State;
      Notice_Service := Service;
      Notice_Drain_Pending := True;
      if With_Wake and then not Notice_Wake_Bound and then not Notice_Binding then
         Notice_Binding := True;
         Should_Bind := True;
         Local_Waitable := Notice_Waitable;
      end if;
      Unlock_Notice_State;

      if Should_Bind then
         declare
            Self_P       : constant Process := K.To_Process (Self_Process_Word);
            Waker        : N.Waker := N.No_Waker;
            Msg          : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
            Res          : CuBit.Handles.IPC.Call_Result;
            Bound_OK     : Boolean := False;
            Created_Here : Boolean := False;
            OK           : Boolean;
            pragma Unreferenced (OK);
         begin
            if Valid (Self_P) then
               if not N.Valid (Local_Waitable) then
                  if N.Create (Self_P, Local_Waitable) = N.ABI.Ok then
                     Created_Here := True;
                  end if;
               end if;
               if N.Valid (Local_Waitable)
                 and then N.Bind_Leaf_To_Thread (Local_Waitable, N.Notice_Root_Badge) = N.ABI.Ok
                 and then N.Mint_Waker (Local_Waitable, 1, Grant => False, Result => Waker) = N.ABI.Ok
               then
                  Msg.tag := (label => LH.Bind_Notice_Wake_Op, length => 0, protocol => 0,
                              ipc => CuBit.Messages.No_IPC_Flags, reserved => 0);
                  Res := CuBit.Handles.IPC.Call_With
                    (Service, Msg, CuBit.Messages.Deadline_After (2_000),
                     [CuBit.Handles.IPC.Moved (Waker)], 0);
                  if Res.Tag.label = CuBit.Kernel_ABI.Reply_OK then
                     Bound_OK := True;
                  elsif not Res.Sent_Taken then
                     OK := N.Close (Waker);
                  end if;
               elsif N.Valid (Waker) then
                  OK := N.Close (Waker);
               end if;
            end if;

            Lock_Notice_State;
            if Bound_OK then
               Notice_Waitable := Local_Waitable;
               Notice_Wake_Bound := True;
            elsif Created_Here and then N.Valid (Local_Waitable) then
               OK := N.Close (Local_Waitable);
            end if;
            Notice_Binding := False;
            Unlock_Notice_State;
         end;
      end if;
   end Bind_Launch_Notices;

   function Has_Launch_Notices return Boolean is
      Result : Boolean;
   begin
      Lock_Notice_State;
      Resolve_Notice_Service_Locked;
      Result := Valid (Notice_Service);
      Unlock_Notice_State;
      return Result;
   end Has_Launch_Notices;

   function Launch_Notice_Wake_Bound return Boolean is
      Result : Boolean;
   begin
      Lock_Notice_State;
      Result := Notice_Wake_Bound;
      Unlock_Notice_State;
      return Result;
   end Launch_Notice_Wake_Bound;

   function Launch_Notice_Drain_Pending return Boolean is
      Result : Boolean;
   begin
      Lock_Notice_State;
      Result := Notice_Drain_Pending;
      Unlock_Notice_State;
      return Result;
   end Launch_Notice_Drain_Pending;

   procedure Defer_Launch_Notices (Defer : Boolean) is
   begin
      Lock_Notice_State;
      Notice_Deferred := Defer;
      Unlock_Notice_State;
   end Defer_Launch_Notices;

   function Launch_Notices_Deferred return Boolean is
      Result : Boolean;
   begin
      Lock_Notice_State;
      Result := Notice_Deferred;
      Unlock_Notice_State;
      return Result;
   end Launch_Notices_Deferred;

   procedure Take_Exit_Notice
     (Label           : out Unsigned_32;
      Length          : out Unsigned_8;
      Tag             : out Unsigned_64;
      W0, W1, W2      : out Unsigned_64;
      Found           : out Boolean;
      From_Wake_Badge : Boolean := False)
   is
      package N renames CuBit.Handles.Notifications;
      package LH renames CuBit.Launch_Handles;
      Msg                : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Reply              : CuBit.Messages.MessageTag;
      Bits               : Unsigned_64;
      Service_Copy       : Endpoint;
      Waitable_Copy      : N.Waitable;
      Wake_Bound_Copy    : Boolean;
      Drain_Pending_Copy : Boolean;
   begin
      Label := 0; Length := 0; Tag := 0; W0 := 0; W1 := 0; W2 := 0;
      Found := False;
      Lock_Notice_State;
      Resolve_Notice_Service_Locked;
      Service_Copy       := Notice_Service;
      Waitable_Copy      := Notice_Waitable;
      Wake_Bound_Copy    := Notice_Wake_Bound;
      Drain_Pending_Copy := Notice_Drain_Pending;
      Unlock_Notice_State;

      if not Valid (Service_Copy) then
         return;
      end if;
      if Wake_Bound_Copy and then N.Valid (Waitable_Copy) then
         if From_Wake_Badge then
            --  Drain the leaf notification so future signals re-ring, then fetch.
            declare
               Drained : constant Unsigned_64 := N.Wait (Waitable_Copy, N.Now);
               pragma Unreferenced (Drained);
            begin
               null;
            end;
         elsif not Drain_Pending_Copy then
            Bits := N.Wait (Waitable_Copy, N.Now);
            if Bits = 0 then
               return;
            end if;
         end if;
      end if;
      Msg.tag := (label => LH.Take_Exit_Notice_Op, length => 0, protocol => 0,
                  ipc => CuBit.Messages.No_IPC_Flags, reserved => 0);
      Reply := CuBit.Handles.IPC.Call
        (Service_Copy, Msg, CuBit.Messages.Deadline_After (2_000));
      Lock_Notice_State;
      if Reply.label = CuBit.Kernel_ABI.Reply_OK and then Msg.words (0) = 1 then
         Label := LH.Exit_Notice_Label;
         Length := 3;
         Tag := LH.Notice_Tag;
         W0 := Msg.words (1);
         W1 := Msg.words (2);
         W2 := Msg.words (3);
         Found := True;
         Notice_Drain_Pending := True;
      else
         Notice_Drain_Pending := False;
      end if;
      Unlock_Notice_State;
   end Take_Exit_Notice;

   function Allocate_DMA_Call
     (Authority : Process; Req_Addr : Unsigned_64) return Unsigned_64;
   function Allocate_DMA_Call
     (Authority : Process; Req_Addr : Unsigned_64) return Unsigned_64
   is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := ABI.Allocate_DMA_Label;
      Msg.tag.length := 1;
      Msg.words := [Req_Addr, 0, 0, 0];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= ABI.Allocate_DMA_Label
      then
         return Unsigned_64'Last;
      end if;
      return Msg.words (0);
   end Allocate_DMA_Call;

   function Allocate_DMA
     (Target : Process_ID; Authority : Process;
      Order, Virtual, Mode, Ceiling : Unsigned_64) return Unsigned_64
   is
      Req : aliased constant ABI.DMA_Request :=
        [ABI.DMA_Target       => CuBit.Process_IDs.To_Word (Target),
         ABI.DMA_Order        => Order,
         ABI.DMA_Virtual      => Virtual,
         ABI.DMA_Mode         => Mode,
         ABI.DMA_Ceiling      => Ceiling,
         ABI.DMA_Config_Ports => 0];
   begin
      return Allocate_DMA_Call (Authority, Address_Word (Req'Address));
   end Allocate_DMA;

   function Allocate_Device_DMA
     (Target : Process_ID; Authority : Process;
      Order, Virtual, Mode, Ceiling : Unsigned_64;
      Requester : Unsigned_16; Config : IO_Ports) return Unsigned_64
   is
      Req : aliased constant ABI.DMA_Request :=
        [ABI.DMA_Target       => CuBit.Process_IDs.To_Word (Target),
         ABI.DMA_Order        => Order,
         ABI.DMA_Virtual      => Virtual,
         ABI.DMA_Mode         => DMA_Allocation_ABI.Device_Mode (Mode, Requester),
         ABI.DMA_Ceiling      => Ceiling,
         ABI.DMA_Config_Ports => K.Word (Config)];
   begin
      return Allocate_DMA_Call (Authority, Address_Word (Req'Address));
   end Allocate_Device_DMA;

   function Release_Quiesced_DMA
     (Target : Process_ID; Authority : Process) return Unsigned_64
   is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := ABI.Release_Quiesced_DMA_Label;
      Msg.tag.length := 1;
      Msg.words := [CuBit.Process_IDs.To_Word (Target), 0, 0, 0];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= ABI.Release_Quiesced_DMA_Label
      then
         return Unsigned_64'Last;
      end if;
      return Msg.words (0);
   end Release_Quiesced_DMA;

   function Map_Into
     (Target : Process_ID; Authority : Process; Region : Device_Memory;
      Source, Virtual, Pages, Kind : Unsigned_64) return Boolean
   is
      Req : aliased constant ABI.Map_Into_Request :=
        [ABI.Map_Target     => CuBit.Process_IDs.To_Word (Target),
         ABI.Map_Source     => Source,
         ABI.Map_Virtual    => Virtual,
         ABI.Map_Pages      => Pages,
         ABI.Map_Kind       => Kind,
         ABI.Map_Device_Mem => K.Word (Region)];
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := ABI.Map_Into_Label;
      Msg.tag.length := 1;
      Msg.words := [Address_Word (Req'Address), 0, 0, 0];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = ABI.Map_Into_Label
        and then Msg.words (0) = 0;
   end Map_Into;

   function Process_List
     (Authority : Process_Listing; Buffer : System.Address; Bytes : Unsigned_64)
      return Unsigned_64
   is
      package PL renames Process_List_ABI;
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := PL.Operation'Enum_Rep (PL.List);
      Msg.tag.length := PL.Request_Words;
      Msg.words (PL.Destination_Word) := Address_Word (Buffer);
      Msg.words (PL.Capacity_Word) := Bytes;
      --  The one Call: the kernel resolves the handle, writes the entries
      --  into Buffer and answers in Msg.
      Result := K.Call (K.Call_Endpoint, K.Word (Authority), Address_Word (Msg'Address),
                        0, CuBit.Messages.Wait_Forever);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= PL.Operation'Enum_Rep (PL.List)
        or else Msg.tag.length /= PL.Reply_Words
        or else Msg.words (PL.Outcome_Word) /= PL.Outcome_Word_Of (PL.Listed)
      then
         return Unsigned_64'Last;
      end if;
      return Msg.words (PL.Count_Word);
   end Process_List;

   function Allocate_Vectors
     (Owner : Process_ID; Control : Process; Count, CPU : Unsigned_64;
      Authority : Interrupt) return Vector_Block
   is
      package IB renames Interrupt_Binding_ABI;
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      if Count > Unsigned_64 (Unsigned_32'Last)
        or else CPU > Unsigned_64 (Unsigned_32'Last)
      then
         return (Allocated => False, Why => ABI.Invalid_Argument);
      end if;
      Msg.tag.label := IB.Allocate_Vectors_Label;
      Msg.tag.length := 3;
      Msg.words :=
        [CuBit.Process_IDs.To_Word (Owner),
         (Count and 16#FFFF_FFFF#) or Shift_Left (CPU, 32),
         K.Word (Control),
         0];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= IB.Allocate_Vectors_Label
      then
         return (Allocated => False, Why => ABI.Not_Permitted);
      end if;
      if Msg.words (0) /= 0 then
         return (Allocated => False, Why => K.Refusal_Of (Msg.words (0)));
      end if;
      return (Allocated  => True,
              Allocation => Msg.words (1),
              Owner      => K.To_Interrupt (Msg.words (2)));
   end Allocate_Vectors;

   function Release_Vectors (First : Unsigned_64; Authority : Interrupt) return Boolean is
      package IB renames Interrupt_Binding_ABI;
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := IB.Release_Vectors_Label;
      Msg.tag.length := 1;
      Msg.words := [First, 0, 0, 0];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = IB.Release_Vectors_Label
        and then Msg.words (0) = 0;
   end Release_Vectors;

   function Read_Vector (Vector, Field : Unsigned_64; Authority : Interrupt)
     return Unsigned_64
   is
      package IB renames Interrupt_Binding_ABI;
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := IB.Read_Vector_Label;
      Msg.tag.length := 2;
      Msg.words := [Vector, Field, 0, 0];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= IB.Read_Vector_Label
      then
         return Unsigned_64'Last;
      end if;
      return Msg.words (0);
   end Read_Vector;

   function Bind_MSI_Device
     (Head, Count : Unsigned_64; Requester_ID : Unsigned_16; CPU : Unsigned_64;
      Authority : Interrupt) return MSI_Device_Binding
   is
      package IB renames Interrupt_Binding_ABI;
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := IB.Bind_MSI_Device_Label;
      Msg.tag.length := 4;
      Msg.words := [Head, Count, Unsigned_64 (Requester_ID), CPU];
      Result := K.Call_Registers (K.Word (Authority), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= IB.Bind_MSI_Device_Label
        or else Msg.words (0) /= 0
      then
         return (others => <>);
      end if;
      return (Bound        => True,
              Needs_Custom => Msg.words (3) /= 0,
              Doorbell     => Msg.words (1),
              Event_Base   => Unsigned_32 (Msg.words (2) and 16#FFFF_FFFF#));
   end Bind_MSI_Device;

   procedure Probe_Request (Text : String) is
      Self_Word : constant Unsigned_64 := Self_Process_Word;
      Msg       : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Ignore    : Unsigned_64;
   begin
      if not ABI.Is_Handle_Word (Self_Word) or else Text'Length = 0 then
         return;
      end if;
      Msg.tag.label := ABI.Probe_Request_Label;
      Msg.tag.length := 2;
      Msg.words := [Address_Word (Text'Address), Unsigned_64 (Text'Length), 0, 0];
      Ignore := K.Call_Registers (Self_Word, Msg'Address);
   end Probe_Request;

end CuBit.Handles.Control;
