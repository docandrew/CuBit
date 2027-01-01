------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CuBit.Libc_Channels - IPC revision 2 implementation over CAP_MEMORY,
--  CAP_NOTIFICATION, and CAP_ENDPOINT with synchronous handle transfer.
------------------------------------------------------------------------------
pragma Ada_2022;
with Capability_ABI;
with Endpoint_ABI;
with Memory_Object_ABI;
with Notification_ABI;
with Readiness_Publication;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Kernel_ABI; use CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Channel_Rings;
with CuBit.Hardware_Random;
with CuBit.Launcher_Endpoints;
with CuBit.Libc_ABI;
with CuBit.Libc_Imports; use CuBit.Libc_Imports;
with CuBit.Libc_Process;
with CuBit.Libc_Startup;
with CuBit.Published_Clock;
with CuBit.Startup_Tables;

package body CuBit.Libc_Channels is

   package CR renames CuBit.Channel_Rings;
   package LE renames CuBit.Launcher_Endpoints;
   package CA renames Capability_ABI;
   package EA renames Endpoint_ABI;
   package MA renames Memory_Object_ABI;
   package NA renames Notification_ABI;

   use type System.Address;
   use type CR.Count;
   use type CR.Index;
   use type Interfaces.C.int;
   use type Interfaces.C.size_t;
   use type Interfaces.C.unsigned;

   ---------------------------------------------------------------------------
   --  Results (<cubit/channels.h> cubit_channel_status).
   ---------------------------------------------------------------------------
   OK            : constant int := 0;
   Ended_R       : constant int := -1;
   No_Memory     : constant int := -2;
   Refused_R     : constant int := -3;
   Timed_Out_R   : constant int := -4;
   No_Launcher   : constant int := -5;
   Not_Here      : constant int := -6;
   Invalid       : constant int := -7;
   Interrupted_R : constant int := -8;

   Readable_Event : constant Interfaces.C.unsigned := 1;
   Writable_Event : constant Interfaces.C.unsigned := 2;
   Met_Event      : constant Interfaces.C.unsigned := 4;

   --  Distinct monotonic time units so millisecond and microsecond deadlines
   --  cannot be mixed at compile time.
   type Monotonic_Ms is new Unsigned_64;
   type Monotonic_Us is new Unsigned_64;

   Forever_Ms : constant Monotonic_Ms := Monotonic_Ms (Forever);
   Now_Ms_Val : constant Monotonic_Ms := 0;
   Forever_Us : constant Monotonic_Us := Monotonic_Us (Forever);
   Now_Us_Val : constant Monotonic_Us := 0;

   Reply_Timeout : constant Unsigned_32 := 16#FFFF_0001#;

   --  Typed capability rights for handle transfers (a two-way Call_Endpoint
   --  needs Right_Read + Right_Write; copying only Right_Write is rejected
   --  by the kernel).
   type Cap_Rights is new Unsigned_64;
   Read_Only_Memory_Rights : constant Cap_Rights := Cap_Rights (CA.Right_Read);
   Wake_Only_Rights        : constant Cap_Rights := Cap_Rights (CA.Right_Write);
   Two_Way_Endpoint_Rights : constant Cap_Rights :=
     Cap_Rights (CA.Right_Read + CA.Right_Write);

   ---------------------------------------------------------------------------
   --  Ring geometry: 1 header page + 64 data pages (256 KiB ring).
   ---------------------------------------------------------------------------
   Page_Bytes : constant := 4_096;
   Ring_Pages : constant := 64;
   Ring_Size  : constant CR.Ring_Size := Ring_Pages * Page_Bytes;
   Half_Pages : constant := 1 + Ring_Pages;

   --  Header page word offsets (owner-written only).
   Off_Produced  : constant Storage_Offset := 0;
   Off_Consumed  : constant Storage_Offset := 4;
   Off_Closed    : constant Storage_Offset := 8;
   Off_Wait_Mask : constant Storage_Offset := 12;
   Off_Data      : constant Storage_Offset := Page_Bytes;

   Wait_Slice_Ms           : constant Unsigned_64 := 200;
   Alive_Probe_Interval_Ms : constant Unsigned_64 := 50;

   ---------------------------------------------------------------------------
   --  Imports & atomics.
   ---------------------------------------------------------------------------
   function Calloc (Count, Size : size_t) return System.Address
   with Import, Convention => C, External_Name => "calloc";
   procedure Free (Memory : System.Address)
   with Import, Convention => C, External_Name => "free";
   procedure Memcpy (Target, Source : System.Address; Count : size_t)
   with Import, Convention => C, External_Name => "memcpy";
   function Mint_Poll_Waker return Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_mint_poll_waker";
   procedure Net_Wait (Sequence : int; Deadline : Interfaces.C.unsigned_long; Sockets : Unsigned_64)
   with Import, Convention => C, External_Name => "__cubit_net_wait";
   function Readiness_Sequence return int
   with Import, Convention => C, External_Name => "__cubit_readiness_seq";

   type Thread_Start is access function (Argument : System.Address)
     return System.Address with Convention => C;
   function Pthread_Attr_Init (Attributes : System.Address) return int
   with Import, Convention => C, External_Name => "pthread_attr_init";
   function Pthread_Attr_Set_Detach_State (Attributes : System.Address; State : int)
     return int
   with Import, Convention => C, External_Name => "pthread_attr_setdetachstate";
   function Pthread_Attr_Set_Stack_Size (Attributes : System.Address; Size : size_t)
     return int
   with Import, Convention => C, External_Name => "pthread_attr_setstacksize";
   function Pthread_Create (Thread, Attributes : System.Address; Start : Thread_Start;
                            Argument : System.Address) return int
   with Import, Convention => C, External_Name => "pthread_create";
   function Pthread_Attr_Destroy (Attributes : System.Address) return int
   with Import, Convention => C, External_Name => "pthread_attr_destroy";
   Pthread_Attribute_Bytes : constant := 64;
   PTHREAD_CREATE_DETACHED : constant int := 1;
   Service_Stack_Bytes     : constant := 64 * 1_024;

   Acquire_Order : constant int := 2;
   Release_Order : constant int := 3;
   Seq_Cst       : constant int := 5;
   function Load_32 (Where : System.Address; Order : int) return Unsigned_32
   with Import, Convention => Intrinsic, External_Name => "__atomic_load_4";
   procedure Store_32 (Where : System.Address; Value : Unsigned_32; Order : int)
   with Import, Convention => Intrinsic, External_Name => "__atomic_store_4";
   function Exchange_32 (Where : System.Address; Value : Unsigned_32; Order : int)
     return Unsigned_32
   with Import, Convention => Intrinsic, External_Name => "__atomic_exchange_4";
   procedure Fence (Order : int)
   with Import, Convention => Intrinsic, External_Name => "__atomic_thread_fence";

   procedure Start_Dispatcher
   with Import, Convention => C, External_Name => "__cubit_start_dispatcher";

   function Address_Of (W : Unsigned_64) return System.Address is
     (To_Address (Integer_Address (W)));
   function Word_Of (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (To_Integer (A)));

   function Self_Identity return Unsigned_64;
   function Self_Identity return Unsigned_64 is
      Own : Unsigned_64
        with Import, Volatile, Atomic,
             Address => To_Address (Readiness_Publication.Identity_Address);
   begin
      return Own;
   end Self_Identity;

   function Self_Process_Handle return Unsigned_64 is
     (CuBit.Libc_Startup.Granted
        (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process));

   function Launcher_Handle return Unsigned_64 is
     (CuBit.Libc_Startup.Granted ("launcher", CuBit.Startup_Tables.Endpoint));

   function Launch_Service_Handle return Unsigned_64 is
     (CuBit.Libc_Startup.Granted ("launch", CuBit.Startup_Tables.Endpoint));

   function Now_Clock_Ms return Monotonic_Ms is
     (Monotonic_Ms (CuBit.Published_Clock.Milliseconds));

   function Now_Clock_Us return Monotonic_Us is
     (Monotonic_Us (CuBit.Published_Clock.Microseconds_Now));

   function Now return Unsigned_64 is (Unsigned_64 (Now_Clock_Ms));

   function Deadline_To_Us (Deadline_Ms : Monotonic_Ms) return Monotonic_Us;
   function Deadline_To_Us (Deadline_Ms : Monotonic_Ms) return Monotonic_Us is
      Curr_Ms, Delta_Ms : Monotonic_Ms;
      Curr_Us : Monotonic_Us;
   begin
      if Deadline_Ms = Forever_Ms then
         return Forever_Us;
      elsif Deadline_Ms = Now_Ms_Val then
         return Now_Us_Val;
      end if;
      Curr_Ms := Now_Clock_Ms;
      if Deadline_Ms <= Curr_Ms then
         return Now_Us_Val;
      end if;
      Curr_Us := Now_Clock_Us;
      Delta_Ms := Deadline_Ms - Curr_Ms;
      if Unsigned_64 (Delta_Ms) > (Unsigned_64 (Forever_Us) - 1 - Unsigned_64 (Curr_Us)) / 1_000 then
         return Forever_Us;
      end if;
      return Curr_Us + Monotonic_Us (Unsigned_64 (Delta_Ms) * 1_000);
   end Deadline_To_Us;

   procedure Close_If_Valid (H : in out Unsigned_64);
   procedure Close_If_Valid (H : in out Unsigned_64) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if H /= 0 then
         Ignore := CuBit.Kernel_Calls.Call (Close_Handle, H);
         H := 0;
      end if;
   end Close_If_Valid;

   ---------------------------------------------------------------------------
   --  Kernel object helpers (CAP_MEMORY, CAP_NOTIFICATION, CAP_ENDPOINT).
   ---------------------------------------------------------------------------
   function Create_Memory
     (Pages : Unsigned_64; Writable : Boolean; Grant : Boolean) return Unsigned_64;
   function Create_Memory
     (Pages : Unsigned_64; Writable : Boolean; Grant : Boolean) return Unsigned_64
   is
      Self_P : constant Unsigned_64 := Self_Process_Handle;
      Rights : Unsigned_64 := MA.Right_Read;
      M : aliased Message := (others => <>);
      Tag : Unsigned_64;
   begin
      if Self_P = 0 then
         return 0;
      end if;
      if Writable then
         Rights := Rights + MA.Right_Write;
      end if;
      if Grant then
         Rights := Rights + MA.Right_Grant;
      end if;
      M := (Label => Unsigned_32 (MA.Create_Label),
            Length => Unsigned_8 (MA.Create_Words),
            Words => [Pages, Rights, 0, 0], others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Self_P, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed
        or else Natural (M.Length) /= MA.Reply_Words
        or else M.Words (MA.Outcome_Word) /= MA.Outcome_Word_Of (MA.Done)
      then
         return 0;
      end if;
      return M.Words (MA.Value_Word);
   end Create_Memory;

   function Wrap_Owned_Memory
     (Base : System.Address; Pages : Unsigned_64; Writable : Boolean; Grant : Boolean)
      return Unsigned_64;
   function Wrap_Owned_Memory
     (Base : System.Address; Pages : Unsigned_64; Writable : Boolean; Grant : Boolean)
      return Unsigned_64
   is
      Self_P : constant Unsigned_64 := Self_Process_Handle;
      Rights : Unsigned_64 := MA.Right_Read;
      M : aliased Message := (others => <>);
      Tag : Unsigned_64;
   begin
      if Self_P = 0 or else Base = System.Null_Address or else Pages = 0 then
         return 0;
      end if;
      if Writable then
         Rights := Rights + MA.Right_Write;
      end if;
      if Grant then
         Rights := Rights + MA.Right_Grant;
      end if;
      M := (Label => Unsigned_32 (MA.Wrap_Owned_Label),
            Length => Unsigned_8 (MA.Create_Words),
            Words => [Pages, Rights, Word_Of (Base), 0], others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Self_P, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed
        or else Natural (M.Length) /= MA.Reply_Words
        or else M.Words (MA.Outcome_Word) /= MA.Outcome_Word_Of (MA.Done)
      then
         return 0;
      end if;
      return M.Words (MA.Value_Word);
   end Wrap_Owned_Memory;

   function Map_Memory (Handle : Unsigned_64; Writable : Boolean) return System.Address;
   function Map_Memory (Handle : Unsigned_64; Writable : Boolean) return System.Address is
      M : aliased Message :=
        (Label => Unsigned_32 (MA.Map_Label),
         Length => Unsigned_8 (MA.Map_Words),
         Words => [(if Writable then MA.Map_Read_Write else MA.Map_Read), 0, 0, 0],
         others => <>);
      Tag : Unsigned_64;
   begin
      if Handle = 0 then
         return System.Null_Address;
      end if;
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Handle, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed
        or else Natural (M.Length) /= MA.Reply_Words
        or else M.Words (MA.Outcome_Word) /= MA.Outcome_Word_Of (MA.Done)
        or else M.Words (MA.Value_Word) = 0
      then
         return System.Null_Address;
      end if;
      return Address_Of (M.Words (MA.Value_Word));
   end Map_Memory;

   procedure Unmap_Memory (Handle : Unsigned_64);
   procedure Unmap_Memory (Handle : Unsigned_64) is
      M : aliased Message :=
        (Label => Unsigned_32 (MA.Unmap_Label),
         Length => Unsigned_8 (MA.Unmap_Words), others => <>);
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Handle /= 0 then
         Ignore := CuBit.Kernel_Calls.Call
           (Call_Endpoint, Handle, Word_Of (M'Address), 0, Forever);
      end if;
   end Unmap_Memory;

   procedure Adopt_Memory (Handle : Unsigned_64);
   procedure Adopt_Memory (Handle : Unsigned_64) is
      M : aliased Message :=
        (Label => Unsigned_32 (MA.Adopt_Label),
         Length => Unsigned_8 (MA.Adopt_Words), others => <>);
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Handle /= 0 then
         Ignore := CuBit.Kernel_Calls.Call
           (Call_Endpoint, Handle, Word_Of (M'Address), 0, Forever);
      end if;
   end Adopt_Memory;

   function Memory_Page_Count (Handle : Unsigned_64) return Unsigned_64;
   function Memory_Page_Count (Handle : Unsigned_64) return Unsigned_64 is
      M : aliased Message :=
        (Label => Unsigned_32 (MA.Describe_Label),
         Length => Unsigned_8 (MA.Describe_Words),
         Words => [MA.Handle_View, 0, 0, 0], others => <>);
      Tag : Unsigned_64;
   begin
      if Handle = 0 then
         return 0;
      end if;
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Handle, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed
        or else Natural (M.Length) /= MA.Reply_Words
        or else M.Words (MA.Outcome_Word) /= MA.Outcome_Word_Of (MA.Done)
      then
         return 0;
      end if;
      return M.Words (MA.Value_Word) and 16#FFFF_FFFF#;
   end Memory_Page_Count;

   function Memory_Has_Writer (Handle : Unsigned_64) return Boolean;
   function Memory_Has_Writer (Handle : Unsigned_64) return Boolean is
      M : aliased Message :=
        (Label => Unsigned_32 (MA.Describe_Label),
         Length => Unsigned_8 (MA.Describe_Words),
         Words => [MA.Counts_View, 0, 0, 0], others => <>);
      Tag : Unsigned_64;
   begin
      if Handle = 0 then
         return False;
      end if;
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Handle, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed
        or else Natural (M.Length) /= MA.Reply_Words
        or else M.Words (MA.Outcome_Word) /= MA.Outcome_Word_Of (MA.Done)
      then
         return False;
      end if;
      return Shift_Right (M.Words (MA.Value_Word), 32) > 0;
   end Memory_Has_Writer;

   procedure Create_Notification (Wait_H : out Unsigned_64; Wake_H : out Unsigned_64);
   procedure Create_Notification (Wait_H : out Unsigned_64; Wake_H : out Unsigned_64) is
      Self_P : constant Unsigned_64 := Self_Process_Handle;
      M : aliased Message := (others => <>);
      Tag : Unsigned_64;
   begin
      Wait_H := 0;
      Wake_H := 0;
      if Self_P = 0 then
         return;
      end if;
      M := (Label => NA.Create_Label, Length => 0, others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Self_P, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed or else M.Words (0) /= 0 or else M.Words (1) = 0 then
         return;
      end if;
      Wait_H := M.Words (1);
      M := (Label => NA.Mint_Wake_Label, Length => 2, Words => [1, 1, 0, 0], others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Wait_H, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed or else M.Words (0) /= 0 or else M.Words (1) = 0 then
         Close_If_Valid (Wait_H);
         return;
      end if;
      Wake_H := M.Words (1);
   end Create_Notification;

   procedure Signal_Waker (Waker : Unsigned_64);
   procedure Signal_Waker (Waker : Unsigned_64) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Waker /= 0 then
         Ignore := CuBit.Kernel_Calls.Call (Wake, NA.Notification, Waker, NA.Wake_Default);
      end if;
   end Signal_Waker;

   type Raw_Transfer_List is array (1 .. CA.Transfer_List_Bytes / 8) of Unsigned_64;

   procedure Set_Move (List : in out Raw_Transfer_List; Index : Positive; Handle : Unsigned_64);
   procedure Set_Move (List : in out Raw_Transfer_List; Index : Positive; Handle : Unsigned_64) is
      Entries : array (1 .. CA.Max_Message_Handles) of CA.Derivation
        with Import, Address => List'Address + Storage_Offset (CA.Transfer_Entries_Offset);
   begin
      Entries (Index) :=
        [CA.Source => Handle, CA.Rights => 0, CA.Flags => 0,
         CA.Tag => 0, CA.Base => 0, CA.Length => 0];
   end Set_Move;

   procedure Set_Copy
     (List : in out Raw_Transfer_List; Index : Positive;
      Handle : Unsigned_64; Rights : Cap_Rights);
   procedure Set_Copy
     (List : in out Raw_Transfer_List; Index : Positive;
      Handle : Unsigned_64; Rights : Cap_Rights)
   is
      Entries : array (1 .. CA.Max_Message_Handles) of CA.Derivation
        with Import, Address => List'Address + Storage_Offset (CA.Transfer_Entries_Offset);
   begin
      Entries (Index) :=
        [CA.Source => Handle, CA.Rights => Unsigned_64 (Rights), CA.Flags => CA.Copy_Handle,
         CA.Tag => 0, CA.Base => 0, CA.Length => 0];
   end Set_Copy;

   function Received_Count_Of (List : Raw_Transfer_List) return Natural;
   function Received_Count_Of (List : Raw_Transfer_List) return Natural is
      Header : CA.Transfer_Header with Import, Address => List'Address;
   begin
      return Natural (Unsigned_64'Min (Header (CA.Received_Count), CA.Max_Message_Handles));
   end Received_Count_Of;

   function Received_Word_At (List : Raw_Transfer_List; Index : Positive) return Unsigned_64;
   function Received_Word_At (List : Raw_Transfer_List; Index : Positive) return Unsigned_64 is
      Words : array (1 .. CA.Max_Message_Handles) of Unsigned_64
        with Import, Address => List'Address + Storage_Offset (CA.Transfer_Words_Offset);
   begin
      return Words (Index);
   end Received_Word_At;

   procedure Close_Received_Handles (List : Raw_Transfer_List; From_Index : Positive := 1);
   procedure Close_Received_Handles (List : Raw_Transfer_List; From_Index : Positive := 1) is
      N : constant Natural := Received_Count_Of (List);
      H : Unsigned_64;
   begin
      for K in From_Index .. N loop
         H := Received_Word_At (List, K);
         Close_If_Valid (H);
      end loop;
   end Close_Received_Handles;

   ---------------------------------------------------------------------------
   --  Channel End Record.
   ---------------------------------------------------------------------------
   type End_Record is record
      Own_Mem          : Unsigned_64 := 0;
      Own_Base         : System.Address := System.Null_Address;
      Own_Notif        : Unsigned_64 := 0;
      Own_Waker        : Unsigned_64 := 0;

      Peer_Mem         : Unsigned_64 := 0;
      Peer_Base        : System.Address := System.Null_Address;
      Peer_Waker       : Unsigned_64 := 0;
      Peer_Service_EP  : Unsigned_64 := 0;
      Peer_Identity    : Unsigned_64 := 0;
      Peer_End         : System.Address := System.Null_Address; -- in-process sibling

      In_Process       : Unsigned_32 := 0;
      Peer_Is_Child    : Unsigned_32 := 0;
      Use_Poll_Notif   : Unsigned_32 := 0;
      Met              : aliased Unsigned_32 := 0;
      Interrupted      : aliased Unsigned_32 := 0;
      Local_Closed     : aliased Unsigned_32 := 0;
      Peer_Gone        : aliased Unsigned_32 := 0;
      Pending_Refs     : aliased Unsigned_32 := 0;
      Wait_Lock        : aliased Lock_Word := 0;
      Wait_Read_Count  : Unsigned_32 := 0;
      Wait_Write_Count : Unsigned_32 := 0;
      Wait_Met_Count   : Unsigned_32 := 0;
      Armed_Mask       : Unsigned_32 := 0;
      Notif_Busy       : Unsigned_32 := 0;
      Secondary_Count  : Unsigned_32 := 0;
      Secondary_Epoch  : aliased Unsigned_32 := 0;
      Last_Alive_Ms    : Unsigned_64 := 0;
      Local_Token      : Unsigned_64 := 0;
   end record;
   End_Bytes : constant size_t := End_Record'Size / 8;

   --  Ticket layout (<cubit/channels.h> cubit_channel_ticket: uint64_t words[3]).
   type Ticket_Words is array (0 .. 2) of Unsigned_64 with Convention => C;

   ---------------------------------------------------------------------------
   --  Shared & Received Memory Tables (cubit_channel_share / map / derive).
   ---------------------------------------------------------------------------
   Max_Shared_Mems      : constant := 1_024;
   Max_Received_Mems    : constant := 1_024;
   Max_Derived_Children : constant := 128;

   Access_Writable    : constant Unsigned_64 := 1;
   Access_Forwardable : constant Unsigned_64 := 2;

   type Shared_Mem_Entry is record
      Used        : Boolean := False;
      Grant_Id    : Unsigned_64 := 0;
      Mem         : Unsigned_64 := 0;
      Parent_Recv : Unsigned_64 := 0; -- nonzero for derived children
   end record;
   Shared_Mems : array (1 .. Max_Shared_Mems) of Shared_Mem_Entry;
   pragma Suppress_Initialization (Shared_Mems);

   --  Distinct identifier for the underlying CAP_MEMORY object shared across
   --  derived grants, so a process receiving multiple derived grants to the
   --  same kernel object reuses its single mapping (kernel Map_Begin allows
   --  at most one mapping per (Object, Holder)).
   type Object_Key_Id is new Unsigned_64;

   type Received_Mem_Entry is record
      Used            : Boolean := False;
      Sender          : Unsigned_64 := 0;
      Grant_Id        : Unsigned_64 := 0;
      Object_Key      : Object_Key_Id := 0;
      Mem             : Unsigned_64 := 0;
      Pages           : Unsigned_64 := 0;
      Flags           : Unsigned_64 := 0;
      Mapped          : Boolean := False;
      Mapped_Writable : Boolean := False;
      Mapped_Addr     : System.Address := System.Null_Address;
      Alias_Of        : Unsigned_64 := 0;
      Alias_Count     : Natural := 0;
      Pending_Unmap   : Boolean := False;
      Children        : Natural := 0;
   end record;
   Received_Mems : array (1 .. Max_Received_Mems) of Received_Mem_Entry;
   pragma Suppress_Initialization (Received_Mems);

   Mem_Lock : aliased Lock_Word := 0;
   Next_Grant_Seq : Unsigned_64 := 1;

   function Fresh_Grant_Id return Unsigned_64;
   function Fresh_Grant_Id return Unsigned_64 is
      R : Unsigned_64 := 0;
      Ok : Boolean;
      Seq : Unsigned_64;
   begin
      CuBit.Hardware_Random.Word (R, Ok);
      Seq := Next_Grant_Seq;
      Next_Grant_Seq := Next_Grant_Seq + 1;
      if not Ok then
         R := Shift_Left (Seq, 32);
      end if;
      R := (R and 16#FFFF_FFFF_0000_0000#) or (Seq and 16#FFFF_FFFF#);
      if R = 0 then
         R := 1;
      end if;
      return R;
   end Fresh_Grant_Id;

   ---------------------------------------------------------------------------
   --  Meetings Table (for brokered local & sibling channels + pending offers).
   ---------------------------------------------------------------------------
   Max_Meetings : constant := 128;

   type Meeting_Kind is (Empty, Local_Wait, Child_Offered, Sibling_Wait, Introduced_Empty);

   type Meeting_Entry is record
      Kind         : Meeting_Kind := Empty;
      Key_Hi       : Unsigned_64 := 0; -- cleared Side_Bit
      Key_Lo       : Unsigned_64 := 0;
      Side_Mask    : Unsigned_64 := 0; -- side held by waiting participant
      --  For Local_Wait:
      Local_End    : System.Address := System.Null_Address;
      --  For Child_Offered / Sibling_Wait:
      Waiter_Id    : Unsigned_64 := 0;
      Saved_Reply  : Unsigned_64 := 0;
      Local_Token  : Unsigned_64 := 0;
      Mem_H        : Unsigned_64 := 0;
      Waker_H      : Unsigned_64 := 0;
      Service_H    : Unsigned_64 := 0;
   end record;
   Meetings : array (1 .. Max_Meetings) of Meeting_Entry;
   pragma Suppress_Initialization (Meetings);

   --  Pending exported/imported ends awaiting Finish_Meet_Operation on Service_Loop.
   Max_Pending_Offers : constant := 128;
   type Pending_Offer_Entry is record
      Used   : Boolean := False;
      Token  : Unsigned_64 := 0;
      Key_Hi : Unsigned_64 := 0; -- cleared Side_Bit (0 for Export_End offers)
      Key_Lo : Unsigned_64 := 0;
      Side   : Unsigned_64 := 0; -- LE.Side_Bit if set
      Item   : System.Address := System.Null_Address;
   end record;
   Pending_Offers : array (1 .. Max_Pending_Offers) of Pending_Offer_Entry;
   pragma Suppress_Initialization (Pending_Offers);

   Meet_Lock : aliased Lock_Word := 0;
   Next_Token_Seq : Unsigned_64 := 1;

   ---------------------------------------------------------------------------
   --  Per-process Peer Service Endpoint (dedicated created endpoint).
   ---------------------------------------------------------------------------
   Service_Recv    : Unsigned_64 := 0 with Volatile;
   Service_Send    : Unsigned_64 := 0 with Volatile;
   Service_Started : aliased Unsigned_32 := 0 with Volatile;
   Service_Lock    : aliased Lock_Word := 0;

   procedure Release_End_Storage (Item : System.Address);
   procedure Signal_Local_End (E : in out End_Record);

   procedure Attach_Peer_To_End
     (Item : System.Address;
      Peer_Id, Peer_Mem_H, Peer_Waker_H, Peer_Service_H : Unsigned_64);
   procedure Attach_Peer_To_End
     (Item : System.Address;
      Peer_Id, Peer_Mem_H, Peer_Waker_H, Peer_Service_H : Unsigned_64)
   is
      E : End_Record with Import, Address => Item;
      Mapped : System.Address := System.Null_Address;
      Mem_H : Unsigned_64 := Peer_Mem_H;
      Waker_H : Unsigned_64 := Peer_Waker_H;
      Srv_H : Unsigned_64 := Peer_Service_H;
   begin
      if Mem_H /= 0 and then Memory_Page_Count (Mem_H) >= Half_Pages then
         Adopt_Memory (Mem_H);
         Mapped := Map_Memory (Mem_H, Writable => False);
      end if;
      if Mapped = System.Null_Address then
         Close_If_Valid (Mem_H);
         Close_If_Valid (Waker_H);
         Close_If_Valid (Srv_H);
         Store_32 (E.Peer_Gone'Address, 1, Release_Order);
         Store_32 (E.Met'Address, 1, Release_Order);
         Signal_Local_End (E);
         return;
      end if;
      E.Peer_Identity := Peer_Id;
      E.Peer_Mem := Mem_H;
      E.Peer_Base := Mapped;
      E.Peer_Waker := Waker_H;
      E.Peer_Service_EP := Srv_H;
      Fence (Seq_Cst);
      Store_32 (E.Met'Address, 1, Release_Order);
      Signal_Local_End (E);
   end Attach_Peer_To_End;

   function Service_Loop (Unused : System.Address) return System.Address
   with Convention => C;
   function Service_Loop (Unused : System.Address) return System.Address is
      pragma Unreferenced (Unused);
      M : aliased Message;
      Reply : aliased Message;
      Raw_List : aliased Raw_Transfer_List;
      Header : CA.Transfer_Header with Import, Address => Raw_List'Address;
      From, Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      loop
         M := (others => <>);
         Raw_List := [others => 0];
         Header (CA.Take_Capacity) := 4;
         From := CuBit.Kernel_Calls.Call
           (Reply_Recv, EA.No_Reply, 0, 0,
            Service_Recv, Word_Of (M'Address), Word_Of (Raw_List'Address), EA.Forever);
         if not EA.Received (From) then
            exit when From = EA.Endpoint_Ended;
            goto Next;
         end if;
         if M.Label = LE.Deposit_Mem_Operation and then M.Length = LE.Deposit_Mem_Words
           and then Received_Count_Of (Raw_List) = 1
         then
            declare
               Grant_Id : constant Unsigned_64 := M.Words (0);
               Pages    : constant Unsigned_64 := M.Words (1);
               Flags    : constant Unsigned_64 := M.Words (2);
               Obj_Key  : constant Object_Key_Id := Object_Key_Id (M.Words (3));
               Mem_H    : Unsigned_64 := Received_Word_At (Raw_List, 1);
               Stored   : Boolean := False;
            begin
               if Grant_Id /= 0 and then Mem_H /= 0 and then Pages > 0 then
                  Lock (Mem_Lock'Access);
                  for Slot of Received_Mems loop
                     if not Slot.Used then
                        Slot := (Used => True, Sender => From, Grant_Id => Grant_Id,
                                 Object_Key => Obj_Key, Mem => Mem_H, Pages => Pages,
                                 Flags => Flags, others => <>);
                        Stored := True;
                        exit;
                     end if;
                  end loop;
                  Unlock (Mem_Lock'Access);
               end if;
               if not Stored then
                  Close_If_Valid (Mem_H);
               end if;
               Reply := (Label => (if Stored then Reply_OK else Reply_Error), others => <>);
            end;
         elsif M.Label = LE.Finish_Meet_Operation and then M.Length = LE.Finish_Meet_Words
           and then Received_Count_Of (Raw_List) >= 1
         then
            declare
               Token   : constant Unsigned_64 := M.Words (0);
               Peer_Id : constant Unsigned_64 := M.Words (1);
               N_Rec   : constant Natural := Received_Count_Of (Raw_List);
               P_Mem   : Unsigned_64 := Received_Word_At (Raw_List, 1);
               P_Waker : Unsigned_64 := (if N_Rec >= 2 then Received_Word_At (Raw_List, 2) else 0);
               P_Srv   : Unsigned_64 := (if N_Rec >= 3 then Received_Word_At (Raw_List, 3) else 0);
               Target  : System.Address := System.Null_Address;
               Closed  : Boolean := False;
            begin
               Close_Received_Handles (Raw_List, 4);
               Lock (Meet_Lock'Access);
               for Slot of Pending_Offers loop
                  if Slot.Used and then Slot.Token = Token then
                     Target := Slot.Item;
                     Slot := (others => <>);
                     exit;
                  end if;
               end loop;
               if Target /= System.Null_Address then
                  declare
                     E : End_Record with Import, Address => Target;
                  begin
                     if Load_32 (E.Local_Closed'Address, Acquire_Order) /= 0 then
                        Closed := True;
                     else
                        Attach_Peer_To_End (Target, Peer_Id, P_Mem, P_Waker, P_Srv);
                        P_Mem := 0; P_Waker := 0; P_Srv := 0;
                     end if;
                     if E.Pending_Refs > 0 then
                        E.Pending_Refs := E.Pending_Refs - 1;
                     end if;
                     Closed := Load_32 (E.Local_Closed'Address, Acquire_Order) /= 0
                               and then E.Pending_Refs = 0;
                  end;
               end if;
               Unlock (Meet_Lock'Access);
               Close_If_Valid (P_Mem);
               Close_If_Valid (P_Waker);
               Close_If_Valid (P_Srv);
               if Closed and then Target /= System.Null_Address then
                  Release_End_Storage (Target);
               end if;
               Reply := (Label => Reply_OK, others => <>);
            end;
         else
            Close_Received_Handles (Raw_List);
            Reply := (Label => Reply_Error, others => <>);
         end if;
         Ignore := CuBit.Kernel_Calls.Call
           (Reply_Recv, EA.Reply_Current, Word_Of (Reply'Address), 0, 0, 0, 0, EA.Now);
         <<Next>>
      end loop;
      return System.Null_Address;
   end Service_Loop;

   function Ensure_Service_EP return Boolean;
   function Ensure_Service_EP return Boolean is
      Self_P : constant Unsigned_64 := Self_Process_Handle;
      M : aliased Message := (others => <>);
      Tag : Unsigned_64;
      Recv_H, Send_H : Unsigned_64 := 0;
      Attributes : Storage_Array (1 .. Pthread_Attribute_Bytes);
      Thread : aliased Interfaces.C.unsigned_long := 0;
      Ignore : int;
   begin
      if Load_32 (Service_Started'Address, Acquire_Order) = 2 then
         return Service_Send /= 0;
      end if;
      Lock (Service_Lock'Access);
      if Load_32 (Service_Started'Address, Acquire_Order) = 2 then
         Unlock (Service_Lock'Access);
         return Service_Send /= 0;
      end if;
      if Self_P = 0 then
         Unlock (Service_Lock'Access);
         return False;
      end if;
      M := (Label => EA.Create_Label, Length => 0, others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Self_P, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed or else M.Words (0) /= 0 or else M.Words (1) = 0 then
         Unlock (Service_Lock'Access);
         return False;
      end if;
      Recv_H := M.Words (1);
      M := (Label => EA.Mint_Send_Label, Length => 2, Words => [0, 1, 0, 0], others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Recv_H, Word_Of (M'Address), 0, Forever);
      if Tag = 0 or else Tag = Failed or else M.Words (0) /= 0 or else M.Words (1) = 0 then
         Close_If_Valid (Recv_H);
         Unlock (Service_Lock'Access);
         return False;
      end if;
      Send_H := M.Words (1);
      Service_Recv := Recv_H;
      Service_Send := Send_H;
      Ignore := Pthread_Attr_Init (Attributes'Address);
      Ignore := Pthread_Attr_Set_Detach_State (Attributes'Address, PTHREAD_CREATE_DETACHED);
      Ignore := Pthread_Attr_Set_Stack_Size (Attributes'Address, Service_Stack_Bytes);
      if Pthread_Create (Thread'Address, Attributes'Address,
                         Service_Loop'Access, System.Null_Address) /= 0
      then
         Ignore := Pthread_Attr_Destroy (Attributes'Address);
         Close_If_Valid (Service_Send);
         Close_If_Valid (Service_Recv);
         Unlock (Service_Lock'Access);
         return False;
      end if;
      Ignore := Pthread_Attr_Destroy (Attributes'Address);
      pragma Unreferenced (Ignore);
      Store_32 (Service_Started'Address, 2, Release_Order);
      Unlock (Service_Lock'Access);
      return True;
   end Ensure_Service_EP;

   ---------------------------------------------------------------------------
   --  Channel End allocation & teardown.
   ---------------------------------------------------------------------------
   function New_End (Inter_Process : Boolean; Use_Poll : Boolean := False) return System.Address;
   function New_End (Inter_Process : Boolean; Use_Poll : Boolean := False) return System.Address is
      Ptr : constant System.Address := Calloc (1, End_Bytes);
      Mem_H : Unsigned_64 := 0;
      Base : System.Address := System.Null_Address;
      Notif_H, Waker_H : Unsigned_64 := 0;
   begin
      if Ptr = System.Null_Address then
         return System.Null_Address;
      end if;
      Mem_H := Create_Memory (Half_Pages, Writable => True, Grant => True);
      if Mem_H = 0 then
         Free (Ptr);
         return System.Null_Address;
      end if;
      Base := Map_Memory (Mem_H, Writable => True);
      if Base = System.Null_Address then
         Close_If_Valid (Mem_H);
         Free (Ptr);
         return System.Null_Address;
      end if;
      if Use_Poll then
         Waker_H := Mint_Poll_Waker;
         if Waker_H = 0 then
            Unmap_Memory (Mem_H);
            Close_If_Valid (Mem_H);
            Free (Ptr);
            return System.Null_Address;
         end if;
      else
         Create_Notification (Notif_H, Waker_H);
         if Notif_H = 0 or else Waker_H = 0 then
            Unmap_Memory (Mem_H);
            Close_If_Valid (Mem_H);
            Close_If_Valid (Waker_H);
            Close_If_Valid (Notif_H);
            Free (Ptr);
            return System.Null_Address;
         end if;
      end if;
      declare
         E : End_Record with Import, Address => Ptr;
      begin
         E := (Own_Mem => Mem_H, Own_Base => Base, Own_Notif => Notif_H, Own_Waker => Waker_H,
               In_Process => (if Inter_Process then 0 else 1),
               Use_Poll_Notif => (if Use_Poll then 1 else 0), others => <>);
      end;
      return Ptr;
   end New_End;

   procedure Release_End_Storage (Item : System.Address) is
      E : End_Record with Import, Address => Item;
   begin
      if E.Own_Base /= System.Null_Address then
         Unmap_Memory (E.Own_Mem);
         E.Own_Base := System.Null_Address;
      end if;
      Close_If_Valid (E.Own_Mem);
      Close_If_Valid (E.Own_Waker);
      Close_If_Valid (E.Own_Notif);
      if E.In_Process = 0 then
         if E.Peer_Base /= System.Null_Address then
            Unmap_Memory (E.Peer_Mem);
            E.Peer_Base := System.Null_Address;
         end if;
         Close_If_Valid (E.Peer_Mem);
         Close_If_Valid (E.Peer_Waker);
         Close_If_Valid (E.Peer_Service_EP);
      end if;
      Free (Item);
   end Release_End_Storage;

   function Store_End (Into : System.Address; Ptr : System.Address) return int;
   function Store_End (Into : System.Address; Ptr : System.Address) return int is
      Target : System.Address with Import, Address => Into;
   begin
      Target := Ptr;
      return OK;
   end Store_End;

   ---------------------------------------------------------------------------
   --  Ring inspection & peer liveness.
   ---------------------------------------------------------------------------
   function Read_Word (Base : System.Address; Offset : Storage_Offset) return Unsigned_32 is
     (Load_32 (Base + Offset, Acquire_Order));

   procedure Write_Word (Base : System.Address; Offset : Storage_Offset; Val : Unsigned_32);
   procedure Write_Word (Base : System.Address; Offset : Storage_Offset; Val : Unsigned_32) is
   begin
      Store_32 (Base + Offset, Val, Release_Order);
   end Write_Word;

   function Peer_Closed (E : End_Record) return Boolean;
   function Peer_Closed (E : End_Record) return Boolean is
   begin
      if Load_32 (E.Peer_Gone'Address, Acquire_Order) /= 0 then
         return True;
      end if;
      if E.Peer_Base = System.Null_Address then
         return False;
      end if;
      return Read_Word (E.Peer_Base, Off_Closed) /= 0;
   end Peer_Closed;

   function Check_Peer_Alive
     (E : in out End_Record; Force_Kernel_Probe : Boolean := True) return Boolean;
   function Check_Peer_Alive
     (E : in out End_Record; Force_Kernel_Probe : Boolean := True) return Boolean
   is
      Now_Ms : Unsigned_64;
   begin
      if Peer_Closed (E) then
         return False;
      end if;
      if E.In_Process = 0 and then Load_32 (E.Met'Address, Acquire_Order) /= 0
        and then E.Peer_Mem /= 0
      then
         Now_Ms := Unsigned_64 (Now_Clock_Ms);
         if Force_Kernel_Probe
           or else E.Last_Alive_Ms = 0
           or else Now_Ms < E.Last_Alive_Ms
           or else Now_Ms - E.Last_Alive_Ms >= Alive_Probe_Interval_Ms
         then
            if not Memory_Has_Writer (E.Peer_Mem) then
               Store_32 (E.Peer_Gone'Address, 1, Release_Order);
               return False;
            end if;
            E.Last_Alive_Ms := Now_Ms;
         end if;
      end if;
      return True;
   end Check_Peer_Alive;

   function Readable_Bytes (E : End_Record) return Unsigned_32;
   function Readable_Bytes (E : End_Record) return Unsigned_32 is
      Prod, Cons : CR.Index;
      C : CR.Consumer;
      Valid_Idx : Boolean;
   begin
      if E.Peer_Base = System.Null_Address or else E.Own_Base = System.Null_Address then
         return 0;
      end if;
      Prod := CR.Index (Read_Word (E.Peer_Base, Off_Produced));
      Cons := CR.Index (Read_Word (E.Own_Base, Off_Consumed));
      C := CR.New_Consumer (Ring_Size, Cons);
      CR.Accept_Produced (C, Prod, Valid_Idx);
      return (if Valid_Idx then Unsigned_32 (C.Available) else 0);
   end Readable_Bytes;

   function Writable_Bytes (E : End_Record) return Unsigned_32;
   function Writable_Bytes (E : End_Record) return Unsigned_32 is
      Prod, Cons : CR.Index;
      Dist : CR.Count;
   begin
      if E.Own_Base = System.Null_Address then
         return 0;
      end if;
      Prod := CR.Index (Read_Word (E.Own_Base, Off_Produced));
      if E.Peer_Base = System.Null_Address then
         Cons := 0;
      else
         Cons := CR.Index (Read_Word (E.Peer_Base, Off_Consumed));
      end if;
      Dist := CR.Distance (Cons, Prod);
      return (if Dist <= CR.Count (Ring_Size)
              then Unsigned_32 (Ring_Size) - Unsigned_32 (Dist) else 0);
   end Writable_Bytes;

   procedure Wake_Peer_If_Waiting (E : End_Record; Event_Bit : Unsigned_32);
   procedure Wake_Peer_If_Waiting (E : End_Record; Event_Bit : Unsigned_32) is
   begin
      Fence (Seq_Cst);
      if E.Peer_Base /= System.Null_Address and then E.Peer_Waker /= 0 then
         if (Read_Word (E.Peer_Base, Off_Wait_Mask) and Event_Bit) /= 0 then
            Signal_Waker (E.Peer_Waker);
         end if;
      end if;
   end Wake_Peer_If_Waiting;

   procedure Publish_Wait_Mask (E : End_Record);
   procedure Publish_Wait_Mask (E : End_Record) is
      Mask : Unsigned_32 := E.Armed_Mask;
   begin
      if E.Wait_Read_Count > 0 then
         Mask := Mask or Unsigned_32 (Readable_Event);
      end if;
      if E.Wait_Write_Count > 0 then
         Mask := Mask or Unsigned_32 (Writable_Event);
      end if;
      if E.Wait_Met_Count > 0 then
         Mask := Mask or Unsigned_32 (Met_Event);
      end if;
      Write_Word (E.Own_Base, Off_Wait_Mask, Mask);
   end Publish_Wait_Mask;

   procedure Wake_Secondary_Locked (E : in out End_Record; Should_Wake : out Boolean);
   procedure Wake_Secondary_Locked (E : in out End_Record; Should_Wake : out Boolean) is
   begin
      Should_Wake := E.Secondary_Count > 0;
      if Should_Wake then
         Store_32 (E.Secondary_Epoch'Address,
                   Load_32 (E.Secondary_Epoch'Address, Acquire_Order) + 1,
                   Release_Order);
      end if;
   end Wake_Secondary_Locked;

   procedure Notify_Secondary (E : End_Record);
   procedure Notify_Secondary (E : End_Record) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Kernel_Calls.Call
        (Wake, NA.Private_Word, Word_Of (E.Secondary_Epoch'Address), Forever);
   end Notify_Secondary;

   procedure Signal_Local_End (E : in out End_Record) is
      Wake_Sec : Boolean;
   begin
      Signal_Waker (E.Own_Waker);
      Lock (E.Wait_Lock'Access);
      Wake_Secondary_Locked (E, Wake_Sec);
      Unlock (E.Wait_Lock'Access);
      if Wake_Sec then
         Notify_Secondary (E);
      end if;
   end Signal_Local_End;

   function Check_Ready
     (E : End_Record; Events : Interfaces.C.unsigned) return Interfaces.C.unsigned;
   function Check_Ready
     (E : End_Record; Events : Interfaces.C.unsigned) return Interfaces.C.unsigned
   is
      Ready : Interfaces.C.unsigned := 0;
   begin
      if (Events and Met_Event) /= 0 and then Load_32 (E.Met'Address, Acquire_Order) /= 0 then
         Ready := Ready or Met_Event;
      end if;
      if (Events and Readable_Event) /= 0 and then Readable_Bytes (E) > 0 then
         Ready := Ready or Readable_Event;
      end if;
      if (Events and Writable_Event) /= 0 and then Writable_Bytes (E) > 0
        and then not Peer_Closed (E)
      then
         Ready := Ready or Writable_Event;
      end if;
      return Ready;
   end Check_Ready;

   ---------------------------------------------------------------------------
   --  Open, Pair, Attach.
   ---------------------------------------------------------------------------
   function Open_Internal (Local, Remote : System.Address; Use_Poll : Boolean) return int;
   function Open_Internal (Local, Remote : System.Address; Use_Poll : Boolean) return int is
      L, R : System.Address;
   begin
      if Local = System.Null_Address or else Remote = System.Null_Address then
         return Invalid;
      end if;
      L := New_End (Inter_Process => True, Use_Poll => Use_Poll);
      if L = System.Null_Address then
         return No_Memory;
      end if;
      --  Remote is a lightweight placeholder holding a pointer to Local until
      --  Attach (in-process) or Export_End (cross-process) consumes it.
      R := Calloc (1, End_Bytes);
      if R = System.Null_Address then
         Release_End_Storage (L);
         return No_Memory;
      end if;
      declare
         LE_Rec : End_Record with Import, Address => L;
         RE : End_Record with Import, Address => R;
      begin
         Lock (Meet_Lock'Access);
         LE_Rec.Peer_End := R;
         RE.Peer_End := L;
         Unlock (Meet_Lock'Access);
      end;
      if Store_End (Local, L) /= OK or else Store_End (Remote, R) /= OK then
         Free (R);
         Release_End_Storage (L);
         return Invalid;
      end if;
      return OK;
   end Open_Internal;

   function Open (Local, Remote : System.Address) return int is
     (Open_Internal (Local, Remote, Use_Poll => False));

   function Open_Poll (Local, Remote : System.Address) return int is
     (Open_Internal (Local, Remote, Use_Poll => True));

   function Attach (Remote : System.Address) return int is
      Local_Ptr : System.Address;
      Mem_H : Unsigned_64;
      Base : System.Address;
      Notif_H, Waker_H : Unsigned_64;
   begin
      if Remote = System.Null_Address then
         return Invalid;
      end if;
      declare
         RE : End_Record with Import, Address => Remote;
      begin
         --  Already-allocated local ends (e.g. transferred via release_for_transfer
         --  or swapped from Open's local half on Export_End) are ready to use.
         if RE.Own_Base /= System.Null_Address then
            return OK;
         end if;
      end;
      Mem_H := Create_Memory (Half_Pages, Writable => True, Grant => False);
      if Mem_H = 0 then
         return No_Memory;
      end if;
      Base := Map_Memory (Mem_H, Writable => True);
      if Base = System.Null_Address then
         Close_If_Valid (Mem_H);
         return No_Memory;
      end if;
      Create_Notification (Notif_H, Waker_H);
      if Notif_H = 0 or else Waker_H = 0 then
         Unmap_Memory (Mem_H);
         Close_If_Valid (Mem_H);
         Close_If_Valid (Waker_H);
         Close_If_Valid (Notif_H);
         return No_Memory;
      end if;
      declare
         RE_Rec : End_Record with Import, Address => Remote;
         Me : constant Unsigned_64 := Self_Identity;
      begin
         Lock (Meet_Lock'Access);
         Local_Ptr := RE_Rec.Peer_End;
         RE_Rec.Own_Mem := Mem_H;
         RE_Rec.Own_Base := Base;
         RE_Rec.Own_Notif := Notif_H;
         RE_Rec.Own_Waker := Waker_H;
         RE_Rec.In_Process := 1;
         RE_Rec.Peer_Identity := Me;
         if Local_Ptr = System.Null_Address then
            --  Local end was already closed before Attach.
            Fence (Seq_Cst);
            Store_32 (RE_Rec.Peer_Gone'Address, 1, Release_Order);
            Store_32 (RE_Rec.Met'Address, 1, Release_Order);
         else
            declare
               LE_Rec : End_Record with Import, Address => Local_Ptr;
            begin
               RE_Rec.Peer_Base := LE_Rec.Own_Base;
               RE_Rec.Peer_Waker := LE_Rec.Own_Waker;
               RE_Rec.Peer_End := Local_Ptr;
               RE_Rec.Pending_Refs := RE_Rec.Pending_Refs + 1;

               LE_Rec.In_Process := 1;
               LE_Rec.Peer_Identity := Me;
               LE_Rec.Peer_Base := RE_Rec.Own_Base;
               LE_Rec.Peer_Waker := RE_Rec.Own_Waker;
               LE_Rec.Peer_End := Remote;
               LE_Rec.Pending_Refs := LE_Rec.Pending_Refs + 1;

               Fence (Seq_Cst);
               Store_32 (RE_Rec.Met'Address, 1, Release_Order);
               Store_32 (LE_Rec.Met'Address, 1, Release_Order);
               Signal_Local_End (LE_Rec);
            end;
         end if;
         Unlock (Meet_Lock'Access);
      end;
      return OK;
   end Attach;

   function Pair (First, Second : System.Address) return int is
      L, R : aliased System.Address := System.Null_Address;
      Res : int;
   begin
      if First = System.Null_Address or else Second = System.Null_Address then
         return Invalid;
      end if;
      Res := Open (L'Address, R'Address);
      if Res /= OK then
         return Res;
      end if;
      Res := Attach (R);
      if Res /= OK then
         Free (R);
         Release_End_Storage (L);
         return Res;
      end if;
      if Store_End (First, L) /= OK or else Store_End (Second, R) /= OK then
         Release_End_Storage (R);
         Release_End_Storage (L);
         return Invalid;
      end if;
      return OK;
   end Pair;

   ---------------------------------------------------------------------------
   --  Brokered meetings: Export_End, Introduce, Import_End, Serve.
   ---------------------------------------------------------------------------
   procedure Generate_Key (Key_Hi, Key_Lo : out Unsigned_64);
   procedure Generate_Key (Key_Hi, Key_Lo : out Unsigned_64) is
      Ok1, Ok2 : Boolean;
   begin
      loop
         CuBit.Hardware_Random.Word (Key_Hi, Ok1);
         CuBit.Hardware_Random.Word (Key_Lo, Ok2);
         if not Ok1 then
            Key_Hi := CuBit.Published_Clock.Microseconds_Now;
         end if;
         if not Ok2 then
            Key_Lo := Self_Identity xor Next_Token_Seq;
            Next_Token_Seq := Next_Token_Seq + 1;
         end if;
         Key_Hi := Key_Hi and not LE.Side_Bit;
         exit when Key_Hi /= 0 and then Key_Hi /= LE.Launch_Key and then Key_Lo /= 0;
      end loop;
   end Generate_Key;

   function Send_Finish_Meet
     (Peer_Service, Local_Token, Peer_Id, Mem_H, Waker_H, Service_H : Unsigned_64;
      Move_Handles : Boolean) return Boolean;
   function Send_Finish_Meet
     (Peer_Service, Local_Token, Peer_Id, Mem_H, Waker_H, Service_H : Unsigned_64;
      Move_Handles : Boolean) return Boolean
   is
      M : aliased Message :=
        (Label => LE.Finish_Meet_Operation, Length => LE.Finish_Meet_Words,
         Words => [Local_Token, Peer_Id, 0, 0], others => <>);
      List : aliased Raw_Transfer_List := [others => 0];
      Header : CA.Transfer_Header with Import, Address => List'Address;
      Count : Unsigned_64 := 0;
      Tag : Unsigned_64;
   begin
      if Peer_Service = 0 then
         return False;
      end if;
      if Mem_H /= 0 then
         Count := Count + 1;
         if Move_Handles then
            Set_Move (List, Positive (Count), Mem_H);
         else
            Set_Copy (List, Positive (Count), Mem_H, Read_Only_Memory_Rights);
         end if;
      end if;
      if Waker_H /= 0 then
         Count := Count + 1;
         if Move_Handles then
            Set_Move (List, Positive (Count), Waker_H);
         else
            Set_Copy (List, Positive (Count), Waker_H, Wake_Only_Rights);
         end if;
      end if;
      if Service_H /= 0 then
         Count := Count + 1;
         if Move_Handles then
            Set_Move (List, Positive (Count), Service_H);
         else
            Set_Copy (List, Positive (Count), Service_H, Two_Way_Endpoint_Rights);
         end if;
      end if;
      Header (CA.Sent_Count) := Count;
      Header (CA.Take_Capacity) := 0;
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Peer_Service, Word_Of (M'Address), Word_Of (List'Address),
         CuBit.Published_Clock.Microseconds_Now + 5_000_000);
      return (Tag and 16#FFFF_FFFF#) = Unsigned_64 (Reply_OK);
   end Send_Finish_Meet;

   function Export_End (Remote, Via, Ticket : System.Address) return int is
      Local_Ptr : System.Address;
      Via_Is_Child : Boolean := False;
      Key_Hi, Key_Lo : Unsigned_64;
   begin
      if Remote = System.Null_Address or else Via = System.Null_Address
        or else Ticket = System.Null_Address
      then
         return Invalid;
      end if;
      declare
         RE : End_Record with Import, Address => Remote;
         VE : End_Record with Import, Address => Via;
         Can_Export : Boolean := False;
      begin
         Lock (Meet_Lock'Access);
         Local_Ptr := RE.Peer_End;
         if Local_Ptr /= System.Null_Address then
            if RE.Own_Base = System.Null_Address then
               Can_Export := True;
            elsif RE.In_Process = 0
              and then Load_32 (RE.Met'Address, Acquire_Order) = 0
              and then RE.Pending_Refs = 0
              and then Read_Word (RE.Own_Base, Off_Produced) = 0
            then
               --  Unmet, unused local end from Open(&local, &remote) whose remote
               --  placeholder is still in this process (e.g. MessagePort's
               --  create_paired_handles): transfer the allocated half to the
               --  staying placeholder and export this end.
               declare
                  PE : End_Record with Import, Address => Local_Ptr;
               begin
                  if PE.Own_Base = System.Null_Address
                    and then Load_32 (PE.Local_Closed'Address, Acquire_Order) = 0
                  then
                     PE.Own_Mem := RE.Own_Mem;
                     PE.Own_Base := RE.Own_Base;
                     PE.Own_Notif := RE.Own_Notif;
                     PE.Own_Waker := RE.Own_Waker;
                     PE.Use_Poll_Notif := RE.Use_Poll_Notif;
                     RE.Own_Mem := 0;
                     RE.Own_Base := System.Null_Address;
                     RE.Own_Notif := 0;
                     RE.Own_Waker := 0;
                     RE.Use_Poll_Notif := 0;
                     Can_Export := True;
                  end if;
               end;
            end if;
         end if;
         Via_Is_Child := VE.Peer_Is_Child /= 0;
         Unlock (Meet_Lock'Access);
         if not Can_Export then
            return Invalid;
         end if;
      end;
      if not Ensure_Service_EP then
         return No_Memory;
      end if;
      Generate_Key (Key_Hi, Key_Lo);

      if Via_Is_Child then
         --  We are the broker (launcher of the peer).
         Start_Dispatcher;
         declare
            Stored : Boolean := False;
            E : End_Record with Import, Address => Local_Ptr;
         begin
            Lock (Meet_Lock'Access);
            for Slot of Meetings loop
               if Slot.Kind = Empty then
                  Slot := (Kind => Local_Wait, Key_Hi => Key_Hi, Key_Lo => Key_Lo,
                           Side_Mask => 0, Local_End => Local_Ptr, others => <>);
                  E.Pending_Refs := E.Pending_Refs + 1;
                  E.Peer_Is_Child := 1;
                  E.Peer_End := System.Null_Address;
                  Stored := True;
                  exit;
               end if;
            end loop;
            Unlock (Meet_Lock'Access);
            if not Stored then
               return No_Memory;
            end if;
         end;
         Free (Remote);
         declare
            Out_T : Ticket_Words with Import, Address => Ticket;
         begin
            Out_T := [0 => Self_Identity, 1 => Key_Hi or LE.Side_Bit, 2 => Key_Lo];
         end;
         return OK;
      else
         --  Our launcher is the broker: register our half with Offer_Operation.
         if Launcher_Handle = 0 then
            return No_Launcher;
         end if;
         declare
            Token : Unsigned_64;
            Stored : Boolean := False;
            E : End_Record with Import, Address => Local_Ptr;
            M : aliased Message;
            List : aliased Raw_Transfer_List := [others => 0];
            Header : CA.Transfer_Header with Import, Address => List'Address;
            Tag : Unsigned_64;
         begin
            Lock (Meet_Lock'Access);
            Token := Next_Token_Seq;
            Next_Token_Seq := Next_Token_Seq + 1;
            for Slot of Pending_Offers loop
               if not Slot.Used then
                  Slot := (Used => True, Token => Token, Item => Local_Ptr, others => <>);
                  E.Pending_Refs := E.Pending_Refs + 1;
                  E.Local_Token := Token;
                  Stored := True;
                  exit;
               end if;
            end loop;
            Unlock (Meet_Lock'Access);
            if not Stored then
               return No_Memory;
            end if;

            M := (Label => LE.Offer_Operation, Length => LE.Offer_Words,
                  Words => [Key_Hi, Key_Lo, Token, 0], others => <>);
            Header (CA.Sent_Count) := 3;
            Header (CA.Take_Capacity) := 0;
            Set_Copy (List, 1, E.Own_Mem, Read_Only_Memory_Rights);
            Set_Copy (List, 2, E.Own_Waker, Wake_Only_Rights);
            Set_Copy (List, 3, Service_Send, Two_Way_Endpoint_Rights);

            Tag := CuBit.Kernel_Calls.Call
              (Call_Endpoint, Launcher_Handle, Word_Of (M'Address), Word_Of (List'Address),
               CuBit.Published_Clock.Microseconds_Now + 5_000_000);
            if (Tag and 16#FFFF_FFFF#) /= Unsigned_64 (Reply_OK) then
               Lock (Meet_Lock'Access);
               for Slot of Pending_Offers loop
                  if Slot.Used and then Slot.Token = Token then
                     Slot := (others => <>);
                     exit;
                  end if;
               end loop;
               if E.Pending_Refs > 0 then
                  E.Pending_Refs := E.Pending_Refs - 1;
               end if;
               Unlock (Meet_Lock'Access);
               return Refused_R;
            end if;
            Lock (Meet_Lock'Access);
            E.Peer_End := System.Null_Address;
            Unlock (Meet_Lock'Access);
            Free (Remote);
            declare
               Out_T : Ticket_Words with Import, Address => Ticket;
            begin
               --  words(0) = 0 signals broker is launcher (or launcher itself).
               Out_T := [0 => M.Words (0), 1 => Key_Hi or LE.Side_Bit, 2 => Key_Lo];
            end;
            return OK;
         end;
      end if;
   end Export_End;

   function Introduce (First, Second : System.Address) return int is
      Key_Hi, Key_Lo : Unsigned_64;
      Stored : Boolean := False;
   begin
      if First = System.Null_Address or else Second = System.Null_Address then
         return Invalid;
      end if;
      --  A child without launch capability cannot broker meetings itself:
      --  delegate pair introduction to its launcher (e.g. WebContent -> Hub
      --  for dedicated worker threads or ImageDecoder <-> Compositor channels).
      if Launch_Service_Handle = 0 and then Launcher_Handle /= 0 then
         declare
            M : aliased Message :=
              (Label => LE.Introduce_Operation, Length => LE.Introduce_Words,
               others => <>);
            Tag : Unsigned_64;
         begin
            Tag := CuBit.Kernel_Calls.Call
              (Call_Endpoint, Launcher_Handle, Word_Of (M'Address), 0,
               CuBit.Published_Clock.Microseconds_Now + 5_000_000);
            if (Tag and 16#FFFF_FFFF#) /= Unsigned_64 (Reply_OK)
              or else M.Length /= 3
            then
               return Refused_R;
            end if;
            declare
               T1 : Ticket_Words with Import, Address => First;
               T2 : Ticket_Words with Import, Address => Second;
               Broker : constant Unsigned_64 := M.Words (0);
            begin
               Key_Hi := M.Words (1);
               Key_Lo := M.Words (2);
               T1 := [0 => Broker, 1 => Key_Hi, 2 => Key_Lo];
               T2 := [0 => Broker, 1 => Key_Hi or LE.Side_Bit, 2 => Key_Lo];
            end;
            return OK;
         end;
      end if;
      if not Ensure_Service_EP then
         return No_Memory;
      end if;
      Start_Dispatcher;
      Generate_Key (Key_Hi, Key_Lo);
      Lock (Meet_Lock'Access);
      for Slot of Meetings loop
         if Slot.Kind = Empty then
            Slot := (Kind => Introduced_Empty, Key_Hi => Key_Hi, Key_Lo => Key_Lo,
                     others => <>);
            Stored := True;
            exit;
         end if;
      end loop;
      Unlock (Meet_Lock'Access);
      if not Stored then
         return No_Memory;
      end if;
      declare
         T1 : Ticket_Words with Import, Address => First;
         T2 : Ticket_Words with Import, Address => Second;
         Me : constant Unsigned_64 := Self_Identity;
      begin
         T1 := [0 => Me, 1 => Key_Hi, 2 => Key_Lo];
         T2 := [0 => Me, 1 => Key_Hi or LE.Side_Bit, 2 => Key_Lo];
      end;
      return OK;
   end Introduce;

   function Meet_Remote
     (Item        : System.Address;
      Key_Hi      : Unsigned_64;
      Key_Lo      : Unsigned_64;
      Deadline_Ms : Unsigned_64;
      Async_Token : Unsigned_64 := 0;
      Matched     : out Boolean) return int;
   function Meet_Remote
     (Item        : System.Address;
      Key_Hi      : Unsigned_64;
      Key_Lo      : Unsigned_64;
      Deadline_Ms : Unsigned_64;
      Async_Token : Unsigned_64 := 0;
      Matched     : out Boolean) return int
   is
      L_Handle : constant Unsigned_64 := Launcher_Handle;
      E : End_Record with Import, Address => Item;
      M : aliased Message :=
        (Label  => LE.Meet_Operation,
         Length => (if Async_Token /= 0 then LE.Meet_Words + 1 else LE.Meet_Words),
         Words  => [Key_Hi, Key_Lo, Async_Token, 0],
         others => <>);
      List : aliased Raw_Transfer_List := [others => 0];
      Header : CA.Transfer_Header with Import, Address => List'Address;
      Tag : Unsigned_64;
      Dl_Us : constant Monotonic_Us := Deadline_To_Us (Monotonic_Ms (Deadline_Ms));
   begin
      Matched := False;
      if L_Handle = 0 then
         return No_Launcher;
      end if;
      if not Ensure_Service_EP then
         return No_Memory;
      end if;
      Header (CA.Sent_Count) := 3;
      Header (CA.Take_Capacity) := 3;
      Set_Copy (List, 1, E.Own_Mem, Read_Only_Memory_Rights);
      Set_Copy (List, 2, E.Own_Waker, Wake_Only_Rights);
      Set_Copy (List, 3, Service_Send, Two_Way_Endpoint_Rights);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, L_Handle, Word_Of (M'Address), Word_Of (List'Address),
         Unsigned_64 (Dl_Us));
      if (Tag and 16#FFFF_FFFF#) = Unsigned_64 (Reply_Timeout) then
         Close_Received_Handles (List);
         return Timed_Out_R;
      elsif (Tag and 16#FFFF_FFFF#) /= Unsigned_64 (Reply_OK) then
         Close_Received_Handles (List);
         return Refused_R;
      elsif Received_Count_Of (List) = 0 then
         if Async_Token /= 0 then
            --  Broker parked this half as Child_Offered (first peer of an
            --  introduced pair): Service_Loop will attach peer via Finish_Meet.
            return OK;
         end if;
         return Refused_R;
      end if;
      declare
         N_Rec   : constant Natural := Received_Count_Of (List);
         P_Mem   : constant Unsigned_64 := Received_Word_At (List, 1);
         P_Waker : constant Unsigned_64 := (if N_Rec >= 2 then Received_Word_At (List, 2) else 0);
         P_Srv   : constant Unsigned_64 := (if N_Rec >= 3 then Received_Word_At (List, 3) else 0);
      begin
         Close_Received_Handles (List, 4);
         Attach_Peer_To_End (Item, M.Words (0), P_Mem, P_Waker, P_Srv);
         Matched := True;
      end;
      return OK;
   end Meet_Remote;

   --  Reply helper for Serve and broker-local Import_Internal.
   procedure Reply_With_Handles
     (Target_Reply : Unsigned_64;
      Peer_Id, Mem_H, Waker_H, Service_H : Unsigned_64;
      Move_Handles : Boolean;
      Delivered : out Boolean);

   function Import_Internal
     (Ticket, Into : System.Address; Deadline : Unsigned_64; Use_Poll : Boolean) return int;
   function Import_Internal
     (Ticket, Into : System.Address; Deadline : Unsigned_64; Use_Poll : Boolean) return int
   is
      T : Ticket_Words with Import, Address => Ticket;
      Broker, Key_Hi, Key_Lo : Unsigned_64;
      Item : System.Address;
      Res : int;
   begin
      if Ticket = System.Null_Address or else Into = System.Null_Address then
         return Invalid;
      end if;
      Broker := T (0);
      Key_Hi := T (1);
      Key_Lo := T (2);
      if Key_Hi = 0 or else Key_Lo = 0 then
         return Invalid;
      end if;
      if not Ensure_Service_EP then
         return No_Memory;
      end if;
      Item := New_End (Inter_Process => True, Use_Poll => Use_Poll);
      if Item = System.Null_Address then
         return No_Memory;
      end if;

      if Broker = Self_Identity then
         --  We are the broker: match Child_Offered, Sibling_Wait, or Introduced_Empty.
         declare
            Base_Hi : constant Unsigned_64 := Key_Hi and not LE.Side_Bit;
            Found_Kind : Meeting_Kind := Empty;
            Child_Id, Child_Tok, Child_Mem, Child_Waker, Child_Srv : Unsigned_64 := 0;
            Saved_Rep : Unsigned_64 := 0;
            E : End_Record with Import, Address => Item;
            Delivered : Boolean := False;
         begin
            Lock (Meet_Lock'Access);
            for Slot of Meetings loop
               if Slot.Key_Hi = Base_Hi and then Slot.Key_Lo = Key_Lo then
                  if Slot.Kind = Child_Offered then
                     Found_Kind := Child_Offered;
                     Child_Id := Slot.Waiter_Id;
                     Child_Tok := Slot.Local_Token;
                     Child_Mem := Slot.Mem_H;
                     Child_Waker := Slot.Waker_H;
                     Child_Srv := Slot.Service_H;
                     Slot := (others => <>);
                     exit;
                  elsif Slot.Kind = Sibling_Wait then
                     Found_Kind := Sibling_Wait;
                     Child_Id := Slot.Waiter_Id;
                     Saved_Rep := Slot.Saved_Reply;
                     Child_Mem := Slot.Mem_H;
                     Child_Waker := Slot.Waker_H;
                     Child_Srv := Slot.Service_H;
                     Slot := (others => <>);
                     exit;
                  elsif Slot.Kind = Introduced_Empty then
                     --  Broker arrived before its child: park as Local_Wait so
                     --  the child's Meet_Operation completes the channel directly.
                     Found_Kind := Introduced_Empty;
                     Slot := (Kind => Local_Wait, Key_Hi => Base_Hi, Key_Lo => Key_Lo,
                              Side_Mask => 0, Local_End => Item, others => <>);
                     E.Pending_Refs := E.Pending_Refs + 1;
                     E.Peer_Is_Child := 1;
                     exit;
                  end if;
               end if;
            end loop;
            Unlock (Meet_Lock'Access);
            if Found_Kind = Empty then
               Release_End_Storage (Item);
               return Not_Here;
            elsif Found_Kind = Introduced_Empty then
               return Store_End (Into, Item);
            end if;
            E.Peer_Is_Child := 1;
            Attach_Peer_To_End (Item, Child_Id, Child_Mem, Child_Waker, Child_Srv);
            if Found_Kind = Child_Offered then
               declare
                  Ignore_Sent : constant Boolean :=
                    Send_Finish_Meet
                      (Child_Srv, Child_Tok, Self_Identity,
                       E.Own_Mem, E.Own_Waker, Service_Send, Move_Handles => False);
                  pragma Unreferenced (Ignore_Sent);
               begin
                  null;
               end;
            else
               Reply_With_Handles
                 (Saved_Rep, Self_Identity,
                  E.Own_Mem, E.Own_Waker, Service_Send,
                  Move_Handles => False, Delivered => Delivered);
               if not Delivered then
                  Close_If_Valid (Saved_Rep);
               end if;
            end if;
            return Store_End (Into, Item);
         end;
      end if;

      declare
         Base_Hi   : constant Unsigned_64 := Key_Hi and not LE.Side_Bit;
         Side      : constant Unsigned_64 := Key_Hi and LE.Side_Bit;
         E         : End_Record with Import, Address => Item;
         Peer_Item : System.Address := System.Null_Address;
         Token     : Unsigned_64 := 0;
         Stored    : Boolean := False;
         Matched   : Boolean := False;
      begin
         --  Check if this same process already parked the opposite side of
         --  this introduced pair (e.g. an in-process worker thread); connect
         --  directly in-process so we never map our own CAP_MEMORY twice.
         Lock (Meet_Lock'Access);
         for Slot of Pending_Offers loop
            if Slot.Used
              and then Slot.Key_Hi = Base_Hi
              and then Slot.Key_Lo = Key_Lo
              and then Slot.Side /= Side
            then
               Peer_Item := Slot.Item;
               Slot := (others => <>);
               exit;
            end if;
         end loop;
         if Peer_Item /= System.Null_Address then
            declare
               PE : End_Record with Import, Address => Peer_Item;
               Me : constant Unsigned_64 := Self_Identity;
            begin
               if PE.Pending_Refs > 0 then
                  PE.Pending_Refs := PE.Pending_Refs - 1;
               end if;
               if Load_32 (PE.Local_Closed'Address, Acquire_Order) /= 0 then
                  Store_32 (E.Peer_Gone'Address, 1, Release_Order);
                  Store_32 (E.Met'Address, 1, Release_Order);
                  if PE.Pending_Refs = 0 then
                     Unlock (Meet_Lock'Access);
                     Release_End_Storage (Peer_Item);
                  else
                     Unlock (Meet_Lock'Access);
                  end if;
               else
                  E.In_Process := 1;
                  E.Peer_Identity := Me;
                  E.Peer_Base := PE.Own_Base;
                  E.Peer_Waker := PE.Own_Waker;
                  E.Peer_End := Peer_Item;
                  E.Pending_Refs := E.Pending_Refs + 1;

                  PE.In_Process := 1;
                  PE.Peer_Identity := Me;
                  PE.Peer_Base := E.Own_Base;
                  PE.Peer_Waker := E.Own_Waker;
                  PE.Peer_End := Item;
                  PE.Pending_Refs := PE.Pending_Refs + 1;

                  Fence (Seq_Cst);
                  Store_32 (E.Met'Address, 1, Release_Order);
                  Store_32 (PE.Met'Address, 1, Release_Order);
                  Signal_Local_End (PE);
                  Unlock (Meet_Lock'Access);
               end if;
            end;
            --  Best-effort release of the broker's parked Child_Offered slot.
            if Launcher_Handle /= 0 then
               declare
                  Cancel_M : aliased Message :=
                    (Label => LE.Cancel_Operation, Length => 2,
                     Words => [Base_Hi, Key_Lo, 0, 0], others => <>);
                  Ignore_Tag : constant Unsigned_64 := CuBit.Kernel_Calls.Call
                    (Call_Endpoint, Launcher_Handle, Word_Of (Cancel_M'Address), 0,
                     CuBit.Published_Clock.Microseconds_Now + 500_000);
                  pragma Unreferenced (Ignore_Tag);
               begin
                  null;
               end;
            end if;
            return Store_End (Into, Item);
         end if;

         --  Register async pending offer so Meet_Operation never blocks if
         --  we are the first side of an introduced pair (e.g. a process that
         --  creates a pair, attaches first, and then sends second to a peer).
         Token := Next_Token_Seq;
         Next_Token_Seq := Next_Token_Seq + 1;
         for Slot of Pending_Offers loop
            if not Slot.Used then
               Slot := (Used => True, Token => Token, Key_Hi => Base_Hi,
                        Key_Lo => Key_Lo, Side => Side, Item => Item);
               E.Pending_Refs := E.Pending_Refs + 1;
               E.Local_Token := Token;
               Stored := True;
               exit;
            end if;
         end loop;
         Unlock (Meet_Lock'Access);
         if not Stored then
            Release_End_Storage (Item);
            return No_Memory;
         end if;

         Res := Meet_Remote (Item, Key_Hi, Key_Lo, Deadline,
                             Async_Token => Token, Matched => Matched);
         if Res /= OK or else Matched then
            Lock (Meet_Lock'Access);
            for Slot of Pending_Offers loop
               if Slot.Used and then Slot.Token = Token then
                  Slot := (others => <>);
                  if E.Pending_Refs > 0 then
                     E.Pending_Refs := E.Pending_Refs - 1;
                  end if;
                  exit;
               end if;
            end loop;
            Unlock (Meet_Lock'Access);
            if Res /= OK then
               Release_End_Storage (Item);
               return Res;
            end if;
         end if;
         return Store_End (Into, Item);
      end;
   end Import_Internal;

   function Import_End (Ticket, Into : System.Address; Deadline : Unsigned_64) return int is
     (Import_Internal (Ticket, Into, Deadline, Use_Poll => False));

   function Import_Poll (Ticket, Into : System.Address; Deadline : Unsigned_64) return int is
     (Import_Internal (Ticket, Into, Deadline, Use_Poll => True));

   --  Reply helper for Serve.
   procedure Reply_With_Handles
     (Target_Reply : Unsigned_64;
      Peer_Id, Mem_H, Waker_H, Service_H : Unsigned_64;
      Move_Handles : Boolean;
      Delivered : out Boolean)
   is
      Reply : aliased Message :=
        (Label => Reply_OK, Length => 1, Words => [Peer_Id, 0, 0, 0], others => <>);
      List : aliased Raw_Transfer_List := [others => 0];
      Header : CA.Transfer_Header with Import, Address => List'Address;
      Count : Unsigned_64 := 0;
      Res : Unsigned_64;
   begin
      if Mem_H /= 0 then
         Count := Count + 1;
         if Move_Handles then
            Set_Move (List, Positive (Count), Mem_H);
         else
            Set_Copy (List, Positive (Count), Mem_H, Read_Only_Memory_Rights);
         end if;
      end if;
      if Waker_H /= 0 then
         Count := Count + 1;
         if Move_Handles then
            Set_Move (List, Positive (Count), Waker_H);
         else
            Set_Copy (List, Positive (Count), Waker_H, Wake_Only_Rights);
         end if;
      end if;
      if Service_H /= 0 then
         Count := Count + 1;
         if Move_Handles then
            Set_Move (List, Positive (Count), Service_H);
         else
            Set_Copy (List, Positive (Count), Service_H, Two_Way_Endpoint_Rights);
         end if;
      end if;
      Header (CA.Sent_Count) := Count;
      Header (CA.Take_Capacity) := 0;
      Res := CuBit.Kernel_Calls.Call
        (Reply_Recv, Target_Reply, Word_Of (Reply'Address), Word_Of (List'Address),
         0, 0, 0, EA.Now);
      Delivered := (if Count > 0 then CA.Is_Handle_Word (Res) else Res = 1);
   end Reply_With_Handles;

   procedure Reply_Error_Current (Code : LE.Refusal);
   procedure Reply_Error_Current (Code : LE.Refusal) is
      Reply : aliased Message :=
        (Label => Reply_Error, Length => 1,
         Words => [LE.Refusal'Enum_Rep (Code), 0, 0, 0], others => <>);
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Kernel_Calls.Call
        (Reply_Recv, EA.Reply_Current, Word_Of (Reply'Address), 0, 0, 0, 0, EA.Now);
   end Reply_Error_Current;

   function Serve (From : Unsigned_64; Message, Transfer : System.Address) return int is
      M : CuBit.Kernel_ABI.Message with Import, Address => Message;
      List : Raw_Transfer_List with Import, Address => Transfer;
   begin
      if M.Authority /= LE.Tag then
         return 0;
      end if;
      if M.Label = LE.Offer_Operation then
         if M.Length /= LE.Offer_Words or else Received_Count_Of (List) < 1 then
            Close_Received_Handles (List);
            Reply_Error_Current (LE.Malformed);
            return 1;
         end if;
         declare
            Key_Hi  : constant Unsigned_64 := M.Words (0) and not LE.Side_Bit;
            Key_Lo  : constant Unsigned_64 := M.Words (1);
            Token   : constant Unsigned_64 := M.Words (2);
            N_Rec   : constant Natural := Received_Count_Of (List);
            C_Mem   : Unsigned_64 := Received_Word_At (List, 1);
            C_Waker : Unsigned_64 := (if N_Rec >= 2 then Received_Word_At (List, 2) else 0);
            C_Srv   : Unsigned_64 := (if N_Rec >= 3 then Received_Word_At (List, 3) else 0);
            Stored  : Boolean := False;
            Reply   : aliased CuBit.Kernel_ABI.Message :=
              (Label => Reply_OK, Length => 1, Words => [Self_Identity, 0, 0, 0], others => <>);
            Ignore  : Unsigned_64;
            pragma Unreferenced (Ignore);
         begin
            Close_Received_Handles (List, 4);
            Lock (Meet_Lock'Access);
            for Slot of Meetings loop
               if Slot.Kind = Empty then
                  Slot := (Kind => Child_Offered, Key_Hi => Key_Hi, Key_Lo => Key_Lo,
                           Side_Mask => M.Words (0) and LE.Side_Bit,
                           Waiter_Id => From, Local_Token => Token,
                           Mem_H => C_Mem, Waker_H => C_Waker, Service_H => C_Srv,
                           others => <>);
                  Stored := True;
                  exit;
               end if;
            end loop;
            Unlock (Meet_Lock'Access);
            if not Stored then
               Close_If_Valid (C_Mem);
               Close_If_Valid (C_Waker);
               Close_If_Valid (C_Srv);
               Reply_Error_Current (LE.Capacity);
               return 1;
            end if;
            Ignore := CuBit.Kernel_Calls.Call
              (Reply_Recv, EA.Reply_Current, Word_Of (Reply'Address), 0, 0, 0, 0, EA.Now);
            return 1;
         end;

      elsif M.Label = LE.Meet_Operation then
         if (M.Length /= LE.Meet_Words and then M.Length /= LE.Meet_Words + 1)
           or else Received_Count_Of (List) < 1
         then
            Close_Received_Handles (List);
            Reply_Error_Current (LE.Malformed);
            return 1;
         end if;
         declare
            Raw_Hi      : constant Unsigned_64 := M.Words (0);
            Base_Hi     : constant Unsigned_64 := Raw_Hi and not LE.Side_Bit;
            Side        : constant Unsigned_64 := Raw_Hi and LE.Side_Bit;
            Async_Token : constant Unsigned_64 :=
              (if M.Length = LE.Meet_Words + 1 then M.Words (2) else 0);
            Key_Lo      : constant Unsigned_64 :=
              (if Base_Hi = LE.Launch_Key then From else M.Words (1));
            N_Rec   : constant Natural := Received_Count_Of (List);
            C_Mem   : Unsigned_64 := Received_Word_At (List, 1);
            C_Waker : Unsigned_64 := (if N_Rec >= 2 then Received_Word_At (List, 2) else 0);
            C_Srv   : Unsigned_64 := (if N_Rec >= 3 then Received_Word_At (List, 3) else 0);
            Matched : Integer := 0;
            Entry_Copy : Meeting_Entry;
            Delivered : Boolean;
         begin
            Close_Received_Handles (List, 4);
            Lock (Meet_Lock'Access);
            for I in Meetings'Range loop
               if Meetings (I).Kind /= Empty and then Meetings (I).Key_Hi = Base_Hi
                 and then Meetings (I).Key_Lo = Key_Lo
               then
                  Matched := I;
                  Entry_Copy := Meetings (I);
                  if Entry_Copy.Kind in Local_Wait | Child_Offered | Sibling_Wait then
                     Meetings (I) := (others => <>);
                  end if;
                  exit;
               end if;
            end loop;

            if Matched = 0 then
               Unlock (Meet_Lock'Access);
               Close_If_Valid (C_Mem);
               Close_If_Valid (C_Waker);
               Close_If_Valid (C_Srv);
               Reply_Error_Current (LE.Not_Introducible);
               return 1;
            end if;

            case Entry_Copy.Kind is
               when Local_Wait =>
                  declare
                     Local_Ptr : constant System.Address := Entry_Copy.Local_End;
                     E : End_Record with Import, Address => Local_Ptr;
                     Own_Mem_H   : constant Unsigned_64 := E.Own_Mem;
                     Own_Waker_H : constant Unsigned_64 := E.Own_Waker;
                     Was_Closed  : constant Boolean :=
                       Load_32 (E.Local_Closed'Address, Acquire_Order) /= 0;
                     Free_Now    : Boolean := False;
                  begin
                     if not Was_Closed then
                        Attach_Peer_To_End (Local_Ptr, From, C_Mem, C_Waker, C_Srv);
                        C_Mem := 0; C_Waker := 0; C_Srv := 0;
                     end if;
                     if E.Pending_Refs > 0 then
                        E.Pending_Refs := E.Pending_Refs - 1;
                     end if;
                     Free_Now := Was_Closed and then E.Pending_Refs = 0;
                     Unlock (Meet_Lock'Access);
                     Close_If_Valid (C_Mem);
                     Close_If_Valid (C_Waker);
                     Close_If_Valid (C_Srv);
                     Reply_With_Handles
                       (EA.Reply_Current, Self_Identity,
                        Own_Mem_H, (if Was_Closed then 0 else Own_Waker_H),
                        (if Was_Closed then 0 else Service_Send),
                        Move_Handles => False, Delivered => Delivered);
                     if Free_Now then
                        Release_End_Storage (Local_Ptr);
                     end if;
                     return 1;
                  end;

               when Child_Offered =>
                  Unlock (Meet_Lock'Access);
                  --  Deliver B's handles to A via A's Service_EP, then reply to B with A's handles.
                  declare
                     Sent_To_A : constant Boolean :=
                       Send_Finish_Meet
                         (Entry_Copy.Service_H, Entry_Copy.Local_Token, From,
                          C_Mem, C_Waker, C_Srv, Move_Handles => True);
                  begin
                     if not Sent_To_A then
                        --  A already exited: close B's handles (not moved).
                        Close_If_Valid (C_Mem);
                        Close_If_Valid (C_Waker);
                        Close_If_Valid (C_Srv);
                     end if;
                  end;
                  Reply_With_Handles
                    (EA.Reply_Current, Entry_Copy.Waiter_Id,
                     Entry_Copy.Mem_H, Entry_Copy.Waker_H, Entry_Copy.Service_H,
                     Move_Handles => True, Delivered => Delivered);
                  if not Delivered then
                     Close_If_Valid (Entry_Copy.Mem_H);
                     Close_If_Valid (Entry_Copy.Waker_H);
                     Close_If_Valid (Entry_Copy.Service_H);
                  end if;
                  return 1;

               when Introduced_Empty =>
                  if Async_Token /= 0 then
                     --  Non-blocking async meet: park as Child_Offered and
                     --  reply immediately so the caller can return and send
                     --  the second ticket to its peer without self-deadlock.
                     Meetings (Matched) :=
                       (Kind => Child_Offered, Key_Hi => Base_Hi, Key_Lo => Key_Lo,
                        Side_Mask => Side, Waiter_Id => From, Local_Token => Async_Token,
                        Mem_H => C_Mem, Waker_H => C_Waker, Service_H => C_Srv,
                        others => <>);
                     Unlock (Meet_Lock'Access);
                     declare
                        Reply : aliased CuBit.Kernel_ABI.Message :=
                          (Label => Reply_OK, Length => 1,
                           Words => [Self_Identity, 0, 0, 0], others => <>);
                        Ignore : Unsigned_64;
                        pragma Unreferenced (Ignore);
                     begin
                        Ignore := CuBit.Kernel_Calls.Call
                          (Reply_Recv, EA.Reply_Current, Word_Of (Reply'Address),
                           0, 0, 0, 0, EA.Now);
                     end;
                     return 1;
                  end if;
                  --  First sibling of an introduced pair (blocking): save its reply handle.
                  declare
                     Saved : constant Unsigned_64 := CuBit.Kernel_Calls.Call
                       (Reply_Recv, EA.Save_Current, 0, 0, 0, 0, 0, EA.Now);
                  begin
                     if not CA.Is_Handle_Word (Saved) then
                        Meetings (Matched) := (others => <>);
                        Unlock (Meet_Lock'Access);
                        Close_If_Valid (C_Mem);
                        Close_If_Valid (C_Waker);
                        Close_If_Valid (C_Srv);
                        Reply_Error_Current (LE.Capacity);
                        return 1;
                     end if;
                     Meetings (Matched) :=
                       (Kind => Sibling_Wait, Key_Hi => Base_Hi, Key_Lo => Key_Lo,
                        Side_Mask => Side, Waiter_Id => From, Saved_Reply => Saved,
                        Mem_H => C_Mem, Waker_H => C_Waker, Service_H => C_Srv,
                        others => <>);
                     Unlock (Meet_Lock'Access);
                     return 1;
                  end;

               when Sibling_Wait =>
                  Unlock (Meet_Lock'Access);
                  --  Second sibling arrived: deliver B's handles to A via Saved_Reply,
                  --  and A's handles to B via Reply_Current.
                  Reply_With_Handles
                    (Entry_Copy.Saved_Reply, From, C_Mem, C_Waker, C_Srv,
                     Move_Handles => True, Delivered => Delivered);
                  if not Delivered then
                     Close_If_Valid (Entry_Copy.Saved_Reply);
                     Close_If_Valid (C_Mem);
                     Close_If_Valid (C_Waker);
                     Close_If_Valid (C_Srv);
                  end if;
                  Reply_With_Handles
                    (EA.Reply_Current, Entry_Copy.Waiter_Id,
                     Entry_Copy.Mem_H, Entry_Copy.Waker_H, Entry_Copy.Service_H,
                     Move_Handles => True, Delivered => Delivered);
                  if not Delivered then
                     Close_If_Valid (Entry_Copy.Mem_H);
                     Close_If_Valid (Entry_Copy.Waker_H);
                     Close_If_Valid (Entry_Copy.Service_H);
                  end if;
                  return 1;

               when Empty =>
                  Unlock (Meet_Lock'Access);
                  Close_If_Valid (C_Mem);
                  Close_If_Valid (C_Waker);
                  Close_If_Valid (C_Srv);
                  Reply_Error_Current (LE.Not_Introducible);
                  return 1;
            end case;
         end;

      elsif M.Label = LE.Introduce_Operation then
         Close_Received_Handles (List);
         if M.Length /= LE.Introduce_Words then
            Reply_Error_Current (LE.Malformed);
            return 1;
         end if;
         declare
            Key_Hi, Key_Lo : Unsigned_64;
            Stored : Boolean := False;
            Reply : aliased CuBit.Kernel_ABI.Message;
            Ignore : Unsigned_64;
            pragma Unreferenced (Ignore);
         begin
            Generate_Key (Key_Hi, Key_Lo);
            Lock (Meet_Lock'Access);
            for Slot of Meetings loop
               if Slot.Kind = Empty then
                  Slot := (Kind => Introduced_Empty, Key_Hi => Key_Hi, Key_Lo => Key_Lo,
                           others => <>);
                  Stored := True;
                  exit;
               end if;
            end loop;
            Unlock (Meet_Lock'Access);
            if not Stored then
               Reply_Error_Current (LE.Capacity);
               return 1;
            end if;
            Reply := (Label => Reply_OK, Length => 3,
                      Words => [Self_Identity, Key_Hi, Key_Lo, 0], others => <>);
            Ignore := CuBit.Kernel_Calls.Call
              (Reply_Recv, EA.Reply_Current, Word_Of (Reply'Address), 0, 0, 0, 0, EA.Now);
            return 1;
         end;

      elsif M.Label = LE.Cancel_Operation then
         Close_Received_Handles (List);
         if M.Length >= 2 then
            declare
               Base_Hi : constant Unsigned_64 := M.Words (0) and not LE.Side_Bit;
               Key_Lo  : constant Unsigned_64 := M.Words (1);
               C_Mem, C_Waker, C_Srv : Unsigned_64 := 0;
               Reply : aliased CuBit.Kernel_ABI.Message :=
                 (Label => Reply_OK, Length => 0, others => <>);
               Ignore : Unsigned_64;
               pragma Unreferenced (Ignore);
            begin
               Lock (Meet_Lock'Access);
               for I in Meetings'Range loop
                  if Meetings (I).Kind = Child_Offered
                    and then Meetings (I).Waiter_Id = From
                    and then Meetings (I).Key_Hi = Base_Hi
                    and then Meetings (I).Key_Lo = Key_Lo
                  then
                     C_Mem   := Meetings (I).Mem_H;
                     C_Waker := Meetings (I).Waker_H;
                     C_Srv   := Meetings (I).Service_H;
                     Meetings (I) := (others => <>);
                     exit;
                  end if;
               end loop;
               Unlock (Meet_Lock'Access);
               Close_If_Valid (C_Mem);
               Close_If_Valid (C_Waker);
               Close_If_Valid (C_Srv);
               Ignore := CuBit.Kernel_Calls.Call
                 (Reply_Recv, EA.Reply_Current, Word_Of (Reply'Address),
                  0, 0, 0, 0, EA.Now);
               return 1;
            end;
         end if;
         Reply_Error_Current (LE.Cancelled);
         return 1;
      end if;
      return 0;
   end Serve;

   ---------------------------------------------------------------------------
   --  Send, Receive, Readable, Writable, Wait, Interrupt, Peer, Close.
   ---------------------------------------------------------------------------
   function Send (Item, Data : System.Address; Length : size_t) return long is
      E : End_Record with Import, Address => Item;
      Prod, Cons : CR.Index;
      Dist : CR.Count;
      Space, To_Write, First, Second : Unsigned_32;
      Offset : Natural;
   begin
      if Item = System.Null_Address or else E.Own_Base = System.Null_Address then
         return long (Invalid);
      elsif Length > 0 and then Data = System.Null_Address then
         return long (Invalid);
      elsif Peer_Closed (E) then
         return long (Ended_R);
      elsif Length = 0 then
         return 0;
      end if;
      Prod := CR.Index (Read_Word (E.Own_Base, Off_Produced));
      Cons := (if E.Peer_Base = System.Null_Address then 0
               else CR.Index (Read_Word (E.Peer_Base, Off_Consumed)));
      Dist := CR.Distance (Cons, Prod);
      Space := (if Dist <= CR.Count (Ring_Size)
                then Unsigned_32 (Ring_Size) - Unsigned_32 (Dist) else 0);
      if Space = 0 then
         if not Check_Peer_Alive (E) then
            return long (Ended_R);
         end if;
         return 0;
      end if;
      To_Write := Unsigned_32 (size_t'Min (Length, size_t (Space)));
      Offset := CR.Position (Prod, Ring_Size);
      First := Unsigned_32'Min (To_Write, Unsigned_32 (Ring_Size) - Unsigned_32 (Offset));
      Memcpy (E.Own_Base + Off_Data + Storage_Offset (Offset), Data, size_t (First));
      Second := To_Write - First;
      if Second > 0 then
         Memcpy (E.Own_Base + Off_Data, Data + Storage_Offset (First), size_t (Second));
      end if;
      Write_Word (E.Own_Base, Off_Produced, Unsigned_32 (Prod + CR.Index (To_Write)));
      Wake_Peer_If_Waiting (E, Unsigned_32 (Readable_Event));
      return long (To_Write);
   end Send;

   function Receive (Item, Data : System.Address; Maximum : size_t) return long is
      E : End_Record with Import, Address => Item;
      Prod, Cons : CR.Index;
      C : CR.Consumer;
      Valid_Idx : Boolean;
      Avail, To_Read, First, Second : Unsigned_32;
      Offset : Natural;
   begin
      if Item = System.Null_Address or else E.Own_Base = System.Null_Address then
         return long (Invalid);
      elsif Maximum > 0 and then Data = System.Null_Address then
         return long (Invalid);
      end if;
      if E.Peer_Base = System.Null_Address then
         if Load_32 (E.Peer_Gone'Address, Acquire_Order) /= 0 then
            return long (Ended_R);
         end if;
         return 0;
      end if;
      Prod := CR.Index (Read_Word (E.Peer_Base, Off_Produced));
      Cons := CR.Index (Read_Word (E.Own_Base, Off_Consumed));
      C := CR.New_Consumer (Ring_Size, Cons);
      CR.Accept_Produced (C, Prod, Valid_Idx);
      Avail := (if Valid_Idx then Unsigned_32 (C.Available) else 0);
      if Avail = 0 then
         if not Check_Peer_Alive (E, Force_Kernel_Probe => False) then
            --  Re-check produced after seeing closed so last bytes are never lost.
            Prod := CR.Index (Read_Word (E.Peer_Base, Off_Produced));
            C := CR.New_Consumer (Ring_Size, Cons);
            CR.Accept_Produced (C, Prod, Valid_Idx);
            Avail := (if Valid_Idx then Unsigned_32 (C.Available) else 0);
            if Avail = 0 then
               return long (Ended_R);
            end if;
         else
            return 0;
         end if;
      end if;
      if Maximum = 0 then
         return 0;
      end if;
      To_Read := Unsigned_32 (size_t'Min (Maximum, size_t (Avail)));
      Offset := CR.Position (Cons, Ring_Size);
      First := Unsigned_32'Min (To_Read, Unsigned_32 (Ring_Size) - Unsigned_32 (Offset));
      Memcpy (Data, E.Peer_Base + Off_Data + Storage_Offset (Offset), size_t (First));
      Second := To_Read - First;
      if Second > 0 then
         Memcpy (Data + Storage_Offset (First), E.Peer_Base + Off_Data, size_t (Second));
      end if;
      Write_Word (E.Own_Base, Off_Consumed, Unsigned_32 (Cons + CR.Index (To_Read)));
      Wake_Peer_If_Waiting (E, Unsigned_32 (Writable_Event));
      return long (To_Read);
   end Receive;

   function Readable (Item : System.Address) return long is
      E : End_Record with Import, Address => Item;
      Avail : Unsigned_32;
   begin
      if Item = System.Null_Address or else E.Own_Base = System.Null_Address then
         return long (Invalid);
      end if;
      Avail := Readable_Bytes (E);
      if Avail = 0 and then not Check_Peer_Alive (E) then
         Avail := Readable_Bytes (E);
         if Avail = 0 then
            return long (Ended_R);
         end if;
      end if;
      return long (Avail);
   end Readable;

   function Writable (Item : System.Address) return long is
      E : End_Record with Import, Address => Item;
   begin
      if Item = System.Null_Address or else E.Own_Base = System.Null_Address then
         return long (Invalid);
      elsif not Check_Peer_Alive (E) then
         return long (Ended_R);
      end if;
      return long (Writable_Bytes (E));
   end Writable;

   procedure Arm_Wait (Item : System.Address; Events : Interfaces.C.unsigned) is
      E : End_Record with Import, Address => Item;
   begin
      if Item = System.Null_Address or else E.Own_Base = System.Null_Address then
         return;
      end if;
      Lock (E.Wait_Lock'Access);
      E.Armed_Mask := Unsigned_32 (Events);
      Publish_Wait_Mask (E);
      Unlock (E.Wait_Lock'Access);
      if Events /= 0 then
         Fence (Seq_Cst);
      end if;
   end Arm_Wait;

   function Wait (Item : System.Address; Events : Interfaces.C.unsigned; Deadline : Unsigned_64)
     return int
   is
      E : End_Record with Import, Address => Item;
      Ready : Interfaces.C.unsigned;
      Dl_Ms : constant Monotonic_Ms := Monotonic_Ms (Deadline);
      Target_Ms, Curr_Ms : Monotonic_Ms;
      Slice_Dl : Monotonic_Us;
      Seq : int := 0;
      Result : int := Timed_Out_R;
      Is_Primary : Boolean;
      Wake_Sec : Boolean;
      Sec_Epoch : Unsigned_32 := 0;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Item = System.Null_Address or else E.Own_Base = System.Null_Address
        or else (Events and not (Readable_Event or Writable_Event or Met_Event)) /= 0
        or else Events = 0
      then
         return Invalid;
      end if;

      --  Fast path: if already interrupted or ready (e.g. a writer checking
      --  CUBIT_CHANNEL_MET while the reader thread is sleeping on READABLE),
      --  return without touching Wait_Lock or Off_Wait_Mask.
      if Exchange_32 (E.Interrupted'Address, 0, Seq_Cst) /= 0 then
         return Interrupted_R;
      end if;
      Ready := Check_Ready (E, Events);
      if Ready /= 0 then
         return int (Ready);
      end if;

      --  Register this waiter's event bits in Off_Wait_Mask via per-bit
      --  refcounts so concurrent reader and writer waits never clobber
      --  each other's wake bits.
      Lock (E.Wait_Lock'Access);
      if (Events and Readable_Event) /= 0 then
         E.Wait_Read_Count := E.Wait_Read_Count + 1;
      end if;
      if (Events and Writable_Event) /= 0 then
         E.Wait_Write_Count := E.Wait_Write_Count + 1;
      end if;
      if (Events and Met_Event) /= 0 then
         E.Wait_Met_Count := E.Wait_Met_Count + 1;
      end if;
      Publish_Wait_Mask (E);
      Unlock (E.Wait_Lock'Access);

      loop
         --  Full barrier after publishing Wait_Mask (Dekker against peer).
         Fence (Seq_Cst);
         if E.Use_Poll_Notif /= 0 then
            Seq := Readiness_Sequence;
         end if;

         if Exchange_32 (E.Interrupted'Address, 0, Seq_Cst) /= 0 then
            Result := Interrupted_R;
            exit;
         end if;

         Ready := Check_Ready (E, Events);
         if Ready /= 0 then
            Result := int (Ready);
            exit;
         end if;

         if not Check_Peer_Alive (E, Force_Kernel_Probe => (Dl_Ms = Now_Ms_Val)) then
            --  Re-check readable once more after peer closed so unread bytes come first.
            if (Events and Readable_Event) /= 0 and then Readable_Bytes (E) > 0 then
               Result := int (Readable_Event);
            else
               Result := Ended_R;
            end if;
            exit;
         end if;

         if Exchange_32 (E.Interrupted'Address, 0, Seq_Cst) /= 0 then
            Result := Interrupted_R;
            exit;
         end if;

         if Dl_Ms = Now_Ms_Val then
            Result := Timed_Out_R;
            exit;
         end if;

         Curr_Ms := Now_Clock_Ms;
         if Dl_Ms /= Forever_Ms and then Curr_Ms >= Dl_Ms then
            Result := Timed_Out_R;
            exit;
         end if;

         if Dl_Ms = Forever_Ms or else Unsigned_64 (Dl_Ms - Curr_Ms) > Wait_Slice_Ms then
            Target_Ms := Curr_Ms + Monotonic_Ms (Wait_Slice_Ms);
         else
            Target_Ms := Dl_Ms;
         end if;
         if E.Use_Poll_Notif /= 0 then
            Net_Wait (Seq, Interfaces.C.unsigned_long (Target_Ms), 0);
         else
            Slice_Dl := Deadline_To_Us (Target_Ms);
            --  CAP_NOTIFICATION_OBJECT accepts one sleeping waiter at a time.
            --  Elect a primary waiter on E.Own_Notif; any concurrent waiter
            --  (e.g. a writer waiting on WRITABLE while the reader waits on
            --  READABLE) sleeps on Secondary_Epoch until the primary wakes.
            Lock (E.Wait_Lock'Access);
            if E.Notif_Busy = 0 then
               E.Notif_Busy := 1;
               Is_Primary := True;
            else
               Is_Primary := False;
               E.Secondary_Count := E.Secondary_Count + 1;
               Sec_Epoch := Load_32 (E.Secondary_Epoch'Address, Acquire_Order);
            end if;
            Unlock (E.Wait_Lock'Access);

            if Is_Primary then
               Ignore := CuBit.Kernel_Calls.Call
                 (Wait_One, NA.Notification, E.Own_Notif, 0, Unsigned_64 (Slice_Dl));
               Lock (E.Wait_Lock'Access);
               E.Notif_Busy := 0;
               Wake_Secondary_Locked (E, Wake_Sec);
               Unlock (E.Wait_Lock'Access);
               if Wake_Sec then
                  Notify_Secondary (E);
               end if;
            else
               Ignore := CuBit.Kernel_Calls.Call
                 (Wait_One, NA.Private_Word,
                  Word_Of (E.Secondary_Epoch'Address), Unsigned_64 (Sec_Epoch),
                  Unsigned_64 (Slice_Dl));
               Lock (E.Wait_Lock'Access);
               E.Secondary_Count := E.Secondary_Count - 1;
               Unlock (E.Wait_Lock'Access);
            end if;
         end if;
      end loop;

      Lock (E.Wait_Lock'Access);
      if (Events and Readable_Event) /= 0 and then E.Wait_Read_Count > 0 then
         E.Wait_Read_Count := E.Wait_Read_Count - 1;
      end if;
      if (Events and Writable_Event) /= 0 and then E.Wait_Write_Count > 0 then
         E.Wait_Write_Count := E.Wait_Write_Count - 1;
      end if;
      if (Events and Met_Event) /= 0 and then E.Wait_Met_Count > 0 then
         E.Wait_Met_Count := E.Wait_Met_Count - 1;
      end if;
      Publish_Wait_Mask (E);
      Unlock (E.Wait_Lock'Access);
      return Result;
   end Wait;

   procedure Interrupt (Item : System.Address) is
      E : End_Record with Import, Address => Item;
   begin
      if Item = System.Null_Address or else E.Own_Base = System.Null_Address then
         return;
      end if;
      Store_32 (E.Interrupted'Address, 1, Seq_Cst);
      Signal_Local_End (E);
   end Interrupt;

   function Peer (Item : System.Address) return Unsigned_64 is
      E : End_Record with Import, Address => Item;
   begin
      if Item = System.Null_Address then
         return 0;
      end if;
      return E.Peer_Identity;
   end Peer;

   procedure Close (Item : System.Address) is
      Free_Now  : Boolean := True;
      Free_Peer : Boolean := False;
      Peer_Ptr  : System.Address := System.Null_Address;
   begin
      if Item = System.Null_Address then
         return;
      end if;
      declare
         E : End_Record with Import, Address => Item;
      begin
         Lock (Meet_Lock'Access);
         if E.Own_Base = System.Null_Address then
            --  Unattached remote placeholder from Open: wake and end its local
            --  end if the local end is still alive.
            if E.Peer_End /= System.Null_Address then
               declare
                  LE_Rec : End_Record with Import, Address => E.Peer_End;
               begin
                  LE_Rec.Peer_End := System.Null_Address;
                  Store_32 (LE_Rec.Peer_Gone'Address, 1, Release_Order);
                  Signal_Local_End (LE_Rec);
               end;
               E.Peer_End := System.Null_Address;
            end if;
            Unlock (Meet_Lock'Access);
            Free (Item);
            return;
         end if;
         Write_Word (E.Own_Base, Off_Closed, 1);
         Store_32 (E.Local_Closed'Address, 1, Release_Order);
         Wake_Peer_If_Waiting (E, Unsigned_32 (Readable_Event or Writable_Event));
         if E.In_Process /= 0 and then E.Peer_End /= System.Null_Address then
            Peer_Ptr := E.Peer_End;
            E.Peer_End := System.Null_Address;
            declare
               PE : End_Record with Import, Address => Peer_Ptr;
            begin
               Store_32 (PE.Peer_Gone'Address, 1, Release_Order);
               Signal_Local_End (PE);
               if PE.Pending_Refs > 0 then
                  PE.Pending_Refs := PE.Pending_Refs - 1;
               end if;
               Free_Peer := Load_32 (PE.Local_Closed'Address, Acquire_Order) /= 0
                            and then PE.Pending_Refs = 0;
            end;
         elsif E.In_Process = 0 and then E.Peer_End /= System.Null_Address then
            --  Unattached remote placeholder still exists: detach so closing or
            --  attaching it later never touches this freed local end.
            declare
               RE : End_Record with Import, Address => E.Peer_End;
            begin
               RE.Peer_End := System.Null_Address;
            end;
            E.Peer_End := System.Null_Address;
         end if;
         Free_Now := E.Pending_Refs = 0;
         Unlock (Meet_Lock'Access);
         if Free_Now then
            Release_End_Storage (Item);
         end if;
         if Free_Peer and then Peer_Ptr /= System.Null_Address then
            Release_End_Storage (Peer_Ptr);
         end if;
      end;
   end Close;

   ---------------------------------------------------------------------------
   --  Shared memory over channels: Share, Share_Forwardable, Derive, Map,
   --  Unmap, Unshare (native CAP_MEMORY via direct Peer_Service_EP).
   ---------------------------------------------------------------------------
   function Deposit_Memory_To_Peer
     (E : End_Record; Grant_Id, Pages, Flags, Mem_H : Unsigned_64;
      Obj_Key : Object_Key_Id; Copy_Rights : Cap_Rights) return int;
   function Deposit_Memory_To_Peer
     (E : End_Record; Grant_Id, Pages, Flags, Mem_H : Unsigned_64;
      Obj_Key : Object_Key_Id; Copy_Rights : Cap_Rights) return int
   is
      M : aliased Message :=
        (Label => LE.Deposit_Mem_Operation, Length => LE.Deposit_Mem_Words,
         Words => [Grant_Id, Pages, Flags, Unsigned_64 (Obj_Key)], others => <>);
      List : aliased Raw_Transfer_List := [others => 0];
      Header : CA.Transfer_Header with Import, Address => List'Address;
      Tag : Unsigned_64;
   begin
      if E.In_Process /= 0 then
         --  In-process pair: wrap/copy locally into Received_Mems directly.
         declare
            Stored : Boolean := False;
         begin
            Lock (Mem_Lock'Access);
            for Slot of Received_Mems loop
               if not Slot.Used then
                  Slot := (Used => True, Sender => Self_Identity, Grant_Id => Grant_Id,
                           Object_Key => Obj_Key, Mem => Mem_H, Pages => Pages,
                           Flags => Flags, others => <>);
                  Stored := True;
                  exit;
               end if;
            end loop;
            Unlock (Mem_Lock'Access);
            return (if Stored then OK else No_Memory);
         end;
      end if;

      if Load_32 (E.Met'Address, Acquire_Order) = 0 or else E.Peer_Service_EP = 0 then
         return Refused_R;
      end if;
      Header (CA.Sent_Count) := 1;
      Header (CA.Take_Capacity) := 0;
      Set_Copy (List, 1, Mem_H, Copy_Rights);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, E.Peer_Service_EP, Word_Of (M'Address), Word_Of (List'Address),
         CuBit.Published_Clock.Microseconds_Now + 5_000_000);
      if (Tag and 16#FFFF_FFFF#) = Unsigned_64 (Reply_OK) then
         return OK;
      end if;
      return Refused_R;
   end Deposit_Memory_To_Peer;

   function Share_Common
     (Item, Address : System.Address; Pages : size_t; Writable : int;
      Forwardable : Boolean; Grant : System.Address) return int;
   function Share_Common
     (Item, Address : System.Address; Pages : size_t; Writable : int;
      Forwardable : Boolean; Grant : System.Address) return int
   is
      E : End_Record with Import, Address => Item;
      Mem_H : Unsigned_64;
      Grant_Id : Unsigned_64;
      Flags : Unsigned_64 := 0;
      Copy_Rights : Cap_Rights := Read_Only_Memory_Rights;
      Res : int;
      Stored : Boolean := False;
   begin
      if Item = System.Null_Address or else Address = System.Null_Address
        or else Grant = System.Null_Address or else Pages = 0
        or else (Word_Of (Address) and 16#FFF#) /= 0
        or else Writable not in 0 | 1
      then
         return Invalid;
      end if;
      if E.In_Process = 0 and then Load_32 (E.Met'Address, Acquire_Order) = 0 then
         return Refused_R;
      end if;
      Mem_H := Wrap_Owned_Memory
        (Address, Unsigned_64 (Pages), Writable => Writable /= 0, Grant => True);
      if Mem_H = 0 then
         return Refused_R;
      end if;
      if Writable /= 0 then
         Flags := Flags or Access_Writable;
         Copy_Rights := Copy_Rights + Cap_Rights (CA.Right_Write);
      end if;
      if Forwardable then
         Flags := Flags or Access_Forwardable;
         Copy_Rights := Copy_Rights + Cap_Rights (CA.Right_Grant);
      end if;

      Lock (Mem_Lock'Access);
      Grant_Id := Fresh_Grant_Id;
      for Slot of Shared_Mems loop
         if not Slot.Used then
            --  For in-process pairs, Received_Mems owns the single handle so
            --  Unshare does not double-close it.
            Slot := (Used => True, Grant_Id => Grant_Id,
                     Mem => (if E.In_Process /= 0 then 0 else Mem_H),
                     Parent_Recv => 0);
            Stored := True;
            exit;
         end if;
      end loop;
      Unlock (Mem_Lock'Access);
      if not Stored then
         Close_If_Valid (Mem_H);
         return No_Memory;
      end if;

      Res := Deposit_Memory_To_Peer
        (E, Grant_Id, Unsigned_64 (Pages), Flags, Mem_H,
         Object_Key_Id (Grant_Id), Copy_Rights);
      if Res /= OK then
         Lock (Mem_Lock'Access);
         for Slot of Shared_Mems loop
            if Slot.Used and then Slot.Grant_Id = Grant_Id then
               Slot := (others => <>);
               exit;
            end if;
         end loop;
         Unlock (Mem_Lock'Access);
         Close_If_Valid (Mem_H);
         return Res;
      end if;

      declare
         Out_G : Unsigned_64 with Import, Address => Grant;
      begin
         Out_G := Grant_Id;
      end;
      return OK;
   end Share_Common;

   function Share (Item, Address : System.Address; Pages : size_t; Writable : int;
                   Grant : System.Address) return int is
     (Share_Common (Item, Address, Pages, Writable, Forwardable => False, Grant => Grant));

   function Share_Forwardable (Item, Address : System.Address; Pages : size_t; Writable : int;
                               Grant : System.Address) return int is
     (Share_Common (Item, Address, Pages, Writable, Forwardable => True, Grant => Grant));

   function Derive (Item : System.Address; Received : Unsigned_64; Pages : size_t;
                    Writable : int; Child : System.Address) return int
   is
      E : End_Record with Import, Address => Item;
      Parent_Mem : Unsigned_64 := 0;
      Parent_Key : Object_Key_Id := 0;
      Child_Id : Unsigned_64 := 0;
      Flags : Unsigned_64 := 0;
      Copy_Rights : Cap_Rights := Read_Only_Memory_Rights;
      Allowed : Boolean := False;
      Stored : Boolean := False;
      Res : int;
   begin
      if Item = System.Null_Address or else Child = System.Null_Address
        or else Received = 0 or else Pages = 0 or else Writable not in 0 | 1
      then
         return Invalid;
      end if;
      if E.In_Process = 0 and then Load_32 (E.Met'Address, Acquire_Order) = 0 then
         return Refused_R;
      end if;
      if Writable /= 0 then
         Flags := Access_Writable;
         Copy_Rights := Copy_Rights + Cap_Rights (CA.Right_Write);
      end if;
      --  Child is never forwardable again (no Right_Grant).
      Lock (Mem_Lock'Access);
      for Slot of Received_Mems loop
         if Slot.Used and then not Slot.Pending_Unmap and then Slot.Grant_Id = Received then
            if (Slot.Flags and Access_Forwardable) /= 0
              and then Unsigned_64 (Pages) <= Slot.Pages
              and then (Writable = 0 or else (Slot.Flags and Access_Writable) /= 0)
              and then Slot.Children < Max_Derived_Children
              and then Slot.Mem /= 0
            then
               Parent_Mem := Slot.Mem;
               Parent_Key := Slot.Object_Key;
               Slot.Children := Slot.Children + 1;
               Allowed := True;
            end if;
            exit;
         end if;
      end loop;
      if Allowed then
         Child_Id := Fresh_Grant_Id;
         for S of Shared_Mems loop
            if not S.Used then
               S := (Used => True, Grant_Id => Child_Id, Mem => 0, Parent_Recv => Received);
               Stored := True;
               exit;
            end if;
         end loop;
         if not Stored then
            for Slot of Received_Mems loop
               if Slot.Used and then Slot.Grant_Id = Received and then Slot.Children > 0 then
                  Slot.Children := Slot.Children - 1;
                  exit;
               end if;
            end loop;
         end if;
      end if;
      Unlock (Mem_Lock'Access);
      if not Allowed then
         return Refused_R;
      elsif not Stored then
         return No_Memory;
      end if;

      Res := Deposit_Memory_To_Peer
        (E, Child_Id, Unsigned_64 (Pages), Flags, Parent_Mem, Parent_Key, Copy_Rights);
      if Res /= OK then
         Lock (Mem_Lock'Access);
         for S of Shared_Mems loop
            if S.Used and then S.Grant_Id = Child_Id then
               S := (others => <>);
               exit;
            end if;
         end loop;
         for Slot of Received_Mems loop
            if Slot.Used and then Slot.Grant_Id = Received and then Slot.Children > 0 then
               Slot.Children := Slot.Children - 1;
               exit;
            end if;
         end loop;
         Unlock (Mem_Lock'Access);
         return Res;
      end if;

      declare
         Out_C : Unsigned_64 with Import, Address => Child;
      begin
         Out_C := Child_Id;
      end;
      return OK;
   end Derive;

   function Map (Item : System.Address; Grant : Unsigned_64; Pages : size_t; Writable : int;
                 Address : System.Address) return int
   is
      E : End_Record with Import, Address => Item;
      Mem_H : Unsigned_64 := 0;
      Target_Idx : Natural := 0;
      Obj_Key : Object_Key_Id := 0;
      Reused_Addr : System.Address := System.Null_Address;
      Mapped_Addr : System.Address := System.Null_Address;
   begin
      if Item = System.Null_Address or else Address = System.Null_Address
        or else Grant = 0 or else Pages = 0 or else Writable not in 0 | 1
      then
         return Invalid;
      end if;
      Lock (Mem_Lock'Access);
      for I in Received_Mems'Range loop
         if Received_Mems (I).Used and then not Received_Mems (I).Pending_Unmap
           and then Received_Mems (I).Grant_Id = Grant
           and then Received_Mems (I).Sender = E.Peer_Identity
         then
            if not Received_Mems (I).Mapped
              and then Unsigned_64 (Pages) <= Received_Mems (I).Pages
              and then (Writable = 0 or else (Received_Mems (I).Flags and Access_Writable) /= 0)
            then
               Target_Idx := I;
               Obj_Key := Received_Mems (I).Object_Key;
               Mem_H := Received_Mems (I).Mem;
            end if;
            exit;
         end if;
      end loop;
      if Target_Idx = 0 or else Mem_H = 0 then
         Unlock (Mem_Lock'Access);
         return Refused_R;
      end if;
      --  If this process already has a live mapping of the same underlying
      --  CAP_MEMORY object (kernel Map_Begin allows at most one mapping per
      --  (Object, Holder)), reuse that mapping with an alias reference.
      if Obj_Key /= 0 then
         for P in Received_Mems'Range loop
            if P /= Target_Idx and then Received_Mems (P).Used
              and then Received_Mems (P).Mapped
              and then Received_Mems (P).Alias_Of = 0
              and then Received_Mems (P).Object_Key = Obj_Key
              and then Received_Mems (P).Mapped_Addr /= System.Null_Address
              and then (Received_Mems (P).Mapped_Writable or else Writable = 0)
            then
               Received_Mems (P).Alias_Count := Received_Mems (P).Alias_Count + 1;
               Received_Mems (Target_Idx).Mapped := True;
               Received_Mems (Target_Idx).Mapped_Writable := Writable /= 0;
               Received_Mems (Target_Idx).Mapped_Addr := Received_Mems (P).Mapped_Addr;
               Received_Mems (Target_Idx).Alias_Of := Received_Mems (P).Grant_Id;
               Reused_Addr := Received_Mems (P).Mapped_Addr;
               exit;
            end if;
         end loop;
      end if;
      if Reused_Addr /= System.Null_Address then
         Unlock (Mem_Lock'Access);
         declare
            Out_Addr : System.Address with Import, Address => Address;
         begin
            Out_Addr := Reused_Addr;
         end;
         return OK;
      end if;
      Received_Mems (Target_Idx).Mapped := True;
      Unlock (Mem_Lock'Access);

      Mapped_Addr := Map_Memory (Mem_H, Writable => Writable /= 0);
      Lock (Mem_Lock'Access);
      if Mapped_Addr = System.Null_Address then
         if Received_Mems (Target_Idx).Used and then Received_Mems (Target_Idx).Grant_Id = Grant then
            Received_Mems (Target_Idx).Mapped := False;
         end if;
         Unlock (Mem_Lock'Access);
         return Refused_R;
      end if;
      if Received_Mems (Target_Idx).Used and then Received_Mems (Target_Idx).Grant_Id = Grant then
         Received_Mems (Target_Idx).Mapped_Addr := Mapped_Addr;
         Received_Mems (Target_Idx).Mapped_Writable := Writable /= 0;
      end if;
      Unlock (Mem_Lock'Access);
      declare
         Out_Addr : System.Address with Import, Address => Address;
      begin
         Out_Addr := Mapped_Addr;
      end;
      return OK;
   end Map;

   function Unmap (Grant : Unsigned_64) return int is
      Unmap_Mem      : Unsigned_64 := 0;
      Close_Only_Mem : Unsigned_64 := 0;
      Found          : Boolean := False;
   begin
      if Grant = 0 then
         return Invalid;
      end if;
      Lock (Mem_Lock'Access);
      for I in Received_Mems'Range loop
         if Received_Mems (I).Used and then not Received_Mems (I).Pending_Unmap
           and then Received_Mems (I).Grant_Id = Grant
         then
            Found := True;
            if Received_Mems (I).Alias_Of /= 0 then
               declare
                  Primary_Grant : constant Unsigned_64 := Received_Mems (I).Alias_Of;
               begin
                  Close_Only_Mem := Received_Mems (I).Mem;
                  Received_Mems (I) := (others => <>);
                  for P in Received_Mems'Range loop
                     if Received_Mems (P).Used and then Received_Mems (P).Grant_Id = Primary_Grant then
                        if Received_Mems (P).Alias_Count > 0 then
                           Received_Mems (P).Alias_Count := Received_Mems (P).Alias_Count - 1;
                        end if;
                        if Received_Mems (P).Pending_Unmap and then Received_Mems (P).Alias_Count = 0 then
                           Unmap_Mem := Received_Mems (P).Mem;
                           Received_Mems (P) := (others => <>);
                        end if;
                        exit;
                     end if;
                  end loop;
               end;
            elsif Received_Mems (I).Alias_Count > 0 then
               Received_Mems (I).Pending_Unmap := True;
            else
               if Received_Mems (I).Mapped then
                  Unmap_Mem := Received_Mems (I).Mem;
               else
                  Close_Only_Mem := Received_Mems (I).Mem;
               end if;
               Received_Mems (I) := (others => <>);
            end if;
            exit;
         end if;
      end loop;
      Unlock (Mem_Lock'Access);
      if not Found then
         return Refused_R;
      end if;
      if Unmap_Mem /= 0 then
         Unmap_Memory (Unmap_Mem);
         Close_If_Valid (Unmap_Mem);
      end if;
      if Close_Only_Mem /= 0 then
         Close_If_Valid (Close_Only_Mem);
      end if;
      return OK;
   end Unmap;

   function Unshare (Grant : Unsigned_64) return int is
      Mem_H : Unsigned_64 := 0;
      Parent_R : Unsigned_64 := 0;
      Found : Boolean := False;
   begin
      if Grant = 0 then
         return Invalid;
      end if;
      Lock (Mem_Lock'Access);
      for Slot of Shared_Mems loop
         if Slot.Used and then Slot.Grant_Id = Grant then
            Mem_H := Slot.Mem;
            Parent_R := Slot.Parent_Recv;
            Slot := (others => <>);
            Found := True;
            exit;
         end if;
      end loop;
      if Parent_R /= 0 then
         for Slot of Received_Mems loop
            if Slot.Used and then Slot.Grant_Id = Parent_R and then Slot.Children > 0 then
               Slot.Children := Slot.Children - 1;
               exit;
            end if;
         end loop;
      end if;
      Unlock (Mem_Lock'Access);
      if not Found then
         return Refused_R;
      end if;
      Close_If_Valid (Mem_H);
      return OK;
   end Unshare;

   ---------------------------------------------------------------------------
   --  Launching a program with its launch channel.
   ---------------------------------------------------------------------------
   function Launch
     (Program, Arguments, Places : System.Address; Places_Length : size_t;
      Parameters : System.Address; Parameters_Length : size_t;
      Child, Channel : System.Address) return int
   is
      Item : System.Address;
      Started : aliased CuBit.Libc_Process.Launched_Child := (others => <>);
      Error : int;
      Stored : Boolean := False;
   begin
      if Program = System.Null_Address or else Child = System.Null_Address
        or else Channel = System.Null_Address
      then
         return CuBit.Libc_ABI.EINVAL;
      end if;
      if not Ensure_Service_EP then
         return CuBit.Libc_ABI.ENOMEM;
      end if;
      Item := New_End (Inter_Process => True);
      if Item = System.Null_Address then
         return CuBit.Libc_ABI.ENOMEM;
      end if;
      Start_Dispatcher;
      Error := CuBit.Libc_Process.Launch_Program
        (Program, Arguments, Places, Places_Length, Parameters, Parameters_Length,
         Started'Address);
      if Error /= 0 then
         Release_End_Storage (Item);
         return Error;
      end if;
      declare
         C : CuBit.Libc_Process.Launched_Child with Import, Address => Child;
         E : End_Record with Import, Address => Item;
      begin
         C := Started;
         E.Peer_Is_Child := 1;
         E.Peer_Identity := Started.Identity;
         Lock (Meet_Lock'Access);
         for Slot of Meetings loop
            if Slot.Kind = Empty then
               Slot := (Kind => Local_Wait, Key_Hi => LE.Launch_Key, Key_Lo => Started.Identity,
                        Side_Mask => 0, Local_End => Item, others => <>);
               E.Pending_Refs := E.Pending_Refs + 1;
               Stored := True;
               exit;
            end if;
         end loop;
         Unlock (Meet_Lock'Access);
         if not Stored then
            Release_End_Storage (Item);
            return CuBit.Libc_ABI.ENOMEM;
         end if;
      end;
      return Store_End (Channel, Item);
   end Launch;

   function Launcher (Into : System.Address; Deadline : Unsigned_64) return int is
      Item    : System.Address;
      Res     : int;
      Matched : Boolean := False;
   begin
      if Into = System.Null_Address then
         return Invalid;
      elsif Launcher_Handle = 0 then
         return No_Launcher;
      end if;
      Item := New_End (Inter_Process => True);
      if Item = System.Null_Address then
         return No_Memory;
      end if;
      Res := Meet_Remote (Item, LE.Launch_Key or LE.Side_Bit, Self_Identity, Deadline,
                          Async_Token => 0, Matched => Matched);
      if Res /= OK or else not Matched then
         Release_End_Storage (Item);
         return (if Res /= OK then Res else Refused_R);
      end if;
      return Store_End (Into, Item);
   end Launcher;

   function Child_Identity (Child : System.Address) return Unsigned_64;
   function Child_Identity (Child : System.Address) return Unsigned_64 is
      C : constant CuBit.Libc_Process.Launched_Child with Import, Address => Child;
   begin
      return C.Identity;
   end Child_Identity;

   function Child_PID (Child : System.Address) return int is
     (if Child = System.Null_Address then 0
      else CuBit.Libc_Process.Child_PID (Child_Identity (Child)));

   Child_Running : constant int := 1;
   Child_Exited  : constant int := 2;
   Child_Stopped : constant int := 3;
   Exit_Poll_Us  : constant Monotonic_Us := 1_000;

   function Child_Wait (Child : System.Address; Deadline : Unsigned_64; Code : System.Address)
     return int
   is
      Dl_Ms  : constant Monotonic_Ms := Monotonic_Ms (Deadline);
      Status : aliased int := 0;
      Found  : int;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Child = System.Null_Address or else Child_Identity (Child) = 0 then
         return CuBit.Libc_ABI.EINVAL;
      end if;
      loop
         Found := CuBit.Libc_Process.Wait_Identity
           (Child_Identity (Child), Status'Address,
            (if Dl_Ms = Forever_Ms then 0 else CuBit.Libc_ABI.WNOHANG));
         if Found > 0 then
            if Code /= System.Null_Address then
               declare
                  Result : long with Import, Address => Code;
               begin
                  Result := long ((Status / 256) mod 256);
               end;
            end if;
            return (if Status mod 128 = 0 then Child_Exited else Child_Stopped);
         elsif Found < 0 then
            return Child_Stopped;
         elsif Dl_Ms = Now_Ms_Val or else Now_Clock_Ms >= Dl_Ms then
            return Child_Running;
         end if;
         Ignore := CuBit.Kernel_Calls.Call
           (Wait_One, NA.Timer, 0, 0, Unsigned_64 (Now_Clock_Us + Exit_Poll_Us));
      end loop;
   end Child_Wait;

   function Control (Child : System.Address; Request : Unsigned_64) return int;
   function Control (Child : System.Address; Request : Unsigned_64) return int is
      C : constant CuBit.Libc_Process.Launched_Child with Import, Address => Child;
   begin
      return CuBit.Libc_Process.Control_Child (C.Handle, Request);
   end Control;

   function Child_Request_Stop (Child : System.Address) return int is
     (if Child = System.Null_Address then CuBit.Libc_ABI.EINVAL
      else Control (Child, CuBit.Libc_Process.Ask_Stop));

   function Child_Kill (Child : System.Address) return int is
     (if Child = System.Null_Address then CuBit.Libc_ABI.EINVAL
      else Control (Child, CuBit.Libc_Process.End_Now));

end CuBit.Libc_Channels;
