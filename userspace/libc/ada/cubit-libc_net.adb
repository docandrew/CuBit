------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Capability_ABI;
with Memory_Object_ABI;
with Notification_ABI;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Libc_ABI; use CuBit.Libc_ABI;
with CuBit.Libc_Imports;
with CuBit.Channel_Rings;
with CuBit.Datagram_Rings;
with CuBit.Net_Channel_Layout;
with CuBit.Net_Control_Queues;
with CuBit.Libc_Net_Addresses; use CuBit.Libc_Net_Addresses;
with CuBit.Libc_Net_Targets;
with CuBit.Libc_Socket_Addresses;

with CuBit.Libc_Startup;
with CuBit.Startup_Tables;
package body CuBit.Libc_Net is

   --  No endpoint (a handle word is never zero).
   No_Endpoint : constant Unsigned_64 := 0;

   package K renames CuBit.Kernel_ABI;
   package Rings renames CuBit.Channel_Rings;
   package Layout renames CuBit.Net_Channel_Layout;
   package NCQ renames CuBit.Net_Control_Queues;
   package Targets renames CuBit.Libc_Net_Targets;

   use type Interfaces.C.int;
   use type Interfaces.C.long;
   use type Interfaces.C.size_t;
   use type Interfaces.C.unsigned;
   use type Interfaces.C.unsigned_long;
   use type System.Address;
   use type CuBit.Datagram_Rings.Put_Result;

   --  netstack's SHUT by message (kernel/src/ipc_labels.ads; tests/libc-ada).
   OP_NET_SHUT : constant := 16#0423#;

   Ring_Bytes : constant := 64 * 1_024;
   Buffer_Bytes : constant := Layout.Header_Bytes + 2 * Ring_Bytes;
   Arena_Buffers : constant := 16;                --  sockets per arena
   Maximum_Arenas : constant := (Layout.Maximum_Wait_Bit + 1) / Arena_Buffers;
   Offers : constant := 4;                        --  a listener's offered sockets
   Maximum_Scopes : constant := 16;
   subtype Wait_Bit is Natural range 0 .. Layout.Maximum_Wait_Bit;
   Shut_Token : constant Unsigned_64 := 2 ** 63;   --  SHUT completions carry it
   Bit_Mask : constant Unsigned_64 := 16#FF#;
   Forever : constant unsigned_long := unsigned_long'Last;

   function To_Address (Value : Unsigned_64) return System.Address is
     (System.Storage_Elements.To_Address (Integer_Address (Value)));
   function Value_Of (Where : System.Address) return Unsigned_64 is
     (Unsigned_64 (To_Integer (Where)));
   function Error (Value : int) return long is (-long (Value));

   function Kernel (Number : K.System_Call; A0, A1, A2, A3, A4, A5, A6 : Unsigned_64 := 0)
     return Unsigned_64 renames CuBit.Kernel_Calls.Call;

   procedure Compiler_Barrier;
   procedure Compiler_Barrier is
   begin
      Asm ("", Clobber => "memory", Volatile => True);
   end Compiler_Barrier;

   procedure Full_Fence;
   procedure Full_Fence is
   begin
      Asm ("mfence", Clobber => "memory", Volatile => True);
   end Full_Fence;

   subtype Lock_Word is CuBit.Libc_Imports.Lock_Word;
   procedure Lock (Word : access Lock_Word) renames CuBit.Libc_Imports.Lock;
   procedure Unlock (Word : access Lock_Word) renames CuBit.Libc_Imports.Unlock;

   function Calloc (Count, Size : size_t) return System.Address
   with Import, Convention => C, External_Name => "calloc";
   procedure Free (Memory : System.Address)
   with Import, Convention => C, External_Name => "free";
   function Mmap
     (Address : System.Address; Length : size_t; Protection, Flags : int;
      Descriptor : int; Offset : long) return System.Address
   with Import, Convention => C, External_Name => "mmap";
   function Munmap (Address : System.Address; Length : size_t) return int
   with Import, Convention => C, External_Name => "munmap";

   --  The readiness futex (CuBit.Libc_Descriptors).
   procedure Readiness_Changed
   with Import, Convention => C, External_Name => "__cubit_readiness_changed";
   function Readiness_Sequence return int
   with Import, Convention => C, External_Name => "__cubit_readiness_seq";
   procedure Readiness_Wait (Sequence : int; Deadline : unsigned_long)
   with Import, Convention => C, External_Name => "__cubit_readiness_wait";

   --  musl's own: a numeric address (src/network/lookup_ipliteral.c).
   function Lookup_IP_Literal (Result, Name : System.Address; Family : int) return int
   with Import, Convention => C, External_Name => "__lookup_ipliteral";

   function Map_Pages (Bytes : size_t) return Unsigned_64;
   function Map_Pages (Bytes : size_t) return Unsigned_64 is
      Area : constant System.Address :=
        Mmap (System.Null_Address, Bytes, int (PROT_READ + PROT_WRITE),
              int (MAP_PRIVATE + MAP_ANONYMOUS), -1, 0);
   begin
      return (if Area = CuBit.Libc_Imports.MAP_FAILED then 0 else Value_Of (Area));
   end Map_Pages;

   procedure Unmap (Area : Unsigned_64; Bytes : size_t);
   procedure Unmap (Area : Unsigned_64; Bytes : size_t) is
      Ignore : int;
   begin
      if Area /= 0 then
         Ignore := Munmap (To_Address (Area), Bytes);
      end if;
   end Unmap;

   --  A message to netstack through the endpoint in Slot: its reply label
   --  (0 if the call failed) and words.
   type Words is array (0 .. 3) of Unsigned_64;
   function Call (Slot : Unsigned_64; Label : Unsigned_32; Length : Unsigned_8;
                  W0, W1, W2, W3 : Unsigned_64; Reply : out Words) return Unsigned_32;
   function Call (Slot : Unsigned_64; Label : Unsigned_32; Length : Unsigned_8;
                  W0, W1, W2, W3 : Unsigned_64; Reply : out Words) return Unsigned_32
   is
      M : aliased K.Message :=
        (Label => Label, Length => Length, Words => [W0, W1, W2, W3], others => <>);
      Tag : constant Unsigned_64 :=
        Kernel (K.Call_Endpoint, Slot, Value_Of (M'Address), 0, CuBit.Kernel_ABI.Forever);
   begin
      Reply := Words (M.Words);
      return (if Tag = K.Failed then 0 else Unsigned_32 (Tag and 16#FFFF_FFFF#));
   end Call;

   --  Notification handles for netstack (dedicated, not thread-bound, so
   --  multi-threaded callers never steal each other's thread wakes).
   Waker_Lock      : aliased Lock_Word := 0;
   Net_Wait_Handle : Unsigned_64 := 0;
   Self_Waker      : Unsigned_64 := 0;
   Netstack_Waker  : Unsigned_64 := 0;

   procedure Ensure_Net_Wait;
   procedure Ensure_Net_Wait is
      Self_Proc : Unsigned_64;
      M : aliased K.Message;
      Tag : Unsigned_64;
   begin
      Lock (Waker_Lock'Access);
      if Net_Wait_Handle = 0 then
         Self_Proc := CuBit.Libc_Startup.Granted
           (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process);
         if Self_Proc /= 0 then
            M := (Label => Unsigned_32 (Notification_ABI.Create_Label), Length => 4,
                  Words => [0, 0, 0, 0], others => <>);
            Tag := Kernel (K.Call_Endpoint, Self_Proc, Value_Of (M'Address), 0, K.Forever);
            if Tag /= 0 and then Tag /= K.Failed and then M.Length = 4 and then M.Words (0) = 0 then
               Net_Wait_Handle := M.Words (1);
               M := (Label => Unsigned_32 (Notification_ABI.Mint_Wake_Label), Length => 4,
                     Words => [2, 0, 0, 0], others => <>);
               Tag := Kernel (K.Call_Endpoint, Net_Wait_Handle, Value_Of (M'Address), 0, K.Forever);
               if Tag /= 0 and then Tag /= K.Failed and then M.Length = 4 and then M.Words (0) = 0 then
                  Self_Waker := M.Words (1);
               end if;
            end if;
         end if;
      end if;
      Unlock (Waker_Lock'Access);
   end Ensure_Net_Wait;

   function Mint_Net_Waker return Unsigned_64;
   function Mint_Net_Waker return Unsigned_64 is
      M : aliased K.Message;
      Tag : Unsigned_64;
      Result : Unsigned_64 := 0;
   begin
      Ensure_Net_Wait;
      Lock (Waker_Lock'Access);
      if Net_Wait_Handle /= 0 then
         M := (Label => Unsigned_32 (Notification_ABI.Mint_Wake_Label), Length => 4,
               Words => [1, 0, 0, 0], others => <>);
         Tag := Kernel (K.Call_Endpoint, Net_Wait_Handle, Value_Of (M'Address), 0, K.Forever);
         if Tag /= 0 and then Tag /= K.Failed and then M.Length = 4 and then M.Words (0) = 0 then
            Result := M.Words (1);
         end if;
      end if;
      Unlock (Waker_Lock'Access);
      return Result;
   end Mint_Net_Waker;

   function Mint_Poll_Waker return Unsigned_64 is
      M : aliased K.Message;
      Tag : Unsigned_64;
      Result : Unsigned_64 := 0;
   begin
      Ensure_Net_Wait;
      Lock (Waker_Lock'Access);
      if Net_Wait_Handle /= 0 then
         --  Badge 4, Grant => 1 so the waker can be transferred to a channel peer.
         M := (Label => Unsigned_32 (Notification_ABI.Mint_Wake_Label), Length => 2,
               Words => [4, 1, 0, 0], others => <>);
         Tag := Kernel (K.Call_Endpoint, Net_Wait_Handle, Value_Of (M'Address), 0, K.Forever);
         if Tag /= 0 and then Tag /= K.Failed and then M.Words (0) = 0 and then M.Words (1) /= 0 then
            Result := M.Words (1);
         end if;
      end if;
      Unlock (Waker_Lock'Access);
      return Result;
   end Mint_Poll_Waker;

   procedure Remember_Netstack_Waker (W : Unsigned_64);
   procedure Remember_Netstack_Waker (W : Unsigned_64) is
      Ignore : Unsigned_64;
   begin
      if W = 0 then
         return;
      end if;
      Lock (Waker_Lock'Access);
      if Netstack_Waker = 0 then
         Netstack_Waker := W;
         Unlock (Waker_Lock'Access);
      else
         Unlock (Waker_Lock'Access);
         Ignore := Kernel (K.Close_Handle, W);
      end if;
   end Remember_Netstack_Waker;

   procedure Wake_Netstack;
   procedure Wake_Netstack is
      W : Unsigned_64;
      Ignore : Unsigned_64;
   begin
      Lock (Waker_Lock'Access);
      W := Netstack_Waker;
      Unlock (Waker_Lock'Access);
      if W /= 0 then
         Ignore := Kernel (K.Wake, Notification_ABI.Notification, W, Notification_ABI.Wake_Default);
      end if;
   end Wake_Netstack;

   procedure Wake_Self;
   procedure Wake_Self is
      W : Unsigned_64;
      Ignore : Unsigned_64;
   begin
      Lock (Waker_Lock'Access);
      W := Self_Waker;
      Unlock (Waker_Lock'Access);
      if W /= 0 then
         Ignore := Kernel (K.Wake, Notification_ABI.Notification, W, Notification_ABI.Wake_Default);
      end if;
   end Wake_Self;

   function Call_With_Waker
     (Slot : Unsigned_64; Label : Unsigned_32; Length : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64; Send_Waker : Unsigned_64; Reply : out Words;
      Send_Mem : Unsigned_64 := 0) return Unsigned_32;
   function Call_With_Waker
     (Slot : Unsigned_64; Label : Unsigned_32; Length : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64; Send_Waker : Unsigned_64; Reply : out Words;
      Send_Mem : Unsigned_64 := 0) return Unsigned_32
   is
      M : aliased K.Message :=
        (Label => Label, Length => Length, Words => [W0, W1, W2, W3], others => <>);
      Raw_List : aliased array (1 .. Capability_ABI.Transfer_List_Bytes / 8) of Unsigned_64 := [others => 0];
      Header : Capability_ABI.Transfer_Header with Import, Address => Raw_List'Address;
      Entries : array (1 .. Capability_ABI.Max_Message_Handles) of Capability_ABI.Derivation
        with Import, Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Entries_Offset);
      Words_Out : array (1 .. Capability_ABI.Max_Message_Handles) of Unsigned_64
        with Import, Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Words_Offset);
      Count : Natural := 0;
      Tag, Ignore : Unsigned_64;
   begin
      Header (Capability_ABI.Take_Capacity) := 1;
      if Send_Waker /= 0 then
         Count := Count + 1;
         Entries (Count) (Capability_ABI.Source) := Send_Waker;
      end if;
      if Send_Mem /= 0 then
         Count := Count + 1;
         Entries (Count) :=
           [Capability_ABI.Source => Send_Mem,
            Capability_ABI.Rights => Capability_ABI.Right_Read + Capability_ABI.Right_Write,
            Capability_ABI.Flags  => Capability_ABI.Copy_Handle,
            Capability_ABI.Tag    => 0,
            Capability_ABI.Base   => 0,
            Capability_ABI.Length => 0];
      end if;
      Header (Capability_ABI.Sent_Count) := Unsigned_64 (Count);
      Tag := Kernel (K.Call_Endpoint, Slot, Value_Of (M'Address),
                     Value_Of (Raw_List'Address), CuBit.Kernel_ABI.Forever);
      if Send_Waker /= 0
        and then Header (Capability_ABI.Outcome) /= Unsigned_64 (Capability_ABI.Call_Outcome'Enum_Rep (Capability_ABI.Answered))
      then
         Ignore := Kernel (K.Close_Handle, Send_Waker);
      end if;
      if Header (Capability_ABI.Received_Count) >= 1 then
         Remember_Netstack_Waker (Words_Out (1));
      end if;
      Reply := Words (M.Words);
      return (if Tag = K.Failed then 0 else Unsigned_32 (Tag and 16#FFFF_FFFF#));
   end Call_With_Waker;

   function Create_Shared_Memory
     (Pages : Unsigned_64; Mem_Handle, Mapped : out Unsigned_64) return Boolean;
   function Create_Shared_Memory
     (Pages : Unsigned_64; Mem_Handle, Mapped : out Unsigned_64) return Boolean
   is
      Self_Proc : constant Unsigned_64 := CuBit.Libc_Startup.Granted
        (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process);
      M : aliased K.Message;
      Tag, Ignore : Unsigned_64;
   begin
      Mem_Handle := 0;
      Mapped := 0;
      if Self_Proc = 0 then
         return False;
      end if;
      M := (Label => Unsigned_32 (Memory_Object_ABI.Create_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Create_Words),
            Words => [Pages,
                      Memory_Object_ABI.Right_Read + Memory_Object_ABI.Right_Write
                      + Memory_Object_ABI.Right_Grant, 0, 0],
            others => <>);
      Tag := Kernel (K.Call_Endpoint, Self_Proc, Value_Of (M'Address), 0, K.Forever);
      if Tag = 0 or else Tag = K.Failed
        or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         return False;
      end if;
      Mem_Handle := M.Words (Memory_Object_ABI.Value_Word);
      M := (Label => Unsigned_32 (Memory_Object_ABI.Map_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Map_Words),
            Words => [Memory_Object_ABI.Map_Read_Write, 0, 0, 0],
            others => <>);
      Tag := Kernel (K.Call_Endpoint, Mem_Handle, Value_Of (M'Address), 0, K.Forever);
      if Tag = 0 or else Tag = K.Failed
        or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         Ignore := Kernel (K.Close_Handle, Mem_Handle);
         Mem_Handle := 0;
         return False;
      end if;
      Mapped := M.Words (Memory_Object_ABI.Value_Word);
      return Mapped /= 0;
   end Create_Shared_Memory;

   ---------------------------------------------------------------------------
   --  Scopes: each netstack endpoint among the program's capabilities, and
   --  what netstack says its scope allows.
   ---------------------------------------------------------------------------
   Scopes : array (1 .. Maximum_Scopes) of Scope;
   pragma Suppress_Initialization (Scopes);
   Scope_Count : Natural range 0 .. Maximum_Scopes := 0;
   Scopes_Known : Boolean := False;
   Scopes_Lock : aliased Lock_Word := 0;

   procedure Discover_Scopes;
   procedure Discover_Scopes is
      Scope_Handle : Unsigned_64;
      Reply : Words;
      Found : Scope;
      Valid : Boolean;
   begin
      Lock (Scopes_Lock'Access);
      if not Scopes_Known then
         --  Every network scope its launcher granted (startup kind
         --  Network): one endpoint to netstack per scope.
         for I in 1 .. CuBit.Libc_Startup.Entry_Count loop
            exit when Scope_Count = Maximum_Scopes;
            Scope_Handle := CuBit.Libc_Startup.Handle_At (I, CuBit.Startup_Tables.Network);
            if Scope_Handle /= 0
              and then Call (Scope_Handle, Layout.OP_NET_SCOPE, 0, 0, 0, 0, 0, Reply) = K.Reply_OK
            then
               Decode (Scope_Handle, Reply (0), Reply (1), Reply (2), Found, Valid);
               if Valid then
                  Scope_Count := Scope_Count + 1;
                  Scopes (Scope_Count) := Found;
               end if;
            end if;
         end loop;
         Scopes_Known := True;
      end if;
      Unlock (Scopes_Lock'Access);
   end Discover_Scopes;

   --  The endpoint of a scope allowing Action on Target (or a name) and
   --  Port, or -1.
   function Scope_Slot (Action : Unsigned_8; Named : Boolean; Target : Address;
                        Port : Unsigned_16) return Unsigned_64;
   function Scope_Slot (Action : Unsigned_8; Named : Boolean; Target : Address;
                        Port : Unsigned_16) return Unsigned_64 is
   begin
      Discover_Scopes;
      for I in 1 .. Scope_Count loop
         if Allows (Scopes (I), Action, Named, Target, Port) then
            return Scopes (I).Slot;
         end if;
      end loop;
      return No_Endpoint;
   end Scope_Slot;

   --  An endpoint for the process's own requests (arenas, WAIT, KICK).
   function Any_Slot return Unsigned_64;
   function Any_Slot return Unsigned_64 is
   begin
      Discover_Scopes;
      return (if Scope_Count > 0 then Scopes (1).Slot else No_Endpoint);
   end Any_Slot;

   --  The endpoint of a scope allowing Action to Port at Target: one whose
   --  prefix covers it, else one that may name hosts (netstack then checks
   --  the address was resolved under a name: its name bindings), or
   --  No_Endpoint.
   function Connect_Slot (Action : Unsigned_8; Target : Address; Port : Unsigned_16) return Unsigned_64;
   function Connect_Slot (Action : Unsigned_8; Target : Address; Port : Unsigned_16) return Unsigned_64 is
      Slot : constant Unsigned_64 := Scope_Slot (Action, False, Target, Port);
   begin
      return (if Slot /= No_Endpoint then Slot else Scope_Slot (Action, True, Target, Port));
   end Connect_Slot;

   ---------------------------------------------------------------------------
   --  Sockets.
   ---------------------------------------------------------------------------
   type Tcp_State is (Idle, Connecting, Open, Failed);
   --  A byte stream (TCP) or connected datagrams (UDP): the same channel,
   --  arena buffer and wait bit; only what the rings carry differs.
   type Socket_Kind is (Stream, Datagram);

   --  struct sockaddr_in.
   type Sockaddr_In is record
      Family : Unsigned_16 := 0;
      Port   : Unsigned_16 := 0;     --  network order
      IPv4   : Octets := [others => 0];
      Zero   : Storage_Array (1 .. 8) := [others => 0];
   end record with Convention => C;
   Sockaddr_In_Bytes : constant := 16;
   pragma Compile_Time_Error (Sockaddr_In'Size /= Sockaddr_In_Bytes * 8, "sockaddr_in");

   function Port_Of (S : Sockaddr_In) return Unsigned_16 is
     (Shift_Left (S.Port and 16#FF#, 8) or Shift_Right (S.Port, 8));
   function Network_Port (Port : Unsigned_16) return Unsigned_16 is
     (Shift_Left (Port and 16#FF#, 8) or Shift_Right (Port, 8));

   type Offered_Sockets is array (1 .. Offers) of Unsigned_64;   --  addresses

   type Socket_Object is record
      Lock        : aliased Lock_Word := 0;
      Write_Lock  : aliased Lock_Word := 0;   --  one producer of the send ring
      Read_Lock   : aliased Lock_Word := 0;   --  one consumer of the receive ring
      State       : Tcp_State := Idle;
      Error       : int := 0;                 --  pending SO_ERROR
      Closing     : Boolean := False;
      Write_Shut  : Boolean := False;
      Refs        : Natural := 0;             --  the descriptor, and an OPEN or SHUT in flight
      Bit         : Integer range -1 .. Wait_Bit'Last := -1;
      Slot        : Unsigned_64 := No_Endpoint;
      Channel, Open_Token, Shut_Token : Unsigned_64 := 0;
      Buffer      : Unsigned_64 := 0;         --  its arena buffer
      Arena       : Integer range -1 .. Maximum_Arenas - 1 := -1;
      Index       : Natural range 0 .. Arena_Buffers - 1 := 0;
      Tx          : Rings.Producer;           --  we produce the send ring
      Rx          : Rings.Consumer;           --  and consume the receive ring
      Peer, Local : Sockaddr_In;
      Bound, Listening : Boolean := False;
      Offered     : Offered_Sockets := [others => 0];
      Target      : Targets.Target;
      Target_Length : Targets.Target_Length := 0;
      Kind        : Socket_Kind := Stream;
      --  A datagram socket's family (it answers in it), and its peer.
      Family      : CuBit.Libc_Socket_Addresses.Family := CuBit.Libc_Socket_Addresses.IPv4;
      Remote      : CuBit.Libc_Socket_Addresses.Endpoint;
      Report_Drops : Boolean := False;          --  SO_RXQ_OVFL
      --  Not a socket: getaddrinfo's RESOLVE, its buffer holding the answer.
      Resolving   : Boolean := False;
      --  Visibility (<cubit/net.h>): datagrams moved, and KICKs sent.
      Sent, Received, Kicks : Unsigned_64 := 0;
   end record;
   Socket_Bytes : constant size_t := Socket_Object'Size / 8;

   function Word_At (S : Socket_Object; Offset : Natural) return Unsigned_32;
   function Word_At (S : Socket_Object; Offset : Natural) return Unsigned_32 is
      Word : constant Unsigned_32 with Import, Volatile,
        Address => To_Address (S.Buffer + Unsigned_64 (Offset));
   begin
      return Word;
   end Word_At;

   procedure Set_Word (S : Socket_Object; Offset : Natural; Value : Unsigned_32);
   procedure Set_Word (S : Socket_Object; Offset : Natural; Value : Unsigned_32) is
      Word : Unsigned_32 with Import, Volatile,
        Address => To_Address (S.Buffer + Unsigned_64 (Offset));
   begin
      Word := Value;
   end Set_Word;

   function Send_Ring (S : Socket_Object) return Unsigned_64 is (S.Buffer + Layout.Header_Bytes);
   function Receive_Ring (S : Socket_Object) return Unsigned_64 is
     (S.Buffer + Layout.Header_Bytes + Ring_Bytes);

   --  Global socket state: which socket holds each wait bit, OPENs, and
   --  who waits on the dedicated netstack notification.
   Net_Lock : aliased Lock_Word := 0;
   By_Bit : array (Wait_Bit) of Unsigned_64 := [others => 0];
   pragma Suppress_Initialization (By_Bit);
   Open_Serial : Unsigned_64 := 0;
   Opens_Outstanding : Integer := 0;
   Wait_Deadline : unsigned_long := 0;
   Waiter : Boolean := False with Volatile;       --  one thread waits on Net_Wait_Handle
   Followers : Natural := 0;                      --  threads waiting for that collector

   function Bit_Of (B : Wait_Bit) return Unsigned_64 is (Shift_Left (1, B));

   procedure Kick (S : in out Socket_Object; Flags : Unsigned_64);
   procedure Kick (S : in out Socket_Object; Flags : Unsigned_64) is
      pragma Unreferenced (Flags);
   begin
      if S.Slot /= No_Endpoint and then S.Bit >= 0 then
         S.Kicks := S.Kicks + 1;
         Wake_Netstack;
      end if;
   end Kick;

   function Status_Error (Status : Unsigned_32) return int is
     (case Status is
        when Layout.Status_Reset          => ECONNRESET,
        when Layout.Status_Timed_Out      => ETIMEDOUT,
        when Layout.Status_Unreachable    => EHOSTUNREACH,
        when Layout.Status_Protocol_Error => EPROTO,
        when others                       => 0);

   ---------------------------------------------------------------------------
   --  Channel arenas lent to netstack, and which buffers sockets hold.
   --  Memory and grants are kept for the process's lifetime; a buffer comes
   --  back only after netstack released its channel.
   ---------------------------------------------------------------------------
   type Arena is record
      Base   : Unsigned_64 := 0;
      Handle : Unsigned_64 := 0;
      Used   : Unsigned_32 := 0;          --  a bit per buffer
   end record;
   Arenas : array (0 .. Maximum_Arenas - 1) of Arena;
   pragma Suppress_Initialization (Arenas);
   Arena_Count : Natural range 0 .. Maximum_Arenas := 0;
   Arena_Lock : aliased Lock_Word := 0;
   All_Buffers : constant Unsigned_32 := 2 ** Arena_Buffers - 1;

   --  Lend netstack a new arena (a call: once per Arena_Buffers sockets).
   function Lend_Arena return long;
   function Lend_Arena return long is
      Endpoint : constant Unsigned_64 := Any_Slot;
      Bytes : constant size_t := Arena_Buffers * Buffer_Bytes;
      Area, Mem : Unsigned_64;
      Reply : Words;
      Ignore : Unsigned_64;
   begin
      if Endpoint = No_Endpoint then
         return Error (EACCES);
      end if;
      if not Create_Shared_Memory (Unsigned_64 (Bytes) / K.Page_Bytes, Mem, Area) then
         return Error (ENOMEM);
      end if;
      if Call_With_Waker
           (Endpoint, Layout.OP_NET_ARENA, 4, 0, 0,
            Ring_Bytes or Shift_Left (Unsigned_64 (Ring_Bytes), 32),
            Arena_Buffers, Mint_Net_Waker, Reply, Send_Mem => Mem) /= K.Reply_OK
      then
         Ignore := Kernel (K.Close_Handle, Mem);
         return Error (EACCES);
      end if;
      Arenas (Arena_Count) := (Base => Area, Handle => Reply (0), Used => 0);
      Arena_Count := Arena_Count + 1;
      return 0;
   end Lend_Arena;

   --  Take a free buffer for S, lending a new arena if all are held.
   function Take_Buffer (S : in out Socket_Object) return long;
   function Take_Buffer (S : in out Socket_Object) return long is
      R : long := 0;
   begin
      Lock (Arena_Lock'Access);
      loop
         for A in 0 .. Arena_Count - 1 loop
            if Arenas (A).Used /= All_Buffers then
               for I in 0 .. Arena_Buffers - 1 loop
                  if (Arenas (A).Used and Shift_Left (1, I)) = 0 then
                     Arenas (A).Used := Arenas (A).Used or Shift_Left (1, I);
                     S.Arena := A;
                     S.Index := I;
                     S.Buffer := Arenas (A).Base + Unsigned_64 (I * Buffer_Bytes);
                     Unlock (Arena_Lock'Access);
                     declare
                        Header : Storage_Array (1 .. Layout.Header_Bytes)
                        with Import, Address => To_Address (S.Buffer);
                     begin
                        Header := [others => 0];      --  indices at 0
                     end;
                     return 0;
                  end if;
               end loop;
            end if;
         end loop;
         if Arena_Count = Maximum_Arenas then
            R := Error (ENOBUFS);
            exit;
         end if;
         R := Lend_Arena;
         exit when R /= 0;
      end loop;
      Unlock (Arena_Lock'Access);
      return R;
   end Take_Buffer;

   procedure Give_Buffer (S : in out Socket_Object);
   procedure Give_Buffer (S : in out Socket_Object) is
   begin
      if S.Arena < 0 then
         return;
      end if;
      Lock (Arena_Lock'Access);
      Arenas (S.Arena).Used := Arenas (S.Arena).Used and not Shift_Left (1, S.Index);
      Unlock (Arena_Lock'Access);
      S.Arena := -1;
   end Give_Buffer;

   procedure Release (Address : Unsigned_64);
   procedure Release (Address : Unsigned_64) is
      S : Socket_Object with Import, Address => To_Address (Address);
      Last : Boolean;
   begin
      Lock (S.Lock'Access);
      S.Refs := S.Refs - 1;
      Last := S.Refs = 0;
      Unlock (S.Lock'Access);
      if not Last then
         return;
      end if;
      Lock (Net_Lock'Access);
      if S.Bit >= 0 then
         By_Bit (S.Bit) := 0;
      end if;
      Unlock (Net_Lock'Access);
      Give_Buffer (S);
      Free (To_Address (Address));
   end Release;

   ---------------------------------------------------------------------------
   --  Control queues: OPEN and SHUT into a queue pair lent to netstack (one
   --  per scope endpoint), with a KICK only when netstack's wake word shows
   --  it asleep; its answers complete our WAIT and are reaped in Drain. With
   --  no queue, OPEN is refused as backpressure and SHUT goes by message.
   ---------------------------------------------------------------------------
   type Control_Queue is record
      Slot    : Unsigned_64 := No_Endpoint;   --  the endpoint
      Refused : Boolean := True;         --  netstack gave none
      Base    : Unsigned_64 := 0;
      Client  : NCQ.Queues.Client;
      Kicked  : Unsigned_32 := 0;        --  the wake epoch last kicked
   end record;
   Queues : array (1 .. Maximum_Scopes) of Control_Queue;
   pragma Suppress_Initialization (Queues);
   Queue_Count : Natural range 0 .. Maximum_Scopes := 0;
   Queue_Lock : aliased Lock_Word := 0;

   function Queue_Header (Q : Control_Queue; Offset : Natural) return Unsigned_32;
   function Queue_Header (Q : Control_Queue; Offset : Natural) return Unsigned_32 is
      Word : constant Unsigned_32 with Import, Volatile,
        Address => To_Address (Q.Base + Unsigned_64 (Offset));
   begin
      return Word;
   end Queue_Header;

   procedure Set_Queue_Header (Q : Control_Queue; Offset : Natural; Value : Unsigned_32);
   procedure Set_Queue_Header (Q : Control_Queue; Offset : Natural; Value : Unsigned_32) is
      Word : Unsigned_32 with Import, Volatile,
        Address => To_Address (Q.Base + Unsigned_64 (Offset));
   begin
      Word := Value;
   end Set_Queue_Header;

   --  The queue for endpoint Slot, lent now if it has none; 0: use
   --  messages. Queue_Lock is held.
   function Queue_For (Slot : Unsigned_64) return Natural;
   function Queue_For (Slot : Unsigned_64) return Natural is
      Area, Mem : Unsigned_64;
      Reply : Words;
      Ignore : Unsigned_64;
   begin
      for I in 1 .. Queue_Count loop
         if Queues (I).Slot = Slot then
            return (if Queues (I).Refused then 0 else I);
         end if;
      end loop;
      if Queue_Count = Maximum_Scopes then
         return 0;
      end if;
      Queue_Count := Queue_Count + 1;
      Queues (Queue_Count) :=
        (Slot => Slot, Refused => True, Base => 0, Kicked => 0,
         Client => (Requests => (Produced => 0, Fill => 0),
                    Answers => (Consumed => 0, Available => 0), Pending => 0));
      if not Create_Shared_Memory (Layout.Queue_Bytes / K.Page_Bytes, Mem, Area) then
         return 0;
      end if;
      if Call_With_Waker
           (Slot, Layout.OP_NET_QUEUE, 2, 0, 0, 0, 0,
            Mint_Net_Waker, Reply, Send_Mem => Mem) /= K.Reply_OK
      then
         Ignore := Kernel (K.Close_Handle, Mem);
         return 0;
      end if;
      Queues (Queue_Count).Base := Area;
      Queues (Queue_Count).Refused := False;
      return Queue_Count;
   end Queue_For;

   --  Queue a request on endpoint Slot; False if it must go another way.
   function Queue_Submit (Slot : Unsigned_64; Token : Unsigned_64; Operation : Unsigned_32;
                          Length : Unsigned_32; Object : Unsigned_64; Buffer : Unsigned_32)
     return Boolean;
   function Queue_Submit (Slot : Unsigned_64; Token : Unsigned_64; Operation : Unsigned_32;
                          Length : Unsigned_32; Object : Unsigned_64; Buffer : Unsigned_32)
     return Boolean
   is
      I : Natural;
      OK, Do_Kick : Boolean := False;
      Wake : Unsigned_32;
   begin
      Lock (Queue_Lock'Access);
      I := Queue_For (Slot);
      if I = 0 then
         Unlock (Queue_Lock'Access);
         return False;
      end if;
      declare
         Q : Control_Queue renames Queues (I);
         Ring : NCQ.Queues.Submissions.Ring with Import,
           Address => To_Address (Q.Base + Layout.Queue_Requests_At);
      begin
         NCQ.Queues.Accept_Taken
           (Q.Client, NCQ.Queues.Submissions.Index
              (Queue_Header (Q, Layout.Queue_Submissions_At + Layout.Queue_Consumed_At)), OK);
         --  Room in the ring, and an answer slot for every request out.
         if not NCQ.Queues.Can_Submit (Q.Client) then
            Unlock (Queue_Lock'Access);
            return False;
         end if;
         NCQ.Queues.Submit
           (Q.Client, Ring, NCQ.Queues.Token (Token),
            (Operation => Operation, Length => Length, Object => Object, Buffer => Buffer,
             Reserved => 0));
         Compiler_Barrier;              --  the entry before the count
         Set_Queue_Header (Q, Layout.Queue_Submissions_At + Layout.Queue_Produced_At,
                           Unsigned_32 (Q.Client.Requests.Produced));
         Full_Fence;                    --  the count before the wake word
         Wake := Queue_Header (Q, Layout.Queue_Submissions_At + Layout.Queue_Wake_At);
         Do_Kick := Wake /= 0 and then Wake /= Q.Kicked;
         if Do_Kick then
            Q.Kicked := Wake;
         end if;
      end;
      Unlock (Queue_Lock'Access);
      if Do_Kick then
         Wake_Netstack;
      end if;
      return True;
   end Queue_Submit;

   type Queue_Answer is record
      Token : Unsigned_64 := 0;
      OK    : Boolean := False;
      Value : Unsigned_64 := 0;
   end record;

   procedure Send_Shut_Now (S : Socket_Object);
   procedure Send_Shut_Now (S : Socket_Object) is
      Reply : Words;
      Ignore : Unsigned_32;
   begin
      if S.Slot /= No_Endpoint then
         Ignore := Call (S.Slot, OP_NET_SHUT, 1, S.Channel, 0, 0, 0, Reply);
      end if;
   end Send_Shut_Now;

   --  SHUT without waiting: the socket keeps its buffer and wait bit (a
   --  reference) until the completion says netstack released the channel.
   procedure Send_Shut (Address : Unsigned_64);
   procedure Send_Shut (Address : Unsigned_64) is
      S : Socket_Object with Import, Address => To_Address (Address);
      Token : Unsigned_64;
   begin
      Lock (Net_Lock'Access);
      Open_Serial := Open_Serial + 1;
      Token := Shut_Token or Shift_Left (Open_Serial, 8) or Unsigned_64 (Natural'Max (S.Bit, 0));
      Unlock (Net_Lock'Access);
      Lock (S.Lock'Access);
      S.Shut_Token := Token;
      S.Refs := S.Refs + 1;
      Unlock (S.Lock'Access);
      if S.Slot /= No_Endpoint and then Queue_Submit (S.Slot, Token, Layout.Queue_Shut, 0, S.Channel, 0) then
         return;
      end if;
      Lock (S.Lock'Access);
      S.Shut_Token := 0;
      S.Refs := S.Refs - 1;
      Unlock (S.Lock'Access);
      Send_Shut_Now (S);
   end Send_Shut;

   --  An OPEN finished: the socket is open or failed; one closed while
   --  connecting gives its channel back.
   procedure Opened (Address : Unsigned_64; OK : Boolean; Channel : Unsigned_64);
   procedure Opened (Address : Unsigned_64; OK : Boolean; Channel : Unsigned_64) is
      S : Socket_Object with Import, Address => To_Address (Address);
      Closing : Boolean;
   begin
      Lock (S.Lock'Access);
      S.Open_Token := 0;
      if S.Resolving then
         --  Its answers are in its buffer; the value is their count, or
         --  why there are none (Layout's Resolve_* codes).
         S.Channel := Channel;
         S.State := (if OK then Open else Failed);
         Unlock (S.Lock'Access);
         Release (Address);
         return;
      end if;
      if OK then
         S.Channel := Channel;
         S.State := Open;
      else
         S.State := Failed;
         S.Error := ECONNREFUSED;
      end if;
      Closing := S.Closing;
      Unlock (S.Lock'Access);
      if OK and then Closing then
         Send_Shut (Address);
      end if;
      Release (Address);                --  the OPEN's reference
   end Opened;

   procedure Dispatch (Item : Queue_Answer);
   procedure Dispatch (Item : Queue_Answer) is
      Bit : constant Unsigned_64 := Item.Token and Bit_Mask;
      Address : Unsigned_64;
      Match : Boolean;
   begin
      if Bit > Layout.Maximum_Wait_Bit then
         return;
      end if;
      Lock (Net_Lock'Access);
      Address := By_Bit (Natural (Bit));
      if (Item.Token and Shut_Token) /= 0 then
         declare
            S : Socket_Object with Import, Address => To_Address (Address);
         begin
            Match := Address /= 0 and then S.Shut_Token = Item.Token;
            Unlock (Net_Lock'Access);
            if Match then
               S.Shut_Token := 0;
               Release (Address);       --  the SHUT's reference
            end if;
         end;
         return;
      end if;
      declare
         S : Socket_Object with Import, Address => To_Address (Address);
      begin
         Match := Address /= 0 and then S.Open_Token = Item.Token;
         if Match then
            Opens_Outstanding := Opens_Outstanding - 1;
         end if;
      end;
      Unlock (Net_Lock'Access);
      if Match then
         Opened (Address, Item.OK, Item.Value);
      end if;
   end Dispatch;

   --  Take netstack's answers from every control queue and dispatch them.
   function Reap_Answers return Natural;
   function Reap_Answers return Natural is
      Total : Natural := 0;
      Got : array (1 .. Layout.Queue_Slots) of Queue_Answer;
      N : Natural;
      OK : Boolean;
   begin
      for I in 1 .. Queue_Count loop
         N := 0;
         Lock (Queue_Lock'Access);
         if not Queues (I).Refused then
            declare
               Q : Control_Queue renames Queues (I);
               Ring : constant NCQ.Queues.Completions.Ring with Import,
                 Address => To_Address (Q.Base + Layout.Queue_Answers_At);
               Answer : NCQ.Queues.Completion;
            begin
               NCQ.Queues.Completions.Accept_Produced
                 (Q.Client.Answers, NCQ.Queues.Completions.Index
                    (Queue_Header (Q, Layout.Queue_Completions_At + Layout.Queue_Produced_At)), OK);
               Compiler_Barrier;        --  the answers after their count
               while Q.Client.Answers.Available > 0 and then N < Got'Length loop
                  NCQ.Queues.Reap (Q.Client, Ring, Answer, OK);
                  if OK then
                     N := N + 1;
                     Got (N) :=
                       (Token => Unsigned_64 (Answer.Tag),
                        OK    => Answer.Answer.Status = Layout.Answer_OK,
                        Value => Answer.Answer.Value);
                  end if;
               end loop;
               Compiler_Barrier;        --  copied out before the slots go back
               Set_Queue_Header (Q, Layout.Queue_Completions_At + Layout.Queue_Consumed_At,
                                 Unsigned_32 (Q.Client.Answers.Consumed));
            end;
         end if;
         Unlock (Queue_Lock'Access);
         for J in 1 .. N loop
            Dispatch (Got (J));
         end loop;
         Total := Total + N;
      end loop;
      return Total;
   end Reap_Answers;

   --  Release collection before waking followers: one woken during the
   --  drain must get a second wake once collection is free.
   procedure Release_Collector;
   procedure Release_Collector is
      Wake : Boolean;
   begin
      Lock (Net_Lock'Access);
      Waiter := False;
      Wake := Followers /= 0;
      Unlock (Net_Lock'Access);
      if Wake then
         Readiness_Changed;
      end if;
   end Release_Collector;

   --  Opportunistic collection, with the same ownership as blocking.
   procedure Collect;
   procedure Collect is
      Take : Boolean;
   begin
      Lock (Net_Lock'Access);
      Take := not Waiter;
      if Take then
         Waiter := True;
      end if;
      Unlock (Net_Lock'Access);
      if Take then
         if Reap_Answers > 0 then
            Readiness_Changed;
         end if;
         Release_Collector;
      end if;
   end Collect;

   procedure Net_Interrupt is
      Interrupt : Boolean;
   begin
      Lock (Net_Lock'Access);
      Interrupt := Waiter;
      Unlock (Net_Lock'Access);
      if Interrupt then
         Wake_Self;
      end if;
   end Net_Interrupt;

   function Socket_Mask (Socket : System.Address) return Unsigned_64 is
      S : Socket_Object with Import, Address => Socket;
   begin
      return (if S.Bit >= 0 then Bit_Of (S.Bit) else 0);
   end Socket_Mask;

   function Deadline_Microseconds (Deadline : unsigned_long) return Unsigned_64;
   function Deadline_Microseconds (Deadline : unsigned_long) return Unsigned_64 is
      D : constant Unsigned_64 := Unsigned_64 (Deadline);
   begin
      if D = K.Forever then
         return Notification_ABI.Forever;
      elsif D >= (Notification_ABI.Forever - 1) / 1_000 then
         return Notification_ABI.Forever - 1;
      else
         return D * 1_000;
      end if;
   end Deadline_Microseconds;

   procedure Net_Wait (Sequence : int; Deadline : unsigned_long; Mask : Unsigned_64) is
      pragma Unreferenced (Mask);
      Early : Boolean;
      Wait_Handle : Unsigned_64;
      Ignore : Unsigned_64;
      Ignore_Answers : Natural;
   begin
      Lock (Net_Lock'Access);
      if Waiter then
         Early := Deadline < Wait_Deadline;
         Followers := Followers + 1;
         Unlock (Net_Lock'Access);
         if Early then
            Wake_Self;
         end if;
         Readiness_Wait (Sequence, Deadline);
         Lock (Net_Lock'Access);
         Followers := Followers - 1;
         Unlock (Net_Lock'Access);
         return;
      end if;
      Waiter := True;
      Wait_Deadline := Deadline;
      Unlock (Net_Lock'Access);
      Ensure_Net_Wait;
      Lock (Waker_Lock'Access);
      Wait_Handle := Net_Wait_Handle;
      Unlock (Waker_Lock'Access);
      if Readiness_Sequence = Sequence then
         if Wait_Handle /= 0 then
            Ignore := Kernel (K.Wait_One, Notification_ABI.Notification, Wait_Handle, 0,
                              Deadline_Microseconds (Deadline));
         else
            Readiness_Wait (Sequence, Deadline);
         end if;
      end if;
      Ignore_Answers := Reap_Answers;
      Readiness_Changed;
      Release_Collector;
   end Net_Wait;

   function Socket_New (Kind, Family : int) return System.Address is
      Memory : constant System.Address := Calloc (1, Socket_Bytes);
   begin
      if Memory /= System.Null_Address then
         declare
            S : Socket_Object with Import, Address => Memory;
         begin
            S.Kind := (if long (Kind) = SOCK_DGRAM then Datagram else Stream);
            S.Family := (if long (Family) = AF_INET6 then CuBit.Libc_Socket_Addresses.IPv6
                         else CuBit.Libc_Socket_Addresses.IPv4);
            S.Refs := 1;
            S.Bit := -1;
            S.Slot := No_Endpoint;
            S.Arena := -1;
            S.Tx := Rings.New_Producer (Ring_Bytes);
            S.Rx := Rings.New_Consumer (Ring_Bytes);
         end;
      end if;
      return Memory;
   end Socket_New;

   function Free_Bit (Address : Unsigned_64) return Integer;
   function Free_Bit (Address : Unsigned_64) return Integer is
   begin
      for B in Wait_Bit loop
         if By_Bit (B) = 0 then
            By_Bit (B) := Address;
            return B;
         end if;
      end loop;
      return -1;
   end Free_Bit;

   --  Give S a buffer and a wait bit, and lay out the channel header
   --  netstack reads when a channel opens there.
   function Prepare_Channel (Address : Unsigned_64) return long;
   function Prepare_Channel (Address : Unsigned_64) return long is
      S : Socket_Object with Import, Address => To_Address (Address);
      R : long := Take_Buffer (S);
      Bit : Integer;
   begin
      if R = Error (ENOBUFS) then
         Collect;          --  closed sockets whose SHUT completed give theirs back
         R := Take_Buffer (S);
      end if;
      if R /= 0 then
         return R;
      end if;
      S.Tx := Rings.New_Producer (Ring_Bytes);
      S.Rx := Rings.New_Consumer (Ring_Bytes);
      Lock (Net_Lock'Access);
      Bit := Free_Bit (Address);
      Unlock (Net_Lock'Access);
      if Bit < 0 then
         Collect;
         Lock (Net_Lock'Access);
         Bit := Free_Bit (Address);
         Unlock (Net_Lock'Access);
      end if;
      if Bit < 0 then
         return Error (ENOBUFS);
      end if;
      S.Bit := Bit;
      Set_Word (S, Layout.Tx_Size_At, Ring_Bytes);
      Set_Word (S, Layout.Rx_Size_At, Ring_Bytes);
      Set_Word (S, Layout.Wait_Bit_At, Unsigned_32 (Bit));
      return 0;
   end Prepare_Channel;

   --  Submit OPEN for S's target (prepared) and, unless Nonblocking, wait
   --  for its completion.
   function Open_Channel (Address : Unsigned_64; Nonblocking : int) return long;
   function Open_Channel (Address : Unsigned_64; Nonblocking : int) return long is
      S : Socket_Object with Import, Address => To_Address (Address);
      Sequence : int;
      State : Tcp_State;
   begin
      Lock (Net_Lock'Access);
      Open_Serial := Open_Serial + 1;
      S.Open_Token := Shift_Left (Open_Serial, 8) or Unsigned_64 (S.Bit);
      Opens_Outstanding := Opens_Outstanding + 1;
      Unlock (Net_Lock'Access);
      declare
         Target : String (1 .. S.Target_Length) with Import,
           Address => To_Address (S.Buffer + Layout.Target_At);
      begin
         Target := S.Target (1 .. S.Target_Length);
      end;
      Lock (S.Lock'Access);
      S.State := Connecting;
      S.Refs := S.Refs + 1;
      Unlock (S.Lock'Access);
      --  A refused OPEN is backpressure: a direct fallback would tie the
      --  reply to this thread, which may not be the one polling.
      if not Queue_Submit (S.Slot, S.Open_Token, Layout.Queue_Open, Unsigned_32 (S.Target_Length),
                           Arenas (S.Arena).Handle, Unsigned_32 (S.Index))
      then
         Lock (Net_Lock'Access);
         Opens_Outstanding := Opens_Outstanding - 1;
         Unlock (Net_Lock'Access);
         Lock (S.Lock'Access);
         S.State := Failed;
         S.Error := EAGAIN;
         S.Open_Token := 0;
         S.Refs := S.Refs - 1;
         Unlock (S.Lock'Access);
         return Error (EAGAIN);
      end if;
      if Nonblocking /= 0 then
         return Error (EINPROGRESS);
      end if;
      loop
         Sequence := Readiness_Sequence;
         Collect;
         Lock (S.Lock'Access);
         State := S.State;
         Unlock (S.Lock'Access);
         if State = Open then
            return 0;
         elsif State = Failed then
            return Error (S.Error);
         end if;
         Net_Wait (Sequence, Forever, 0);
      end loop;
   end Open_Channel;


   ---------------------------------------------------------------------------
   --  Datagram sockets (NET-002): connected UDP over a netstack datagram
   --  channel, whose rings carry CuBit.Datagram_Rings records. A datagram
   --  is copied once, between the program's vectors and the ring, in place
   --  (Reserve/Publish, Peek/Release); a batch (sendmmsg, recvmmsg) moves
   --  the ring's index once and wakes netstack at most once (reduce IPC).
   ---------------------------------------------------------------------------
   package SA renames CuBit.Libc_Socket_Addresses;

   --  struct msghdr and struct mmsghdr (x86-64): name, its length, the
   --  vectors and their count, the control buffer and its length, flags;
   --  mmsghdr adds the length moved.
   type Message_Header is record
      Name           : Unsigned_64;
      Name_Length    : unsigned;
      Pad_1          : unsigned;
      Vectors        : Unsigned_64;
      Vector_Count   : Unsigned_64;
      Control        : Unsigned_64;
      Control_Length : Unsigned_64;
      Flags          : int;
      Pad_2          : int;
   end record with Convention => C;
   Message_Header_Bytes : constant := 56;
   pragma Compile_Time_Error (Message_Header'Size /= Message_Header_Bytes * 8, "msghdr");
   type Multiple_Header is record
      Header : Message_Header;
      Length : unsigned;
      Pad    : unsigned;
   end record with Convention => C;
   Multiple_Header_Bytes : constant := 64;
   pragma Compile_Time_Error (Multiple_Header'Size /= Multiple_Header_Bytes * 8, "mmsghdr");
   --  A control message (struct cmsghdr) of one 32-bit value: its length,
   --  level and type, the value, padded to 8 (CMSG_LEN (4), CMSG_SPACE (4)).
   Control_Header_Bytes : constant := 16;
   Control_Value_Bytes : constant := 4;
   Control_Length : constant := Control_Header_Bytes + Control_Value_Bytes;
   Control_Space : constant := 24;


   function Has_Flag (Flags, Flag : int) return Boolean is
     ((Unsigned_32'Mod (Flags) and Unsigned_32'Mod (Flag)) /= 0);

   --  Datagram sockets' operations (bodies below, after the rings' helpers).
   function Datagram_Connect (Socket, Address : System.Address; Length : unsigned;
                              Nonblocking : int) return long;
   function Datagram_Usable (S : in out Socket_Object; Sending : Boolean) return long;
   function Datagram_Room (S : in out Socket_Object) return Boolean;
   function Datagram_Waiting (S : in out Socket_Object) return Boolean;
   function Names_Peer (S : Socket_Object; H : Message_Header) return Boolean;
   function Put_Datagram (S : in out Socket_Object; H : Message_Header) return long;
   procedure Publish_Sends (S : in out Socket_Object);
   function Take_Datagram
     (S : in out Socket_Object; H : in out Message_Header; Flags : int) return long;
   procedure Publish_Receives (S : in out Socket_Object);

   function Socket_Connect (Socket, Address : System.Address; Length : unsigned;
                         Nonblocking : int) return long
   is
      S : Socket_Object with Import, Address => Socket;
      State : Tcp_State;
      Fits : Boolean;
      R : long;
   begin
      if S.Kind = Datagram then
         return Datagram_Connect (Socket, Address, Length, Nonblocking);
      end if;
      if Address = System.Null_Address or else Length < Sockaddr_In_Bytes then
         return Error (EINVAL);
      end if;
      declare
         Peer : constant Sockaddr_In with Import, Address => Address;
         Host : String (1 .. Targets.Dotted_Bytes);
         Host_Length : Natural;
      begin
         if Unsigned_32 (Peer.Family) /= Unsigned_32 (AF_INET) then
            return Error (EAFNOSUPPORT);
         end if;
         Lock (S.Lock'Access);
         State := S.State;
         Unlock (S.Lock'Access);
         if State = Connecting then
            return Error (EALREADY);
         elsif State = Open then
            return Error (EISCONN);
         elsif State = Failed then
            return Error (S.Error);
         end if;
         Targets.Dotted (Peer.IPv4, Host, Host_Length);
         Targets.Format (Targets.Connect_Prefix, Host (1 .. Host_Length), Port_Of (Peer),
                         S.Target, S.Target_Length, Fits);
         if not Fits then
            return Error (ENAMETOOLONG);
         end if;
         S.Peer := Peer;
         S.Slot := Connect_Slot (Connect_TCP, Mapped (Peer.IPv4), Port_Of (Peer));
         if S.Slot = No_Endpoint then
            return Error (EACCES);      --  no scope allows it
         end if;
      end;
      --  A buffer in an arena lent to netstack.
      R := Prepare_Channel (Value_Of (Socket));
      if R /= 0 then
         return R;
      end if;
      return Open_Channel (Value_Of (Socket), Nonblocking);
   end Socket_Connect;

   --  Receive-ring bytes available now, as the ring rules allow (0 if
   --  netstack broke them). Read_Lock is held.
   function Receivable (S : in out Socket_Object) return Natural;
   function Receivable (S : in out Socket_Object) return Natural is
      OK : Boolean;
   begin
      Rings.Accept_Produced (S.Rx, Rings.Index (Word_At (S, Layout.Rx_Produced_At)), OK);
      Compiler_Barrier;
      return S.Rx.Available;
   end Receivable;

   --  Copy up to Count received bytes out and release them.
   function Ring_Read (S : in out Socket_Object; Buffer : Unsigned_64; Count : Unsigned_64)
     return Natural;
   function Ring_Read (S : in out Socket_Object; Buffer : Unsigned_64; Count : Unsigned_64)
     return Natural
   is
      First, Length_1, Length_2 : Natural;
      Ignore : Natural;
      Take, Part_1 : Natural;
   begin
      if Unsigned_64 (S.Rx.Available) < Count then
         Ignore := Receivable (S);
      end if;
      if S.Rx.Available = 0 then
         return 0;
      end if;
      Rings.Data_Slices (S.Rx, First, Length_1, Length_2);
      Take := Natural (Unsigned_64'Min (Count, Unsigned_64 (Length_1 + Length_2)));
      Part_1 := Natural'Min (Take, Length_1);
      declare
         Target_1 : Storage_Array (1 .. Storage_Offset (Part_1))
         with Import, Address => To_Address (Buffer);
         Source_1 : constant Storage_Array (1 .. Storage_Offset (Part_1))
         with Import, Address => To_Address (Receive_Ring (S) + Unsigned_64 (First));
         Target_2 : Storage_Array (1 .. Storage_Offset (Take - Part_1))
         with Import, Address => To_Address (Buffer + Unsigned_64 (Part_1));
         Source_2 : constant Storage_Array (1 .. Storage_Offset (Take - Part_1))
         with Import, Address => To_Address (Receive_Ring (S));
      begin
         Target_1 := Source_1;
         Target_2 := Source_2;
      end;
      Rings.Consume (S.Rx, Take);
      Compiler_Barrier;
      Set_Word (S, Layout.Rx_Consumed_At, Unsigned_32 (S.Rx.Consumed));
      if Take > 0 then
         Full_Fence;
         if (Word_At (S, Layout.Kick_Wanted_At) and Layout.Kick_On_Receive) /= 0 then
            Kick (S, 0);
         end if;
      end if;
      return Take;
   end Ring_Read;

   --  Arm a notification, then look again: netstack may have moved before
   --  it could see the flag.
   procedure Want (S : Socket_Object; Flags : Unsigned_32);
   procedure Want (S : Socket_Object; Flags : Unsigned_32) is
      Old : constant Unsigned_32 := Word_At (S, Layout.Want_At);
   begin
      if (Old and Flags) /= Flags then
         Set_Word (S, Layout.Want_At, Old or Flags);
      end if;
      Full_Fence;
   end Want;

   function Socket_Read (Socket, Buffer : System.Address; Count : size_t;
                      Nonblocking : int) return long
   is
      S : Socket_Object with Import, Address => Socket;
      function One_Datagram return long;
      function One_Datagram return long is
         V : aliased Io_Vector := (Value_Of (Buffer), Unsigned_64 (Count));
         M : aliased Multiple_Header :=
           (Header => (Name => 0, Name_Length => 0, Pad_1 => 0, Vectors => Value_Of (V'Address),
                       Vector_Count => 1, Control => 0, Control_Length => 0, Flags => 0, Pad_2 => 0),
            Length => 0, Pad => 0);
         R : constant long := Socket_Receive_Messages (Socket, M'Address, 1, 0, Nonblocking);
      begin
         return (if R = 1 then long (M.Length) else R);
      end One_Datagram;
      Sequence : int;
      State : Tcp_State;
      Err : int;
      Got : Natural;
      Status : Unsigned_32;
      Ready : Natural;
   begin
      if S.Kind = Datagram then
         return One_Datagram;
      end if;
      loop
         Sequence := Readiness_Sequence;
         Collect;
         Lock (S.Lock'Access);
         State := S.State;
         Err := S.Error;
         Unlock (S.Lock'Access);
         if State = Idle then
            return Error (ENOTCONN);
         elsif State = Failed then
            return (if Err /= 0 and then Err /= ECONNREFUSED then Error (Err) else 0);
         elsif State = Open then
            Lock (S.Read_Lock'Access);
            Got := Ring_Read (S, Value_Of (Buffer), Unsigned_64 (Count));
            Status := Word_At (S, Layout.Status_At);
            if Got = 0 and then Status >= Layout.Status_Peer_Finished then
               Got := Ring_Read (S, Value_Of (Buffer), Unsigned_64 (Count));  --  the last bytes precede the status
            end if;
            Unlock (S.Read_Lock'Access);
            if Got > 0 or else Count = 0 then
               return long (Got);
            elsif Status = Layout.Status_Peer_Finished then
               return 0;
            elsif Status_Error (Status) /= 0 then
               return Error (Status_Error (Status));
            elsif Nonblocking /= 0 then
               return Error (EAGAIN);
            end if;
            Want (S, Layout.Want_Readable);
            Lock (S.Read_Lock'Access);
            Ready := Receivable (S);
            Unlock (S.Read_Lock'Access);
            if Ready = 0 and then Word_At (S, Layout.Status_At) < Layout.Status_Peer_Finished then
               Net_Wait (Sequence, Forever, Socket_Mask (Socket));
            end if;
         elsif Nonblocking /= 0 then
            return Error (EAGAIN);
         else
            Net_Wait (Sequence, Forever, Socket_Mask (Socket));
         end if;
      end loop;
   end Socket_Read;

   --  Send-ring free space, as the ring rules allow. Write_Lock is held.
   function Sendable (S : in out Socket_Object) return Natural;
   function Sendable (S : in out Socket_Object) return Natural is
      OK : Boolean;
   begin
      Rings.Accept_Consumed (S.Tx, Rings.Index (Word_At (S, Layout.Tx_Consumed_At)), OK);
      return Rings.Space (S.Tx);
   end Sendable;

   --  Copy up to Count bytes into the send ring and publish them.
   function Ring_Write (S : in out Socket_Object; Source : Unsigned_64; Count : Unsigned_64)
     return Natural;
   function Ring_Write (S : in out Socket_Object; Source : Unsigned_64; Count : Unsigned_64)
     return Natural
   is
      First, Length_1, Length_2 : Natural;
      Put, Part_1 : Natural;
   begin
      if Unsigned_64 (Rings.Space (S.Tx)) < Count and then Sendable (S) = 0 then
         return 0;
      end if;
      if Rings.Space (S.Tx) = 0 then
         return 0;
      end if;
      Rings.Free_Slices (S.Tx, First, Length_1, Length_2);
      Put := Natural (Unsigned_64'Min (Count, Unsigned_64 (Length_1 + Length_2)));
      Part_1 := Natural'Min (Put, Length_1);
      declare
         Target_1 : Storage_Array (1 .. Storage_Offset (Part_1))
         with Import, Address => To_Address (Send_Ring (S) + Unsigned_64 (First));
         Source_1 : constant Storage_Array (1 .. Storage_Offset (Part_1))
         with Import, Address => To_Address (Source);
         Target_2 : Storage_Array (1 .. Storage_Offset (Put - Part_1))
         with Import, Address => To_Address (Send_Ring (S));
         Source_2 : constant Storage_Array (1 .. Storage_Offset (Put - Part_1))
         with Import, Address => To_Address (Source + Unsigned_64 (Part_1));
      begin
         Target_1 := Source_1;
         Target_2 := Source_2;
      end;
      Rings.Commit (S.Tx, Put);
      Compiler_Barrier;
      Set_Word (S, Layout.Tx_Produced_At, Unsigned_32 (S.Tx.Produced));
      if Put > 0 then
         Full_Fence;
         if (Word_At (S, Layout.Kick_Wanted_At) and Layout.Kick_On_Send) /= 0 then
            Kick (S, 0);
         end if;
      end if;
      return Put;
   end Ring_Write;

   function Socket_Write (Socket, Vectors : System.Address; Count : int;
                       Nonblocking : int) return long
   is
      S : Socket_Object with Import, Address => Socket;
      Sequence : int;
      State : Tcp_State;
      Shut : Boolean;
      Total : long := 0;
      type Vector_Array is array (1 .. IOV_MAX) of Io_Vector;
      V : constant Vector_Array with Import, Address => Vectors;
   begin
      if Count not in 0 .. IOV_MAX then
         return Error (EINVAL);
      end if;
      if S.Kind = Datagram then
         declare
            M : aliased Multiple_Header :=
              (Header => (Name => 0, Name_Length => 0, Pad_1 => 0, Vectors => Value_Of (Vectors),
                          Vector_Count => Unsigned_64 (Count), Control => 0, Control_Length => 0,
                          Flags => 0, Pad_2 => 0),
               Length => 0, Pad => 0);
            R : constant long := Socket_Send_Messages (Socket, M'Address, 1, 0, Nonblocking);
         begin
            return (if R = 1 then long (M.Length) else R);
         end;
      end if;
      loop
         Sequence := Readiness_Sequence;
         Collect;
         Lock (S.Lock'Access);
         State := S.State;
         Shut := S.Write_Shut or else S.Closing;
         Unlock (S.Lock'Access);
         if State = Idle then
            return Error (ENOTCONN);
         elsif State = Failed or else Shut then
            return Error (EPIPE);
         end if;
         exit when State = Open;
         if Nonblocking /= 0 then
            return Error (EAGAIN);
         end if;
         Net_Wait (Sequence, Forever, 0);
      end loop;
      Lock (S.Write_Lock'Access);
      for I in 1 .. Integer (Count) loop
         declare
            Position : Unsigned_64 := V (I).Base;
            Left : Unsigned_64 := V (I).Length;
            Put : Natural;
         begin
            while Left > 0 loop
               Sequence := Readiness_Sequence;
               if Status_Error (Word_At (S, Layout.Status_At)) /= 0 then
                  Unlock (S.Write_Lock'Access);
                  return (if Total > 0 then Total else Error (EPIPE));
               end if;
               Put := Ring_Write (S, Position, Left);
               Position := Position + Unsigned_64 (Put);
               Left := Left - Unsigned_64 (Put);
               Total := Total + long (Put);
               exit when Left = 0;
               if Put = 0 then
                  if Nonblocking /= 0 then
                     Unlock (S.Write_Lock'Access);
                     return (if Total > 0 then Total else Error (EAGAIN));
                  end if;
                  Want (S, Layout.Want_Writable);
                  if Sendable (S) = 0 then
                     Net_Wait (Sequence, Forever, Socket_Mask (Socket));
                     Collect;
                  end if;
               end if;
            end loop;
         end;
      end loop;
      Unlock (S.Write_Lock'Access);
      return Total;
   end Socket_Write;

   function Has (Events : Integer_16; Mask : Natural) return Integer_16 is
     (Integer_16 (Unsigned_16'Mod (Events) and Unsigned_16 (Mask)));
   function Union (A, B : Integer_16) return Integer_16 is
     (Integer_16 (Unsigned_16'Mod (A) or Unsigned_16'Mod (B)));

   function Socket_Poll (Socket : System.Address; Events : Integer_16) return Integer_16 is
      S : Socket_Object with Import, Address => Socket;
      Result : Integer_16 := 0;
      State : Tcp_State;
      Write_Shut : Boolean;
   begin
      Collect;
      Lock (S.Lock'Access);
      State := S.State;
      Write_Shut := S.Write_Shut;
      Unlock (S.Lock'Access);
      case State is
         when Idle => return POLLHUP;
         when Connecting => return 0;
         when Failed => return Union (POLLERR + POLLHUP, Has (Events, POLLOUT + POLLIN));
         when Open => null;
      end case;
      if S.Kind = Datagram then
         for Look in 1 .. 2 loop
            declare
               Status : constant Unsigned_32 := Word_At (S, Layout.Status_At);
               Readable, Writable : Boolean;
               Flags : Unsigned_32 := 0;
            begin
               Lock (S.Read_Lock'Access);
               Readable := Datagram_Waiting (S);
               Unlock (S.Read_Lock'Access);
               Lock (S.Write_Lock'Access);
               Writable := Datagram_Room (S);
               Unlock (S.Write_Lock'Access);
               Result := 0;
               if Writable then
                  Result := Union (Result, Has (Events, POLLOUT + POLLWRNORM));
               end if;
               if Readable then
                  Result := Union (Result, Has (Events, POLLIN + POLLRDNORM));
               end if;
               if Status_Error (Status) /= 0 then
                  Result := Union (Result, POLLERR);
               end if;
               exit when Result /= 0 or else Look = 2;
               if Has (Events, POLLIN + POLLRDNORM) /= 0 then
                  Flags := Flags or Layout.Want_Readable;
               end if;
               if Has (Events, POLLOUT + POLLWRNORM) /= 0 then
                  Flags := Flags or Layout.Want_Writable;
               end if;
               exit when Flags = 0;
               Want (S, Flags);
            end;
         end loop;
         return Result;
      end if;
      if S.Listening then
         --  Readable when a connection has arrived.
         for Look in 1 .. 2 loop
            Lock (S.Read_Lock'Access);
            Result := (if Receivable (S) > 0 then Has (Events, POLLIN + POLLRDNORM) else 0);
            Unlock (S.Read_Lock'Access);
            exit when Result /= 0 or else Look = 2 or else Has (Events, POLLIN + POLLRDNORM) = 0;
            Want (S, Layout.Want_Readable);
         end loop;
         return Result;
      end if;
      for Look in 1 .. 2 loop
         declare
            Status : constant Unsigned_32 := Word_At (S, Layout.Status_At);
            Readable, Writable : Natural;
            Final : constant Boolean := Status >= Layout.Status_Peer_Finished;
            Flags : Unsigned_32 := 0;
         begin
            Lock (S.Read_Lock'Access);
            Readable := Receivable (S);
            Unlock (S.Read_Lock'Access);
            Lock (S.Write_Lock'Access);
            Writable := Sendable (S);
            Unlock (S.Write_Lock'Access);
            Result := 0;
            if not Write_Shut and then (Writable > 0 or else Status_Error (Status) /= 0) then
               Result := Union (Result, Has (Events, POLLOUT + POLLWRNORM));
            end if;
            if Readable > 0 or else Final then
               Result := Union (Result, Has (Events, POLLIN + POLLRDNORM));
            end if;
            if Final then
               Result := Union (Result, Has (Events, POLLRDHUP));
            end if;
            if Status_Error (Status) /= 0 then
               Result := Union (Result, POLLERR + POLLHUP);
            end if;
            exit when Result /= 0 or else Look = 2;
            --  Not ready: ask netstack to tell this process's waiter.
            if Has (Events, POLLIN + POLLRDNORM + POLLRDHUP) /= 0 then
               Flags := Flags or Layout.Want_Readable;
            end if;
            if Has (Events, POLLOUT + POLLWRNORM) /= 0 then
               Flags := Flags or Layout.Want_Writable;
            end if;
            exit when Flags = 0;
            Want (S, Flags);
         end;
      end loop;
      return Result;
   end Socket_Poll;

   --  The send ring has room for a datagram of the largest size (poll's
   --  POLLOUT: a write of any allowed size would not block).
   function Datagram_Room (S : in out Socket_Object) return Boolean is
      Ignore : constant Natural := Sendable (S);
   begin
      return CuBit.Datagram_Rings.Room_For (S.Tx, Layout.Datagram_Maximum);
   end Datagram_Room;

   function Datagram_Waiting (S : in out Socket_Object) return Boolean is
     (Receivable (S) > 0);

   function Names_Peer (S : Socket_Object; H : Message_Header) return Boolean is
      Wire : SA.Wire := [others => 0];
      Given : constant SA.Wire_Length :=
        SA.Wire_Length (unsigned'Min (H.Name_Length, SA.IPv6_Bytes));
      Peer : SA.Endpoint;
      Status : SA.Decode_Status;
      use type SA.Decode_Status;
   begin
      declare
         Source : constant SA.Bytes (1 .. Given) with Import, Address => To_Address (H.Name);
      begin
         Wire (1 .. Given) := Source;
      end;
      SA.Decode (Wire, Given, Peer, Status);
      return Status = SA.Decoded and then Peer.Address = S.Remote.Address
        and then Peer.Port = S.Remote.Port;
   end Names_Peer;

   --  Copy the vectors' Total bytes into the send ring as one datagram,
   --  in place; not yet published to netstack. Write_Lock is held.
   function Put_Datagram (S : in out Socket_Object; H : Message_Header) return long is
      type Vector_Array is array (1 .. IOV_MAX) of Io_Vector;
      V : constant Vector_Array with Import, Address => To_Address (H.Vectors);
      Total : Unsigned_64 := 0;
      Item : CuBit.Datagram_Rings.Reservation;
      Result : CuBit.Datagram_Rings.Put_Result;
      Ignore : Natural;
   begin
      if H.Vector_Count > IOV_MAX then
         return Error (EMSGSIZE);
      end if;
      for I in 1 .. Natural (H.Vector_Count) loop
         Total := Total + V (I).Length;
         if Total > Layout.Datagram_Maximum then
            return Error (EMSGSIZE);    --  refused whole, never cut
         end if;
      end loop;
      Ignore := Sendable (S);
      declare
         Ring : Rings.Bytes (0 .. S.Tx.Size - 1)
         with Import, Address => To_Address (Send_Ring (S));
      begin
         CuBit.Datagram_Rings.Reserve (S.Tx, Ring, Natural (Total), Item, Result);
      end;
      if Result /= CuBit.Datagram_Rings.Put then
         return Error (EAGAIN);
      end if;
      declare
         At_Byte : Unsigned_64 := Send_Ring (S) + Unsigned_64 (Item.Payload_At);
      begin
         for I in 1 .. Natural (H.Vector_Count) loop
            declare
               Target : Storage_Array (1 .. Storage_Offset (V (I).Length))
               with Import, Address => To_Address (At_Byte);
               Source : constant Storage_Array (1 .. Storage_Offset (V (I).Length))
               with Import, Address => To_Address (V (I).Base);
            begin
               Target := Source;
            end;
            At_Byte := At_Byte + V (I).Length;
         end loop;
      end;
      CuBit.Datagram_Rings.Publish (S.Tx, Item);
      S.Sent := S.Sent + 1;
      return long (Total);
   end Put_Datagram;

   --  Show netstack what was put since, and wake it if it asked.
   procedure Publish_Sends (S : in out Socket_Object) is
   begin
      Compiler_Barrier;
      Set_Word (S, Layout.Tx_Produced_At, Unsigned_32 (S.Tx.Produced));
      Full_Fence;
      if (Word_At (S, Layout.Kick_Wanted_At) and Layout.Kick_On_Send) /= 0 then
         Kick (S, 0);
      end if;
   end Publish_Sends;

   --  The oldest datagram scattered into H's vectors (and its peer into
   --  H's name); not yet released to netstack. Read_Lock is held. Returns
   --  its length (its whole length with MSG_TRUNC), 0 .. ; EAGAIN when none
   --  waits, EPROTO when netstack broke the ring rules.
   function Take_Datagram
     (S : in out Socket_Object; H : in out Message_Header; Flags : int) return long
   is
      type Vector_Array is array (1 .. IOV_MAX) of Io_Vector;
      V : constant Vector_Array with Import, Address => To_Address (H.Vectors);
      Item : CuBit.Datagram_Rings.Record_View;
      Result : CuBit.Datagram_Rings.Take_Result;
      Copied : Unsigned_64 := 0;
      Ignore : Natural;
   begin
      if H.Vector_Count > IOV_MAX then
         return Error (EMSGSIZE);
      end if;
      Ignore := Receivable (S);
      declare
         Ring : constant Rings.Bytes (0 .. S.Rx.Size - 1)
         with Import, Address => To_Address (Receive_Ring (S));
      begin
         CuBit.Datagram_Rings.Peek (S.Rx, Ring, Item, Result);
      end;
      case Result is
         when CuBit.Datagram_Rings.Empty => return Error (EAGAIN);
         when CuBit.Datagram_Rings.Malformed => return Error (EPROTO);
         when CuBit.Datagram_Rings.Taken => null;
      end case;
      for I in 1 .. Natural (H.Vector_Count) loop
         exit when Copied = Unsigned_64 (Item.Length);
         declare
            Part : constant Unsigned_64 :=
              Unsigned_64'Min (V (I).Length, Unsigned_64 (Item.Length) - Copied);
            Target : Storage_Array (1 .. Storage_Offset (Part))
            with Import, Address => To_Address (V (I).Base);
            Source : constant Storage_Array (1 .. Storage_Offset (Part))
            with Import, Address =>
              To_Address (Receive_Ring (S) + Unsigned_64 (Item.Payload_At) + Copied);
         begin
            Target := Source;
            Copied := Copied + Part;
         end;
      end loop;
      CuBit.Datagram_Rings.Release (S.Rx, Item);
      S.Received := S.Received + 1;
      H.Flags := (if Copied < Unsigned_64 (Item.Length) then MSG_TRUNC else 0);
      --  The peer, in the socket's family.
      if H.Name /= 0 then
         declare
            Wire : SA.Wire;
            Length : SA.Wire_Length;
         begin
            SA.Encode ((S.Remote with delta Of_Family => S.Family), Wire, Length);
            declare
               Count : constant Natural := Natural (unsigned'Min (H.Name_Length, unsigned (Length)));
               Target : SA.Bytes (1 .. Count) with Import, Address => To_Address (H.Name);
            begin
               Target := Wire (1 .. Count);
            end;
            H.Name_Length := unsigned (Length);
         end;
      end if;
      --  SO_RXQ_OVFL: how many netstack dropped on this socket so far.
      if S.Report_Drops and then H.Control /= 0 and then H.Control_Length >= Control_Space then
         declare
            type Control_Message is record
               Length : Unsigned_64;
               Level, Kind : int;
               Value : Unsigned_32;
               Pad : Unsigned_32;
            end record with Convention => C;
            M : Control_Message with Import, Address => To_Address (H.Control);
         begin
            M := (Control_Length, int (SOL_SOCKET), int (SO_RXQ_OVFL),
                  Word_At (S, Layout.Rx_Dropped_At), 0);
            H.Control_Length := Control_Space;
         end;
      elsif H.Control /= 0 then
         if S.Report_Drops then
            H.Flags := H.Flags + MSG_CTRUNC;    --  no room for the count
         end if;
         H.Control_Length := 0;
      end if;
      return (if Has_Flag (Flags, MSG_TRUNC) then long (Item.Length) else long (Copied));
   end Take_Datagram;

   procedure Publish_Receives (S : in out Socket_Object) is
   begin
      Compiler_Barrier;
      Set_Word (S, Layout.Rx_Consumed_At, Unsigned_32 (S.Rx.Consumed));
      Full_Fence;
      if (Word_At (S, Layout.Kick_Wanted_At) and Layout.Kick_On_Receive) /= 0 then
         Kick (S, 0);
      end if;
   end Publish_Receives;

   --  Connect a datagram socket: one peer, the channel's whole life. A
   --  second connect is refused (EISCONN): re-targeting a connected UDP
   --  socket is not built yet.
   function Datagram_Connect (Socket, Address : System.Address; Length : unsigned;
                              Nonblocking : int) return long
   is
      S : Socket_Object with Import, Address => Socket;
      Wire : SA.Wire := [others => 0];
      Given : constant SA.Wire_Length :=
        SA.Wire_Length (unsigned'Min (Length, SA.IPv6_Bytes));
      Peer : SA.Endpoint;
      Status : SA.Decode_Status;
      State : Tcp_State;
      Host : String (1 .. Targets.Bracketed_Bytes);
      Host_Length : Natural;
      Fits : Boolean;
      R : long;
      use type SA.Decode_Status, SA.Family;
   begin
      if Address = System.Null_Address then
         return Error (EINVAL);
      end if;
      declare
         Source : constant SA.Bytes (1 .. Given) with Import, Address => Address;
      begin
         Wire (1 .. Given) := Source;
      end;
      SA.Decode (Wire, Given, Peer, Status);
      case Status is
         when SA.Decoded => null;
         when SA.Too_Short => return Error (EINVAL);
         when SA.Unknown_Family => return Error (EAFNOSUPPORT);
         when SA.Scoped => return Error (EINVAL);   --  link-local zones: not yet
      end case;
      --  An AF_INET socket takes AF_INET addresses; an AF_INET6 one takes
      --  either form of the one address (IPv4 as ::ffff:a.b.c.d).
      if S.Family = SA.IPv4 and then Peer.Of_Family /= SA.IPv4 then
         return Error (EAFNOSUPPORT);
      end if;
      if Peer.Port = 0 then
         return Error (EINVAL);
      end if;
      Lock (S.Lock'Access);
      State := S.State;
      Unlock (S.Lock'Access);
      if State = Connecting then
         return Error (EALREADY);
      elsif State = Open then
         return Error (EISCONN);
      elsif State = Failed then
         return Error (S.Error);
      end if;
      --  The host as netstack's locator takes it: dotted IPv4, or bracketed
      --  IPv6.
      if Is_IPv4 (Peer.Address) then
         Targets.Dotted (IPv4_Of (Peer.Address), Host, Host_Length);
      else
         Targets.Bracketed (Peer.Address, Host, Host_Length);
      end if;
      Targets.Format (Targets.Datagram_Prefix, Host (1 .. Host_Length), Peer.Port,
                      S.Target, S.Target_Length, Fits);
      if not Fits then
         return Error (ENAMETOOLONG);
      end if;
      S.Remote := Peer;
      S.Slot := Connect_Slot (Connect_UDP, Peer.Address, Peer.Port);
      if S.Slot = No_Endpoint then
         return Error (EACCES);      --  no scope allows it
      end if;
      R := Prepare_Channel (Value_Of (Socket));
      if R /= 0 then
         return R;
      end if;
      return Open_Channel (Value_Of (Socket), Nonblocking);
   end Datagram_Connect;

   --  The datagram socket's state for a send or receive: 0 when open, or
   --  the error to return.
   function Datagram_Usable (S : in out Socket_Object; Sending : Boolean) return long is
      State : Tcp_State;
      Err : int;
      Status : Unsigned_32;
   begin
      Lock (S.Lock'Access);
      State := S.State;
      Err := S.Error;
      Unlock (S.Lock'Access);
      case State is
         when Idle => return (if Sending then Error (EDESTADDRREQ) else Error (ENOTCONN));
         when Failed => return Error (if Err /= 0 then Err else ECONNREFUSED);
         when Connecting => return Error (EAGAIN);
         when Open => null;
      end case;
      Status := Word_At (S, Layout.Status_At);
      if Status_Error (Status) /= 0 then
         return Error (Status_Error (Status));
      end if;
      return 0;
   end Datagram_Usable;

   --  sendmmsg: each of Count headers as one datagram, in order, until one
   --  would block (or fails); the ring's index moves once, and netstack is
   --  woken at most once, for the whole batch. Blocks only for the first.
   function Socket_Send_Messages
     (Socket, Messages : System.Address; Count : unsigned; Flags : int;
      Nonblocking : int) return long
   is
      S : Socket_Object with Import, Address => Socket;
      type Header_Array is array (1 .. IOV_MAX) of Multiple_Header;
      M : Header_Array with Import, Address => Messages;
      Dont_Wait : constant Boolean := Nonblocking /= 0 or else Has_Flag (Flags, MSG_DONTWAIT);
      Sent : Natural := 0;
      Sequence : int;
      R : long;
   begin
      if S.Kind /= Datagram then
         return Error (EOPNOTSUPP);
      elsif Count = 0 then
         return 0;
      elsif Count > IOV_MAX then
         return Error (EINVAL);
      end if;
      --  A destination on an unconnected socket connects it: its one peer,
      --  within the program's scope. Many peers (sendto to each) need an
      --  unconnected scope (NET-002, later).
      if M (1).Header.Name /= 0 and then S.State = Idle then
         R := Datagram_Connect (Socket, To_Address (M (1).Header.Name),
                                M (1).Header.Name_Length, 0);
         if R < 0 then
            return R;
         end if;
      end if;
      loop
         Sequence := Readiness_Sequence;
         Collect;
         R := Datagram_Usable (S, Sending => True);
         exit when R /= Error (EAGAIN) or else Dont_Wait;
         --  IPC-012: waits through the process's netstack WAIT (wait bits).
         Net_Wait (Sequence, Forever, Socket_Mask (Socket));
      end loop;
      if R /= 0 then
         return R;
      end if;
      Lock (S.Write_Lock'Access);
      for I in 1 .. Natural (Count) loop
         if M (I).Header.Name /= 0 and then not Names_Peer (S, M (I).Header) then
            R := Error (EISCONN);
         else
            loop
               Sequence := Readiness_Sequence;
               R := Put_Datagram (S, M (I).Header);
               exit when R /= Error (EAGAIN) or else Dont_Wait or else Sent > 0;
               --  The ring is full: what is in it goes, then wait for room.
               Publish_Sends (S);
               Want (S, Layout.Want_Writable);
               if not Datagram_Room (S) then
                  Unlock (S.Write_Lock'Access);
                  --  IPC-012: waits through the process's netstack WAIT.
                  Net_Wait (Sequence, Forever, Socket_Mask (Socket));
                  Collect;
                  Lock (S.Write_Lock'Access);
               end if;
               R := Datagram_Usable (S, Sending => True);
               exit when R < 0;
            end loop;
         end if;
         exit when R < 0;
         M (I).Length := unsigned (R);
         Sent := Sent + 1;
      end loop;
      if Sent > 0 then
         Publish_Sends (S);
      end if;
      Unlock (S.Write_Lock'Access);
      return (if Sent > 0 then long (Sent) else R);
   end Socket_Send_Messages;

   --  recvmmsg: up to Count datagrams into the headers, oldest first. With
   --  MSG_DONTWAIT (or a nonblocking socket) it takes what is there; with
   --  MSG_WAITFORONE it waits for the first only; otherwise for Count, as
   --  Linux does. The ring's index moves once for the whole batch.
   function Socket_Receive_Messages
     (Socket, Messages : System.Address; Count : unsigned; Flags : int;
      Nonblocking : int) return long
   is
      S : Socket_Object with Import, Address => Socket;
      type Header_Array is array (1 .. IOV_MAX) of Multiple_Header;
      M : Header_Array with Import, Address => Messages;
      Dont_Wait : constant Boolean := Nonblocking /= 0 or else Has_Flag (Flags, MSG_DONTWAIT);
      For_One : constant Boolean := Has_Flag (Flags, MSG_WAITFORONE);
      Got : Natural := 0;
      Sequence : int;
      R : long;
   begin
      if S.Kind /= Datagram then
         return Error (EOPNOTSUPP);
      elsif Count = 0 then
         return 0;
      elsif Count > IOV_MAX then
         return Error (EINVAL);
      end if;
      loop
         Sequence := Readiness_Sequence;
         Collect;
         R := Datagram_Usable (S, Sending => False);
         exit when R /= Error (EAGAIN) or else Dont_Wait;
         --  IPC-012: waits through the process's netstack WAIT (wait bits).
         Net_Wait (Sequence, Forever, Socket_Mask (Socket));
      end loop;
      if R /= 0 then
         return R;
      end if;
      Lock (S.Read_Lock'Access);
      loop
         Sequence := Readiness_Sequence;
         R := Take_Datagram (S, M (Got + 1).Header, Flags);
         if R >= 0 then
            M (Got + 1).Length := unsigned (R);
            Got := Got + 1;
            exit when Got = Natural (Count);
         elsif R /= Error (EAGAIN) or else Dont_Wait or else (For_One and then Got > 0) then
            exit;
         else
            --  Nothing waits: release what was taken, then wait.
            if Got > 0 then
               Publish_Receives (S);
            end if;
            Want (S, Layout.Want_Readable);
            if not Datagram_Waiting (S) then
               Unlock (S.Read_Lock'Access);
               --  IPC-012: waits through the process's netstack WAIT.
               Net_Wait (Sequence, Forever, Socket_Mask (Socket));
               Collect;
               Lock (S.Read_Lock'Access);
               R := Datagram_Usable (S, Sending => False);
               exit when R < 0;
            end if;
         end if;
      end loop;
      if Got > 0 then
         Publish_Receives (S);
      end if;
      Unlock (S.Read_Lock'Access);
      return (if Got > 0 then long (Got) else R);
   end Socket_Receive_Messages;

   function Socket_Bind (Socket, Address : System.Address; Length : unsigned) return long is
      S : Socket_Object with Import, Address => Socket;
      Busy : Boolean;
   begin
      if Address = System.Null_Address or else Length < Sockaddr_In_Bytes then
         return Error (EINVAL);
      end if;
      declare
         Local : constant Sockaddr_In with Import, Address => Address;
      begin
         if Unsigned_32 (Local.Family) /= Unsigned_32 (AF_INET) then
            return Error (EAFNOSUPPORT);
         end if;
         Lock (S.Lock'Access);
         Busy := S.State /= Idle or else S.Bound;
         if not Busy then
            S.Local := Local;
            S.Bound := True;
         end if;
         Unlock (S.Lock'Access);
      end;
      return (if Busy then Error (EINVAL) else 0);
   end Socket_Bind;

   --  Offer a new socket to listener L for its next arriving connection:
   --  one offer record in the listener's send ring.
   function Offer (Listener : Unsigned_64; Slot : Positive) return long;
   function Offer (Listener : Unsigned_64; Slot : Positive) return long is
      L : Socket_Object with Import, Address => To_Address (Listener);
      T_Address : constant Unsigned_64 := Value_Of (Socket_New (int (SOCK_STREAM), int (AF_INET)));
      R : long;
      Result : CuBit.Datagram_Rings.Put_Result := CuBit.Datagram_Rings.No_Room;
      Ignore : Natural;
   begin
      if T_Address = 0 then
         return Error (ENOMEM);
      end if;
      declare
         T : Socket_Object with Import, Address => To_Address (T_Address);
         Item : Rings.Bytes (0 .. Layout.Offer_Bytes - 1) := [others => 0];
      begin
         T.Slot := L.Slot;                    --  accepted channels are the listen scope's
         R := Prepare_Channel (T_Address);
         if R /= 0 then
            Release (T_Address);
            return R;
         end if;
         for B in 0 .. 7 loop
            Item (Layout.Offer_Arena_At + B) :=
              Unsigned_8 (Shift_Right (Arenas (T.Arena).Handle, 8 * B) and 16#FF#);
         end loop;
         for B in 0 .. 3 loop
            Item (Layout.Offer_Buffer_At + B) := Unsigned_8 (Shift_Right (Unsigned_32 (T.Index), 8 * B) and 16#FF#);
         end loop;
         Lock (L.Write_Lock'Access);
         if Sendable (L) > 0 or else L.Tx.Fill = 0 then
            declare
               Ring : Rings.Bytes (0 .. Ring_Bytes - 1) with Import, Address => To_Address (Send_Ring (L));
            begin
               CuBit.Datagram_Rings.Put (L.Tx, Ring, Item, Result);
            end;
         end if;
         if Result = CuBit.Datagram_Rings.Put then
            Compiler_Barrier;
            Set_Word (L, Layout.Tx_Produced_At, Unsigned_32 (L.Tx.Produced));
            Full_Fence;
            if (Word_At (L, Layout.Kick_Wanted_At) and Layout.Kick_On_Send) /= 0 then
               Kick (L, 0);
            end if;
         end if;
         Unlock (L.Write_Lock'Access);
      end;
      if Result /= CuBit.Datagram_Rings.Put then
         Release (T_Address);
         return Error (ENOBUFS);
      end if;
      Lock (L.Lock'Access);
      L.Offered (Slot) := T_Address;
      Unlock (L.Lock'Access);
      return 0;
   end Offer;

   procedure Refill_Offers (Listener : Unsigned_64);
   procedure Refill_Offers (Listener : Unsigned_64) is
      L : Socket_Object with Import, Address => To_Address (Listener);
      Empty : Boolean;
   begin
      for I in 1 .. Offers loop
         Lock (L.Lock'Access);
         Empty := L.Offered (I) = 0;
         Unlock (L.Lock'Access);
         if Empty and then Offer (Listener, I) /= 0 then
            return;
         end if;
      end loop;
   end Refill_Offers;

   function Socket_Listen (Socket : System.Address; Backlog : int) return long is
      pragma Unreferenced (Backlog);   --  netstack keeps the backlog
      S : Socket_Object with Import, Address => Socket;
      State : Tcp_State;
      Bound, Listening : Boolean;
      Port : Unsigned_16;
      IPv4 : Octets;
      Host : String (1 .. Targets.Dotted_Bytes);
      Host_Length : Natural;
      Fits : Boolean;
      R : long;
   begin
      Lock (S.Lock'Access);
      State := S.State;
      Bound := S.Bound;
      Listening := S.Listening;
      Unlock (S.Lock'Access);
      if Listening then
         return 0;
      elsif State /= Idle then
         return Error (EINVAL);
      elsif not Bound or else S.Local.Port = 0 then
         return Error (EOPNOTSUPP);      --  a listener needs the port its scope names
      end if;
      Port := Port_Of (S.Local);
      IPv4 := S.Local.IPv4;
      --  A listener names one address, its tcp-listen scope's; INADDR_ANY
      --  takes that.
      if IPv4 = [0, 0, 0, 0] then
         Discover_Scopes;
         for I in 1 .. Scope_Count loop
            if Scopes (I).Action = Listen_TCP and then Port in Scopes (I).First .. Scopes (I).Last then
               IPv4 := IPv4_Of (Scopes (I).Network);
            end if;
         end loop;
      end if;
      S.Slot := Scope_Slot (Listen_TCP, False, Mapped (IPv4), Port);
      if S.Slot = No_Endpoint then
         return Error (EACCES);         --  no scope allows it
      end if;
      Targets.Dotted (IPv4, Host, Host_Length);
      Targets.Format (Targets.Listen_Prefix, Host (1 .. Host_Length), Port,
                      S.Target, S.Target_Length, Fits);
      if not Fits then
         return Error (ENAMETOOLONG);
      end if;
      R := Prepare_Channel (Value_Of (Socket));
      if R /= 0 then
         return R;
      end if;
      S.Listening := True;
      R := Open_Channel (Value_Of (Socket), 0);
      if R /= 0 then
         return (if R = Error (ECONNREFUSED) then Error (EADDRINUSE) else R);
      end if;
      Refill_Offers (Value_Of (Socket));
      return 0;
   end Socket_Listen;

   --  The next arrival on listener L: the offered socket it opened in. 1 if
   --  one was taken, 0 if none, negative on a broken ring.
   function Take_Arrival (Listener : Unsigned_64; Result : out Unsigned_64) return long;
   function Take_Arrival (Listener : Unsigned_64; Result : out Unsigned_64) return long is
      L : Socket_Object with Import, Address => To_Address (Listener);
      A : Rings.Bytes (0 .. Layout.Arrival_Bytes - 1) := [others => 0];
      Got : Natural := 0;
      Cut : Boolean := False;
      Taken : CuBit.Datagram_Rings.Take_Result := CuBit.Datagram_Rings.Empty;
      Found : Unsigned_64 := 0;
      function Long_At (At_Byte : Natural; Bytes : Natural) return Unsigned_64;
      function Long_At (At_Byte : Natural; Bytes : Natural) return Unsigned_64 is
         V : Unsigned_64 := 0;
      begin
         for B in reverse 0 .. Bytes - 1 loop
            V := Shift_Left (V, 8) or Unsigned_64 (A (At_Byte + B));
         end loop;
         return V;
      end Long_At;
   begin
      Result := 0;
      Lock (L.Read_Lock'Access);
      if Receivable (L) > 0 then
         declare
            Ring : constant Rings.Bytes (0 .. Ring_Bytes - 1)
            with Import, Address => To_Address (Receive_Ring (L));
         begin
            CuBit.Datagram_Rings.Take (L.Rx, Ring, A, Got, Cut, Taken);
         end;
         Compiler_Barrier;
         Set_Word (L, Layout.Rx_Consumed_At, Unsigned_32 (L.Rx.Consumed));
      end if;
      Unlock (L.Read_Lock'Access);
      case Taken is
         when CuBit.Datagram_Rings.Empty => return 0;
         when CuBit.Datagram_Rings.Malformed => return Error (EPROTO);
         when CuBit.Datagram_Rings.Taken => null;
      end case;
      if Got /= Layout.Arrival_Bytes or else Cut then
         return Error (EPROTO);
      end if;
      declare
         Channel : constant Unsigned_64 := Long_At (Layout.Arrival_Channel_At, 8);
         Arena_Handle : constant Unsigned_64 := Long_At (Layout.Arrival_Arena_At, 8);
         Index : constant Unsigned_64 := Long_At (Layout.Arrival_Buffer_At, 4);
         Port : constant Unsigned_16 := Unsigned_16 (Long_At (Layout.Arrival_Port_At, 2));
         Peer_Address : Address;
      begin
         for B in Address_Index loop
            Peer_Address (B) := A (Layout.Arrival_Address_At + B);
         end loop;
         if not Matches (Peer_Address, Mapped ([0, 0, 0, 0]), IPv4_Mapped_Prefix) then
            return Error (EPROTO);       --  IPv6: not yet here
         end if;
         Lock (L.Lock'Access);
         for I in 1 .. Offers loop
            if L.Offered (I) /= 0 then
               declare
                  O : Socket_Object with Import, Address => To_Address (L.Offered (I));
               begin
                  if O.Arena >= 0 and then Arenas (O.Arena).Handle = Arena_Handle
                    and then Unsigned_64 (O.Index) = Index
                  then
                     Found := L.Offered (I);
                     L.Offered (I) := 0;
                     exit;
                  end if;
               end;
            end if;
         end loop;
         Unlock (L.Lock'Access);
         if Found = 0 then
            return Error (EPROTO);       --  netstack named a buffer never offered
         end if;
         declare
            T : Socket_Object with Import, Address => To_Address (Found);
         begin
            Lock (T.Lock'Access);
            T.Channel := Channel;
            T.State := Open;
            T.Peer := (Family => Unsigned_16 (AF_INET), Port => Network_Port (Port),
                       IPv4 => IPv4_Of (Peer_Address), Zero => [others => 0]);
            Unlock (T.Lock'Access);
         end;
      end;
      Result := Found;
      return 1;
   end Take_Arrival;

   procedure Copy_Address (From : Sockaddr_In; Address, Length : System.Address);
   procedure Copy_Address (From : Sockaddr_In; Address, Length : System.Address) is
      Size : unsigned with Import, Address => Length;
      Count : constant Storage_Offset := Storage_Offset (unsigned'Min (Size, Sockaddr_In_Bytes));
      Source : Storage_Array (1 .. Sockaddr_In_Bytes) with Import, Address => From'Address;
      Target : Storage_Array (1 .. Count) with Import, Address => Address;
   begin
      Target := Source (1 .. Count);
      Size := Sockaddr_In_Bytes;
   end Copy_Address;

   function Socket_Accept (Listener, Result, Address, Length : System.Address;
                        Nonblocking : int) return long
   is
      L : Socket_Object with Import, Address => Listener;
      OK : Boolean;
      Sequence : int;
      R : long;
      Taken : Unsigned_64;
      Ready : Natural;
      Out_Socket : System.Address with Import, Address => Result;
   begin
      Lock (L.Lock'Access);
      OK := L.Listening and then L.State = Open;
      Unlock (L.Lock'Access);
      if not OK then
         return Error (EINVAL);
      end if;
      loop
         Sequence := Readiness_Sequence;
         Collect;
         R := Take_Arrival (Value_Of (Listener), Taken);
         if R < 0 then
            return R;
         end if;
         if R > 0 then
            Refill_Offers (Value_Of (Listener));
            Out_Socket := To_Address (Taken);
            if Address /= System.Null_Address and then Length /= System.Null_Address then
               declare
                  T : Socket_Object with Import, Address => To_Address (Taken);
               begin
                  Copy_Address (T.Peer, Address, Length);
               end;
            end if;
            return 0;
         end if;
         Refill_Offers (Value_Of (Listener));        --  after a failed refill
         if Nonblocking /= 0 then
            return Error (EAGAIN);
         end if;
         Want (L, Layout.Want_Readable);
         Lock (L.Read_Lock'Access);
         Ready := Receivable (L);
         Unlock (L.Read_Lock'Access);
         if Ready = 0 then
            Net_Wait (Sequence, Forever, Socket_Mask (Listener));
         end if;
      end loop;
   end Socket_Accept;

   --  A datagram socket's endpoint in its family, into a program's
   --  sockaddr (as much as fits; Length says the whole size).
   procedure Copy_Endpoint (From : SA.Endpoint; Address, Length : System.Address);
   procedure Copy_Endpoint (From : SA.Endpoint; Address, Length : System.Address) is
      Size : unsigned with Import, Address => Length;
      Wire : SA.Wire;
      Whole : SA.Wire_Length;
   begin
      SA.Encode (From, Wire, Whole);
      declare
         Count : constant Natural := Natural (unsigned'Min (Size, unsigned (Whole)));
         Target : SA.Bytes (1 .. Count) with Import, Address => Address;
      begin
         Target := Wire (1 .. Count);
      end;
      Size := unsigned (Whole);
   end Copy_Endpoint;

   --  The unspecified address of a family (:: or 0.0.0.0).
   function Unspecified (Of_Family : SA.Family) return SA.Endpoint;
   function Unspecified (Of_Family : SA.Family) return SA.Endpoint is
     ((Of_Family => Of_Family,
       Address => (case Of_Family is
                     when SA.IPv4 => Mapped ([others => 0]),
                     when SA.IPv6 => [others => 0]),
       Port => 0));

   function Socket_Local (Socket, Address, Length : System.Address) return long is
      S : Socket_Object with Import, Address => Socket;
      Local : Sockaddr_In := (Family => Unsigned_16 (AF_INET), others => <>);
   begin
      if S.Kind = Datagram then
         --  The port netstack chose (the address: whichever interface the
         --  route takes, not fixed for a connected channel).
         declare
            Ours : SA.Endpoint := Unspecified (S.Family);
         begin
            if S.State = Open then
               Ours.Port := Unsigned_16 (Word_At (S, Layout.Local_Port_At) and 16#FFFF#);
            end if;
            Copy_Endpoint (Ours, Address, Length);
         end;
         return 0;
      end if;
      Lock (S.Lock'Access);
      if S.Bound then
         Local := S.Local;
      end if;
      Unlock (S.Lock'Access);
      Copy_Address (Local, Address, Length);
      return 0;
   end Socket_Local;

   function Socket_So_Error (Socket : System.Address) return long is
      S : Socket_Object with Import, Address => Socket;
      Err : int;
      Is_Open : Boolean;
   begin
      Lock (S.Lock'Access);
      Err := (if S.State = Failed then S.Error else 0);
      Is_Open := S.State = Open;
      Unlock (S.Lock'Access);
      if Is_Open then
         Err := Status_Error (Word_At (S, Layout.Status_At));
      end if;
      return long (Err);
   end Socket_So_Error;

   function Socket_Peer (Socket, Address, Length : System.Address) return long is
      S : Socket_Object with Import, Address => Socket;
      State : Tcp_State;
   begin
      Lock (S.Lock'Access);
      State := S.State;
      Unlock (S.Lock'Access);
      if State /= Open then
         return Error (ENOTCONN);
      end if;
      if S.Kind = Datagram then
         Copy_Endpoint ((S.Remote with delta Of_Family => S.Family), Address, Length);
         return 0;
      end if;
      Copy_Address (S.Peer, Address, Length);
      return 0;
   end Socket_Peer;

   function Socket_Kind_Of (Socket : System.Address) return int is
      S : Socket_Object with Import, Address => Socket;
   begin
      return (case S.Kind is when Stream => int (SOCK_STREAM), when Datagram => int (SOCK_DGRAM));
   end Socket_Kind_Of;

   procedure Socket_Report_Drops (Socket : System.Address; On : int) is
      S : Socket_Object with Import, Address => Socket;
   begin
      S.Report_Drops := On /= 0;
   end Socket_Report_Drops;

   function Socket_Reports_Drops (Socket : System.Address) return int is
      S : Socket_Object with Import, Address => Socket;
   begin
      return (if S.Report_Drops then 1 else 0);
   end Socket_Reports_Drops;

   --  <cubit/net.h>: the socket's datagram, kick and drop counts.
   type Socket_Counters is record
      Datagrams_Sent, Datagrams_Received, Kicks : Unsigned_64;
      Received_Dropped, Send_Dropped : Unsigned_32;
   end record with Convention => C;

   function Fd_Net_Socket (Fd : int; Nonblocking : System.Address) return System.Address
   with Import, Convention => C, External_Name => "__cubit_fd_net_socket";
   function Fd_Is_Socket (Fd : int) return int
   with Import, Convention => C, External_Name => "__cubit_fd_is_socket";
   procedure Set_Errno (Value : int);
   procedure Set_Errno (Value : int) is
   begin
      CuBit.Libc_Imports.Errno_Location.all := Value;
   end Set_Errno;

   function Socket_Counters_Of (Fd : int; Counters : System.Address) return int is
      Socket : constant System.Address := Fd_Net_Socket (Fd, System.Null_Address);
      Into : Socket_Counters with Import, Address => Counters;
   begin
      if Socket = System.Null_Address then
         Set_Errno (if Fd_Is_Socket (Fd) /= 0 then ENOTSUP else ENOTSOCK);
         return -1;
      end if;
      declare
         S : Socket_Object with Import, Address => Socket;
         Has_Channel : constant Boolean := S.Buffer /= 0 and then S.State = Open;
      begin
         Into := (Datagrams_Sent => S.Sent, Datagrams_Received => S.Received, Kicks => S.Kicks,
                  Received_Dropped => (if Has_Channel then Word_At (S, Layout.Rx_Dropped_At) else 0),
                  Send_Dropped => (if Has_Channel then Word_At (S, Layout.Tx_Dropped_At) else 0));
      end;
      return 0;
   end Socket_Counters_Of;

   function Socket_Shutdown (Socket : System.Address; How : int) return long is
      S : Socket_Object with Import, Address => Socket;
      First, Is_Open : Boolean;
   begin
      if How = SHUT_WR or else How = SHUT_RDWR then
         Lock (S.Lock'Access);
         First := not S.Write_Shut;
         S.Write_Shut := True;
         Is_Open := S.State = Open;
         Unlock (S.Lock'Access);
         --  FIN once netstack has sent what the ring holds.
         if First and then S.Buffer /= 0 then
            Set_Word (S, Layout.Shut_Write_At, 1);
            if Is_Open then
               Kick (S, 0);
            end if;
         end if;
      end if;
      return 0;
   end Socket_Shutdown;

   procedure Socket_Close (Socket : System.Address) is
      S : Socket_Object with Import, Address => Socket;
      Is_Open : Boolean;
      Arrived : Unsigned_64;
   begin
      Lock (S.Lock'Access);
      S.Closing := True;
      Is_Open := S.State = Open;
      Unlock (S.Lock'Access);
      if S.Listening and then Is_Open then
         --  Once SHUT returns no more arrive: close those that did, and
         --  take back the offers (netstack dropped them with it).
         Send_Shut_Now (S);
         while Take_Arrival (Value_Of (Socket), Arrived) = 1 loop
            Socket_Close (To_Address (Arrived));
         end loop;
         for I in 1 .. Offers loop
            if S.Offered (I) /= 0 then
               Release (S.Offered (I));
            end if;
            S.Offered (I) := 0;
         end loop;
         Release (Value_Of (Socket));
         return;
      end if;
      --  SHUT takes what is left in the send ring, then sends FIN; an OPEN
      --  still in flight is shut when it completes.
      if Is_Open then
         Send_Shut (Value_Of (Socket));
      end if;
      Release (Value_Of (Socket));
   end Socket_Close;

   ---------------------------------------------------------------------------
   --  getaddrinfo's lookup.
   ---------------------------------------------------------------------------
   --  musl's struct address (src/network/lookup.h).
   type Lookup_Address is record
      Family   : int := 0;
      Scope_Id : unsigned := 0;
      Bytes    : Address := [others => 0];
      Sort_Key : int := 0;
   end record with Convention => C;
   Canonical_Bytes : constant := 256;
   Localhost : constant Octets := [127, 0, 0, 1];

   function Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   function Same_Name (A, B : String) return Boolean is
     (A'Length = B'Length
      and then (for all K in 0 .. A'Length - 1 =>
                  Lower (A (A'First + K)) = Lower (B (B'First + K))));

   --  RESOLVE (Layout, "RESOLVE"): Name's addresses, resolved by netstack
   --  in the scope of an endpoint that may name hosts, which also binds
   --  them to the name (so a connect to them, from any process whose scope
   --  covers the name, is allowed). Through the control queue, then the
   --  usual wait: async inside, this call blocks only getaddrinfo.
   --  IPC-012: waits through the process's netstack WAIT (wait bits).
   function Resolve (Name : String; Into : System.Address; Room : Positive) return int;
   function Resolve (Name : String; Into : System.Address; Room : Positive) return int is
      type Result_Array is array (1 .. MAXADDRS) of Lookup_Address;
      Results : Result_Array with Import, Address => Into;
      Slot : Unsigned_64 := No_Endpoint;
      Object : constant System.Address := Socket_New (int (SOCK_STREAM), int (AF_INET));
      R : long;
      Sequence : int;
      State : Tcp_State;
      Count : Natural := 0;
      Why : Unsigned_64 := Layout.Resolve_Not_Granted;
   begin
      Discover_Scopes;
      for I in 1 .. Scope_Count loop
         if Scopes (I).Resolve and then Scopes (I).Action in Connect_TCP | Connect_UDP then
            Slot := Scopes (I).Slot;
            exit;
         end if;
      end loop;
      if Slot = No_Endpoint or else Object = System.Null_Address then
         if Object /= System.Null_Address then
            Release (Value_Of (Object));
         end if;
         return EAI_NONAME;      --  no scope may name hosts
      end if;
      declare
         S : Socket_Object with Import, Address => Object;
      begin
         S.Resolving := True;
         S.Slot := Slot;
         R := Prepare_Channel (Value_Of (Object));
         if R /= 0 then
            Release (Value_Of (Object));
            return EAI_MEMORY;
         end if;
         declare
            Target : String (1 .. Name'Length) with Import,
              Address => To_Address (S.Buffer + Layout.Target_At);
         begin
            Target := Name;
         end;
         Lock (Net_Lock'Access);
         Open_Serial := Open_Serial + 1;
         S.Open_Token := Shift_Left (Open_Serial, 8) or Unsigned_64 (S.Bit);
         Opens_Outstanding := Opens_Outstanding + 1;
         Unlock (Net_Lock'Access);
         Lock (S.Lock'Access);
         S.State := Connecting;
         S.Refs := S.Refs + 1;
         Unlock (S.Lock'Access);
         if not Queue_Submit (Slot, S.Open_Token, Layout.Queue_Resolve, Unsigned_32 (Name'Length),
                              Arenas (S.Arena).Handle, Unsigned_32 (S.Index))
         then
            Lock (Net_Lock'Access);
            Opens_Outstanding := Opens_Outstanding - 1;
            Unlock (Net_Lock'Access);
            Release (Value_Of (Object));    --  the RESOLVE's reference
            Release (Value_Of (Object));
            return EAI_AGAIN;
         end if;
         loop
            Sequence := Readiness_Sequence;
            Collect;
            Lock (S.Lock'Access);
            State := S.State;
            Unlock (S.Lock'Access);
            exit when State in Open | Failed;
            Net_Wait (Sequence, Forever, 0);
         end loop;
         if State = Open then
            declare
               At_Byte : constant Unsigned_64 := S.Buffer + Layout.Resolved_At;
               Stored : constant Unsigned_32 with Import, Address => To_Address (At_Byte);
               Answers : constant Natural :=
                 Natural (Unsigned_32'Min (Stored, Unsigned_32'Min (Layout.Resolved_Maximum,
                                                                     Unsigned_32 (Room))));
            begin
               for K in 1 .. Answers loop
                  declare
                     Entry_At : constant Unsigned_64 := At_Byte + Layout.Resolved_Count_Bytes +
                       Unsigned_64 ((K - 1) * Layout.Resolved_Entry_Bytes);
                     A : constant Address with Import, Address => To_Address (Entry_At);
                  begin
                     if Is_IPv4 (A) then
                        Count := Count + 1;
                        Results (Count) := (Family => int (AF_INET), others => <>);
                        Results (Count).Bytes (0 .. 3) := [A (12), A (13), A (14), A (15)];
                     end if;
                  end;
               end loop;
            end;
         end if;
         Why := S.Channel;
         Release (Value_Of (Object));
         if State = Failed then
            --  netstack says why: a name that is not there, a server that
            --  failed, or one that may answer later.
            return (case Why is
                       when Layout.Resolve_Server_Failure | Layout.Resolve_Refused_By_Server => EAI_FAIL,
                       when Layout.Resolve_Timed_Out | Layout.Resolve_No_Server | Layout.Resolve_Busy =>
                          EAI_AGAIN,
                       when others => EAI_NONAME);
         end if;
      end;
      return (if Count > 0 then int (Count) else EAI_NONAME);
   end Resolve;

   function Lookup_Name (Results, Canonical, Name : System.Address;
                         Family, Flags : int) return int
   is
      First : Lookup_Address with Import, Address => Results;
      Canon : String (1 .. Canonical_Bytes) with Import, Address => Canonical;
      Length : Natural := 0;
      Count : int;
      procedure Set_IPv4 (IPv4 : Octets);
      procedure Set_IPv4 (IPv4 : Octets) is
      begin
         First := (Family => int (AF_INET), others => <>);
         First.Bytes (0 .. 3) := [IPv4 (1), IPv4 (2), IPv4 (3), IPv4 (4)];
      end Set_IPv4;
   begin
      Canon (1) := Character'Val (0);
      if Name /= System.Null_Address then
         declare
            Text : constant String (1 .. Canonical_Bytes - 1) with Import, Address => Name;
         begin
            while Length < Text'Length and then Text (Length + 1) /= Character'Val (0) loop
               Length := Length + 1;
            end loop;
            if Length not in 1 .. Canonical_Bytes - 2 then
               return EAI_NONAME;
            end if;
            Canon (1 .. Length) := Text (1 .. Length);
            Canon (Length + 1) := Character'Val (0);
         end;
      end if;
      if long (Family) not in AF_UNSPEC | AF_INET | AF_INET6 then
         return EAI_FAMILY;
      end if;
      --  No name: the wildcard (passive) or loopback address.
      if Name = System.Null_Address then
         Set_IPv4 (if (Unsigned_32'Mod (Flags) and Unsigned_32 (AI_PASSIVE)) /= 0
                   then [0, 0, 0, 0] else Localhost);
         return 1;
      end if;
      Count := Lookup_IP_Literal (Results, Name, Family);
      if Count /= 0 then
         return Count;
      elsif (Unsigned_32'Mod (Flags) and Unsigned_32 (AI_NUMERICHOST)) /= 0
        or else long (Family) = AF_INET6         --  netstack resolves A records only, yet
      then
         return EAI_NONAME;
      end if;
      declare
         Text : constant String (1 .. Length) with Import, Address => Name;
      begin
         if Same_Name (Text, "localhost") or else Same_Name (Text, "localhost.") then
            Set_IPv4 (Localhost);
            return 1;
         end if;
         return Resolve (Text, Results, MAXADDRS);
      end;
   end Lookup_Name;

end CuBit.Libc_Net;
