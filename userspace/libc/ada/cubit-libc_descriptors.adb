------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Capability_ABI;
with Endpoint_ABI;
with Notification_ABI;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Child_Exits;
with CuBit.Control_Events;
with CuBit.Parameter_Sections;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Libc_ABI; use CuBit.Libc_ABI;
with CuBit.Libc_Arch;
with CuBit.Libc_Imports;
with CuBit.Libc_Rings; use CuBit.Libc_Rings;
with CuBit.Libc_Startup;
with CuBit.Libc_Directory_Entries;
with CuBit.Libc_Descriptor_Rules; use CuBit.Libc_Descriptor_Rules;
with CuBit.Libc_Time;
with CuBit.Path_Names_C;
with CuBit.Program_Descriptions;
with CuBit.Bootstrap_Client;
with CuBit.Outlet_Rings;
with Memory_Object_ABI;
with CuBit.Stream_Rings;
with CuBit.Inlet_Rings;
with CuBit.Filesystem_Queues;
with CuBit.Published_Clock;

with CuBit.Libc_Log;
package body CuBit.Libc_Descriptors is
   Stderr_Outlet : constant String := "unix.stderr";

   package K renames CuBit.Kernel_ABI;
   package FQ renames CuBit.Filesystem_Queues;
   package Entries renames CuBit.Libc_Directory_Entries;

   use type Interfaces.C.long;
   use type Interfaces.C.size_t;
   use type Interfaces.C.unsigned_long;

   ---------------------------------------------------------------------------
   --  Other parts of the libc (file.c, net.c, the stream producer) and musl.
   ---------------------------------------------------------------------------
   function File_Open (Path : System.Address; Directory : int; Options : Unsigned_64;
                       Handle, Size : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_file_open";
   procedure File_Close (Handle : Unsigned_64; Directory : int)
   with Import, Convention => C, External_Name => "__cubit_file_close";
   function File_Read_At (Handle : Unsigned_64; Buffer : System.Address;
                          Count : size_t; Offset : Unsigned_64) return long
   with Import, Convention => C, External_Name => "__cubit_file_read_at";
   function File_Write_At (Handle : Unsigned_64; Buffer : System.Address;
                           Count : size_t; Offset : Unsigned_64) return long
   with Import, Convention => C, External_Name => "__cubit_file_write_at";
   function File_Flush (Handle : Unsigned_64) return long
   with Import, Convention => C, External_Name => "__cubit_file_flush";
   function Directory_Read_Page (Handle : Unsigned_64; Page : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_dir_read_page";
   function File_Describe (Handle : Unsigned_64; Inspection : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_file_describe";
   function File_Resize (Handle : Unsigned_64; Size : Unsigned_64) return long
   with Import, Convention => C, External_Name => "__cubit_file_resize";
   function File_Lock (Handle : Unsigned_64; Options : Unsigned_32; Deadline : Unsigned_64)
     return long
   with Import, Convention => C, External_Name => "__cubit_file_lock";
   function File_Unlock (Handle : Unsigned_64) return long
   with Import, Convention => C, External_Name => "__cubit_file_unlock";
   function File_Byte_Lock
     (Handle : Unsigned_64; Options : Unsigned_32; Start, Length, Deadline : Unsigned_64)
     return long
   with Import, Convention => C, External_Name => "__cubit_file_byte_lock";
   function File_Byte_Get_Lock
     (Handle : Unsigned_64; Options : Unsigned_32; Start, Length : Unsigned_64;
      Info : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_file_byte_get_lock";
   function Handle_Statfs (Handle : Unsigned_64; Buffer : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_handle_statfs";
   function Resolve (Path, Result : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_resolve";
   function Change_Directory (Path : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_chdir";

   function Socket_New (Kind, Family : int) return System.Address
   with Import, Convention => C, External_Name => "__cubit_socket_new";
   procedure Socket_Retain (Socket : System.Address)
   with Import, Convention => C, External_Name => "__cubit_socket_retain";
   procedure Socket_Close (Socket : System.Address)
   with Import, Convention => C, External_Name => "__cubit_socket_close";
   function Socket_Accept (Listener, Result, Address, Length : System.Address;
                        Nonblocking : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_accept";
   function Socket_Read (Socket, Buffer : System.Address; Count : size_t;
                      Nonblocking : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_read";
   function Socket_Write (Socket, Vectors : System.Address; Count : int;
                       Nonblocking : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_write";
   function Socket_Poll (Socket : System.Address; Events : Integer_16) return Integer_16
   with Import, Convention => C, External_Name => "__cubit_socket_poll";
   function Socket_Mask (Socket : System.Address) return Unsigned_64
   with Import, Convention => C, External_Name => "__cubit_socket_mask";
   procedure Net_Wait (Sequence : int; Deadline : unsigned_long; Sockets : Unsigned_64)
   with Import, Convention => C, External_Name => "__cubit_net_wait";
   procedure Net_Interrupt
   with Import, Convention => C, External_Name => "__cubit_net_interrupt";

   function Channel_Import_Poll (Ticket, Into : System.Address; Deadline : Unsigned_64) return int
   with Import, Convention => C, External_Name => "cubit_channel_import_poll";
   function Channel_Import (Ticket, Into : System.Address; Deadline : Unsigned_64) return int
   with Import, Convention => C, External_Name => "cubit_channel_import";
   function Channel_Send (Item, Data : System.Address; Length : size_t) return long
   with Import, Convention => C, External_Name => "cubit_channel_send";
   function Channel_Receive (Item, Data : System.Address; Maximum : size_t) return long
   with Import, Convention => C, External_Name => "cubit_channel_receive";
   function Channel_Readable (Item : System.Address) return long
   with Import, Convention => C, External_Name => "cubit_channel_readable";
   function Channel_Writable (Item : System.Address) return long
   with Import, Convention => C, External_Name => "cubit_channel_writable";
   function Channel_Wait
     (Item : System.Address; Events : Interfaces.C.unsigned; Deadline : Unsigned_64) return int
   with Import, Convention => C, External_Name => "cubit_channel_wait";
   procedure Channel_Arm_Wait (Item : System.Address; Events : Interfaces.C.unsigned)
   with Import, Convention => C, External_Name => "cubit_channel_arm_wait";
   procedure Channel_Close (Item : System.Address)
   with Import, Convention => C, External_Name => "cubit_channel_close";

   Channel_Readable_Event : constant Interfaces.C.unsigned := 1;
   Channel_Writable_Event : constant Interfaces.C.unsigned := 2;
   Channel_Meet_Ms        : constant Unsigned_64 := 30_000;
   Channel_Abandon_Ms     : constant Unsigned_64 := 2_000;
   Channel_Slice_Ms       : constant unsigned_long := 200;

   procedure Stream_Create (Stream : Unsigned_16; Pages : Interfaces.C.unsigned;
                            Type_Tag : Unsigned_16)
   with Import, Convention => C, External_Name => "cubit_stream_create";
   procedure Stream_Adopt (Stream : Unsigned_16; Pages : Interfaces.C.unsigned;
                           Base : System.Address)
   with Import, Convention => C, External_Name => "cubit_stream_adopt";
   function Stream_Write (Stream : Unsigned_16; Data : System.Address;
                          Length : Unsigned_32; Type_Tag : Unsigned_16) return Unsigned_32
   with Import, Convention => C, External_Name => "cubit_stream_write";
   function Stream_Handle_Message (From : long; Message : System.Address) return int
   with Import, Convention => C, External_Name => "cubit_stream_handle_message";
   Stream_Poll_On_Write : int
   with Import, Convention => C, External_Name => "cubit_stream_poll_on_write";

   function Calloc (Count, Size : size_t) return System.Address
   with Import, Convention => C, External_Name => "calloc";
   procedure Free (Memory : System.Address)
   with Import, Convention => C, External_Name => "free";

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

   Sequentially_Consistent : constant int := 5;     --  __ATOMIC_SEQ_CST
   function Atomic_Add (Where : System.Address; Value : Unsigned_32; Order : int)
     return Unsigned_32
   with Import, Convention => Intrinsic, External_Name => "__atomic_add_fetch_4";
   function Atomic_Exchange (Where : System.Address; Value : Unsigned_32; Order : int)
     return Unsigned_32
   with Import, Convention => Intrinsic, External_Name => "__atomic_exchange_4";
   Minus_One : constant Unsigned_32 := Unsigned_32'Last;   --  adds as -1

   ---------------------------------------------------------------------------
   --  The table.
   ---------------------------------------------------------------------------
   Maximum_Descriptors : constant := 1_024;
   subtype Descriptor is Natural range 0 .. Maximum_Descriptors - 1;
   First_Free_Descriptor : constant := 3;     --  after the standard ones

   --  Unset (zero, as the table starts): a descriptor the manifest maps
   --  onto an outlet is then that connector's stream, any other is free
   --  (Settle). None: closed or free.
   type Kinds is (Unset, None, Stream_Out, Stream_In, File, Directory, Pipe_Read, Pipe_Write,
                  Socket_Pair, Net_Socket, Channel_Read);

   --  CuBit.Streams' entry types.
   Type_Raw_Bytes  : constant := CuBit.Stream_Rings.ELEMENT_RAW_BYTES;
   Type_Text_Line  : constant := CuBit.Stream_Rings.ELEMENT_TEXT_LINE;

   --  The descriptor map (Adopt_Ports): for each descriptor number, the
   --  ring of the outlet it writes (0: none), its pages and entry
   --  type. Zero-filled (.bss).
   type Port_Entry is record
      Ring : Unsigned_16 := 0;
      Pages : Interfaces.C.unsigned := 0;
      Type_Tag : Unsigned_16 := 0;
      --  A unix.stderr outlet no launcher lent a ring for: its text goes
      --  into the program's log channel (CuBit.Libc_Log), when it has one.
      Logged : Boolean := False;
      --  An inlet's descriptor (unix.stdin on 0): its slot in Inlets.
      Inlet : Natural := 0;
   end record;
   Ports : array (CuBit.Program_Descriptions.Descriptor_Number) of Port_Entry;
   pragma Suppress_Initialization (Ports);

   --  The inlets the manifest maps onto descriptors (CuBit.Inlet_Rings):
   --  the ring the launcher lent (Base 0: none was, so the stream is empty
   --  and ends at once), its declared pages, and the bytes of the record
   --  being read (Pending (First .. Last)). Zero-filled (.bss).
   Maximum_Inlets : constant := 4;
   subtype Inlet_Slot is Natural range 0 .. Maximum_Inlets;
   type Inlet_State is record
      Lock : aliased CuBit.Libc_Imports.Lock_Word := 0;
      Base : Unsigned_64 := 0;
      Pages : Natural := 0;
      First : Positive := 1;
      Last : Natural := 0;
   end record;
   Inlets : array (1 .. Maximum_Inlets) of Inlet_State;
   pragma Suppress_Initialization (Inlets);
   type Inlet_Bytes is array (1 .. CuBit.Inlet_Rings.Maximum_Record) of Unsigned_8;
   Pending : array (1 .. Maximum_Inlets) of Inlet_Bytes;
   pragma Suppress_Initialization (Pending);
   Inlet_Count : Inlet_Slot := 0;
   Maximum_Record  : constant := 4_096;
   Dispatcher_Stack_Bytes : constant := 64 * 1_024;

   --  Shared open-file descriptions for regular files (POSIX: dup / dup2 /
   --  dup3 / F_DUPFD* share the filesystem.svc handle, file offset, cached
   --  size, and status flags; FD_CLOEXEC stays per-descriptor in Table).
   --  Zero-filled (.bss); Refs = 0 marks a free slot.
   type Open_File_Slot is range 0 .. Maximum_Descriptors;
   subtype Active_File_Slot is Open_File_Slot range 1 .. Maximum_Descriptors;
   type Open_File_Description is record
      Refs   : Natural     := 0;
      Handle : Unsigned_64 := 0;
      Offset : Unsigned_64 := 0;
      Size   : Unsigned_64 := 0;
      Flags  : long        := 0;
   end record;
   File_Descs : array (Active_File_Slot) of Open_File_Description;
   pragma Suppress_Initialization (File_Descs);

   --  Pointers (to a listing, a name, rings, a socket) as integers, so the
   --  table is a static aggregate with no elaboration code.
   type Descriptor_Entry is record
      Kind          : Kinds := None;      --  None when set by an aggregate
      Stream        : Unsigned_16 := 0;
      Created       : Boolean := False;
      Handle        : Unsigned_64 := 0;     --  filesystem.svc handle (Directory) / inlet slot
      File_Slot     : Open_File_Slot := 0;  --  File: index into File_Descs
      Offset, Size  : Unsigned_64 := 0;
      Close_On_Exec : Boolean := False;
      Flags         : long := 0;
      Listing       : Unsigned_64 := 0;     --  Directory: its Listing
      Name          : Unsigned_64 := 0;     --  Directory: its CuBit name
      Ring          : Unsigned_64 := 0;     --  the ring this end reads
      Peer          : Unsigned_64 := 0;     --  Pair: the ring it writes
      Socket        : Unsigned_64 := 0;     --  Net_Socket
   end record;

   --  Zero-filled (.bss): every entry starts Unset.
   Table : array (Descriptor) of Descriptor_Entry;
   pragma Suppress_Initialization (Table);

   --  An Unset entry as what it stands for: the standard stream of fd 1
   --  or 2, else free.
   procedure Settle (Fd : Descriptor);
   procedure Settle (Fd : Descriptor) is
   begin
      if Table (Fd).Kind = Unset then
         Table (Fd) :=
           (Kind => (if Fd <= Ports'Last and then Ports (Fd).Inlet /= 0 then Stream_In
                     elsif Fd <= Ports'Last and then Ports (Fd).Ring /= 0 then Stream_Out
                     else None),
            Stream => (if Fd <= Ports'Last then Ports (Fd).Ring else 0),
            Created => False,
            --  Stream_In: its slot in Inlets.
            Handle => (if Fd <= Ports'Last then Unsigned_64 (Ports (Fd).Inlet) else 0),
            File_Slot => 0,
            Offset | Size => 0, Close_On_Exec => False,
            Flags => 0, Listing | Name | Ring | Peer | Socket => 0);
      end if;
   end Settle;

   --  A outlet ring's size and entry type, from the descriptor map.
   function Pages_Of (Ring : Unsigned_16) return Interfaces.C.unsigned;
   function Pages_Of (Ring : Unsigned_16) return Interfaces.C.unsigned is
   begin
      for P of Ports loop
         if P.Ring = Ring then
            return P.Pages;
         end if;
      end loop;
      return 1;
   end Pages_Of;

   --  Whether Ring is a unix.stderr outlet whose text goes to the log
   --  channel (no launcher's ring, and the program has a logstore entry).
   function Logged_Stream (Ring : Unsigned_16) return Boolean;
   function Logged_Stream (Ring : Unsigned_16) return Boolean is
   begin
      for P of Ports loop
         if P.Ring = Ring and then Ring /= 0 then
            return P.Logged and then CuBit.Libc_Log.Takes_Stderr;
         end if;
      end loop;
      return False;
   end Logged_Stream;

   function Type_Of (Ring : Unsigned_16) return Unsigned_16;
   function Type_Of (Ring : Unsigned_16) return Unsigned_16 is
   begin
      for P of Ports loop
         if P.Ring = Ring then
            return P.Type_Tag;
         end if;
      end loop;
      return Type_Raw_Bytes;
   end Type_Of;

   procedure Adopt_Ports (Trailer : System.Address; Length : Natural) is
      package PD renames CuBit.Program_Descriptions;
      package PR renames CuBit.Outlet_Rings;
      package PS renames CuBit.Parameter_Sections;
      use type PD.Connector_Direction;
      use type PD.Element_Kind;
      S : PD.Signature;
      Rings : PR.Table;
      Accepted, Present, Rings_Valid : Boolean := False;
      Ring_Length : PR.Table_Length := 0;
   begin
      for P of Ports loop
         P := (others => <>);
      end loop;
      for I of Inlets loop
         I := (others => <>);
      end loop;
      Inlet_Count := 0;
      if Length = 0 or else Length > PR.Maximum_Bytes + PS.Maximum_Section_Bytes + PD.Maximum_Descriptor_Bytes then
         return;
      end if;
      declare
         Item : constant PR.Bytes (1 .. Length) with Import, Address => Trailer;
      begin
         PR.Measure (Item, Present, Ring_Length);
         if Present then
            PR.Decode (Item (1 .. Ring_Length), Rings, Rings_Valid);
         end if;
         if Length = Ring_Length then
            return;
         end if;
         declare
            --  The typed parameters section (the program's binding reads
            --  it), if any, then the description.
            After_Rings : constant PS.Bytes (1 .. Length - Ring_Length)
            with Import, Address => Item (Ring_Length + 1)'Address;
            Section_Present : Boolean;
            Section_Length : PS.Section_Length;
         begin
            PS.Measure (After_Rings, Section_Present, Section_Length);
            if After_Rings'Length - Section_Length not in 1 .. PD.Maximum_Descriptor_Bytes then
               return;
            end if;
            declare
               Description : constant PD.Bytes (1 .. After_Rings'Length - Section_Length)
               with Import, Address => After_Rings (Section_Length + 1)'Address;
            begin
               PD.Decode (Description, S, Accepted);
            end;
         end;
      end;
      if not Accepted then
         return;
      end if;
      for D of S.Descriptors (1 .. S.Descriptor_Total) loop
         if S.Connectors (D.Target).Direction = PD.Inlet and then Inlet_Count < Maximum_Inlets then
            --  An inlet (unix.stdin on 0): read from the ring its launcher
            --  lends, if one does (below).
            Inlet_Count := Inlet_Count + 1;
            Inlets (Inlet_Count).Pages := Natural (S.Connectors (D.Target).Pages);
            Ports (D.Number) :=
              (Ring => PD.Ring_Id (D.Target),
               Pages => Interfaces.C.unsigned (S.Connectors (D.Target).Pages),
               Type_Tag => (if S.Connectors (D.Target).Element = PD.Text_Lines
                            then Type_Text_Line else Type_Raw_Bytes),
               Logged => False, Inlet => Inlet_Count);
         elsif D.Number > 0 and then S.Connectors (D.Target).Direction = PD.Outlet then
            Ports (D.Number) :=
              (Ring => PD.Ring_Id (D.Target),
               Pages => Interfaces.C.unsigned (S.Connectors (D.Target).Pages),
               Type_Tag => (if S.Connectors (D.Target).Element = PD.Text_Lines
                            then Type_Text_Line else Type_Raw_Bytes),
               Logged => S.Connectors (D.Target).Name_Length = Stderr_Outlet'Length
                 and then S.Connectors (D.Target).Name (1 .. Stderr_Outlet'Length) = Stderr_Outlet,
               Inlet => 0);
         end if;
      end loop;
      --  Rings the launcher lent: produce into them (Stream_Create then
      --  finds them and makes none). Each ring handle arrived via the
      --  bootstrap meeting and was cached by CuBit.Bootstrap_Client.
      if Rings_Valid then
         declare
            function Map_Ring (Pending : Unsigned_64) return Unsigned_64 is
               Handle : constant Unsigned_64 :=
                 CuBit.Bootstrap_Client.Resolved_Handle (Pending);
               M : aliased K.Message :=
                 (Label  => Unsigned_32 (Memory_Object_ABI.Map_Label),
                  Length => Unsigned_8 (Memory_Object_ABI.Map_Words),
                  Words  => [Memory_Object_ABI.Map_Read_Write, 0, 0, 0],
                  others => <>);
               Tag : Unsigned_64;
            begin
               if Handle = 0 then
                  return K.Failed;
               end if;
               Tag := CuBit.Kernel_Calls.Call
                 (K.Call_Endpoint, Handle, Unsigned_64 (To_Integer (M'Address)), 0, K.Forever);
               if Tag = 0 or else Tag = K.Failed
                 or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
                 or else M.Words (Memory_Object_ABI.Outcome_Word)
                         /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
                 or else M.Words (Memory_Object_ABI.Value_Word) = 0
               then
                  return K.Failed;
               end if;
               return M.Words (Memory_Object_ABI.Value_Word);
            end Map_Ring;
         begin
            for E of Rings.Entries (1 .. Rings.Count) loop
               if E.Outlet < S.Connector_Total and then S.Connectors (E.Outlet).Direction = PD.Inlet then
                  --  An inlet's ring: this program reads it (and moves its
                  --  cursor in the control page, so the mapping is writable).
                  declare
                     Mapped : constant Unsigned_64 := Map_Ring (E.Grant);
                  begin
                     if Mapped /= K.Failed then
                        for P of Ports loop
                           if P.Ring = PD.Ring_Id (E.Outlet) and then P.Inlet /= 0 then
                              Inlets (P.Inlet).Base := Mapped;
                           end if;
                        end loop;
                     end if;
                  end;
               elsif E.Outlet < S.Connector_Total and then S.Connectors (E.Outlet).Direction = PD.Outlet then
                  declare
                     Pages : constant Unsigned_64 := Unsigned_64 (S.Connectors (E.Outlet).Pages);
                     Mapped : constant Unsigned_64 := Map_Ring (E.Grant);
                  begin
                     if Mapped /= K.Failed then
                        Stream_Adopt (PD.Ring_Id (E.Outlet), Interfaces.C.unsigned (Pages),
                                      To_Address (Integer_Address (Mapped)));
                        --  The launcher reads it: not the log channel.
                        for P of Ports loop
                           if P.Ring = PD.Ring_Id (E.Outlet) then
                              P.Logged := False;
                           end if;
                        end loop;
                     end if;
                  end;
               end if;
            end loop;
         end;
      end if;
   end Adopt_Ports;

   function Is_Free (Fd : Descriptor) return Boolean;
   function Is_Free (Fd : Descriptor) return Boolean is
   begin
      Settle (Fd);
      return Table (Fd).Kind = None;
   end Is_Free;

   --  Descriptor allocation and each file's offset; the stream table.
   Table_Lock : aliased CuBit.Libc_Imports.Lock_Word := 0;
   Stream_Lock : aliased CuBit.Libc_Imports.Lock_Word := 0;

   procedure Lock (Word : access CuBit.Libc_Imports.Lock_Word)
     renames CuBit.Libc_Imports.Lock;
   procedure Unlock (Word : access CuBit.Libc_Imports.Lock_Word)
     renames CuBit.Libc_Imports.Unlock;

   --  A pipe or socket-pair ring, shared by its ends (calloc'd).
   --  Once promoted by Bind_Pipe_Channel, writes go straight into
   --  Direct_Channel's shared-memory ring with zero intermediate copies.
   --  For a promoted Socket_Pair, Reverse_Ring holds a writer reference on
   --  the reverse direction so closing the exported end does not prematurely
   --  signal POLLHUP on the local peer until the remote channel ends.
   type Ring_Object is record
      Lock           : aliased CuBit.Libc_Imports.Lock_Word := 0;
      Direct_Channel : System.Address := System.Null_Address;
      Reverse_Ring   : Unsigned_64 := 0;
      R              : Ring;
   end record;
   Ring_Object_Bytes : constant size_t := Ring_Object'Size / 8;

   --  A direct channel-backed reader fd (Channel_Read, calloc'd).
   type Ticket_Words is array (0 .. 2) of Unsigned_64 with Convention => C;
   type Channel_Start_State is (Idle, Starting, Ready);
   type Channel_Pipe_State is record
      Lock        : aliased CuBit.Libc_Imports.Lock_Word := 0;
      Channel     : System.Address := System.Null_Address;
      Ticket      : Ticket_Words := [0, 0, 0];
      Start_State : Channel_Start_State := Idle;
      Refs        : Natural := 1;
   end record;
   Channel_Pipe_Bytes : constant size_t := Channel_Pipe_State'Size / 8;
   Ticket_Bytes       : constant size_t := Ticket_Words'Size / 8;

   --  A directory being listed: one page and the next entry.
   --  A directory descriptor's current Directory.Page.V2: a checked private
   --  copy, the next entry's offset and how many entries are left.
   type Listing is record
      Page   : Entries.DP.Page;
      Next   : Natural := 0;
      Left   : Natural := 0;
      Used   : Natural := 0;
      Loaded : Boolean := False;
      Ended  : Boolean := False;
   end record;
   Listing_Bytes : constant size_t := Listing'Size / 8;

   --  Directory.Inspection.V1, as file.c fills it.
   type Inspection is record
      Valid, Mode : Unsigned_32 := 0;
      Size, Modified_Ms, Changed_Ms, Accessed_Ms : Unsigned_64 := 0;
      Links, Owner, Group, Reserved : Unsigned_32 := 0;
      Object : Unsigned_64 := 0;
   end record with Convention => C;

   subtype Stat_Record is CuBit.Libc_Arch.Stat_Record;
   function Empty_Stat return Stat_Record renames CuBit.Libc_Arch.Empty_Stat;
   Volume_Shift : constant := 32;    --  an inspection's object: volume << 32 | inode

   function To_Long is new Ada.Unchecked_Conversion (Unsigned_64, long);

   function To_Address (Value : Unsigned_64) return System.Address is
     (System.Storage_Elements.To_Address (Integer_Address (Value)));
   function Value_Of (Where : System.Address) return Unsigned_64 is
     (Unsigned_64 (To_Integer (Where)));
   function Error (Value : int) return long is (-long (Value));

   function Valid_Descriptor (Fd : int) return Boolean;
   function Valid_Descriptor (Fd : int) return Boolean is
   begin
      if Fd not in 0 .. Maximum_Descriptors - 1 then
         return False;
      end if;
      Settle (Integer (Fd));
      return Table (Integer (Fd)).Kind /= None;
   end Valid_Descriptor;

   function Nonblocking (E : Descriptor_Entry) return int is
     (if Has (E.Flags, O_NONBLOCK) then 1 else 0);

   ---------------------------------------------------------------------------
   --  Readiness.
   ---------------------------------------------------------------------------
   Events : aliased int := 0 with Volatile;
   --  Threads waiting on Events: the wake is skipped when there are none.
   --  Both counters change with locked (fully ordered) instructions, so
   --  either the waker sees the waiter or the waiter's futex check sees the
   --  new count and does not sleep.
   Waiters : aliased int := 0 with Volatile;

   procedure Readiness_Changed is
      Ignore : Unsigned_32;
      Ignore_Woken : Unsigned_64;
   begin
      Ignore := Atomic_Add (Events'Address, 1, Sequentially_Consistent);
      if Waiters /= 0 then
         Ignore_Woken := CuBit.Kernel_Calls.Call
           (K.Wake, Notification_ABI.Private_Word, Value_Of (Events'Address), K.Forever);
      end if;
      Net_Interrupt;
   end Readiness_Changed;

   function Readiness_Sequence return int is (Events);

   --  Wait until Events moves on from Sequence, or the deadline (kernel
   --  milliseconds; Forever: none) passes.
   procedure Readiness_Wait (Sequence : int; Deadline : unsigned_long) is
      Ignore : Unsigned_32;
      Ignore_Result : Unsigned_64;
   begin
      Ignore := Atomic_Add (Waiters'Address, 1, Sequentially_Consistent);
      --  The process's private futex table (Notification_ABI), microseconds.
      Ignore_Result := CuBit.Kernel_Calls.Call
        (K.Wait_One, Notification_ABI.Private_Word, Value_Of (Events'Address),
         Unsigned_64 (Unsigned_32'Mod (Sequence)),
         (if Unsigned_64 (Deadline) = K.Forever then Notification_ABI.Forever
          elsif Unsigned_64 (Deadline) > (K.Forever - 1) / 1_000 then Notification_ABI.Forever
          else Unsigned_64 (Deadline) * 1_000));
      Ignore := Atomic_Add (Waiters'Address, Minus_One, Sequentially_Consistent);
   end Readiness_Wait;

   ---------------------------------------------------------------------------
   --  The mailbox dispatcher: every message the process receives; stream
   --  subscriptions are served, anything else is not this libc's yet.
   ---------------------------------------------------------------------------
   procedure Note_Event (Item : System.Address)
   with Import, Convention => C, External_Name => "__cubit_note_event";

   function Channels_Serve (From : Unsigned_64; Msg, Transfer : System.Address) return int
   with Import, Convention => C, External_Name => "__cubit_channels_serve";

   function Dispatcher (Unused : System.Address) return System.Address
   with Convention => C;
   function Dispatcher (Unused : System.Address) return System.Address is
      M : aliased K.Message;
      Raw_List : aliased array (1 .. Capability_ABI.Transfer_List_Bytes / 8) of Unsigned_64;
      Header : Capability_ABI.Transfer_Header with Import, Address => Raw_List'Address;
      Rec_Words : array (1 .. Capability_ABI.Max_Message_Handles) of Unsigned_64
        with Import,
             Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Words_Offset);
      From : Unsigned_64;
      Handled : int;
      Ignore_Refused : Unsigned_64;
   begin
      loop
         M := (others => <>);
         Raw_List := [others => 0];
         Header (Capability_ABI.Take_Capacity) := 4;
         From := CuBit.Kernel_Calls.Call
           (K.Reply_Recv, Endpoint_ABI.No_Reply, 0, 0,
            CuBit.Libc_Startup.Own_Recv_Handle, Value_Of (M'Address),
            Value_Of (Raw_List'Address), Endpoint_ABI.Forever);
         --  Nothing (the receive ended without a request: the process is
         --  ending) and Refused are not senders: nothing to handle or answer
         --  (S2 review).
         if not Endpoint_ABI.Received (From) then
            goto Next;
         end if;
         --  Receive takes events too: a child's exit goes to waitpid's
         --  bookkeeping (it would otherwise be lost to the stream handler),
         --  and a control message is taken there (CuBit.Libc_Process).
         --  Only the kernel's (no sender): a client's call with that label is
         --  not one.
         if (M.Label = CuBit.Child_Exits.Event_Label or else M.Label = CuBit.Child_Exits.Notice_Label
             or else M.Label = CuBit.Control_Events.Control_Label)
           and then From = 0
         then
            Note_Event (M'Address);
         else
            Handled := Channels_Serve (From, M'Address, Raw_List'Address);
            if Handled = 0 then
               --  Close any unhandled received capabilities.
               declare
                  Rec_Count : constant Natural :=
                    Natural (Unsigned_64'Min (Header (Capability_ABI.Received_Count),
                                              Capability_ABI.Max_Message_Handles));
               begin
                  for K_Idx in 1 .. Rec_Count loop
                     if Rec_Words (K_Idx) /= 0 then
                        Ignore_Refused := CuBit.Kernel_Calls.Call (K.Close_Handle, Rec_Words (K_Idx));
                     end if;
                  end loop;
               end;
               Lock (Stream_Lock'Access);
               Handled := Stream_Handle_Message (To_Long (From), M'Address);
               Unlock (Stream_Lock'Access);
               --  A request this libc does not serve is refused, never left
               --  waiting for a reply that would not come.
               if Handled = 0 and then From /= 0 then
                  declare
                     Refused : aliased K.Message := (Label => K.Reply_Error, others => <>);
                  begin
                     Ignore_Refused := CuBit.Kernel_Calls.Call
                       (K.Reply_Recv, Endpoint_ABI.Reply_Current, Value_Of (Refused'Address),
                        0, 0, 0, 0, Endpoint_ABI.Now);
                  end;
               end if;
            end if;
         end if;
         <<Next>>
         exit when False;                --  the thread serves until exit
      end loop;
      return System.Null_Address;
   end Dispatcher;

   Dispatcher_Started : aliased int := 0 with Volatile;
   function Dispatcher_Running return int is (Dispatcher_Started)
   with Export, Convention => C, External_Name => "__cubit_dispatcher_running";
   procedure Start_Dispatcher
   with Export, Convention => C, External_Name => "__cubit_start_dispatcher";
   procedure Start_Dispatcher is
      Attributes : Storage_Array (1 .. Pthread_Attribute_Bytes);
      Thread : aliased Interfaces.C.unsigned_long := 0;
      Ignore : int;
   begin
      if Atomic_Exchange (Dispatcher_Started'Address, 1, Sequentially_Consistent) /= 0 then
         return;
      end if;
      Ignore := Pthread_Attr_Init (Attributes'Address);
      Ignore := Pthread_Attr_Set_Detach_State (Attributes'Address, PTHREAD_CREATE_DETACHED);
      Ignore := Pthread_Attr_Set_Stack_Size (Attributes'Address, Dispatcher_Stack_Bytes);
      Ignore := Pthread_Create (Thread'Address, Attributes'Address,
                                Dispatcher'Access, System.Null_Address);
      Ignore := Pthread_Attr_Destroy (Attributes'Address);
   end Start_Dispatcher;

   ---------------------------------------------------------------------------
   --  Allocation.
   ---------------------------------------------------------------------------
   --  The lowest free descriptor from From, claimed as Kind; -EMFILE if none.
   function Allocate (Kind : Kinds) return long;
   function Allocate (Kind : Kinds) return long is
   begin
      Lock (Table_Lock'Access);
      for Fd in First_Free_Descriptor .. Descriptor'Last loop
         if Is_Free (Fd) then
            Table (Fd) := (Kind => Kind, others => <>);
            Unlock (Table_Lock'Access);
            return long (Fd);
         end if;
      end loop;
      Unlock (Table_Lock'Access);
      return Error (EMFILE);
   end Allocate;

   function New_Ring return Unsigned_64;
   function New_Ring return Unsigned_64 is
      Memory : constant System.Address := Calloc (1, Ring_Object_Bytes);
   begin
      return Value_Of (Memory);
   end New_Ring;

   procedure Release_Ring (Address : Unsigned_64; Reader : Boolean);
   procedure Release_Ring (Address : Unsigned_64; Reader : Boolean) is
      Object : Ring_Object with Import, Address => To_Address (Address);
      Last : Boolean;
      Close_Ch : System.Address := System.Null_Address;
      Rev_Ring : Unsigned_64 := 0;
   begin
      Lock (Object.Lock'Access);
      if Reader then
         Object.R.Readers := Object.R.Readers - 1;
      else
         Object.R.Writers := Object.R.Writers - 1;
         if Object.R.Writers = 0 and then Object.Direct_Channel /= System.Null_Address then
            Close_Ch := Object.Direct_Channel;
            Object.Direct_Channel := System.Null_Address;
            Rev_Ring := Object.Reverse_Ring;
            Object.Reverse_Ring := 0;
         end if;
      end if;
      Last := Object.R.Readers = 0 and then Object.R.Writers = 0
        and then Object.Direct_Channel = System.Null_Address;
      Unlock (Object.Lock'Access);
      if Close_Ch /= System.Null_Address then
         Channel_Close (Close_Ch);
      end if;
      if Rev_Ring /= 0 then
         Release_Ring (Rev_Ring, Reader => False);
      end if;
      if Last then
         Free (To_Address (Address));
      end if;
   end Release_Ring;

   procedure Set_Pair (Pair : System.Address; First, Second : long);
   procedure Set_Pair (Pair : System.Address; First, Second : long) is
      type Two is array (1 .. 2) of int;
      Result : Two with Import, Address => Pair;
   begin
      Result := [int (First), int (Second)];
   end Set_Pair;

   function Pipe (Pair : System.Address; Flags : int) return long is
      R : constant Unsigned_64 := New_Ring;
      Reader, Writer : long;
   begin
      if R = 0 then
         return Error (ENOMEM);
      end if;
      Reader := Allocate (Pipe_Read);
      if Reader < 0 then
         Free (To_Address (R));
         return Reader;
      end if;
      Writer := Allocate (Pipe_Write);
      if Writer < 0 then
         Table (Integer (Reader)).Kind := None;
         Free (To_Address (R));
         return Writer;
      end if;
      declare
         Object : Ring_Object with Import, Address => To_Address (R);
      begin
         Object.R.Readers := 1;
         Object.R.Writers := 1;
      end;
      for End_Fd in 1 .. 2 loop
         declare
            E : Descriptor_Entry renames
              Table (Integer (if End_Fd = 1 then Reader else Writer));
         begin
            E.Ring := R;
            E.Flags := To_Long ((Bits (long (Flags)) and Bits (O_NONBLOCK))
                                 or Bits (if End_Fd = 1 then O_RDONLY else O_WRONLY));
            E.Close_On_Exec := Has (long (Flags), O_CLOEXEC);
         end;
      end loop;
      Set_Pair (Pair, Reader, Writer);
      return 0;
   end Pipe;

   --  socketpair(AF_UNIX, SOCK_STREAM): end 0 reads ring A and writes ring
   --  B, end 1 the reverse.
   function Socketpair (Pair : System.Address; Flags : int) return long is
      A : constant Unsigned_64 := New_Ring;
      B : constant Unsigned_64 := New_Ring;
      X, Y : long;
   begin
      if A = 0 or else B = 0 then
         Free (To_Address (A));
         Free (To_Address (B));
         return Error (ENOMEM);
      end if;
      X := Allocate (Socket_Pair);
      if X < 0 then
         Free (To_Address (A));
         Free (To_Address (B));
         return X;
      end if;
      Y := Allocate (Socket_Pair);
      if Y < 0 then
         Table (Integer (X)).Kind := None;
         Free (To_Address (A));
         Free (To_Address (B));
         return Y;
      end if;
      for Each in 1 .. 2 loop
         declare
            Object : Ring_Object with Import,
              Address => To_Address (if Each = 1 then A else B);
         begin
            Object.R.Readers := 1;
            Object.R.Writers := 1;
         end;
      end loop;
      Table (Integer (X)).Ring := A;
      Table (Integer (X)).Peer := B;
      Table (Integer (Y)).Ring := B;
      Table (Integer (Y)).Peer := A;
      for Each in 1 .. 2 loop
         declare
            Fd : constant Integer := Integer (if Each = 1 then X else Y);
         begin
            Table (Fd).Flags :=
              To_Long ((Bits (long (Flags)) and Bits (O_NONBLOCK)) or Bits (O_RDWR));
            Table (Fd).Close_On_Exec := Has (long (Flags), O_CLOEXEC);
         end;
      end loop;
      Set_Pair (Pair, X, Y);
      return 0;
   end Socketpair;

   ---------------------------------------------------------------------------
   --  Pipes and socket pairs.
   ---------------------------------------------------------------------------
   function Ring_Write (E : Descriptor_Entry; Vectors : System.Address; Count : int)
     return long;
   function Ring_Write (E : Descriptor_Entry; Vectors : System.Address; Count : int)
     return long
   is
      Target : constant Unsigned_64 := (if E.Kind = Socket_Pair then E.Peer else E.Ring);
      Object : Ring_Object with Import, Address => To_Address (Target);
      type Vector_Array is array (1 .. IOV_MAX) of Io_Vector;
      V : constant Vector_Array with Import, Address => Vectors;
      Wanted : Unsigned_64 := 0;
      Done : Natural;
      Sequence : int;
   begin
      if Count not in 0 .. IOV_MAX then
         return Error (EINVAL);
      end if;
      for I in 1 .. Integer (Count) loop
         Wanted := Wanted + V (I).Length;
      end loop;
      if Wanted = 0 then
         return 0;
      end if;
      loop
         Sequence := Events;
         Done := 0;
         Lock (Object.Lock'Access);
         if Object.Direct_Channel /= System.Null_Address then
            declare
               Ch : constant System.Address := Object.Direct_Channel;
               Sent : long := 0;
               Ended : Boolean := False;
               Space : long;
            begin
               for I in 1 .. Integer (Count) loop
                  if V (I).Length > 0 then
                     Sent := Channel_Send (Ch, To_Address (V (I).Base), size_t (V (I).Length));
                     if Sent > 0 then
                        Done := Done + Natural (Sent);
                        exit when Unsigned_64 (Sent) < V (I).Length;
                     elsif Sent < 0 then
                        Ended := True;
                        exit;
                     else
                        exit;
                     end if;
                  end if;
               end loop;
               if Done > 0 then
                  Unlock (Object.Lock'Access);
                  return long (Done);
               elsif Ended then
                  Unlock (Object.Lock'Access);
                  return Error (EPIPE);
               elsif Has (E.Flags, O_NONBLOCK) then
                  Unlock (Object.Lock'Access);
                  return Error (EAGAIN);
               end if;
               Channel_Arm_Wait (Ch, Channel_Writable_Event);
               Space := Channel_Writable (Ch);
               if Space /= 0 then
                  Channel_Arm_Wait (Ch, 0);
                  Unlock (Object.Lock'Access);
               else
                  Unlock (Object.Lock'Access);
                  Net_Wait (Sequence,
                            unsigned_long (CuBit.Published_Clock.Milliseconds) + Channel_Slice_Ms,
                            0);
               end if;
            end;
         else
            if Object.R.Readers = 0 then
               Unlock (Object.Lock'Access);
               return Error (EPIPE);
            end if;
            --  Copy what fits, in order: a short write is allowed.
            for I in 1 .. Integer (Count) loop
               declare
                  Chunk : constant Natural :=
                    Natural (Unsigned_64'Min (V (I).Length, Ring_Bytes));
                  Source : constant Bytes (1 .. Chunk)
                  with Import, Address => To_Address (V (I).Base);
                  Put_Count : Ring_Count;
               begin
                  Put (Object.R, Source, Put_Count);
                  Done := Done + Put_Count;
                  exit when Unsigned_64 (Put_Count) < V (I).Length;
               end;
            end loop;
            Unlock (Object.Lock'Access);
            if Done > 0 then
               Readiness_Changed;
               return long (Done);
            elsif Has (E.Flags, O_NONBLOCK) then
               return Error (EAGAIN);
            end if;
            Readiness_Wait (Sequence, unsigned_long (K.Forever));
         end if;
      end loop;
   end Ring_Write;

   function Ring_Read (E : Descriptor_Entry; Buffer : System.Address; Count : size_t)
     return long;
   function Ring_Read (E : Descriptor_Entry; Buffer : System.Address; Count : size_t)
     return long
   is
      Object : Ring_Object with Import, Address => To_Address (E.Ring);
      Wanted : constant Natural := Natural (size_t'Min (Count, Ring_Bytes));
      Target : Bytes (1 .. Wanted) with Import, Address => Buffer;
      Got : Ring_Count;
      Ended : Boolean;
      Sequence : int;
   begin
      if Wanted = 0 then
         return 0;
      end if;
      loop
         Sequence := Events;
         Lock (Object.Lock'Access);
         if Object.R.Length > 0 then
            Take (Object.R, Target, Got);
            Unlock (Object.Lock'Access);
            Readiness_Changed;
            return long (Got);
         end if;
         Ended := Object.R.Writers = 0;
         Unlock (Object.Lock'Access);
         if Ended then
            return 0;
         elsif Has (E.Flags, O_NONBLOCK) then
            return Error (EAGAIN);
         end if;
         Readiness_Wait (Sequence, unsigned_long (K.Forever));
      end loop;
   end Ring_Read;

   ---------------------------------------------------------------------------
   --  Direct channel-backed descriptors (Channel_Read & Bind_Pipe_Channel).
   ---------------------------------------------------------------------------
   function Abandon_Ticket_Main (Argument : System.Address) return System.Address
   with Convention => C;
   function Abandon_Ticket_Main (Argument : System.Address) return System.Address is
      End_Ptr : aliased System.Address := System.Null_Address;
      Deadline : constant Unsigned_64 :=
        CuBit.Published_Clock.Milliseconds + Channel_Abandon_Ms;
   begin
      if Argument /= System.Null_Address then
         if Channel_Import (Argument, End_Ptr'Address, Deadline) = 0
           and then End_Ptr /= System.Null_Address
         then
            Channel_Close (End_Ptr);
         end if;
         Free (Argument);
      end if;
      return System.Null_Address;
   end Abandon_Ticket_Main;

   procedure Spawn_Abandon (Ticket : Ticket_Words);
   procedure Spawn_Abandon (Ticket : Ticket_Words) is
      Copy : constant System.Address := Calloc (1, Ticket_Bytes);
      Attributes : Storage_Array (1 .. Pthread_Attribute_Bytes);
      Thread : aliased Unsigned_64 := 0;
      Ignore : int;
      Started : int;
   begin
      if Copy = System.Null_Address then
         return;
      end if;
      declare
         Dst : Ticket_Words with Import, Address => Copy;
      begin
         Dst := Ticket;
      end;
      Ignore := Pthread_Attr_Init (Attributes'Address);
      Ignore := Pthread_Attr_Set_Detach_State (Attributes'Address, PTHREAD_CREATE_DETACHED);
      Ignore := Pthread_Attr_Set_Stack_Size (Attributes'Address, Dispatcher_Stack_Bytes);
      Started := Pthread_Create (Thread'Address, Attributes'Address,
                                 Abandon_Ticket_Main'Access, Copy);
      Ignore := Pthread_Attr_Destroy (Attributes'Address);
      if Started /= 0 then
         Free (Copy);
      end if;
   end Spawn_Abandon;

   procedure Ensure_Channel_Started (State_Addr : Unsigned_64);
   procedure Ensure_Channel_Started (State_Addr : Unsigned_64) is
      State : Channel_Pipe_State with Import, Address => To_Address (State_Addr);
      Ticket_Copy : aliased Ticket_Words;
      Do_Start : Boolean := False;
      Sequence : int;
      End_Ptr : aliased System.Address := System.Null_Address;
      Deadline : Unsigned_64;
      Go : aliased Unsigned_8 := Character'Pos ('G');
      Sent : long;
      Free_Now : Boolean := False;
   begin
      loop
         Sequence := Events;
         Lock (State.Lock'Access);
         case State.Start_State is
            when Ready =>
               Unlock (State.Lock'Access);
               return;
            when Idle =>
               State.Start_State := Starting;
               Ticket_Copy := State.Ticket;
               Do_Start := True;
               Unlock (State.Lock'Access);
               exit;
            when Starting =>
               Unlock (State.Lock'Access);
               Readiness_Wait (Sequence, unsigned_long (K.Forever));
         end case;
      end loop;

      if Do_Start then
         Deadline := CuBit.Published_Clock.Milliseconds + Channel_Meet_Ms;
         if Channel_Import_Poll (Ticket_Copy'Address, End_Ptr'Address, Deadline) = 0
           and then End_Ptr /= System.Null_Address
         then
            Sent := Channel_Send (End_Ptr, Go'Address, 1);
            if Sent = 0 then
               if Channel_Wait (End_Ptr, Channel_Writable_Event, Deadline) > 0 then
                  Sent := Channel_Send (End_Ptr, Go'Address, 1);
               end if;
            end if;
            if Sent /= 1 then
               Channel_Close (End_Ptr);
               End_Ptr := System.Null_Address;
            end if;
         else
            End_Ptr := System.Null_Address;
         end if;

         Lock (State.Lock'Access);
         State.Start_State := Ready;
         if State.Refs = 0 then
            Free_Now := True;
         else
            State.Channel := End_Ptr;
            End_Ptr := System.Null_Address;
         end if;
         Unlock (State.Lock'Access);

         if End_Ptr /= System.Null_Address then
            Channel_Close (End_Ptr);
         end if;
         if Free_Now then
            Free (To_Address (State_Addr));
         end if;
         Readiness_Changed;
      end if;
   end Ensure_Channel_Started;

   procedure Release_Channel_State (State_Addr : Unsigned_64);
   procedure Release_Channel_State (State_Addr : Unsigned_64) is
      State : Channel_Pipe_State with Import, Address => To_Address (State_Addr);
      Close_Ch : System.Address := System.Null_Address;
      Do_Abandon : Boolean := False;
      Ticket_Copy : Ticket_Words := [0, 0, 0];
      Do_Free : Boolean := False;
   begin
      Lock (State.Lock'Access);
      if State.Refs > 0 then
         State.Refs := State.Refs - 1;
      end if;
      if State.Refs = 0 then
         case State.Start_State is
            when Ready =>
               Close_Ch := State.Channel;
               State.Channel := System.Null_Address;
               Do_Free := True;
            when Idle =>
               Ticket_Copy := State.Ticket;
               Do_Abandon := True;
               Do_Free := True;
            when Starting =>
               --  Ensure_Channel_Started frees State and closes End_Ptr once it finishes.
               null;
         end case;
      end if;
      Unlock (State.Lock'Access);

      if Close_Ch /= System.Null_Address then
         Channel_Close (Close_Ch);
      end if;
      if Do_Abandon then
         Spawn_Abandon (Ticket_Copy);
      end if;
      if Do_Free then
         Free (To_Address (State_Addr));
      end if;
   end Release_Channel_State;

   function Channel_Read_Op (E : Descriptor_Entry; Buffer : System.Address; Count : size_t)
     return long;
   function Channel_Read_Op (E : Descriptor_Entry; Buffer : System.Address; Count : size_t)
     return long
   is
      State : Channel_Pipe_State with Import, Address => To_Address (E.Ring);
      Ch : System.Address;
      Got : long;
      Avail : long;
      Sequence : int;
   begin
      if Count = 0 then
         return 0;
      end if;
      Ensure_Channel_Started (E.Ring);
      Ch := State.Channel;
      if Ch = System.Null_Address then
         return 0;
      end if;
      loop
         Sequence := Events;
         Got := Channel_Receive (Ch, Buffer, Count);
         if Got > 0 then
            return Got;
         elsif Got < 0 then
            return 0;
         elsif Has (E.Flags, O_NONBLOCK) then
            return Error (EAGAIN);
         end if;
         Channel_Arm_Wait (Ch, Channel_Readable_Event);
         Avail := Channel_Readable (Ch);
         if Avail /= 0 then
            Channel_Arm_Wait (Ch, 0);
         else
            Net_Wait (Sequence,
                      unsigned_long (CuBit.Published_Clock.Milliseconds) + Channel_Slice_Ms,
                      0);
         end if;
      end loop;
   end Channel_Read_Op;

   function Channel_Fd_Import (Ticket : System.Address; Flags : int) return int is
      State_Mem : constant System.Address := Calloc (1, Channel_Pipe_Bytes);
      Fd : long;
   begin
      if Ticket = System.Null_Address then
         if State_Mem /= System.Null_Address then
            Free (State_Mem);
         end if;
         return int (Error (EINVAL));
      elsif State_Mem = System.Null_Address then
         return int (Error (ENOMEM));
      end if;
      Fd := Allocate (Channel_Read);
      if Fd < 0 then
         Free (State_Mem);
         return int (Fd);
      end if;
      declare
         Src : Ticket_Words with Import, Address => Ticket;
         State : Channel_Pipe_State with Import, Address => State_Mem;
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         State := (Lock => 0, Channel => System.Null_Address, Ticket => Src,
                   Start_State => Idle, Refs => 1);
         E.Ring := Value_Of (State_Mem);
         E.Flags := To_Long ((Bits (long (Flags)) and Bits (O_NONBLOCK)) or Bits (O_RDONLY));
         E.Close_On_Exec := Has (long (Flags), O_CLOEXEC);
      end;
      return int (Fd);
   end Channel_Fd_Import;

   procedure Channel_Fd_Ensure_Started (Fd : int) is
      Addr : Unsigned_64 := 0;
   begin
      if not Valid_Descriptor (Fd) then
         return;
      end if;
      Lock (Table_Lock'Access);
      if Table (Integer (Fd)).Kind = Channel_Read then
         Addr := Table (Integer (Fd)).Ring;
      end if;
      Unlock (Table_Lock'Access);
      if Addr /= 0 then
         Ensure_Channel_Started (Addr);
      end if;
   end Channel_Fd_Ensure_Started;

   function Bind_Pipe_Channel (Fd : int; Channel : System.Address) return int is
      Ring_Addr : Unsigned_64 := 0;
      Peer_Addr : Unsigned_64 := 0;
      Kind : Kinds := None;
      Close_Ch : System.Address := System.Null_Address;
      Hold_Reverse : Boolean := False;
   begin
      if not Valid_Descriptor (Fd) or else Channel = System.Null_Address then
         return -2;
      end if;
      Lock (Table_Lock'Access);
      Kind := Table (Integer (Fd)).Kind;
      if Kind in Pipe_Read | Socket_Pair then
         Ring_Addr := Table (Integer (Fd)).Ring;
         if Kind = Socket_Pair then
            Peer_Addr := Table (Integer (Fd)).Peer;
         end if;
      end if;
      Unlock (Table_Lock'Access);
      if Ring_Addr = 0 then
         return -2;
      end if;

      if Peer_Addr /= 0 then
         declare
            Rev : Ring_Object with Import, Address => To_Address (Peer_Addr);
         begin
            Lock (Rev.Lock'Access);
            Rev.R.Writers := Natural'Min (Rev.R.Writers + 1, Maximum_Ends);
            Unlock (Rev.Lock'Access);
            Hold_Reverse := True;
         end;
      end if;

      declare
         Object : Ring_Object with Import, Address => To_Address (Ring_Addr);
         Chunk : aliased Bytes (1 .. 4_096);
         Got : Ring_Count;
         Off : Natural;
         Sent : long;
         Already_Bound : Boolean := False;
      begin
         Lock (Object.Lock'Access);
         if Object.Direct_Channel /= System.Null_Address then
            Already_Bound := True;
         else
            --  Drain any bytes buffered in the 64 KiB local ring into the fresh
            --  256 KiB channel ring (guaranteed to fit without blocking).
            while Object.R.Length > 0 loop
               Take (Object.R, Chunk, Got);
               Off := 0;
               while Off < Got loop
                  Sent := Channel_Send (Channel, Chunk (Off + 1)'Address, size_t (Got - Off));
                  exit when Sent <= 0;
                  Off := Off + Natural (Sent);
               end loop;
               exit when Off < Got;
            end loop;
            if Object.R.Writers = 0 then
               Close_Ch := Channel;
            else
               Object.Direct_Channel := Channel;
               if Hold_Reverse then
                  Object.Reverse_Ring := Peer_Addr;
                  Hold_Reverse := False;
               end if;
            end if;
         end if;
         Unlock (Object.Lock'Access);

         if Hold_Reverse then
            Release_Ring (Peer_Addr, Reader => False);
         end if;
         if Already_Bound then
            return -1;
         end if;
      end;

      if Close_Ch /= System.Null_Address then
         Channel_Close (Close_Ch);
      end if;
      Readiness_Changed;
      return 0;
   end Bind_Pipe_Channel;

   ---------------------------------------------------------------------------
   --  Sockets.
   ---------------------------------------------------------------------------
   function Socket_Open (Kind, Family, Flags : int) return long is
      Socket : constant System.Address := Socket_New (Kind, Family);
      Fd : long;
   begin
      if Socket = System.Null_Address then
         return Error (ENOMEM);
      end if;
      Fd := Allocate (Net_Socket);
      if Fd < 0 then
         Socket_Close (Socket);
         return Fd;
      end if;
      Table (Integer (Fd)).Socket := Value_Of (Socket);
      Table (Integer (Fd)).Flags :=
        To_Long ((Bits (long (Flags)) and Bits (O_NONBLOCK)) or Bits (O_RDWR));
      Table (Integer (Fd)).Close_On_Exec := Has (long (Flags), O_CLOEXEC);
      return Fd;
   end Socket_Open;

   function Accept_Connection (Fd : int; Address, Length : System.Address; Flags : int)
     return long
   is
      Blocking : aliased int := 0;
      Listener : constant System.Address := Net_Socket_Of (Fd, Blocking'Address);
      Accepted : aliased System.Address := System.Null_Address;
      R : long;
      New_Fd : long;
   begin
      if Listener = System.Null_Address then
         return (if Is_Socket (Fd) /= 0 then Error (EOPNOTSUPP) else Error (ENOTSOCK));
      end if;
      R := Socket_Accept (Listener, Accepted'Address, Address, Length, Blocking);
      if R /= 0 then
         return R;
      end if;
      New_Fd := Allocate (Net_Socket);
      if New_Fd < 0 then
         Socket_Close (Accepted);
         return New_Fd;
      end if;
      Table (Integer (New_Fd)).Socket := Value_Of (Accepted);
      Table (Integer (New_Fd)).Flags :=
        To_Long ((Bits (long (Flags)) and Bits (O_NONBLOCK)) or Bits (O_RDWR));
      Table (Integer (New_Fd)).Close_On_Exec := Has (long (Flags), O_CLOEXEC);
      return New_Fd;
   end Accept_Connection;

   function Net_Socket_Of (Fd : int; Nonblocking : System.Address) return System.Address is
   begin
      if not Valid_Descriptor (Fd) or else Table (Integer (Fd)).Kind /= Net_Socket then
         return System.Null_Address;
      end if;
      if Nonblocking /= System.Null_Address then
         declare
            Result : int with Import, Address => Nonblocking;
         begin
            Result := CuBit.Libc_Descriptors.Nonblocking (Table (Integer (Fd)));
         end;
      end if;
      return To_Address (Table (Integer (Fd)).Socket);
   end Net_Socket_Of;

   function Is_Socket (Fd : int) return int is
     (if Valid_Descriptor (Fd) and then Table (Integer (Fd)).Kind in Net_Socket | Socket_Pair
      then 1 else 0);

   ---------------------------------------------------------------------------
   --  Files and directories.
   ---------------------------------------------------------------------------
   function Open (Path : System.Address; Flags : int) return long is
      Options : Unsigned_64;
      Valid : Boolean;
      Directory_Wanted : Boolean := Has (long (Flags), O_DIRECTORY);
      Handle, Size : aliased Unsigned_64 := 0;
      R : long;
      Fd : long;
      List, Name : Unsigned_64 := 0;
   begin
      Open_Options (long (Flags), Options, Valid);
      if not Valid then
         return Error (EINVAL);
      elsif Directory_Wanted and then Options /= OPEN_READ_ONLY then
         return Error (EISDIR);                 --  directories are read-only
      end if;
      R := File_Open (Path, (if Directory_Wanted then 1 else 0), Options,
                      Handle'Address, Size'Address);
      if R = Error (ENOTDIR) and then not Directory_Wanted
        and then not Has (long (Flags), O_NOFOLLOW) and then Options = OPEN_READ_ONLY
      then
         --  open(2) of a directory without O_DIRECTORY also succeeds.
         Directory_Wanted := True;
         R := File_Open (Path, 1, Options, Handle'Address, Size'Address);
      end if;
      if R /= 0 then
         return R;
      end if;
      if Directory_Wanted then
         declare
            Resolved : String (1 .. PATH_MAX);
            Length : constant long := Resolve (Path, Resolved'Address);
         begin
            List := Value_Of (Calloc (1, Listing_Bytes));
            if Length > 0 and then Length < PATH_MAX then
               Name := Value_Of (Calloc (1, size_t (Length) + 1));
               if Name /= 0 then
                  declare
                     Copy : String (1 .. Natural (Length))
                     with Import, Address => To_Address (Name);
                  begin
                     Copy := Resolved (1 .. Natural (Length));
                  end;
               end if;
            end if;
            if List = 0 or else Name = 0 then
               File_Close (Handle, 1);
               Free (To_Address (List));
               Free (To_Address (Name));
               return Error (ENOMEM);
            end if;
         end;
      end if;
      Fd := Allocate (if Directory_Wanted then Directory else File);
      if Fd < 0 then
         File_Close (Handle, (if Directory_Wanted then 1 else 0));
         Free (To_Address (List));
         Free (To_Address (Name));
         return Fd;
      end if;
      if Directory_Wanted then
         Table (Integer (Fd)).Name := Name;
         Table (Integer (Fd)).Handle := Handle;
         Table (Integer (Fd)).Size := Size;
         Table (Integer (Fd)).Flags := long (Flags);
         Table (Integer (Fd)).Close_On_Exec := Has (long (Flags), O_CLOEXEC);
         Table (Integer (Fd)).Listing := List;
      else
         declare
            Slot : Open_File_Slot := 0;
         begin
            Lock (Table_Lock'Access);
            for S in Active_File_Slot loop
               if File_Descs (S).Refs = 0 then
                  Slot := S;
                  File_Descs (S) :=
                    (Refs   => 1,
                     Handle => Handle,
                     Offset => 0,
                     Size   => Size,
                     Flags  => long (Flags));
                  exit;
               end if;
            end loop;
            if Slot = 0 then
               Table (Integer (Fd)) := (others => <>);
            else
               Table (Integer (Fd)).File_Slot := Slot;
               Table (Integer (Fd)).Handle := Handle;
               Table (Integer (Fd)).Close_On_Exec := Has (long (Flags), O_CLOEXEC);
            end if;
            Unlock (Table_Lock'Access);
            if Slot = 0 then
               File_Close (Handle, 0);
               return Error (EMFILE);
            end if;
         end;
      end if;
      return Fd;
   end Open;

   --  The path a directory-relative call means: Path itself when it is
   --  absolute or Directory is AT_FDCWD (relative names then start from
   --  the working directory), else Path under the directory, resolved
   --  into Buffer (CuBit.Path_Names, the directory's name as the base).
   function At_Path (Directory : int; Path, Buffer : System.Address; Size : size_t;
                     Result : System.Address) return long
   is
      Out_Path : System.Address with Import, Address => Result;
      First : constant Character with Import, Address => Path;
   begin
      if Path = System.Null_Address then
         return Error (EFAULT);
      elsif long (Directory) = AT_FDCWD or else First = '/' or else First = '@' then
         Out_Path := Path;
         return 0;
      elsif First = Character'Val (0) then
         return Error (ENOENT);
      elsif not Valid_Descriptor (Directory) then
         return Error (EBADF);
      elsif Table (Integer (Directory)).Kind /= CuBit.Libc_Descriptors.Directory
        or else Table (Integer (Directory)).Name = 0
      then
         return Error (ENOTDIR);
      elsif Size < 2 then
         return Error (ENAMETOOLONG);
      end if;
      declare
         Base_Address : constant System.Address := To_Address (Table (Integer (Directory)).Name);
         Base : constant String (1 .. PATH_MAX) with Import, Address => Base_Address;
         Base_Length : Natural := 0;
         Length : long;
      begin
         while Base_Length < PATH_MAX and then Base (Base_Length + 1) /= Character'Val (0) loop
            Base_Length := Base_Length + 1;
         end loop;
         Length := CuBit.Path_Names_C.Resolve
           (Base_Address, size_t (Base_Length), Path, Buffer, Size - 1);
         if Length < 0 then
            return Length;
         end if;
         declare
            Text : String (1 .. Natural (Length) + 1) with Import, Address => Buffer;
         begin
            Text (Text'Last) := Character'Val (0);
         end;
         Out_Path := Buffer;
         return 0;
      end;
   end At_Path;

   function Fchdir (Fd : int) return long is
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      elsif Table (Integer (Fd)).Kind /= Directory or else Table (Integer (Fd)).Name = 0 then
         return Error (ENOTDIR);
      end if;
      return Change_Directory (To_Address (Table (Integer (Fd)).Name));
   end Fchdir;

   procedure Fill_From (S : in out Stat_Record; I : Inspection);
   procedure Fill_From (S : in out Stat_Record; I : Inspection) is
   begin
      if (I.Valid and INSPECTED_SIZE) /= 0 then
         S.Size := Integer_64 (Unsigned_64'Min (I.Size, Unsigned_64 (Integer_64'Last)));
         S.Blocks := Integer_64 (Blocks (I.Size));
      end if;
      if (I.Valid and INSPECTED_TIMES) /= 0 then
         S.Modified := CuBit.Libc_Time.From_Milliseconds (I.Modified_Ms);
         S.Changed := CuBit.Libc_Time.From_Milliseconds (I.Changed_Ms);
         S.Accessed := CuBit.Libc_Time.From_Milliseconds (I.Accessed_Ms);
      end if;
      --  The stored type and permission bits (S_IFMT and 07777, as ext2's).
      if (I.Valid and INSPECTED_MODE) /= 0 then
         S.Mode := I.Mode;
      end if;
      if (I.Valid and INSPECTED_LINKS) /= 0 then
         S.Links := CuBit.Libc_Arch.Link_Count (I.Links);
      end if;
      if (I.Valid and INSPECTED_OWNER) /= 0 then
         S.Owner := I.Owner;
         S.Group := I.Group;
      end if;
      if (I.Valid and INSPECTED_OBJECT) /= 0 then
         S.Device := Shift_Right (I.Object, Volume_Shift);
         S.Inode := I.Object and 16#FFFF_FFFF#;
      end if;
   end Fill_From;

   function Path_Stat (Path, Status : System.Address) return long is
      Handle, Size : aliased Unsigned_64 := 0;
      Directory_Found : Boolean := False;
      R : long := File_Open (Path, 0, OPEN_READ_ONLY, Handle'Address, Size'Address);
      Found : aliased Inspection;
      Described : Boolean;
      S : Stat_Record with Import, Address => Status;
   begin
      if R = Error (ENOTDIR) then
         Directory_Found := True;
         R := File_Open (Path, 1, OPEN_READ_ONLY, Handle'Address, Size'Address);
      end if;
      if R /= 0 then
         return R;
      end if;
      Described := File_Describe (Handle, Found'Address) = 0;
      File_Close (Handle, (if Directory_Found then 1 else 0));
      S := Empty_Stat;
      S.Mode := (if Directory_Found then S_IFDIR + 8#555# else S_IFREG + 8#444#);
      S.Size := Integer_64 (Unsigned_64'Min (Size, Unsigned_64 (Integer_64'Last)));
      S.Blocks := Integer_64 (Blocks (Size));
      if Described then
         Fill_From (S, Found);
      end if;
      return 0;
   end Path_Stat;

   function Ftruncate (Fd : int; Length : long) return long is
      R : long;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      elsif Length < 0 then
         return Error (EINVAL);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         if E.Kind /= File or else E.File_Slot = 0 then
            return Error (EINVAL);
         end if;
         declare
            D : Open_File_Description renames File_Descs (E.File_Slot);
         begin
            if not Writable (D.Flags) then
               return Error (EINVAL);
            end if;
            R := File_Resize (D.Handle, Unsigned_64 (Length));
            if R = 0 then
               Lock (Table_Lock'Access);
               D.Size := Unsigned_64 (Length);
               Unlock (Table_Lock'Access);
            end if;
            return R;
         end;
      end;
   end Ftruncate;

   function Path_Truncate (Path : System.Address; Length : long) return long is
      Handle, Size : aliased Unsigned_64 := 0;
      R : long;
   begin
      if Length < 0 then
         return Error (EINVAL);
      end if;
      R := File_Open (Path, 0, OPEN_WRITE_ONLY, Handle'Address, Size'Address);
      if R /= 0 then
         return R;
      end if;
      R := File_Resize (Handle, Unsigned_64 (Length));
      File_Close (Handle, 0);
      return R;
   end Path_Truncate;

   --  A positioned write; the file's size follows it.
   function File_Write (D : in out Open_File_Description; Buffer : System.Address;
                        Count : size_t; At_Offset : Unsigned_64) return long;
   function File_Write (D : in out Open_File_Description; Buffer : System.Address;
                        Count : size_t; At_Offset : Unsigned_64) return long
   is
      Put : constant long := File_Write_At (D.Handle, Buffer, Count, At_Offset);
   begin
      if Put > 0 then
         Lock (Table_Lock'Access);
         if At_Offset + Unsigned_64 (Put) > D.Size then
            D.Size := At_Offset + Unsigned_64 (Put);
         end if;
         Unlock (Table_Lock'Access);
      end if;
      return Put;
   end File_Write;

   function Pwrite (Fd : int; Buffer : System.Address; Count : size_t; Offset : long)
     return long is
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         if E.Kind = Directory then
            return Error (EISDIR);
         elsif E.Kind /= File or else E.File_Slot = 0 then
            return Error (ESPIPE);
         end if;
         declare
            D : Open_File_Description renames File_Descs (E.File_Slot);
         begin
            if not Writable (D.Flags) then
               return Error (EBADF);
            elsif Offset < 0 then
               return Error (EINVAL);
            elsif Count = 0 then
               return 0;
            end if;
            return File_Write (D, Buffer, Count, Unsigned_64 (Offset));
         end;
      end;
   end Pwrite;

   --  write(2) on a file: at the descriptor's offset (the end with O_APPEND).
   function File_Writev (E : in out Descriptor_Entry; Vectors : System.Address;
                         Count : int) return long;
   function File_Writev (E : in out Descriptor_Entry; Vectors : System.Address;
                         Count : int) return long
   is
      type Vector_Array is array (1 .. IOV_MAX) of Io_Vector;
      V : constant Vector_Array with Import, Address => Vectors;
      Total : long := 0;
      At_Offset : Unsigned_64;
      Put : long;
   begin
      if E.File_Slot = 0 then
         return Error (EBADF);
      end if;
      declare
         D : Open_File_Description renames File_Descs (E.File_Slot);
      begin
         if not Writable (D.Flags) then
            return Error (EBADF);
         elsif Count not in 0 .. IOV_MAX then
            return Error (EINVAL);
         end if;
         for I in 1 .. Integer (Count) loop
            if V (I).Length > 0 then
               Lock (Table_Lock'Access);
               At_Offset := (if Has (D.Flags, O_APPEND) then D.Size else D.Offset);
               Unlock (Table_Lock'Access);
               Put := File_Write (D, To_Address (V (I).Base), size_t (V (I).Length), At_Offset);
               if Put < 0 then
                  return (if Total > 0 then Total else Put);
               end if;
               Lock (Table_Lock'Access);
               D.Offset := At_Offset + Unsigned_64 (Put);
               Unlock (Table_Lock'Access);
               Total := Total + Put;
               exit when Unsigned_64 (Put) < V (I).Length;
            end if;
         end loop;
         return Total;
      end;
   end File_Writev;

   function Fsync (Fd : int) return long is
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         if E.Kind = File and then E.File_Slot /= 0 then
            return File_Flush (File_Descs (E.File_Slot).Handle);
         elsif E.Kind = Directory then
            return File_Flush (E.Handle);
         else
            return Error (EINVAL);
         end if;
      end;
   end Fsync;

   function Lock_Until (Fd : int; Operation : int; Deadline : unsigned_long) return long;
   function Lock_Until (Fd : int; Operation : int; Deadline : unsigned_long) return long is
      function Bits (Value : int) return Unsigned_32 is (Unsigned_32'Mod (Value));
      Requested : constant Unsigned_32 := Bits (Operation);
      Mode : constant Unsigned_32 := Requested and not Bits (LOCK_NB);
      Options : Unsigned_32;
      Handle : Unsigned_64;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      elsif Table (Integer (Fd)).Kind /= File or else Table (Integer (Fd)).File_Slot = 0 then
         return Error (EINVAL);                --  files only (no directory locks yet)
      elsif (Requested and not (Bits (LOCK_SH) or Bits (LOCK_EX) or Bits (LOCK_NB)
                                or Bits (LOCK_UN))) /= 0
      then
         return Error (EINVAL);
      end if;
      Handle := File_Descs (Table (Integer (Fd)).File_Slot).Handle;
      if Mode = Bits (LOCK_UN) then
         return File_Unlock (Handle);
      elsif Mode /= Bits (LOCK_SH) and then Mode /= Bits (LOCK_EX) then
         return Error (EINVAL);
      end if;
      Options := (if Mode = Bits (LOCK_SH) then FQ.Lock_Shared else FQ.Lock_Exclusive)
        + (if (Requested and Bits (LOCK_NB)) = 0 then FQ.Lock_Wait else 0);
      return File_Lock (Handle, Options, Unsigned_64 (Deadline));
   end Lock_Until;

   function Flock (Fd : int; Operation : int) return long is
     (Lock_Until (Fd, Operation, unsigned_long (K.Forever)));

   function Lock_Timeout (Fd : int; Operation : int; Timeout_Ms : long) return long is
      --  The clock publication's milliseconds, on GET_TIME's epoch and never
      --  behind it (GET_TIME is sampled at timer ticks): plus the
      --  millisecond under way, the service, comparing GET_TIME, never ends
      --  the wait before Timeout_Ms have passed.
      Now : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds + 1;
   begin
      if Timeout_Ms < 0 then
         return Lock_Until (Fd, Operation, unsigned_long (K.Forever));
      end if;
      return Lock_Until
        (Fd, Operation,
         unsigned_long (if Unsigned_64 (Timeout_Ms) >= K.Forever - Now then K.Forever - 1
                        else Now + Unsigned_64 (Timeout_Ms)));
   end Lock_Timeout;

   function Stream_Writev (E : in out Descriptor_Entry; Vectors : System.Address;
                           Count : int) return long;
   function Stream_Writev (E : in out Descriptor_Entry; Vectors : System.Address;
                           Count : int) return long
   is
      type Vector_Array is array (1 .. IOV_MAX) of Io_Vector;
      V : constant Vector_Array with Import, Address => Vectors;
      Total : long := 0;
      First_Write : Boolean;
      Ignore : Unsigned_32;
   begin
      if Count not in 0 .. IOV_MAX then
         return Error (EINVAL);
      end if;
      if Logged_Stream (E.Stream) then
         for I in 1 .. Integer (Count) loop
            CuBit.Libc_Log.Write_Stderr (To_Address (V (I).Base), size_t (V (I).Length));
            Total := Total + To_Long (V (I).Length);
         end loop;
         return Total;
      end if;
      Lock (Stream_Lock'Access);
      First_Write := not E.Created;
      if not E.Created then
         Stream_Poll_On_Write := 0;
         Stream_Create (E.Stream, Pages_Of (E.Stream), Type_Of (E.Stream));
         E.Created := True;
      end if;
      for I in 1 .. Integer (Count) loop
         declare
            Left : Unsigned_64 := V (I).Length;
            Position : Unsigned_64 := V (I).Base;
            Chunk : Unsigned_64;
         begin
            while Left > 0 loop
               Chunk := Unsigned_64'Min (Left, Maximum_Record);
               Ignore := Stream_Write (E.Stream, To_Address (Position),
                                       Unsigned_32 (Chunk), Type_Of (E.Stream));
               Position := Position + Chunk;
               Left := Left - Chunk;
            end loop;
         end;
         Total := Total + To_Long (V (I).Length);
      end loop;
      Unlock (Stream_Lock'Access);
      if First_Write then
         Start_Dispatcher;
      end if;
      return Total;
   end Stream_Writev;

   function Writev (Fd : int; Vectors : System.Address; Count : int) return long is
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         case E.Kind is
            when File =>
               return File_Writev (E, Vectors, Count);
            when Pipe_Write | Socket_Pair =>
               return Ring_Write (E, Vectors, Count);
            when Net_Socket =>
               return Socket_Write (To_Address (E.Socket), Vectors, Count, Nonblocking (E));
            when Stream_Out =>
               return Stream_Writev (E, Vectors, Count);
            when Directory =>
               return Error (EISDIR);
            when Unset | None | Pipe_Read | Stream_In | Channel_Read =>
               return Error (EBADF);
         end case;
      end;
   end Writev;

   function Pread (Fd : int; Buffer : System.Address; Count : size_t; Offset : long)
     return long is
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         if E.Kind = Directory then
            return Error (EISDIR);
         elsif E.Kind /= File or else E.File_Slot = 0 then
            return Error (EINVAL);                  --  output streams
         elsif Offset < 0 then
            return Error (EINVAL);
         end if;
         declare
            D : Open_File_Description renames File_Descs (E.File_Slot);
            Cur_Size : Unsigned_64;
         begin
            Lock (Table_Lock'Access);
            Cur_Size := D.Size;
            Unlock (Table_Lock'Access);
            if Count = 0 or else Unsigned_64 (Offset) >= Cur_Size then
               return 0;
            end if;
            return File_Read_At (D.Handle, Buffer, Count, Unsigned_64 (Offset));
         end;
      end;
   end Pread;

   --  An inlet's descriptor (Stream_In): the bytes of the record being read,
   --  then the next record from the lent ring; 0 at the end of the stream
   --  (the launcher finished, or lent no ring). Blocking unless O_NONBLOCK:
   --  the producer is another process and posts no wakeup, so the wait is
   --  a millisecond's sleep between looks.
   function Inlet_Read (E : Descriptor_Entry; Buffer : System.Address; Count : size_t) return long;
   function Inlet_Read (E : Descriptor_Entry; Buffer : System.Address; Count : size_t) return long is
      Slot : constant Natural := Natural (Unsigned_64'Min (E.Handle, Maximum_Inlets));
      Got : Natural;
      Given : Natural;
      Ignore : Unsigned_64;
      Never : aliased Unsigned_32 := 0;
   begin
      if Slot = 0 then
         return Error (EBADF);
      elsif Count = 0 then
         return 0;
      end if;
      declare
         I : Inlet_State renames Inlets (Slot);
      begin
         loop
            Lock (I.Lock'Access);
            if I.First <= I.Last then
               Given := Natural (size_t'Min (Count, size_t (I.Last - I.First + 1)));
               declare
                  Target : Inlet_Bytes with Import, Address => Buffer;
               begin
                  Target (1 .. Given) := Pending (Slot) (I.First .. I.First + Given - 1);
               end;
               I.First := I.First + Given;
               Unlock (I.Lock'Access);
               return long (Given);
            elsif I.Base = 0 then
               Unlock (I.Lock'Access);
               return 0;
            end if;
            Got := CuBit.Inlet_Rings.Take (I.Base, I.Pages, Pending (Slot)'Address, Pending (Slot)'Length);
            if Got > 0 then
               I.First := 1;
               I.Last := Got;
               Unlock (I.Lock'Access);
            else
               Unlock (I.Lock'Access);
               if CuBit.Inlet_Rings.Finished (I.Base) then
                  return 0;
               elsif Nonblocking (E) /= 0 then
                  return Error (EAGAIN);
               end if;
               --  Sleep: a futex wait on a word nobody wakes, until the next
               --  millisecond.
               Ignore := CuBit.Kernel_Calls.Call
                 (K.Wait_One, Notification_ABI.Private_Word, Value_Of (Never'Address), 0,
                  (CuBit.Published_Clock.Milliseconds + 1) * 1_000);
            end if;
         end loop;
      end;
   end Inlet_Read;

   function Read (Fd : int; Buffer : System.Address; Count : size_t) return long is
      At_Offset : Unsigned_64;
      Got : long;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         case E.Kind is
            when Stream_In =>
               return Inlet_Read (E, Buffer, Count);
            when Pipe_Read | Socket_Pair =>
               return Ring_Read (E, Buffer, Count);
            when Channel_Read =>
               return Channel_Read_Op (E, Buffer, Count);
            when Net_Socket =>
               return Socket_Read (To_Address (E.Socket), Buffer, Count, Nonblocking (E));
            when File =>
               if E.File_Slot = 0 then
                  return Error (EBADF);
               end if;
               Lock (Table_Lock'Access);
               At_Offset := File_Descs (E.File_Slot).Offset;
               Unlock (Table_Lock'Access);
               if At_Offset > Unsigned_64 (long'Last) then
                  return 0;
               end if;
               Got := Pread (Fd, Buffer, Count, long (At_Offset));
               if Got > 0 then
                  Lock (Table_Lock'Access);
                  File_Descs (E.File_Slot).Offset := At_Offset + Unsigned_64 (Got);
                  Unlock (Table_Lock'Access);
               end if;
               return Got;
            when others =>
               return Pread (Fd, Buffer, Count, 0);
         end case;
      end;
   end Read;

   function Lseek (Fd : int; Offset : long; Whence : int) return long is
      Result : Unsigned_64;
      Valid : Boolean;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         if E.Kind = Directory then
            if Offset /= 0 or else Whence /= SEEK_SET then
               return Error (EINVAL);
            end if;
            return Error (ENOSYS);              --  rewinddir: reopen instead
         elsif E.Kind /= File or else E.File_Slot = 0 then
            return Error (ESPIPE);              --  streams, pipes, sockets
         end if;
         declare
            D : Open_File_Description renames File_Descs (E.File_Slot);
         begin
            Lock (Table_Lock'Access);
            Seek (Whence, Integer_64 (Offset), D.Offset, D.Size, Result, Valid);
            if Valid then
               D.Offset := Result;
            end if;
            Unlock (Table_Lock'Access);
            return (if Valid then long (Result) else Error (EINVAL));
         end;
      end;
   end Lseek;

   function Close (Fd : int) return long is
      Saved         : Descriptor_Entry;
      Close_Handle  : Unsigned_64 := 0;
      Do_File_Close : Boolean := False;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      Lock (Table_Lock'Access);
      if Is_Free (Integer (Fd)) then
         Unlock (Table_Lock'Access);
         return Error (EBADF);
      end if;
      Saved := Table (Integer (Fd));
      Table (Integer (Fd)) := (others => <>);
      if Saved.Kind = File and then Saved.File_Slot /= 0 then
         declare
            D : Open_File_Description renames File_Descs (Saved.File_Slot);
         begin
            if D.Refs > 1 then
               D.Refs := D.Refs - 1;
            else
               Close_Handle := D.Handle;
               Do_File_Close := True;
               D := (others => <>);
            end if;
         end;
      end if;
      Unlock (Table_Lock'Access);

      case Saved.Kind is
         when File =>
            if Do_File_Close then
               File_Close (Close_Handle, 0);
            end if;
         when Directory =>
            File_Close (Saved.Handle, 1);
         when Pipe_Read | Pipe_Write =>
            Release_Ring (Saved.Ring, Reader => Saved.Kind = Pipe_Read);
            Readiness_Changed;
         when Channel_Read =>
            Release_Channel_State (Saved.Ring);
            Readiness_Changed;
         when Net_Socket =>
            Socket_Close (To_Address (Saved.Socket));
         when Socket_Pair =>
            Release_Ring (Saved.Ring, Reader => True);
            Release_Ring (Saved.Peer, Reader => False);
            Readiness_Changed;
         when Unset | None | Stream_Out | Stream_In =>
            null;
      end case;
      Free (To_Address (Saved.Listing));
      Free (To_Address (Saved.Name));
      return 0;
   end Close;

   function Fstat (Fd : int; Status : System.Address) return long is
      S : Stat_Record with Import, Address => Status;
      Found : aliased Inspection;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         S := Empty_Stat;
         case E.Kind is
            when File =>
               if E.File_Slot = 0 then
                  return Error (EBADF);
               end if;
               declare
                  D : Open_File_Description renames File_Descs (E.File_Slot);
               begin
                  S.Mode := S_IFREG + (if Writable (D.Flags) then 8#644# else 8#444#);
                  S.Size := Integer_64 (Unsigned_64'Min (D.Size, Unsigned_64 (Integer_64'Last)));
                  S.Blocks := Integer_64 (Blocks (D.Size));
                  S.Inode := D.Handle;
                  if File_Describe (D.Handle, Found'Address) = 0 then
                     Fill_From (S, Found);
                  end if;
               end;
            when Directory =>
               S.Mode := S_IFDIR + 8#555#;
               S.Inode := E.Handle;
               if File_Describe (E.Handle, Found'Address) = 0 then
                  Fill_From (S, Found);
               end if;
            when Pipe_Read | Pipe_Write | Channel_Read =>
               S.Mode := S_IFIFO + 8#600#;
            when Socket_Pair | Net_Socket =>
               S.Mode := S_IFSOCK + 8#600#;
            when Stream_Out | Stream_In | Unset | None =>
               S.Mode := S_IFIFO + 8#200#;      --  a write-only stream
         end case;
      end;
      return 0;
   end Fstat;

   function Fstatfs (Fd : int; Buffer : System.Address) return long is
      type Statfs_Words is array (1 .. 15) of Unsigned_64;
   begin
      if Buffer = System.Null_Address then
         return Error (EFAULT);
      elsif not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         case E.Kind is
            when File =>
               if E.File_Slot = 0 then
                  return Error (EBADF);
               end if;
               return Handle_Statfs (File_Descs (E.File_Slot).Handle, Buffer);
            when Directory =>
               return Handle_Statfs (E.Handle, Buffer);
            when others =>
               declare
                  Out_Buf : Statfs_Words with Import, Address => Buffer;
               begin
                  Out_Buf := [others => 0];
                  Out_Buf (1) := (if E.Kind in Net_Socket | Socket_Pair
                                  then 16#534F_434B# else 16#5049_5045#);
                  Out_Buf (2) := 4_096;  --  f_bsize
                  Out_Buf (9) := 255;    --  f_namelen
                  Out_Buf (10) := 4_096; --  f_frsize
               end;
               return 0;
         end case;
      end;
   end Fstatfs;

   --  dup: a second descriptor for the same object, at the lowest free
   --  number at or above Minimum (exactly Target when it is not negative).
   --  Streams, regular files, pipes, socket pairs, and network sockets share
   --  their underlying object/open-file description; directories cannot be
   --  duplicated yet.
   function Dup (Fd, Minimum, Target, Close_On_Exec : int) return long is
      To : Integer;
      Rings : array (1 .. 2) of Unsigned_64 := [0, 0];
      Socket_Addr : Unsigned_64 := 0;
      Kind : Kinds;
      Ignore : long;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      Kind := Table (Integer (Fd)).Kind;
      if Kind = Directory then
         return Error (EOPNOTSUPP);
      elsif Target >= Maximum_Descriptors or else Minimum >= Maximum_Descriptors then
         return Error (EINVAL);
      elsif Target >= 0 and then Target = Fd then
         return long (Fd);
      end if;
      if Target >= 0 and then not Is_Free (Integer (Target)) then
         Ignore := Close (Target);
      end if;
      Lock (Table_Lock'Access);
      if Is_Free (Integer (Fd)) or else Table (Integer (Fd)).Kind /= Kind then
         Unlock (Table_Lock'Access);
         return Error (EBADF);
      end if;
      if Target >= 0 then
         To := Integer (Target);
      else
         To := Integer (int'Max (Minimum, 0));
         while To < Maximum_Descriptors and then not Is_Free (To) loop
            To := To + 1;
         end loop;
      end if;
      if To >= Maximum_Descriptors or else not Is_Free (To) then
         Unlock (Table_Lock'Access);
         return Error (EMFILE);
      end if;
      Table (To) := Table (Integer (Fd));
      Table (To).Close_On_Exec := Close_On_Exec /= 0;
      if Kind = File and then Table (To).File_Slot /= 0 then
         File_Descs (Table (To).File_Slot).Refs := File_Descs (Table (To).File_Slot).Refs + 1;
      end if;
      Rings := [Table (Integer (Fd)).Ring, (if Kind = Socket_Pair then Table (Integer (Fd)).Peer else 0)];
      Socket_Addr := (if Kind = Net_Socket then Table (Integer (Fd)).Socket else 0);
      if Socket_Addr /= 0 then
         Socket_Retain (To_Address (Socket_Addr));
      end if;
      Unlock (Table_Lock'Access);
      if Kind = Channel_Read then
         if Rings (1) /= 0 then
            declare
               State : Channel_Pipe_State with Import, Address => To_Address (Rings (1));
            begin
               Lock (State.Lock'Access);
               State.Refs := State.Refs + 1;
               Unlock (State.Lock'Access);
            end;
         end if;
      else
         for I in Rings'Range loop
            if Rings (I) /= 0 then
               declare
                  Object : Ring_Object with Import, Address => To_Address (Rings (I));
               begin
                  Lock (Object.Lock'Access);
                  if Kind = Pipe_Read or else (Kind = Socket_Pair and then I = 1) then
                     Object.R.Readers := Natural'Min (Object.R.Readers + 1, Maximum_Ends);
                  else
                     Object.R.Writers := Natural'Min (Object.R.Writers + 1, Maximum_Ends);
                  end if;
                  Unlock (Object.Lock'Access);
               end;
            end if;
         end loop;
      end if;
      return long (To);
   end Dup;

   procedure Report_Unsupported (What : System.Address; Value : long)
   with Import, Convention => C, External_Name => "report_unsupported";
   Fcntl_Text : aliased constant String := "fcntl" & Character'Val (0);

   --  FS-036: POSIX cross-process advisory byte-range locks (F_GETLK,
   --  F_SETLK, F_SETLKW) via filesystem.svc (Queue_Byte_Lock /
   --  Queue_Byte_Get_Lock).
   --
   --  Argument is a struct flock* (x86-64: short l_type, short l_whence,
   --  off_t l_start, off_t l_len, pid_t l_pid).
   type Lock_Request is record
      L_Type, L_Whence : Interfaces.Integer_16;
      L_Start, L_Len : Interfaces.Integer_64;
      L_Pid : Interfaces.Integer_32;
   end record with Convention => C;
   for Lock_Request use record
      L_Type at 0 range 0 .. 15;
      L_Whence at 2 range 0 .. 15;
      L_Start at 8 range 0 .. 63;
      L_Len at 16 range 0 .. 63;
      L_Pid at 24 range 0 .. 31;
   end record;
   SEEK_SET_WHENCE : constant := 0;
   SEEK_CUR_WHENCE : constant := 1;
   SEEK_END_WHENCE : constant := 2;

   type Byte_Lock_Query_Wire is record
      Mode   : Unsigned_32;
      Pid    : Integer_32;
      Start  : Unsigned_64;
      Length : Unsigned_64;
   end record with Convention => C;
   for Byte_Lock_Query_Wire use record
      Mode   at 0 range 0 .. 31;
      Pid    at 4 range 0 .. 31;
      Start  at 8 range 0 .. 63;
      Length at 16 range 0 .. 63;
   end record;

   function Record_Lock (E : Descriptor_Entry; Command : int; Argument : long) return long is
      Base : Integer_64 := 0;
      Start_Signed : Integer_64;
      Start_Byte : Unsigned_64;
      Len_Bytes : Unsigned_64;
      Mode_Opt : Unsigned_32;
   begin
      if Argument = 0 then
         return Error (EFAULT);
      elsif E.Kind /= File then
         return Error (EINVAL);
      end if;
      declare
         Request : Lock_Request with Import, Address => To_Address (Integer_Address (Argument));
      begin
         if Request.L_Type not in F_RDLCK | F_WRLCK | F_UNLCK
           or else Request.L_Whence not in SEEK_SET_WHENCE .. SEEK_END_WHENCE
         then
            return Error (EINVAL);
         end if;

         if E.File_Slot = 0 then
            return Error (EBADF);
         end if;
         declare
            D : Open_File_Description renames File_Descs (E.File_Slot);
         begin
            case Request.L_Whence is
               when SEEK_SET_WHENCE =>
                  Base := 0;
               when SEEK_CUR_WHENCE =>
                  Lock (Table_Lock'Access);
                  Base := Integer_64 (Unsigned_64'Min (D.Offset, Unsigned_64 (Integer_64'Last)));
                  Unlock (Table_Lock'Access);
               when others =>
                  declare
                     Found : aliased Inspection;
                     Size_Now : Unsigned_64 := D.Size;
                  begin
                     if File_Describe (D.Handle, Found'Address) = 0
                       and then (Found.Valid and INSPECTED_SIZE) /= 0
                     then
                        Size_Now := Found.Size;
                     end if;
                     Base := Integer_64 (Unsigned_64'Min (Size_Now, Unsigned_64 (Integer_64'Last)));
                  end;
            end case;

            --  Checked addition Base + L_Start.
            if (Request.L_Start > 0 and then Base > Integer_64'Last - Request.L_Start)
              or else (Request.L_Start < 0 and then Base < Integer_64'First - Request.L_Start)
            then
               return Error (EINVAL);
            end if;
            Start_Signed := Base + Request.L_Start;

            if Request.L_Len < 0 then
               if Request.L_Len = Integer_64'First
                 or else Start_Signed < Integer_64'First - Request.L_Len
               then
                  return Error (EINVAL);
               end if;
               Start_Signed := Start_Signed + Request.L_Len;
               if Start_Signed < 0 then
                  return Error (EINVAL);
               end if;
               Start_Byte := Unsigned_64 (Start_Signed);
               Len_Bytes := Unsigned_64 (-Request.L_Len);
            else
               if Start_Signed < 0 then
                  return Error (EINVAL);
               end if;
               Start_Byte := Unsigned_64 (Start_Signed);
               Len_Bytes := Unsigned_64 (Request.L_Len);
            end if;

            if Command = F_GETLK then
               if Request.L_Type = F_UNLCK then
                  return Error (EINVAL);
               end if;
               Mode_Opt := (if Request.L_Type = F_RDLCK then FQ.Lock_Shared else FQ.Lock_Exclusive);
               declare
                  Wire : aliased Byte_Lock_Query_Wire := (0, 0, 0, 0);
                  R : constant long :=
                    File_Byte_Get_Lock (D.Handle, Mode_Opt, Start_Byte, Len_Bytes, Wire'Address);
               begin
                  if R /= 0 then
                     return R;
                  end if;
                  if Wire.Mode = 0 then
                     Request.L_Type := F_UNLCK;
                  else
                     Request.L_Type := (if Wire.Mode = FQ.Lock_Shared then F_RDLCK else F_WRLCK);
                     Request.L_Whence := SEEK_SET_WHENCE;
                     Request.L_Start :=
                       Integer_64 (Unsigned_64'Min (Wire.Start, Unsigned_64 (Integer_64'Last)));
                     Request.L_Len :=
                       Integer_64 (Unsigned_64'Min (Wire.Length, Unsigned_64 (Integer_64'Last)));
                     Request.L_Pid := Wire.Pid;
                  end if;
                  return 0;
               end;
            end if;

            Mode_Opt :=
              (case Request.L_Type is
                 when F_RDLCK => FQ.Lock_Shared,
                 when F_WRLCK => FQ.Lock_Exclusive,
                 when others  => FQ.Byte_Lock_Unlock);
            if Command = F_SETLKW and then Request.L_Type /= F_UNLCK then
               Mode_Opt := Mode_Opt + FQ.Lock_Wait;
            end if;
            return File_Byte_Lock (D.Handle, Mode_Opt, Start_Byte, Len_Bytes, K.Forever);
         end;
      end;
   end Record_Lock;

   function Fcntl (Fd : int; Command : int; Argument : long) return long is
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
      begin
         if Command = F_GETFD then
            return (if E.Close_On_Exec then FD_CLOEXEC else 0);
         elsif Command = F_SETFD then
            E.Close_On_Exec := Has (Argument, FD_CLOEXEC);
            return 0;
         elsif Command = F_GETFL then
            if E.Kind = File and then E.File_Slot /= 0 then
               return To_Long (Bits (File_Descs (E.File_Slot).Flags) and not Bits (O_CLOEXEC));
            end if;
            return (if E.Kind = Stream_Out then O_WRONLY
                    else To_Long (Bits (E.Flags) and not Bits (O_CLOEXEC)));
         elsif Command = F_SETFL then
            if E.Kind = File and then E.File_Slot /= 0 then
               Lock (Table_Lock'Access);
               if File_Descs (E.File_Slot).Flags in 0 .. long'Last - O_NONBLOCK then
                  File_Descs (E.File_Slot).Flags :=
                    Set_Status_Flags (File_Descs (E.File_Slot).Flags, Argument);
               end if;
               Unlock (Table_Lock'Access);
            elsif E.Flags in 0 .. long'Last - O_NONBLOCK then
               E.Flags := Set_Status_Flags (E.Flags, Argument);
            end if;
            return 0;
         elsif Command = F_DUPFD or else Command = F_DUPFD_CLOEXEC then
            return Dup (Fd, int (long'Max (long'Min (Argument, long (int'Last)), 0)), -1,
                        (if Command = F_DUPFD_CLOEXEC then 1 else 0));
         elsif Command = F_GETLK or else Command = F_SETLK or else Command = F_SETLKW then
            return Record_Lock (E, Command, Argument);
         end if;
         Report_Unsupported (Fcntl_Text'Address, long (Command));
         return Error (EINVAL);
      end;
   end Fcntl;

   --  getdents64 over Directory.Page.V2 (CuBit.Libc_Directory_Entries).
   function Getdents (Fd : int; Buffer : System.Address; Count : size_t) return long is
      Used : Natural := 0;
      Fits, OK : Boolean;
      Valid : Boolean;
      Entry_Count : Entries.DP.Entry_Count;
      Page_Used : Entries.DP.Used_Bytes;
      Resume, Stamp : Unsigned_64;
      Next : Natural;
      Capacity : constant Natural :=
        Natural (size_t'Min (Count, Entries.Maximum_Buffer_Bytes));
      Target : Entries.Bytes (0 .. Capacity - 1) with Import, Address => Buffer;
      R : long;
   begin
      if not Valid_Descriptor (Fd) then
         return Error (EBADF);
      elsif Table (Integer (Fd)).Kind /= Directory then
         return Error (ENOTDIR);
      end if;
      declare
         E : Descriptor_Entry renames Table (Integer (Fd));
         D : Listing with Import, Address => To_Address (E.Listing);
      begin
         loop
            if not D.Loaded or else D.Left = 0 then
               exit when D.Loaded and then D.Ended;
               R := Directory_Read_Page (E.Handle, D.Page'Address);
               if R /= 0 then
                  return (if Used > 0 then long (Used) else R);
               end if;
               Entries.DP.Check (D.Page, Valid, Entry_Count, Page_Used, D.Ended, Resume, Stamp);
               if not Valid then
                  D.Loaded := False;
                  return Error (EIO);
               end if;
               D.Next := Entries.DP.Header_Bytes;
               D.Left := Entry_Count;
               D.Used := Page_Used;
               D.Loaded := True;
            end if;
            if D.Left > 0 then
               Entries.Encode (D.Page, D.Next, D.Used, Target, Used, Fits, OK, Next);
               if not OK then
                  return Error (EIO);
               elsif not Fits then
                  return (if Used = 0 then Error (EINVAL) else long (Used));
               end if;
               D.Next := Next;
               D.Left := D.Left - 1;
            end if;
         end loop;
      end;
      return long (Used);
   end Getdents;

   ---------------------------------------------------------------------------
   --  poll.
   ---------------------------------------------------------------------------
   function Flag (Events : Integer_16; Mask : Natural) return Integer_16 is
     (Integer_16 (Unsigned_16'Mod (Events) and Unsigned_16 (Mask)));
   function Union (A, B : Integer_16) return Integer_16 is
     (Integer_16 (Unsigned_16'Mod (A) or Unsigned_16'Mod (B)));

   --  Readiness of the descriptors' objects. An output stream never blocks
   --  (it drops the oldest records instead), so it is always writable; a
   --  file is always readable; a pipe end is ready when it has data (or
   --  room) or its other end is closed; no object: invalid.
   function Scan (Polls : System.Address; Count : unsigned_long;
                  Sockets : out Unsigned_64; Has_Channels : out Boolean) return long;
   function Scan (Polls : System.Address; Count : unsigned_long;
                  Sockets : out Unsigned_64; Has_Channels : out Boolean) return long
   is
      Limit : constant Natural := Natural (unsigned_long'Min (Count, Maximum_Descriptors * 4));
      type Poll_Array is array (1 .. Limit) of Poll_Descriptor;
      P : Poll_Array with Import, Address => Polls;
      Ready : long := 0;
      Got : Integer_16;
   begin
      Sockets := 0;
      Has_Channels := False;
      for I in P'Range loop
         Got := 0;
         if P (I).Descriptor < 0 then
            null;
         elsif not Valid_Descriptor (P (I).Descriptor) then
            Got := POLLNVAL;
         else
            declare
               E : Descriptor_Entry renames Table (Integer (P (I).Descriptor));
               Want : constant Integer_16 := P (I).Events;
            begin
               case E.Kind is
                  when Stream_Out =>
                     Got := Flag (Want, POLLOUT + POLLWRNORM);
                  when Stream_In =>
                     --  Readable: bytes pending, a record ready, or the end.
                     declare
                        Slot : constant Natural := Natural (Unsigned_64'Min (E.Handle, Maximum_Inlets));
                     begin
                        if Slot /= 0 and then
                          (Inlets (Slot).First <= Inlets (Slot).Last or else Inlets (Slot).Base = 0
                           or else CuBit.Inlet_Rings.Ready (Inlets (Slot).Base)
                           or else CuBit.Inlet_Rings.Finished (Inlets (Slot).Base))
                        then
                           Got := Flag (Want, POLLIN + POLLRDNORM);
                           if Inlets (Slot).Base = 0
                             or else CuBit.Inlet_Rings.Finished (Inlets (Slot).Base)
                           then
                              Got := Union (Got, POLLHUP);
                           end if;
                        end if;
                     end;
                  when Pipe_Read =>
                     declare
                        Object : Ring_Object with Import, Address => To_Address (E.Ring);
                     begin
                        Lock (Object.Lock'Access);
                        if Object.R.Length > 0 then
                           Got := Flag (Want, POLLIN + POLLRDNORM);
                        end if;
                        if Object.R.Writers = 0 then
                           Got := Union (Got, POLLHUP);
                        end if;
                        Unlock (Object.Lock'Access);
                     end;
                  when Channel_Read =>
                     declare
                        State : Channel_Pipe_State with Import, Address => To_Address (E.Ring);
                        Ch : System.Address;
                        Avail : long;
                     begin
                        Ensure_Channel_Started (E.Ring);
                        Ch := State.Channel;
                        if Ch = System.Null_Address then
                           Got := Union (POLLHUP, Flag (Want, POLLIN + POLLRDNORM + POLLRDHUP));
                        else
                           Channel_Arm_Wait (Ch, Channel_Readable_Event);
                           Avail := Channel_Readable (Ch);
                           if Avail > 0 then
                              Channel_Arm_Wait (Ch, 0);
                              Got := Flag (Want, POLLIN + POLLRDNORM);
                           elsif Avail < 0 then
                              Channel_Arm_Wait (Ch, 0);
                              Got := Union (POLLHUP, Flag (Want, POLLIN + POLLRDNORM + POLLRDHUP));
                           else
                              Has_Channels := True;
                           end if;
                        end if;
                     end;
                  when Pipe_Write =>
                     declare
                        Object : Ring_Object with Import, Address => To_Address (E.Ring);
                        Space : long;
                     begin
                        Lock (Object.Lock'Access);
                        if Object.Direct_Channel /= System.Null_Address then
                           Channel_Arm_Wait (Object.Direct_Channel, Channel_Writable_Event);
                           Space := Channel_Writable (Object.Direct_Channel);
                           if Space > 0 then
                              Channel_Arm_Wait (Object.Direct_Channel, 0);
                              Got := Flag (Want, POLLOUT + POLLWRNORM);
                           elsif Space < 0 then
                              Channel_Arm_Wait (Object.Direct_Channel, 0);
                              Got := POLLERR;
                           else
                              Has_Channels := True;
                           end if;
                        else
                           if Object.R.Length < Ring_Bytes then
                              Got := Flag (Want, POLLOUT + POLLWRNORM);
                           end if;
                           if Object.R.Readers = 0 then
                              Got := Union (Got, POLLERR);
                           end if;
                        end if;
                        Unlock (Object.Lock'Access);
                     end;
                  when Net_Socket =>
                     Got := Socket_Poll (To_Address (E.Socket), Want);
                     Sockets := Sockets or Socket_Mask (To_Address (E.Socket));
                  when Socket_Pair =>
                     declare
                        Incoming : Ring_Object with Import, Address => To_Address (E.Ring);
                        Outgoing : Ring_Object with Import, Address => To_Address (E.Peer);
                        Space : long;
                     begin
                        Lock (Incoming.Lock'Access);
                        if Incoming.R.Length > 0 then
                           Got := Flag (Want, POLLIN + POLLRDNORM);
                        end if;
                        if Incoming.R.Writers = 0 then
                           Got := Union (Got, Union (POLLHUP, Flag (Want, POLLIN + POLLRDHUP)));
                        end if;
                        Unlock (Incoming.Lock'Access);
                        Lock (Outgoing.Lock'Access);
                        if Outgoing.Direct_Channel /= System.Null_Address then
                           Channel_Arm_Wait (Outgoing.Direct_Channel, Channel_Writable_Event);
                           Space := Channel_Writable (Outgoing.Direct_Channel);
                           if Space < 0 then
                              Channel_Arm_Wait (Outgoing.Direct_Channel, 0);
                              Got := Union (Got, Union (POLLHUP, Flag (Want, POLLIN + POLLRDHUP)));
                              if Flag (Want, POLLOUT + POLLWRNORM) /= 0 then
                                 Got := Union (Got, POLLERR);
                              end if;
                           elsif Flag (Want, POLLOUT + POLLWRNORM) /= 0 then
                              if Space > 0 then
                                 Channel_Arm_Wait (Outgoing.Direct_Channel, 0);
                                 Got := Union (Got, Flag (Want, POLLOUT + POLLWRNORM));
                              else
                                 Has_Channels := True;
                              end if;
                           elsif Flag (Want, POLLIN + POLLRDNORM + POLLRDHUP) /= 0 then
                              --  Keep Writable_Event armed so remote close wakes POLLHUP watcher.
                              Has_Channels := True;
                           else
                              Channel_Arm_Wait (Outgoing.Direct_Channel, 0);
                           end if;
                        elsif Outgoing.R.Length < Ring_Bytes and then Outgoing.R.Readers > 0 then
                           Got := Union (Got, Flag (Want, POLLOUT + POLLWRNORM));
                        end if;
                        Unlock (Outgoing.Lock'Access);
                     end;
                  when File | Directory | Unset | None =>
                     Got := Flag (Want, POLLIN + POLLRDNORM);     --  files never block
               end case;
            end;
         end if;
         P (I).Returned := Got;
         if Got /= 0 then
            Ready := Ready + 1;
         end if;
      end loop;
      return Ready;
   end Scan;

   --  poll: wait until a descriptor is ready or the deadline passes
   --  (kernel milliseconds; Forever: none, 0: do not wait).
   function Poll (Polls : System.Address; Count, Deadline : unsigned_long) return long is
      Sequence : int;
      Sockets : Unsigned_64;
      Has_Channels : Boolean;
      Ready : long;
      Wait_Until : unsigned_long;
      Slice : unsigned_long;
   begin
      loop
         Sequence := Events;
         Ready := Scan (Polls, Count, Sockets, Has_Channels);
         if Ready /= 0 or else Deadline = 0
           or else (Deadline /= unsigned_long (K.Forever)
                    and then unsigned_long (CuBit.Published_Clock.Milliseconds) >= Deadline)
         then
            return Ready;
         end if;
         if Sockets /= 0 or else Has_Channels then
            Wait_Until := Deadline;
            if Has_Channels then
               Slice := unsigned_long (CuBit.Published_Clock.Milliseconds) + Channel_Slice_Ms;
               if Wait_Until = unsigned_long (K.Forever) or else Slice < Wait_Until then
                  Wait_Until := Slice;
               end if;
            end if;
            Net_Wait (Sequence, Wait_Until, Sockets);
         else
            Readiness_Wait (Sequence, Deadline);
         end if;
      end loop;
   end Poll;

end CuBit.Libc_Descriptors;
