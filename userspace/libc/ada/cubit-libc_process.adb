------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Process_Event_ABI;
with Readiness_Publication;
with Notification_ABI;
with Capability_ABI;
with Memory_Object_ABI;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Kernel_ABI; use CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Launch_Handles;
with CuBit.Libc_ABI; use CuBit.Libc_ABI;
with CuBit.Libc_Imports; use CuBit.Libc_Imports;
with CuBit.Launch_Arguments;
with CuBit.Launch_Grants;
with CuBit.Path_Names;
with CuBit.Child_Exits;
with CuBit.Child_Table;
with CuBit.Control_Events;
with CuBit.Process_IDs;
with CuBit.Libc_Child_Outlets;
with CuBit.Outlet_Rings;

with CuBit.Libc_Startup;
with CuBit.Startup_Tables;
with CuBit.Published_Clock;
with CuBit.Libc_Log;
package body CuBit.Libc_Process is

   --  The process manager endpoint its launcher granted (startup name
   --  "process-manager"), or 0: then spawning fails.
   function Process_Manager_Handle return Unsigned_64 is
     (CuBit.Libc_Startup.Granted ("process-manager", CuBit.Startup_Tables.Endpoint));
   --  The Launch badge (startup name "launch", CAP-012): OP_LAUNCH goes
   --  through it, else through the process manager endpoint, which procmgr
   --  refuses (no badge).
   function Launch_Handle return Unsigned_64 is
     (if CuBit.Libc_Startup.Granted ("launch", CuBit.Startup_Tables.Endpoint) /= 0
      then CuBit.Libc_Startup.Granted ("launch", CuBit.Startup_Tables.Endpoint)
      else Process_Manager_Handle);
   package PIDs renames CuBit.Process_IDs;

   use type PIDs.Process_ID;
   use type Interfaces.C.int;
   use type Interfaces.C.size_t;
   use type Interfaces.C.unsigned;
   use type System.Address;

   package LA renames CuBit.Launch_Arguments;
   package LG renames CuBit.Launch_Grants;
   package PN renames CuBit.Path_Names;
   package CO renames CuBit.Libc_Child_Outlets;
   package OR_T renames CuBit.Outlet_Rings;

   NUL : constant Character := Character'Val (0);

   --  The working directory (src/cubit/file.c until it is Ada): its name
   --  and whether one was chosen (only then is it passed to a child).
   Working_Directory_Bytes : constant := 4_096;     --  PATH_MAX
   function Working_Directory
     (Name : System.Address; Chosen : access int) return size_t
   with Import, Convention => C, External_Name => "__cubit_cwd_name";

   --  A launch request: the program name, the block, the delegated places,
   --  the child's outlet rings, then the typed parameter value, backed by a
   --  CAP_MEMORY object once.
   Maximum_Parameter_Bytes : constant := 4_096;
   Request_Bytes : constant :=
     LA.Maximum_Name_Bytes + LA.Maximum_Block_Bytes + LG.Maximum_Bytes
     + OR_T.Maximum_Bytes + Maximum_Parameter_Bytes;
   Request_Pages : constant := (Request_Bytes + Page_Bytes - 1) / Page_Bytes;
   Request : System.Address := System.Null_Address;
   Request_Mem : Unsigned_64 := 0;

   --  A wakeup that brought no exit event (other traffic is for other parts
   --  of the program): pause this long before looking again.
   Idle_Pause_Microseconds : constant := 1_000;
   --  While a child's diagnostics are watched, copy them at least this often.
   --  (Microseconds on CuBit.Published_Clock: Endpoint_Activity's clock.)
   Forward_Pause_Microseconds : constant := 10_000;

   --  Children started and not yet waited for, the encoder, and the
   --  request buffer, all under Child_Lock.
   Child_Lock : aliased Lock_Word := 0;
   --  Zero-filled (.bss): no children, and the encoder is started before
   --  each use.
   Children : CuBit.Child_Table.Table;
   pragma Suppress_Initialization (Children);

   Encoder : LA.Builder;
   pragma Suppress_Initialization (Encoder);

   --  Each started child's launch handle (CAP-012), for kill(2): as many as
   --  the child table holds, under Child_Lock. Owned: this libc asked for
   --  the handle (posix_spawn) and closes it when the child is waited for;
   --  a cubit_launch handle is its caller's (cubit_child) as well.
   type Child_Handle is record
      Process : PIDs.Process_ID;
      PID     : PIDs.POSIX_PID;
      Handle  : Unsigned_64;
      Owned   : Boolean;
   end record;
   Handles : array (CuBit.Child_Table.Slot) of Child_Handle;
   pragma Suppress_Initialization (Handles);
   Handle_Count : CuBit.Child_Table.Count := 0;

   --  Resolve a channel child's full identity under Child_Lock. Never
   --  reconstruct its pid_t from an identity that may have been reaped.
   function Lookup_PID (Identity : Unsigned_64) return int;
   function Lookup_PID (Identity : Unsigned_64) return int is
   begin
      for K in 1 .. Handle_Count loop
         if Handles (K).Process = PIDs.From_Word (Identity) then
            return Handles (K).PID;
         end if;
      end loop;
      return 0;
   end Lookup_PID;

   function Child_PID (Identity : Unsigned_64) return int is
      Result : int;
   begin
      Lock (Child_Lock'Access);
      Result := Lookup_PID (Identity);
      Unlock (Child_Lock'Access);
      return Result;
   end Child_PID;

   --  The child Found (a pid_t) was waited for: its entry goes, and the
   --  handle with it when this libc owns it. Child_Lock is held.
   procedure Forget_Handle (Found : int);
   procedure Forget_Handle (Found : int) is
      Ignore : Unsigned_64;
   begin
      for K in 1 .. Handle_Count loop
         if Handles (K).PID = Found then
            if Handles (K).Owned and then Handles (K).Handle /= 0 then
               Ignore := CuBit.Kernel_Calls.Call (Close_Handle, Handles (K).Handle);
            end if;
            Handles (K) := Handles (Handle_Count);
            Handle_Count := Handle_Count - 1;
            return;
         end if;
      end loop;
   end Forget_Handle;

   --  The places this program's launcher delegated to it (a Launch_Grants
   --  region, Places (1 .. Places_Length)), asked of procmgr once: they do
   --  not change while it runs. Under Child_Lock.
   Places_Pages : constant := (LG.Maximum_Bytes + Page_Bytes - 1) / Page_Bytes;
   Places : LG.Bytes (1 .. LG.Maximum_Bytes);
   pragma Suppress_Initialization (Places);
   Places_Length : LG.Byte_Count := 0;
   Places_Known : Boolean := False;


   --  The length of the C string at Text, or Bound + 1 if it has no NUL in
   --  its first Bound + 1 bytes (only those are read).
   function C_Length (Text : System.Address; Bound : Natural) return Natural;

   function C_Length (Text : System.Address; Bound : Natural) return Natural is
      Bytes : constant String (1 .. Bound + 1) with Import, Address => Text;
   begin
      for K in Bytes'Range loop
         if Bytes (K) = NUL then
            return K - 1;
         end if;
      end loop;
      return Bound + 1;
   end C_Length;

   procedure Set_Errno (Value : int);

   procedure Set_Errno (Value : int) is
   begin
      Errno_Location.all := Value;
   end Set_Errno;

   --  Create & map a grantable RW CAP_MEMORY object of Pages pages.
   procedure Make_Mem (Pages : Unsigned_64; Handle : out Unsigned_64; Area : out System.Address);
   procedure Make_Mem (Pages : Unsigned_64; Handle : out Unsigned_64; Area : out System.Address) is
      Self_Proc : constant Unsigned_64 := CuBit.Libc_Startup.Granted
        (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process);
      M : aliased Message := (others => <>);
      Tag, Ignore : Unsigned_64;
   begin
      Handle := 0;
      Area := System.Null_Address;
      if Self_Proc = 0 then
         return;
      end if;
      M := (Label => Unsigned_32 (Memory_Object_ABI.Create_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Create_Words),
            Words => [Pages,
                      Memory_Object_ABI.Right_Read + Memory_Object_ABI.Right_Write
                      + Memory_Object_ABI.Right_Grant, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Self_Proc, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      if Tag = 0 or else Tag = Failed or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         return;
      end if;
      Handle := M.Words (Memory_Object_ABI.Value_Word);
      M := (Label => Unsigned_32 (Memory_Object_ABI.Map_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Map_Words),
            Words => [Memory_Object_ABI.Map_Read_Write, 0, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Handle, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      if Tag = 0 or else Tag = Failed or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
        or else M.Words (Memory_Object_ABI.Value_Word) = 0
      then
         Ignore := CuBit.Kernel_Calls.Call (Close_Handle, Handle);
         Handle := 0;
         return;
      end if;
      Area := To_Address (Integer_Address (M.Words (Memory_Object_ABI.Value_Word)));
   end Make_Mem;

   --  Allocate the request CAP_MEMORY buffer, once. 0, or an errno value.
   function Lend_Request return int;

   function Lend_Request return int is
   begin
      if Request /= System.Null_Address then
         return 0;
      end if;
      Make_Mem (Request_Pages, Request_Mem, Request);
      if Request = System.Null_Address then
         return ENOMEM;
      end if;
      return 0;
   end Lend_Request;

   --  Ask procmgr for the delegated places, once (OP_DELEGATED_PLACES). 0,
   --  or an errno value.
   function Fetch_Places return int;

   function Fetch_Places return int is
      Area : System.Address;
      Places_Mem, Ignore : Unsigned_64 := 0;
   begin
      if Places_Known then
         return 0;
      end if;
      Make_Mem (Places_Pages, Places_Mem, Area);
      if Area = System.Null_Address then
         return ENOMEM;
      end if;
      declare
         M : aliased Message :=
           (Label => LG.Places_Operation, Length => LG.Places_Request_Words,
            Words => [0, 0, 0, 0],
            others => <>);
         Raw_List : aliased array (1 .. Capability_ABI.Transfer_List_Bytes / 8) of Unsigned_64 :=
           [others => 0];
         Header : Capability_ABI.Transfer_Header with Import, Address => Raw_List'Address;
         Entries : array (1 .. Capability_ABI.Max_Message_Handles) of Capability_ABI.Derivation
           with Import,
                Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Entries_Offset);
         Label : Unsigned_32;
         Answer : constant LG.Bytes (1 .. LG.Maximum_Bytes)
         with Import, Address => Area;
      begin
         Header (Capability_ABI.Sent_Count) := 1;
         Header (Capability_ABI.Take_Capacity) := 0;
         Entries (1) :=
           [Capability_ABI.Source => Places_Mem,
            Capability_ABI.Rights => Capability_ABI.Right_Read + Capability_ABI.Right_Write,
            Capability_ABI.Flags  => Capability_ABI.Copy_Handle,
            Capability_ABI.Tag    => 0,
            Capability_ABI.Base   => 0,
            Capability_ABI.Length => 0];
         Label := Unsigned_32 (CuBit.Kernel_Calls.Call
           (Call_Endpoint, Process_Manager_Handle,
            Unsigned_64 (To_Integer (M'Address)),
            Unsigned_64 (To_Integer (Raw_List'Address)), CuBit.Kernel_ABI.Forever) and 16#FFFF_FFFF#);
         if Label /= Reply_OK or else M.Words (0) > LG.Maximum_Bytes then
            Ignore := CuBit.Kernel_Calls.Call (Close_Handle, Places_Mem);
            return EPERM;
         end if;
         Places_Length := Natural (M.Words (0));
         Places (1 .. Places_Length) := Answer (1 .. Places_Length);
         Ignore := CuBit.Kernel_Calls.Call (Close_Handle, Places_Mem);
         if Places_Length > 0 and then not LG.Valid (Places (1 .. Places_Length)) then
            Places_Length := 0;
            return EPERM;
         end if;
      end;
      Places_Known := True;
      return 0;
   end Fetch_Places;

   --  Add each string of the NUL-terminated vector at List (none if null).
   procedure Add_Strings (List : System.Address; Environment : Boolean;
                          Accepted : out Boolean);

   procedure Add_Strings (List : System.Address; Environment : Boolean;
                          Accepted : out Boolean) is
      type Address_Array is array (0 .. LA.Maximum_Strings) of System.Address;
      Vector : constant Address_Array with Import, Address => List;
   begin
      Accepted := True;
      if List = System.Null_Address then
         return;
      end if;
      for K in Vector'Range loop
         exit when Vector (K) = System.Null_Address;
         declare
            Length : constant Natural :=
              C_Length (Vector (K), LA.Maximum_Block_Bytes);
         begin
            if Length > LA.Maximum_Block_Bytes then
               Accepted := False;
               return;
            end if;
            declare
               Text : constant String (1 .. Length)
               with Import, Address => Vector (K);
            begin
               if Environment then
                  LA.Add_Environment (Encoder, Text, Accepted);
               else
                  LA.Add_Argument (Encoder, Text, Accepted);
               end if;
            end;
         end;
         if not Accepted then
            return;
         end if;
         if K = Vector'Last then          --  more strings than a block holds
            Accepted := False;
            return;
         end if;
      end loop;
   end Add_Strings;

   function Launch_Error (Failure : Unsigned_64) return int;

   function Launch_Error (Failure : Unsigned_64) return int is
   begin
      if not LA.Is_Failure (Failure) then
         return EIO;
      end if;
      return (case LA.Failure_Of (Failure) is
                when LA.Malformed_Request     => EINVAL,
                when LA.Grant_Unavailable     => ENOMEM,
                when LA.Arguments_Rejected    => E2BIG,
                when LA.Spawn_Failed          => EIO,
                when LA.Not_Granted           => EACCES,
                when LA.Executable_Not_Found  => ENOENT,
                when LA.Startup_Table_Missing |
                     LA.Startup_Table_Invalid |
                     LA.Manifest_Refused      => ENOEXEC,
                when LA.Capability_Denied |
                     LA.Render_Denied         => EACCES,
                when LA.Service_Unavailable   => EAGAIN,
                when LA.Out_Of_Memory         => ENOMEM,
                when LA.Parameters_Missing |
                     LA.Parameters_Rejected |
                     LA.Parameters_Unexpected  => EINVAL,
                when LA.Parameter_Signature_Invalid => ENOEXEC,
                when LA.Request_Withheld      |
                     LA.Signature_Tampered    |
                     LA.Signature_Revoked     |
                     LA.Signature_Untrusted_Signer |
                     LA.Signature_Unsigned    => EACCES);
   end Launch_Error;

   --  Start the program named at Path with the vectors; 0 or an errno
   --  value. Child_Lock is held.
   --  Directory: the child's working directory from its file actions, or
   --  empty for this program's own (when it chose one).
   --  Delegated: the places the child gets, when Explicit (a region the
   --  caller chose, cubit_posix_spawn_places); otherwise this program's
   --  delegated places, passed on whole (decision D2).
   function Spawn_Locked
     (Result : System.Address; Name : String;
      Arguments, Environment : System.Address; Directory : String;
      Explicit : Boolean; Delegated : LG.Bytes;
      Parameters : String := "";
      Use_Outlets : Boolean := True;
      Launched : System.Address := System.Null_Address) return int;

   function Spawn_Locked
     (Result : System.Address; Name : String;
      Arguments, Environment : System.Address; Directory : String;
      Explicit : Boolean; Delegated : LG.Bytes;
      Parameters : String := "";
      Use_Outlets : Boolean := True;
      Launched : System.Address := System.Null_Address) return int
   is
      Accepted : Boolean;
      Length : LA.Present_Length;
      Rings : OR_T.Table;
      Slot : CO.Slot_Choice := 0;
      Ring_Table : OR_T.Bytes (1 .. OR_T.Maximum_Bytes);
      Ring_Length : OR_T.Table_Length := 0;
      Self_Word : Unsigned_64 with Import, Volatile, Atomic,
        Address => To_Address (Readiness_Publication.Identity_Address);
      Self : constant PIDs.Process_ID := PIDs.From_Word (Self_Word);
      Fallback : int;
      Error : int;
   begin
      --  A successful launch must have room for its handle, live entry
      --  and eventual exit, even if the parent has not waited recently.
      if Handle_Count = Handles'Length or else not PIDs.Is_Process (Self) then
         return EAGAIN;
      end if;
      Fallback := CuBit.Child_Table.Spare (Children, PIDs.POSIX_Of (Self));
      if Fallback = 0 then
         return EAGAIN;
      end if;
      Error := Lend_Request;
      if Error = 0 and then not Explicit then
         Error := Fetch_Places;
      end if;
      if Error /= 0 then
         return Error;
      end if;
      if Parameters'Length > Maximum_Parameter_Bytes then
         return E2BIG;
      end if;
      LA.Start (Encoder);
      Add_Strings (Arguments, Environment => False, Accepted => Accepted);
      if Accepted and then Environment /= System.Null_Address then
         Add_Strings (Environment, Environment => True, Accepted => Accepted);
      end if;
      if Accepted and then Directory'Length > 0 then
         LA.Add_Directory (Encoder, Directory, Accepted);
      elsif Accepted and then Use_Outlets then
         declare
            Own : String (1 .. Working_Directory_Bytes);
            Chosen : aliased int := 0;
            Bytes : constant size_t :=
              Working_Directory (Own'Address, Chosen'Access);
         begin
            if Chosen /= 0 and then Bytes in 1 .. Own'Length then
               LA.Add_Directory
                 (Encoder, Own (1 .. Natural (Bytes)), Accepted);
            end if;
         end;
      end if;
      if Accepted then
         LA.Finish (Encoder, Length, Accepted);  --  validated by Finish
      end if;
      if not Accepted then
         return E2BIG;
      end if;

      --  The child's diagnostics come back through this program (D3) for
      --  posix_spawn; cubit_launch children report on their own stderr.
      if Use_Outlets then
         CO.Prepare (Name, Rings, Slot);
         OR_T.Encode (Rings, Ring_Table, Ring_Length);
      end if;
      declare
         Given : constant LG.Bytes :=
           (if Explicit then Delegated else Places (1 .. Places_Length));
         Buffer : String (1 .. Name'Length + Length + Given'Length + Ring_Length + Parameters'Length)
         with Import, Address => Request;
         Block : constant LA.Block (1 .. Length) := Encoder.Data (1 .. Length);
         M : aliased Message :=
           (Label => LA.Launch_Operation, Length => LA.Launch_Request_Words,
            Words => [0, Unsigned_64 (Name'Length),
                      Unsigned_64 (Length),
                      LG.Request_Word (Given'Length, Ring_Length, Parameters'Length)],
            others => <>);
         Raw_List : aliased array (1 .. Capability_ABI.Transfer_List_Bytes / 8) of Unsigned_64 :=
           [others => 0];
         Header : Capability_ABI.Transfer_Header with Import, Address => Raw_List'Address;
         Entries : array (1 .. Capability_ABI.Max_Message_Handles) of Capability_ABI.Derivation
           with Import,
                Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Entries_Offset);
         Received_Words : array (1 .. Capability_ABI.Max_Message_Handles) of Unsigned_64
           with Import,
                Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Words_Offset);
         Ring_H : constant Unsigned_64 := (if Use_Outlets then CO.Ring_Handle (Slot) else 0);
         Label : Unsigned_32;
      begin
         Buffer (1 .. Name'Length) := Name;
         for K in Block'Range loop
            Buffer (Name'Length + K) := Character'Val (Block (K));
         end loop;
         for K in Given'Range loop
            Buffer (Name'Length + Length + (K - Given'First + 1)) := Character'Val (Given (K));
         end loop;
         for K in 1 .. Ring_Length loop
            Buffer (Name'Length + Length + Given'Length + K) :=
              Character'Val (Ring_Table (K));
         end loop;
         for K in Parameters'Range loop
            Buffer (Name'Length + Length + Given'Length + Ring_Length
                    + (K - Parameters'First + 1)) := Parameters (K);
         end loop;
         Header (Capability_ABI.Sent_Count) := (if Ring_H /= 0 then 2 else 1);
         Header (Capability_ABI.Take_Capacity) := 1;
         Entries (1) :=
           [Capability_ABI.Source => Request_Mem,
            Capability_ABI.Rights => Capability_ABI.Right_Read,
            Capability_ABI.Flags  => Capability_ABI.Copy_Handle,
            Capability_ABI.Tag    => 0,
            Capability_ABI.Base   => 0,
            Capability_ABI.Length => 0];
         if Ring_H /= 0 then
            Entries (2) :=
              [Capability_ABI.Source => Ring_H,
               Capability_ABI.Rights => Capability_ABI.Right_Read + Capability_ABI.Right_Write
                                        + Capability_ABI.Right_Grant,
               Capability_ABI.Flags  => Capability_ABI.Copy_Handle,
               Capability_ABI.Tag    => 0,
               Capability_ABI.Base   => 0,
               Capability_ABI.Length => 0];
         end if;
         --  Registered under the lock waiting drains exit events under, so
         --  an early exit event cannot be missed.
         Label := Unsigned_32 (CuBit.Kernel_Calls.Call
           (Call_Endpoint, Launch_Handle,
            Unsigned_64 (To_Integer (M'Address)),
            Unsigned_64 (To_Integer (Raw_List'Address)), CuBit.Kernel_ABI.Forever) and 16#FFFF_FFFF#);
         --  Bind the reply identity to one pid_t until wait consumes it.
         if Label = Reply_OK
           and then PIDs.Is_Process (PIDs.From_Word (M.Words (0)))
         then
            declare
               Assigned : PIDs.POSIX_PID;
               Child : constant PIDs.Process_ID := PIDs.From_Word (M.Words (0));
               Child_H : constant Unsigned_64 :=
                 (if Header (Capability_ABI.Received_Count) >= 1 then Received_Words (1) else 0);
            begin
               CuBit.Child_Table.Started (Children, Child, Fallback, Assigned);
               Handle_Count := Handle_Count + 1;
               Handles (Handle_Count) :=
                 (Child, Assigned, Child_H, Launched = System.Null_Address);
               if Use_Outlets then
                  CO.Started (Slot, Assigned);
               end if;
               if Result /= System.Null_Address then
                  declare
                     PID : int with Import, Address => Result;
                  begin
                     PID := Assigned;
                  end;
               end if;
               if Launched /= System.Null_Address then
                  declare
                     Out_Child : Launched_Child with Import, Address => Launched;
                  begin
                     Out_Child := (Identity => M.Words (0),
                                   Handle   => Child_H,
                                   Rights   => M.Words (1));
                  end;
               end if;
            end;
            return 0;
         elsif Label = Reply_Error then
            if Use_Outlets then
               CO.Abandon (Slot);
            end if;
            return Launch_Error (M.Words (0));
         else
            if Use_Outlets then
               CO.Abandon (Slot);
            end if;
            return EPERM;
         end if;
      end;
   end Spawn_Locked;

   --  posix_spawn, with the places Spawn_Locked describes.
   function Spawn_Common
     (Result : System.Address; Path : System.Address;
      File_Actions : System.Address;
      Arguments, Environment : System.Address;
      Explicit : Boolean; Delegated : LG.Bytes) return int;

   function Spawn_Common
     (Result : System.Address; Path : System.Address;
      File_Actions : System.Address;
      Arguments, Environment : System.Address;
      Explicit : Boolean; Delegated : LG.Bytes) return int
   is
      Start : constant System.Address := Path;
      Length : Natural;
      Error : int;
      On_System : constant String := PN.System_Volume & PN.Separator;
      --  The child's working directory, from addchdir file actions.
      Directory : PN.Name := [others => ' '];
      Directory_Length : PN.Name_Length := 0;
   begin
      if File_Actions /= System.Null_Address then
         declare
            Actions : constant System.Address
            with Import,
                 Address => File_Actions + File_Actions_Pointer_Offset;
            Action : System.Address := Actions;
         begin
            --  Newest first: apply them from the oldest, each relative to
            --  the directory before it.
            while Action /= System.Null_Address loop
               declare
                  Next : constant System.Address
                  with Import, Address => Action + Fdop_Next_Offset;
               begin
                  exit when Next = System.Null_Address;
                  Action := Next;
               end;
            end loop;
            while Action /= System.Null_Address loop
               declare
                  Command : constant int
                  with Import, Address => Action + Fdop_Command_Offset;
                  Previous : constant System.Address
                  with Import, Address => Action + Fdop_Prev_Offset;
                  Path_Length : constant Natural :=
                    C_Length (Action + Fdop_Path_Offset, PN.Maximum_Path_Bytes);
                  Base : PN.Name;
                  Base_Length : PN.Name_Length := 0;
                  Status : PN.Resolution := PN.Resolved;
               begin
                  if Command /= FDOP_CHDIR then
                     return ENOTSUP;
                  elsif Path_Length = 0 then
                     return ENOENT;
                  elsif Path_Length > PN.Maximum_Path_Bytes then
                     return ENAMETOOLONG;
                  end if;
                  if Directory_Length > 0 then
                     Base (1 .. Directory_Length) := Directory (1 .. Directory_Length);
                     Base_Length := Directory_Length;
                  else
                     declare
                        Own : String (1 .. Working_Directory_Bytes);
                        Chosen : aliased int := 0;
                        Bytes : constant size_t :=
                          Working_Directory (Own'Address, Chosen'Access);
                     begin
                        if Chosen /= 0 and then Bytes in 1 .. size_t (PN.Maximum_Name_Bytes) then
                           Base_Length := Natural (Bytes);
                           Base (1 .. Base_Length) := Own (1 .. Base_Length);
                        else
                           Base_Length := On_System'Length;
                           Base (1 .. Base_Length) := On_System;
                        end if;
                     end;
                  end if;
                  declare
                     Text : constant String (1 .. Path_Length)
                     with Import, Address => Action + Fdop_Path_Offset;
                  begin
                     PN.Resolve (Base (1 .. Base_Length), Text, PN.Maximum_Name_Bytes,
                                 Directory, Directory_Length, Status);
                  end;
                  case Status is
                     when PN.Resolved => null;
                     when PN.Empty_Path => return ENOENT;
                     when PN.Too_Long => return ENAMETOOLONG;
                     when PN.Invalid_Base => return EINVAL;
                  end case;
                  Action := Previous;
               end;
            end loop;
         end;
      end if;
      if Path = System.Null_Address then
         return ENOENT;
      end if;
      Length := C_Length (Start, PN.Maximum_Path_Bytes);
      if Length = 0 then
         return ENOENT;
      elsif Length > PN.Maximum_Path_Bytes then
         return ENAMETOOLONG;
      end if;
      declare
         Text : constant String (1 .. Length) with Import, Address => Start;
         Resolved : PN.Name;
         Resolved_Length : PN.Name_Length := 0;
         Status : PN.Resolution := PN.Resolved;
         First : Positive := 1;
      begin
         if (for some C of Text => C = PN.Separator) then
            declare
               Directory : String (1 .. Working_Directory_Bytes);
               Chosen : aliased int := 0;
               Bytes : constant size_t :=
                 Working_Directory (Directory'Address, Chosen'Access);
            begin
               if Chosen /= 0 and then Bytes in 1 .. Directory'Length then
                  PN.Resolve (Directory (1 .. Natural (Bytes)), Text,
                              PN.Maximum_Name_Bytes, Resolved, Resolved_Length,
                              Status);
               else
                  PN.Resolve (On_System, Text, PN.Maximum_Name_Bytes,
                              Resolved, Resolved_Length, Status);
               end if;
            end;
            case Status is
               when PN.Resolved => null;
               when PN.Empty_Path => return ENOENT;
               when PN.Too_Long => return ENAMETOOLONG;
               when PN.Invalid_Base => return EINVAL;
            end case;
            if Resolved_Length > On_System'Length
              and then Resolved (1 .. On_System'Length) = On_System
            then
               First := On_System'Length + 1;
            end if;
         else
            Resolved (1 .. Length) := Text;
            Resolved_Length := Length;
         end if;
         if Resolved_Length - First + 1 > LA.Maximum_Name_Bytes then
            return ENAMETOOLONG;
         end if;
         Lock (Child_Lock'Access);
         Error := Spawn_Locked
           (Result, Resolved (First .. Resolved_Length), Arguments, Environment,
            Directory (1 .. Directory_Length), Explicit, Delegated);
         Unlock (Child_Lock'Access);
      end;
      return Error;
   end Spawn_Common;

   function Spawn
     (Result : System.Address; Path : System.Address;
      File_Actions : System.Address; Attributes : System.Address;
      Arguments, Environment : System.Address) return int
   is
      pragma Unreferenced (Attributes);  --  no signals, groups or classes
      None : constant LG.Bytes (1 .. 0) := [others => 0];
   begin
      return Spawn_Common (Result, Path, File_Actions, Arguments, Environment,
                           Explicit => False, Delegated => None);
   end Spawn;

   function Spawn_With_Places
     (Result : System.Address; Path : System.Address;
      File_Actions : System.Address; Attributes : System.Address;
      Arguments, Environment : System.Address;
      Places_Region : System.Address; Places_Bytes : size_t) return int
   is
      pragma Unreferenced (Attributes);  --  no signals, groups or classes
   begin
      if Places_Bytes > size_t (LG.Maximum_Bytes)
        or else (Places_Bytes > 0 and then Places_Region = System.Null_Address)
      then
         return EINVAL;
      end if;
      declare
         Region : constant LG.Bytes (1 .. Natural (Places_Bytes))
         with Import, Address => Places_Region;
         Copy : constant LG.Bytes (1 .. Natural (Places_Bytes)) := Region;
      begin
         --  procmgr validates the region as well, and refuses an entry
         --  this program does not hold.
         if Copy'Length > 0 and then not LG.Valid (Copy) then
            return EINVAL;
         end if;
         return Spawn_Common (Result, Path, File_Actions, Arguments, Environment,
                              Explicit => True, Delegated => Copy);
      end;
   end Spawn_With_Places;

   function Spawn_By_Search
     (Result : System.Address; Path : System.Address;
      File_Actions : System.Address; Attributes : System.Address;
      Arguments, Environment : System.Address) return int
   is (Spawn (Result, Path, File_Actions, Attributes, Arguments,
                    Environment));

   function Launch_Program
     (Program : System.Address; Arguments : System.Address;
      Places_Region : System.Address; Places_Bytes : size_t;
      Parameters : System.Address; Parameters_Bytes : size_t;
      Launched : System.Address) return int
   is
      Name_Len : Natural;
      Error : int;
   begin
      if Program = System.Null_Address or else Launched = System.Null_Address then
         return EINVAL;
      elsif Places_Bytes > size_t (LG.Maximum_Bytes)
        or else (Places_Bytes > 0 and then Places_Region = System.Null_Address)
        or else Parameters_Bytes > size_t (Maximum_Parameter_Bytes)
        or else (Parameters_Bytes > 0 and then Parameters = System.Null_Address)
      then
         return EINVAL;
      end if;
      Name_Len := C_Length (Program, LA.Maximum_Name_Bytes);
      if Name_Len = 0 then
         return ENOENT;
      elsif Name_Len > LA.Maximum_Name_Bytes then
         return ENAMETOOLONG;
      end if;
      declare
         Name : constant String (1 .. Name_Len) with Import, Address => Program;
         Places_Data : constant LG.Bytes (1 .. Natural (Places_Bytes))
           with Import, Address => Places_Region;
         Places_Copy : constant LG.Bytes (1 .. Natural (Places_Bytes)) :=
           (if Places_Bytes > 0 then Places_Data else [1 .. 0 => 0]);
         Param_Data : constant String (1 .. Natural (Parameters_Bytes))
           with Import, Address => Parameters;
         Param_Copy : constant String (1 .. Natural (Parameters_Bytes)) :=
           (if Parameters_Bytes > 0 then Param_Data else "");
      begin
         if Places_Copy'Length > 0 and then not LG.Valid (Places_Copy) then
            return EINVAL;
         end if;
         Lock (Child_Lock'Access);
         Error := Spawn_Locked
           (Result => System.Null_Address, Name => Name,
            Arguments => Arguments, Environment => System.Null_Address,
            Directory => "", Explicit => True, Delegated => Places_Copy,
            Parameters => Param_Copy, Use_Outlets => False, Launched => Launched);
         Unlock (Child_Lock'Access);
         return Error;
      end;
   end Launch_Program;

   function Control_Child (Handle : Unsigned_64; Request : Unsigned_64) return int is
      package LH renames CuBit.Launch_Handles;
      M : aliased Message :=
        (Label => LH.Label_Of (LH.Control_Op),
         Length => LH.Request_Words (LH.Control_Op),
         Words => [Request, 0, 0, 0], others => <>);
      Tag : Unsigned_64;
   begin
      if Handle = 0 then
         return EPERM;
      end if;
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Handle, Unsigned_64 (To_Integer (M'Address)), 0,
         CuBit.Published_Clock.Microseconds_Now + 2_000_000);
      if (Tag and 16#FFFF_FFFF#) = Unsigned_64 (Reply_OK)
        and then M.Words (0) = LH.Outcome_Word (LH.Done)
      then
         return 0;
      end if;
      return EPERM;
   end Control_Child;

   procedure Drain_Events;

   function Signal_Child (Target : int; Signal : int) return int is
      Handle : Unsigned_64 := 0;
      Found : Boolean := False;
      Running : Boolean := False;
   begin
      if Target <= 0 then
         return ESRCH;
      end if;
      Lock (Child_Lock'Access);
      Drain_Events;
      Running := CuBit.Child_Table.Has_Child (Children, Target);
      if Running then
         for K in 1 .. Handle_Count loop
            if Handles (K).PID = Target then
               Handle := Handles (K).Handle;
               Found := True;
               exit;
            end if;
         end loop;
      end if;
      Unlock (Child_Lock'Access);
      if not Running then
         return ESRCH;
      end if;
      case Signal is
         when 0 => return 0;
         when SIGKILL =>
            return (if Found then Control_Child (Handle, End_Now) else EPERM);
         when SIGTERM | SIGINT =>
            return (if Found then Control_Child (Handle, Ask_Stop) else EPERM);
         when others => return EINVAL;
      end case;
   end Signal_Child;

   --  Exits other threads received (Note_Event), until a waiter moves them
   --  into Children. Under Exit_Lock only, which nests inside Child_Lock.
   --  The dispatcher may receive every outstanding exit before a waiter
   --  next drains events. Reserve enough room for that entire burst.
   Pending_Capacity : constant := CuBit.Child_Table.Capacity;
   Exit_Lock : aliased Lock_Word := 0;
   Pending : array (1 .. Pending_Capacity) of CuBit.Child_Exits.Report;
   pragma Suppress_Initialization (Pending);
   Pending_Count : Natural := 0;
   Pending_Lost : Natural := 0;

   --  musl's _Exit: the process ends now, without atexit handlers or
   --  flushing (a signal's default action).
   procedure Quick_Exit (Status : int)
   with Import, Convention => C, External_Name => "_Exit", No_Return;

   --  A control message's default action (see Note_Event's description).
   procedure Take_Control (M : CuBit.Kernel_ABI.Message);
   procedure Take_Control (M : CuBit.Kernel_ABI.Message) is
      use type CuBit.Control_Events.Event_Kind;
      Event : constant CuBit.Control_Events.Event :=
        CuBit.Control_Events.Decode (M.Label, M.Length, M.Words (0), M.Words (1), M.Words (2));
   begin
      if Event.Kind = CuBit.Control_Events.Control then
         case Event.Control is
            when CuBit.Control_Events.Stop => Quick_Exit (Signal_Exit_Base + SIGTERM);
            when CuBit.Control_Events.Interrupt => Quick_Exit (Signal_Exit_Base + SIGINT);
            when CuBit.Control_Events.Reload => null;
         end case;
      end if;
   end Take_Control;

   procedure Note_Event (Item : System.Address) is
      M : constant CuBit.Kernel_ABI.Message with Import, Address => Item;
   begin
      Take_Control (M);
      --  The kernel's exit event, or procmgr's notice for a child launched
      --  into the session (procmgr is its kernel parent; CAP-012).
      if CuBit.Child_Exits.Is_Exit
           (M.Label, M.Length, M.Authority, M.Words (0), M.Words (1), M.Words (2))
      then
         Lock (Exit_Lock'Access);
         if Pending_Count < Pending_Capacity then
            Pending_Count := Pending_Count + 1;
            Pending (Pending_Count) := CuBit.Child_Exits.Decode
              (M.Words (0), M.Words (1), M.Words (2));
         else
            Pending_Lost := Pending_Lost + 1;
         end if;
         Unlock (Exit_Lock'Access);
      end if;
   end Note_Event;

   --  Move every queued exit event of our children into Children, and take
   --  control messages (Note_Event). Other events are dropped: nothing else
   --  in the libc consumes events. Child_Lock is held.
   procedure Drain_Events is
      M        : aliased Message;
      Self_P   : constant Unsigned_64 :=
        CuBit.Libc_Startup.Granted ("self-process", CuBit.Startup_Tables.Process);
      PM_Ep    : constant Unsigned_64 := Launch_Handle;
      Status   : Unsigned_64;
   begin
      Lock (Exit_Lock'Access);
      for K in 1 .. Pending_Count loop
         CuBit.Child_Table.Exited (Children, Pending (K));
      end loop;
      Pending_Count := 0;
      Unlock (Exit_Lock'Access);
      --  IPC revision 2, E3: drain controls and kernel exit/fault reports via
      --  CAP_PROCESS Calls on self-process.
      if Self_P /= 0 then
         loop
            M := (others => <>);
            M.Label := Unsigned_32 (Process_Event_ABI.Take_Control_Label);
            M.Length := 0;
            Status := CuBit.Kernel_Calls.Call
              (Call_Endpoint, Self_P, Unsigned_64 (To_Integer (M'Address)),
               0, Unsigned_64'Last);
            exit when Status = 0 or else Status = Unsigned_64'Last
              or else M.Length /= 4 or else M.Words (0) /= 1;
            M.Label := CuBit.Control_Events.Control_Label;
            M.Length := CuBit.Control_Events.Control_Words;
            M.Words (0) := M.Words (1);
            M.Words (1) := M.Words (2);
            Take_Control (M);
         end loop;
         loop
            M := (others => <>);
            M.Label := Unsigned_32 (Process_Event_ABI.Take_Next_Report_Label);
            M.Length := 0;
            Status := CuBit.Kernel_Calls.Call
              (Call_Endpoint, Self_P, Unsigned_64 (To_Integer (M'Address)),
               0, Unsigned_64'Last);
            exit when Status = 0 or else Status = Unsigned_64'Last
              or else M.Label = 0 or else M.Length = 0;
            if CuBit.Child_Exits.Is_Exit
                 (M.Label, M.Length, M.Authority, M.Words (0), M.Words (1), M.Words (2))
            then
               CuBit.Child_Table.Exited
                 (Children, CuBit.Child_Exits.Decode
                    (M.Words (0), M.Words (1), M.Words (2)));
            end if;
         end loop;
      end if;
      --  IPC revision 2, E4: drain session-child exit notices from procmgr.
      if PM_Ep /= 0 then
         loop
            M := (others => <>);
            M.Label := CuBit.Launch_Handles.Take_Exit_Notice_Op;
            M.Length := 0;
            Status := CuBit.Kernel_Calls.Call
              (Call_Endpoint, PM_Ep, Unsigned_64 (To_Integer (M'Address)),
               0, Unsigned_64'Last);
            exit when Status = 0 or else Status = Unsigned_64'Last
              or else M.Label /= Reply_OK or else M.Words (0) /= 1;
            if CuBit.Child_Exits.Is_Exit
                 (CuBit.Launch_Handles.Exit_Notice_Label, 3,
                  CuBit.Launch_Handles.Notice_Tag,
                  M.Words (1), M.Words (2), M.Words (3))
            then
               CuBit.Child_Table.Exited
                 (Children, CuBit.Child_Exits.Decode
                    (M.Words (1), M.Words (2), M.Words (3)));
            end if;
         end loop;
      end if;
   end Drain_Events;

   function Wait_Core
     (Requested : int; Identity : Unsigned_64; Status : System.Address; Options : int;
      Usage : System.Address) return int;
   function Wait_Core
     (Requested : int; Identity : Unsigned_64; Status : System.Address; Options : int;
      Usage : System.Address) return int
   is
      Known_Options : constant int := WNOHANG + WUNTRACED + WCONTINUED;
      Pinned : Unsigned_64 := Identity;
      Process : int;
      Found : int;
      Found_Status : CuBit.Child_Table.Wait_Status;
      Waiting, Ready : Boolean;
      Ignore : Unsigned_64;
   begin
      if (Interfaces.C.unsigned (Options)
          and not Interfaces.C.unsigned (Known_Options)) /= 0
      then
         Set_Errno (EINVAL);
         return -1;
      end if;
      if Usage /= System.Null_Address then
         declare
            Bytes : Storage_Array (1 .. Rusage_Bytes)
            with Import, Address => Usage;
         begin
            Bytes := [others => 0];      --  resource usage is not tracked
         end;
      end if;
      loop
         Lock (Child_Lock'Access);
         Drain_Events;
         CO.Forward_All;
         --  Re-resolve on every wake under the same lock as Take. A
         --  competing wait may already have freed and reused the pid_t.
         if Requested > 0 and then Pinned = 0 then
            for K in 1 .. Handle_Count loop
               if Handles (K).PID = Requested then
                  Pinned := PIDs.To_Word (Handles (K).Process);
                  exit;
               end if;
            end loop;
         end if;
         Process := (if Pinned = 0 then Requested else Lookup_PID (Pinned));
         if Pinned /= 0 and then Process = 0 then
            Unlock (Child_Lock'Access);
            Set_Errno (ECHILD);
            return -1;
         end if;
         CuBit.Child_Table.Take (Children, Process, Found, Found_Status);
         if Found /= 0 then
            CO.Ended (Found);
            Forget_Handle (Found);
         end if;
         Waiting := CuBit.Child_Table.Has_Child (Children, Process);
         Unlock (Child_Lock'Access);
         if Found /= 0 then
            if Status /= System.Null_Address then
               declare
                  Result : int with Import, Address => Status;
               begin
                  Result := Found_Status;
               end;
            end if;
            return Found;
         elsif not Waiting then
            Set_Errno (ECHILD);
            return -1;
         elsif (Interfaces.C.unsigned (Options)
                and Interfaces.C.unsigned (WNOHANG)) /= 0
         then
            return 0;
         end if;
         --  Woken by any traffic, not only events: when no exit event
         --  came, pause briefly rather than spin on someone else's.
         --  While children's diagnostics are watched, wake to copy them; and
         --  while the stream dispatcher runs, an exit it receives wakes no
         --  one (Note_Event), so look again soon.
         Ignore := CuBit.Kernel_Calls.Call
           (CuBit.Kernel_ABI.Wait_One, Notification_ABI.Endpoint_Activity, 0, 0,
            CuBit.Published_Clock.Microseconds_Now + Forward_Pause_Microseconds);
         Lock (Child_Lock'Access);
         Drain_Events;
         Ready := Children.Ended_Count > 0;
         Unlock (Child_Lock'Access);
         if not Ready then
            Ignore := CuBit.Kernel_Calls.Call
              (CuBit.Kernel_ABI.Wait_One, Notification_ABI.Timer, 0, 0,
               CuBit.Published_Clock.Microseconds_Now
               + Idle_Pause_Microseconds);
         end if;
      end loop;
   end Wait_Core;

   function Wait_With_Usage
     (Process : int; Status : System.Address; Options : int;
      Usage : System.Address) return int is
     (Wait_Core (Process, 0, Status, Options, Usage));

   function Wait_Identity
     (Identity : Unsigned_64; Status : System.Address; Options : int) return int is
     (if Identity = 0 then -1
      else Wait_Core (0, Identity, Status, Options, System.Null_Address));

   function Wait_For_Child (Process : int; Status : System.Address; Options : int)
     return int is (Wait_With_Usage (Process, Status, Options, System.Null_Address));

   function Run_Command (Command : System.Address) return int is
   begin
      --  POSIX: Run_Command(NULL) asks whether a command processor exists.
      if Command = System.Null_Address then
         return 0;
      end if;
      Set_Errno (ENOSYS);
      return -1;
   end Run_Command;

   function Open_Command_Pipe (Command, Mode : System.Address) return System.Address is
      pragma Unreferenced (Command, Mode);
   begin
      Set_Errno (ENOSYS);                --  there is no shell
      return System.Null_Address;
   end Open_Command_Pipe;

   --  ABI-002: the program's log channel (CuBit.Libc_Log), never the
   --  kernel console.
   procedure Debug_Write
     (Text : System.Address; Length : Interfaces.C.size_t)
   is
   begin
      CuBit.Libc_Log.Write_Console (Text, Length);
   end Debug_Write;

   function Owned_Discard (Address, Bytes : Unsigned_64) return Unsigned_64 is
     (CuBit.Kernel_Calls.Call (Change_Owned_Range, Address, Bytes,
                               Owned_Range_Operation'Pos (Discard)));

end CuBit.Libc_Process;
