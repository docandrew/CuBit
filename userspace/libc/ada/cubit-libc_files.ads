------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The libc's files through the filesystem service (docs/servo-port.md,
--  docs/filesystem-data-plane.md, docs/c-removal.md).
--
--  A client of filesystem.svc's typed protocol (CuBit.Filesystems) over the
--  capability in the fixed filesystem slot. The service checks every name
--  against the program's filesystem scopes; this library adds no authority
--  and no policy of its own.
--
--  Names are resolved by CuBit.Path_Names, relative ones from the working
--  directory kept here. Open, positioned read and write, flush, close and
--  the namespace operations go through the request queue lent to the
--  service once (CuBit.Filesystem_Queues), on the proved client of
--  CuBit.Submission_Queues; without a queue, messages through one bounce
--  buffer. Pages are cached while the service delegates reads to a handle
--  (CuBit.Libc_File_Cache), writes are buffered under a write delegation
--  (CuBit.Libc_Dirty_Map), and closed handles are parked for a reopen
--  (CuBit.Libc_Park_Table).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Interfaces.C;
with System;

package CuBit.Libc_Files is

   subtype int is Interfaces.C.int;
   subtype long is Interfaces.C.long;
   subtype size_t is Interfaces.C.size_t;

   function Resolve (Path, Result : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_resolve";
   function Change_Directory (Path : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_chdir";
   procedure Working_Directory_Start (Name : System.Address)
   with Export, Convention => C, External_Name => "__cubit_cwd_start";
   function Working_Directory_Name (Result, Chosen : System.Address) return size_t
   with Export, Convention => C, External_Name => "__cubit_cwd_name";
   function Get_Working_Directory (Buffer : System.Address; Size : size_t) return long
   with Export, Convention => C, External_Name => "__cubit_getcwd";

   function Open (Path : System.Address; Directory : int; Options : Unsigned_64;
                  Handle, Size : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_file_open";
   procedure Close (Handle : Unsigned_64; Directory : int)
   with Export, Convention => C, External_Name => "__cubit_file_close";
   function Read_At (Handle : Unsigned_64; Buffer : System.Address; Count : size_t;
                     Offset : Unsigned_64) return long
   with Export, Convention => C, External_Name => "__cubit_file_read_at";
   function Write_At (Handle : Unsigned_64; Buffer : System.Address; Count : size_t;
                      Offset : Unsigned_64) return long
   with Export, Convention => C, External_Name => "__cubit_file_write_at";
   function Flush (Handle : Unsigned_64) return long
   with Export, Convention => C, External_Name => "__cubit_file_flush";
   --  An advisory lock (flock) on the handle's file: Options are
   --  CuBit.Filesystem_Queues' Lock_Shared or Lock_Exclusive, plus
   --  Lock_Wait to wait until Deadline (absolute ms; Forever spelled out).
   --  0, or -EAGAIN (held elsewhere, no wait), -ETIMEDOUT (the deadline
   --  came first), -EINTR (the handle unlocked or closed meanwhile).
   function Lock_File (Handle : Unsigned_64; Options : Unsigned_32; Deadline : Unsigned_64)
     return long
   with Export, Convention => C, External_Name => "__cubit_file_lock";
   function Unlock_File (Handle : Unsigned_64) return long
   with Export, Convention => C, External_Name => "__cubit_file_unlock";
   --  FS-036 POSIX advisory byte-range locks (fcntl F_SETLK/F_SETLKW/F_GETLK).
   function Byte_Lock
     (Handle : Unsigned_64; Options : Unsigned_32; Start, Length, Deadline : Unsigned_64)
     return long
   with Export, Convention => C, External_Name => "__cubit_file_byte_lock";
   function Byte_Get_Lock
     (Handle : Unsigned_64; Options : Unsigned_32; Start, Length : Unsigned_64;
      Info : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_file_byte_get_lock";
   --  Volume statistics (Queue_Describe_Volume -> Linux x86-64 struct statfs).
   function Path_Statfs (Path : System.Address; Buffer : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_path_statfs";
   function Handle_Statfs (Handle : Unsigned_64; Buffer : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_handle_statfs";
   function Describe (Handle : Unsigned_64; Inspection : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_file_describe";
   function Resize (Handle : Unsigned_64; Size : Unsigned_64) return long
   with Export, Convention => C, External_Name => "__cubit_file_resize";
   function Path_Access (Path, Directory, May_Write, Inspection, Described :
                           System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_path_access";
   function Path_Remove (Path : System.Address; Kind : int) return long
   with Export, Convention => C, External_Name => "__cubit_path_remove";
   function Path_Mkdir (Path : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_path_mkdir";
   function Path_Rename (From, To : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_path_rename";
   function Directory_Read_Page (Handle : Unsigned_64; Page : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_dir_read_page";
   --  Eject (FS-034, CuBit.Volume_Ejection): the removable volume Locator
   --  names ("@usb:0"); Close_Open /= 0 closes handles still open on it.
   --  The outcome's code (1: safe to remove), Open the open-handle count
   --  of a refusal; or -errno when the request itself failed.
   function Volume_Eject (Locator : System.Address; Close_Open : int; Open : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_volume_eject";

   --  The filesystem service's access profile for this process
   --  (FQ.Queue_List_Scopes): every scope it enforces, the manifest's and
   --  the delegated ones, as CuBit.File_Access wire entries into Target
   --  (File_Access.Maximum_Entries of them fit), Count of them. 0, or
   --  -ENOSYS (no queue: no filesystem endpoint, or the service refused
   --  it), -EPROTO (an answer of more entries than fit), -errno (refused).
   function List_Scopes (Target : System.Address; Count : out Natural) return long;

end CuBit.Libc_Files;
