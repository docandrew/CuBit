with Interfaces;
with CuBit.QOI;
with CuBit.Volume_Ejection;
--  Reading one file of an asset package (docs/assets.md), and serialized
--  access to Desktop's single filesystem.svc request queue (also used by
--  Desktop_Icon_FS for Trust Zone Desktop folder listing, folder/file ops,
--  live mounted volume places, and safe USB ejection).
package Desktop_Asset_Files is

   --  Why a read ended. Only Complete and Refused read the whole stream the
   --  sink wanted; every other outcome means the asset is unavailable.
   type Read_Status is
     (Complete,        --  read to the end of the file
      Refused,         --  the sink stopped wanting more (it rejected the data)
      No_Asset_Root,   --  system.assets.root missing or malformed
      No_Filesystem,   --  the filesystem request queue could not be opened
      Open_Failed,     --  the file could not be opened (Open_Reply says why)
      Read_Failed,     --  a read request failed or passed the deadline
      Too_Large);      --  the file is longer than the caller's bound

   type Read_Result is record
      Status     : Read_Status := No_Asset_Root;
      Bytes      : Interfaces.Unsigned_64 := 0;  --  read before it ended
      Open_Reply : Interfaces.Unsigned_32 := 0;  --  the open's reply status
      Elapsed_Ms : Interfaces.Unsigned_64 := 0;
   end record;

   function Read_Whole (Result : Read_Result) return Boolean is
     (Result.Status in Complete | Refused);

   --  A reason for a log line, e.g. "open failed (not found)".
   function Describe (Result : Read_Result) return String;

   --  The longest asset path (root and package file) that is read.
   Maximum_Path : constant := 192;

   --  Read <root><File> (File: "<package>/<version>/<file>"). Path is the
   --  full path for logs (Path (1 .. Path_Length)), empty without a root.
   generic
      with procedure Feed (Input : CuBit.QOI.Byte_Array);
      with function Wants_More return Boolean;
   procedure Read
     (File        : String;
      Max_Bytes   : Interfaces.Unsigned_64;
      Budget_Ms   : Natural;
      Result      : out Read_Result;
      Path        : out String;
      Path_Length : out Natural)
     with Pre => Path'First = 1 and then Path'Length = Maximum_Path;

   ---------------------------------------------------------------------------
   --  Desktop Icons filesystem helpers (serialized over the same single
   --  CuBit.Filesystem_Sessions.Session).
   ---------------------------------------------------------------------------
   Max_Dir_Entries : constant := 64;
   Max_Entry_Name  : constant := 128;

   type Dir_Entry is record
      Name        : String (1 .. Max_Entry_Name) := [others => ' '];
      Name_Len    : Natural range 0 .. Max_Entry_Name := 0;
      Is_Dir      : Boolean := False;
      Size        : Interfaces.Unsigned_64 := 0;
      Modified_Ms : Interfaces.Unsigned_64 := 0;
   end record;

   type Dir_Entry_Array is array (1 .. Max_Dir_Entries) of Dir_Entry;

   procedure List_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      Entries   : out Dir_Entry_Array;
      Count     : out Natural;
      Exists    : out Boolean;
      OK        : out Boolean);

   Max_Places : constant := 16;

   type Place_Entry is record
      Prefix   : String (1 .. Max_Entry_Name) := [others => ' '];
      Len      : Natural range 0 .. Max_Entry_Name := 0;
      Writable : Boolean := False;
   end record;

   type Place_Array is array (1 .. Max_Places) of Place_Entry;

   procedure List_Places
     (Budget_Ms : Natural;
      Places    : out Place_Array;
      Count     : out Natural;
      OK        : out Boolean);

   procedure Make_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      Status    : out Interfaces.Unsigned_32);

   procedure Rename_Path
     (Old_Path  : String;
      New_Path  : String;
      Budget_Ms : Natural;
      Status    : out Interfaces.Unsigned_32);

   procedure Unlink_Path
     (File_Path : String;
      Budget_Ms : Natural;
      Status    : out Interfaces.Unsigned_32);

   procedure Remove_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      Status    : out Interfaces.Unsigned_32);

   procedure Eject_Volume
     (Locator     : String;
      Force_Close : Boolean;
      Budget_Ms   : Natural;
      Answer      : out CuBit.Volume_Ejection.Answer;
      Valid       : out Boolean;
      Status      : out Interfaces.Unsigned_32);

   --  Real-time filesystem change notification (Queue_Watch + Event_Connector)
   --  and volume namespace change detection (zero polling).
   --  Call Init_Events once on the main thread so filesystem.svc's event
   --  channel wakes the main compositor thread's kernel notification directly.
   procedure Init_Events;
   procedure Watch_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      OK        : out Boolean);
   function Has_Watch_Change return Boolean;
end Desktop_Asset_Files;
