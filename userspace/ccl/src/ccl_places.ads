with Interfaces;
with CCL.Interfaces.Files;

--  The process's own places (docs/ccl-places.md), one body per platform:
--  native/ reads the CuBit filesystem service; the Linux preview's host/
--  reads the host's files.
package CCL_Places is
   package Files renames CCL.Interfaces.Files;

   type Listed is record
      Name : String (1 .. Files.MAXIMUM_NAME) := [others => ' '];
      Name_Length : Natural range 0 .. Files.MAXIMUM_NAME := 0;
      Kind : Files.File_Kind := Files.Other;
      Size, Modified_Ms : Interfaces.Unsigned_64 := 0;
      Mode, Links : Natural := 0;
   end record;
   subtype Listed_Count is Natural range 0 .. Files.MAXIMUM_LISTED;
   type Listing is array (1 .. Files.MAXIMUM_LISTED) of Listed;
   type Result_Kind is (Listed_All, Not_Found, Access_Denied, Unavailable, Failed);

   MAXIMUM_PLACES : constant := 64;
   type Granted_Place is record
      Path        : String (1 .. Files.MAXIMUM_PATH) := [others => ' '];
      Path_Length : Natural range 0 .. Files.MAXIMUM_PATH := 0;
      Readable    : Boolean := False;
      Writable    : Boolean := False;
   end record;
   subtype Place_Count is Natural range 0 .. MAXIMUM_PLACES;
   type Place_List is array (1 .. MAXIMUM_PLACES) of Granted_Place;

   --  The process's workspace root ("" when it has none).
   function Home return String;
   --  Canonical physical volume backing "@system" (e.g. "@nvme:0", or "" if unknown).
   function System_Volume return String;
   --  Accessible filesystem places granted to this process (Process_Scope ∩ Zone_Ceiling).
   procedure List_Places (Items : out Place_List; Count : out Place_Count; Result : out Result_Kind);
   --  The directory at Path (a place's root and path, joined by "/"): the
   --  first Count entries; Total counts all of them.
   procedure List
     (Path : String; Entries : out Listing; Count : out Listed_Count;
      Total : out Natural; Result : out Result_Kind);

   --  Files (fs.read; an agent session's record, AGENT-002). Result is
   --  Listed_All when the operation succeeded.
   --  The bytes of the file at Path from Offset, up to Into'Length (Last <
   --  Into'First: none, the file ends there).
   procedure Read_At
     (Path : String; Offset : Natural; Into : out String; Last : out Natural; Result : out Result_Kind);
   --  A new, empty file at Path; one that exists already is left as it is
   --  (Result Listed_All either way).
   procedure Create (Path : String; Result : out Result_Kind);
   --  Text written into the file at Path from Offset.
   procedure Write_At (Path : String; Offset : Natural; Text : String; Result : out Result_Kind);

   --  Eject (FS-034, CuBit.Volume_Ejection): the removable volume Locator
   --  names ("@usb:0") made safe to pull out. Close_Open: close what other
   --  programs (and this one) still have open on it, else refuse while
   --  anything is open (Open says how many).
   type Eject_Outcome is
     (Safe_To_Remove, Open_Handles, Not_Removable, Not_Attached, Flush_Failed, Access_Denied,
      Service_Unavailable);
   procedure Eject
     (Locator : String; Close_Open : Boolean; Outcome : out Eject_Outcome; Open : out Natural);

   --  Filesystem change watches over this process's single filesystem queue
   --  (CuBit.Filesystem_Queues.Queue_Watch + Event_Connector).
   procedure Watch_Directory (Path : String; Watch_ID : out Natural; OK : out Boolean);
   procedure Poll_Watch (Changed : out Boolean; Watch_ID : out Natural);
   function Namespace_Generation return Interfaces.Unsigned_32;
end CCL_Places;
