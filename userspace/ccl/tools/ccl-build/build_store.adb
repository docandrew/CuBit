with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Hashed_Sets;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;
with Ada.Text_IO;
with Ada.Streams.Stream_IO;
with GNAT.Directory_Operations;
with GNAT.OS_Lib;
with Interfaces.C;
with Build_Encoding;
with Build_Timing;
with Storehouse.Hashing;
with Storehouse.Hex;
with Storehouse.Paths;

package body Build_Store is
   use Ada.Strings.Unbounded;
   use type Interfaces.Unsigned_64;

   Tree_Tag : constant String := "cubit.tree";
   Tree_Version : constant := 1;
   --  Kinds in a tree listing.
   type Member_Kind is (Member_File, Member_Executable, Member_Link, Member_Directory);

   Read_Piece_Bytes : constant := 1_048_576;
   Work_Counter : Natural := 0;

   package Name_Sorting is new Name_Vectors.Generic_Sorting;

   function "/" (Directory, Name : String) return String is (Directory & "/" & Name);

   --  The store's directories.
   Actions_Directory : constant String := "actions";
   Imports_Directory : constant String := "imports";
   Roots_Directory : constant String := "roots";
   Checkouts_Directory : constant String := "checkouts";      --  in roots/
   Profiles_Directory : constant String := "profiles";
   Damaged_Directory : constant String := "damaged";
   Locks_Directory : constant String := "locks";
   Work_Directory : constant String := "work";

   --  roots/checkouts/<key>/checkout: the checkout's absolute path.
   Checkout_Record : constant String := "checkout";
   --  locks/collection: shared by every user of the store, exclusive for
   --  garbage collection.
   Collection_Lock : constant String := "collection";

   Step_Prefix : constant String := "step-";
   Owner_Suffix : constant String := ".owner";
   --  The second line of a claim written by a ccl-build that holds the
   --  step's lock. Claims (work/step-<shape>.owner, the owner's process on
   --  the first line) are kept for older ccl-builds sharing the store,
   --  which have no locks: they keep a step directory whose claim names a
   --  live process. A claim with this line is stale whenever its lock is
   --  free, whatever process now has its number.
   Locked_Claim : constant String := "locked";

   --  This process's uses of stores: the collection lock is taken once
   --  per store and held until the process exits.
   type Session is record
      Root : Unbounded_String;
      Role : Store_Role;
      Collection : Build_Platform.Lock;
   end record;
   package Session_Vectors is new Ada.Containers.Vectors (Positive, Session);
   Sessions : Session_Vectors.Vector;

   --  Entries this process found intact ("<kind directory>/<identity>").
   package Name_Sets is new Ada.Containers.Indefinite_Hashed_Sets (String, Ada.Strings.Hash, "=");
   Verified : Name_Sets.Set;

   package Read_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);
   Read_Names : Read_Sets.Set;

   procedure Note_Read (Name : String) is
   begin
      Read_Names.Include (Name);
   end Note_Read;

   function Reads return Name_Vectors.Vector is
      Result : Name_Vectors.Vector;
   begin
      for Name of Read_Names loop
         Result.Append (Name);
      end loop;
      return Result;
   end Reads;

   --  The step locks this process holds, by shape.
   package Claim_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (String, Build_Platform.Lock, Ada.Strings.Hash, "=", Build_Platform."=");
   Claims : Claim_Maps.Map;

   function Image (N : Integer) return String is
     (Ada.Strings.Fixed.Trim (Integer'Image (N), Ada.Strings.Left));

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);
   function Ends_With (S, Suffix : String) return Boolean is
     (S'Length >= Suffix'Length and then S (S'Last - Suffix'Length + 1 .. S'Last) = Suffix);

   --  A claim's owner, and whether a ccl-build with locks wrote it; owner
   --  zero if unreadable.
   procedure Read_Claim (Claim : String; Owner : out Integer; Locked : out Boolean) is
      File : Ada.Text_IO.File_Type;
   begin
      Owner := 0;
      Locked := False;
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Claim);
      Owner := Integer'Value (Ada.Text_IO.Get_Line (File));
      if not Ada.Text_IO.End_Of_File (File) then
         Locked := Ada.Text_IO.Get_Line (File) = Locked_Claim;
      end if;
      Ada.Text_IO.Close (File);
   exception
      when Ada.Text_IO.Name_Error | Ada.Text_IO.End_Error | Constraint_Error =>
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
   end Read_Claim;

   --  Whether a claim was placed by a live older ccl-build (no locks).
   function Claimed_By_Older_Build (Claim : String) return Boolean is
      Owner : Integer;
      Locked : Boolean;
   begin
      Read_Claim (Claim, Owner, Locked);
      return not Locked and then Owner > 0 and then Owner /= Integer (Build_Platform.Process_Id)
        and then Build_Platform.Process_Alive (Interfaces.C.int (Owner));
   end Claimed_By_Older_Build;

   function Kind_Directory (Kind : Entry_Kind) return String is
     (case Kind is
        when Regular_File => "files",
        when Executable_File => "executables",
        when Tree => "trees");

   --  The names in a directory, sorted by bytes, without "." and "..".
   function Members (Directory : String) return Name_Vectors.Vector is
      use GNAT.Directory_Operations;
      Handle : Dir_Type;
      Buffer : String (1 .. 4096);
      Last : Natural;
      Result : Name_Vectors.Vector;
   begin
      Open (Handle, Directory);
      loop
         Read (Handle, Buffer, Last);
         exit when Last = 0;
         if Buffer (1 .. Last) /= "." and then Buffer (1 .. Last) /= ".." then
            Result.Append (Buffer (1 .. Last));
         end if;
      end loop;
      Close (Handle);
      Name_Sorting.Sort (Result);
      return Result;
   end Members;

   function Is_Directory (Name : String) return Boolean is
     (not Build_Platform.Is_Symbolic_Link (Name) and then GNAT.OS_Lib.Is_Directory (Name));

   function Is_Regular (Name : String) return Boolean is
     (not Build_Platform.Is_Symbolic_Link (Name) and then GNAT.OS_Lib.Is_Regular_File (Name));

   function Names (S : Store; Directory : String) return Name_Vectors.Vector is
     (if Is_Directory (Root (S) / Directory) then Members (Root (S) / Directory) else Name_Vectors.Empty_Vector);

   --  Reads Name in pieces, giving each to Process.
   generic
      with procedure Process (Data : Byte_Array);
   procedure Read_Pieces (Name : String);
   procedure Read_Pieces (Name : String) is
      use Ada.Streams;
      File : Stream_IO.File_Type;
      Buffer : Stream_Element_Array (1 .. Read_Piece_Bytes);
      Data : Byte_Array (1 .. Read_Piece_Bytes) with Import, Address => Buffer'Address;
      Last : Stream_Element_Offset;
   begin
      Stream_IO.Open (File, Stream_IO.In_File, Name);
      loop
         Stream_IO.Read (File, Buffer, Last);
         exit when Last < Buffer'First;
         Process (Data (1 .. Natural (Last)));
      end loop;
      Stream_IO.Close (File);
   end Read_Pieces;

   --  SIGN-001 trailer: last 16 bytes are "CUBITSIG", u32 LE envelope length,
   --  u32 LE footer version. Returns the byte length before the envelope when
   --  present, else the full file length.
   function Signed_Payload_Length
     (File : Ada.Streams.Stream_IO.File_Type) return Ada.Streams.Stream_IO.Count
   is
      package Stream_IO renames Ada.Streams.Stream_IO;
      use Ada.Streams;
      use type Stream_IO.Count;
      Footer_Len : constant Stream_IO.Count := 16;
      Size : constant Stream_IO.Count := Stream_IO.Size (File);
      Footer : Stream_Element_Array (1 .. Stream_Element_Offset (Footer_Len));
      Last : Stream_Element_Offset;
      Magic : constant String := "CUBITSIG";
      Envelope_Len : Interfaces.Unsigned_64;
   begin
      if Size < Footer_Len then
         return Size;
      end if;
      Stream_IO.Set_Index (File, Size - Footer_Len + 1);
      Stream_IO.Read (File, Footer, Last);
      if Last /= Stream_Element_Offset (Footer_Len) then
         return Size;
      end if;
      for I in Magic'Range loop
         if Footer (Stream_Element_Offset (I)) /= Character'Pos (Magic (I)) then
            return Size;
         end if;
      end loop;
      Envelope_Len :=
        Interfaces.Unsigned_64 (Footer (9))
        or Interfaces.Shift_Left (Interfaces.Unsigned_64 (Footer (10)), 8)
        or Interfaces.Shift_Left (Interfaces.Unsigned_64 (Footer (11)), 16)
        or Interfaces.Shift_Left (Interfaces.Unsigned_64 (Footer (12)), 24);
      if Envelope_Len + Interfaces.Unsigned_64 (Footer_Len) <= Interfaces.Unsigned_64 (Size) then
         return Size - Footer_Len - Stream_IO.Count (Envelope_Len);
      end if;
      return Size;
   end Signed_Payload_Length;

   function Hash_File (Name : String; Strip_Signature : Boolean := False) return Digest is
      package Stream_IO renames Ada.Streams.Stream_IO;
      use Ada.Streams;
      use type Stream_IO.Count;
      Hash : Storehouse.Hashing.Context;
      Result : Digest;
      procedure Add (Data : Byte_Array) is
      begin
         Storehouse.Hashing.Add (Hash, Data);
         Build_Timing.Count (Build_Timing.Bytes_Hashed, Data'Length);
      end Add;
      procedure Read_All is new Read_Pieces (Add);
   begin
      if not Is_Regular (Name) then
         raise Store_Error with Name & " is not a regular file";
      end if;
      Build_Timing.Count (Build_Timing.Files_Hashed);
      Note_Read (Name);
      Storehouse.Hashing.Start (Hash);
      if not Strip_Signature then
         Read_All (Name);
      else
         declare
            File : Stream_IO.File_Type;
            Limit : Stream_IO.Count;
            Remaining : Stream_IO.Count;
            Buffer : Stream_Element_Array (1 .. 65_536);
            Data : Byte_Array (1 .. Buffer'Length) with Import, Address => Buffer'Address;
            Last : Stream_Element_Offset;
         begin
            Stream_IO.Open (File, Stream_IO.In_File, Name);
            Limit := Signed_Payload_Length (File);
            Stream_IO.Set_Index (File, 1);
            Remaining := Limit;
            while Remaining > 0 loop
               declare
                  Want : constant Stream_Element_Offset :=
                    Stream_Element_Offset (Stream_IO.Count'Min (Remaining, Stream_IO.Count (Buffer'Length)));
               begin
                  Stream_IO.Read (File, Buffer (1 .. Want), Last);
                  exit when Last < Buffer'First;
                  Add (Data (1 .. Natural (Last)));
                  Remaining := Remaining - Stream_IO.Count (Last);
               end;
            end loop;
            Stream_IO.Close (File);
         end;
      end if;
      Storehouse.Hashing.Finish (Hash, Result);
      return Result;
   end Hash_File;

   function Hash_Text (Text : String) return Digest is
      Hash : Storehouse.Hashing.Context;
      Data : Byte_Array (1 .. Text'Length);
      Result : Digest;
   begin
      for I in Text'Range loop
         Data (I - Text'First + 1) := Character'Pos (Text (I));
      end loop;
      Storehouse.Hashing.Start (Hash);
      Storehouse.Hashing.Add (Hash, Data);
      Storehouse.Hashing.Finish (Hash, Result);
      return Result;
   end Hash_Text;

   function Hash_Tree
     (Name             : String;
      Absolute_Links   : Boolean := False;
      Strip_Signatures : Boolean := False) return Digest
   is
      Listed : constant Name_Vectors.Vector := Members (Name);
      W : Build_Encoding.Writer;
   begin
      Note_Read (Name);
      W.Add_Array (3);
      W.Add_Text (Tree_Tag);
      W.Add_Unsigned (Tree_Version);
      W.Add_Array (Natural (Listed.Length));
      for Member of Listed loop
         declare
            Path : constant String := Name / Member;
         begin
            W.Add_Array (3);
            W.Add_Text (Member);
            if Build_Platform.Is_Symbolic_Link (Path) then
               declare
                  Target : constant String := Build_Platform.Link_Target (Path);
               begin
                  if Target'Length = 0 or else (Target (Target'First) = '/' and then not Absolute_Links) then
                     raise Store_Error with Path & ": a tree's links must be relative";
                  end if;
                  W.Add_Unsigned (Member_Kind'Pos (Member_Link));
                  W.Add_Text (Target);
               end;
            elsif Is_Directory (Path) then
               W.Add_Unsigned (Member_Kind'Pos (Member_Directory));
               W.Add_Digest (Hash_Tree (Path, Absolute_Links, Strip_Signatures));
            elsif Is_Regular (Path) then
               W.Add_Unsigned (Member_Kind'Pos
                 (if Build_Platform.Is_Executable (Path) then Member_Executable else Member_File));
               W.Add_Digest (Hash_File (Path, Strip_Signature => Strip_Signatures));
            else
               raise Store_Error with Path & " is not a file, directory or link";
            end if;
         end;
      end loop;
      return W.Identity;
   end Hash_Tree;

   function Root (S : Store) return String is (To_String (S.Root));

   procedure Remove (Name : String) is
   begin
      if Build_Platform.Is_Symbolic_Link (Name) or else not GNAT.OS_Lib.Is_Directory (Name) then
         Build_Platform.Delete_File_If_Present (Name);
         return;
      end if;
      Build_Platform.Change_Mode (Name, Build_Platform.Writable_Directory);
      for Member of Members (Name) loop
         Remove (Name / Member);
      end loop;
      Build_Platform.Delete_Directory_If_Present (Name);
   end Remove;

   function New_Work (S : Store) return String is
      Created : Boolean;
   begin
      --  Made exclusively: a directory left by a dead process whose number
      --  this process now has is never reused.
      loop
         Work_Counter := Work_Counter + 1;
         declare
            Name : constant String := Root (S) / Work_Directory /
              (Image (Integer (Build_Platform.Process_Id)) & "-" & Image (Work_Counter));
         begin
            Build_Platform.Make_Directory_New (Name, Created);
            if Created then
               return Name;
            end if;
         end;
      end loop;
   end New_Work;

   --  Takes Name out of view with one rename into this process's work, then
   --  deletes it; absent (another process took it first) is no error.
   procedure Reap (S : Store; Name : String) is
      Work : constant String := New_Work (S);
      Moved : Boolean;
   begin
      if Is_Directory (Name) then
         --  A directory moved to another parent must be writable (its "..").
         begin
            Build_Platform.Change_Mode (Name, Build_Platform.Writable_Directory);
         exception
            when Build_Platform.Platform_Error => null;   --  gone meanwhile
         end;
      end if;
      Build_Platform.Rename_If_Present (Name, Work / "reaped", Moved);
      Remove (Work);
   end Reap;

   function Lock_Path (S : Store; Name : String) return String is (Root (S) / Locks_Directory / Name);

   --  Work left by processes that are gone (a crash) is garbage: step
   --  directories whose lock is free (or whose claim names a dead older
   --  ccl-build), and staging directories named after a dead process.
   procedure Clean_Work (S : Store) is
      Own : constant Integer := Integer (Build_Platform.Process_Id);
   begin
      for Member of Members (Root (S) / Work_Directory) loop
         if Starts_With (Member, Step_Prefix) then
            declare
               Rest : constant String := Member (Member'First + Step_Prefix'Length .. Member'Last);
               Shape : constant String :=
                 (if Ends_With (Rest, Owner_Suffix) then Rest (Rest'First .. Rest'Last - Owner_Suffix'Length)
                  else Rest);
               Claim : constant String := Root (S) / Work_Directory / (Step_Prefix & Shape & Owner_Suffix);
            begin
               if not Storehouse.Hex.Is_Name (Shape) then
                  Reap (S, Root (S) / Work_Directory / Member);
               else
                  declare
                     Held : Build_Platform.Lock :=
                       Build_Platform.Acquire (Lock_Path (S, Step_Prefix & Shape), Build_Platform.Exclusive, Wait => False);
                  begin
                     if Build_Platform.Held (Held) then
                        if not Claimed_By_Older_Build (Claim) then
                           Reap (S, Root (S) / Work_Directory / (Step_Prefix & Shape));
                           Build_Platform.Delete_File_If_Present (Claim);
                        end if;
                        Build_Platform.Release (Held, Delete => True);
                     end if;
                  end;
               end if;
            end;
         else
            declare
               Dash : constant Natural := Ada.Strings.Fixed.Index (Member, "-");
               Owner : Integer := 0;
            begin
               if Dash > Member'First then
                  Owner := Integer'Value (Member (Member'First .. Dash - 1));
               end if;
               if Owner /= Own and then (Owner <= 0 or else not Build_Platform.Process_Alive (Interfaces.C.int (Owner)))
               then
                  Reap (S, Root (S) / Work_Directory / Member);
               end if;
            exception
               when Constraint_Error =>
                  Reap (S, Root (S) / Work_Directory / Member);
            end;
         end if;
      end loop;
      --  Step locks whose holder is gone: a holder that died after removing
      --  its step directory but before deleting its lock file.
      for Member of Members (Root (S) / Locks_Directory) loop
         if Starts_With (Member, Step_Prefix) then
            declare
               Held : Build_Platform.Lock :=
                 Build_Platform.Acquire (Lock_Path (S, Member), Build_Platform.Exclusive, Wait => False);
            begin
               if Build_Platform.Held (Held) then
                  if not Ada.Directories.Exists (Root (S) / Work_Directory / Member) then
                     Build_Platform.Release (Held, Delete => True);
                  else
                     Build_Platform.Release (Held, Delete => False);
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Clean_Work;

   function Open (Given_Root : String; Role : Store_Role) return Store is
      --  Steps run in their own directories, so a relative store would
      --  name the wrong files there. An absolute name is kept as given: the
      --  step directories' names reach tools' records (.ali files).
      Root : constant String :=
        (if Given_Root'Length > 0 and then Given_Root (Given_Root'First) = '/' then Given_Root
         else Ada.Directories.Full_Name (Given_Root));
      Result : constant Store := (Root => To_Unbounded_String (Root));
   begin
      for Existing of Sessions loop
         if To_String (Existing.Root) = Root then
            if Existing.Role /= Role then
               raise Store_Error with Root & " is already open for " & Existing.Role'Image;
            end if;
            Clean_Work (Result);
            return Result;
         end if;
      end loop;
      for Part in Entry_Kind loop
         Ada.Directories.Create_Path (Root / Kind_Directory (Part));
      end loop;
      Ada.Directories.Create_Path (Root / Actions_Directory);
      Ada.Directories.Create_Path (Root / Imports_Directory);
      Ada.Directories.Create_Path (Root / Roots_Directory / Checkouts_Directory);
      Ada.Directories.Create_Path (Root / Profiles_Directory);
      Ada.Directories.Create_Path (Root / Damaged_Directory);
      Ada.Directories.Create_Path (Root / Locks_Directory);
      Ada.Directories.Create_Path (Root / Work_Directory);
      declare
         Mode : constant Build_Platform.Lock_Mode :=
           (case Role is when Shared_Use => Build_Platform.Shared, when Collection => Build_Platform.Exclusive);
         Granted : Build_Platform.Lock := Build_Platform.Acquire (Lock_Path (Result, Collection_Lock), Mode, Wait => False);
      begin
         if not Build_Platform.Held (Granted) then
            Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error,
              (case Role is
                 when Shared_Use => "ccl-build: waiting for garbage collection of " & Root & " to finish",
                 when Collection => "ccl-build: waiting for the builds using " & Root & " to finish"));
            Granted := Build_Platform.Acquire (Lock_Path (Result, Collection_Lock), Mode, Wait => True);
         end if;
         Sessions.Append (Session'(To_Unbounded_String (Root), Role, Granted));
      end;
      Build_Platform.Mark_Alive (Root / Locks_Directory);
      Clean_Work (Result);
      return Result;
   end Open;

   function Step_Path (S : Store; Shape : String) return String is
     (Root (S) / Work_Directory / (Step_Prefix & Shape));

   function Entry_Path (S : Store; Kind : Entry_Kind; Identity : Digest) return String is
     (Root (S) / Kind_Directory (Kind) / Storehouse.Hex.Image (Identity));
   Root_Suffix : constant String := ".root";

   function Import_Record (S : Store; Identity : Digest) return String is
     (Root (S) / Imports_Directory / Storehouse.Hex.Image (Identity));

   --  The path an import record names (a tree recorded in place), or "".
   function Imported (S : Store; Identity : Digest) return String is
      File : Ada.Text_IO.File_Type;
   begin
      if not Is_Regular (Import_Record (S, Identity)) then
         return "";
      end if;
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Import_Record (S, Identity));
      declare
         Line : constant String := Ada.Text_IO.Get_Line (File);
      begin
         Ada.Text_IO.Close (File);
         return (if Is_Directory (Line) then Line else "");
      end;
   end Imported;

   function Is_Imported (S : Store; Identity : Digest) return Boolean is
     (not Is_Directory (Entry_Path (S, Tree, Identity)) and then Imported (S, Identity) /= "");

   function Path_Of (S : Store; Kind : Entry_Kind; Identity : Digest) return String is
     (if Kind = Tree and then Is_Imported (S, Identity) then Imported (S, Identity)
      else Entry_Path (S, Kind, Identity));

   function Verified_Key (Kind : Entry_Kind; Identity : Digest) return String is
     (Kind_Directory (Kind) / Storehouse.Hex.Image (Identity));

   --  Moves a damaged entry or record to damaged/, out of every lookup.
   procedure Quarantine (S : Store; Path, What, Reason : String) is
      Moved : Boolean;
      Target : constant String := Root (S) / Damaged_Directory /
        (What & "-" & Image (Integer (Build_Platform.Process_Id)) & "-" & Image (Work_Counter + 1));
   begin
      Work_Counter := Work_Counter + 1;
      if Is_Directory (Path) then
         begin
            Build_Platform.Change_Mode (Path, Build_Platform.Writable_Directory);
         exception
            when Build_Platform.Platform_Error => null;
         end;
      end if;
      Build_Platform.Rename_If_Present (Path, Target, Moved);
      Build_Platform.Sync (Ada.Directories.Containing_Directory (Path));
      Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error,
        "ccl-build: damaged: " & Path & " " & Reason & "; moved to " & Damaged_Directory & "/ and made again");
   end Quarantine;

   function Contains (S : Store; Kind : Entry_Kind; Identity : Digest) return Boolean is
      Path : constant String := Entry_Path (S, Kind, Identity);
      Key : constant String := Verified_Key (Kind, Identity);
   begin
      if Kind = Tree and then not Is_Directory (Path) then
         --  A toolchain tree recorded in place, checked when recorded.
         return Imported (S, Identity) /= "";
      elsif Kind /= Tree and then not Is_Regular (Path) then
         return False;
      elsif Verified.Contains (Key) then
         return True;
      end if;
      declare
         Timed : Build_Timing.Scope (Build_Timing.Verify_Hash);
         pragma Unreferenced (Timed);
      begin
         if (if Kind = Tree then Hash_Tree (Path) else Hash_File (Path)) = Identity then
            Verified.Include (Key);
            return True;
         end if;
      end;
      Quarantine (S, Path, Kind_Directory (Kind) & "-" & Storehouse.Hex.Image (Identity),
                  "does not match its identity");
      return False;
   end Contains;

   --  Copies a host file, returning the copy's identity.
   function Copy_File (Source, Target : String) return Digest is
      use Ada.Streams;
      Output : Stream_IO.File_Type;
      Hash : Storehouse.Hashing.Context;
      Result : Digest;
      procedure Write (Data : Byte_Array) is
         Elements : Stream_Element_Array (1 .. Stream_Element_Offset (Data'Length))
           with Import, Address => Data'Address;
      begin
         Storehouse.Hashing.Add (Hash, Data);
         Build_Timing.Count (Build_Timing.Bytes_Hashed, Data'Length);
         Build_Timing.Count (Build_Timing.Bytes_Copied, Data'Length);
         Stream_IO.Write (Output, Elements);
      end Write;
      procedure Copy_All is new Read_Pieces (Write);
   begin
      Build_Timing.Count (Build_Timing.Files_Hashed);
      Build_Timing.Count (Build_Timing.Files_Copied);
      Storehouse.Hashing.Start (Hash);
      Stream_IO.Create (Output, Stream_IO.Out_File, Target);
      Copy_All (Source);
      Stream_IO.Close (Output);
      Storehouse.Hashing.Finish (Hash, Result);
      return Result;
   end Copy_File;

   --  A finished file entry: read-only, the entry time, then synced, so
   --  its bytes and mode are durable before any rename names it.
   procedure Seal_File (Name : String; Executable : Boolean) is
   begin
      Build_Platform.Change_Mode
        (Name, (if Executable then Build_Platform.Read_Only_Executable else Build_Platform.Read_Only_File));
      Build_Platform.Set_Times (Name, Entry_Time_Seconds);
      Build_Platform.Sync (Name);
   end Seal_File;

   --  Moves a finished entry into place, or drops it if a concurrent build
   --  placed the same content first; Placed says which.
   procedure Publish (S : Store; Staged : String; Kind : Entry_Kind; Identity : Digest; Placed : out Boolean) is
   begin
      Build_Platform.Rename_New (Staged, Entry_Path (S, Kind, Identity), Placed);
      if not Placed then
         Remove (Staged);
      end if;
      Build_Platform.Sync (Root (S) / Kind_Directory (Kind));
   end Publish;

   procedure Put_File (S : Store; Source : String; Kind : Entry_Kind; Identity : out Digest) is
   begin
      Identity := Hash_File (Source);
      if Contains (S, Kind, Identity) then
         return;
      end if;
      declare
         Timed : Build_Timing.Scope (Build_Timing.Store_Write);
         pragma Unreferenced (Timed);
         Work : constant String := New_Work (S);
         Staged : constant String := Work / "entry";
         Placed : Boolean;
      begin
         if Copy_File (Source, Staged) /= Identity then
            Remove (Work);
            raise Store_Error with Source & " changed while it was stored";
         end if;
         Seal_File (Staged, Kind = Executable_File);
         Publish (S, Staged, Kind, Identity, Placed);
         if Placed then
            Verified.Include (Verified_Key (Kind, Identity));
         end if;
         Remove (Work);
      end;
   end Put_File;

   --  Copies a tree, sealing it bottom up; each directory is synced once
   --  its members are, so the whole tree is durable before its rename. The
   --  top directory stays writable until it is in place: Linux renames a
   --  directory only when its ".." entry can be rewritten.
   procedure Copy_Tree (Source, Target : String; Top : Boolean := False) is
   begin
      Ada.Directories.Create_Directory (Target);
      for Member of Members (Source) loop
         declare
            From : constant String := Source / Member;
            To : constant String := Target / Member;
         begin
            if Build_Platform.Is_Symbolic_Link (From) then
               Build_Platform.Symbolic_Link (Build_Platform.Link_Target (From), To);
            elsif Is_Directory (From) then
               Copy_Tree (From, To);
            else
               declare
                  Ignored : constant Digest := Copy_File (From, To);
               begin
                  Seal_File (To, Build_Platform.Is_Executable (From));
               end;
            end if;
         end;
      end loop;
      Build_Platform.Sync (Target);
      if not Top then
         Build_Platform.Change_Mode (Target, Build_Platform.Read_Only_Directory);
      end if;
   end Copy_Tree;

   procedure Put_Tree (S : Store; Source : String; Identity : out Digest) is
   begin
      if not Is_Directory (Source) then
         raise Store_Error with Source & " is not a directory";
      end if;
      Identity := Hash_Tree (Source);
      if Contains (S, Tree, Identity) then
         return;
      end if;
      declare
         Timed : Build_Timing.Scope (Build_Timing.Store_Write);
         pragma Unreferenced (Timed);
         Work : constant String := New_Work (S);
         Staged : constant String := Work / "entry";
         Placed : Boolean;
      begin
         Copy_Tree (Source, Staged, Top => True);
         if Hash_Tree (Staged) /= Identity then
            Remove (Work);
            raise Store_Error with Source & " changed while it was stored";
         end if;
         Publish (S, Staged, Tree, Identity, Placed);
         if Placed then
            Build_Platform.Change_Mode (Entry_Path (S, Tree, Identity), Build_Platform.Read_Only_Directory);
            Build_Platform.Sync (Entry_Path (S, Tree, Identity));
            Verified.Include (Verified_Key (Tree, Identity));
         end if;
         Remove (Work);
      end;
   end Put_Tree;

   --  Writes Data to a new file, read-only and synced.
   procedure Write_Sealed (Name : String; Data : Byte_Array) is
      use Ada.Streams;
      Output : Stream_IO.File_Type;
      Elements : Stream_Element_Array (1 .. Stream_Element_Offset (Data'Length))
        with Import, Address => Data'Address;
   begin
      Stream_IO.Create (Output, Stream_IO.Out_File, Name);
      Stream_IO.Write (Output, Elements);
      Stream_IO.Close (Output);
      Build_Platform.Change_Mode (Name, Build_Platform.Read_Only_File);
      Build_Platform.Sync (Name);
   end Write_Sealed;

   function Text_Bytes (Text : String) return Byte_Array is
      Data : Byte_Array (1 .. Text'Length);
   begin
      for I in Text'Range loop
         Data (I - Text'First + 1) := Character'Pos (Text (I));
      end loop;
      return Data;
   end Text_Bytes;

   --  A composite's part with the identity of its source, for the listing.
   type Listed_Part is record
      Path : Unbounded_String;
      Kind : Entry_Kind;
      Source : Unbounded_String;
      Identity : Digest;
   end record;
   package Listed_Vectors is new Ada.Containers.Vectors (Positive, Listed_Part);

   --  The names directly under Prefix ("" for the top) that parts lie at
   --  or under, sorted by bytes as Members sorts a directory.
   function Names_Under (Parts : Listed_Vectors.Vector; Prefix : String) return Name_Vectors.Vector is
      Result : Name_Vectors.Vector;
   begin
      for P of Parts loop
         declare
            Path : constant String := To_String (P.Path);
            First : Natural := 0;
         begin
            if Prefix = "" then
               First := Path'First;
            elsif Starts_With (Path, Prefix & "/") then
               First := Path'First + Prefix'Length + 1;
            end if;
            if First /= 0 then
               declare
                  Last : Natural := Path'Last;
               begin
                  for I in First .. Path'Last loop
                     if Path (I) = '/' then
                        Last := I - 1;
                        exit;
                     end if;
                  end loop;
                  if not Result.Contains (Path (First .. Last)) then
                     Result.Append (Path (First .. Last));
                  end if;
               end;
            end if;
         end;
      end loop;
      Name_Sorting.Sort (Result);
      return Result;
   end Names_Under;

   --  The part at exactly Path, if any (Found).
   procedure Part_At
     (Parts : Listed_Vectors.Vector; Path : String; Part : out Listed_Part; Found : out Boolean) is
   begin
      Found := False;
      for P of Parts loop
         if To_String (P.Path) = Path then
            Part := P;
            Found := True;
            return;
         end if;
      end loop;
   end Part_At;

   function Join (Prefix, Name : String) return String is
     (if Prefix = "" then Name else Prefix / Name);

   --  The identity of the directory Prefix of a composite: Hash_Tree's
   --  canonical listing, with each part's identity standing for its
   --  content.
   function Composite_Listing (Parts : Listed_Vectors.Vector; Prefix : String) return Digest is
      Listed : constant Name_Vectors.Vector := Names_Under (Parts, Prefix);
      W : Build_Encoding.Writer;
   begin
      W.Add_Array (3);
      W.Add_Text (Tree_Tag);
      W.Add_Unsigned (Tree_Version);
      W.Add_Array (Natural (Listed.Length));
      for Name of Listed loop
         declare
            Path : constant String := Join (Prefix, Name);
            Part : Listed_Part;
            Found : Boolean;
         begin
            Part_At (Parts, Path, Part, Found);
            W.Add_Array (3);
            W.Add_Text (Name);
            if not Found then
               W.Add_Unsigned (Member_Kind'Pos (Member_Directory));
               W.Add_Digest (Composite_Listing (Parts, Path));
            else
               W.Add_Unsigned (Member_Kind'Pos
                 (case Part.Kind is
                    when Regular_File => Member_File,
                    when Executable_File => Member_Executable,
                    when Tree => Member_Directory));
               W.Add_Digest (Part.Identity);
            end if;
         end;
      end loop;
      return W.Identity;
   end Composite_Listing;

   --  Copies the directory Prefix of a composite to Target from its parts'
   --  sources, sealing it bottom up as Copy_Tree does; Target stays
   --  writable when Top.
   procedure Copy_Composite (Parts : Listed_Vectors.Vector; Prefix, Target : String; Top : Boolean) is
   begin
      Ada.Directories.Create_Directory (Target);
      for Name of Names_Under (Parts, Prefix) loop
         declare
            Path : constant String := Join (Prefix, Name);
            Part : Listed_Part;
            Found : Boolean;
         begin
            Part_At (Parts, Path, Part, Found);
            if not Found then
               Copy_Composite (Parts, Path, Target / Name, Top => False);
            elsif Part.Kind = Tree then
               Copy_Tree (To_String (Part.Source), Target / Name);
            else
               declare
                  Ignored : constant Digest := Copy_File (To_String (Part.Source), Target / Name);
               begin
                  Seal_File (Target / Name, Part.Kind = Executable_File);
               end;
            end if;
         end;
      end loop;
      Build_Platform.Sync (Target);
      if not Top then
         Build_Platform.Change_Mode (Target, Build_Platform.Read_Only_Directory);
      end if;
   end Copy_Composite;

   procedure Put_Composite (S : Store; Parts : Part_Vectors.Vector; Identity : out Digest) is
      Listed : Listed_Vectors.Vector;
   begin
      for P of Parts loop
         declare
            Path : constant String := To_String (P.Path);
            Source : constant String := To_String (P.Source);
            Same : Listed_Part;
            Found : Boolean;
         begin
            if not Storehouse.Paths.Is_Relative (Path) then
               raise Store_Error with "composite tree part """ & Path & """ is not a relative path";
            end if;
            Part_At (Listed, Path, Same, Found);
            if Found then
               if Same.Kind /= P.Kind or else To_String (Same.Source) /= Source then
                  raise Store_Error with "composite tree part " & Path & " is given twice, differently";
               end if;
            else
               for Q of Listed loop
                  if Starts_With (Path, To_String (Q.Path) & "/")
                    or else Starts_With (To_String (Q.Path), Path & "/")
                  then
                     raise Store_Error with "composite tree parts " & To_String (Q.Path) & " and " & Path
                       & " lie one inside the other";
                  end if;
               end loop;
               if P.Kind = Tree and then not Is_Directory (Source) then
                  raise Store_Error with Source & " is not a directory";
               end if;
               Listed.Append (Listed_Part'(P.Path, P.Kind, P.Source,
                               (if P.Kind = Tree then Hash_Tree (Source) else Hash_File (Source))));
            end if;
         end;
      end loop;
      if Listed.Is_Empty then
         raise Store_Error with "a composite tree needs a part";
      end if;
      Identity := Composite_Listing (Listed, "");
      if Contains (S, Tree, Identity) then
         return;
      end if;
      declare
         Timed : Build_Timing.Scope (Build_Timing.Store_Write);
         pragma Unreferenced (Timed);
         Work : constant String := New_Work (S);
         Staged : constant String := Work / "entry";
         Placed : Boolean;
      begin
         Copy_Composite (Listed, "", Staged, Top => True);
         if Hash_Tree (Staged) /= Identity then
            Remove (Work);
            raise Store_Error with "a part of composite tree " & Storehouse.Hex.Image (Identity)
              & " changed while it was stored";
         end if;
         Publish (S, Staged, Tree, Identity, Placed);
         if Placed then
            Build_Platform.Change_Mode (Entry_Path (S, Tree, Identity), Build_Platform.Read_Only_Directory);
            Build_Platform.Sync (Entry_Path (S, Tree, Identity));
            Verified.Include (Verified_Key (Tree, Identity));
         end if;
         Remove (Work);
      end;
      --  Once per composite and store (tests/ccl-build-native probes its place).
      Ada.Text_IO.Put_Line ("made  " & Storehouse.Hex.Image (Identity) & "  tree read in place");
   end Put_Composite;

   procedure Ensure_Tree (S : Store; Identity : Digest) is
   begin
      if not Contains (S, Tree, Identity) then
         raise Store_Error with "tree " & Storehouse.Hex.Image (Identity) & " is not in the store";
      end if;
   end Ensure_Tree;

   procedure Record_In_Place (S : Store; Source : String; Identity : out Digest) is
      Work : constant String := New_Work (S);
      Staged : constant String := Work / "import";
   begin
      if not Build_Platform.Records_In_Place (Source, Toolchain => True) or else not Is_Directory (Source) then
         Remove (Work);
         raise Store_Error with Source & " is not a toolchain directory recorded in place";
      end if;
      Identity := Hash_Tree (Source, Absolute_Links => True, Strip_Signatures => True);
      Write_Sealed (Staged, Text_Bytes (Source & ASCII.LF));
      --  Kept first (a Nix garbage-collector root on Linux), so the tree
      --  stays while the record names it.
      begin
         Build_Platform.Keep_Recorded_Tree (Source, Import_Record (S, Identity) & Root_Suffix, Work);
      exception
         when E : Build_Platform.Platform_Error =>
            Remove (Work);
            raise Store_Error with Ada.Exceptions.Exception_Message (E);
      end;
      Build_Platform.Rename_Replace (Staged, Import_Record (S, Identity));
      Build_Platform.Sync (Root (S) / Imports_Directory);
      Remove (Work);
   end Record_In_Place;

   function Read_Bytes (Name : String) return Byte_Array is
      Size : constant Natural := Natural (Ada.Directories.Size (Name));
      Result : Byte_Array (1 .. Size);
      Filled : Natural := 0;
      procedure Take (Data : Byte_Array) is
      begin
         if Filled + Data'Length > Size then
            raise Store_Error with Name & " grew while it was read";
         end if;
         Result (Filled + 1 .. Filled + Data'Length) := Data;
         Filled := Filled + Data'Length;
      end Take;
      procedure Read_All is new Read_Pieces (Take);
   begin
      Read_All (Name);
      if Filled /= Size then
         raise Store_Error with Name & " shrank while it was read";
      end if;
      return Result;
   end Read_Bytes;

   function Action_Path (S : Store; Step : Digest) return String is
     (Root (S) / Actions_Directory / Storehouse.Hex.Image (Step));

   procedure Put_Action (S : Store; Step : Digest; Data : Byte_Array; Conflicting : out Boolean) is
      Timed : Build_Timing.Scope (Build_Timing.Store_Write);
      pragma Unreferenced (Timed);
      Work : constant String := New_Work (S);
      Staged : constant String := Work / "action";
      Placed : Boolean;
   begin
      Write_Sealed (Staged, Data);
      Build_Platform.Rename_New (Staged, Action_Path (S, Step), Placed);
      Conflicting := not Placed and then Read_Bytes (Action_Path (S, Step)) /= Data;
      Build_Platform.Sync (Root (S) / Actions_Directory);
      Remove (Work);
   end Put_Action;

   function Has_Action (S : Store; Step : Digest) return Boolean is
     (Is_Regular (Action_Path (S, Step)));

   function Get_Action (S : Store; Step : Digest) return Byte_Array is
     (Read_Bytes (Action_Path (S, Step)));

   procedure Quarantine_Action (S : Store; Step : Digest) is
   begin
      Quarantine (S, Action_Path (S, Step), Actions_Directory & "-" & Storehouse.Hex.Image (Step),
                  "cannot be decoded");
   end Quarantine_Action;

   function Record_Path (S : Store; Name : String) return String is
   begin
      if not Storehouse.Paths.Is_Relative (Name) then
         raise Store_Error with """" & Name & """ is not a relative name in the store";
      end if;
      return Root (S) / Name;
   end Record_Path;

   procedure Publish_Record (S : Store; Name : String; Data : Byte_Array; Replace : Boolean; Placed : out Boolean) is
      Target : constant String := Record_Path (S, Name);
      Directory : constant String := Ada.Directories.Containing_Directory (Target);
      Work : constant String := New_Work (S);
      Staged : constant String := Work / "record";
   begin
      Ada.Directories.Create_Path (Directory);
      Write_Sealed (Staged, Data);
      if Replace then
         Build_Platform.Rename_Replace (Staged, Target);
         Placed := True;
      else
         Build_Platform.Rename_New (Staged, Target, Placed);
      end if;
      Build_Platform.Sync (Directory);
      Remove (Work);
   end Publish_Record;

   procedure Publish_New (S : Store; Name : String; Data : Byte_Array; Placed : out Boolean) is
   begin
      Publish_Record (S, Name, Data, Replace => False, Placed => Placed);
   end Publish_New;

   procedure Publish_Replace (S : Store; Name : String; Data : Byte_Array) is
      Placed : Boolean;
   begin
      Publish_Record (S, Name, Data, Replace => True, Placed => Placed);
   end Publish_Replace;

   function Read_Record (S : Store; Name : String) return Byte_Array is (Read_Bytes (Record_Path (S, Name)));

   function Record_Exists (S : Store; Name : String) return Boolean is (Is_Regular (Record_Path (S, Name)));

   procedure Delete_Record (S : Store; Name : String) is
      Path : constant String := Record_Path (S, Name);
   begin
      Build_Platform.Delete_File_If_Present (Path);
      Build_Platform.Sync (Ada.Directories.Containing_Directory (Path));
   end Delete_Record;

   function Checkout_Key (Checkout : String) return String is (Storehouse.Hex.Image (Hash_Text (Checkout)));

   procedure Put_Root (S : Store; Checkout, Name : String; Data : Byte_Array) is
      Directory : constant String := Roots_Directory / Checkouts_Directory / Checkout_Key (Checkout);
   begin
      if not Record_Exists (S, Directory / Checkout_Record) then
         Publish_Replace (S, Directory / Checkout_Record, Text_Bytes (Checkout & ASCII.LF));
      end if;
      Publish_Replace (S, Directory / Name, Data);
   end Put_Root;

   procedure Lock (S : Store; Name : String; L : in out Named_Lock; Waiting_Message : String) is
   begin
      if not Storehouse.Paths.Is_Relative (Name) or else Ada.Strings.Fixed.Index (Name, "/") /= 0 then
         raise Store_Error with """" & Name & """ is not a lock name";
      end if;
      L.Held := Build_Platform.Acquire (Lock_Path (S, Name), Build_Platform.Exclusive, Wait => False);
      if not Build_Platform.Held (L.Held) then
         Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error, Waiting_Message);
         L.Held := Build_Platform.Acquire (Lock_Path (S, Name), Build_Platform.Exclusive, Wait => True);
      end if;
   end Lock;

   procedure Unlock (L : in out Named_Lock) is
   begin
      if Build_Platform.Held (L.Held) then
         Build_Platform.Release (L.Held, Delete => True);
      end if;
   end Unlock;

   function Claim_Step (S : Store; Shape : Digest; Label : String) return String is
      Timed : Build_Timing.Scope (Build_Timing.Claim);
      pragma Unreferenced (Timed);
      Name : constant String := Storehouse.Hex.Image (Shape);
      Directory : constant String := Step_Path (S, Name);
      Claim : constant String := Directory & Owner_Suffix;
      Held : Build_Platform.Lock :=
        Build_Platform.Acquire (Lock_Path (S, Step_Prefix & Name), Build_Platform.Exclusive, Wait => False);
   begin
      if not Build_Platform.Held (Held) then
         Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error,
           "ccl-build: waiting for " & Label & ": another build is running it");
         Held := Build_Platform.Acquire (Lock_Path (S, Step_Prefix & Name), Build_Platform.Exclusive, Wait => True);
      end if;
      --  The claim, for older ccl-builds sharing the store (Locked_Claim).
      declare
         Work : constant String := New_Work (S);
         Note : constant String := Work / "owner";
         File : Ada.Text_IO.File_Type;
         Placed : Boolean;
      begin
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Note);
         Ada.Text_IO.Put_Line (File, Image (Integer (Build_Platform.Process_Id)));
         Ada.Text_IO.Put_Line (File, Locked_Claim);
         Ada.Text_IO.Close (File);
         Build_Platform.Link_New (Note, Claim, Placed);
         if not Placed then
            if Claimed_By_Older_Build (Claim) then
               Remove (Work);
               Build_Platform.Release (Held, Delete => True);
               raise Store_Error with "step " & Name & " is running in an older ccl-build";
            end if;
            Build_Platform.Delete_File_If_Present (Claim);
            Build_Platform.Link_New (Note, Claim, Placed);
            if not Placed then
               Remove (Work);
               Build_Platform.Release (Held, Delete => True);
               raise Store_Error with "step " & Name & " was claimed meanwhile by an older ccl-build";
            end if;
         end if;
         Remove (Work);
      end;
      if Ada.Directories.Exists (Directory) then
         Reap (S, Directory);   --  left by a crashed run
      end if;
      Ada.Directories.Create_Directory (Directory);
      Claims.Include (Name, Held);
      return Directory;
   end Claim_Step;

   procedure Release_Step (S : Store; Shape : Digest; Keep : Boolean := False) is
      Timed : Build_Timing.Scope (Build_Timing.Release);
      pragma Unreferenced (Timed);
      Name : constant String := Storehouse.Hex.Image (Shape);
      Held : Build_Platform.Lock := Claims (Name);
   begin
      if not Keep then
         Remove (Step_Path (S, Name));
      end if;
      Build_Platform.Delete_File_If_Present (Step_Path (S, Name) & Owner_Suffix);
      Claims.Delete (Name);
      Build_Platform.Release (Held, Delete => True);
   end Release_Step;

   procedure Verify (S : Store; Checked : out Natural) is
   begin
      Checked := 0;
      for Kind in Entry_Kind loop
         for Name of Members (Root (S) / Kind_Directory (Kind)) loop
            declare
               Path : constant String := Root (S) / Kind_Directory (Kind) / Name;
               Good : Boolean := Storehouse.Hex.Is_Name (Name);
            begin
               if Good then
                  Good := (if Kind = Tree then Is_Directory (Path) and then Hash_Tree (Path) = Storehouse.Hex.Parse (Name)
                           else Is_Regular (Path) and then Hash_File (Path) = Storehouse.Hex.Parse (Name));
               end if;
               Checked := Checked + 1;
               if not Good then
                  Report (Kind, Name);
               end if;
            end;
         end loop;
      end loop;
      for Name of Members (Root (S) / Imports_Directory) loop
         --  Skip the Nix garbage-collector root links beside the records.
         if not Ends_With (Name, Root_Suffix) then
            Checked := Checked + 1;
            if not Storehouse.Hex.Is_Name (Name)
              or else Imported (S, Storehouse.Hex.Parse (Name)) = ""
              or else Hash_Tree (Imported (S, Storehouse.Hex.Parse (Name)),
                                 Absolute_Links => True, Strip_Signatures => True)
                      /= Storehouse.Hex.Parse (Name)
            then
               Report (Tree, Name);
            end if;
         end if;
      end loop;
   end Verify;

   procedure For_Each_Entry (S : Store) is
   begin
      for Kind in Entry_Kind loop
         for Name of Members (Root (S) / Kind_Directory (Kind)) loop
            if Storehouse.Hex.Is_Name (Name) then
               Visit (Kind, Storehouse.Hex.Parse (Name));
            end if;
         end loop;
      end loop;
   end For_Each_Entry;

   function Tree_Size (Name : String) return Byte_Count is
      Total : Byte_Count := 0;
   begin
      for Member of Members (Name) loop
         declare
            Path : constant String := Name / Member;
         begin
            if Is_Directory (Path) then
               Total := Total + Tree_Size (Path);
            elsif Is_Regular (Path) then
               Total := Total + Byte_Count (Ada.Directories.Size (Path));
            end if;
         end;
      end loop;
      return Total;
   end Tree_Size;

   function Size_Of (S : Store; Kind : Entry_Kind; Identity : Digest) return Byte_Count is
      Path : constant String := Entry_Path (S, Kind, Identity);
   begin
      return (case Kind is
                when Tree => (if Is_Directory (Path) then Tree_Size (Path) else 0),
                when others => (if Is_Regular (Path) then Byte_Count (Ada.Directories.Size (Path)) else 0));
   end Size_Of;

   procedure Discard (S : Store; Kind : Entry_Kind; Identity : Digest) is
   begin
      Reap (S, Entry_Path (S, Kind, Identity));
      Build_Platform.Sync (Root (S) / Kind_Directory (Kind));
      Verified.Exclude (Verified_Key (Kind, Identity));
   end Discard;

   function Checkout_Of (S : Store; Key : String) return String is
      Record_Name : constant String := Roots_Directory / Checkouts_Directory / Key / Checkout_Record;
   begin
      if not Record_Exists (S, Record_Name) then
         return "";
      end if;
      declare
         Data : constant Byte_Array := Read_Record (S, Record_Name);
         Text : String (1 .. Data'Length);
      begin
         for I in Data'Range loop
            Text (I - Data'First + 1) := Character'Val (Data (I));
         end loop;
         return (if Text'Length > 0 and then Text (Text'Last) = ASCII.LF then Text (Text'First .. Text'Last - 1)
                 else Text);
      end;
   end Checkout_Of;

   procedure For_Each_Root (S : Store) is
   begin
      for Name of Names (S, Roots_Directory) loop
         if Is_Regular (Root (S) / Roots_Directory / Name) then
            Visit (Name, Read_Record (S, Roots_Directory / Name), Live => True);
         end if;
      end loop;
      for Key of Names (S, Roots_Directory / Checkouts_Directory) loop
         declare
            Checkout : constant String := Checkout_Of (S, Key);
            Live : constant Boolean := Checkout /= "" and then Is_Directory (Checkout);
         begin
            for Name of Names (S, Roots_Directory / Checkouts_Directory / Key) loop
               if Name /= Checkout_Record then
                  Visit (Checkouts_Directory / Key / Name,
                         Read_Record (S, Roots_Directory / Checkouts_Directory / Key / Name), Live);
               end if;
            end loop;
         end;
      end loop;
   end For_Each_Root;

   function Other_Users (S : Store) return String is
      Own : constant Integer := Integer (Build_Platform.Process_Id);
      Result : Unbounded_String;
   begin
      for Member of Members (Root (S) / Work_Directory) loop
         declare
            Claim : constant String := Root (S) / Work_Directory / Member;
            Owner : Integer := 0;
            Locked : Boolean := False;
         begin
            if Ends_With (Member, Owner_Suffix) then
               Read_Claim (Claim, Owner, Locked);
            elsif not Starts_With (Member, Step_Prefix) and then Ada.Strings.Fixed.Index (Member, "-") > Member'First
            then
               Owner := Integer'Value (Member (Member'First .. Ada.Strings.Fixed.Index (Member, "-") - 1));
            end if;
            if Owner > 0 and then Owner /= Own and then Build_Platform.Process_Alive (Interfaces.C.int (Owner)) then
               Append (Result, " " & Image (Owner));
            end if;
         exception
            when Constraint_Error => null;
         end;
      end loop;
      return To_String (Result);
   end Other_Users;

   procedure Remove_Dead_Roots (S : Store) is
   begin
      for Key of Names (S, Roots_Directory / Checkouts_Directory) loop
         declare
            Checkout : constant String := Checkout_Of (S, Key);
         begin
            if Checkout = "" or else not Is_Directory (Checkout) then
               Reap (S, Root (S) / Roots_Directory / Checkouts_Directory / Key);
            end if;
         end;
      end loop;
      Build_Platform.Sync (Root (S) / Roots_Directory / Checkouts_Directory);
   end Remove_Dead_Roots;

   procedure Empty_Damaged (S : Store; Removed : out Natural) is
   begin
      Removed := 0;
      for Name of Names (S, Damaged_Directory) loop
         Reap (S, Root (S) / Damaged_Directory / Name);
         Removed := Removed + 1;
      end loop;
   end Empty_Damaged;

end Build_Store;
