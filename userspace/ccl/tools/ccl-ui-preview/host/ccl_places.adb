--  The Linux preview's places: the host's own directories (a development
--  stand-in for the CuBit filesystem service; no CuBit authority applies).
with Ada.Calendar.Conversions;
with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Streams.Stream_IO;

package body CCL_Places is
   use Interfaces;
   package Dirs renames Ada.Directories;
   use type Dirs.File_Kind;
   MS_PER_SECOND : constant := 1_000;

   --  CCL_PREVIEW_PLACE, or the preview's working directory.
   function Home return String is
     (if Ada.Environment_Variables.Exists ("CCL_PREVIEW_PLACE")
      then Ada.Environment_Variables.Value ("CCL_PREVIEW_PLACE")
      else Dirs.Current_Directory);

   function System_Volume return String is ("");

   procedure List_Places (Items : out Place_List; Count : out Place_Count; Result : out Result_Kind) is
      H : constant String := Home;
      N : constant Natural := Natural'Min (H'Length, Files.MAXIMUM_PATH);
   begin
      Items := [others => <>];
      Count := 0;
      if N > 0 then
         Count := 1;
         Items (1).Path (1 .. N) := H (H'First .. H'First + N - 1);
         Items (1).Path_Length := N;
         Items (1).Readable := True;
         Items (1).Writable := True;
      end if;
      Result := Listed_All;
   end List_Places;

   procedure List
     (Path : String; Entries : out Listing; Count : out Listed_Count;
      Total : out Natural; Result : out Result_Kind)
   is
      Search : Dirs.Search_Type;
      Item : Dirs.Directory_Entry_Type;
   begin
      Entries := [others => <>];
      Count := 0;
      Total := 0;
      if not Dirs.Exists (Path) or else Dirs.Kind (Path) /= Dirs.Directory then
         Result := Not_Found; return;
      end if;
      Dirs.Start_Search (Search, Path, "");
      while Dirs.More_Entries (Search) loop
         Dirs.Get_Next_Entry (Search, Item);
         declare
            Name : constant String := Dirs.Simple_Name (Item);
         begin
            if Name /= "." and then Name /= ".." then
               Total := Total + 1;
               if Count < Files.MAXIMUM_LISTED and then Name'Length in 1 .. Files.MAXIMUM_NAME then
                  Count := Count + 1;
                  Entries (Count).Name (1 .. Name'Length) := Name;
                  Entries (Count).Name_Length := Name'Length;
                  Entries (Count).Kind :=
                    (case Dirs.Kind (Item) is
                        when Dirs.Ordinary_File => Files.File,
                        when Dirs.Directory => Files.Directory,
                        when Dirs.Special_File => Files.Other);
                  if Dirs.Kind (Item) = Dirs.Ordinary_File then
                     Entries (Count).Size := Unsigned_64 (Dirs.Size (Item));
                  end if;
                  declare
                     Seconds : constant Long_Long_Integer := Long_Long_Integer
                       (Ada.Calendar.Conversions.To_Unix_Time (Dirs.Modification_Time (Item)));
                  begin
                     if Seconds > 0 then
                        Entries (Count).Modified_Ms := Unsigned_64 (Seconds) * MS_PER_SECOND;
                     end if;
                  end;
               end if;
            end if;
         end;
      end loop;
      Dirs.End_Search (Search);
      Result := Listed_All;
   exception
      when Dirs.Use_Error => Result := Access_Denied;
      when others => Result := Failed;
   end List;

   procedure Read_At
     (Path : String; Offset : Natural; Into : out String; Last : out Natural; Result : out Result_Kind)
   is
      use Ada.Streams.Stream_IO;
      File : File_Type;
      Item : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Into'Length));
      Got : Ada.Streams.Stream_Element_Offset;
   begin
      Into := [others => ' '];
      Last := Into'First - 1;
      if not Dirs.Exists (Path) or else Dirs.Kind (Path) /= Dirs.Ordinary_File then
         Result := Not_Found; return;
      end if;
      Open (File, In_File, Path);
      if Offset < Natural (Size (File)) then
         Set_Index (File, Positive_Count (Offset + 1));
         Read (File, Item, Got);
         for K in 1 .. Got loop
            Last := Last + 1;
            Into (Last) := Character'Val (Item (K));
         end loop;
      end if;
      Close (File);
      Result := Listed_All;
   exception
      when Use_Error => Result := Access_Denied;
      when others => Result := Failed;
   end Read_At;

   procedure Create (Path : String; Result : out Result_Kind) is
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      if not Dirs.Exists (Path) then
         Ada.Streams.Stream_IO.Create (File, Out_File, Path);
         Close (File);
      end if;
      Result := Listed_All;
   exception
      when Use_Error => Result := Access_Denied;
      when others => Result := Failed;
   end Create;

   procedure Write_At (Path : String; Offset : Natural; Text : String; Result : out Result_Kind) is
      use Ada.Streams.Stream_IO;
      File : File_Type;
      Item : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Text'Length));
   begin
      if not Dirs.Exists (Path) then
         Result := Not_Found; return;
      end if;
      for K in Text'Range loop
         Item (Ada.Streams.Stream_Element_Offset (K - Text'First + 1)) := Character'Pos (Text (K));
      end loop;
      --  GNAT opens an existing stream file for Out_File without truncating it.
      Open (File, Out_File, Path);
      Set_Index (File, Positive_Count (Offset + 1));
      Write (File, Item);
      Close (File);
      Result := Listed_All;
   exception
      when Use_Error => Result := Access_Denied;
      when others => Result := Failed;
   end Write_At;
   --  The preview has no removable volumes.
   procedure Eject
     (Locator : String; Close_Open : Boolean; Outcome : out Eject_Outcome; Open : out Natural)
   is
      pragma Unreferenced (Locator, Close_Open);
   begin
      Outcome := Not_Attached;
      Open := 0;
   end Eject;

   procedure Watch_Directory (Path : String; Watch_ID : out Natural; OK : out Boolean) is
      pragma Unreferenced (Path);
   begin
      Watch_ID := 0;
      OK := False;
   end Watch_Directory;

   procedure Poll_Watch (Changed : out Boolean; Watch_ID : out Natural) is
   begin
      Changed := False;
      Watch_ID := 0;
   end Poll_Watch;

   function Namespace_Generation return Interfaces.Unsigned_32 is (0);

end CCL_Places;
