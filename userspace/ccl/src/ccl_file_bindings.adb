with CCL.Interfaces.Files;
with CCL.Objects;
with CCL.Objects.Views;
with CCL_FS_Watches;
with CCL_Places;
with CuBit.Failures;

package body CCL_File_Bindings is
   use Interfaces;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Host_Values.Value_Kind;
   use type CCL.Objects.Build_Result;
   package Files renames CCL.Interfaces.Files;
   package Views renames CCL.Objects.Views;
   package Failures renames CuBit.Failures;

   Contracts : Files.Contracts;
   PATH_SEPARATOR : constant Character := '/';

   function Handles (Binding : Unsigned_32) return Boolean is
     (Binding in Files.FIRST_BINDING .. Files.Binding_Of (Files.Operation'Last));

   function Valid_Name (Name : String) return Boolean is
     (Name'Length in 1 .. Files.MAXIMUM_NAME and then Name /= "." and then Name /= ".." and then
      (for all C of Name => C in ' ' .. '~' and then C /= PATH_SEPARATOR and then C /= '\'));

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants : in out CCL.Catalog.Granted_Bindings; Success : out Boolean)
   is
      Error : CCL.Catalog.Catalog_Error;
      Grant : CCL.Catalog.Grant_Result;
      Resolved : CCL.Catalog.Resolved_Operation;
      Found : Boolean;
   begin
      Files.Publish (Catalog, Error);
      Success := Error = CCL.Catalog.Catalog_Valid;
      if not Success then return; end if;
      CCL.Catalog.Resolve_Schema (Catalog, Files.PLACE_KEY, Contracts.Place);
      CCL.Catalog.Resolve_Schema (Catalog, Files.CHILD_KEY, Contracts.Child);
      CCL.Catalog.Resolve_Schema (Catalog, Files.LISTING_KEY, Contracts.Listing);
      CCL.Catalog.Resolve_Schema (Catalog, Files.EXCERPT_KEY, Contracts.Excerpt);
      CCL.Catalog.Resolve_Schema (Catalog, Files.TEXT_KEY, Contracts.Text);
      Success := CCL.Objects.Is_Bound (Contracts.Place) and then
        CCL.Objects.Is_Bound (Contracts.Child) and then CCL.Objects.Is_Bound (Contracts.Listing) and then
        CCL.Objects.Is_Bound (Contracts.Excerpt) and then CCL.Objects.Is_Bound (Contracts.Text);
      for Op in Files.Operation loop
         exit when not Success;
         CCL.Catalog.Resolve (Catalog, "fs." & Files.Name (Op), Resolved, Found);
         Success := Found;
         if Success then
            CCL.Catalog.Install (Grants, Resolved, Files.Binding_Of (Op), Grant);
            Success := Grant = CCL.Catalog.Grant_Added;
         end if;
      end loop;
   end Install;

   --  A Place as an image: its root and path.
   procedure Place_Value (Root, Path : String; Result : out CCL.Objects.Image; Built : out Boolean) is
      Step : CCL.Objects.Build_Result;
   begin
      Result := CCL.Objects.Empty (Contracts.Place);
      CCL.Objects.Append (Result, CCL.Objects.Product_Cell (Files.PLACE_FIELDS), Step);
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (Result, Root, Step); end if;
      if Step = CCL.Objects.Added then CCL.Objects.Append_Text (Result, Path, Step); end if;
      Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Result, Contracts.Place);
   end Place_Value;

   function Joined (Root, Path : String) return String is
     (if Path'Length = 0 then Root else Root & PATH_SEPARATOR & Path);

   --  Why listing/reading Where did not succeed, in the words of its result.
   function Listing_Failure (Result : CCL_Places.Result_Kind; Where : String) return Failures.Failure is
     (case Result is
         when CCL_Places.Listed_All => Failures.Failed
           (Failures.Exhausted, "the listing of " & Where & " does not fit one result"),
         when CCL_Places.Not_Found => Failures.Failed
           (Failures.Not_Found, "nothing is at " & Where),
         when CCL_Places.Access_Denied => Failures.Failed
           (Failures.Outside_Scope, Where & " is outside this session's accessible places",
            "denied by app manifest or active Zone ceiling — run 'places' to see accessible folders"),
         when CCL_Places.Unavailable => Failures.Failed
           (Failures.Unavailable, "the filesystem service is not running or refused the request queue",
            "the program's manifest must request the filesystem service " &
            "(request-service filesystem read-write filesystem)"),
         when CCL_Places.Failed => Failures.Failed
           (Failures.Device_Error, "the filesystem service could not read " & Where));

   procedure Invoke
     (Binding : Unsigned_32; Argument : CCL.Host_Values.Value;
      Reply : out CCL.Host_Values.Call_Result)
   is
      Image : CCL.Objects.Image;
      Built, Captured : Boolean := False;
      Object : Views.Snapshot;
   begin
      Reply := (Value => CCL.Host_Values.Integer_Constant (0), Success => False, Why => <>);
      if not Handles (Binding) then return; end if;
      case Files.Operation'Val (Binding - Files.FIRST_BINDING) is
         when Files.Home =>
            declare
               Root : constant String := CCL_Places.Home;
            begin
               if Root'Length in 1 .. Files.MAXIMUM_PATH then
                  Place_Value (Root, "", Image, Built);
               else
                  Reply.Why := Failures.Failed
                    (Failures.Not_Granted, "this session has no writable Zone home",
                     "run 'places' to see folders granted to this app in your active Zone");
               end if;
            end;
         when Files.Places =>
            declare
               Items  : CCL_Places.Place_List;
               Count  : CCL_Places.Place_Count;
               Result : CCL_Places.Result_Kind;
               Buf    : String (1 .. 4096) := [others => ' '];
               Len    : Natural := 0;
               Step   : CCL.Objects.Build_Result;
               use type CCL_Places.Result_Kind;

               procedure Append_Str (S : String) is
                  Take : constant Natural := Natural'Min (S'Length, Buf'Length - Len);
               begin
                  if Take > 0 then
                     Buf (Len + 1 .. Len + Take) := S (S'First .. S'First + Take - 1);
                     Len := Len + Take;
                  end if;
               end Append_Str;
            begin
               CCL_Places.List_Places (Items, Count, Result);
               if Result /= CCL_Places.Listed_All then
                  Reply.Why := Listing_Failure (Result, "places");
               else
                  declare
                     Zone_Home : constant String := CCL_Places.Home;
                     Sys_Vol   : constant String := CCL_Places.System_Volume;
                     Has_Alias : constant Boolean := Zone_Home'Length > 0 or else Sys_Vol'Length > 0;
                  begin
                     if Has_Alias then
                        Append_Str ("Aliases (active Trust Domain):" & ASCII.LF);
                        if Zone_Home'Length > 0 then
                           Append_Str ("  @home/      -> " & Zone_Home & ASCII.LF);
                        end if;
                        if Sys_Vol'Length > 0 then
                           Append_Str ("  @system/    -> " & Sys_Vol & ASCII.LF);
                        end if;
                        Append_Str ("  @config:    -> active domain config scope" & ASCII.LF);
                        Append_Str ("  @secrets:   -> active domain vault room" & ASCII.LF);
                        Append_Str ("  @interface: -> active domain default CCL provider" & ASCII.LF);
                        Append_Str ("Places:" & ASCII.LF);
                     end if;
                     if Count = 0 then
                        Append_Str ("  (no accessible filesystem places in this Zone)");
                     else
                        for I in 1 .. Count loop
                           if I > 1 then
                              Append_Str ("" & ASCII.LF);
                           end if;
                           if Has_Alias then
                              Append_Str ("  ");
                           end if;
                           if Items (I).Readable and then Items (I).Writable then
                              Append_Str ("rw  ");
                           elsif Items (I).Writable then
                              Append_Str ("wo  ");
                           elsif Items (I).Readable then
                              Append_Str ("ro  ");
                           else
                              Append_Str ("--  ");
                           end if;
                           Append_Str (Items (I).Path (1 .. Items (I).Path_Length));
                        end loop;
                     end if;
                  end;
                  Image := CCL.Objects.Empty (Contracts.Text);
                  CCL.Objects.Append_Text (Image, Buf (1 .. Len), Step);
                  Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Image, Contracts.Text);
               end if;
            end;
         when Files.Enter =>
            if Argument.Kind = CCL.Host_Values.Object_Value then
               Views.Capture (Object, Contracts.Child, Argument.Object, Captured);
            end if;
            if Captured then
               declare
                  Place : constant Views.Cursor := Views.Field (Object, Views.Root (Object), 1);
                  Root : constant String := Views.Text (Object, Views.Field (Object, Place, 1));
                  Path : constant String := Views.Text (Object, Views.Field (Object, Place, 2));
                  Name : constant String := Views.Text (Object, Views.Field (Object, Views.Root (Object), 2));
                  Below : constant String := (if Path'Length = 0 then Name else Path & PATH_SEPARATOR & Name);
               begin
                  if not Valid_Name (Name) then
                     Reply.Why := Failures.Failed
                       (Failures.Invalid_Argument,
                        """" & Name & """ is not one entry's name (no '/', '\', '.' or '..')",
                        "enter one level at a time, and use fs.up for the parent");
                  elsif Below'Length > Files.MAXIMUM_PATH then
                     Reply.Why := Failures.Failed
                       (Failures.Invalid_Argument, "the path would be longer than" &
                        Natural'Image (Files.MAXIMUM_PATH) & " bytes");
                  else
                     Place_Value (Root, Below, Image, Built);
                  end if;
               end;
            end if;
         when Files.Up =>
            --  The parent, never above the root: up from the root stays there.
            if Argument.Kind = CCL.Host_Values.Object_Value then
               Views.Capture (Object, Contracts.Place, Argument.Object, Captured);
            end if;
            if Captured then
               declare
                  Root : constant String := Views.Text (Object, Views.Field (Object, Views.Root (Object), 1));
                  Path : constant String := Views.Text (Object, Views.Field (Object, Views.Root (Object), 2));
                  Cut : Natural := 0;
               begin
                  for I in Path'Range loop
                     if Path (I) = PATH_SEPARATOR then Cut := I; end if;
                  end loop;
                  Place_Value (Root, (if Cut = 0 then "" else Path (Path'First .. Cut - 1)), Image, Built);
               end;
            end if;
         when Files.List =>
            if Argument.Kind = CCL.Host_Values.Object_Value then
               Views.Capture (Object, Contracts.Place, Argument.Object, Captured);
            end if;
            if Captured then
               declare
                  Root : constant String := Views.Text (Object, Views.Field (Object, Views.Root (Object), 1));
                  Path : constant String := Views.Text (Object, Views.Field (Object, Views.Root (Object), 2));
                  Entries : CCL_Places.Listing;
                  Count : CCL_Places.Listed_Count;
                  Total : Natural;
                  Result : CCL_Places.Result_Kind;
                  Step : CCL.Objects.Build_Result := CCL.Objects.Added;
                  use type CCL_Places.Result_Kind;
                  procedure Put (Cell : CCL.Objects.Cell) is
                  begin
                     if Step = CCL.Objects.Added then CCL.Objects.Append (Image, Cell, Step); end if;
                  end Put;
                  function Number (Value : Unsigned_64) return CCL.Objects.Cell is
                    (CCL.Objects.Integer_Cell
                       (if Value > Unsigned_64 (Integer_64'Last) then Integer_64'Last else Integer_64 (Value)));
               begin
                  CCL_Places.List (Joined (Root, Path), Entries, Count, Total, Result);
                  if Result = CCL_Places.Listed_All then
                     CCL_FS_Watches.Ensure_Watched (Joined (Root, Path));
                  end if;
                  if Result /= CCL_Places.Listed_All then
                     Reply.Why := Listing_Failure (Result, Joined (Root, Path));
                  elsif Total > Count then
                     --  More entries than one result holds: refused, never
                     --  a listing cut short (BUG-006).
                     Reply.Why := Failures.Failed
                       (Failures.Exhausted,
                        "the listing of " & Joined (Root, Path) & " holds" & Natural'Image (Total) &
                        " entries; one result holds at most" & Natural'Image (Files.MAXIMUM_LISTED),
                        "list a directory with fewer entries");
                  else
                     Image := CCL.Objects.Empty (Contracts.Listing);
                     Put (CCL.Objects.Sequence_Cell (Count));
                     for I in 1 .. Count loop
                        Put (CCL.Objects.Product_Cell (Files.METADATA_FIELDS));
                        if Step = CCL.Objects.Added then
                           CCL.Objects.Append_Text
                             (Image, Entries (I).Name (1 .. Entries (I).Name_Length), Step);
                        end if;
                        Put (CCL.Objects.Variant_Cell (Files.File_Kind'Pos (Entries (I).Kind) + 1));
                        Put (CCL.Objects.Unit_Cell);
                        Put (Number (Entries (I).Size));
                        Put (Number (Entries (I).Modified_Ms));
                        Put (Number (Unsigned_64 (Entries (I).Mode)));
                        Put (Number (Unsigned_64 (Entries (I).Links)));
                     end loop;
                     Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Image, Contracts.Listing);
                     if not Built then
                        Reply.Why := Listing_Failure (Result, Joined (Root, Path));
                     end if;
                  end if;
               end;
            end if;
         when Files.Eject | Files.Eject_Closing =>
            if Argument.Kind = CCL.Host_Values.Object_Value then
               Views.Capture (Object, Contracts.Place, Argument.Object, Captured);
            end if;
            if Captured then
               declare
                  Root : constant String := Views.Text (Object, Views.Field (Object, Views.Root (Object), 1));
                  Path : constant String := Views.Text (Object, Views.Field (Object, Views.Root (Object), 2));
                  Closing : constant Boolean :=
                    Files."=" (Files.Operation'Val (Binding - Files.FIRST_BINDING), Files.Eject_Closing);
                  Outcome : CCL_Places.Eject_Outcome;
                  Open : Natural;
                  Step : CCL.Objects.Build_Result;
                  use type CCL_Places.Eject_Outcome;
               begin
                  if Path'Length /= 0 or else Root'Length = 0 then
                     Reply.Why := Failures.Failed
                       (Failures.Invalid_Argument, "eject names a whole volume, not a folder in it",
                        "(fs.eject (Place root => ""@usb:0"" path => """"))");
                  else
                     CCL_Places.Eject (Root, Closing, Outcome, Open);
                     case Outcome is
                        when CCL_Places.Safe_To_Remove =>
                           Image := CCL.Objects.Empty (Contracts.Text);
                           CCL.Objects.Append_Text
                             (Image, Root & " is safe to remove: its files are written and it is detached" &
                              (if Closing then " (open files were closed)" else ""), Step);
                           Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Image, Contracts.Text);
                        when CCL_Places.Open_Handles =>
                           Reply.Why := Failures.Failed
                             (Failures.Refused, Natural'Image (Open) & " file" & (if Open = 1 then " is" else "s are") &
                              " open on " & Root & "; nothing was ejected",
                              "close them, or (fs.eject-closing (Place root => """ & Root &
                              """ path => """")) closes them first");
                        when CCL_Places.Not_Removable =>
                           Reply.Why := Failures.Failed
                             (Failures.Refused, Root & " is not a removable volume");
                        when CCL_Places.Not_Attached =>
                           Reply.Why := Failures.Failed
                             (Failures.Not_Found, "no volume " & Root & " is attached (gone, or ejected already)");
                        when CCL_Places.Flush_Failed =>
                           Reply.Why := Failures.Failed
                             (Failures.Device_Error, Root & "'s writes could not be committed; it is still attached",
                              "do not pull it out; try again");
                        when CCL_Places.Access_Denied =>
                           Reply.Why := Failures.Failed
                             (Failures.Outside_Scope, "this program may not write all of " & Root,
                              "the program's manifest must declare (filesystem-scope (rights read write) """ &
                              Root & """)");
                        when CCL_Places.Service_Unavailable =>
                           Reply.Why := Failures.Failed
                             (Failures.Unavailable, "the filesystem service did not answer the eject");
                     end case;
                     if Outcome /= CCL_Places.Safe_To_Remove then
                        Built := False;
                     end if;
                  end if;
               end;
            end if;
         when Files.Read =>
            if Argument.Kind = CCL.Host_Values.Object_Value then
               Views.Capture (Object, Contracts.Excerpt, Argument.Object, Captured);
            end if;
            if Captured then
               declare
                  Excerpt : constant Views.Cursor := Views.Root (Object);
                  Child : constant Views.Cursor := Views.Field (Object, Excerpt, 1);
                  Place : constant Views.Cursor := Views.Field (Object, Child, 1);
                  Root : constant String := Views.Text (Object, Views.Field (Object, Place, 1));
                  Path : constant String := Views.Text (Object, Views.Field (Object, Place, 2));
                  Name : constant String := Views.Text (Object, Views.Field (Object, Child, 2));
                  Offset : constant Integer_64 :=
                    CCL.Objects.Integer_Of (Views.Scalar (Object, Views.Field (Object, Excerpt, 2)));
                  Length : constant Integer_64 :=
                    CCL.Objects.Integer_Of (Views.Scalar (Object, Views.Field (Object, Excerpt, 3)));
                  Where : constant String := Joined (Joined (Root, Path), Name);
                  Step : CCL.Objects.Build_Result;
                  use type CCL_Places.Result_Kind;
               begin
                  if not Valid_Name (Name) then
                     Reply.Why := Failures.Failed
                       (Failures.Invalid_Argument,
                        """" & Name & """ is not one entry's name (no '/', '\', '.' or '..')");
                  elsif Length not in 1 .. Files.MAXIMUM_EXCERPT or else Offset not in 0 .. Integer_64 (Natural'Last)
                  then
                     Reply.Why := Failures.Failed
                       (Failures.Invalid_Argument, "an excerpt is 1 to" & Natural'Image (Files.MAXIMUM_EXCERPT) &
                        " bytes from an offset");
                  else
                     declare
                        Text : String (1 .. Natural (Length));
                        Last : Natural;
                        Result : CCL_Places.Result_Kind;
                     begin
                        CCL_Places.Read_At (Where, Natural (Offset), Text, Last, Result);
                        if Result = CCL_Places.Listed_All then
                           CCL_FS_Watches.Ensure_Watched (Joined (Root, Path));
                           Image := CCL.Objects.Empty (Contracts.Text);
                           CCL.Objects.Append_Text (Image, Text (1 .. Last), Step);
                           Built := Step = CCL.Objects.Added and then CCL.Objects.Validate (Image, Contracts.Text);
                        end if;
                        if not Built then
                           Reply.Why := Listing_Failure
                             ((if Result = CCL_Places.Listed_All then CCL_Places.Failed else Result), Where);
                        end if;
                     end;
                  end if;
               end;
            end if;
      end case;
      if Built then
         Reply := (Value => CCL.Host_Values.Object_Constant (Image), Success => True, Why => <>);
      end if;
   end Invoke;
end CCL_File_Bindings;
