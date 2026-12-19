package body Files_Places with SPARK_Mode is

   --  Where the volume's name ends: before the first '/', else Prefix'Last.
   function Name_Last (Prefix : String) return Integer
     with Post => Name_Last'Result <= Prefix'Last
                  and then (if Prefix'Length > 0 then Name_Last'Result >= Prefix'First - 1)
   is
   begin
      for K in Prefix'Range loop
         if Prefix (K) = ROOT_END then
            return K - 1;
         end if;
      end loop;
      return Prefix'Last;
   end Name_Last;

   --  The ':' within the name, 0 if none.
   function Number_At (Prefix : String) return Natural
     with Post => Number_At'Result = 0
                  or else (Number_At'Result in Prefix'Range and then Number_At'Result <= Name_Last (Prefix))
   is
   begin
      if Prefix'Length = 0 then
         return 0;
      end if;
      for K in Prefix'First .. Name_Last (Prefix) loop
         if Prefix (K) = NUMBER_MARK then
            return K;
         end if;
      end loop;
      return 0;
   end Number_At;

   function Qualified (Prefix : String) return Boolean is
     (Prefix'Length >= 2 and then Prefix (Prefix'First) = VOLUME_MARK);

   function Device (Prefix : String) return String
     with Pre => Qualified (Prefix)
   is
      Mark : constant Natural := Number_At (Prefix);
      Last : constant Integer := (if Mark > 0 then Mark - 1 else Name_Last (Prefix));
   begin
      return Prefix (Prefix'First + 1 .. Last);
   end Device;

   function Number (Prefix : String) return String
     with Pre  => Qualified (Prefix),
          Post => Number'Result'Length <= Prefix'Length
   is
      Mark : constant Natural := Number_At (Prefix);
   begin
      if Mark = 0 or else Mark >= Name_Last (Prefix) then
         return "";
      end if;
      return Prefix (Mark + 1 .. Name_Last (Prefix));
   end Number;

   function Kind_Of (Prefix : String) return Place_Kind is
   begin
      if not Qualified (Prefix) then
         return Other_Volume;
      end if;
      declare
         Name : constant String := Device (Prefix);
      begin
         return (if Name = MEMORY_DEVICE then Live_Workspace
                 elsif Name = NVME_DEVICE then NVMe_Volume
                 elsif Name = UFS_DEVICE then UFS_Volume
                 elsif Name = ATA_DEVICE then ATA_Volume
                 elsif Name = OPTICAL_DEVICE then Optical_Disc
                 elsif Name = BOOT_ARCHIVE then Boot_Image
                 elsif Name = USB_DEVICE then USB_Volume
                 else Other_Volume);
      end;
   end Kind_Of;

   function Is_Root (Prefix : String) return Boolean is
     (Qualified (Prefix) and then Name_Last (Prefix) >= Prefix'Last - 1);

   function Is_Zone_Home (Prefix : String) return Boolean is
      Zone_Head : constant String := "@system/zones/";
      User_Head : constant String := "@system/users/";
      Dom_Head  : constant String := "@system/domains/";

      function Match_Head (Head : String) return Boolean is
         Tail_Last : Integer;
      begin
         if Prefix'Length <= Head'Length
           or else Prefix (Prefix'First .. Prefix'First + Head'Length - 1) /= Head
         then
            return False;
         end if;
         Tail_Last := (if Prefix (Prefix'Last) = ROOT_END then Prefix'Last - 1 else Prefix'Last);
         if Tail_Last < Prefix'First + Head'Length then
            return False;
         end if;
         for K in Prefix'First + Head'Length .. Tail_Last loop
            if Prefix (K) = ROOT_END then
               return False;
            end if;
         end loop;
         return True;
      end Match_Head;
   begin
      return Match_Head (Zone_Head) or else Match_Head (User_Head) or else Match_Head (Dom_Head);
   end Is_Zone_Home;

   function System_Caption (Backing_Name : String) return String is
   begin
      if Backing_Name'Length = 0 then
         return "System (@system)";
      end if;
      declare
         Tag    : constant String := "@" & Backing_Name;
         Index  : constant String := Number (Tag);
         Suffix : constant String := (if Index'Length = 0 or else Index = "0" then "" else " " & Index);
      begin
         case Kind_Of (Tag) is
            when Live_Workspace => return "Live workspace (@system)";
            when NVMe_Volume    => return "NVMe" & (if Index'Length = 0 then "" else " " & Index) & " (@system)";
            when UFS_Volume     => return "UFS" & (if Index'Length = 0 then "" else " " & Index) & " (@system)";
            when ATA_Volume     => return "ATA disk" & (if Index'Length = 0 then "" else " " & Index) & " (@system)";
            when USB_Volume     => return "USB stick" & Suffix & " (@system)";
            when Optical_Disc   => return "Optical disc" & Suffix & " (@system)";
            when Boot_Image     => return "Boot archive (@system)";
            when Other_Volume   => return Tag & " (@system)";
         end case;
      end;
   end System_Caption;

   function Caption (Prefix : String) return String is
      Zone_Head : constant String := "@system/zones/";
      User_Head : constant String := "@system/users/";
      Dom_Head  : constant String := "@system/domains/";
      Sys_Head  : constant String := "@system/";

      function Format_Slug (Raw : String) return String is
         Res       : String (1 .. Raw'Length);
         Cap_Next  : Boolean := True;
      begin
         for I in Raw'Range loop
            declare
               C       : constant Character := Raw (I);
               Out_Idx : constant Positive := I - Raw'First + 1;
            begin
               if C = '_' or else C = '-' then
                  Res (Out_Idx) := ' ';
                  Cap_Next := True;
               elsif Cap_Next and then C in 'a' .. 'z' then
                  Res (Out_Idx) := Character'Val (Character'Pos (C) - 32);
                  Cap_Next := False;
               else
                  Res (Out_Idx) := C;
                  Cap_Next := False;
               end if;
            end;
         end loop;
         return Res;
      end Format_Slug;

      function Has_Prefix (S, Head : String) return Boolean is
        (S'Length > Head'Length
         and then S (S'First .. S'First + Head'Length - 1) = Head);

      function Has_Slash (S : String) return Boolean is
        (for some C of S => C = ROOT_END);
   begin
      if Prefix = "@home" or else Prefix = "@home/" then
         return "Home (@home)";
      elsif Prefix = "@system" or else Prefix = "@system/" then
         return "System (@system)";
      elsif Has_Prefix (Prefix, Zone_Head) then
         declare
            Tail_Last : constant Integer :=
              (if Prefix (Prefix'Last) = ROOT_END then Prefix'Last - 1 else Prefix'Last);
         begin
            if Tail_Last >= Prefix'First + Zone_Head'Length then
               declare
                  Tail : constant String := Prefix (Prefix'First + Zone_Head'Length .. Tail_Last);
               begin
                  if not Has_Slash (Tail) then
                     return Format_Slug (Tail);
                  end if;
               end;
            end if;
         end;
      elsif Has_Prefix (Prefix, User_Head) then
         declare
            Tail_Last : constant Integer :=
              (if Prefix (Prefix'Last) = ROOT_END then Prefix'Last - 1 else Prefix'Last);
         begin
            if Tail_Last >= Prefix'First + User_Head'Length then
               declare
                  Tail : constant String := Prefix (Prefix'First + User_Head'Length .. Tail_Last);
               begin
                  if not Has_Slash (Tail) then
                     return Format_Slug (Tail);
                  end if;
               end;
            end if;
         end;
      elsif Has_Prefix (Prefix, Dom_Head) then
         declare
            Tail_Last : constant Integer :=
              (if Prefix (Prefix'Last) = ROOT_END then Prefix'Last - 1 else Prefix'Last);
         begin
            if Tail_Last >= Prefix'First + Dom_Head'Length then
               declare
                  Tail : constant String := Prefix (Prefix'First + Dom_Head'Length .. Tail_Last);
               begin
                  if not Has_Slash (Tail) then
                     return Format_Slug (Tail);
                  end if;
               end;
            end if;
         end;
      elsif Has_Prefix (Prefix, Sys_Head) then
         declare
            Tail_Last : constant Integer :=
              (if Prefix (Prefix'Last) = ROOT_END then Prefix'Last - 1 else Prefix'Last);
         begin
            if Tail_Last >= Prefix'First + Sys_Head'Length then
               declare
                  Tail : constant String := Prefix (Prefix'First + Sys_Head'Length .. Tail_Last);
               begin
                  if not Has_Slash (Tail) then
                     return Format_Slug (Tail);
                  end if;
               end;
            end if;
         end;
      end if;
      if not Is_Root (Prefix) then
         return Prefix;
      end if;
      declare
         Index  : constant String := Number (Prefix);
         Bare   : constant String := Prefix (Prefix'First .. Name_Last (Prefix));
         --  " N", left out for the first of a kind usually alone.
         Suffix : constant String := (if Index'Length = 0 or else Index = "0" then "" else " " & Index);
      begin
         case Kind_Of (Prefix) is
            when Live_Workspace => return "Live workspace" & Suffix & " (" & Bare & ")";
            when NVMe_Volume => return "NVMe" & (if Index'Length = 0 then "" else " " & Index) & " (" & Bare & ")";
            when UFS_Volume => return "UFS" & (if Index'Length = 0 then "" else " " & Index) & " (" & Bare & ")";
            when ATA_Volume => return "ATA disk" & (if Index'Length = 0 then "" else " " & Index) & " (" & Bare & ")";
            when Optical_Disc => return "Optical disc" & Suffix & " (" & Bare & ")";
            when Boot_Image => return "Boot archive (" & Bare & ")";
            when USB_Volume => return "USB stick" & Suffix & " (" & Bare & ")";
            when Other_Volume => return Prefix;
         end case;
      end;
   end Caption;
end Files_Places;
