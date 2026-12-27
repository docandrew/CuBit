------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native CuBit Amp — WinAmp-inspired Music Player & Internet Radio
--  (music.app, APP-010.11): streams live lossless Ogg-FLAC Internet Radio over
--  tls.svc, decodes & resamples to 48 kHz S16LE in a background thread, feeds
--  mixer.svc smoothly every 2 ms via a dedicated audio thread (zero underruns),
--  drives a 30 Hz live LCD & 16-band spectrum ONLY while playing (0% idle CPU),
--  and publishes com.cubit-os.music.now-playing.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;
with CuBit.Audio;
with CuBit.Audio_Codecs;
with CuBit.Console_Route;
with CuBit.Directory_Pages;
with CuBit.Filesystem.Client;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Handles.Startup;
with CuBit.Image;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Settings;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.File_Browser;
with CuBit.UI.Input;
with CuBit.UI.State;
with Music_CCL;
with Music_Model;
with Music_Stream;
with Music_View;
with Startup;

procedure Main is
   use ASCII;
   package MM renames Music_Model;
   package MV renames Music_View;
   package AC renames CuBit.Audio_Codecs;
   package DP renames CuBit.Directory_Pages;
   package MS renames Music_Stream;
   package FB renames CuBit.UI.File_Browser;
   package FS renames CuBit.Filesystems;
   package FSC renames CuBit.Filesystem.Client;
   package H  renames CuBit.Handles;
   package Img renames CuBit.Image;
   package Stations_Setting renames Startup.Settings.Music_App_Stations;
   use type CuBit.Streams.StreamId, MV.Host_Action, MM.Play_Status,
            MS.Stream_State, CuBit.UI.App.Open_Result, CuBit.Audio.StreamHandle,
            CuBit.Settings.Outcome, FB.Byte_Array_Ptr, FB.Selection_Kind,
            AC.Audio_Format, Img.Decode_Status, FSC.Outcome_Kind;

   INITIAL_WIDTH  : constant Positive := MV.MINI_WIDTH;
   INITIAL_HEIGHT : constant Positive := MV.MINI_HEIGHT;
   MIN_WIDTH      : constant Positive := MV.MINI_WIDTH;
   MIN_HEIGHT     : constant Positive := MV.MINI_HEIGHT;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("music-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased MV.View_State;

   Now_Playing_Outlet    : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Audio_Stream          : CuBit.Audio.StreamHandle := CuBit.Audio.NULL_STREAM;
   Pending_Action        : MV.Host_Action := MV.Action_None;
   Last_Tick_Ms          : Unsigned_64 := 0;
   Active_Target_Path    : String (1 .. 256) := [others => ' '];
   Active_Target_Len     : Natural := 0;
   Active_Target_Is_File : Boolean := False;
   Active_Stream_Running : Boolean := False;
   Cover_Loaded_Path     : String (1 .. 256) := [others => ' '];
   Cover_Loaded_Len      : Natural := 0;
   Last_Net_State        : MS.Stream_State := MS.State_Idle;
   Is_Mini_Window        : Boolean := False;
   Return_To_Mini_Picker : Boolean := False;
   Saved_Full_Width      : Positive := MV.FULL_WIDTH;
   Saved_Full_Height     : Positive := MV.FULL_HEIGHT;
   FS_Endpoint           : H.Endpoint := H.No_Endpoint;

   Default_Asset_Path : constant String := "@system/Assets/cubit-radio/1/stations.ccl";

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   function Lower_Ch (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Ends_With_CI (S, Suffix : String) return Boolean is
   begin
      if S'Length < Suffix'Length then
         return False;
      end if;
      for I in 0 .. Suffix'Length - 1 loop
         if Lower_Ch (S (S'Last - Suffix'Length + 1 + I)) /= Lower_Ch (Suffix (Suffix'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Ends_With_CI;

   function Is_Audio_Filename (Name : String) return Boolean is
     (Ends_With_CI (Name, ".mp3")
      or else Ends_With_CI (Name, ".flac")
      or else Ends_With_CI (Name, ".wav")
      or else Ends_With_CI (Name, ".ogg"));

   function Format_From_Name (Name : String) return AC.Audio_Format is
   begin
      if Ends_With_CI (Name, ".mp3") then return AC.Fmt_MP3;
      elsif Ends_With_CI (Name, ".flac") then return AC.Fmt_FLAC;
      elsif Ends_With_CI (Name, ".wav") then return AC.Fmt_WAV;
      elsif Ends_With_CI (Name, ".ogg") then return AC.Fmt_OGG_Vorbis;
      else return AC.Fmt_Unknown;
      end if;
   end Format_From_Name;

   function Strip_Extension (Name : String) return String is
      Dot : Natural := 0;
   begin
      for I in reverse Name'Range loop
         if Name (I) = '.' then
            Dot := I;
            exit;
         end if;
      end loop;
      if Dot > Name'First then
         return Name (Name'First .. Dot - 1);
      end if;
      return Name;
   end Strip_Extension;

   function Dir_Of (Path : String) return String is
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            return Path (Path'First .. I);
         end if;
      end loop;
      return "";
   end Dir_Of;

   function Last_Segment (Dir_Path : String) return String is
      Last : Natural := Dir_Path'Last;
   begin
      while Last >= Dir_Path'First and then Dir_Path (Last) = '/' loop
         if Last = Dir_Path'First then
            return "";
         end if;
         Last := Last - 1;
      end loop;
      for I in reverse Dir_Path'First .. Last loop
         if Dir_Path (I) = '/' then
            return Dir_Path (I + 1 .. Last);
         end if;
      end loop;
      return Dir_Path (Dir_Path'First .. Last);
   end Last_Segment;

   type Audio_Bytes_Ptr is access AC.Byte_Array;
   type Img_Bytes_Ptr   is access Img.Byte_Array;
   type Pix_Buf_Ptr     is access Img.Pixel_Buffer;
   procedure Free_Audio_Bytes is new Ada.Unchecked_Deallocation (AC.Byte_Array, Audio_Bytes_Ptr);
   procedure Free_Img_Bytes   is new Ada.Unchecked_Deallocation (Img.Byte_Array, Img_Bytes_Ptr);
   procedure Free_Pix_Buf     is new Ada.Unchecked_Deallocation (Img.Pixel_Buffer, Pix_Buf_Ptr);

   procedure Read_File_Prefix
     (Path      : String;
      Max_Bytes : Positive;
      Out_Buf   : out Audio_Bytes_Ptr;
      Got_Len   : out Natural)
   is
      Loan_Pages : constant Unsigned_64 := 16; -- 64 KiB
      Chunk_Cap  : constant Natural := Natural (Loan_Pages) * 4096;
      Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK    : Boolean := False;
      Msg        : Message;
      Tag        : MessageTag;
      FH         : FS.File_Handle := FS.INVALID_FILE_HANDLE;
      Total      : Natural := 0;
   begin
      Out_Buf := null;
      Got_Len := 0;
      if not H.Valid (FS_Endpoint) or else Path'Length = 0 or else Path'Length > 4096 then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (Loan_Pages, Loan, Loan_OK);
      if not Loan_OK then
         return;
      end if;
      declare
         PView : String (Path'Range) with Import, Address => Loan.Base;
      begin
         PView := Path;
      end;
      Msg := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
      Tag := CuBit.Memory_Loans.Call_Lending
        (FS_Endpoint, Msg, Loan, Writable => False,
         Deadline => CuBit.Messages.Deadline_After (2_000));
      if Tag.label /= FS.REPLY_OK then
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;
      FH := FS.File_Handle (Msg.words (0));
      Out_Buf := new AC.Byte_Array (1 .. Max_Bytes);

      while Total < Max_Bytes loop
         declare
            Ask : constant Natural := Natural'Min (Chunk_Cap, Max_Bytes - Total);
            Got : Natural := 0;
         begin
            Msg := FS.Read_Request (FH, Unsigned_64 (Ask));
            Tag := CuBit.Memory_Loans.Call_Lending
              (FS_Endpoint, Msg, Loan, Writable => True,
               Deadline => CuBit.Messages.Deadline_After (2_000));
            exit when Tag.label /= FS.REPLY_OK;
            Got := Natural (Unsigned_64'Min (Unsigned_64 (Ask), Msg.words (0)));
            exit when Got = 0;
            declare
               RView : constant AC.Byte_Array (1 .. Got) with Import, Address => Loan.Base;
            begin
               Out_Buf.all (Total + 1 .. Total + Got) := RView;
            end;
            Total := Total + Got;
         end;
      end loop;

      Msg := FS.Close_Request (FH);
      declare
         Close_Tag : constant MessageTag :=
           capCall (FS_Endpoint, Msg, CuBit.Messages.Deadline_After (1_000));
         pragma Unreferenced (Close_Tag);
      begin
         null;
      end;
      CuBit.Memory_Loans.Close (Loan);

      Got_Len := Total;
      if Total = 0 then
         Free_Audio_Bytes (Out_Buf);
      end if;
   end Read_File_Prefix;

   procedure Apply_Cover_Image_Bytes (Raw : AC.Byte_Array; Applied : out Boolean) is
      IBuf : Img_Bytes_Ptr := null;
      Info : Img.Image_Info;
      Pix  : Pix_Buf_Ptr := null;
   begin
      Applied := False;
      if Raw'Length < 8 then
         return;
      end if;
      IBuf := new Img.Byte_Array (1 .. Raw'Length);
      for I in 1 .. Raw'Length loop
         IBuf.all (I) := Raw (Raw'First + I - 1);
      end loop;
      Img.Inspect (IBuf.all, Info);
      if Info.Status /= Img.OK
        or else Info.Width = 0 or else Info.Height = 0
        or else Unsigned_64 (Info.Width) * Unsigned_64 (Info.Height) > 4 * 1024 * 1024
      then
         Free_Img_Bytes (IBuf);
         return;
      end if;

      Pix := new Img.Pixel_Buffer (0 .. Info.Width * Info.Height - 1);
      Img.Decode (IBuf.all, Pix.all, Info);
      Free_Img_Bytes (IBuf);
      if Info.Status /= Img.OK then
         Free_Pix_Buf (Pix);
         return;
      end if;

      declare
         Target : constant Positive := 120;
         Scaled : Img.Pixel_Buffer (0 .. Target * Target - 1);
         Out_Px : MV.Cover_Pixel_Array (0 .. Target * Target - 1);
      begin
         Img.Resize_Bilinear (Pix.all, Info.Width, Info.Height, Scaled, Target, Target);
         for I in Scaled'Range loop
            Out_Px (I) := Unsigned_32 (Scaled (I));
         end loop;
         MV.Set_Cover_Art (View, Out_Px, Target, Target);
         Applied := True;
      end;
      Free_Pix_Buf (Pix);
   end Apply_Cover_Image_Bytes;

   procedure Load_Track_Artwork (Path : String) is
      --  Skip reload if artwork for this exact track path is already loaded.
      Same : constant Boolean :=
        Path'Length = Cover_Loaded_Len
        and then Path'Length > 0
        and then Path = Cover_Loaded_Path (1 .. Cover_Loaded_Len);
      Max_Art_Read : constant Positive := 1_572_864; -- 1.5 MiB cap for embedded/folder art
      Hdr          : Audio_Bytes_Ptr := null;
      Hdr_Len      : Natural := 0;
      Img_S, Img_L : Natural := 0;
      Found        : Boolean := False;
      Applied      : Boolean := False;
   begin
      if Same then
         return;
      end if;
      Cover_Loaded_Len := Natural'Min (Path'Length, Cover_Loaded_Path'Length);
      Cover_Loaded_Path := [others => ' '];
      if Cover_Loaded_Len > 0 then
         Cover_Loaded_Path (1 .. Cover_Loaded_Len) :=
           Path (Path'First .. Path'First + Cover_Loaded_Len - 1);
      end if;
      MV.Clear_Cover_Art (View);

      if Path'Length = 0 or else not H.Valid (FS_Endpoint) then
         return;
      end if;

      --  1. Check embedded ID3v2 APIC/PIC or FLAC METADATA_BLOCK_PICTURE.
      Read_File_Prefix (Path, 512 * 1024, Hdr, Hdr_Len);
      if Hdr /= null and then Hdr_Len >= 16 then
         declare
            Tag_Sz : constant Natural := AC.ID3v2_Tag_Bytes (Hdr.all (1 .. Hdr_Len));
         begin
            if Tag_Sz > Hdr_Len and then Tag_Sz <= Max_Art_Read then
               Free_Audio_Bytes (Hdr);
               Read_File_Prefix (Path, Natural'Min (Tag_Sz + 64, Max_Art_Read), Hdr, Hdr_Len);
            end if;
         end;
         if Hdr /= null and then Hdr_Len >= 16 then
            AC.Extract_Artwork (Hdr.all (1 .. Hdr_Len), Img_S, Img_L, Found);
            if Found and then Img_L >= 8 and then Img_S + Img_L - 1 <= Hdr_Len then
               Apply_Cover_Image_Bytes (Hdr.all (Img_S .. Img_S + Img_L - 1), Applied);
            end if;
         end if;
      end if;
      Free_Audio_Bytes (Hdr);
      if Applied then
         return;
      end if;

      --  2. Fallback: look for standard album cover image in the track's folder.
      declare
         Dir : constant String := Dir_Of (Path);

         procedure Try_Folder_Art (Filename : String) is
            FBuf : Audio_Bytes_Ptr := null;
            FLen : Natural := 0;
         begin
            if Applied or else Dir'Length = 0 then
               return;
            end if;
            Read_File_Prefix (Dir & Filename, Max_Art_Read, FBuf, FLen);
            if FBuf /= null and then FLen >= 8 then
               Apply_Cover_Image_Bytes (FBuf.all (1 .. FLen), Applied);
            end if;
            Free_Audio_Bytes (FBuf);
         end Try_Folder_Art;
      begin
         Try_Folder_Art ("cover.jpg");
         Try_Folder_Art ("Cover.jpg");
         Try_Folder_Art ("folder.jpg");
         Try_Folder_Art ("Folder.jpg");
         Try_Folder_Art ("front.jpg");
         Try_Folder_Art ("album.jpg");
         Try_Folder_Art ("cover.png");
         Try_Folder_Art ("folder.png");
      end;
   end Load_Track_Artwork;

   procedure Add_Inspected_File (Full_Path, Base_Name, Fallback_Album : String) is
      Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK   : Boolean := False;
      Msg       : Message;
      Tag       : MessageTag;
      FH        : FS.File_Handle := FS.INVALID_FILE_HANDLE;
      File_Size : Unsigned_64 := 0;
      Hdr       : AC.Byte_Array (1 .. 8_192) := [others => 0];
      Hdr_Len   : Natural := 0;
      Info      : AC.Track_Info;
      Fmt       : AC.Audio_Format := Format_From_Name (Base_Name);
      SR        : Natural := 44_100;
      Kbps      : Natural := 192;
      Dur_S     : Natural := 0;
   begin
      if H.Valid (FS_Endpoint) and then Full_Path'Length > 0 and then Full_Path'Length <= 4096 then
         CuBit.Memory_Loans.Create_Mapped (2, Loan, Loan_OK);
         if Loan_OK then
            declare
               PView : String (Full_Path'Range) with Import, Address => Loan.Base;
            begin
               PView := Full_Path;
            end;
            Msg := FS.Open_Request (Full_Path'Length, FS.OPEN_READ_ONLY);
            Tag := CuBit.Memory_Loans.Call_Lending
              (FS_Endpoint, Msg, Loan, Writable => False,
               Deadline => CuBit.Messages.Deadline_After (2_000));
            if Tag.label = FS.REPLY_OK then
               FH := FS.File_Handle (Msg.words (0));

               --  Exact file size in one zero-copy IPC call (cached hostSize in filesystem.svc).
               Msg := FS.Seek_Request (FH, 0, FS.From_End);
               Tag := capCall (FS_Endpoint, Msg, CuBit.Messages.Deadline_After (1_000));
               if Tag.label = FS.REPLY_OK then
                  File_Size := Msg.words (0);
               end if;

               --  Read first 8 KiB for ID3v2 / FLAC / WAV tags.
               Msg := FS.Read_At_Request (FH, Unsigned_64 (Hdr'Length), 0);
               Tag := CuBit.Memory_Loans.Call_Lending
                 (FS_Endpoint, Msg, Loan, Writable => True,
                  Deadline => CuBit.Messages.Deadline_After (2_000));
               if Tag.label = FS.REPLY_OK then
                  Hdr_Len := Natural (Unsigned_64'Min (Unsigned_64 (Hdr'Length), Msg.words (0)));
                  if Hdr_Len > 0 then
                     declare
                        RView : constant AC.Byte_Array (1 .. Hdr_Len) with Import, Address => Loan.Base;
                     begin
                        Hdr (1 .. Hdr_Len) := RView;
                     end;
                  end if;
               end if;

               if Hdr_Len >= 16 then
                  AC.Inspect (Hdr (1 .. Hdr_Len), Info);
                  if Info.Format /= AC.Fmt_Unknown then
                     Fmt := Info.Format;
                  end if;
                  if Info.Sample_Rate > 0 then SR := Info.Sample_Rate; end if;
                  if Info.Bitrate_Kbps > 0 then Kbps := Info.Bitrate_Kbps; end if;
                  if Info.Duration_Sec > 0 then Dur_S := Info.Duration_Sec; end if;

                  --  For MP3, seek past the full ID3v2 tag (even if huge with cover art)
                  --  to inspect the first MPEG frame / Xing VBR header against real File_Size!
                  if Fmt = AC.Fmt_MP3 and then File_Size > 0 then
                     declare
                        ID3_Sz    : constant Unsigned_64 :=
                          Unsigned_64 (AC.ID3v2_Tag_Bytes (Hdr (1 .. Hdr_Len)));
                        Audio_Sz  : constant Unsigned_64 :=
                          (if File_Size > ID3_Sz then File_Size - ID3_Sz else 0);
                        Fr_Buf    : AC.Byte_Array (1 .. 4_096) := [others => 0];
                        Fr_Len    : Natural := 0;
                        M_SR, M_Ch, M_BR, M_Dur : Natural := 0;
                        M_OK      : Boolean := False;
                     begin
                        if Audio_Sz >= 4 then
                           Msg := FS.Read_At_Request (FH, Unsigned_64 (Fr_Buf'Length), ID3_Sz);
                           Tag := CuBit.Memory_Loans.Call_Lending
                             (FS_Endpoint, Msg, Loan, Writable => True,
                              Deadline => CuBit.Messages.Deadline_After (2_000));
                           if Tag.label = FS.REPLY_OK then
                              Fr_Len := Natural (Unsigned_64'Min (Unsigned_64 (Fr_Buf'Length), Msg.words (0)));
                              if Fr_Len >= 4 then
                                 declare
                                    FView : constant AC.Byte_Array (1 .. Fr_Len) with Import, Address => Loan.Base;
                                 begin
                                    Fr_Buf (1 .. Fr_Len) := FView;
                                 end;
                                 AC.Inspect_MP3_Frames
                                   (Fr_Buf (1 .. Fr_Len), Audio_Sz, M_SR, M_Ch, M_BR, M_Dur, M_OK);
                                 pragma Unreferenced (M_Ch);
                                 if M_OK then
                                    if M_SR > 0 then SR := M_SR; end if;
                                    if M_BR > 0 then Kbps := M_BR; end if;
                                    if M_Dur > 0 then Dur_S := M_Dur; end if;
                                 end if;
                              end if;
                           end if;
                        end if;
                     end;
                  elsif Fmt = AC.Fmt_WAV and then File_Size > 44 and then SR > 0 then
                     declare
                        Ch_N  : constant Natural := (if Info.Channels in 1 .. 2 then Info.Channels else 2);
                        BPS_N : constant Natural := (if Info.Bits_Per_Samp in 8 | 16 | 24 then Info.Bits_Per_Samp else 16);
                        Bps_S : constant Unsigned_64 := Unsigned_64 (SR) * Unsigned_64 (Ch_N) * Unsigned_64 (BPS_N / 8);
                     begin
                        if Bps_S > 0 then
                           Dur_S := Natural ((File_Size - 44) / Bps_S);
                           Kbps := Natural ((Bps_S * 8) / 1000);
                        end if;
                     end;
                  elsif Fmt = AC.Fmt_FLAC and then Dur_S > 0 and then File_Size > 0 then
                     Kbps := Natural ((File_Size * 8) / (Unsigned_64 (Dur_S) * 1000));
                  end if;
               end if;

               Msg := FS.Close_Request (FH);
               declare
                  Close_Tag : constant MessageTag :=
                    capCall (FS_Endpoint, Msg, CuBit.Messages.Deadline_After (1_000));
                  pragma Unreferenced (Close_Tag);
               begin
                  null;
               end;
            end if;
            CuBit.Memory_Loans.Close (Loan);
         end if;
      end if;

      declare
         Title_S  : constant String :=
           (if Info.Title.Len > 0 then AC.Image (Info.Title) else Strip_Extension (Base_Name));
         Artist_S : constant String :=
           (if Info.Artist.Len > 0 then AC.Image (Info.Artist)
            elsif Fallback_Album'Length > 0 then Fallback_Album
            else "Local Track");
         Album_S  : constant String :=
           (if Info.Album.Len > 0 then AC.Image (Info.Album)
            elsif Fallback_Album'Length > 0 then Fallback_Album
            else "Local Library");
      begin
         MM.Add_Local_Track (View.Model, Artist_S, Title_S, Album_S, Full_Path, Fmt, SR, Kbps, Dur_S);
      end;
   end Add_Inspected_File;

   procedure Load_Folder_Tracks (Folder_Path : String) is
      type Path_Slot is record
         Full  : String (1 .. 256) := [others => ' '];
         FLen  : Natural := 0;
         Base  : String (1 .. 128) := [others => ' '];
         BLen  : Natural := 0;
         Album : String (1 .. 64) := [others => ' '];
         ALen  : Natural := 0;
      end record;
      type Track_Scan_Arr is array (1 .. MM.Max_Tracks) of Path_Slot;
      type Track_Scan_Ptr is access Track_Scan_Arr;
      procedure Free_Scan is new Ada.Unchecked_Deallocation (Track_Scan_Arr, Track_Scan_Ptr);

      Found_Tracks : Track_Scan_Ptr := null;
      Total_Found  : Natural := 0;

      procedure Scan_Recursive (Dir_Path : String; Depth : Natural) is
         type Name_Slot is record
            Text : String (1 .. 128) := [others => ' '];
            Len  : Natural := 0;
         end record;
         type Name_Arr is array (1 .. 128) of Name_Slot;
         type Name_Arr_Ptr is access Name_Arr;
         procedure Free_Names is new Ada.Unchecked_Deallocation (Name_Arr, Name_Arr_Ptr);

         Sub_Dirs  : Name_Arr_Ptr := null;
         Sub_Cnt   : Natural := 0;
         Files     : Name_Arr_Ptr := null;
         File_Cnt  : Natural := 0;
         Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
         Loan_OK   : Boolean := False;
         Msg       : Message;
         Tag       : MessageTag;
         Dir       : FS.Directory_Handle;
         Norm      : constant String :=
           (if Dir_Path'Length > 0 and then Dir_Path (Dir_Path'Last) = '/'
            then Dir_Path else Dir_Path & "/");
         Query     : constant String :=
           (if Norm'Length > 1 and then Norm (Norm'Last) = '/'
               and then Dir_Of (Norm (Norm'First .. Norm'Last - 1))'Length > 0
            then Norm (Norm'First .. Norm'Last - 1)
            else Norm);
         Alb_Label : constant String := Last_Segment (Norm);
      begin
         if Total_Found >= MM.Max_Tracks or else Depth > 3 or else Norm'Length > 220 then
            return;
         end if;
         CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
         if not Loan_OK then
            return;
         end if;
         declare
            PView : String (Query'Range) with Import, Address => Loan.Base;
         begin
            PView := Query;
         end;
         Msg := FS.Open_Directory_Request (Query'Length);
         Tag := CuBit.Memory_Loans.Call_Lending
           (FS_Endpoint, Msg, Loan, Writable => False,
            Deadline => CuBit.Messages.Deadline_After (4_000));
         if Tag.label /= FS.REPLY_OK then
            CuBit.Memory_Loans.Close (Loan);
            return;
         end if;
         Dir := FS.Directory_Handle (Msg.words (0));
         Sub_Dirs := new Name_Arr;
         Files    := new Name_Arr;

         for Page_I in 1 .. 64 loop
            exit when File_Cnt >= Files.all'Last and then Sub_Cnt >= Sub_Dirs.all'Last;
            Msg := FS.Read_Directory_Page_Request (Dir, Include_Metadata => False);
            Tag := CuBit.Memory_Loans.Call_Lending
              (FS_Endpoint, Msg, Loan, Writable => True,
               Deadline => CuBit.Messages.Deadline_After (4_000));
            exit when Tag.label /= FS.REPLY_OK;
            declare
               Shared  : constant DP.Page with Import, Address => Loan.Base;
               Copy    : constant DP.Page := Shared;
               Valid, Ended, GotE : Boolean := False;
               Entries : DP.Entry_Count := 0;
               Used    : DP.Used_Bytes := DP.Header_Bytes;
               Resume, Stamp : Unsigned_64 := 0;
               Offset  : Natural := DP.Header_Bytes;
               Item    : DP.Facts;
               NameB   : DP.Name_Bytes;
               NameL   : DP.Name_Length := 0;
               NextOff : Natural := 0;
            begin
               DP.Check (Copy, Valid, Entries, Used, Ended, Resume, Stamp);
               pragma Unreferenced (Resume, Stamp);
               exit when not Valid;
               for E in 1 .. Entries loop
                  DP.Get (Copy, Offset, Used, Item, NameB, NameL, NextOff, GotE);
                  exit when not GotE;
                  if NameL > 0 then
                     declare
                        S : String (1 .. NameL);
                     begin
                        for K in 1 .. NameL loop
                           S (K) := Character'Val (NameB (K));
                        end loop;
                        if S (1) /= '.' and then S (1) /= '@' then
                           if Item.Kind = DP.Kind_File and then Is_Audio_Filename (S)
                             and then File_Cnt < Files.all'Last
                           then
                              File_Cnt := File_Cnt + 1;
                              Files.all (File_Cnt).Len := Natural'Min (NameL, 128);
                              Files.all (File_Cnt).Text (1 .. Files.all (File_Cnt).Len) :=
                                S (1 .. Files.all (File_Cnt).Len);
                           elsif Item.Kind = DP.Kind_Directory and then Depth < 3
                             and then Sub_Cnt < Sub_Dirs.all'Last
                           then
                              Sub_Cnt := Sub_Cnt + 1;
                              Sub_Dirs.all (Sub_Cnt).Len := Natural'Min (NameL, 128);
                              Sub_Dirs.all (Sub_Cnt).Text (1 .. Sub_Dirs.all (Sub_Cnt).Len) :=
                                S (1 .. Sub_Dirs.all (Sub_Cnt).Len);
                           end if;
                        end if;
                     end;
                  end if;
                  Offset := NextOff;
               end loop;
               exit when Ended;
            end;
         end loop;

         Msg := FS.Close_Directory_Request (Dir);
         declare
            Close_Tag : constant MessageTag :=
              capCall (FS_Endpoint, Msg, CuBit.Messages.Deadline_After (1_000));
            pragma Unreferenced (Close_Tag);
         begin
            null;
         end;
         CuBit.Memory_Loans.Close (Loan);

         --  Sort files alphabetically for proper track order.
         for I in 2 .. File_Cnt loop
            declare
               Key : constant Name_Slot := Files.all (I);
               J   : Natural := I - 1;
            begin
               while J >= 1
                 and then Files.all (J).Text (1 .. Files.all (J).Len) > Key.Text (1 .. Key.Len)
               loop
                  Files.all (J + 1) := Files.all (J);
                  J := J - 1;
               end loop;
               Files.all (J + 1) := Key;
            end;
         end loop;

         for I in 1 .. File_Cnt loop
            exit when Total_Found >= MM.Max_Tracks;
            declare
               BN   : constant String := Files.all (I).Text (1 .. Files.all (I).Len);
               Full : constant String := Norm & BN;
            begin
               if Full'Length <= 256 then
                  Total_Found := Total_Found + 1;
                  Found_Tracks.all (Total_Found).FLen := Full'Length;
                  Found_Tracks.all (Total_Found).Full (1 .. Full'Length) := Full;
                  Found_Tracks.all (Total_Found).BLen := BN'Length;
                  Found_Tracks.all (Total_Found).Base (1 .. BN'Length) := BN;
                  Found_Tracks.all (Total_Found).ALen := Natural'Min (Alb_Label'Length, 64);
                  if Found_Tracks.all (Total_Found).ALen > 0 then
                     Found_Tracks.all (Total_Found).Album (1 .. Found_Tracks.all (Total_Found).ALen) :=
                       Alb_Label (Alb_Label'First .. Alb_Label'First + Found_Tracks.all (Total_Found).ALen - 1);
                  end if;
               end if;
            end;
         end loop;

         --  Sort subdirectories alphabetically and recurse until Max_Tracks reached.
         for I in 2 .. Sub_Cnt loop
            declare
               Key : constant Name_Slot := Sub_Dirs.all (I);
               J   : Natural := I - 1;
            begin
               while J >= 1
                 and then Sub_Dirs.all (J).Text (1 .. Sub_Dirs.all (J).Len) > Key.Text (1 .. Key.Len)
               loop
                  Sub_Dirs.all (J + 1) := Sub_Dirs.all (J);
                  J := J - 1;
               end loop;
               Sub_Dirs.all (J + 1) := Key;
            end;
         end loop;

         for I in 1 .. Sub_Cnt loop
            exit when Total_Found >= MM.Max_Tracks;
            declare
               DN : constant String := Sub_Dirs.all (I).Text (1 .. Sub_Dirs.all (I).Len);
            begin
               Scan_Recursive (Norm & DN & "/", Depth + 1);
            end;
         end loop;

         Free_Names (Sub_Dirs);
         Free_Names (Files);
      end Scan_Recursive;

      Norm : constant String :=
        (if Folder_Path'Length > 0 and then Folder_Path (Folder_Path'Last) = '/'
         then Folder_Path else Folder_Path & "/");
   begin
      if not H.Valid (FS_Endpoint) or else Folder_Path'Length = 0 then
         MV.Set_Status (View, "Filesystem unavailable");
         return;
      end if;

      debugPrint ("music-app: scanning folder " & Norm & LF);
      Found_Tracks := new Track_Scan_Arr;
      Scan_Recursive (Norm, Depth => 0);

      if Total_Found = 0 then
         Free_Scan (Found_Tracks);
         debugPrint ("music-app: no MP3/FLAC/WAV/OGG found in " & Norm & LF);
         MV.Set_Status (View, "No MP3/FLAC/WAV/OGG files in " & Norm);
         return;
      end if;

      MM.Clear_Playlist (View.Model);
      MM.Set_Library_Folder (View.Model, Norm);
      View.Model.Active_Tab := MM.Tab_Local_Library;
      for I in 1 .. Total_Found loop
         Add_Inspected_File
           (Found_Tracks.all (I).Full (1 .. Found_Tracks.all (I).FLen),
            Found_Tracks.all (I).Base (1 .. Found_Tracks.all (I).BLen),
            Found_Tracks.all (I).Album (1 .. Found_Tracks.all (I).ALen));
      end loop;
      Free_Scan (Found_Tracks);

      debugPrint ("music-app: loaded" & Natural'Image (View.Model.Track_Count)
                  & " tracks from " & Norm & LF);
      if View.Model.Track_Count > 0 then
         MM.Select_Track (View.Model, 1, Auto_Play => True);
         MV.Set_Status (View, "Loaded" & Natural'Image (View.Model.Track_Count) & " tracks from " & Norm);
      end if;
   end Load_Folder_Tracks;

   procedure Load_Single_File (File_Path, Base_Name : String) is
      Dir : constant String := Dir_Of (File_Path);
      Alb : constant String := Last_Segment (Dir);
   begin
      if not Is_Audio_Filename (Base_Name) then
         MV.Set_Status (View, "Unsupported audio file: " & Base_Name);
         return;
      end if;
      MM.Clear_Playlist (View.Model);
      if Dir'Length > 0 then
         MM.Set_Library_Folder (View.Model, Dir);
      end if;
      View.Model.Active_Tab := MM.Tab_Local_Library;
      Add_Inspected_File (File_Path, Base_Name, Alb);
      if View.Model.Track_Count > 0 then
         MM.Select_Track (View.Model, 1, Auto_Play => True);
         MV.Set_Status (View, "Opened " & Base_Name);
      end if;
   end Load_Single_File;

   procedure Load_Selected_Files (Dir_Path : String; Count : Natural) is
      Alb   : constant String := Last_Segment (Dir_Path);
      Added : Natural := 0;
   begin
      if Count = 0 then
         return;
      end if;
      MM.Clear_Playlist (View.Model);
      if Dir_Path'Length > 0 then
         MM.Set_Library_Folder (View.Model, Dir_Path);
      end if;
      View.Model.Active_Tab := MM.Tab_Local_Library;
      for I in 1 .. Natural'Min (Count, MM.Max_Tracks) loop
         declare
            Base : constant String := FB.Selected_File_Name (I);
            Full : constant String := FB.Selected_File_Path (I);
         begin
            if Base'Length > 0 and then Full'Length > 0 and then Is_Audio_Filename (Base) then
               Add_Inspected_File (Full, Base, Alb);
               Added := Added + 1;
            end if;
         end;
      end loop;
      if Added > 0 and then View.Model.Track_Count > 0 then
         MM.Select_Track (View.Model, 1, Auto_Play => True);
         MV.Set_Status (View, "Loaded" & Natural'Image (Added) & " selected tracks");
      else
         MV.Set_Status (View, "No supported audio files selected");
      end if;
   end Load_Selected_Files;

   procedure Save_Stations_To_Config is
      Buf    : String (1 .. CuBit.Settings.Maximum_Text);
      Len    : Natural := 0;
      Ignore : CuBit.Settings.Change_Outcome;
      pragma Warnings (Off, Ignore);
   begin
      MM.Format_Stations_CCL (View.Model, Buf, Len);
      if Len > 0 and then Len <= CuBit.Settings.Maximum_Text then
         Stations_Setting.Write (CuBit.Settings.To_Text (Buf (1 .. Len)), Ignore);
      end if;
   end Save_Stations_To_Config;

   procedure Load_Default_Asset_Stations (Loaded : out Natural) is
      Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      LoanOK    : Boolean := False;
      Open_Rep  : FS.Open_Reply;
      Outcome   : FSC.Outcome_Kind := FSC.Service_Unavailable;
      Close_Out : FSC.Outcome_Kind := FSC.Service_Unavailable;
      Bytes_Rd  : Unsigned_64 := 0;
      Buf       : String (1 .. 8_192) := [others => ' '];
      Total     : Natural := 0;
   begin
      Loaded := 0;
      if not H.Valid (FS_Endpoint) then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (2, Loan, LoanOK);
      if not LoanOK then
         return;
      end if;
      FSC.Open_File
        (Target      => FS_Endpoint,
         Path        => Default_Asset_Path,
         Options     => FS.OPEN_READ_ONLY,
         Loan        => Loan,
         Reply       => Open_Rep,
         Outcome     => Outcome,
         Deadline_Ms => 2_000);
      if Outcome /= FSC.Done then
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;
      FSC.Read_At
        (Target      => FS_Endpoint,
         Handle      => Open_Rep.Handle,
         Offset      => 0,
         Count       => Unsigned_64 (Buf'Length),
         Loan        => Loan,
         Bytes_Read  => Bytes_Rd,
         Outcome     => Outcome,
         Deadline_Ms => 2_000);
      if Outcome = FSC.Done then
         Total := Natural (Unsigned_64'Min (Unsigned_64 (Buf'Length), Bytes_Rd));
         if Total > 0 then
            declare
               RView : constant String (1 .. Total) with Import, Address => Loan.Base;
            begin
               Buf (1 .. Total) := RView;
            end;
         end if;
      end if;
      FSC.Close_File
        (Target      => FS_Endpoint,
         Handle      => Open_Rep.Handle,
         Outcome     => Close_Out,
         Deadline_Ms => 1_000);
      pragma Unreferenced (Close_Out);
      CuBit.Memory_Loans.Close (Loan);

      if Total > 0 then
         MM.Parse_Stations_CCL (View.Model, Buf (1 .. Total), Replace => True, Loaded_Count => Loaded);
      end if;
   end Load_Default_Asset_Stations;

   procedure Load_Stations_On_Startup is
      R   : constant Stations_Setting.Reading := Stations_Setting.Read;
      Cnt : Natural := 0;
   begin
      if R.Kind = CuBit.Settings.Present then
         MM.Parse_Stations_CCL
           (View.Model, CuBit.Settings.Image (R.Item), Replace => True, Loaded_Count => Cnt);
         if Cnt > 0 then
            return;
         end if;
      end if;

      Load_Default_Asset_Stations (Cnt);
   end Load_Stations_On_Startup;

   procedure Publish_Now_Playing is
      Buf : String (1 .. 512);
      Len : Natural := 0;
   begin
      if Now_Playing_Outlet = CuBit.Streams.NO_STREAM then return; end if;
      Music_CCL.Format_Now_Playing_Outlet (View.Model, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Now_Playing_Outlet, Buf (1 .. Len) & LF);
      end if;
   end Publish_Now_Playing;

   procedure Sync_DSP_State is
   begin
      MS.Sync_DSP
        (View.Model.EQ, View.Model.Volume_Pct, View.Model.Muted, View.Model.Balance);
   end Sync_DSP_State;

   procedure Sync_Playback is
   begin
      Sync_DSP_State;
      if MM.Has_Active (View.Model) then
         declare
            T      : MM.Track_Entry renames View.Model.Tracks (View.Model.Active_Track);
            Target : constant String := MM.Track_Path (T);
            Same   : constant Boolean :=
              Active_Stream_Running
              and then Active_Target_Is_File = (not T.Is_Stream)
              and then Target'Length = Active_Target_Len
              and then Target = Active_Target_Path (1 .. Active_Target_Len);
         begin
            if View.Model.Status = MM.State_Playing then
               if not Same then
                  Active_Target_Len := Natural'Min (Target'Length, Active_Target_Path'Length);
                  Active_Target_Path := [others => ' '];
                  if Active_Target_Len > 0 then
                     Active_Target_Path (1 .. Active_Target_Len) :=
                       Target (Target'First .. Target'First + Active_Target_Len - 1);
                  end if;
                  Active_Target_Is_File := not T.Is_Stream;
                  Active_Stream_Running := True;
                  View.Model.Stream_Live := False;
                  if T.Is_Stream then
                     Cover_Loaded_Len := 0;
                     MV.Clear_Cover_Art (View);
                     MS.Tune_Live_URL (Target);
                     MV.Set_Status (View, "Connecting to " & AC.Image (T.Artist) & "...");
                  else
                     Load_Track_Artwork (Target);
                     MS.Play_Local_File
                       (Target,
                        Start_Sec => View.Model.Position_Ms / 1000,
                        Dur_Sec   => T.Duration_Sec);
                     MV.Set_Status (View, "Playing " & AC.Image (T.Title) & "...");
                  end if;
               else
                  MS.Set_Paused (False);
               end if;
            elsif View.Model.Status = MM.State_Paused then
               if Active_Stream_Running then
                  MS.Set_Paused (True);
               end if;
            else
               if Active_Stream_Running then
                  MS.Stop_Playback;
                  Active_Stream_Running := False;
               end if;
               View.Model.Stream_Live := False;
               Active_Target_Len := 0;
            end if;
         end;
      else
         if Active_Stream_Running then
            MS.Stop_Playback;
            Active_Stream_Running := False;
         end if;
         View.Model.Stream_Live := False;
         Active_Target_Len := 0;
         Cover_Loaded_Len := 0;
         MV.Clear_Cover_Art (View);
      end if;
   end Sync_Playback;

   procedure Sync_Window_Size is
      Want_Mini : constant Boolean :=
        not View.Model.Show_EQ and then not View.Model.Show_Playlist;
      OK        : Boolean := False;
      pragma Warnings (Off, OK);
   begin
      if Want_Mini and then not Is_Mini_Window then
         Saved_Full_Width  := Positive'Max (MIN_WIDTH, CuBit.UI.App.Width (Win));
         Saved_Full_Height := Positive'Max (520, CuBit.UI.App.Height (Win));
         Is_Mini_Window := True;
         CuBit.UI.App.Request_Size
           (Win, MV.MINI_WIDTH, MV.MINI_HEIGHT, MIN_WIDTH, MIN_HEIGHT, OK);
      elsif not Want_Mini and then Is_Mini_Window then
         Is_Mini_Window := False;
         CuBit.UI.App.Request_Size
           (Win, Saved_Full_Width, Saved_Full_Height, MIN_WIDTH, MIN_HEIGHT, OK);
      end if;
   end Sync_Window_Size;

   procedure Execute_Action (Act : MV.Host_Action) is
   begin
      case Act is
         when MV.Action_None =>
            null;
         when MV.Action_Now_Playing_Changed =>
            Sync_Playback;
            Publish_Now_Playing;
         when MV.Action_Seek =>
            if MM.Has_Active (View.Model)
              and then not View.Model.Tracks (View.Model.Active_Track).Is_Stream
            then
               declare
                  T : MM.Track_Entry renames View.Model.Tracks (View.Model.Active_Track);
               begin
                  if Active_Stream_Running then
                     MS.Seek_Local_Sec (View.Model.Position_Ms / 1000, T.Duration_Sec);
                  else
                     Sync_Playback;
                  end if;
               end;
            end if;
            Publish_Now_Playing;
         when MV.Action_Layout_Changed =>
            Sync_Window_Size;
         when MV.Action_Stations_Changed =>
            Save_Stations_To_Config;
            Sync_Playback;
            Publish_Now_Playing;
         when MV.Action_Open_Folder | MV.Action_Open_File =>
            if Is_Mini_Window and then not FB.Uses_Powerbox then
               declare
                  OK : Boolean := False;
                  pragma Unreferenced (OK);
               begin
                  Return_To_Mini_Picker := True;
                  Is_Mini_Window := False;
                  CuBit.UI.App.Request_Size
                    (Win, Saved_Full_Width, Saved_Full_Height, MIN_WIDTH, MIN_HEIGHT, OK);
               end;
            else
               Return_To_Mini_Picker := False;
            end if;
            FB.Open_Files_Or_Folder
              (Title          => "Open Music File(s) or Folder",
               Default_Folder => MM.Library_Folder (View.Model),
               Kind_Label     => "",
               Empty_Label    => "No audio files in this folder.",
               Selection      => FB.Multi_Selection,
               Filter         => FB.Make_Filter
                 ("Audio (*.mp3, *.flac, *.wav, *.ogg)", ".mp3,.flac,.wav,.ogg"));
         when MV.Action_Import_Stations =>
            if Is_Mini_Window and then not FB.Uses_Powerbox then
               declare
                  OK : Boolean := False;
                  pragma Unreferenced (OK);
               begin
                  Return_To_Mini_Picker := True;
                  Is_Mini_Window := False;
                  CuBit.UI.App.Request_Size
                    (Win, Saved_Full_Width, Saved_Full_Height, MIN_WIDTH, MIN_HEIGHT, OK);
               end;
            else
               Return_To_Mini_Picker := False;
            end if;
            FB.Open
              (Title          => "Import Radio Stations",
               Default_Folder => "@home/Music/",
               Kind_Label     => "",
               Empty_Label    => "No station playlist files in this folder.",
               Filter         => FB.Make_Filter
                 ("Playlists (*.ccl, *.m3u, *.pls)", ".ccl,.m3u,.pls"));
         when MV.Action_Reset_Stations =>
            declare
               Cnt : Natural := 0;
            begin
               Load_Default_Asset_Stations (Cnt);
               if Cnt > 0 then
                  Save_Stations_To_Config;
                  MV.Set_Status (View, "Restored" & Natural'Image (Cnt) & " default stations & saved to Config");
               else
                  MV.Set_Status (View, "Default station asset not found");
               end if;
            end;
         when MV.Action_Export_M3U =>
            declare
               Buf : String (1 .. 2048);
               Len : Natural := 0;
            begin
               MM.Export_M3U (View.Model, Buf, Len);
               MV.Set_Status (View, "Exported #EXTM3U playlist (" & Trim_Nat (Len) & " bytes)");
               Publish_Now_Playing;
            end;
         when MV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0      : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C       : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds  : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors  : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act     : MV.Host_Action := MV.Action_None;
      Idle_St : CuBit.UI.State.UI_State;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      if FB.Is_Open then
         MV.Render (View, C, Idle_St, Controls, Bounds, Bounds, Colors, Act);
         Act := MV.Action_None;
         FB.Draw (C, Colors);
      else
         MV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      end if;
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= MV.Action_None then
         Pending_Action := Act;
      end if;
      Sync_DSP_State;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - T0);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Act     : MV.Host_Action := MV.Action_None;
      Handled : Boolean := False;
      Changed : Boolean := False;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         declare
            CW : constant Natural := CuBit.UI.App.Width (Win_Arg);
            CH : constant Natural := CuBit.UI.App.Height (Win_Arg);
         begin
            --  If the user manually drag-resized out of Mini Mode, keep
            --  Is_Mini_Window accurate so toggling EQ/PL later still resizes.
            if Is_Mini_Window and then CH > MV.MINI_HEIGHT + 40 then
               Is_Mini_Window := False;
               Saved_Full_Width  := Positive'Max (MIN_WIDTH, CW);
               Saved_Full_Height := Positive'Max (520, CH);
            elsif not Is_Mini_Window and then CH > MV.MINI_HEIGHT + 40 then
               Saved_Full_Width  := Positive'Max (MIN_WIDTH, CW);
               Saved_Full_Height := Positive'Max (520, CH);
            end if;
         end;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      elsif MV.Has_Open_Help (View) then
         if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
            MV.Handle_Help_Key (View, CuBit.UI.Input.Chord_Of (Event), Handled);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                           | CuBit.UI.App.INPUT_POINTER_DOWN
                           | CuBit.UI.App.INPUT_POINTER_UP
         then
            declare
               PA : constant CuBit.UI.Controls.Pointer_Action :=
                 (case Event.kind is
                     when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                     when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                     when others                          => CuBit.UI.Controls.Pointer_Move);
            begin
               MV.Handle_Help_Pointer
                 (View, PA, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Handled);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end;
         end if;
         return;
      elsif FB.Is_Open then
         FB.Handle_Input
           (Event, CuBit.UI.App.Width (Win_Arg), CuBit.UI.App.Height (Win_Arg), Handled);
         declare
            Picked : FB.Picked_Target;
            Got_P  : Boolean := False;
         begin
            FB.Take_Selection (Picked, Got_P);
            if Got_P then
               if Picked.Kind = FB.Selection_Folder and then Picked.Path_Len > 0 then
                  Load_Folder_Tracks (Picked.Path (1 .. Picked.Path_Len));
                  Sync_Playback;
                  Publish_Now_Playing;
               elsif Picked.Kind = FB.Selection_Files and then Picked.File_Count > 0 then
                  Load_Selected_Files
                    (Picked.Path (1 .. Picked.Path_Len), Picked.File_Count);
                  Sync_Playback;
                  Publish_Now_Playing;
               elsif Picked.Kind = FB.Selection_File and then Picked.Path_Len > 0 then
                  Load_Single_File
                    (Picked.Path (1 .. Picked.Path_Len),
                     Picked.Name (1 .. Picked.Name_Len));
                  Sync_Playback;
                  Publish_Now_Playing;
               end if;
               Handled := True;
            end if;
         end;
         if not FB.Is_Open and then Return_To_Mini_Picker then
            Return_To_Mini_Picker := False;
            Sync_Window_Size;
            Handled := True;
         end if;
         if Handled then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         MV.Dismiss_Tooltip (View, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
         end if;
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            MV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then Changed := True; end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            MV.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Handled, Act);
            if Handled then Changed := True; end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         MV.Dismiss_Tooltip (View, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
         end if;
         declare
            X  : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y  : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            DY : constant Integer := CuBit.UI.Input.Pointer_Wheel_Delta (Event);
         begin
            MV.Handle_Wheel (View, X, Y, DY, Handled);
            if Handled then Changed := True; end if;
         end;
      elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                        | CuBit.UI.App.INPUT_POINTER_DOWN
                        | CuBit.UI.App.INPUT_POINTER_UP
      then
         declare
            X   : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y   : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, X, Y);
            PA  : constant CuBit.UI.Controls.Pointer_Action :=
              (case Event.kind is
                  when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                  when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                  when others                          => CuBit.UI.Controls.Pointer_Move);
         begin
            if Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               MV.Update_Tooltip_Pointer (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            else
               MV.Dismiss_Tooltip (View, Tip_Dmg);
            end if;
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
            end if;
            MV.Handle_Pointer (View, Controls, Hit, PA, Handled, Act);
            if Handled
              or else (Event.kind in CuBit.UI.App.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_POINTER_UP
                       and then CuBit.UI.Is_Empty (Dirty))
            then
               Changed := True;
            end if;
         end;
      end if;

      if Act = MV.Action_Close then
         Running := False;
         return;
      elsif Act /= MV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Sync_DSP_State;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due : constant Unsigned_64 := MV.Next_Tooltip_Deadline (View);
      Play_Due : Unsigned_64 := 0;
   begin
      if Pending_Action /= MV.Action_None then
         return 1;
      end if;
      if View.Model.Status = MM.State_Playing then
         Play_Due := (if Last_Tick_Ms = 0 then Now + 33 else Last_Tick_Ms + 33);
      end if;
      if Play_Due = 0 then
         return Tip_Due;
      elsif Tip_Due = 0 then
         return Play_Due;
      else
         return Unsigned_64'Min (Play_Due, Tip_Due);
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      DeltaM  : Positive := 33;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      MV.Tick_Tooltip (View, Now, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
      end if;
      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;

      if View.Model.Status = MM.State_Playing then
         if Last_Tick_Ms /= 0 and then Now > Last_Tick_Ms then
            DeltaM := Positive (Unsigned_64'Min (100, Now - Last_Tick_Ms));
         end if;
         Last_Tick_Ms := Now;

         Sync_DSP_State;

         declare
            Spec        : AC.Spectrum_State;
            St          : MS.Stream_State;
            Buf_Ms      : Natural;
            Underruns   : Unsigned_32;
            Has_Meta    : Boolean;
            Art, Tit    : AC.Text_64;
            Err_Msg     : AC.Text_64;
         begin
            MS.Poll_Status (Spec, St, Buf_Ms, Underruns, Has_Meta, Art, Tit, Err_Msg);
            View.Model.Spectrum    := Spec;
            View.Model.Stream_Live := (St = MS.State_Live);

            if Has_Meta then
               MM.Apply_Stream_Metadata (View.Model, AC.Image (Art), AC.Image (Tit));
               Publish_Now_Playing;
            end if;

            if St = MS.State_Live then
               View.Model.Position_Ms := View.Model.Position_Ms + DeltaM;
            end if;

            if St /= Last_Net_State or else Has_Meta or else St = MS.State_Buffering then
               Last_Net_State := St;
               case St is
                  when MS.State_Connecting =>
                     if MM.Has_Active (View.Model) then
                        MV.Set_Status (View, "Connecting via TLS to " & AC.Image (View.Model.Tracks (View.Model.Active_Track).Album) & "...");
                     else
                        MV.Set_Status (View, "Connecting via TLS...");
                     end if;
                  when MS.State_Buffering =>
                     declare
                        Fmt_S : constant String :=
                          (if MM.Has_Active (View.Model)
                           then AC.Format_Tag (View.Model.Tracks (View.Model.Active_Track).Format)
                           else "Audio");
                     begin
                        MV.Set_Status
                          (View, "Buffering live " & Fmt_S & " (" & Trim_Nat (Buf_Ms) & " ms)...");
                     end;
                  when MS.State_Live =>
                     MV.Clear_Stream_Error (View);
                     MV.Clear_Status (View);
                  when MS.State_Ended =>
                     if View.Model.Repeat and then MM.Has_Active (View.Model) then
                        Active_Stream_Running := False;
                        View.Model.Position_Ms := 0;
                        Sync_Playback;
                     elsif View.Model.Track_Count > 1
                       and then View.Model.Active_Track < View.Model.Track_Count
                     then
                        MM.Next_Track (View.Model);
                        Active_Stream_Running := False;
                        Sync_Playback;
                        Publish_Now_Playing;
                     else
                        MM.Stop (View.Model);
                        Sync_Playback;
                        Publish_Now_Playing;
                     end if;
                  when MS.State_Error =>
                     MV.Set_Stream_Error (View, "Stream error: " & AC.Image (Err_Msg));
                  when MS.State_Paused | MS.State_Idle =>
                     null;
               end case;
            end if;
            pragma Unreferenced (Underruns);
         end;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      else
         Last_Tick_Ms := 0;
      end if;
   end On_Deadline;

   procedure Consume_File_Browser_Selection (Consumed : out Boolean) is
      Picked : FB.Picked_Target;
      Got_P  : Boolean := False;
   begin
      Consumed := False;
      FB.Take_Selection (Picked, Got_P);
      if Got_P then
         if Picked.Kind = FB.Selection_Folder and then Picked.Path_Len > 0 then
            Load_Folder_Tracks (Picked.Path (1 .. Picked.Path_Len));
            Sync_Playback;
            Publish_Now_Playing;
         elsif Picked.Kind = FB.Selection_Files and then Picked.File_Count > 0 then
            Load_Selected_Files
              (Picked.Path (1 .. Picked.Path_Len), Picked.File_Count);
            Sync_Playback;
            Publish_Now_Playing;
         elsif Picked.Kind = FB.Selection_File and then Picked.Path_Len > 0 then
            Load_Single_File
              (Picked.Path (1 .. Picked.Path_Len),
               Picked.Name (1 .. Picked.Name_Len));
            Sync_Playback;
            Publish_Now_Playing;
         end if;
         Consumed := True;
      end if;
   end Consume_File_Browser_Selection;

   procedure On_Activity
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Loaded      : FB.Loaded_File;
      Got_File    : Boolean := False;
      Dlg_Updated : Boolean := False;
      Got_Pick    : Boolean := False;
   begin
      FB.Poll_Activity (Loaded, Got_File, Dlg_Updated);
      if Got_File and then Loaded.Ok and then Loaded.Data /= null and then Loaded.Length > 0 then
         declare
            Text : String (1 .. Loaded.Length);
            Added_Cnt : Natural := 0;
         begin
            for I in 1 .. Loaded.Length loop
               Text (I) := Character'Val (Loaded.Data.all (I));
            end loop;
            MM.Import_Stations_Text (View.Model, Text, Added_Cnt);
            if Added_Cnt > 0 then
               Save_Stations_To_Config;
               MV.Set_Status
                 (View, "Imported" & Natural'Image (Added_Cnt) & " stations from "
                  & Loaded.Name (1 .. Loaded.Name_Len) & " & saved to Config");
            else
               MV.Set_Status (View, "No new https:// stations found in " & Loaded.Name (1 .. Loaded.Name_Len));
            end if;
         end;
         FB.Free_Bytes (Loaded.Data);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      else
         Consume_File_Browser_Selection (Got_Pick);
         if Got_Pick or else Dlg_Updated then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;
      if not FB.Is_Open and then Return_To_Mini_Picker then
         Return_To_Mini_Picker := False;
         Sync_Window_Size;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Activity;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      On_Activity   => On_Activity,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Mixer_EP     : constant H.Endpoint := Unwrap_Endpoint (Startup.Mixer);
   TLS_EP       : constant H.Endpoint := Unwrap_Endpoint (Startup.Tls);
   FS_EP        : constant H.Endpoint := Unwrap_Endpoint (Startup.Filesystem);
   Picker_EP    : constant H.Endpoint := Unwrap_Endpoint (Startup.File_Picker);
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("music-app: starting CuBit Amp" & LF);
   CuBit.Logging.Announce ("music-app: started", Announced, Startup.Logstore);

   MV.Initialize (View, Seed_Demo => False);
   --  Start in classic compact Winamp Mini Player mode (W / E / P expands).
   View.Model.Show_EQ       := False;
   View.Model.Show_Playlist := False;
   Is_Mini_Window           := True;
   Saved_Full_Width         := MV.FULL_WIDTH;
   Saved_Full_Height        := MV.FULL_HEIGHT;
   FS_Endpoint := FS_EP;
   FB.Start (FS_EP, Picker_EP);
   Load_Stations_On_Startup;
   if H.Valid (Mixer_EP) then
      CuBit.Audio.Bind (Mixer_EP);
      Audio_Stream := CuBit.Audio.open (48000, 2, CuBit.Audio.DIRECTION_OUTPUT);
      View.Model.Mixer_Online := (Audio_Stream /= CuBit.Audio.NULL_STREAM);
   end if;

   MS.Start (TLS_EP, FS_EP, Audio_Stream);
   Sync_DSP_State;

   Now_Playing_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.music.now-playing");
   Publish_Now_Playing;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title            => "CuBit Amp - Music Player",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT,
      preferred_size   => True);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("music-app: failed to open window" & LF);
      MS.Stop_All;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   FB.Stop;
   CuBit.UI.App.Close (Win);
   MS.Stop_All;
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
