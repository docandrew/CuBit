------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Folder-at-a-time Photo & Media Viewer model implementation (photos.app,
--  APP-010.7) backed by CuBit.Image (APP-010.6).
------------------------------------------------------------------------------
pragma Ada_2022;
with Photos_Stock_Assets;

package body Photos_Model is
   use type Img.Decode_Status;

   --  Scratch pixel buffer for rotation & decode (allocated once, zero stack bloat)
   Scratch_Pix : Pix_Buf_Access := null;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      elsif Needle'Length > Haystack'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (I + J)) /= To_Lower (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Format_Size (Bytes : Natural) return String is
   begin
      if Bytes >= 1_048_576 then
         declare
            Tenths : constant Natural := (Bytes * 10) / 1_048_576;
         begin
            return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & " MB";
         end;
      elsif Bytes >= 1024 then
         return Trim_Nat (Bytes / 1024) & " KB";
      else
         return Trim_Nat (Bytes) & " B";
      end if;
   end Format_Size;

   ----------------------------------------------------------------------------
   --  Real Photographic Baseline JPEG Decoder (Photos_Stock_Assets -> CuBit.Image)
   ----------------------------------------------------------------------------
   procedure Decode_Stock_Full
     (Scene : Positive;
      Buf   : in out Img.Pixel_Buffer;
      OutW  : out Positive;
      OutH  : out Positive)
   is
      Idx  : constant Photos_Stock_Assets.Stock_Scene_Index :=
        (if Scene in Photos_Stock_Assets.Stock_Scene_Index then Scene else 1);
      Blob : constant Photos_Stock_Assets.Byte_Array_Access :=
        Photos_Stock_Assets.Full_JPEG (Idx);
      Info : Img.Image_Info;
   begin
      Img.Decode (Blob.all, Buf, Info);
      if Info.Status = Img.OK and then Info.Width > 0 and then Info.Height > 0 then
         OutW := Info.Width;
         OutH := Info.Height;
      else
         --  Defensive neutral dark slate fallback if decode ever fails
         OutW := 560;
         OutH := 350;
         Buf (0 .. OutW * OutH - 1) := [others => 16#FF1E_2430#];
      end if;
   end Decode_Stock_Full;

   procedure Decode_Stock_Thumb
     (Scene : Positive;
      Buf   : in out Img.Pixel_Buffer)
   is
      Idx  : constant Photos_Stock_Assets.Stock_Scene_Index :=
        (if Scene in Photos_Stock_Assets.Stock_Scene_Index then Scene else 1);
      Blob : constant Photos_Stock_Assets.Byte_Array_Access :=
        Photos_Stock_Assets.Thumb_JPEG (Idx);
      Info : Img.Image_Info;
   begin
      Img.Decode (Blob.all, Buf, Info);
      if Info.Status /= Img.OK or else Info.Width /= Thumb_W or else Info.Height /= Thumb_H then
         Buf (0 .. Thumb_Px - 1) := [others => 16#FF1E_2430#];
      end if;
   end Decode_Stock_Thumb;

   procedure Apply_Rotation
     (Src  : Img.Pixel_Buffer;
      W, H : Positive;
      Rot  : Natural;
      Dst  : out Img.Pixel_Buffer;
      OutW : out Positive;
      OutH : out Positive)
   is
      Tmp : Img.Pixel_Buffer renames Scratch_Pix.all;
   begin
      case Rot mod 4 is
         when 0 =>
            Dst (0 .. W * H - 1) := Src (0 .. W * H - 1);
            OutW := W; OutH := H;
         when 1 =>
            Img.Rotate_90_CW (Src, W, H, Dst);
            OutW := H; OutH := W;
         when 2 =>
            Img.Rotate_90_CW (Src, W, H, Tmp);
            Img.Rotate_90_CW (Tmp, H, W, Dst);
            OutW := W; OutH := H;
         when others =>
            Img.Rotate_90_CCW (Src, W, H, Dst);
            OutW := H; OutH := W;
      end case;
   end Apply_Rotation;

   procedure Populate_Slot
     (M     : in out Model_State;
      Slot  : Positive;
      P_Idx : Natural)
   is
   begin
      if P_Idx = 0 or else P_Idx > M.Total_Count or else not M.Photos (P_Idx).Active then
         M.Cache (Slot).Photo_Idx := 0;
         return;
      end if;
      declare
         P : Photo_Entry renames M.Photos (P_Idx);
      begin
         if M.Cache (Slot).Photo_Idx = P_Idx
           and then M.Cache (Slot).Rot_State = P.Rot_Quarter
         then
            return; -- already warm in prefetch cache!
         end if;
         if M.Cache (Slot).Pixels = null then
            M.Cache (Slot).Pixels := new Img.Pixel_Buffer (0 .. Max_Img_Px - 1);
         end if;
         if Scratch_Pix = null then
            Scratch_Pix := new Img.Pixel_Buffer (0 .. Max_Img_Px - 1);
         end if;

         if P.Scene_Kind > 0 then
            declare
               Base_W, Base_H : Positive;
               OW, OH         : Positive;
            begin
               if P.Rot_Quarter = 0 then
                  Decode_Stock_Full (P.Scene_Kind, M.Cache (Slot).Pixels.all, Base_W, Base_H);
                  M.Cache (Slot).W := Base_W;
                  M.Cache (Slot).H := Base_H;
               else
                  Decode_Stock_Full (P.Scene_Kind, Scratch_Pix.all, Base_W, Base_H);
                  declare
                     Tmp2 : constant Pix_Buf_Access := new Img.Pixel_Buffer (0 .. Max_Img_Px - 1);
                  begin
                     Tmp2.all (0 .. Base_W * Base_H - 1) := Scratch_Pix.all (0 .. Base_W * Base_H - 1);
                     Apply_Rotation (Tmp2.all, Base_W, Base_H, P.Rot_Quarter,
                                     M.Cache (Slot).Pixels.all, OW, OH);
                     M.Cache (Slot).W := OW;
                     M.Cache (Slot).H := OH;
                  end;
               end if;
            end;
         elsif P.Thumb_Ready and then P.Thumb /= null then
            --  Real image already decoded into thumbnail / cache when added
            null;
         end if;
         M.Cache (Slot).Photo_Idx := P_Idx;
         M.Cache (Slot).Rot_State := P.Rot_Quarter;
      end;
   end Populate_Slot;

   procedure Refresh_Prefetch (M : in out Model_State) is
   begin
      if not Has_Selection (M) then
         return;
      end if;
      declare
         Cur  : constant Natural := M.Visible (M.Selected_Pos);
         Prev : constant Natural :=
           (if M.Selected_Pos > 1 then M.Visible (M.Selected_Pos - 1) else 0);
         Next : constant Natural :=
           (if M.Selected_Pos < M.Visible_Count then M.Visible (M.Selected_Pos + 1) else 0);
      begin
         M.Cur_Slot := 2;
         Populate_Slot (M, 2, Cur);
         Populate_Slot (M, 1, Prev);
         Populate_Slot (M, 3, Next);
      end;
   end Refresh_Prefetch;

   function Sort_Label (Mode : Sort_Mode) return String is
     (case Mode is
         when Sort_Newest => "Newest",
         when Sort_Oldest => "Oldest",
         when Sort_Name   => "Name",
         when Sort_Size   => "Size");

   --  Normalize EXIF date ("2026:10:14 07:18:00" or "2026-10-14 07:18") to
   --  fixed-width lexicographically sortable key "YYYY-MM-DD HH:MM:SS".
   function Normalize_Date (Raw : String) return String is
      Res : String (1 .. 19) := "0000-00-00 00:00:00";
      L   : constant Natural := Natural'Min (Raw'Length, 19);
   begin
      for I in 1 .. L loop
         declare
            Ch : Character := Raw (Raw'First + I - 1);
         begin
            if (I = 5 or else I = 8) and then Ch = ':' then
               Ch := '-';
            end if;
            Res (I) := Ch;
         end;
      end loop;
      return Res;
   end Normalize_Date;

   function Starts_With_CI (S, Prefix : String) return Boolean is
   begin
      if Prefix'Length > S'Length then
         return False;
      end if;
      for I in 0 .. Prefix'Length - 1 loop
         if To_Lower (S (S'First + I)) /= To_Lower (Prefix (Prefix'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Starts_With_CI;

   function Matches_Query (P : Photo_Entry; Q : String) return Boolean is
      Date_Norm : constant String := Normalize_Date (Img.Image (P.EXIF.Date_Taken));
   begin
      if Q'Length = 0 then
         return True;
      end if;
      --  Explicit date range: "YYYY-MM..YYYY-MM" or "YYYY-MM-DD..YYYY-MM-DD"
      for I in Q'First .. Q'Last - 1 loop
         if Q (I) = '.' and then Q (I + 1) = '.' then
            declare
               Lo : constant String := Q (Q'First .. I - 1);
               Hi : constant String := Q (I + 2 .. Q'Last);
               Lo_OK : constant Boolean :=
                 (Lo'Length = 0) or else (Date_Norm (1 .. Natural'Min (19, Lo'Length)) >= Lo);
               Hi_OK : constant Boolean :=
                 (Hi'Length = 0) or else (Date_Norm (1 .. Natural'Min (19, Hi'Length)) <= Hi);
            begin
               return P.EXIF.Date_Taken.Len > 0 and then Lo_OK and then Hi_OK;
            end;
         end if;
      end loop;
      if Starts_With_CI (Q, "after:") and then Q'Length > 6 then
         declare
            Val : constant String := Q (Q'First + 6 .. Q'Last);
         begin
            return P.EXIF.Date_Taken.Len > 0
              and then Date_Norm (1 .. Natural'Min (19, Val'Length)) >= Val;
         end;
      elsif Starts_With_CI (Q, "before:") and then Q'Length > 7 then
         declare
            Val : constant String := Q (Q'First + 7 .. Q'Last);
         begin
            return P.EXIF.Date_Taken.Len > 0
              and then Date_Norm (1 .. Natural'Min (19, Val'Length)) <= Val;
         end;
      elsif Starts_With_CI (Q, "date:") and then Q'Length > 5 then
         declare
            Val : constant String := Q (Q'First + 5 .. Q'Last);
         begin
            return P.EXIF.Date_Taken.Len > 0 and then Contains_CI (Date_Norm, Val);
         end;
      end if;

      return Contains_CI (Img.Image (P.Filename), Q)
        or else Contains_CI (Img.Image (P.Tags), Q)
        or else Contains_CI (Img.Image (P.EXIF.Camera_Make), Q)
        or else Contains_CI (Img.Image (P.EXIF.Camera_Model), Q)
        or else Contains_CI (Img.Image (P.EXIF.Lens_Model), Q)
        or else Contains_CI (Date_Norm, Q);
   end Matches_Query;

   function Comes_Before (M : Model_State; A_Idx, B_Idx : Positive) return Boolean is
      A : Photo_Entry renames M.Photos (A_Idx);
      B : Photo_Entry renames M.Photos (B_Idx);
      DA : constant String := Normalize_Date (Img.Image (A.EXIF.Date_Taken));
      DB : constant String := Normalize_Date (Img.Image (B.EXIF.Date_Taken));
   begin
      case M.Sort is
         when Sort_Newest =>
            if DA /= DB then
               return DA > DB;
            else
               return Img.Image (A.Filename) < Img.Image (B.Filename);
            end if;
         when Sort_Oldest =>
            if DA /= DB then
               return DA < DB;
            else
               return Img.Image (A.Filename) < Img.Image (B.Filename);
            end if;
         when Sort_Name =>
            return Img.Image (A.Filename) < Img.Image (B.Filename);
         when Sort_Size =>
            if A.File_Bytes /= B.File_Bytes then
               return A.File_Bytes > B.File_Bytes;
            else
               return Img.Image (A.Filename) < Img.Image (B.Filename);
            end if;
      end case;
   end Comes_Before;

   procedure Rebuild_Filter (M : in out Model_State) is
      Q : constant String := Img.Image (M.Search_Query);
      Prev_Id : constant Natural :=
        (if Has_Selection (M) then M.Photos (M.Visible (M.Selected_Pos)).Id else 0);
      New_Sel : Natural := 0;
   begin
      M.Visible_Count := 0;
      for I in 1 .. M.Total_Count loop
         if M.Photos (I).Active and then Matches_Query (M.Photos (I), Q) then
            M.Visible_Count := M.Visible_Count + 1;
            M.Visible (M.Visible_Count) := I;
         end if;
      end loop;

      --  Insertion sort (stable, O(N) on already-sorted folders, zero alloc)
      for I in 2 .. M.Visible_Count loop
         declare
            Key : constant Natural := M.Visible (I);
            J   : Natural := I;
         begin
            while J > 1 and then Comes_Before (M, Key, M.Visible (J - 1)) loop
               M.Visible (J) := M.Visible (J - 1);
               J := J - 1;
            end loop;
            M.Visible (J) := Key;
         end;
      end loop;

      for Pos in 1 .. M.Visible_Count loop
         if M.Photos (M.Visible (Pos)).Id = Prev_Id then
            New_Sel := Pos;
            exit;
         end if;
      end loop;

      if M.Visible_Count = 0 then
         M.Selected_Pos := 0;
      elsif New_Sel > 0 then
         M.Selected_Pos := New_Sel;
      else
         M.Selected_Pos := 1;
      end if;
      Refresh_Prefetch (M);
   end Rebuild_Filter;

   procedure Seed_Entry
     (M        : in out Model_State;
      Filename : String;
      Fmt      : Img.Image_Format;
      Kind     : Media_Kind;
      Orig_W   : Natural;
      Orig_H   : Natural;
      Bytes    : Natural;
      Dur_S    : Natural;
      Make     : String;
      Model    : String;
      Lens     : String;
      Date_S   : String;
      Exp_S    : String;
      Ap_S     : String;
      ISO      : Natural;
      Focal    : Natural;
      Tags     : String;
      Scene    : Positive)
   is
      Idx : Natural;
   begin
      if M.Total_Count >= Max_Photos then
         return;
      end if;
      M.Total_Count := M.Total_Count + 1;
      Idx := M.Total_Count;
      declare
         P : Photo_Entry renames M.Photos (Idx);
      begin
         P.Active := True;
         P.Id := Idx;
         P.Kind := Kind;
         Img.Set_Text (P.Filename, Filename);
         P.Format := Fmt;
         P.Orig_W := Orig_W;
         P.Orig_H := Orig_H;
         P.File_Bytes := Bytes;
         P.Duration_S := Dur_S;
         P.EXIF.Has_EXIF := (Make'Length > 0);
         P.EXIF.Orientation := 1;
         Img.Set_Text (P.EXIF.Camera_Make, Make);
         Img.Set_Text (P.EXIF.Camera_Model, Model);
         Img.Set_Text (P.EXIF.Lens_Model, Lens);
         Img.Set_Text (P.EXIF.Date_Taken, Date_S);
         Img.Set_Text (P.EXIF.Exposure, Exp_S);
         Img.Set_Text (P.EXIF.Aperture, Ap_S);
         P.EXIF.ISO_Speed := ISO;
         P.EXIF.Focal_MM := Focal;
         Img.Set_Text (P.Tags, Tags);
         P.Scene_Kind := Scene;
         P.Thumb := new Thumb_Buf;
         declare
            Tmp_Thumb : Img.Pixel_Buffer (0 .. Thumb_Px - 1)
              with Import, Address => P.Thumb.all (0)'Address;
         begin
            Decode_Stock_Thumb (Scene, Tmp_Thumb);
         end;
         P.Thumb_Ready := True;
      end;
   end Seed_Entry;

   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True) is
   begin
      Img.Set_Text (M.Folder_Path, "@home/Pictures/Colorado");
      M.Total_Count := 0;
      Img.Set_Text (M.Search_Query, "");
      M.Visible_Count := 0;
      M.Selected_Pos := 0;
      M.Mode := Mode_Photo;
      M.Zoom := Zoom_Fit;
      M.Sort := Sort_Newest;
      M.Pan_X := 0;
      M.Pan_Y := 0;
      M.Show_Inspector := True;
      M.Slideshow_On := False;
      M.Cur_Slot := 2;
      Img.Set_Text (M.Wallpaper_Set, "");
      M.Revision := 1;

      if Scratch_Pix = null then
         Scratch_Pix := new Img.Pixel_Buffer (0 .. Max_Img_Px - 1);
      end if;
      for S in 1 .. 3 loop
         M.Cache (S).Photo_Idx := 0;
         M.Cache (S).Pixels := new Img.Pixel_Buffer (0 .. Max_Img_Px - 1);
      end loop;

      if Seed_Demo then
         Seed_Entry
           (M, "Alpine_Lake_Dawn.jpg", Img.Fmt_JPEG, Kind_Photo, 3840, 2160, 2_516_582, 0,
            "Fujifilm", "Fujifilm X-T5", "XF 16-55mm f/2.8", "2026-10-14 07:18",
            "1/250 s", "f/5.6", 160, 24, "mountain, lake, sunrise, pine, nature", 1);
         Seed_Entry
           (M, "Harbor_Sailboats.jpg", Img.Fmt_JPEG, Kind_Photo, 4032, 3024, 3_145_728, 0,
            "Sony", "Sony A7 IV", "FE 24-70mm f/2.8 GM", "2026-09-28 18:42",
            "1/640 s", "f/4.0", 100, 50, "boats, sailboat, harbor, ocean, sunset", 2);
         Seed_Entry
           (M, "Golden_Park_Walk.jpg", Img.Fmt_JPEG, Kind_Photo, 3600, 2400, 1_980_416, 0,
            "Nikon", "Nikon Zf", "NIKKOR Z 40mm f/2", "2026-10-05 16:12",
            "1/1000 s", "f/2.8", 200, 40, "dog, golden retriever, park, meadow, pet", 3);
         Seed_Entry
           (M, "Autumn_Forest_Trail.jpg", Img.Fmt_JPEG, Kind_Photo, 3600, 2400, 2_842_624, 0,
            "Fujifilm", "Fujifilm X-T5", "XF 50-140mm f/2.8", "2026-10-12 07:45",
            "1/160 s", "f/4.0", 250, 70, "forest, autumn, trail, trees, mountain", 4);
         Seed_Entry
           (M, "Red_Rock_Arch.jpg", Img.Fmt_JPEG, Kind_Photo, 4000, 2667, 2_890_112, 0,
            "Canon", "Canon EOS R6 II", "RF 15-35mm f/2.8L", "2026-08-19 17:42",
            "1/200 s", "f/8.0", 100, 18, "canyon, arch, desert, rocks, utah", 5);
         Seed_Entry
           (M, "Winter_Cabin_Snow.jpg", Img.Fmt_JPEG, Kind_Photo, 3840, 2160, 2_412_544, 0,
            "Fujifilm", "Fujifilm X-T5", "XF 23mm f/1.4", "2026-12-03 17:38",
            "1/40 s", "f/2.0", 800, 23, "cabin, snow, winter, dusk, mountain, trees", 6);
         Seed_Entry
           (M, "Pacific_Coast_Clip.mp4", Img.Fmt_JPEG, Kind_Video, 3840, 2160, 18_450_000, 24,
            "Apple", "iPhone 16 Pro", "Main 24mm f/1.78", "2026-09-14 06:52",
            "1/120 s", "f/1.8", 80, 24, "ocean, coast, beach, waves, video", 7);
         Seed_Entry
           (M, "Morning_Espresso.jpg", Img.Fmt_JPEG, Kind_Photo, 3000, 2000, 1_740_800, 0,
            "Sony", "Sony A7 IV", "FE 50mm f/1.4 GM", "2026-10-15 08:22",
            "1/125 s", "f/2.2", 400, 50, "coffee, espresso, latte, cafe, morning", 8);
         Rebuild_Filter (M);
      end if;
   end Initialize;

   procedure Add_Decoded_Image
     (M        : in out Model_State;
      Filename : String;
      Data     : Img.Byte_Array;
      Tags     : String;
      OK       : out Boolean)
   is
      Info : Img.Image_Info;
   begin
      OK := False;
      if M.Total_Count >= Max_Photos then
         return;
      end if;
      if Scratch_Pix = null then
         Scratch_Pix := new Img.Pixel_Buffer (0 .. Max_Img_Px - 1);
      end if;
      Img.Decode (Data, Scratch_Pix.all, Info);
      if Info.Status /= Img.OK or else Info.Width = 0 or else Info.Height = 0 then
         return;
      end if;

      M.Total_Count := M.Total_Count + 1;
      declare
         Idx : constant Positive := M.Total_Count;
         P   : Photo_Entry renames M.Photos (Idx);
      begin
         P.Active := True;
         P.Id := Idx;
         P.Kind := Kind_Photo;
         Img.Set_Text (P.Filename, Filename);
         P.Format := Info.Format;
         P.Orig_W := Info.Width;
         P.Orig_H := Info.Height;
         P.File_Bytes := Data'Length;
         P.EXIF := Info.EXIF;
         Img.Set_Text (P.Tags, Tags);
         P.Scene_Kind := 0;
         P.Thumb := new Thumb_Buf;
         declare
            Tmp_Thumb : Img.Pixel_Buffer (0 .. Thumb_Px - 1)
              with Import, Address => P.Thumb.all (0)'Address;
         begin
            Img.Resize_Bilinear (Scratch_Pix.all, Info.Width, Info.Height, Tmp_Thumb, Thumb_W, Thumb_H);
         end;
         P.Thumb_Ready := True;

         --  Place decoded pixels straight into Current cache slot
         M.Cache (2).Photo_Idx := Idx;
         M.Cache (2).Rot_State := 0;
         M.Cache (2).W := Info.Width;
         M.Cache (2).H := Info.Height;
         M.Cache (2).Pixels.all (0 .. Info.Width * Info.Height - 1) :=
           Scratch_Pix.all (0 .. Info.Width * Info.Height - 1);
      end;
      Rebuild_Filter (M);
      M.Selected_Pos := M.Visible_Count;
      M.Revision := M.Revision + 1;
      OK := True;
   end Add_Decoded_Image;

   procedure Set_Search (M : in out Model_State; Query : String) is
   begin
      Img.Set_Text (M.Search_Query, Query);
      Rebuild_Filter (M);
      M.Revision := M.Revision + 1;
   end Set_Search;

   procedure Set_Sort (M : in out Model_State; Mode : Sort_Mode) is
   begin
      M.Sort := Mode;
      Rebuild_Filter (M);
      M.Revision := M.Revision + 1;
   end Set_Sort;

   procedure Select_Visible (M : in out Model_State; Pos : Positive) is
   begin
      if Pos <= M.Visible_Count then
         M.Selected_Pos := Pos;
         M.Pan_X := 0;
         M.Pan_Y := 0;
         Refresh_Prefetch (M);
         M.Revision := M.Revision + 1;
      end if;
   end Select_Visible;

   procedure Step_Next (M : in out Model_State) is
   begin
      if M.Visible_Count = 0 then
         return;
      end if;
      if M.Selected_Pos < M.Visible_Count then
         M.Selected_Pos := M.Selected_Pos + 1;
      else
         M.Selected_Pos := 1;
      end if;
      M.Pan_X := 0;
      M.Pan_Y := 0;
      --  Rotate prefetch cache pointers so Next -> Current with ZERO copy!
      declare
         Old_Prev : constant Cache_Slot := M.Cache (1);
      begin
         M.Cache (1) := M.Cache (2);
         M.Cache (2) := M.Cache (3);
         M.Cache (3) := Old_Prev;
      end;
      Refresh_Prefetch (M);
      M.Revision := M.Revision + 1;
   end Step_Next;

   procedure Step_Prev (M : in out Model_State) is
   begin
      if M.Visible_Count = 0 then
         return;
      end if;
      if M.Selected_Pos > 1 then
         M.Selected_Pos := M.Selected_Pos - 1;
      else
         M.Selected_Pos := M.Visible_Count;
      end if;
      M.Pan_X := 0;
      M.Pan_Y := 0;
      declare
         Old_Next : constant Cache_Slot := M.Cache (3);
      begin
         M.Cache (3) := M.Cache (2);
         M.Cache (2) := M.Cache (1);
         M.Cache (1) := Old_Next;
      end;
      Refresh_Prefetch (M);
      M.Revision := M.Revision + 1;
   end Step_Prev;

   procedure Rotate_Active (M : in out Model_State; Clockwise : Boolean) is
      Idx : constant Natural := Active_Index (M);
   begin
      if Idx = 0 then
         return;
      end if;
      if Clockwise then
         M.Photos (Idx).Rot_Quarter := (M.Photos (Idx).Rot_Quarter + 1) mod 4;
      else
         M.Photos (Idx).Rot_Quarter := (M.Photos (Idx).Rot_Quarter + 3) mod 4;
      end if;
      --  Swap displayed original dimensions cleanly
      declare
         Tmp : constant Natural := M.Photos (Idx).Orig_W;
      begin
         M.Photos (Idx).Orig_W := M.Photos (Idx).Orig_H;
         M.Photos (Idx).Orig_H := Tmp;
      end;
      --  Rotate live decoded pixel buffer directly
      if M.Cache (2).Photo_Idx = Idx and then M.Cache (2).W > 0 and then M.Cache (2).H > 0 then
         declare
            CW : constant Positive := M.Cache (2).W;
            CH : constant Positive := M.Cache (2).H;
         begin
            if Clockwise then
               Img.Rotate_90_CW (M.Cache (2).Pixels.all, CW, CH, Scratch_Pix.all);
            else
               Img.Rotate_90_CCW (M.Cache (2).Pixels.all, CW, CH, Scratch_Pix.all);
            end if;
            M.Cache (2).Pixels.all (0 .. CW * CH - 1) := Scratch_Pix.all (0 .. CW * CH - 1);
            M.Cache (2).W := CH;
            M.Cache (2).H := CW;
            M.Cache (2).Rot_State := M.Photos (Idx).Rot_Quarter;
         end;
      end if;
      M.Revision := M.Revision + 1;
   end Rotate_Active;

   procedure Export_Active_PNG
     (M       : Model_State;
      Out_Buf : out Img.Byte_Array;
      Out_Len : out Natural;
      Status  : out Img.Decode_Status)
   is
   begin
      Out_Len := 0;
      if not Has_Selection (M)
        or else M.Cache (2).Pixels = null
        or else M.Cache (2).W = 0
        or else M.Cache (2).H = 0
      then
         Status := Img.Corrupt_Data;
         return;
      end if;
      Img.Encode_PNG (M.Cache (2).Pixels.all, M.Cache (2).W, M.Cache (2).H, Out_Buf, Out_Len, Status);
   end Export_Active_PNG;

   function Prefetched_Neighbors (M : Model_State) return Natural is
      C : Natural := 0;
   begin
      if M.Cache (1).Photo_Idx > 0 then C := C + 1; end if;
      if M.Cache (3).Photo_Idx > 0 then C := C + 1; end if;
      return C;
   end Prefetched_Neighbors;
end Photos_Model;
