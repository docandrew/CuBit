------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for photos.app (APP-010.7).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Image;

package body Photos_CCL is
   package PM  renames Photos_Model;
   package Img renames CuBit.Image;
   use type Img.Decode_Status;

   Max_PNG_Bytes : constant Positive := 2_097_152;
   type PNG_Buf_Access is access Img.Byte_Array (1 .. Max_PNG_Bytes);
   PNG_Scratch   : PNG_Buf_Access := null;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Append (Buf : in out String; Len : in out Natural; S : String) is
   begin
      for Ch of S loop
         exit when Len >= Buf'Last;
         Len := Len + 1;
         Buf (Len) := Ch;
      end loop;
   end Append;

   procedure Set_Reply
     (Result  : out RPC_Result;
      OK      : Boolean;
      Changed : Boolean;
      Text    : String)
   is
      L : Natural := 0;
   begin
      Result.OK := OK;
      Result.Changed := Changed;
      Result.Body_Text := [others => ' '];
      Append (Result.Body_Text, L, Text);
      Result.Body_Len := L;
   end Set_Reply;

   function Parse_Nat (S : String) return Natural is
      V : Natural := 0;
      Have : Boolean := False;
   begin
      for Ch of S loop
         if Ch in '0' .. '9' then
            Have := True;
            if V < 10_000 then
               V := V * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
            end if;
         elsif Have then
            exit;
         end if;
      end loop;
      return (if Have then V else 0);
   end Parse_Nat;

   procedure Dispatch
     (M      : in out Photos_Model.Model_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result)
   is
   begin
      if Op = "photos.list" then
         declare
            Buf : String (1 .. Max_Response_Len) := [others => ' '];
            L   : Natural := 0;
         begin
            for V_Idx in 1 .. M.Visible_Count loop
               declare
                  P : PM.Photo_Entry renames M.Photos (M.Visible (V_Idx));
               begin
                  if L > 0 then
                     Append (Buf, L, "" & ASCII.LF);
                  end if;
                  Append (Buf, L, Trim_Nat (V_Idx) & "|");
                  Append (Buf, L, Img.Image (P.Filename) & "|");
                  Append (Buf, L, Trim_Nat (P.Orig_W) & "x" & Trim_Nat (P.Orig_H) & "|");
                  Append (Buf, L, Img.Image (P.Tags));
               end;
            end loop;
            Result.OK := True;
            Result.Changed := False;
            Result.Body_Text := Buf;
            Result.Body_Len := L;
         end;

      elsif Op = "photos.search" then
         PM.Set_Search (M, Arg);
         Set_Reply
           (Result, True, True,
            "MATCHED|" & Trim_Nat (M.Visible_Count) & "/" & Trim_Nat (M.Total_Count));

      elsif Op = "photos.sort" then
         if Arg = "newest" then
            PM.Set_Sort (M, PM.Sort_Newest);
         elsif Arg = "oldest" then
            PM.Set_Sort (M, PM.Sort_Oldest);
         elsif Arg = "name" then
            PM.Set_Sort (M, PM.Sort_Name);
         elsif Arg = "size" then
            PM.Set_Sort (M, PM.Sort_Size);
         else
            Set_Reply (Result, False, False, "ERR|expected newest|oldest|name|size");
            return;
         end if;
         Set_Reply (Result, True, True, "SORTED|" & PM.Sort_Label (M.Sort));

      elsif Op = "photos.open" then
         declare
            N : constant Natural := Parse_Nat (Arg);
         begin
            if N >= 1 and then N <= M.Visible_Count then
               PM.Select_Visible (M, N);
               M.Mode := PM.Mode_Photo;
               Set_Reply
                 (Result, True, True,
                  "OPENED|" & Img.Image (M.Photos (PM.Active_Index (M)).Filename));
            else
               Set_Reply (Result, False, False, "ERR|index out of range");
            end if;
         end;

      elsif Op = "photos.next" then
         PM.Step_Next (M);
         if PM.Has_Selection (M) then
            Set_Reply (Result, True, True, "NEXT|" & Img.Image (M.Photos (PM.Active_Index (M)).Filename));
         else
            Set_Reply (Result, False, False, "ERR|empty folder");
         end if;

      elsif Op = "photos.prev" then
         PM.Step_Prev (M);
         if PM.Has_Selection (M) then
            Set_Reply (Result, True, True, "PREV|" & Img.Image (M.Photos (PM.Active_Index (M)).Filename));
         else
            Set_Reply (Result, False, False, "ERR|empty folder");
         end if;

      elsif Op = "photos.zoom" then
         if Arg = "fit" then
            M.Zoom := PM.Zoom_Fit;
            Set_Reply (Result, True, True, "ZOOM|fit");
         elsif Arg = "100" then
            M.Zoom := PM.Zoom_100;
            Set_Reply (Result, True, True, "ZOOM|100%");
         elsif Arg = "200" then
            M.Zoom := PM.Zoom_200;
            Set_Reply (Result, True, True, "ZOOM|200%");
         elsif Arg = "grid" then
            M.Mode := PM.Mode_Grid;
            Set_Reply (Result, True, True, "MODE|grid");
         elsif Arg = "photo" then
            M.Mode := PM.Mode_Photo;
            Set_Reply (Result, True, True, "MODE|photo");
         else
            Set_Reply (Result, False, False, "ERR|expected fit|100|200|grid|photo");
         end if;

      elsif Op = "photos.rotate" then
         PM.Rotate_Active (M, Clockwise => (Arg /= "ccw"));
         if PM.Has_Selection (M) then
            declare
               P : PM.Photo_Entry renames M.Photos (PM.Active_Index (M));
            begin
               Set_Reply
                 (Result, True, True,
                  "ROTATED|" & Trim_Nat (P.Orig_W) & "x" & Trim_Nat (P.Orig_H));
            end;
         else
            Set_Reply (Result, False, False, "ERR|no selection");
         end if;

      elsif Op = "photos.info" then
         if not PM.Has_Selection (M) then
            Set_Reply (Result, False, False, "ERR|no selection");
         else
            declare
               P : PM.Photo_Entry renames M.Photos (PM.Active_Index (M));
            begin
               Set_Reply
                 (Result, True, False,
                  Img.Image (P.Filename) & "|"
                  & Img.Format_Name (P.Format) & "|"
                  & Trim_Nat (P.Orig_W) & "x" & Trim_Nat (P.Orig_H) & "|"
                  & Img.Image (P.EXIF.Camera_Model) & "|"
                  & Img.Image (P.EXIF.Exposure) & " " & Img.Image (P.EXIF.Aperture)
                  & " ISO " & Trim_Nat (P.EXIF.ISO_Speed) & "|"
                  & "tags=" & Img.Image (P.Tags));
            end;
         end if;

      elsif Op = "photos.export-png" then
         if PNG_Scratch = null then
            PNG_Scratch := new Img.Byte_Array (1 .. Max_PNG_Bytes);
         end if;
         declare
            Len : Natural := 0;
            St  : Img.Decode_Status;
         begin
            PM.Export_Active_PNG (M, PNG_Scratch.all, Len, St);
            if St = Img.OK then
               Set_Reply (Result, True, False, "EXPORTED|PNG|" & Trim_Nat (Len) & "B");
            else
               Set_Reply (Result, False, False, "ERR|export failed");
            end if;
         end;

      else
         Set_Reply (Result, False, False, "ERR|unknown op");
      end if;
   end Dispatch;

   procedure Format_Selection_Outlet
     (M      : Photos_Model.Model_State;
      Buffer : out String;
      Length : out Natural)
   is
      L : Natural := 0;
   begin
      Buffer := [others => ' '];
      if not PM.Has_Selection (M) then
         Append (Buffer, L, "PHOTO|0|0|none");
      else
         declare
            P : PM.Photo_Entry renames M.Photos (PM.Active_Index (M));
         begin
            Append (Buffer, L, "PHOTO|");
            Append (Buffer, L, Trim_Nat (M.Selected_Pos) & "/" & Trim_Nat (M.Visible_Count) & "|");
            Append (Buffer, L, Img.Image (P.Filename) & "|");
            Append (Buffer, L, Trim_Nat (P.Orig_W) & "x" & Trim_Nat (P.Orig_H) & "|");
            Append (Buffer, L, Img.Image (P.EXIF.Camera_Model) & "|");
            Append (Buffer, L, Img.Image (P.Tags));
         end;
      end if;
      Length := L;
   end Format_Selection_Outlet;
end Photos_CCL;
