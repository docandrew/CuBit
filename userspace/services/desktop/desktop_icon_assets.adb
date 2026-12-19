with Interfaces; use Interfaces;
with CuBit.CVIF.Codec;
with Desktop_Asset_Files;
with Desktop_Icon_Store;
with Desktop_Logs;

package body Desktop_Icon_Assets is
   package Store renames Desktop_Icon_Store;
   package Files renames Desktop_Asset_Files;
   package CC    renames CuBit.CVIF.Codec;
   use type Store.Status;

   LF : constant Character := Character'Val (10);

   --  The whole read ends by this deadline; startup never waits longer on
   --  the filesystem for icons.
   Load_Budget_Ms : constant := 1_000;
   Maximum_Bytes  : constant Unsigned_64 := Unsigned_64 (Store.Max_Pack_File_Bytes);

   function Reason (Error : CC.Decode_Status) return String is
     (case Error is
         when CC.OK                  => "ok",
         when CC.Too_Small           => "file too small",
         when CC.Too_Large           => "file exceeds pack limit",
         when CC.Bad_Magic           => "not a CVIF file",
         when CC.Unsupported_Version => "unsupported CVIF version",
         when CC.Bad_Kind            => "expected CVIF icon pack",
         when CC.Bad_Flags           => "invalid CVIF flags",
         when CC.Bad_Count           => "invalid icon or command count",
         when CC.Bad_Design_Units    => "invalid design units",
         when CC.Bad_Op              => "unknown CVIF op",
         when CC.Bad_Axis            => "invalid gradient axis",
         when CC.Bad_Coord           => "coordinate out of range",
         when CC.Bad_Radius          => "radius out of range",
         when CC.Bad_Stroke          => "stroke width out of range",
         when CC.Bad_Segment         => "invalid Bezier segment",
         when CC.Segment_Overflow    => "Bezier segment pool overflow",
         when CC.Truncated           => "truncated CVIF stream",
         when CC.Trailing_Bytes      => "trailing bytes after CVIF pack",
         when CC.Bad_Pack_Name       => "invalid pack entry name",
         when CC.Unsorted_Pack_Names => "unsorted pack directory",
         when CC.Bad_Codepoint       => "invalid Unicode codepoint",
         when CC.Bad_Pack_Layout     => "non-contiguous pack layout",
         when CC.Buffer_Too_Small    => "buffer too small",
         when CC.Invalid_Program     => "invalid icon program");

   function Wants_More return Boolean is (Store.Wants_More);
   procedure Read is new Files.Read (Feed => Store.Feed, Wants_More => Wants_More);

   procedure Load is
      Result   : Files.Read_Result;
      Path     : String (1 .. Files.Maximum_Path);
      Length   : Natural;
      Decoded  : Store.Load_Result;
      Fallback : constant String := "; drawing the fallback icon glyph";
   begin
      if Store.Current /= Store.Not_Loaded then
         return;
      end if;
      Store.Begin_Load;
      if Store.Current /= Store.Loading then
         Store.End_Load (True, Decoded);
         Desktop_Logs.Warn ("desktop: icons " & Package_Path & File_Name &
           " unavailable: no memory for the raster cache" & Fallback);
         return;
      end if;
      Read (Package_Path & File_Name, Maximum_Bytes, Load_Budget_Ms, Result, Path, Length);
      Store.End_Load (not Files.Read_Whole (Result), Decoded);
      declare
         Shown : constant String :=
           (if Length = 0 then Package_Path & File_Name else Path (1 .. Length));
      begin
         if Decoded.Loaded then
            Desktop_Logs.Write ("desktop: icons loaded " & Shown & " icons=" &
              Decoded.Icon_Count'Image & " bytes=" & Result.Bytes'Image &
              " ms=" & Result.Elapsed_Ms'Image & LF);
         elsif not Files.Read_Whole (Result) then
            Desktop_Logs.Warn ("desktop: icons " & Shown & " unavailable: " &
              Files.Describe (Result) & Fallback);
         elsif Decoded.Missing_Icon then
            Desktop_Logs.Warn ("desktop: icons " & Shown & " rejected: missing required Desktop_Icons entry" &
              Fallback);
         else
            Desktop_Logs.Warn ("desktop: icons " & Shown & " rejected: " &
              Reason (Decoded.Error) & Fallback);
         end if;
      end;
   end Load;
end Desktop_Icon_Assets;
