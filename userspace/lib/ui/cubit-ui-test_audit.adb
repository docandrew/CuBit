------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;

package body CuBit.UI.Test_Audit is
   use type System.Address;

   function Pixel_At (Base : System.Address; Pitch, X, Y : Natural) return Unsigned_32 is
      P : Unsigned_32 with Import, Address => Base + Storage_Offset (Y * Pitch + X * 4);
   begin
      return P and 16#00FF_FFFF#;
   end Pixel_At;

   function Region_Distinct_Colors
     (Base   : System.Address;
      Pitch  : Natural;
      Img_W  : Natural;
      Img_H  : Natural;
      Area   : Rect;
      Cap    : Positive := 32) return Natural
   is
      Limit  : constant Positive := Positive'Min (Cap, 64);
      Seen   : array (1 .. 64) of Unsigned_32 := [others => 0];
      Count  : Natural := 0;
      X0     : constant Natural := Natural'Min (Area.x, Img_W);
      Y0     : constant Natural := Natural'Min (Area.y, Img_H);
      X1     : constant Natural := Natural'Min (Area.x + Area.w, Img_W);
      Y1     : constant Natural := Natural'Min (Area.y + Area.h, Img_H);
   begin
      if Base = System.Null_Address or else Pitch < Img_W * 4
        or else X0 >= X1 or else Y0 >= Y1
      then
         return 0;
      end if;

      for Y in Y0 .. Y1 - 1 loop
         for X in X0 .. X1 - 1 loop
            declare
               C     : constant Unsigned_32 := Pixel_At (Base, Pitch, X, Y);
               Found : Boolean := False;
            begin
               for I in 1 .. Count loop
                  if Seen (I) = C then
                     Found := True;
                     exit;
                  end if;
               end loop;
               if not Found then
                  Count := Count + 1;
                  Seen (Count) := C;
                  if Count >= Limit then
                     return Count;
                  end if;
               end if;
            end;
         end loop;
      end loop;
      return Count;
   end Region_Distinct_Colors;

   function Region_Changed_Pixels
     (Before : System.Address;
      After  : System.Address;
      Pitch  : Natural;
      Img_W  : Natural;
      Img_H  : Natural;
      Area   : Rect) return Natural
   is
      Changed : Natural := 0;
      X0      : constant Natural := Natural'Min (Area.x, Img_W);
      Y0      : constant Natural := Natural'Min (Area.y, Img_H);
      X1      : constant Natural := Natural'Min (Area.x + Area.w, Img_W);
      Y1      : constant Natural := Natural'Min (Area.y + Area.h, Img_H);
   begin
      if Before = System.Null_Address or else After = System.Null_Address
        or else Pitch < Img_W * 4 or else X0 >= X1 or else Y0 >= Y1
      then
         return 0;
      end if;

      for Y in Y0 .. Y1 - 1 loop
         for X in X0 .. X1 - 1 loop
            if Pixel_At (Before, Pitch, X, Y) /= Pixel_At (After, Pitch, X, Y) then
               Changed := Changed + 1;
            end if;
         end loop;
      end loop;
      return Changed;
   end Region_Changed_Pixels;

   function Truncation_Summary return String is
      N   : constant Natural := Truncation_Count;
      Buf : String (1 .. 360) := [others => ' '];
      Len : Natural := 0;

      procedure Append (S : String) is
         K : constant Natural := Natural'Min (S'Length, Buf'Length - Len);
      begin
         if K > 0 then
            Buf (Len + 1 .. Len + K) := S (S'First .. S'First + K - 1);
            Len := Len + K;
         end if;
      end Append;
   begin
      if N = 0 then
         return "none";
      end if;
      for I in 1 .. Natural'Min (N, 4) loop
         if I > 1 then
            Append ("; ");
         end if;
         Append ("[" & Truncation_Sample (I) & "]");
      end loop;
      return Buf (1 .. Len);
   end Truncation_Summary;
end CuBit.UI.Test_Audit;
