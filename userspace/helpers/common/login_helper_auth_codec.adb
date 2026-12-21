------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared pure-SPARK Login Helper request wire decoder (SEC-029.7).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Login_Helper_Auth_Codec with
   SPARK_Mode => On
is
   function Has_No_Control_Bytes (Line : Byte_Array; Len : Natural) return Boolean is
   begin
      for I in 0 .. Len - 1 loop
         if Line (I) = 0 or else Line (I) = 13 or else Line (I) = 10 then
            return False;
         end if;
      end loop;
      return True;
   end Has_No_Control_Bytes;

   procedure Decode_Auth_Request
     (Raw   : in  Byte_Array;
      Proto : in  LHP.Login_Protocol;
      Req   : out Decoded_Auth_Request;
      OK    : out Boolean)
   is
      NLen : constant Natural := Natural (Raw (LHP.Auth_Off_Name_Len));
      ULen : constant Natural := Natural (Raw (LHP.Auth_Off_User_Len));
      TLen : constant Natural := Natural (Raw (LHP.Auth_Off_Tag_Len));
   begin
      Req := Empty_Auth_Request;
      OK  := False;

      for K in LHP.Auth_Off_Reserved .. LHP.Auth_Off_Name - 1 loop
         if Raw (K) /= 0 then
            return;
         end if;
      end loop;

      if NLen not in 1 .. LHP.Maximum_Secret_Name_Bytes
        or else ULen not in 1 .. LHP.Maximum_Username_Bytes
        or else TLen > LHP.Maximum_IMAP_Tag_Bytes
      then
         return;
      end if;

      Req.Proto    := Proto;
      Req.Name_Len := NLen;
      Req.User_Len := ULen;
      Req.Tag_Len  := TLen;

      for I in 1 .. NLen loop
         Req.Name (I) := Character'Val (Raw (LHP.Auth_Off_Name + (I - 1)));
      end loop;
      for I in 0 .. ULen - 1 loop
         Req.User (I) := Raw (LHP.Auth_Off_Username + I);
      end loop;
      for I in 0 .. TLen - 1 loop
         Req.Tag (I) := Raw (LHP.Auth_Off_IMAP_Tag + I);
      end loop;

      if not Valid_Auth_Request (Req) then
         Req := Empty_Auth_Request;
         return;
      end if;

      OK := True;
   end Decode_Auth_Request;

end Login_Helper_Auth_Codec;
