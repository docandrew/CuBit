------------------------------------------------------------------------------
--  CuBit Auth
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK ISO/IEC 18004 QR Code (Version 6-L, 41x41 modules, up to 134
--  bytes) generator for standard otpauth:// OS Seal pairing URIs.
--
--  @description
--  Zero heap, zero C, zero I/O, fixed static matrix. Produces scannable
--  Version 6-L QR symbols (2 interleaved RS(86,68) blocks) compatible with
--  every standard authenticator app (1Password, Aegis, Yubico Authenticator,
--  Google/Apple Authenticator).
------------------------------------------------------------------------------
pragma Ada_2022;

package Auth_QR with
   SPARK_Mode => On,
   Pure
is
   Version        : constant := 6;
   Matrix_Size    : constant := 17 + 4 * Version; --  41x41 modules
   Max_Payload    : constant := 134;              --  Version 6-L Byte mode

   subtype Coord is Natural range 0 .. Matrix_Size - 1;
   type Module_Matrix is array (Coord, Coord) of Boolean;

   Empty_Matrix : constant Module_Matrix := [others => [others => False]];

   --  Encode ASCII/UTF-8 Payload into a Version 6-L QR Code matrix.
   --  True = dark module, False = light module. Callers should render at least
   --  a 4-module white quiet zone around the matrix.
   procedure Encode
     (Payload : String;
      Matrix  : out Module_Matrix;
      OK      : out Boolean)
   with
      Global => null,
      Pre    => Payload'Length <= 256,
      Post   => (if Payload'Length <= Max_Payload then OK else not OK);

end Auth_QR;
