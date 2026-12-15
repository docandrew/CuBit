------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  HTTPS / HTTP/1.1 persistent keep-alive server for CuBit Bridge (served over
--  TLS 1.3 on port 8445 alongside persistent binary CBRM frames).
------------------------------------------------------------------------------
pragma Ada_2022;
with Remote_Wire;

package Bridge_Server is

   --  Serve one persistent TLS 1.3 HTTPS connection whose first four decrypted
   --  bytes were already peeked as First_Four (matching Bridge_HTTP.Is_HTTP_Prefix).
   procedure Serve_HTTP_Connection
     (First_Four : String;
      Grants     : Remote_Wire.Grant_Set)
   with Pre => First_Four'Length = 4;

end Bridge_Server;
