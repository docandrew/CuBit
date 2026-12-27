--  Read-only access to the external stock.cvif pack from github.com/cubit-os/cvif.
--  External_Initialization lives in the body so consumers never re-read the
--  482 KiB binary during compilation and the fat-pointer bounds live statically
--  in read-only storage.
pragma Ada_2022;
with CVIF.Codec;

package CVIF_Stock_Data is
   pragma Elaborate_Body;
   type Pack_Access is access constant CVIF.Codec.Byte_Array;
   function Bytes return not null Pack_Access;
end CVIF_Stock_Data;
