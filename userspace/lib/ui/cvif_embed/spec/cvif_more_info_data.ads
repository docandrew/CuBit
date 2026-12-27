--  Read-only access to the standalone more-info.cvif icon from github.com/cubit-os/cvif.
pragma Ada_2022;
with CVIF.Codec;

package CVIF_More_Info_Data is
   pragma Elaborate_Body;
   type Icon_Access is access constant CVIF.Codec.Byte_Array;
   function Bytes return not null Icon_Access;
end CVIF_More_Info_Data;
