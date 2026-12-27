--  Standalone more-info contextual-help bubble, backed by external
--  github.com/cubit-os/cvif (icons/cvif/symbols/more-info.cvif).
pragma Ada_2022;
with CVIF.Codec;
with CVIF_More_Info_Data;

package CuBit.UI.More_Info_Art is
   Bytes : CVIF.Codec.Byte_Array renames CVIF_More_Info_Data.Bytes.all;
end CuBit.UI.More_Info_Art;
