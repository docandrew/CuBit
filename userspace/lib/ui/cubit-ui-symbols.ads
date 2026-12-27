--  Default CuBit stock icon pack, backed by external github.com/cubit-os/cvif
--  (icons/packs/stock.cvif).
--  Selective-embedding builds (tools/select_stock_icons.py) override this
--  unit with an application-specific subset pack.
pragma Ada_2022;
with CVIF.Codec;
with CVIF_Stock_Data;

package CuBit.UI.Symbols is
   type Pack_Access is access constant CVIF.Codec.Byte_Array;
   Bytes_Access : constant not null Pack_Access :=
     Pack_Access (CVIF_Stock_Data.Bytes);
   Bytes : CVIF.Codec.Byte_Array renames Bytes_Access.all;
end CuBit.UI.Symbols;
