--  Compile-time inclusion of the target's immutable CVIF resource.
pragma Extensions_Allowed (All_Extensions);
with CuBit.CVIF.Codec;
package CuBit.UI.Symbols is
   package Codec renames CuBit.CVIF.Codec;
   Resource : constant String with External_Initialization => "stock.cvif";
   pragma Compile_Time_Error
     (String'Component_Size /= 8 or Codec.Byte_Array'Component_Size /= 8
      or Codec.Byte_Array'Alignment /= 1, "CVIF needs byte-addressable storage");
   Bytes : aliased constant Codec.Byte_Array (0 .. Resource'Length - 1)
     with Import, Address => Resource'Address;
end CuBit.UI.Symbols;
