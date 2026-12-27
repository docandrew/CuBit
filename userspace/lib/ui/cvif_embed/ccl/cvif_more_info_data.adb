pragma Ada_2022;
pragma Extensions_Allowed (All_Extensions);

package body CVIF_More_Info_Data is
   Resource : constant String
     with External_Initialization => "../../../../../external/cvif/icons/cvif/symbols/more-info.cvif";
   pragma Compile_Time_Error
     (String'Component_Size /= 8 or CVIF.Codec.Byte_Array'Component_Size /= 8
      or CVIF.Codec.Byte_Array'Alignment /= 1,
      "CVIF needs byte-addressable storage");

   Storage : aliased constant CVIF.Codec.Byte_Array (0 .. Resource'Length - 1)
     with Import, Address => Resource'Address;

   Ref : constant not null Icon_Access := Storage'Unrestricted_Access;

   function Bytes return not null Icon_Access is (Ref);
end CVIF_More_Info_Data;
