with CCL.Catalog;
package CCL.Interfaces.Workbench_UI with SPARK_Mode is
   -- SHA-256 of interfaces/workbench-ui.ccl-interface, not a provider signature.
   Descriptor_Digest : constant CCL.Catalog.Descriptor_Digest :=
     [16#41D9010DE488AAA5#,
      16#6E121FD9AA3CAFB0#,
      16#6E6E722BAC8CA21D#,
      16#84CBFA3BB0F53C33#];
   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);
end CCL.Interfaces.Workbench_UI;
