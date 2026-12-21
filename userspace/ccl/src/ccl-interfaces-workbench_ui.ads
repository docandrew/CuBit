with CCL.Catalog;
package CCL.Interfaces.Workbench_UI with SPARK_Mode is
   -- SHA-256 of interfaces/workbench-ui.ccl-interface, not a provider signature.
   Descriptor_Digest : constant CCL.Catalog.Descriptor_Digest :=
     [16#3B19F7042A6125CB#,
      16#71A7F22625A96A5E#,
      16#A10317CB968B04BD#,
      16#233087D34E0CD434#];
   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);
end CCL.Interfaces.Workbench_UI;
