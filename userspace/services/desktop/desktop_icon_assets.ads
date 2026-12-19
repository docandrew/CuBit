--  Desktop's application icons (docs/cvif.md, docs/assets.md): the CVIF v1
--  vector icon pack applications.cvif in the read-only package
--  Assets/cubit-icons/<version>/, read once at startup before the first frame
--  (Desktop_Asset_Files), validated by SPARK-proved CuBit.CVIF.Codec, and
--  rasterized natively into Desktop_Icon_Store at every cached edge.
package Desktop_Icon_Assets is
   Package_Path : constant String := "cubit-icons/9/";
   File_Name    : constant String := "applications.cvif";

   --  Load the CVIF icon pack if it has not been tried.
   procedure Load;
end Desktop_Icon_Assets;
