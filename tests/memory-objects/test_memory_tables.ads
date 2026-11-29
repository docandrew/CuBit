-- A capability table for the In_Place tests (IPC revision 2, S3a): small
-- geometry (4 leaves), the kernel's element and its in-place rule.
-- Capability_Tables itself is proved in tests/capability-tables.
with Interfaces;
with Capabilities;
with Capability_Derivation;
with Capability_Tables;
with Fake_Pages;

package Test_Memory_Tables with SPARK_Mode is
   Small_Generation_Limit : constant := 3;
   Small_Leaves           : constant := 4;

   package Tables is new Capability_Tables
     (Element              => Capabilities.Capability,
      Empty_Element        => Capabilities.NULL_CAPABILITY,
      Generation_Limit     => Small_Generation_Limit,
      Leaves_Per_Directory => Small_Leaves,
      Allocate_Page        => Fake_Pages.Allocate_Page,
      Release_Page         => Fake_Pages.Release_Page,
      May_Replace          => Capability_Derivation.Replaceable);

   Owner : constant Interfaces.Unsigned_64 := 1;
end Test_Memory_Tables;
