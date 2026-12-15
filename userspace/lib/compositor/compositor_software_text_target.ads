with System;
with Compositor_Software_Text;
with Compositor_Formats;
-- Narrow target-mapping bridge. Actual writable mapping authority and absence
-- of physical aliases remain the output owner's obligations. Geometry, mask
-- selection, leases and painting are delegated to checked SPARK code.
package Compositor_Software_Text_Target with SPARK_Mode is
   package R renames Compositor_Software_Text;
   package F renames Compositor_Formats;
   use type F.Word, F.Byte_Count, System.Address;
   --  Match vulkan_device_storage's 16384-pixel axis ceiling rather than
   --  softpipe's legacy 4096/16384-byte cap so 4K padded strides and 5K/
   --  ultrawide outputs stay on native-density retained software text.
   function Supported (Target : F.Image; Capacity : F.Byte_Count; Screen : R.G.Output) return Boolean is
     (Target.Pixels /= System.Null_Address and then Target.Writable = 1 and then
      Target.Width = F.Word (Screen.Width) and then Target.Height = F.Word (Screen.Height) and then
      Target.Width in 1 .. 16384 and then Target.Height in 1 .. 16384 and then
      Target.Pitch in Target.Width * 4 .. 65536 and then Target.Pitch mod 4 = 0 and then
      Capacity >= F.Byte_Count (Target.Pitch) * F.Byte_Count (Target.Height));
   procedure Paint (S : in out R.State;
                    Target : F.Image; Capacity : F.Byte_Count; Key : R.C.Key;
                    Screen : R.G.Output; Origin : R.G.Logical_Point; Offset : R.Storage.L.Subpixel;
                    Damage : R.G.Physical_Rectangle; Tint : F.Word; Success : out Boolean)
     with Pre => R.Valid (S), Post => R.Valid (S);
end Compositor_Software_Text_Target;
