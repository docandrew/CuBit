pragma Ada_2022;
package body x86 is
   procedure Sync_Synchronize
     with Import, Convention => Intrinsic, External_Name => "__sync_synchronize";

   procedure storeFence is
   begin
      Sync_Synchronize;
   end storeFence;

   procedure memoryFence is
   begin
      Sync_Synchronize;
   end memoryFence;
end x86;
