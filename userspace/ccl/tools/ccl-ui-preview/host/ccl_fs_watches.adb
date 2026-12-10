--  Host stub for CCL_FS_Watches (used by Linux preview and hosted tests).
package body CCL_FS_Watches is
   Watched_Count : Natural := 0;

   procedure Ensure_Watched (Path : String) is
   begin
      if Path'Length > 0 then
         Watched_Count := Watched_Count + 1;
      end if;
   end Ensure_Watched;

   procedure Poll_Changed
     (Changed : out Boolean;
      Path    : out String;
      Length  : out Natural) is
   begin
      Changed := False;
      Path := [others => ' '];
      Length := 0;
   end Poll_Changed;

   function Active return Boolean is (Watched_Count > 0);

   procedure Clear is
   begin
      Watched_Count := 0;
   end Clear;
end CCL_FS_Watches;
