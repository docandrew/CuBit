with Interfaces; use Interfaces;
with CCL_Places;

--  Event-driven filesystem watches backed by CCL_Places's single process-wide
--  filesystem queue (Queue_Watch + Event_Connector + Server_Namespace_At).
package body CCL_FS_Watches is
   Maximum_Watches : constant := 12;
   type Watch_Slot is record
      Used     : Boolean := False;
      Watch_ID : Natural := 0;
      Path     : String (1 .. Maximum_Path) := [others => ' '];
      Length   : Natural range 0 .. Maximum_Path := 0;
   end record;

   Last_Namespace : Unsigned_32 := 0;
   Slots          : array (1 .. Maximum_Watches) of Watch_Slot := [others => <>];
   Watch_Count    : Natural := 0;

   function Dir_Of (Path : String) return String is
      Last_Slash : Natural := 0;
   begin
      if Path'Length = 0 then
         return "";
      end if;
      if Path'Length > 1 and then Path (Path'Last) = '/' then
         return Path (Path'First .. Path'Last - 1);
      end if;
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            Last_Slash := I;
            exit;
         end if;
      end loop;
      if Last_Slash > Path'First then
         return Path (Path'First .. Last_Slash - 1);
      end if;
      return Path;
   end Dir_Of;

   procedure Ensure_Watched (Path : String) is
      Watch_ID : Natural := 0;
      OK       : Boolean := False;
      Target   : constant String :=
        (if Path'Length > 1 and then Path (Path'Last) = '/'
         then Path (Path'First .. Path'Last - 1)
         else Path);
      Parent   : constant String := Dir_Of (Target);
   begin
      if Target'Length = 0 or else Target'Length > Maximum_Path then
         return;
      end if;
      for S of Slots loop
         if S.Used and then
           ((S.Length = Target'Length and then S.Path (1 .. S.Length) = Target)
            or else (Parent'Length > 0 and then S.Length = Parent'Length
                     and then S.Path (1 .. S.Length) = Parent))
         then
            return;
         end if;
      end loop;
      if Watch_Count >= Maximum_Watches then
         return;
      end if;
      declare
         Actual_Path : String (1 .. Maximum_Path) := [others => ' '];
         Actual_Len  : Natural := 0;
      begin
         CCL_Places.Watch_Directory (Target, Watch_ID, OK);
         if OK then
            Actual_Len := Target'Length;
            Actual_Path (1 .. Actual_Len) := Target;
         elsif Parent'Length > 0 and then Parent /= Target then
            CCL_Places.Watch_Directory (Parent, Watch_ID, OK);
            if OK then
               Actual_Len := Parent'Length;
               Actual_Path (1 .. Actual_Len) := Parent;
            end if;
         end if;
         if not OK then
            return;
         end if;
         if Last_Namespace = 0 then
            Last_Namespace := CCL_Places.Namespace_Generation;
         end if;
         for S of Slots loop
            if not S.Used then
               S := (Used => True, Watch_ID => Watch_ID,
                     Path => Actual_Path, Length => Actual_Len);
               Watch_Count := Watch_Count + 1;
               exit;
            end if;
         end loop;
      end;
   end Ensure_Watched;

   procedure Poll_Changed
     (Changed : out Boolean;
      Path    : out String;
      Length  : out Natural)
   is
      Got      : Boolean;
      Watch_ID : Natural;
      Now_NS   : Unsigned_32;
   begin
      Changed := False;
      Path := [others => ' '];
      Length := 0;
      if Watch_Count = 0 then
         return;
      end if;
      loop
         CCL_Places.Poll_Watch (Got, Watch_ID);
         exit when not Got;
         Changed := True;
         if Length = 0 and then Watch_ID > 0 then
            for S of Slots loop
               if S.Used and then S.Watch_ID = Watch_ID then
                  Length := Natural'Min (S.Length, Path'Length);
                  Path (Path'First .. Path'First + Length - 1) := S.Path (1 .. Length);
                  exit;
               end if;
            end loop;
         end if;
      end loop;
      Now_NS := CCL_Places.Namespace_Generation;
      if Now_NS /= 0 and then Now_NS /= Last_Namespace then
         Last_Namespace := Now_NS;
         Changed := True;
      end if;
   end Poll_Changed;

   function Active return Boolean is (Watch_Count > 0);

   procedure Clear is
   begin
      Slots := [others => <>];
      Watch_Count := 0;
      Last_Namespace := 0;
   end Clear;
end CCL_FS_Watches;
