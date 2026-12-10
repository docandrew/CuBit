--  Event-driven filesystem watches for live reactive CCL Console cells.
--  On CuBit (native/ccl_fs_watches.adb), subscribes to filesystem.svc via
--  CuBit.Filesystem_Sessions.Queue_Watch + Arm_Wake so directory/file edits
--  push invalidations straight to the console with zero polling timers.
package CCL_FS_Watches is
   Maximum_Path : constant := 256;

   --  Ensure the directory covering Path is watched (idempotent).
   procedure Ensure_Watched (Path : String);

   --  Drain queued filesystem change notifications. When Changed is True,
   --  Path (Path'First .. Path'First + Length - 1) names the watched directory
   --  that changed (Length = 0 when a broader namespace change occurred).
   procedure Poll_Changed
     (Changed : out Boolean;
      Path    : out String;
      Length  : out Natural);

   function Active return Boolean;
   procedure Clear;
end CCL_FS_Watches;
