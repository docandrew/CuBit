pragma Ada_2022;
package body CCL_Snapshot_Commands is

   procedure Execute
     (Arguments : String;
      Output    : out String;
      Length    : out Natural)
   is
      pragma Unreferenced (Arguments);
      Msg : constant String := "snapshots.svc is only available on native CuBit";
   begin
      Output := [others => ' '];
      Length := Natural'Min (Msg'Length, Output'Length);
      Output (Output'First .. Output'First + Length - 1) := Msg (Msg'First .. Msg'First + Length - 1);
   end Execute;

end CCL_Snapshot_Commands;
