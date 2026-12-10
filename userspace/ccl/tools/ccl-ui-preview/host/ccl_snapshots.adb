--  Linux preview stand-in: snapshots.* is absent without CuBit's snapshots.svc.
package body CCL_Snapshots is
   function Available return Boolean is (False);

   UNAVAILABLE_WHY : constant CuBit.Failures.Failure :=
     CuBit.Failures.Failed (CuBit.Failures.Unavailable, "snapshots: Linux preview has no snapshots.svc");

   procedure Status
     (Current, Latest : out Integer_64; Try_Active : out Boolean;
      Try_Remaining_S : out Integer_64; Success : out Boolean; Why : out CuBit.Failures.Failure) is
   begin
      Current := 0; Latest := 0; Try_Active := False; Try_Remaining_S := 0;
      Success := False; Why := UNAVAILABLE_WHY;
   end Status;

   procedure List
     (Entries : out CCL.Interfaces.Snapshots.Snapshot_Entry_Array;
      Count : out Natural; Success : out Boolean; Why : out CuBit.Failures.Failure) is
   begin
      Entries := [others => (others => <>)]; Count := 0; Success := False; Why := UNAVAILABLE_WHY;
   end List;

   procedure Show
     (Number : Integer_64; Text : out String; Length : out Natural;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Number);
   begin
      Text := [others => ' ']; Length := 0; Success := False; Why := UNAVAILABLE_WHY;
   end Show;

   procedure Diff
     (Target : Integer_64; Text : out String; Length : out Natural;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Target);
   begin
      Text := [others => ' ']; Length := 0; Success := False; Why := UNAVAILABLE_WHY;
   end Diff;

   procedure Record_Snap
     (Label : String; OK : out Boolean; Current : out Integer_64;
      Message : out String; Msg_Len : out Natural;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Label);
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := UNAVAILABLE_WHY;
   end Record_Snap;

   procedure Activate
     (Service, Digest : String; Try_Seconds : Integer_64; Label : String;
      OK : out Boolean; Current : out Integer_64;
      Message : out String; Msg_Len : out Natural;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Service, Digest, Try_Seconds, Label);
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := UNAVAILABLE_WHY;
   end Activate;

   procedure Switch
     (Target : Integer_64; OK : out Boolean; Current : out Integer_64;
      Message : out String; Msg_Len : out Natural;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Target);
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := UNAVAILABLE_WHY;
   end Switch;

   procedure Confirm
     (OK : out Boolean; Current : out Integer_64;
      Message : out String; Msg_Len : out Natural;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := UNAVAILABLE_WHY;
   end Confirm;

   procedure Rollback
     (Try_Seconds : Integer_64; OK : out Boolean; Current : out Integer_64;
      Message : out String; Msg_Len : out Natural;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Try_Seconds);
   begin
      OK := False; Current := 0; Message := [others => ' ']; Msg_Len := 0;
      Success := False; Why := UNAVAILABLE_WHY;
   end Rollback;

   procedure GC
     (Keep_Recent : Integer_64; OK : out Boolean; Removed, Kept : out Integer_64;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Keep_Recent);
   begin
      OK := False; Removed := 0; Kept := 0; Success := False; Why := UNAVAILABLE_WHY;
   end GC;
end CCL_Snapshots;
