with Interfaces;
with CuBit.Failures;
with CCL.Interfaces.Snapshots;

--  Platform backend for snapshots.* (CCL.Interfaces.Snapshots).
--  native/ uses CuBit.Snapshot_Client over snapshots-observer / snapshots-control.
--  host/ (Linux preview) returns Available = False.
package CCL_Snapshots is
   use Interfaces;

   function Available return Boolean;

   procedure Status
     (Current         : out Integer_64;
      Latest          : out Integer_64;
      Try_Active      : out Boolean;
      Try_Remaining_S : out Integer_64;
      Success         : out Boolean;
      Why             : out CuBit.Failures.Failure);

   procedure List
     (Entries : out CCL.Interfaces.Snapshots.Snapshot_Entry_Array;
      Count   : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Show
     (Number  : Integer_64;
      Text    : out String;
      Length  : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Diff
     (Target  : Integer_64;
      Text    : out String;
      Length  : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Record_Snap
     (Label   : String;
      OK      : out Boolean;
      Current : out Integer_64;
      Message : out String;
      Msg_Len : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Activate
     (Service     : String;
      Digest      : String;
      Try_Seconds : Integer_64;
      Label       : String;
      OK          : out Boolean;
      Current     : out Integer_64;
      Message     : out String;
      Msg_Len     : out Natural;
      Success     : out Boolean;
      Why         : out CuBit.Failures.Failure);

   procedure Switch
     (Target  : Integer_64;
      OK      : out Boolean;
      Current : out Integer_64;
      Message : out String;
      Msg_Len : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Confirm
     (OK      : out Boolean;
      Current : out Integer_64;
      Message : out String;
      Msg_Len : out Natural;
      Success : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Rollback
     (Try_Seconds : Integer_64;
      OK          : out Boolean;
      Current     : out Integer_64;
      Message     : out String;
      Msg_Len     : out Natural;
      Success     : out Boolean;
      Why         : out CuBit.Failures.Failure);

   procedure GC
     (Keep_Recent : Integer_64;
      OK          : out Boolean;
      Removed     : out Integer_64;
      Kept        : out Integer_64;
      Success     : out Boolean;
      Why         : out CuBit.Failures.Failure);

end CCL_Snapshots;
