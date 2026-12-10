with Interfaces;
with CCL.Interfaces.Authority;
with CuBit.Failures;

--  Platform backend for authority.* (CCL.Interfaces.Authority).
--  Implemented in native/ccl_authority.adb (CuBit procmgr IPC) and
--  tools/ccl-ui-preview/host/ccl_authority.adb (Linux preview).
package CCL_Authority is
   use Interfaces;

   function Available return Boolean;

   procedure List_Zones
     (Entries : out CCL.Interfaces.Authority.Zone_Entry_Array;
      Count   : out Natural;
      OK      : out Boolean;
      Why     : out CuBit.Failures.Failure);

   procedure Query_Self
     (Info : out CCL.Interfaces.Authority.Authority_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure);

   procedure Query_Pid
     (PID  : Integer_64;
      Info : out CCL.Interfaces.Authority.Authority_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure);

   procedure Query_Zone
     (Zone_Name : String;
      Info      : out CCL.Interfaces.Authority.Authority_Record;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure);

   procedure Create_Zone
     (Spec   : String;
      Report : out String;
      Length : out Natural;
      OK     : out Boolean;
      Why    : out CuBit.Failures.Failure);

   procedure Pause_Zone
     (Zone_Name : String;
      Report    : out String;
      Length    : out Natural;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure);

   procedure Resume_Zone
     (Zone_Name : String;
      Report    : out String;
      Length    : out Natural;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure);

   procedure Wipe_Zone
     (Zone_Name : String;
      Report    : out String;
      Length    : out Natural;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure);

   procedure Export_CCL
     (Zone_Name : String;
      Report    : out String;
      Length    : out Natural;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure);

end CCL_Authority;
