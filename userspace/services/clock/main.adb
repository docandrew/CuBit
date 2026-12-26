pragma Ada_2022;
with Interfaces; use Interfaces;

with CuBit.Foundation;
with CuBit.Foundation.Service;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Protocols; use CuBit.Protocols;
with CuBit.Clocks;
with CuBit.Clock_Control;
with CuBit.Logging;
with CuBit.Log_Records;
with Wall_Clock;
with Startup;
with CuBit.Monotonic;

procedure Main is
   use ASCII;

   REPLY_OK    : constant Unsigned_32 := 16#F000#;
   REPLY_ERROR : constant Unsigned_32 := 16#F001#;
   MAX_CCL_MILLISECONDS : constant Unsigned_64 :=
     Unsigned_64 (Integer_64'Last);

   Logger : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);

   procedure Init_Clock (OK : out Boolean) is
      Submitted : Boolean;
      Entry_Value : constant CuBit.Log_Records.Decoded :=
        CuBit.Log_Records.Make ("clock: service ready");
   begin
      debugPrint ("clock: starting" & LF);
      Wall_Clock.Initialize;
      Wall_Clock.Publish;
      if Entry_Value.Success then
         CuBit.Logging.Emit (Logger, Entry_Value.Value, Submitted);
      end if;
      OK := True;
   end Init_Clock;

   procedure Handle_Clock_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Response : Message := NULL_MESSAGE;
      Now_Ms   : Unsigned_64;
      Ignore   : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Wall_Clock.Publish;
      if Request.tag.label = CLOCK_OP_MONOTONIC_MS and then
        Request.tag.length = 1 and then Request.words (0) = 0
      then
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Response.tag :=
           (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Response.words (0) := Unsigned_64'Min
           (Now_Ms, MAX_CCL_MILLISECONDS);
      elsif Request.tag.label = CuBit.Clock_Control.Submit_Sample then
         declare
            Candidate : CuBit.Clock_Control.Sample;
            Decoded : Boolean := False;
            Result : CuBit.Clock_Control.Outcome;
            Quality : CuBit.Clocks.Time_Quality;
            use type CuBit.Clock_Control.Outcome;
         begin
            if Request.authorityTag = CuBit.Clock_Control.Authority_Tag and then
              Request.tag.length = 4 and then Request.tag.protocol = 0 and then
              Request.tag.reserved = 0
            then
               CuBit.Clock_Control.Decode
                 ([Request.words (0), Request.words (1),
                   Request.words (2), Request.words (3)],
                  Candidate, Decoded);
            end if;
            if Decoded then
               Wall_Clock.Adjust (Candidate, Result, Quality);
               Wall_Clock.Publish;
               Response.tag :=
                 (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
               Response.words (0) :=
                 Unsigned_64 (CuBit.Clock_Control.Outcome'Enum_Rep (Result));
               Response.words (1) :=
                 Unsigned_64 (CuBit.Clocks.Time_Quality'Enum_Rep (Quality));
               debugPrint ((if Result = CuBit.Clock_Control.Stepped
                            then "clock: wall time set from sample"
                            else "clock: time sample rejected: " &
                                 CuBit.Clock_Control.Name (Result)) & LF);
            else
               debugPrint ("clock: adjustment denied" & LF);
               Response.tag :=
                 (label => REPLY_ERROR, length => 0, protocol => 0, ipc => <>, reserved => 0);
            end if;
         end;
      elsif Request.tag.label = CuBit.Clocks.Snapshot_Operation and then
        Request.tag.length = 0 and then Request.tag.protocol = 0 and then
        Request.tag.reserved = 0 and then Request.words = [0, 0, 0, 0]
      then
         Response := Wall_Clock.Snapshot;
      else
         Response.tag :=
           (label => REPLY_ERROR, length => 0, protocol => 0, ipc => <>, reserved => 0);
      end if;
      Ignore := reply (From, Response);
   end Handle_Clock_Request;

   procedure On_Clock_Registered is
   begin
      debugPrint ("clock: registered" & LF);
   end On_Clock_Registered;

   package Clock_Service is new CuBit.Foundation.Service
     (Service_Role        => CuBit.Foundation.Role_ID (DRIVER_CLOCK),
      Max_Carried_Handles => 0,
      Init                => Init_Clock,
      On_Registered       => On_Clock_Registered,
      Handle_Request      => Handle_Clock_Request,
      Quiesce             => CuBit.Foundation.Stateless_Exit);
begin
   Clock_Service.Run (Startup.Registration);
end Main;
