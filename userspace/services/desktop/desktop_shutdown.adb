with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Handles;
with CuBit.Power_Requests;
with Desktop_Endpoints;

package body Desktop_Shutdown is
   package PR renames CuBit.Power_Requests;
   use type PR.Answer, PR.Stop_Stage;

   Poll_Interval_Ms : constant Unsigned_64 := 250;

   State : Phase := Closed;
   Requested_Mode : Mode := Shut_Down;
   Live_Stage : PR.Stop_Stage := PR.Stage_Idle;
   Started_Ms : Unsigned_64 := 0;
   Elapsed_Ms : Unsigned_64 := 0;
   Poll_Due_Ms : Unsigned_64 := 0;
   Request_Pending : Boolean := False;
   Next_Id : Unsigned_64 := 1;
   Last_Note : String (1 .. 80) := [others => ' '];
   Last_Length : Natural := 0;

   function Trim (S : String) return String is
     (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);

   function Current return Phase is (State);
   function Current_Mode return Mode is (Requested_Mode);
   function Current_Stage return PR.Stop_Stage is (Live_Stage);
   function Note return String is (Last_Note (1 .. Last_Length));
   function Next_Poll_Ms return Unsigned_64 is
     (if Request_Pending then Started_Ms + 16
      elsif State = Shutting_Down then Poll_Due_Ms
      else 0);
   function Has_Pending_Request return Boolean is (Request_Pending);
   function Started_At_Ms return Unsigned_64 is (Started_Ms);

   function Progress_Percent return Natural is
     (if State /= Shutting_Down then 0
      elsif Live_Stage = PR.Stage_Idle then 15
      else PR.Stage_Percent (Live_Stage));

   function Step_Label (Idx : Step_Index) return String is
     (case Idx is
         when 1 => "Closing open applications",
         when 2 => (if Requested_Mode = Restart
                    then "Preparing system restart"
                    else "Preparing ACPI power-off"),
         when 3 => "Stopping services & flushing disks",
         when 4 => (if Requested_Mode = Restart
                    then "Restarting hardware"
                    else "Powering off hardware"));

   function Step_State (Idx : Step_Index) return Step_Status is
      Stage_Rank : constant Natural :=
        (case Live_Stage is
            when PR.Stage_Idle               => 1,
            when PR.Stage_Stopping_Apps      => 1,
            when PR.Stage_Preparing_Firmware => 2,
            when PR.Stage_Stopping_Services  => 3,
            when PR.Stage_Final_Power        => 4,
            when PR.Stage_Halted             => 5);
   begin
      if Idx < Stage_Rank then
         return Step_Done;
      elsif Idx = Stage_Rank then
         return Step_Active;
      else
         return Step_Pending;
      end if;
   end Step_State;

   function Elapsed_Text return String is
      Tenths : constant Unsigned_64 := Elapsed_Ms / 100;
      Whole  : constant Unsigned_64 := Tenths / 10;
      Frac   : constant Unsigned_64 := Tenths mod 10;
   begin
      return "Elapsed: " & Trim (Unsigned_64'Image (Whole)) & "." &
             Trim (Unsigned_64'Image (Frac)) & "s";
   end Elapsed_Text;

   function Title_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shut down the computer?",
         when Restart   => "Restart the computer?");

   function Progress_Title_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shutting Down CuBitOS",
         when Restart   => "Restarting CuBitOS");

   function Refused_Title_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shut Down Refused",
         when Restart   => "Restart Refused");

   function Confirm_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shut Down",
         when Restart   => "Restart");

   function Progress_Text return String is
     (case Live_Stage is
         when PR.Stage_Stopping_Apps      => "Closing open applications...",
         when PR.Stage_Preparing_Firmware =>
           (if Requested_Mode = Restart then "Preparing system restart..."
            else "Preparing ACPI power-off (S5)..."),
         when PR.Stage_Stopping_Services  => "Stopping services & flushing disks...",
         when PR.Stage_Final_Power        =>
           (if Requested_Mode = Restart then "Restarting..." else "Powering off..."),
         when PR.Stage_Halted             => "System halted — safe to switch off.",
         when PR.Stage_Idle               =>
           (if Requested_Mode = Restart then "Restarting..." else "Shutting down..."));

   procedure Say (Text : String) is
   begin
      Last_Length := Natural'Min (Text'Length, Last_Note'Length);
      Last_Note (1 .. Last_Length) := Text (Text'First .. Text'First + Last_Length - 1);
   end Say;

   procedure Ask is
   begin
      if State in Closed | Refused then
         Requested_Mode := Shut_Down;
         State := Confirming;
         Live_Stage := PR.Stage_Idle;
         Elapsed_Ms := 0;
         Poll_Due_Ms := 0;
         debugPrint ("desktop: shut down: confirmation shown" & ASCII.LF);
      end if;
   end Ask;

   procedure Ask_Restart is
   begin
      if State in Closed | Refused then
         Requested_Mode := Restart;
         State := Confirming;
         Live_Stage := PR.Stage_Idle;
         Elapsed_Ms := 0;
         Poll_Due_Ms := 0;
         debugPrint ("desktop: restart: confirmation shown" & ASCII.LF);
      end if;
   end Ask_Restart;

   procedure Cancel is
   begin
      if State = Confirming then
         State := Closed;
         debugPrint ("desktop: power action cancelled; nothing sent" & ASCII.LF);
      end if;
   end Cancel;

   procedure Dismiss is
   begin
      if State = Refused then
         State := Closed;
      end if;
   end Dismiss;

   procedure Begin_Confirm is
   begin
      if State /= Confirming then
         return;
      end if;
      State := Shutting_Down;
      Live_Stage := PR.Stage_Stopping_Apps;
      Started_Ms := CuBit.Monotonic.Milliseconds;
      Elapsed_Ms := 0;
      Poll_Due_Ms := Started_Ms + Poll_Interval_Ms;
      Request_Pending := True;
   end Begin_Confirm;

   procedure Dispatch_Pending_Request (Changed : out Boolean) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Id : constant Unsigned_64 := Next_Id;
      Action : constant PR.Action :=
        (if Requested_Mode = Restart then PR.Restart else PR.Power_Off);
      Kind_Name : constant String :=
        (if Requested_Mode = Restart then "restart" else "shut down");
   begin
      Changed := False;
      if not Request_Pending then
         return;
      end if;
      Request_Pending := False;
      if not CuBit.Handles.Valid (Desktop_Endpoints.Power_Service) then
         State := Refused;
         Say ("power.svc is not running here");
         debugPrint ("desktop: " & Kind_Name & ": no power.svc endpoint" & ASCII.LF);
         Changed := True;
         return;
      end if;
      Next_Id := Next_Id + 1;
      Msg.tag := (label => PR.Request_Label, length => PR.Request_Words, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (PR.Request_Word) := Id;
      Msg.words (PR.Action_Word) := PR.Action'Enum_Rep (Action);
      Tag := capCall (Desktop_Endpoints.Power_Service, Msg, Deadline_After (PR.Answer_Budget_Milliseconds));
      if Ending_Of (Tag) = Call_Answered and then Tag.label = PR.Request_Label
        and then Msg.words (PR.Reply_Request_Word) = Id and then PR.Valid_Answer (Msg.words (PR.Answer_Word))
      then
         declare
            A : constant PR.Answer := PR.To_Answer (Msg.words (PR.Answer_Word));
         begin
            debugPrint ("desktop: " & Kind_Name & ": power.svc answered " & PR.Name (A) & ASCII.LF);
            if A = PR.Accepted then
               State := Shutting_Down;
               Live_Stage := PR.Stage_Stopping_Apps;
               Started_Ms := CuBit.Monotonic.Milliseconds;
               Elapsed_Ms := 0;
               Poll_Due_Ms := Started_Ms + Poll_Interval_Ms;
            else
               State := Refused;
               Say (Progress_Title_Text & " refused: " & PR.Name (A));
               Changed := True;
            end if;
         end;
      else
         State := Refused;
         Say ("power.svc did not answer");
         debugPrint ("desktop: " & Kind_Name & ": power.svc did not answer" & ASCII.LF);
         Changed := True;
      end if;
   end Dispatch_Pending_Request;

   procedure Confirm is
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      Begin_Confirm;
      Dispatch_Pending_Request (Ignore);
   end Confirm;

   procedure Poll_Status (Now_Ms : Unsigned_64; Changed : out Boolean) is
      Old_Stage  : constant PR.Stop_Stage := Live_Stage;
      Old_Tenths : constant Unsigned_64 := Elapsed_Ms / 100;
      Msg        : Message := NULL_MESSAGE;
      Tag        : MessageTag;
   begin
      Changed := False;
      if State /= Shutting_Down or else Now_Ms < Poll_Due_Ms then
         return;
      end if;
      Poll_Due_Ms := Now_Ms + Poll_Interval_Ms;
      if Started_Ms > 0 and then Now_Ms >= Started_Ms then
         Elapsed_Ms := Now_Ms - Started_Ms;
      end if;
      if CuBit.Handles.Valid (Desktop_Endpoints.Power_Service) then
         Msg.tag := (label => PR.Status_Label, length => PR.Status_Request_Words,
                     protocol => 0, ipc => <>, reserved => 0);
         Tag := capCall (Desktop_Endpoints.Power_Service, Msg,
                         Deadline_After (PR.Status_Budget_Milliseconds));
         if Ending_Of (Tag) = Call_Answered and then Tag.label = PR.Status_Label
           and then Tag.length >= PR.Status_Reply_Words
           and then PR.Valid_Stage (Msg.words (PR.Status_Stage_Word))
         then
            declare
               New_Stage : constant PR.Stop_Stage := PR.To_Stage (Msg.words (PR.Status_Stage_Word));
            begin
               if New_Stage /= PR.Stage_Idle then
                  Live_Stage := New_Stage;
               end if;
               if Msg.words (PR.Status_Elapsed_Word) > Elapsed_Ms then
                  Elapsed_Ms := Msg.words (PR.Status_Elapsed_Word);
               end if;
            end;
         end if;
      end if;
      Changed := (Live_Stage /= Old_Stage) or else (Elapsed_Ms / 100 /= Old_Tenths);
   end Poll_Status;
end Desktop_Shutdown;
