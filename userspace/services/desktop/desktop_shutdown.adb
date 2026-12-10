with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Power_Requests;
with Desktop_Endpoints;

package body Desktop_Shutdown is
   package PR renames CuBit.Power_Requests;
   use type PR.Answer;

   State : Phase := Closed;
   Requested_Mode : Mode := Shut_Down;
   Next_Id : Unsigned_64 := 1;
   Last_Note : String (1 .. 80) := [others => ' '];
   Last_Length : Natural := 0;

   function Current return Phase is (State);
   function Current_Mode return Mode is (Requested_Mode);
   function Note return String is (Last_Note (1 .. Last_Length));

   function Title_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shut down the computer?",
         when Restart   => "Restart the computer?");

   function Progress_Title_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shut Down",
         when Restart   => "Restart");

   function Refused_Title_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shut Down Refused",
         when Restart   => "Restart Refused");

   function Confirm_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shut Down",
         when Restart   => "Restart");

   function Progress_Text return String is
     (case Requested_Mode is
         when Shut_Down => "Shutting down...",
         when Restart   => "Restarting...");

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
         debugPrint ("desktop: shut down: confirmation shown" & ASCII.LF);
      end if;
   end Ask;

   procedure Ask_Restart is
   begin
      if State in Closed | Refused then
         Requested_Mode := Restart;
         State := Confirming;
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

   procedure Confirm is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Id : constant Unsigned_64 := Next_Id;
      Action : constant PR.Action :=
        (if Requested_Mode = Restart then PR.Restart else PR.Power_Off);
      Kind_Name : constant String :=
        (if Requested_Mode = Restart then "restart" else "shut down");
   begin
      if State /= Confirming then
         return;
      end if;
      if not CuBit.Handles.Valid (Desktop_Endpoints.Power_Service) then
         State := Refused;
         Say ("power.svc is not running here");
         debugPrint ("desktop: " & Kind_Name & ": no power.svc endpoint" & ASCII.LF);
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
            else
               State := Refused;
               Say (Progress_Title_Text & " refused: " & PR.Name (A));
            end if;
         end;
      else
         State := Refused;
         Say ("power.svc did not answer");
         debugPrint ("desktop: " & Kind_Name & ": power.svc did not answer" & ASCII.LF);
      end if;
   end Confirm;
end Desktop_Shutdown;
