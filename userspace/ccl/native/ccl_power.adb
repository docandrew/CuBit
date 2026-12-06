with Interfaces; use Interfaces;
with CuBit.CPU_Power;
with CuBit.Handles;
with CuBit.Messages;
with CCL_Native_Bindings;

--  power.* on CuBit: Read_Now on power.svc's power-sources endpoint
--  (CuBit.Power_Sources), then every page of every source against the
--  generation it answered; a snapshot that changed meanwhile is read again
--  (at most Attempts times).
package body CCL_Power is
   package PS renames CuBit.Power_Sources;
   use type CuBit.Messages.Call_Ending;

   Attempts : constant := 3;
   Next_Id : Unsigned_64 := 1;

   function Available return Boolean is
     (CuBit.Handles.Valid (CCL_Native_Bindings.Power_Sources)
      or else CuBit.Handles.Valid (CCL_Native_Bindings.Power_Profile));

   type Outcome is (Done, Changed, Failed);

   --  One call; Answered when power.svc replied with Label, the same id;
   --  Refused when it refused it (its reason in Msg's Refusal_Word).
   procedure Call (Msg : in out CuBit.Messages.Message; Label : Unsigned_32; Answered, Refused : out Boolean) is
      Id : constant Unsigned_64 := Msg.words (PS.Request_Word);
      Tag : CuBit.Messages.MessageTag;
      Replied : Boolean;
   begin
      Tag := CuBit.Messages.capCall
        (CCL_Native_Bindings.Power_Sources, Msg,
         CuBit.Messages.Deadline_After (PS.Answer_Budget_Milliseconds));
      Replied := CuBit.Messages.Ending_Of (Tag) = CuBit.Messages.Call_Answered
        and then Msg.words (PS.Reply_Request_Word) = Id;
      Answered := Replied and then Tag.label = Label;
      Refused := Replied and then Tag.label = PS.Refused_Label;
   end Call;

   function Request (Label : Unsigned_32; Length : Unsigned_8) return CuBit.Messages.Message is
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
   begin
      Msg.tag := (label => Label, length => Length, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (PS.Request_Word) := Next_Id;
      Next_Id := (if Next_Id = Unsigned_64'Last then 1 else Next_Id + 1);
      return Msg;
   end Request;

   procedure Read_Once
     (Sources : out PS.Source_Array; Count : out PS.Source_Count; Result : out Outcome;
      Why : out CuBit.Failures.Failure)
   is
      Msg : CuBit.Messages.Message := Request (PS.Summary_Label, PS.Summary_Request_Words);
      Answered, Refused, Valid : Boolean;
      Generation : Unsigned_64;
      Summary : PS.Summary;
   begin
      Sources := [others => (others => <>)];
      Count := 0;
      Result := Failed;
      Why := (others => <>);
      Msg.words (PS.Seen_Word) := 0;
      Msg.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Read_Now);
      Call (Msg, PS.Summary_Label, Answered, Refused);
      if not Answered or else Msg.words (PS.Generation_Word) = 0
        or else not PS.Valid_Summary (Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1))
      then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "power: power.svc did not answer its summary");
         return;
      end if;
      Generation := Msg.words (PS.Generation_Word);
      Summary := PS.To_Summary (Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1));
      for I in 1 .. Summary.Sources loop
         for P in PS.Page loop
            Msg := Request (PS.Source_Label, PS.Source_Request_Words);
            Msg.words (PS.Expected_Word) := Generation;
            Msg.words (PS.Index_Word) := Unsigned_64 (I);
            Msg.words (PS.Page_Word) := PS.Page'Enum_Rep (P);
            Call (Msg, PS.Source_Label, Answered, Refused);
            if not Answered then
               --  A refusal of the generation: the snapshot moved on.
               if Refused and then Msg.words (PS.Refusal_Word) = PS.Refusal'Enum_Rep (PS.Stale_Generation) then
                  Result := Changed;
               else
                  Why := CuBit.Failures.Failed
                    (CuBit.Failures.Unavailable, "power: power.svc did not answer a source's page");
               end if;
               return;
            end if;
            PS.Read_Page (P, [Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1)], Sources (I), Valid);
            if not Valid then
               Why := CuBit.Failures.Failed (CuBit.Failures.Refused, "power: power.svc sent a page it never writes");
               return;
            end if;
         end loop;
      end loop;
      Count := Summary.Sources;
      Result := Done;
   end Read_Once;

   procedure Read
     (Sources : out PS.Source_Array; Count : out PS.Source_Count;
      Success : out Boolean; Why : out CuBit.Failures.Failure)
   is
      Result : Outcome := Changed;
   begin
      Sources := [others => (others => <>)];
      Count := 0;
      Success := False;
      Why := (others => <>);
      if not CuBit.Handles.Valid (CCL_Native_Bindings.Power_Sources) then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted, "power: this program has no endpoint to power.svc's power sources",
            "the program's manifest must request (service ""power-sources"" ""power-sources"")");
         return;
      end if;
      for Attempt in 1 .. Attempts loop
         Read_Once (Sources, Count, Result, Why);
         exit when Result /= Changed;
      end loop;
      case Result is
         when Done => Success := True;
         when Changed =>
            Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "power: the sources kept changing while read");
         when Failed => null;
      end case;
   end Read;

   function Control_Endpoint return CuBit.Handles.Endpoint is
     (if CuBit.Handles.Valid (CCL_Native_Bindings.Power_Profile)
      then CCL_Native_Bindings.Power_Profile
      else CCL_Native_Bindings.Power);

   procedure Read_CPU
     (Info : out CCL.Interfaces.Power.CPU_Performance;
      Success : out Boolean; Why : out CuBit.Failures.Failure)
   is
      package CP renames CuBit.CPU_Power;
      package IP renames CCL.Interfaces.Power;
      EP  : constant CuBit.Handles.Endpoint :=
        (if CuBit.Handles.Valid (Control_Endpoint) then Control_Endpoint
         else CCL_Native_Bindings.Power_Sources);
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : CuBit.Messages.MessageTag;
   begin
      Info := (others => <>);
      Success := False;
      Why := (others => <>);
      if not CuBit.Handles.Valid (EP) then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "power: no power.svc endpoint");
         return;
      end if;
      Msg.tag := (label => CP.Get_Performance_Label, length => CP.Get_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Messages.capCall
        (EP, Msg, CuBit.Messages.Deadline_After (CP.Call_Budget_Milliseconds));
      if CuBit.Messages.Ending_Of (Tag) /= CuBit.Messages.Call_Answered
        or else Tag.label /= CP.Get_Performance_Label
        or else Tag.length /= CP.Get_Reply_Words
        or else not CP.ABI.Valid_Flags_Word (Msg.words (CP.ABI.Perf_Flags_Word))
      then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "power: power.svc did not answer CPU status");
         return;
      end if;
      declare
         Perf : constant CP.CPU_Performance_Info :=
           CP.ABI.Unpack_Performance
             (Msg.words (CP.ABI.Perf_Flags_Word),
              Msg.words (CP.ABI.Perf_Frequencies_Word),
              Msg.words (CP.ABI.Perf_Caps_Word),
              Msg.words (CP.ABI.Perf_Request_Word));
      begin
         Info :=
           (Profile       => (case Perf.Profile is
                                when CP.ABI.Efficiency  => IP.Efficiency,
                                when CP.ABI.Balanced    => IP.Balanced,
                                when CP.ABI.Performance => IP.Performance),
            HWP_Active    => Perf.HWP_Active,
            EPP_Supported => Perf.EPP_Supported,
            Turbo_Enabled => Perf.Turbo_Enabled,
            Effective_MHz => Natural (Perf.Effective_MHz),
            Base_MHz      => Natural (Perf.Base_MHz),
            Min_MHz       => Natural (Perf.Min_MHz),
            Max_MHz       => Natural (Perf.Max_MHz),
            Online_CPUs   => Natural (Perf.Online_CPUs));
         Success := True;
      end;
   end Read_CPU;

   procedure Set_CPU_Profile
     (Profile : CCL.Interfaces.Power.CPU_Profile;
      Status  : out CCL.Interfaces.Power.Profile_Status;
      Success : out Boolean; Why : out CuBit.Failures.Failure)
   is
      package CP renames CuBit.CPU_Power;
      package IP renames CCL.Interfaces.Power;
      EP  : constant CuBit.Handles.Endpoint := Control_Endpoint;
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : CuBit.Messages.MessageTag;
      Id  : constant Unsigned_64 := Next_Id;
   begin
      Status := IP.Unavailable;
      Success := False;
      Why := (others => <>);
      if not CuBit.Handles.Valid (EP) then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted, "power: no power-profile endpoint",
            "the program's manifest must request (service ""power-profile"" ""power-profile"")");
         return;
      end if;
      Next_Id := (if Next_Id = Unsigned_64'Last then 1 else Next_Id + 1);
      Msg.tag := (label => CP.Set_Profile_Label, length => CP.Set_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (CP.Request_Word) := Id;
      Msg.words (CP.Profile_Word) := CP.ABI.Profile_Word
        (case Profile is
           when IP.Efficiency  => CP.ABI.Efficiency,
           when IP.Balanced    => CP.ABI.Balanced,
           when IP.Performance => CP.ABI.Performance);
      Tag := CuBit.Messages.capCall
        (EP, Msg, CuBit.Messages.Deadline_After (CP.Call_Budget_Milliseconds));
      if CuBit.Messages.Ending_Of (Tag) /= CuBit.Messages.Call_Answered
        or else Tag.label /= CP.Set_Profile_Label
        or else Tag.length /= CP.Set_Reply_Words
        or else Msg.words (CP.Reply_Request_Word) /= Id
        or else not CP.Valid_Reply_Status (Msg.words (CP.Reply_Status_Word))
      then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "power: power.svc did not answer set-profile");
         return;
      end if;
      Status :=
        (case CP.To_Reply_Status (Msg.words (CP.Reply_Status_Word)) is
           when CP.Applied      => IP.Applied,
           when CP.Unavailable  => IP.Unavailable,
           when CP.Not_Approved => IP.Not_Approved,
           when CP.Malformed    => IP.Malformed);
      Success := True;
   end Set_CPU_Profile;
end CCL_Power;
