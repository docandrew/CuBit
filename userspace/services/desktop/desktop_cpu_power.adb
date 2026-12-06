------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.CPU_Power;
with CuBit.Handles;
with CuBit.Messages; use CuBit.Messages;
with Desktop_Endpoints;

package body Desktop_CPU_Power is
   package CP renames CuBit.CPU_Power;
   package DS renames Desktop_Settings;
   use type CP.Reply_Status;

   Next_Request_Id : Unsigned_64 := 1;

   function To_UI_Profile (P : CP.CPU_Profile) return DS.Power_Profile is
     (case P is
        when CP.ABI.Efficiency  => DS.Efficiency,
        when CP.ABI.Balanced    => DS.Balanced,
        when CP.ABI.Performance => DS.Performance);

   function To_ABI_Profile (P : DS.Power_Profile) return CP.CPU_Profile is
     (case P is
        when DS.Efficiency  => CP.ABI.Efficiency,
        when DS.Balanced    => CP.ABI.Balanced,
        when DS.Performance => CP.ABI.Performance);

   procedure Query
     (Source_Summary : String;
      Info           : out DS.Power_Info)
   is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      Info := (Source_Summary => DS.Line_Of (Source_Summary, Source_Summary'Length > 0),
               others         => <>);
      if not CuBit.Handles.Valid (Desktop_Endpoints.Power_Service) then
         return;
      end if;
      Msg.tag := (label => CP.Get_Performance_Label, length => CP.Get_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (Desktop_Endpoints.Power_Service, Msg,
                      Deadline_After (CP.Call_Budget_Milliseconds));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= CP.Get_Performance_Label
        or else Tag.length /= CP.Get_Reply_Words
        or else not CP.ABI.Valid_Flags_Word (Msg.words (CP.ABI.Perf_Flags_Word))
      then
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
           (Available          => True,
            HWP_Supported      => Perf.HWP_Supported,
            HWP_Active         => Perf.HWP_Active,
            EPP_Supported      => Perf.EPP_Supported,
            Turbo_Supported    => Perf.Turbo_Supported,
            Turbo_Enabled      => Perf.Turbo_Enabled,
            APERF_MPERF_Active => Perf.APERF_MPERF_Active,
            Active_Profile     => To_UI_Profile (Perf.Profile),
            Min_MHz            => Natural (Perf.Min_MHz),
            Base_MHz           => Natural (Perf.Base_MHz),
            Max_MHz            => Natural (Perf.Max_MHz),
            Effective_MHz      => Natural (Perf.Effective_MHz),
            Online_CPUs        => Natural (Perf.Online_CPUs),
            Source_Summary     => DS.Line_Of (Source_Summary, Source_Summary'Length > 0));
      end;
   end Query;

   procedure Set_Profile
     (Profile : DS.Power_Profile;
      Status  : out DS.Power_Save_Status)
   is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Id  : constant Unsigned_64 := Next_Request_Id;
   begin
      Status := DS.Power_Rejected;
      if not CuBit.Handles.Valid (Desktop_Endpoints.Power_Service) then
         Status := DS.Power_Unavailable;
         return;
      end if;
      Next_Request_Id := Next_Request_Id + 1;
      Msg.tag := (label => CP.Set_Profile_Label, length => CP.Set_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (CP.Request_Word) := Id;
      Msg.words (CP.Profile_Word) := CP.ABI.Profile_Word (To_ABI_Profile (Profile));
      Tag := capCall (Desktop_Endpoints.Power_Service, Msg,
                      Deadline_After (CP.Call_Budget_Milliseconds));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= CP.Set_Profile_Label
        or else Tag.length /= CP.Set_Reply_Words
        or else Msg.words (CP.Reply_Request_Word) /= Id
        or else not CP.Valid_Reply_Status (Msg.words (CP.Reply_Status_Word))
      then
         debugPrint ("desktop: power profile: power.svc did not answer" & ASCII.LF);
         return;
      end if;
      declare
         Reply : constant CP.Reply_Status :=
           CP.To_Reply_Status (Msg.words (CP.Reply_Status_Word));
      begin
         debugPrint ("desktop: power profile " & Profile_Label (Profile) &
                     " -> " & CP.Status_Name (Reply) & ASCII.LF);
         case Reply is
            when CP.Applied     => Status := DS.Power_Applied;
            when CP.Unavailable => Status := DS.Power_Unavailable;
            when CP.Not_Approved | CP.Malformed => Status := DS.Power_Rejected;
         end case;
      end;
   end Set_Profile;

end Desktop_CPU_Power;
