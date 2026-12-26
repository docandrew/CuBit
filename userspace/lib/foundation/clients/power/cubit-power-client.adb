------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Platform_Power_ABI;

package body CuBit.Power.Client is

   package ABI renames Platform_Power_ABI;
   package M   renames CuBit.Messages;
   use type M.Call_Ending;
   use type PS.Generation;

   Default_Outcome : constant Call_Outcome :=
     (Kind           => Service_Unavailable,
      Request_Answer => PR.Malformed,
      Source_Refusal => PS.Malformed,
      CPU_Status     => CU.Malformed);

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when Denied              => return "power request not approved";
         when Busy                => return "power transition already in progress";
         when Not_Ready           => return "power service not ready";
         when Stale_Generation    => return "power snapshot generation stale";
         when No_Such_Source      => return "no such power source";
         when Superseded          => return "power watch superseded";
         when No_Room             => return "power watch table full";
         when Unavailable         => return "cpu power feature unavailable";
         when Malformed_Reply     => return "malformed power reply";
         when Service_Unavailable => return "power service unavailable";
         when Timed_Out           => return "power service timed out";
         when Call_Ended          => return "power call ended by server";
         when Call_Revoked        => return "power endpoint capability revoked";
         when Protocol_Refused    => return "power request malformed";
      end case;
   end Describe;

   procedure Call_Contract_No_Loan
     (Target         : H.Endpoint;
      Op             : CP.Op_Kind;
      Words          : M.MessageWords;
      Word_Count     : Unsigned_8;
      Reply_Words    : out M.MessageWords;
      Reply_Label    : out Unsigned_32;
      Reply_Len      : out Unsigned_8;
      Outcome        : out Call_Outcome;
      Deadline_Ms    : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever   : Boolean        := False)
   is
      C        : constant F.Operation_Contract := CP.Contract (Op);
      Msg      : M.Message := M.NULL_MESSAGE;
      Tag      : M.MessageTag;
      Deadline : Unsigned_64;
   begin
      Reply_Words := [others => 0];
      Reply_Label := 0;
      Reply_Len := 0;
      Outcome := Default_Outcome;
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Deadline :=
        (if Wait_Forever then M.Wait_Forever
         else M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Tag := M.capCall (Target, Msg, Deadline);
      Reply_Words := Msg.words;
      Reply_Label := Tag.label;
      Reply_Len := Tag.length;
      case M.Ending_Of (Tag) is
         when M.Call_Answered      => Outcome := (Default_Outcome with delta Kind => Done);
         when M.Call_Timed_Out     => Outcome := (Default_Outcome with delta Kind => Timed_Out);
         when M.Call_Revoked       => Outcome := (Default_Outcome with delta Kind => Call_Revoked);
         when M.Call_Ended         => Outcome := (Default_Outcome with delta Kind => Call_Ended);
         when M.Call_Not_Delivered => Outcome := Default_Outcome;
      end case;
   end Call_Contract_No_Loan;

   procedure Request_Shutdown
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Action      : PR.Action;
      Answer_Out  : out PR.Answer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PR.Answer_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Answer_Out := PR.Malformed;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (PR.Request_Word) := Request_ID;
      Words (PR.Action_Word) := PR.Action'Enum_Rep (Action);
      Call_Contract_No_Loan
        (Target, CP.Op_Shutdown_Request, Words, PR.Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= PR.Request_Label
        or else R_Len < PR.Reply_Words
        or else Reply_W (PR.Reply_Request_Word) /= Request_ID
        or else not PR.Valid_Answer (Reply_W (PR.Answer_Word))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Answer_Out := PR.To_Answer (Reply_W (PR.Answer_Word));
      case Answer_Out is
         when PR.Accepted =>
            Outcome := (Default_Outcome with delta Kind => Done, Request_Answer => PR.Accepted);
         when PR.Busy =>
            Outcome := (Default_Outcome with delta Kind => Busy, Request_Answer => PR.Busy);
         when PR.Not_Approved =>
            Outcome :=
              (Default_Outcome with delta Kind => Denied, Request_Answer => PR.Not_Approved);
         when PR.Malformed =>
            Outcome :=
              (Default_Outcome with delta Kind => Protocol_Refused, Request_Answer => PR.Malformed);
         when PR.Not_Ready =>
            Outcome :=
              (Default_Outcome with delta Kind => Not_Ready, Request_Answer => PR.Not_Ready);
      end case;
   end Request_Shutdown;

   procedure Get_Shutdown_Status
     (Target      : H.Endpoint;
      Stage       : out PR.Stop_Stage;
      Action      : out PR.Action;
      Elapsed_Ms  : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PR.Status_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
   begin
      Stage := PR.Stage_Idle;
      Action := PR.Power_Off;
      Elapsed_Ms := 0;
      Call_Contract_No_Loan
        (Target, CP.Op_Shutdown_Status, [others => 0], PR.Status_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= PR.Status_Label
        or else R_Len < PR.Status_Reply_Words
        or else not PR.Valid_Stage (Reply_W (PR.Status_Stage_Word))
        or else (Reply_W (PR.Status_Action_Word) /= 0
                 and then not PR.Valid_Action (Reply_W (PR.Status_Action_Word)))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Stage := PR.To_Stage (Reply_W (PR.Status_Stage_Word));
      if Reply_W (PR.Status_Action_Word) /= 0 then
         Action := PR.To_Action (Reply_W (PR.Status_Action_Word));
      end if;
      Elapsed_Ms := Reply_W (PR.Status_Elapsed_Word);
   end Get_Shutdown_Status;

   function Map_Source_Refusal (R : PS.Refusal) return Outcome_Kind is
   begin
      case R is
         when PS.Not_Approved     => return Denied;
         when PS.Malformed        => return Protocol_Refused;
         when PS.Stale_Generation => return Stale_Generation;
         when PS.No_Such_Source   => return No_Such_Source;
         when PS.Superseded       => return Superseded;
         when PS.No_Room          => return No_Room;
      end case;
   end Map_Source_Refusal;

   procedure Get_Sources_Summary
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Seen_Gen     : PS.Generation;
      Mode         : PS.Summary_Mode;
      Generation   : out PS.Generation;
      Summary      : out PS.Summary;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := F.Milliseconds (PS.Answer_Budget_Milliseconds);
      Wait_Forever : Boolean        := False)
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
      Ref     : PS.Refusal;
   begin
      Generation := PS.No_Generation;
      Summary := (others => <>);
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (PS.Request_Word) := Request_ID;
      Words (PS.Seen_Word) := Unsigned_64 (Seen_Gen);
      Words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (Mode);
      Call_Contract_No_Loan
        (Target, CP.Op_Sources_Summary, Words, PS.Summary_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms, Wait_Forever);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label = PS.Refused_Label
        and then R_Len >= PS.Refusal_Words
        and then PS.Valid_Refusal (Reply_W (PS.Refusal_Word))
      then
         Ref := PS.To_Refusal (Reply_W (PS.Refusal_Word));
         Outcome :=
           (Default_Outcome with
            delta Kind => Map_Source_Refusal (Ref), Source_Refusal => Ref);
      elsif R_Label = PS.Summary_Label
        and then R_Len >= PS.Reply_Words
        and then Reply_W (PS.Reply_Request_Word) = Request_ID
        and then Reply_W (PS.Generation_Word) in 1 .. Unsigned_64 (PS.Generation'Last)
        and then PS.Valid_Summary (Reply_W (PS.Payload_Word), Reply_W (PS.Payload_Word + 1))
      then
         Generation := PS.Generation (Reply_W (PS.Generation_Word));
         Summary := PS.To_Summary (Reply_W (PS.Payload_Word), Reply_W (PS.Payload_Word + 1));
      else
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
      end if;
   end Get_Sources_Summary;

   procedure Read_Source_Page
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Expected_Gen : PS.Generation;
      Index        : PS.Source_Index;
      Page         : PS.Page;
      Data         : out PS.Payload;
      Generation   : out PS.Generation;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := F.Milliseconds (PS.Answer_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
      Ref     : PS.Refusal;
   begin
      Data := [others => 0];
      Generation := PS.No_Generation;
      if Request_ID = 0 or else Expected_Gen = PS.No_Generation then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (PS.Request_Word) := Request_ID;
      Words (PS.Expected_Word) := Unsigned_64 (Expected_Gen);
      Words (PS.Index_Word) := Unsigned_64 (Index);
      Words (PS.Page_Word) := PS.Page'Enum_Rep (Page);
      Call_Contract_No_Loan
        (Target, CP.Op_Sources_Read, Words, PS.Source_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label = PS.Refused_Label
        and then R_Len >= PS.Refusal_Words
        and then PS.Valid_Refusal (Reply_W (PS.Refusal_Word))
      then
         Ref := PS.To_Refusal (Reply_W (PS.Refusal_Word));
         Outcome :=
           (Default_Outcome with
            delta Kind => Map_Source_Refusal (Ref), Source_Refusal => Ref);
      elsif R_Label = PS.Source_Label
        and then R_Len >= PS.Reply_Words
        and then Reply_W (PS.Reply_Request_Word) = Request_ID
        and then Reply_W (PS.Generation_Word) in 1 .. Unsigned_64 (PS.Generation'Last)
        and then Reply_W (PS.Payload_Word) <= PS.Maximum_Word
        and then Reply_W (PS.Payload_Word + 1) <= PS.Maximum_Word
      then
         Generation := PS.Generation (Reply_W (PS.Generation_Word));
         Data :=
           [0 => PS.Wire_Word (Reply_W (PS.Payload_Word)),
            1 => PS.Wire_Word (Reply_W (PS.Payload_Word + 1))];
      else
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
      end if;
   end Read_Source_Page;

   function Map_CPU_Status (S : CU.Reply_Status) return Outcome_Kind is
   begin
      case S is
         when CU.Applied      => return Done;
         when CU.Unavailable  => return Unavailable;
         when CU.Not_Approved => return Denied;
         when CU.Malformed    => return Protocol_Refused;
      end case;
   end Map_CPU_Status;

   procedure Set_CPU_Profile
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Profile     : CU.CPU_Profile;
      Status      : out CU.Reply_Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (CU.Call_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Status := CU.Malformed;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (CU.Request_Word) := Request_ID;
      Words (CU.Profile_Word) := ABI.CPU_Profile'Enum_Rep (Profile);
      Call_Contract_No_Loan
        (Target, CP.Op_CPU_Set_Profile, Words, CU.Set_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= CU.Set_Profile_Label
        or else R_Len < CU.Set_Reply_Words
        or else Reply_W (CU.Reply_Request_Word) /= Request_ID
        or else not CU.Valid_Reply_Status (Reply_W (CU.Reply_Status_Word))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Status := CU.To_Reply_Status (Reply_W (CU.Reply_Status_Word));
      Outcome :=
        (Default_Outcome with delta Kind => Map_CPU_Status (Status), CPU_Status => Status);
   end Set_CPU_Profile;

   procedure Get_CPU_Performance
     (Target      : H.Endpoint;
      Info        : out CU.CPU_Performance_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (CU.Call_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
   begin
      Info := (others => <>);
      Call_Contract_No_Loan
        (Target, CP.Op_CPU_Get_Performance, [others => 0], CU.Get_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= CU.Get_Performance_Label
        or else R_Len < CU.Get_Reply_Words
        or else not ABI.Valid_Flags_Word (Reply_W (ABI.Perf_Flags_Word))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Info := ABI.Unpack_Performance
        (Reply_W (ABI.Perf_Flags_Word),
         Reply_W (ABI.Perf_Frequencies_Word),
         Reply_W (ABI.Perf_Caps_Word),
         Reply_W (ABI.Perf_Request_Word));
   end Get_CPU_Performance;

   procedure Reload_CPU_Policy
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Status      : out CU.Reply_Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (CU.Call_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Status := CU.Malformed;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (CU.Request_Word) := Request_ID;
      Call_Contract_No_Loan
        (Target, CP.Op_CPU_Reload_Policy, Words, CU.Reload_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= CU.Reload_Policy_Label
        or else R_Len < CU.Reload_Reply_Words
        or else Reply_W (CU.Reply_Request_Word) /= Request_ID
        or else not CU.Valid_Reply_Status (Reply_W (CU.Reply_Status_Word))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Status := CU.To_Reply_Status (Reply_W (CU.Reply_Status_Word));
      Outcome :=
        (Default_Outcome with delta Kind => Map_CPU_Status (Status), CPU_Status => Status);
   end Reload_CPU_Policy;

end CuBit.Power.Client;
