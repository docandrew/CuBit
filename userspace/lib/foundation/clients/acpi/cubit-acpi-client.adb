------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.IPC;

package body CuBit.ACPI.Client is

   package HIPC renames CuBit.Handles.IPC;
   package M    renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;
   use type DV.Status;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   Metrics_Err_Denied             : constant Unsigned_64 := 1;
   Metrics_Err_Malformed          : constant Unsigned_64 := 2;
   Metrics_Err_Stale              : constant Unsigned_64 := 3;
   Metrics_Err_Index_Out_Of_Range : constant Unsigned_64 := 10;

   Default_Outcome : constant Call_Outcome :=
     (Kind          => Service_Unavailable,
      Watch_Code    => PE.Malformed,
      Prepare_Code  => PE.Malformed,
      Enter_Code    => PE.Enter_Malformed,
      Power_Watch   => PW.Malformed,
      Device_Status => DV.Malformed);

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when Denied              => return "acpi request not approved";
         when Not_Ready           => return "acpi service not ready";
         when Unsupported         => return "acpi state unsupported";
         when Method_Failed       => return "acpi AML method failed";
         when No_Sleep_Package    => return "no ACPI sleep package";
         when No_Power_Button     => return "no ACPI power button";
         when Superseded          => return "acpi watch superseded";
         when Stopping            => return "acpi service stopping";
         when Watch_Unavailable   => return "acpi watch unavailable";
         when Stale_Generation    => return "acpi snapshot generation stale";
         when Index_Out_Of_Range  => return "acpi index out of range";
         when Copy_Failed         => return "acpi loan copy failed";
         when Malformed_Reply     => return "malformed acpi reply";
         when Service_Unavailable => return "acpi service unavailable";
         when Timed_Out           => return "acpi service timed out";
         when Loan_Failed         => return "acpi memory loan unavailable";
         when Call_Ended          => return "acpi call ended by server";
         when Call_Revoked        => return "acpi endpoint capability revoked";
         when Protocol_Refused    => return "acpi request malformed";
      end case;
   end Describe;

   procedure Classify_Transport
     (Ending  : M.Call_Ending;
      Outcome : out Call_Outcome)
   is
   begin
      case Ending is
         when M.Call_Answered      => Outcome := (Default_Outcome with delta Kind => Done);
         when M.Call_Timed_Out     => Outcome := (Default_Outcome with delta Kind => Timed_Out);
         when M.Call_Revoked       => Outcome := (Default_Outcome with delta Kind => Call_Revoked);
         when M.Call_Ended         => Outcome := (Default_Outcome with delta Kind => Call_Ended);
         when M.Call_Not_Delivered => Outcome := Default_Outcome;
      end case;
   end Classify_Transport;

   procedure Call_Contract
     (Target       : H.Endpoint;
      Op           : CA.Op_Kind;
      Words        : M.MessageWords;
      Word_Count   : Unsigned_8;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply_Words  : out M.MessageWords;
      Reply_Label  : out Unsigned_32;
      Reply_Len    : out Unsigned_8;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := False)
   is
      C        : constant F.Operation_Contract := CA.Contract (Op);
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
      if C.Loan = F.None then
         Call_Contract_No_Loan
           (Target, Op, Words, Word_Count, Reply_Words, Reply_Label, Reply_Len,
            Outcome, Deadline_Ms, Wait_Forever);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (C.Min_Loan_Bytes)
      then
         Outcome := (Default_Outcome with delta Kind => Loan_Failed);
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

      Tag := CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Msg      => Msg,
         Item     => Loan,
         Writable => F.Loan_Writable (C.Loan),
         Deadline => Deadline);
      CuBit.Memory_Loans.Revoke_Peers (Loan);
      Reply_Words := Msg.words;
      Reply_Label := Tag.label;
      Reply_Len := Tag.length;
      Classify_Transport (M.Ending_Of (Tag), Outcome);
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target       : H.Endpoint;
      Op           : CA.Op_Kind;
      Words        : M.MessageWords;
      Word_Count   : Unsigned_8;
      Reply_Words  : out M.MessageWords;
      Reply_Label  : out Unsigned_32;
      Reply_Len    : out Unsigned_8;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := False)
   is
      C        : constant F.Operation_Contract := CA.Contract (Op);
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
      Classify_Transport (M.Ending_Of (Tag), Outcome);
   end Call_Contract_No_Loan;

   procedure Watch_Power_Button
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Seen_Count   : Unsigned_64;
      Status_Out   : out PE.Watch_Status;
      Press_Count  : out Unsigned_64;
      Source       : out PE.Press_Source;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := True)
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Status_Out := PE.Malformed;
      Press_Count := 0;
      Source := PE.No_Press;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (PE.Request_Word) := Request_ID;
      Words (PE.Seen_Word) := Seen_Count;
      Call_Contract_No_Loan
        (Target, CA.Op_Button_Watch, Words, PE.Watch_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms, Wait_Forever);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= PE.Button_Watch
        or else R_Len < PE.Watch_Reply_Words
        or else Reply_W (PE.Reply_Request_Word) /= Request_ID
        or else not PE.Valid_Watch_Status (Reply_W (PE.Watch_Status_Word))
        or else not PE.Valid_Source (Reply_W (PE.Source_Word))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Status_Out := PE.To_Watch_Status (Reply_W (PE.Watch_Status_Word));
      Press_Count := Reply_W (PE.Count_Word);
      Source := PE.To_Source (Reply_W (PE.Source_Word));
      Outcome :=
        (Default_Outcome with
         delta
           Kind =>
             (case Status_Out is
                when PE.Pressed | PE.Counter_Reset => Done,
                when PE.Superseded                 => Superseded,
                when PE.Not_Approved               => Denied,
                when PE.Malformed                  => Protocol_Refused,
                when PE.No_Power_Button            => No_Power_Button,
                when PE.Stopping                   => Stopping,
                when PE.Watch_Unavailable          => Watch_Unavailable),
           Watch_Code => Status_Out);
   end Watch_Power_Button;

   procedure Prepare_To_Sleep
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      State       : PE.Sleep_State;
      Status_Out  : out PE.Prepare_Status;
      Detail      : out Unsigned_64;
      Sleep_Types : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PE.Prepare_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Status_Out := PE.Malformed;
      Detail := 0;
      Sleep_Types := 0;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (PE.Request_Word) := Request_ID;
      Words (PE.State_Word) := PE.Sleep_State'Enum_Rep (State);
      Words (PE.Confirm_Word) := PE.Sleep_Confirmation;
      Call_Contract_No_Loan
        (Target, CA.Op_Prepare_To_Sleep, Words, PE.Sleep_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= PE.Prepare_To_Sleep
        or else R_Len < PE.Prepare_Reply_Words
        or else Reply_W (PE.Reply_Request_Word) /= Request_ID
        or else not PE.Valid_Prepare_Status (Reply_W (PE.Prepare_Status_Word))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      for Item in PE.Prepare_Status loop
         if Unsigned_64 (PE.Prepare_Status'Enum_Rep (Item)) = Reply_W (PE.Prepare_Status_Word) then
            Status_Out := Item;
            exit;
         end if;
      end loop;
      Detail := Reply_W (PE.Detail_Word);
      Sleep_Types := Reply_W (PE.Sleep_Types_Word);
      Outcome :=
        (Default_Outcome with
         delta
           Kind =>
             (case Status_Out is
                when PE.Prepared          => Done,
                when PE.Not_Approved      => Denied,
                when PE.Malformed         => Protocol_Refused,
                when PE.Not_Ready         => Not_Ready,
                when PE.Unsupported_State => Unsupported,
                when PE.Method_Failed     => Method_Failed,
                when PE.No_Sleep_Package  => No_Sleep_Package),
           Prepare_Code => Status_Out);
   end Prepare_To_Sleep;

   procedure Enter_Sleep_State
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      State       : PE.Sleep_State;
      Status_Out  : out PE.Enter_Status;
      Detail      : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PE.Enter_Budget_Milliseconds))
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Status_Out := PE.Enter_Malformed;
      Detail := 0;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (PE.Request_Word) := Request_ID;
      Words (PE.State_Word) := PE.Sleep_State'Enum_Rep (State);
      Words (PE.Confirm_Word) := PE.Sleep_Confirmation;
      Call_Contract_No_Loan
        (Target, CA.Op_Enter_Sleep_State, Words, PE.Sleep_Request_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= PE.Enter_Sleep_State
        or else R_Len < PE.Enter_Reply_Words
        or else Reply_W (PE.Reply_Request_Word) /= Request_ID
        or else not PE.Valid_Enter_Status (Reply_W (PE.Enter_Status_Word))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      for Item in PE.Enter_Status loop
         if Unsigned_64 (PE.Enter_Status'Enum_Rep (Item)) = Reply_W (PE.Enter_Status_Word) then
            Status_Out := Item;
            exit;
         end if;
      end loop;
      Detail := Reply_W (PE.Detail_Word);
      Outcome :=
        (Default_Outcome with
         delta
           Kind =>
             (case Status_Out is
                when PE.Enter_Not_Approved => Denied,
                when PE.Enter_Malformed    => Protocol_Refused,
                when PE.Not_Prepared       => Not_Ready,
                when PE.No_Sleep_Registers => Unsupported,
                when PE.Write_Refused      => Denied,
                when PE.Still_Running      => Service_Unavailable),
           Enter_Code => Status_Out);
   end Enter_Sleep_State;

   procedure Watch_Power_Sources
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Seen_Gen     : Unsigned_64;
      Status_Out   : out PW.Status;
      New_Gen      : out Unsigned_64;
      Schema       : out Unsigned_64;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := True)
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Found   : Boolean := False;
   begin
      Status_Out := PW.Malformed;
      New_Gen := 0;
      Schema := 0;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Call_Contract_No_Loan
        (Target, CA.Op_Power_Watch, [0 => Request_ID, 1 => Seen_Gen, 2 => 0, 3 => 0], 4,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms, Wait_Forever);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= PW.Watch or else R_Len < 4 or else Reply_W (0) /= Request_ID then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      for Item in PW.Status loop
         if Unsigned_64 (PW.Status'Enum_Rep (Item)) = Reply_W (1) then
            Status_Out := Item;
            Found := True;
            exit;
         end if;
      end loop;
      if not Found then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      New_Gen := Reply_W (2);
      Schema := Reply_W (3);
      Outcome :=
        (Default_Outcome with
         delta
           Kind =>
             (case Status_Out is
                when PW.Changed           => Done,
                when PW.Superseded        => Superseded,
                when PW.Unavailable       => Watch_Unavailable,
                when PW.Stopping          => Stopping,
                when PW.Exhausted         => Watch_Unavailable,
                when PW.Denied            => Denied,
                when PW.Malformed         => Protocol_Refused,
                when PW.Full              => Watch_Unavailable,
                when PW.Future_Generation => Stale_Generation),
           Power_Watch => Status_Out);
   end Watch_Power_Sources;

   function Decode_Device_Status (Raw : Unsigned_64; S : out DV.Status) return Boolean is
   begin
      for Item in DV.Status loop
         if Unsigned_64 (DV.Status'Enum_Rep (Item)) = Raw then
            S := Item;
            return True;
         end if;
      end loop;
      S := DV.Malformed;
      return False;
   end Decode_Device_Status;

   function Map_Device_Outcome (S : DV.Status) return Outcome_Kind is
   begin
      case S is
         when DV.OK           => return Done;
         when DV.Not_Approved => return Denied;
         when DV.Malformed    => return Protocol_Refused;
         when DV.Not_Ready    => return Not_Ready;
         when DV.Copy_Failed  => return Copy_Failed;
      end case;
   end Map_Device_Outcome;

   procedure Devices_Subscribe
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Waker       : H.Notifications.Waker;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C    : constant F.Operation_Contract := CA.Contract (CA.Op_Devices_Subscribe);
      Msg  : M.Message := M.NULL_MESSAGE;
      Sent : HIPC.Sent_Handles (1 .. 1);
      Res  : HIPC.Call_Result;
   begin
      Status_Out := DV.Malformed;
      Outcome := Default_Outcome;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => DV.Request_Words,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := [DV.Request_Word => Request_ID, 1 .. 3 => 0];
      Sent (1) := HIPC.Moved (Waker);
      Res := HIPC.Call_With
        (Target   => Target,
         Msg      => Msg,
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)),
         Handles  => Sent,
         Capacity => 0);
      if not Res.Answered then
         Classify_Transport (M.Ending_Of (Res.Tag), Outcome);
         return;
      end if;
      if Res.Tag.label /= DV.Subscribe
        or else Res.Tag.length < DV.Reply_Words
        or else Msg.words (DV.Reply_Request_Word) /= Request_ID
        or else not Decode_Device_Status (Msg.words (DV.Status_Word), Status_Out)
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Outcome :=
        (Default_Outcome with
         delta Kind => Map_Device_Outcome (Status_Out), Device_Status => Status_Out);
   end Devices_Subscribe;

   procedure Devices_Setup_Status
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Info        : out Devices_Setup_Info;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      State_W : Unsigned_64;
   begin
      Info := (others => <>);
      Status_Out := DV.Malformed;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Call_Contract_No_Loan
        (Target, CA.Op_Devices_Setup_Status, [DV.Request_Word => Request_ID, 1 .. 3 => 0],
         DV.Request_Words, Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= DV.Setup_Status
        or else R_Len < DV.Status_Reply_Words
        or else Reply_W (DV.Reply_Request_Word) /= Request_ID
        or else not Decode_Device_Status (Reply_W (DV.Status_Word), Status_Out)
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Outcome :=
        (Default_Outcome with
         delta Kind => Map_Device_Outcome (Status_Out), Device_Status => Status_Out);
      if Status_Out /= DV.OK then
         return;
      end if;
      State_W := Reply_W (DV.State_Word);
      if not DV.Valid_Phase (DV.Phase_Of (State_W))
        or else not DV.Valid_GPIO (DV.GPIO_Of (State_W))
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      for Item in DV.Phase loop
         if Unsigned_64 (DV.Phase'Enum_Rep (Item)) = DV.Phase_Of (State_W) then
            Info.Phase_Now := Item;
            exit;
         end if;
      end loop;
      for Item in DV.GPIO_State loop
         if Unsigned_64 (DV.GPIO_State'Enum_Rep (Item)) = DV.GPIO_Of (State_W) then
            Info.GPIO := Item;
            exit;
         end if;
      end loop;
      Info.HID_Offers := DV.Offers_Of (State_W);
      Info.Host_Roots := DV.Roots_Of (State_W);
      Info.Generation := Reply_W (DV.Generation_Word);
   end Devices_Setup_Status;

   procedure Devices_Read_GPIO
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Loan        : CuBit.Memory_Loans.Buffer;
      Payload_Len : out Natural;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
   begin
      Payload_Len := 0;
      Status_Out := DV.Malformed;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Call_Contract
        (Target, CA.Op_Devices_Read_GPIO, [DV.Request_Word => Request_ID, 1 .. 3 => 0],
         DV.Request_Words, Loan, Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= DV.Read_GPIO
        or else R_Len < DV.Read_Reply_Words
        or else Reply_W (DV.Reply_Request_Word) /= Request_ID
        or else not Decode_Device_Status (Reply_W (DV.Status_Word), Status_Out)
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Outcome :=
        (Default_Outcome with
         delta Kind => Map_Device_Outcome (Status_Out), Device_Status => Status_Out);
      if Status_Out = DV.OK then
         if Reply_W (DV.Length_Word) > CuBit.Memory_Loans.Byte_Length (Loan) then
            Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         else
            Payload_Len := Natural (Reply_W (DV.Length_Word));
         end if;
      end if;
   end Devices_Read_GPIO;

   procedure Devices_Release_GPIO
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Answer      : DV.GPIO_Answer;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Status_Out := DV.Malformed;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (DV.Request_Word) := Request_ID;
      Words (DV.Answer_Word) := DV.GPIO_Answer'Enum_Rep (Answer);
      Call_Contract_No_Loan
        (Target, CA.Op_Devices_Release_GPIO, Words, DV.Indexed_Words,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= DV.Release_GPIO
        or else R_Len < DV.Reply_Words
        or else Reply_W (DV.Reply_Request_Word) /= Request_ID
        or else not Decode_Device_Status (Reply_W (DV.Status_Word), Status_Out)
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Outcome :=
        (Default_Outcome with
         delta Kind => Map_Device_Outcome (Status_Out), Device_Status => Status_Out);
   end Devices_Release_GPIO;

   procedure Devices_Read_Indexed
     (Target      : H.Endpoint;
      Op          : CA.Op_Kind;
      Exp_Label   : Unsigned_32;
      Request_ID  : Unsigned_64;
      Index       : Positive;
      Loan        : CuBit.Memory_Loans.Buffer;
      Payload_Len : out Natural;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds)
   is
      Reply_W : M.MessageWords;
      R_Label : Unsigned_32;
      R_Len   : Unsigned_8;
      Words   : M.MessageWords := [others => 0];
   begin
      Payload_Len := 0;
      Status_Out := DV.Malformed;
      if Request_ID = 0 then
         Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         return;
      end if;
      Words (DV.Request_Word) := Request_ID;
      Words (DV.Index_Word) := Unsigned_64 (Index);
      Call_Contract
        (Target, Op, Words, DV.Indexed_Words, Loan,
         Reply_W, R_Label, R_Len, Outcome, Deadline_Ms);
      if Outcome.Kind /= Done then
         return;
      end if;
      if R_Label /= Exp_Label
        or else R_Len < DV.Read_Reply_Words
        or else Reply_W (DV.Reply_Request_Word) /= Request_ID
        or else not Decode_Device_Status (Reply_W (DV.Status_Word), Status_Out)
      then
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         return;
      end if;
      Outcome :=
        (Default_Outcome with
         delta Kind => Map_Device_Outcome (Status_Out), Device_Status => Status_Out);
      if Status_Out = DV.OK then
         if Reply_W (DV.Length_Word) > CuBit.Memory_Loans.Byte_Length (Loan) then
            Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
         else
            Payload_Len := Natural (Reply_W (DV.Length_Word));
         end if;
      end if;
   end Devices_Read_Indexed;

   procedure Devices_Read_HID_Offer
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Offer_Index : Positive;
      Loan        : CuBit.Memory_Loans.Buffer;
      Payload_Len : out Natural;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
   begin
      Devices_Read_Indexed
        (Target, CA.Op_Devices_Read_HID_Offer, DV.Read_HID_Offer,
         Request_ID, Offer_Index, Loan, Payload_Len, Status_Out, Outcome, Deadline_Ms);
   end Devices_Read_HID_Offer;

   procedure Devices_Read_Host_Bridge
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Root_Index  : Positive;
      Loan        : CuBit.Memory_Loans.Buffer;
      Payload_Len : out Natural;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
   begin
      Devices_Read_Indexed
        (Target, CA.Op_Devices_Read_Host_Bridge, DV.Read_Host_Bridge,
         Request_ID, Root_Index, Loan, Payload_Len, Status_Out, Outcome, Deadline_Ms);
   end Devices_Read_Host_Bridge;

   procedure Read_Metrics_Page
     (Target        : H.Endpoint;
      Page          : Unsigned_64;
      Max_Age_Us    : Unsigned_64;
      Subpage       : Unsigned_64;
      Expected_Gen  : Unsigned_64;
      Reply_Words   : out M.MessageWords;
      Outcome       : out Call_Outcome;
      Deadline_Ms   : F.Milliseconds := Default_Deadline_Ms)
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := Default_Outcome;
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => APO.Read_Metrics_Label,
         length   => 4,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := [0 => Page, 1 => Max_Age_Us, 2 => Subpage, 3 => Expected_Gen];
      Tag := M.capCall (Target, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Reply_Words := Msg.words;
      Classify_Transport (M.Ending_Of (Tag), Outcome);
      if Outcome.Kind /= Done then
         return;
      end if;
      if Tag.label = Reply_OK then
         Outcome := (Default_Outcome with delta Kind => Done);
      elsif Tag.label = Reply_Error then
         if Msg.words (0) = Metrics_Err_Denied then
            Outcome := (Default_Outcome with delta Kind => Denied);
         elsif Msg.words (0) = Metrics_Err_Stale then
            Outcome := (Default_Outcome with delta Kind => Stale_Generation);
         elsif Msg.words (0) = Metrics_Err_Index_Out_Of_Range then
            Outcome := (Default_Outcome with delta Kind => Index_Out_Of_Range);
         elsif Msg.words (0) = Metrics_Err_Malformed then
            Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         else
            Outcome := (Default_Outcome with delta Kind => Protocol_Refused);
         end if;
      else
         Outcome := (Default_Outcome with delta Kind => Malformed_Reply);
      end if;
   end Read_Metrics_Page;

end CuBit.ACPI.Client;
