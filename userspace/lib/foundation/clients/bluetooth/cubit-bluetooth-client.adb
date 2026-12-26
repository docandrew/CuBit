------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with CuBit.Introductions;

package body CuBit.Bluetooth.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;

   Late_Started : Boolean := False;
   Late_Pending : H.Endpoint := H.No_Endpoint;
   Late_Flag    : Unsigned_32 := 0 with Atomic;

   procedure Memory_Barrier is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end Memory_Barrier;

   procedure On_BT_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if H.Valid (Value) then
         Late_Pending := Value;
         Memory_Barrier;
         Late_Flag := 1;
      end if;
   end On_BT_Arrived;

   procedure Sync_Late (S : in out Session) is
   begin
      if S.Uses_Late and then Late_Flag = 1 then
         Memory_Barrier;
         S.EP := Late_Pending;
         Late_Flag := 2;
         S.Just_Arrived := True;
      end if;
   end Sync_Late;

   function Decode_Error (Raw : Unsigned_64) return Outcome_Kind is
   begin
      if Raw = BP.Err_Unauthorized then
         return Unauthorized;
      elsif Raw = BP.Err_No_Adapter then
         return No_Adapter;
      elsif Raw = BP.Err_Invalid_Arg then
         return Invalid_Arg;
      elsif Raw = BP.Err_Not_Found then
         return Not_Found;
      elsif Raw = BP.Err_Busy then
         return Busy;
      elsif Raw = BP.Err_HCI_Failed then
         return HCI_Failed;
      else
         return Protocol_Error;
      end if;
   end Decode_Error;

   function Describe (O : Outcome_Kind) return String is
   begin
      case O is
         when Done                => return "OK";
         when Service_Unavailable => return "Bluetooth service unavailable";
         when Timed_Out           => return "Bluetooth request timed out";
         when Loan_Failed         => return "Bluetooth transfer buffer unavailable";
         when Unauthorized        => return "Bluetooth permission denied";
         when No_Adapter          => return "No Bluetooth adapter found";
         when Invalid_Arg         => return "Invalid Bluetooth request";
         when Not_Found           => return "Bluetooth device not found";
         when Busy                => return "Bluetooth adapter busy";
         when HCI_Failed          => return "Bluetooth controller command failed";
         when Protocol_Error      => return "Bluetooth protocol error";
      end case;
   end Describe;

   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "bluetooth")
   is
      Started : Boolean := False;
   begin
      S.Just_Arrived := False;
      if Present and then H.Valid (Endpoint) then
         S.EP := Endpoint;
         S.Uses_Late := False;
      elsif Late_Name'Length > 0 and then CuBit.Introductions.Awaitable (Late_Name) then
         S.Uses_Late := True;
         if not Late_Started then
            Late_Started := True;
            CuBit.Introductions.In_Background
              (Late_Name, On_BT_Arrived'Access, Started);
            if not Started then
               Late_Started := False;
            end if;
         end if;
      else
         S.EP := H.No_Endpoint;
         S.Uses_Late := False;
      end if;
   end Bind;

   function Available (S : in out Session) return Boolean is
   begin
      Sync_Late (S);
      return H.Valid (S.EP);
   end Available;

   function Consume_Just_Arrived (S : in out Session) return Boolean is
   begin
      Sync_Late (S);
      if S.Just_Arrived then
         S.Just_Arrived := False;
         return True;
      end if;
      return False;
   end Consume_Just_Arrived;

   procedure Refresh
     (S          : in out Session;
      Refreshed  : out Boolean;
      Timeout_Ms : F.Milliseconds := 150)
   is
      Ref : constant CuBit.Introductions.Result :=
        CuBit.Introductions.Refresh_Bluetooth (Timeout_Ms => Integer (Timeout_Ms));
      use type CuBit.Introductions.Outcome;
   begin
      Refreshed := False;
      if Ref.Kind = CuBit.Introductions.Introduced and then H.Valid (Ref.Value) then
         S.EP := Ref.Value;
         S.Uses_Late := False;
         Refreshed := True;
      end if;
   end Refresh;

   procedure Close (S : in out Session) is
   begin
      if CuBit.Memory_Loans.Ready (S.Loan) then
         CuBit.Memory_Loans.Close (S.Loan);
      end if;
      S.Loan := CuBit.Memory_Loans.Empty_Buffer;
      S.Loan_Tried := False;
      S.EP := H.No_Endpoint;
      S.Uses_Late := False;
      S.Just_Arrived := False;
   end Close;

   procedure Classify_Reply
     (Tag         : M.MessageTag;
      Msg         : M.Message;
      Reply_Words : out M.MessageWords;
      Outcome     : out Outcome_Kind)
   is
   begin
      Reply_Words := Msg.words;
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Tag.label = BP.Reply_OK then
               Outcome := Done;
            elsif Tag.label = BP.Reply_Err then
               Outcome := Decode_Error (Msg.words (0));
            else
               Outcome := Protocol_Error;
            end if;
         when M.Call_Timed_Out =>
            Outcome := Timed_Out;
         when others =>
            Outcome := Service_Unavailable;
      end case;
   end Classify_Reply;

   procedure Call_Op
     (S           : in out Session;
      Op          : BP.Op_Kind;
      Words       : M.MessageWords := [others => 0];
      Word_Count  : Unsigned_8 := 0;
      Reply_Words : out M.MessageWords;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := BP.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Tag := M.capCall (S.EP, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);
   end Call_Op;

   procedure Get_Device_With_Name
     (S           : in out Session;
      Index       : BP.Device_Index;
      Reply_Words : out M.MessageWords;
      Name        : out String;
      Name_Len    : out Natural;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C       : constant F.Operation_Contract := BP.Contract (BP.Kind_Get_Device);
      Loan_OK : Boolean := False;
      Msg     : M.Message := M.NULL_MESSAGE;
      Tag     : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Name := [others => ' '];
      Name_Len := 0;
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (S.Loan) and then not S.Loan_Tried then
         S.Loan_Tried := True;
         CuBit.Memory_Loans.Create_Mapped (1, S.Loan, Loan_OK);
         pragma Unreferenced (Loan_OK);
      end if;
      if not CuBit.Memory_Loans.Ready (S.Loan) then
         Outcome := Loan_Failed;
         return;
      end if;

      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => 1,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := [0 => Unsigned_64 (Index), others => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Target   => S.EP,
         Msg      => Msg,
         Item     => S.Loan,
         Writable => F.Loan_Writable (C.Loan),
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      CuBit.Memory_Loans.Revoke_Peers (S.Loan);
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);

      if Outcome = Done then
         declare
            Raw_Len : constant Natural :=
              Natural (Shift_Right (Reply_Words (2), 24) and 16#FF#);
            Copy_Len : constant Natural :=
              Natural'Min (Raw_Len, Natural'Min (BT.Device_Name_Length'Last, Name'Length));
            Page : constant String (1 .. BT.Device_Name_Length'Last)
              with Import, Address => S.Loan.Base;
         begin
            if Copy_Len > 0 then
               Name (Name'First .. Name'First + Copy_Len - 1) := Page (1 .. Copy_Len);
            end if;
            Name_Len := Copy_Len;
         end;
      end if;
   end Get_Device_With_Name;

   procedure Set_Powered
     (S           : in out Session;
      Enabled     : Boolean;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Call_Op
        (S, BP.Kind_Set_Powered,
         Words       => [0 => (if Enabled then 1 else 0), others => 0],
         Word_Count  => 1,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Set_Powered;

   procedure Start_Scan
     (S           : in out Session;
      Mode        : Unsigned_64 := BP.Scan_Mode_Dual;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Call_Op
        (S, BP.Kind_Start_Scan,
         Words       => [0 => Mode, others => 0],
         Word_Count  => 1,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Start_Scan;

   procedure Stop_Scan
     (S           : in out Session;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Call_Op
        (S, BP.Kind_Stop_Scan,
         Word_Count  => 0,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Stop_Scan;

   procedure Select_Audio_Sink
     (S           : in out Session;
      Addr_Packed : Unsigned_64;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Call_Op
        (S, BP.Kind_Select_Audio_Sink,
         Words       => [0 => Addr_Packed, others => 0],
         Word_Count  => 1,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Select_Audio_Sink;

end CuBit.Bluetooth.Client;
