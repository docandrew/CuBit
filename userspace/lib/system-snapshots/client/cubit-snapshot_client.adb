------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.IPC;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;

package body CuBit.Snapshot_Client is

   Obs_EP : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Ctl_EP : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;

   Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Loan_Init : Boolean := False;

   procedure Ensure_Loan (OK : out Boolean) is
   begin
      if Loan_Init then
         OK := True;
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (SP.Buffer_Pages, Loan, Loan_Init);
      OK := Loan_Init;
   end Ensure_Loan;

   procedure Bind
     (Observer : CuBit.Handles.Endpoint;
      Control  : CuBit.Handles.Endpoint)
   is
   begin
      Obs_EP := Observer;
      Ctl_EP := Control;
   end Bind;

   function Active_Observer return CuBit.Handles.Endpoint is
     (if CuBit.Handles.Valid (Obs_EP) then Obs_EP else Ctl_EP);

   function Has_Observer return Boolean is (CuBit.Handles.Valid (Active_Observer));
   function Has_Control  return Boolean is (CuBit.Handles.Valid (Ctl_EP));

   procedure Put_Loan (Text : String) is
      N : constant Natural := Natural'Min (Text'Length, SP.Buffer_Bytes);
   begin
      if N > 0 then
         declare
            Dst : String (1 .. N) with Import, Address => Loan.Base;
         begin
            Dst := Text (Text'First .. Text'First + N - 1);
         end;
      end if;
   end Put_Loan;

   procedure Get_Loan (Count : Natural; Dest : out String; Written : out Natural) is
      N : constant Natural := Natural'Min (Count, Natural'Min (Dest'Length, SP.Buffer_Bytes));
   begin
      Dest := [others => ' '];
      Written := N;
      if N > 0 then
         declare
            Src : constant String (1 .. N) with Import, Address => Loan.Base;
         begin
            Dest (Dest'First .. Dest'First + N - 1) := Src;
         end;
      end if;
   end Get_Loan;

   function Call_Plain
     (EP    : CuBit.Handles.Endpoint;
      Label : Unsigned_32;
      W0, W1, W2, W3 : Unsigned_64;
      Reply : out Message) return Boolean
   is
      Req : Message :=
        (tag => (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [W0, W1, W2, W3], senderDomain => <>);
      Tag : MessageTag;
   begin
      Reply := NULL_MESSAGE;
      if not CuBit.Handles.Valid (EP) then
         return False;
      end if;
      Tag := CuBit.Handles.IPC.Call (EP, Req, CuBit.Messages.Wait_Forever);
      Reply := Req;
      return Tag.label = SP.Reply_OK;
   end Call_Plain;

   function Call_Lent
     (EP       : CuBit.Handles.Endpoint;
      Label    : Unsigned_32;
      W0, W1, W2, W3 : Unsigned_64;
      Writable : Boolean;
      Reply    : out Message) return Boolean
   is
      Req : Message :=
        (tag => (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [W0, W1, W2, W3], senderDomain => <>);
      Tag : MessageTag;
      Loan_OK : Boolean;
   begin
      Reply := NULL_MESSAGE;
      if not CuBit.Handles.Valid (EP) then
         return False;
      end if;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then
         return False;
      end if;
      Tag := CuBit.Memory_Loans.Call_Lending
        (EP, Req, Loan, Writable => Writable, Deadline => CuBit.Messages.Wait_Forever);
      CuBit.Memory_Loans.Revoke_Peers (Loan);
      Reply := Req;
      return Tag.label = SP.Reply_OK;
   end Call_Lent;

   procedure Status
     (Current         : out Unsigned_64;
      Latest          : out Unsigned_64;
      Try_Active      : out Boolean;
      Try_Remaining_S : out Unsigned_64;
      OK              : out Boolean)
   is
      Rep : Message;
   begin
      Current := 0;
      Latest := 0;
      Try_Active := False;
      Try_Remaining_S := 0;
      OK := Call_Plain (Active_Observer, SP.Status_Operation, 0, 0, 0, 0, Rep);
      if OK then
         Current := Rep.words (0);
         Latest := Rep.words (1);
         Try_Active := Rep.words (2) /= 0;
         Try_Remaining_S := Rep.words (3);
      end if;
   end Status;

   procedure List
     (Text    : out String;
      Length  : out Natural;
      Current : out Unsigned_64;
      OK      : out Boolean)
   is
      Rep : Message;
   begin
      Text := [others => ' '];
      Length := 0;
      Current := 0;
      OK := Call_Lent (Active_Observer, SP.List_Operation, 0, 0, 0, 0, Writable => True, Reply => Rep);
      if OK then
         Get_Loan (Natural (Unsigned_64'Min (Rep.words (0), SP.Buffer_Bytes)), Text, Length);
         Current := Rep.words (1);
      end if;
   end List;

   procedure Show
     (Number : Unsigned_64;
      Text   : out String;
      Length : out Natural;
      OK     : out Boolean)
   is
      Rep : Message;
   begin
      Text := [others => ' '];
      Length := 0;
      OK := Call_Lent (Active_Observer, SP.Show_Operation, Number, 0, 0, 0, Writable => True, Reply => Rep);
      if OK then
         Get_Loan (Natural (Unsigned_64'Min (Rep.words (0), SP.Buffer_Bytes)), Text, Length);
      end if;
   end Show;

   procedure Diff
     (From_N, To_N : Unsigned_64;
      Text         : out String;
      Length       : out Natural;
      OK           : out Boolean)
   is
      Rep : Message;
   begin
      Text := [others => ' '];
      Length := 0;
      OK := Call_Lent (Active_Observer, SP.Diff_Operation, From_N, To_N, 0, 0, Writable => True, Reply => Rep);
      if OK then
         Get_Loan (Natural (Unsigned_64'Min (Rep.words (0), SP.Buffer_Bytes)), Text, Length);
      end if;
   end Diff;

   procedure Export_Declarative
     (Number : Unsigned_64;
      Text   : out String;
      Length : out Natural;
      OK     : out Boolean)
   is
      Rep : Message;
   begin
      Text := [others => ' '];
      Length := 0;
      OK := Call_Lent (Active_Observer, SP.Export_Operation, Number, 0, 0, 0, Writable => True, Reply => Rep);
      if OK then
         Get_Loan (Natural (Unsigned_64'Min (Rep.words (0), SP.Buffer_Bytes)), Text, Length);
      end if;
   end Export_Declarative;

   procedure Record_Snapshot
     (Label      : String;
      New_Number : out Unsigned_64;
      OK         : out Boolean)
   is
      Rep : Message;
      Loan_OK : Boolean;
   begin
      New_Number := 0;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then
         OK := False;
         return;
      end if;
      Put_Loan (Label);
      OK := Call_Lent (Ctl_EP, SP.Record_Operation, Unsigned_64 (Label'Length), 0, 0, 0,
                       Writable => False, Reply => Rep);
      if OK then
         New_Number := Rep.words (0);
      end if;
   end Record_Snapshot;

   procedure Read_Action_Msg (Dest : out String; Msg_Len : out Natural) is
      Src : constant String (1 .. 256) with Import, Address => Loan.Base;
      Last : Natural := 0;
   begin
      for I in Src'Range loop
         exit when Src (I) = ASCII.NUL;
         if Src (I) /= ' ' then
            Last := I;
         end if;
      end loop;
      Get_Loan (Last, Dest, Msg_Len);
   end Read_Action_Msg;

   procedure Switch_To
     (Target      : Unsigned_64;
      Try_Seconds : Unsigned_64;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean)
   is
      Rep : CuBit.Messages.Message;
      Loan_OK : Boolean;
   begin
      Outcome := 0; Detail := 0; Current := 0; Message := [others => ' ']; Msg_Length := 0;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      declare
         Clear : String (1 .. 256) with Import, Address => Loan.Base;
      begin
         Clear := [others => ASCII.NUL];
      end;
      OK := Call_Lent (Ctl_EP, SP.Switch_Operation, Target, Try_Seconds, 0, 0, Writable => True, Reply => Rep);
      if OK then
         Outcome := Rep.words (0);
         Detail := Rep.words (1);
         Current := Rep.words (2);
         Read_Action_Msg (Message, Msg_Length);
      end if;
   end Switch_To;

   procedure Rollback
     (Try_Seconds : Unsigned_64;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean)
   is
      Rep : CuBit.Messages.Message;
      Loan_OK : Boolean;
   begin
      Outcome := 0; Detail := 0; Current := 0; Message := [others => ' ']; Msg_Length := 0;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      declare
         Clear : String (1 .. 256) with Import, Address => Loan.Base;
      begin
         Clear := [others => ASCII.NUL];
      end;
      OK := Call_Lent (Ctl_EP, SP.Rollback_Operation, Try_Seconds, 0, 0, 0, Writable => True, Reply => Rep);
      if OK then
         Outcome := Rep.words (0);
         Detail := Rep.words (1);
         Current := Rep.words (2);
         Read_Action_Msg (Message, Msg_Length);
      end if;
   end Rollback;

   procedure Revert_Service
     (Service     : String;
      Target      : Unsigned_64;
      Try_Seconds : Unsigned_64;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean)
   is
      Rep : CuBit.Messages.Message;
      Loan_OK : Boolean;
   begin
      Outcome := 0; Detail := 0; Current := 0; Message := [others => ' ']; Msg_Length := 0;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      Put_Loan (Service);
      OK := Call_Lent (Ctl_EP, SP.Revert_Service_Operation,
                       Unsigned_64 (Service'Length), Target, Try_Seconds, 0,
                       Writable => True, Reply => Rep);
      if OK then
         Outcome := Rep.words (0);
         Detail := Rep.words (1);
         Current := Rep.words (2);
         Read_Action_Msg (Message, Msg_Length);
      end if;
   end Revert_Service;

   procedure Toggle_Star
     (Number      : Unsigned_64;
      New_Starred : out Boolean;
      OK          : out Boolean)
   is
      Rep : Message;
   begin
      New_Starred := False;
      OK := Call_Plain (Ctl_EP, SP.Toggle_Star_Operation, Number, 0, 0, 0, Rep);
      if OK then
         New_Starred := Rep.words (0) /= 0;
      end if;
   end Toggle_Star;

   procedure Confirm_Try
     (Current : out Unsigned_64;
      OK      : out Boolean)
   is
      Rep : Message;
   begin
      Current := 0;
      OK := Call_Plain (Ctl_EP, SP.Confirm_Try_Operation, 0, 0, 0, 0, Rep);
      if OK then
         Current := Rep.words (0);
      end if;
   end Confirm_Try;

   procedure Build_Component
     (Rel_Path   : String;
      Exit_Code  : out Unsigned_64;
      Summary    : out String;
      Sum_Length : out Natural;
      OK         : out Boolean)
   is
      Rep : Message;
      Loan_OK : Boolean;
   begin
      Exit_Code := 255; Summary := [others => ' ']; Sum_Length := 0;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      Put_Loan (Rel_Path);
      OK := Call_Lent (Ctl_EP, SP.Build_Component_Operation, Unsigned_64 (Rel_Path'Length),
                       0, 0, 0, Writable => True, Reply => Rep);
      if OK then
         Exit_Code := Rep.words (0);
         Get_Loan (Natural (Unsigned_64'Min (Rep.words (1), SP.Buffer_Bytes)), Summary, Sum_Length);
      end if;
   end Build_Component;

   procedure Start_Build
     (Rel_Path : String;
      Build_ID : out Unsigned_64;
      OK       : out Boolean)
   is
      Rep : Message;
      Loan_OK : Boolean;
   begin
      Build_ID := 0;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      Put_Loan (Rel_Path);
      OK := Call_Lent (Ctl_EP, SP.Start_Build_Operation, Unsigned_64 (Rel_Path'Length),
                       0, 0, 0, Writable => False, Reply => Rep);
      if OK then
         Build_ID := Rep.words (0);
      end if;
   end Start_Build;

   procedure Poll_Build
     (Build_ID     : Unsigned_64;
      State        : out Unsigned_64;
      Exit_Code    : out Unsigned_64;
      Chunk        : out String;
      Chunk_Length : out Natural;
      OK           : out Boolean)
   is
      Rep : Message;
      Loan_OK : Boolean;
   begin
      State := SP.Build_Unknown;
      Exit_Code := 255;
      Chunk_Length := 0;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      OK := Call_Lent (Ctl_EP, SP.Poll_Build_Operation, Build_ID,
                       0, 0, 0, Writable => True, Reply => Rep);
      if OK then
         State := Rep.words (0);
         Exit_Code := Rep.words (1);
         Get_Loan (Natural (Unsigned_64'Min (Rep.words (2), SP.Buffer_Bytes)), Chunk, Chunk_Length);
      end if;
   end Poll_Build;

   procedure Activate_Digest
     (Service     : String;
      Hex_Digest  : String;
      Try_Seconds : Unsigned_64;
      Label       : String;
      Outcome     : out Unsigned_64;
      Detail      : out Unsigned_64;
      Current     : out Unsigned_64;
      Message     : out String;
      Msg_Length  : out Natural;
      OK          : out Boolean)
   is
      Rep : CuBit.Messages.Message;
      Loan_OK : Boolean;
      Payload : constant String := Service & Hex_Digest & Label;
   begin
      Outcome := 0; Detail := 0; Current := 0; Message := [others => ' ']; Msg_Length := 0;
      if Hex_Digest'Length /= 64 or else Payload'Length > SP.Buffer_Bytes then
         OK := False;
         return;
      end if;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      Put_Loan (Payload);
      OK := Call_Lent
        (Ctl_EP, SP.Activate_Digest_Operation,
         Unsigned_64 (Service'Length), Try_Seconds, Unsigned_64 (Label'Length), 0,
         Writable => True, Reply => Rep);
      if OK then
         Outcome := Rep.words (0);
         Detail := Rep.words (1);
         Current := Rep.words (2);
         Read_Action_Msg (Message, Msg_Length);
      end if;
   end Activate_Digest;

   procedure GC_Storehouse
     (Keep_Recent : Unsigned_64;
      Removed     : out Unsigned_64;
      Kept        : out Unsigned_64;
      OK          : out Boolean)
   is
      Rep : Message;
   begin
      Removed := 0; Kept := 0;
      OK := Call_Plain (Ctl_EP, SP.GC_Storehouse_Operation, Keep_Recent, 0, 0, 0, Rep);
      if OK then
         Removed := Rep.words (0);
         Kept := Rep.words (1);
      end if;
   end GC_Storehouse;

   procedure Run_Digest
     (Hex_Digest : String;
      Exit_Code  : out Unsigned_64;
      Summary    : out String;
      Sum_Length : out Natural;
      OK         : out Boolean)
   is
      Rep : Message;
      Loan_OK : Boolean;
   begin
      Exit_Code := 0;
      Summary := [others => ' '];
      Sum_Length := 0;
      if Hex_Digest'Length /= 64 then
         OK := False;
         return;
      end if;
      Ensure_Loan (Loan_OK);
      if not Loan_OK then OK := False; return; end if;
      Put_Loan (Hex_Digest);
      OK := Call_Lent (Ctl_EP, SP.Run_Digest_Operation, 64, 0, 0, 0,
                       Writable => True, Reply => Rep);
      if OK then
         Exit_Code := Rep.words (0);
         Get_Loan (Natural (Unsigned_64'Min (Rep.words (1), SP.Buffer_Bytes)), Summary, Sum_Length);
      end if;
   end Run_Digest;

end CuBit.Snapshot_Client;
