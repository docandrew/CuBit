------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.Control;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Process_List;
with CuBit.Process_Observer_Lists;
with CuBit.Threads;
with Desktop_Endpoints;

package body Desktop_Procmgr_Worker is
   use CuBit.Messages;
   use type System.Address;
   package N renames CuBit.Handles.Notifications;
   use type N.ABI.Outcome;

   Buffer_Bytes : constant := 8_192;
   type Byte_Array is array (0 .. Buffer_Bytes - 1) of Unsigned_8;

   Observer_EP : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Work_Notif  : N.Waitable := N.No_Waitable;
   Work_Waker  : N.Waker := N.No_Waker;
   Main_Waker  : N.Waker := N.No_Waker;

   Worker_Ready : Boolean := False;
   Stop_Flag    : Boolean := False with Atomic;

   List_Staging   : Byte_Array := [others => 0];
   List_Count     : Unsigned_64 := 0 with Volatile;
   List_Pending   : Boolean := False with Atomic;
   List_Completed : Boolean := False with Atomic;
   List_In_Flight : Boolean := False;

   Describe_Target    : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process with Volatile;
   Describe_Result    : Desktop_App_Describe.Answer;
   Describe_Pending   : Boolean := False with Atomic;
   Describe_Completed : Boolean := False with Atomic;
   Describe_In_Flight : Boolean := False;

   Launch_Name_Buf   : String (1 .. 255) := [others => ' '];
   Launch_Name_Len   : Natural range 0 .. 255 := 0 with Volatile;
   Launch_Token      : Unsigned_64 := 0 with Volatile;
   Launch_Request    : Message := NULL_MESSAGE with Volatile;
   Launch_Reply      : Message := NULL_MESSAGE with Volatile;
   Launch_Delivered  : Boolean := False with Volatile;
   Launch_Pending    : Boolean := False with Atomic;
   Launch_Completed  : Boolean := False with Atomic;
   Launch_In_Flight  : Boolean := False;
   Launch_Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Launch_Loan_Ready : Boolean := False;

   Exit_Found     : Boolean := False with Volatile;
   Exit_Msg       : Message := NULL_MESSAGE with Volatile;
   Exit_Pending   : Boolean := False with Atomic;
   Exit_Completed : Boolean := False with Atomic;
   Exit_In_Flight : Boolean := False;
   Exit_Retrigger : Boolean := False;

   procedure Wake_Main is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if N.Valid (Main_Waker) then
         Ignored := N.Wake (Main_Waker);
      end if;
   end Wake_Main;

   procedure Worker_Loop (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      loop
         Ignored := N.Wait (Work_Notif, N.Forever);
         exit when Stop_Flag;

         if Launch_Pending then
            declare
               Msg : Message := Launch_Request;
               Len : constant Natural := Launch_Name_Len;
               OK  : Boolean := False;
               Tag : MessageTag := NULL_TAG;
            begin
               Launch_Pending := False;
               if not Launch_Loan_Ready then
                  CuBit.Memory_Loans.Create_Mapped (1, Launch_Loan, OK);
                  Launch_Loan_Ready := OK;
               end if;
               if Launch_Loan_Ready and then Len in 1 .. 255 then
                  declare
                     Buf : array (0 .. 4095) of Unsigned_8 with Import, Address => Launch_Loan.Base;
                  begin
                     for I in 0 .. Len - 1 loop
                        Buf (I) := Unsigned_8 (Character'Pos (Launch_Name_Buf (1 + I)));
                     end loop;
                  end;
                  Tag := CuBit.Memory_Loans.Call_Lending
                    (Desktop_Endpoints.Launch, Msg, Launch_Loan, Writable => False,
                     Deadline => Deadline_After (5_000));
               end if;
               Launch_Delivered := Tag /= NULL_TAG;
               Launch_Reply := Msg;
               Launch_Completed := True;
               Wake_Main;
            end;
         end if;

         if Describe_Pending then
            declare
               Owner  : constant CuBit.Process_IDs.Process_ID := Describe_Target;
               Answer : Desktop_App_Describe.Answer;
            begin
               Describe_Pending := False;
               Desktop_App_Describe.Initialize;
               if Desktop_App_Describe.Ready then
                  Desktop_App_Describe.Describe (Owner, Answer);
               else
                  Answer := (Owner => Owner, others => <>);
               end if;
               Describe_Result := Answer;
               Describe_Completed := True;
               Wake_Main;
            end;
         end if;

         if List_Pending then
            declare
               Count : Unsigned_64;
            begin
               List_Pending := False;
               if CuBit.Handles.Valid (Observer_EP) then
                  Count := CuBit.Process_Observer_Lists.Read
                    (Observer_EP, List_Staging'Address, Buffer_Bytes);
                  if Count = Unsigned_64'Last then
                     Count := 0;
                  end if;
               else
                  Count := 0;
               end if;
               List_Count := Count;
               List_Completed := True;
               Wake_Main;
            end;
         end if;

         if Exit_Pending then
            declare
               Label      : Unsigned_32;
               Length     : Unsigned_8;
               Tag        : Unsigned_64;
               W0, W1, W2 : Unsigned_64;
               Found      : Boolean;
               Msg        : Message := NULL_MESSAGE;
            begin
               Exit_Pending := False;
               CuBit.Handles.Control.Take_Exit_Notice
                 (Label, Length, Tag, W0, W1, W2, Found, From_Wake_Badge => True);
               if Found then
                  Msg.tag := (label => Label, length => Length,
                              protocol => 0, ipc => No_IPC_Flags, reserved => 0);
                  Msg.authorityTag := Tag;
                  Msg.words := [W0, W1, W2, 0];
               end if;
               Exit_Found := Found;
               Exit_Msg := Msg;
               Exit_Completed := True;
               Wake_Main;
            end;
         end if;
      end loop;
   end Worker_Loop;

   procedure Start
     (Self_Process : CuBit.Handles.Process;
      Observer     : CuBit.Handles.Endpoint)
   is
      Started : Boolean := False;
   begin
      if Worker_Ready then
         return;
      end if;
      Observer_EP := Observer;
      if N.Create (Self_Process, Work_Notif) /= N.ABI.Ok
        or else N.Mint_Waker (Work_Notif, 1, Grant => False, Result => Work_Waker) /= N.ABI.Ok
        or else N.Mint_Thread_Waker (N.Self_Root_Badge, Grant => False, Result => Main_Waker) /= N.ABI.Ok
      then
         return;
      end if;
      CuBit.Threads.Start (Worker_Loop'Access, 0, Started);
      Worker_Ready := Started;
   end Start;

   function Ready return Boolean is (Worker_Ready);

   procedure Request_List is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if not Worker_Ready or else List_In_Flight then
         return;
      end if;
      List_Completed := False;
      List_In_Flight := True;
      List_Pending := True;
      Ignored := N.Wake (Work_Waker);
   end Request_List;

   function List_Busy return Boolean is (List_In_Flight);

   function List_Ready return Boolean is (List_In_Flight and then List_Completed);

   procedure Take_List
     (Into  : System.Address;
      Bytes : Unsigned_64;
      Count : out Unsigned_64)
   is
      Copy_Entries : constant Unsigned_64 :=
        Unsigned_64'Min (List_Count, Bytes / CuBit.Process_List.Entry_Bytes);
      Copy_Bytes   : constant Natural :=
        Natural (Unsigned_64'Min (Copy_Entries * CuBit.Process_List.Entry_Bytes, Buffer_Bytes));
   begin
      Count := Copy_Entries;
      if Copy_Bytes > 0 and then Into /= System.Null_Address then
         declare
            Dest : array (0 .. Copy_Bytes - 1) of Unsigned_8 with Import, Address => Into;
         begin
            for I in Dest'Range loop
               Dest (I) := List_Staging (I);
            end loop;
         end;
      end if;
      List_Completed := False;
      List_In_Flight := False;
   end Take_List;

   procedure Request_Describe (Owner : CuBit.Process_IDs.Process_ID) is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if not Worker_Ready or else Describe_In_Flight then
         return;
      end if;
      Describe_Completed := False;
      Describe_Target := Owner;
      Describe_In_Flight := True;
      Describe_Pending := True;
      Ignored := N.Wake (Work_Waker);
   end Request_Describe;

   function Describe_Busy return Boolean is (Describe_In_Flight);

   function Describe_Ready return Boolean is (Describe_In_Flight and then Describe_Completed);

   procedure Take_Describe (Result : out Desktop_App_Describe.Answer) is
   begin
      Result := Describe_Result;
      Describe_Completed := False;
      Describe_In_Flight := False;
   end Take_Describe;

   procedure Request_Launch
     (Token   : Unsigned_64;
      Name    : String;
      Request : CuBit.Messages.Message;
      Started : out Boolean)
   is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Started := False;
      if not Worker_Ready or else Launch_In_Flight or else Name'Length not in 1 .. 255 then
         return;
      end if;
      Launch_Completed := False;
      Launch_Token := Token;
      Launch_Name_Len := Name'Length;
      Launch_Name_Buf (1 .. Name'Length) := Name;
      Launch_Request := Request;
      Launch_In_Flight := True;
      Launch_Pending := True;
      Started := True;
      Ignored := N.Wake (Work_Waker);
   end Request_Launch;

   function Launch_Busy return Boolean is (Launch_In_Flight);

   function Launch_Ready return Boolean is (Launch_In_Flight and then Launch_Completed);

   procedure Take_Launch
     (Token     : out Unsigned_64;
      Delivered : out Boolean;
      Reply     : out CuBit.Messages.Message)
   is
   begin
      Token := Launch_Token;
      Delivered := Launch_Delivered;
      Reply := Launch_Reply;
      Launch_Completed := False;
      Launch_In_Flight := False;
   end Take_Launch;

   procedure Request_Exit_Notice is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if not Worker_Ready then
         return;
      end if;
      if Exit_In_Flight then
         Exit_Retrigger := True;
         return;
      end if;
      Exit_Completed := False;
      Exit_In_Flight := True;
      Exit_Pending := True;
      Ignored := N.Wake (Work_Waker);
   end Request_Exit_Notice;

   function Exit_Notice_Ready return Boolean is (Exit_In_Flight and then Exit_Completed);

   procedure Take_Exit_Notice
     (Found : out Boolean;
      Msg   : out CuBit.Messages.Message)
   is
      Again : constant Boolean := Exit_Retrigger;
   begin
      Found := Exit_Found;
      Msg := Exit_Msg;
      Exit_Completed := False;
      Exit_In_Flight := False;
      Exit_Retrigger := False;
      if Again or else Found then
         Request_Exit_Notice;
      end if;
   end Take_Exit_Notice;

   procedure Stop is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if not Worker_Ready then
         return;
      end if;
      Stop_Flag := True;
      if N.Valid (Work_Waker) then
         Ignored := N.Wake (Work_Waker);
      end if;
      Worker_Ready := False;
   end Stop;
end Desktop_Procmgr_Worker;
