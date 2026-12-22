------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Exceptions;
with CuBit.Async_Requests;
with CuBit.Control_Events;
with CuBit.Handles.Control;
with CuBit.Handles.IPC;
with CuBit.Kernel_ABI;
with CuBit.Launch_Arguments;
with CuBit.Launch_Handles;
with CuBit.Memory_Loans;
with CuBit.Process_List;
with CuBit.Process_Observer_Lists;
with Desktop_Endpoints;

package body Desktop_Procmgr_Worker is
   use CuBit.Messages;
   use type System.Address;
   package AR renames CuBit.Async_Requests;
   package AW renames Desktop_Async_Worker;
   use type AR.Phase;

   Buffer_Bytes : constant := 8_192;
   type Byte_Array is array (0 .. Buffer_Bytes - 1) of Unsigned_8;

   Observer_EP   : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Adapter_Ready : Boolean := False;

   ---------------------------------------------------------------------------
   --  Lane 1: Bounded OP_LAUNCH queue (capacity 8, guarded by AW.Lock)
   ---------------------------------------------------------------------------
   Launch_Next_Order : Unsigned_64 := 0;

   type Launch_Slot_State is (Slot_Free, Slot_Pending, Slot_In_Flight, Slot_Done);
   type Launch_Slot is record
      State     : Launch_Slot_State := Slot_Free;
      Order     : Unsigned_64 := 0;
      Track     : AR.Tracker;
      Token     : Unsigned_64 := 0;
      Name      : String (1 .. 255) := [others => ' '];
      Name_Len  : Natural range 0 .. 255 := 0;
      Request   : Message := NULL_MESSAGE;
      Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Delivered : Boolean := False;
      Reply     : Message := NULL_MESSAGE;
      Started   : CuBit.Launching.Child := (others => <>);
   end record;

   subtype Launch_Slot_Index is Positive range 1 .. Launch_Capacity;
   Launch_Slots : array (Launch_Slot_Index) of Launch_Slot;

   ---------------------------------------------------------------------------
   --  Lane 0: Control / Describe / List / Exit_Notice (guarded by AW.Lock)
   ---------------------------------------------------------------------------
   List_Staging       : Byte_Array := [others => 0];
   Worker_List_Buf    : Byte_Array := [others => 0];
   List_Count         : Unsigned_64 := 0;
   List_Completed     : Boolean := False;
   List_In_Flight     : Boolean := False;

   Describe_Target    : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process;
   Describe_Result    : Desktop_App_Describe.Answer;
   Describe_Completed : Boolean := False;
   Describe_In_Flight : Boolean := False;

   type Child_Op_Kind is (Op_None, Op_Stop, Op_End, Op_Release);
   type Child_Op_Entry is record
      Kind   : Child_Op_Kind := Op_None;
      Target : CuBit.Launching.Child := (others => <>);
   end record;
   Child_Op_Cap : constant := 128;
   subtype Child_Op_Index is Natural range 0 .. Child_Op_Cap - 1;
   Child_Ops      : array (Child_Op_Index) of Child_Op_Entry := [others => <>];
   Child_Op_Head  : Child_Op_Index := 0;
   Child_Op_Count : Natural range 0 .. Child_Op_Cap := 0;

   Exit_Found     : Boolean := False;
   Exit_Msg       : Message := NULL_MESSAGE;
   Exit_Completed : Boolean := False;
   Exit_In_Flight : Boolean := False;
   Exit_Retrigger : Boolean := False;

   procedure Log_Error (Where : String; E : Ada.Exceptions.Exception_Occurrence) is
   begin
      declare
         Msg : constant String := Where & ": " & Ada.Exceptions.Exception_Information (E);
      begin
         debugPrint (Msg & ASCII.LF);
      end;
   exception
      when others =>
         null;
   end Log_Error;

   procedure Reset_Launch_Slot_Locked (Idx : Launch_Slot_Index) is
      Fresh_Track : AR.Tracker;
   begin
      Launch_Slots (Idx) := (State => Slot_Free, Track => Fresh_Track, others => <>);
   end Reset_Launch_Slot_Locked;

   function Any_Launch_Pending_Locked return Boolean is
   begin
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State = Slot_Pending then
            return True;
         end if;
      end loop;
      return False;
   end Any_Launch_Pending_Locked;

   function Any_Launch_Ready_Locked return Boolean is
   begin
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State = Slot_Done
           and then not AR.Detached (Launch_Slots (I).Track)
         then
            return True;
         end if;
      end loop;
      return False;
   end Any_Launch_Ready_Locked;

   procedure Enqueue_Child_Op_Locked
     (Kind     : Child_Op_Kind;
      Target   : CuBit.Launching.Child;
      Accepted : out Boolean)
   is
      Tail_Idx : Child_Op_Index;
   begin
      Accepted := False;
      if not CuBit.Handles.Valid (Target.Handle) then
         return;
      end if;
      if Child_Op_Count < Child_Op_Cap then
         Tail_Idx := (Child_Op_Head + Child_Op_Count) mod Child_Op_Cap;
         Child_Ops (Tail_Idx) := (Kind => Kind, Target => Target);
         Child_Op_Count := Child_Op_Count + 1;
         Accepted := True;
         AW.Set_Pending_Locked (AW.Job_Child_Ops, True);
      end if;
   end Enqueue_Child_Op_Locked;

   ---------------------------------------------------------------------------
   --  Worker Step Handlers (called on Desktop_Async_Worker with AW unlocked)
   ---------------------------------------------------------------------------
   procedure Step_Launch (More_Work : out Boolean; Notify_Main : out Boolean) is
      package HIPC renames CuBit.Handles.IPC;
      package LH   renames CuBit.Launch_Handles;
      Best_Idx         : Natural := 0;
      Best_Order       : Unsigned_64 := Unsigned_64'Last;
      Local_Token      : Unsigned_64 := 0;
      Local_Msg        : Message := NULL_MESSAGE;
      Local_Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Local_Detached   : Boolean := False;
      Tag              : MessageTag := NULL_TAG;
      Child_Out        : CuBit.Launching.Child := (others => <>);
      Received         : HIPC.Carried := (Kind => HIPC.Absent);
      Cap_OK           : Boolean := False;
      Ign_Child_Accept : Boolean := False;
      pragma Warnings (Off, Ign_Child_Accept);
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State = Slot_Pending
           and then Launch_Slots (I).Order < Best_Order
         then
            Best_Idx := I;
            Best_Order := Launch_Slots (I).Order;
         end if;
      end loop;
      if Best_Idx = 0 then
         AW.Set_Ready_Locked (AW.Job_Launch, Any_Launch_Ready_Locked);
         AW.Unlock;
         return;
      end if;

      Local_Token := Launch_Slots (Best_Idx).Token;
      Local_Msg := Launch_Slots (Best_Idx).Request;
      Local_Loan := Launch_Slots (Best_Idx).Loan;
      Local_Detached := AR.Detached (Launch_Slots (Best_Idx).Track);
      if Local_Detached then
         Launch_Slots (Best_Idx).Loan := CuBit.Memory_Loans.Empty_Buffer;
         Reset_Launch_Slot_Locked (Best_Idx);
         More_Work := Any_Launch_Pending_Locked;
         AW.Set_Ready_Locked (AW.Job_Launch, Any_Launch_Ready_Locked);
         AW.Unlock;
         if CuBit.Memory_Loans.Ready (Local_Loan) then
            CuBit.Memory_Loans.Close (Local_Loan);
         end if;
         return;
      end if;

      Launch_Slots (Best_Idx).State := Slot_In_Flight;
      AW.Unlock;

      begin
         if CuBit.Memory_Loans.Ready (Local_Loan) then
            declare
               Sent : constant HIPC.Sent_Handles (1 .. 1) :=
                 [1 => CuBit.Memory_Loans.Lend (Local_Loan, Writable => False)];
               Call_Res : HIPC.Call_Result;
            begin
               Call_Res := HIPC.Call_With
                 (Desktop_Endpoints.Launch, Local_Msg,
                  Deadline_After (5_000), Sent, Capacity => 1);
               Tag := Call_Res.Tag;
               Received :=
                 (if Call_Res.Received.Count > 0
                  then HIPC.Carried_At (Call_Res.Received, 1)
                  else (Kind => HIPC.Absent));
               if Tag.label = CuBit.Kernel_ABI.Reply_OK then
                  Child_Out.Process := CuBit.Process_IDs.From_Word (Local_Msg.words (0));
                  declare
                     Taken : constant HIPC.Accepted_Endpoint := HIPC.Accept_Endpoint (Received);
                     Ign   : HIPC.Close_Result;
                     pragma Unreferenced (Ign);
                  begin
                     if Taken.OK and then LH.Valid_Rights_Word (Local_Msg.words (1)) then
                        Child_Out.Handle := Taken.Value;
                        Child_Out.Rights := LH.Rights_Of (Local_Msg.words (1));
                     else
                        Ign := HIPC.Close (Received);
                     end if;
                  end;
               else
                  declare
                     Ign : constant HIPC.Close_Result := HIPC.Close (Received);
                     pragma Unreferenced (Ign);
                  begin
                     null;
                  end;
               end if;
            end;
         end if;
      exception
         when E : others =>
            Log_Error ("desktop: launch step exception", E);
            Tag := NULL_TAG;
            Local_Msg := NULL_MESSAGE;
            Child_Out := (others => <>);
            declare
               Ign : constant HIPC.Close_Result := HIPC.Close (Received);
               pragma Unreferenced (Ign);
            begin
               null;
            end;
      end;

      if CuBit.Memory_Loans.Ready (Local_Loan) then
         CuBit.Memory_Loans.Close (Local_Loan);
      end if;

      AW.Lock;
      if Launch_Slots (Best_Idx).State = Slot_In_Flight
        and then Launch_Slots (Best_Idx).Token = Local_Token
      then
         Launch_Slots (Best_Idx).Loan := CuBit.Memory_Loans.Empty_Buffer;
         AR.Capture
           (Launch_Slots (Best_Idx).Track, Local_Token,
            Valid => True, Accepted => Cap_OK);
         if AR.Detached (Launch_Slots (Best_Idx).Track) then
            if Cap_OK then
               AR.Release (Launch_Slots (Best_Idx).Track);
            end if;
            Reset_Launch_Slot_Locked (Best_Idx);
            if CuBit.Handles.Valid (Child_Out.Handle) then
               Enqueue_Child_Op_Locked (Op_Release, Child_Out, Ign_Child_Accept);
            end if;
         else
            Launch_Slots (Best_Idx).Delivered := Tag /= NULL_TAG;
            Launch_Slots (Best_Idx).Reply := Local_Msg;
            Launch_Slots (Best_Idx).Started := Child_Out;
            Launch_Slots (Best_Idx).State := Slot_Done;
            Notify_Main := True;
         end if;
      elsif CuBit.Handles.Valid (Child_Out.Handle) then
         Enqueue_Child_Op_Locked (Op_Release, Child_Out, Ign_Child_Accept);
      end if;
      More_Work := Any_Launch_Pending_Locked;
      AW.Set_Ready_Locked (AW.Job_Launch, Any_Launch_Ready_Locked);
      AW.Unlock;
   end Step_Launch;

   procedure Step_Child_Ops (More_Work : out Boolean; Notify_Main : out Boolean) is
      Has_Item : Boolean := False;
      Item     : Child_Op_Entry;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if Child_Op_Count > 0 then
         Has_Item := True;
         Item := Child_Ops (Child_Op_Head);
         Child_Ops (Child_Op_Head) := (Kind => Op_None, Target => (others => <>));
         Child_Op_Head := (Child_Op_Head + 1) mod Child_Op_Cap;
         Child_Op_Count := Child_Op_Count - 1;
         More_Work := Child_Op_Count > 0;
      end if;
      AW.Unlock;

      if not Has_Item then
         return;
      end if;

      case Item.Kind is
         when Op_None =>
            null;
         when Op_Stop =>
            declare
               Res : CuBit.Launching.Control_Result;
               pragma Warnings (Off, Res);
            begin
               CuBit.Launching.Send_Control
                 (Item.Target, CuBit.Control_Events.Stop, Res);
            end;
         when Op_End =>
            declare
               Res : CuBit.Launching.Launch_Result;
               pragma Warnings (Off, Res);
            begin
               CuBit.Launching.End_Child (Item.Target, Res);
               CuBit.Launching.Release (Item.Target);
            end;
         when Op_Release =>
            CuBit.Launching.Release (Item.Target);
      end case;
   end Step_Child_Ops;

   procedure Step_Exit_Notice (More_Work : out Boolean; Notify_Main : out Boolean) is
      Label      : Unsigned_32 := 0;
      Length     : Unsigned_8 := 0;
      Tag        : Unsigned_64 := 0;
      W0, W1, W2 : Unsigned_64 := 0;
      Found      : Boolean := False;
      Msg        : Message := NULL_MESSAGE;
   begin
      More_Work := False;
      Notify_Main := False;

      begin
         CuBit.Handles.Control.Take_Exit_Notice
           (Label, Length, Tag, W0, W1, W2, Found, From_Wake_Badge => True);
         if Found then
            Msg.tag := (label => Label, length => Length,
                        protocol => 0, ipc => No_IPC_Flags, reserved => 0);
            Msg.authorityTag := Tag;
            Msg.words := [W0, W1, W2, 0];
         end if;
      exception
         when E : others =>
            Log_Error ("desktop: exit notice step exception", E);
            Found := False;
            Msg := NULL_MESSAGE;
      end;

      AW.Lock;
      Exit_Found := Found;
      Exit_Msg := Msg;
      Exit_Completed := True;
      AW.Set_Ready_Locked (AW.Job_Exit_Notice, Exit_In_Flight and then Exit_Completed);
      AW.Unlock;
      Notify_Main := True;
   end Step_Exit_Notice;

   procedure Step_App_Describe (More_Work : out Boolean; Notify_Main : out Boolean) is
      Owner  : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process;
      Answer : Desktop_App_Describe.Answer;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      Owner := Describe_Target;
      AW.Unlock;

      Answer := (Owner => Owner, others => <>);
      begin
         Desktop_App_Describe.Initialize;
         if Desktop_App_Describe.Ready then
            Desktop_App_Describe.Describe (Owner, Answer);
         end if;
      exception
         when E : others =>
            Log_Error ("desktop: app describe step exception", E);
            Answer := (Owner => Owner, others => <>);
      end;

      AW.Lock;
      Describe_Result := Answer;
      Describe_Completed := True;
      AW.Set_Ready_Locked (AW.Job_App_Describe, Describe_In_Flight and then Describe_Completed);
      AW.Unlock;
      Notify_Main := True;
   end Step_App_Describe;

   procedure Step_Process_List (More_Work : out Boolean; Notify_Main : out Boolean) is
      Count      : Unsigned_64 := 0;
      Copy_Bytes : Natural := 0;
   begin
      More_Work := False;
      Notify_Main := False;

      begin
         if CuBit.Handles.Valid (Observer_EP) then
            Count := CuBit.Process_Observer_Lists.Read
              (Observer_EP, Worker_List_Buf'Address, Buffer_Bytes);
            if Count = Unsigned_64'Last then
               Count := 0;
            end if;
         end if;
      exception
         when E : others =>
            Log_Error ("desktop: process list step exception", E);
            Count := 0;
      end;

      Copy_Bytes := Natural (Unsigned_64'Min
        (Count * CuBit.Process_List.Entry_Bytes, Buffer_Bytes));

      AW.Lock;
      if Copy_Bytes > 0 then
         List_Staging (0 .. Copy_Bytes - 1) := Worker_List_Buf (0 .. Copy_Bytes - 1);
      end if;
      List_Count := Count;
      List_Completed := True;
      AW.Set_Ready_Locked (AW.Job_Process_List, List_In_Flight and then List_Completed);
      AW.Unlock;
      Notify_Main := True;
   end Step_Process_List;

   ---------------------------------------------------------------------------
   --  Public Threadless Adapter API
   ---------------------------------------------------------------------------
   procedure Start
     (Self_Process : CuBit.Handles.Process;
      Observer     : CuBit.Handles.Endpoint)
   is
      pragma Unreferenced (Self_Process);
   begin
      AW.Start;
      AW.Lock;
      if Adapter_Ready then
         AW.Unlock;
         return;
      end if;
      Observer_EP := Observer;
      AW.Register_Handler_Locked (AW.Job_Child_Ops, Step_Child_Ops'Access);
      AW.Register_Handler_Locked (AW.Job_Exit_Notice, Step_Exit_Notice'Access);
      AW.Register_Handler_Locked (AW.Job_App_Describe, Step_App_Describe'Access);
      AW.Register_Handler_Locked (AW.Job_Process_List, Step_Process_List'Access);
      AW.Register_Handler_Locked (AW.Job_Launch, Step_Launch'Access);
      Adapter_Ready := True;
      AW.Unlock;
   end Start;

   function Ready return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Adapter_Ready;
      AW.Unlock;
      return Result and then AW.Ready;
   end Ready;

   procedure Request_List is
   begin
      if not Ready then
         return;
      end if;
      AW.Lock;
      if not List_In_Flight then
         List_Completed := False;
         List_In_Flight := True;
         AW.Set_Ready_Locked (AW.Job_Process_List, False);
         AW.Set_Pending_Locked (AW.Job_Process_List, True);
      end if;
      AW.Unlock;
   end Request_List;

   function List_Busy return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := List_In_Flight;
      AW.Unlock;
      return Result;
   end List_Busy;

   function List_Ready return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := List_In_Flight and then List_Completed;
      AW.Unlock;
      return Result;
   end List_Ready;

   procedure Take_List
     (Into  : System.Address;
      Bytes : Unsigned_64;
      Count : out Unsigned_64)
   is
      Copy_Entries : Unsigned_64;
      Copy_Bytes   : Natural;
   begin
      AW.Lock;
      Copy_Entries := Unsigned_64'Min (List_Count, Bytes / CuBit.Process_List.Entry_Bytes);
      Copy_Bytes := Natural (Unsigned_64'Min
        (Copy_Entries * CuBit.Process_List.Entry_Bytes, Buffer_Bytes));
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
      AW.Set_Ready_Locked (AW.Job_Process_List, False);
      AW.Unlock;
   end Take_List;

   procedure Request_Describe (Owner : CuBit.Process_IDs.Process_ID) is
   begin
      if not Ready then
         return;
      end if;
      AW.Lock;
      if not Describe_In_Flight then
         Describe_Completed := False;
         Describe_Target := Owner;
         Describe_In_Flight := True;
         AW.Set_Ready_Locked (AW.Job_App_Describe, False);
         AW.Set_Pending_Locked (AW.Job_App_Describe, True);
      end if;
      AW.Unlock;
   end Request_Describe;

   function Describe_Busy return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Describe_In_Flight;
      AW.Unlock;
      return Result;
   end Describe_Busy;

   function Describe_Ready return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Describe_In_Flight and then Describe_Completed;
      AW.Unlock;
      return Result;
   end Describe_Ready;

   procedure Take_Describe (Result : out Desktop_App_Describe.Answer) is
   begin
      AW.Lock;
      Result := Describe_Result;
      Describe_Completed := False;
      Describe_In_Flight := False;
      AW.Set_Ready_Locked (AW.Job_App_Describe, False);
      AW.Unlock;
   end Take_Describe;

   procedure Try_Enqueue_Launch
     (Token    : Unsigned_64;
      Name     : String;
      Request  : CuBit.Messages.Message;
      Enqueued : out Boolean;
      Arg      : String := "")
   is
      package LA renames CuBit.Launch_Arguments;
      Free_Found : Boolean := False;
      Dup_Token  : Boolean := False;
      New_Loan   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK    : Boolean := False;
      Free_Idx   : Natural := 0;
      Accepted   : Boolean := False;
      Local_Req  : CuBit.Messages.Message := Request;
      Arg_Bytes  : Natural := 0;
      Arg_Data   : LA.Block (1 .. 1024) := [others => 0];
   begin
      Enqueued := False;
      if not Ready
        or else Token = 0
        or else Token = Unsigned_64'Last
        or else Name'Length not in 1 .. 255
      then
         return;
      end if;

      if Arg'Length > 0 and then Arg'Length <= 512 then
         declare
            Str_Bytes : constant Natural := Name'Length + 1 + Arg'Length + 1;
            BLen      : constant Natural := LA.Header_Bytes + Str_Bytes;
            Pos       : Positive := LA.Header_Bytes + 1;
            Has_Nul   : Boolean := False;
         begin
            for C of Name loop
               if C = ASCII.NUL then
                  Has_Nul := True;
               end if;
            end loop;
            for C of Arg loop
               if C = ASCII.NUL then
                  Has_Nul := True;
               end if;
            end loop;
            if not Has_Nul
              and then BLen <= Arg_Data'Length
              and then Name'Length + BLen <= 4096
            then
               --  Little-endian Launch_Arguments v4 header (16 bytes).
               Arg_Data (1) := Unsigned_8 (Unsigned_16 (LA.Format_Version) and 16#FF#);
               Arg_Data (2) := Unsigned_8 (Shift_Right (Unsigned_16 (LA.Format_Version), 8));
               Arg_Data (3) := 0;
               Arg_Data (4) := 0;
               Arg_Data (5) := 2; --  argv[0] = Name, argv[1] = Arg
               Arg_Data (6) := 0;
               Arg_Data (7) := 0;
               Arg_Data (8) := 0;
               Arg_Data (9 .. 12) := [others => 0];
               Arg_Data (13) := Unsigned_8 (Unsigned_32 (Str_Bytes) and 16#FF#);
               Arg_Data (14) := Unsigned_8 (Shift_Right (Unsigned_32 (Str_Bytes), 8) and 16#FF#);
               Arg_Data (15) := Unsigned_8 (Shift_Right (Unsigned_32 (Str_Bytes), 16) and 16#FF#);
               Arg_Data (16) := Unsigned_8 (Shift_Right (Unsigned_32 (Str_Bytes), 24) and 16#FF#);
               for C of Name loop
                  Arg_Data (Pos) := Unsigned_8 (Character'Pos (C));
                  Pos := Pos + 1;
               end loop;
               Arg_Data (Pos) := 0;
               Pos := Pos + 1;
               for C of Arg loop
                  Arg_Data (Pos) := Unsigned_8 (Character'Pos (C));
                  Pos := Pos + 1;
               end loop;
               Arg_Data (Pos) := 0;
               if LA."=" (LA.Validate (Arg_Data (1 .. BLen)), LA.Valid) then
                  Arg_Bytes := BLen;
                  Local_Req.words (2) := Unsigned_64 (BLen);
               end if;
            end if;
         end;
      end if;

      AW.Lock;
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State = Slot_Free then
            Free_Found := True;
         elsif Launch_Slots (I).Token = Token then
            Dup_Token := True;
         end if;
      end loop;
      AW.Unlock;

      if not Free_Found or else Dup_Token then
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (1, New_Loan, Loan_OK);
      if not Loan_OK then
         return;
      end if;

      declare
         Buf : array (0 .. 4095) of Unsigned_8 with Import, Address => New_Loan.Base;
      begin
         Buf := [others => 0];
         for I in 0 .. Name'Length - 1 loop
            Buf (I) := Unsigned_8 (Character'Pos (Name (Name'First + I)));
         end loop;
         for I in 0 .. Arg_Bytes - 1 loop
            Buf (Name'Length + I) := Arg_Data (1 + I);
         end loop;
      end;

      AW.Lock;
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State = Slot_Free and then Free_Idx = 0 then
            Free_Idx := I;
         elsif Launch_Slots (I).State /= Slot_Free and then Launch_Slots (I).Token = Token then
            Dup_Token := True;
         end if;
      end loop;
      if Free_Idx /= 0 and then not Dup_Token then
         Reset_Launch_Slot_Locked (Free_Idx);
         AR.Reserve (Launch_Slots (Free_Idx).Track, Token, Accepted);
         if Accepted then
            AR.Submitted (Launch_Slots (Free_Idx).Track, True);
            Launch_Next_Order := Launch_Next_Order + 1;
            Launch_Slots (Free_Idx).State := Slot_Pending;
            Launch_Slots (Free_Idx).Order := Launch_Next_Order;
            Launch_Slots (Free_Idx).Token := Token;
            Launch_Slots (Free_Idx).Name (1 .. Name'Length) := Name;
            Launch_Slots (Free_Idx).Name_Len := Name'Length;
            Launch_Slots (Free_Idx).Request := Local_Req;
            Launch_Slots (Free_Idx).Loan := New_Loan;
            Launch_Slots (Free_Idx).Delivered := False;
            Launch_Slots (Free_Idx).Reply := NULL_MESSAGE;
            Launch_Slots (Free_Idx).Started := (others => <>);
            Enqueued := True;
            AW.Set_Pending_Locked (AW.Job_Launch, True);
         end if;
      end if;
      AW.Unlock;

      if not Enqueued then
         CuBit.Memory_Loans.Close (New_Loan);
      end if;
   end Try_Enqueue_Launch;

   procedure Request_Launch
     (Token   : Unsigned_64;
      Name    : String;
      Request : CuBit.Messages.Message;
      Started : out Boolean;
      Arg     : String := "") is
   begin
      Try_Enqueue_Launch (Token, Name, Request, Started, Arg);
   end Request_Launch;

   procedure Abandon_Launch
     (Token : Unsigned_64;
      Found : out Boolean)
   is
      Loan_To_Close    : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Child_To_Release : CuBit.Launching.Child := (others => <>);
      Ign_Accepted     : Boolean := False;
      pragma Warnings (Off, Ign_Accepted);
   begin
      Found := False;
      if Token = 0 then
         return;
      end if;

      AW.Lock;
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State /= Slot_Free and then Launch_Slots (I).Token = Token then
            Found := True;
            AR.Stop (Launch_Slots (I).Track);
            if Launch_Slots (I).State = Slot_Done then
               Loan_To_Close := Launch_Slots (I).Loan;
               Child_To_Release := Launch_Slots (I).Started;
               if AR.State (Launch_Slots (I).Track) = AR.Completion_Ready then
                  AR.Release (Launch_Slots (I).Track);
               end if;
               Reset_Launch_Slot_Locked (I);
               if CuBit.Handles.Valid (Child_To_Release.Handle) then
                  Enqueue_Child_Op_Locked (Op_Release, Child_To_Release, Ign_Accepted);
               end if;
            else
               AW.Set_Pending_Locked (AW.Job_Launch, True);
            end if;
            exit;
         end if;
      end loop;
      AW.Set_Ready_Locked (AW.Job_Launch, Any_Launch_Ready_Locked);
      AW.Unlock;

      if CuBit.Memory_Loans.Ready (Loan_To_Close) then
         CuBit.Memory_Loans.Close (Loan_To_Close);
      end if;
   end Abandon_Launch;

   procedure Detach_Launch (Token : Unsigned_64) is
      Ignored : Boolean;
      pragma Warnings (Off, Ignored);
   begin
      Abandon_Launch (Token, Ignored);
   end Detach_Launch;

   function Launch_Queue_Full return Boolean is
      Full : Boolean := True;
   begin
      AW.Lock;
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State = Slot_Free then
            Full := False;
            exit;
         end if;
      end loop;
      AW.Unlock;
      return Full;
   end Launch_Queue_Full;

   function Launch_Active_Count return Natural is
      N_Count : Natural := 0;
   begin
      AW.Lock;
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State /= Slot_Free then
            N_Count := N_Count + 1;
         end if;
      end loop;
      AW.Unlock;
      return N_Count;
   end Launch_Active_Count;

   function Launch_Busy return Boolean is (Launch_Queue_Full);

   function Launch_Ready return Boolean is
      Has_Done : Boolean;
   begin
      AW.Lock;
      Has_Done := Any_Launch_Ready_Locked;
      AW.Unlock;
      return Has_Done;
   end Launch_Ready;

   procedure Take_Launch
     (Token     : out Unsigned_64;
      Delivered : out Boolean;
      Reply     : out CuBit.Messages.Message;
      Started   : out CuBit.Launching.Child)
   is
      Best_Idx   : Natural := 0;
      Best_Order : Unsigned_64 := Unsigned_64'Last;
      Loan_Close : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   begin
      Token := 0;
      Delivered := False;
      Reply := NULL_MESSAGE;
      Started := (others => <>);

      AW.Lock;
      for I in Launch_Slot_Index loop
         if Launch_Slots (I).State = Slot_Done
           and then not AR.Detached (Launch_Slots (I).Track)
           and then Launch_Slots (I).Order < Best_Order
         then
            Best_Idx := I;
            Best_Order := Launch_Slots (I).Order;
         end if;
      end loop;
      if Best_Idx /= 0 then
         Token := Launch_Slots (Best_Idx).Token;
         Delivered := Launch_Slots (Best_Idx).Delivered;
         Reply := Launch_Slots (Best_Idx).Reply;
         Started := Launch_Slots (Best_Idx).Started;
         Loan_Close := Launch_Slots (Best_Idx).Loan;
         if AR.State (Launch_Slots (Best_Idx).Track) = AR.Completion_Ready then
            AR.Release (Launch_Slots (Best_Idx).Track);
         end if;
         Reset_Launch_Slot_Locked (Best_Idx);
      end if;
      AW.Set_Ready_Locked (AW.Job_Launch, Any_Launch_Ready_Locked);
      AW.Unlock;

      if CuBit.Memory_Loans.Ready (Loan_Close) then
         CuBit.Memory_Loans.Close (Loan_Close);
      end if;
   end Take_Launch;

   procedure Enqueue_Child_Op
     (Kind     : Child_Op_Kind;
      Target   : CuBit.Launching.Child;
      Accepted : out Boolean) is
   begin
      Accepted := False;
      if not Ready or else not CuBit.Handles.Valid (Target.Handle) then
         return;
      end if;
      AW.Lock;
      Enqueue_Child_Op_Locked (Kind, Target, Accepted);
      AW.Unlock;
      if not Accepted then
         debugPrint ("desktop: child_ops queue full; control op deferred" & ASCII.LF);
      end if;
   end Enqueue_Child_Op;

   procedure Try_Request_Stop_Child (Target : CuBit.Launching.Child; Accepted : out Boolean) is
   begin
      Enqueue_Child_Op (Op_Stop, Target, Accepted);
   end Try_Request_Stop_Child;

   procedure Try_Request_End_Child (Target : CuBit.Launching.Child; Accepted : out Boolean) is
   begin
      Enqueue_Child_Op (Op_End, Target, Accepted);
   end Try_Request_End_Child;

   procedure Try_Request_Release_Child (Target : CuBit.Launching.Child; Accepted : out Boolean) is
   begin
      Enqueue_Child_Op (Op_Release, Target, Accepted);
   end Try_Request_Release_Child;

   procedure Request_Stop_Child (Target : CuBit.Launching.Child) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      Enqueue_Child_Op (Op_Stop, Target, Accepted);
   end Request_Stop_Child;

   procedure Request_End_Child (Target : CuBit.Launching.Child) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      Enqueue_Child_Op (Op_End, Target, Accepted);
   end Request_End_Child;

   procedure Request_Release_Child (Target : CuBit.Launching.Child) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      Enqueue_Child_Op (Op_Release, Target, Accepted);
   end Request_Release_Child;

   procedure Request_Exit_Notice is
   begin
      if not Ready then
         return;
      end if;
      AW.Lock;
      if Exit_In_Flight then
         Exit_Retrigger := True;
      else
         Exit_Completed := False;
         Exit_In_Flight := True;
         AW.Set_Ready_Locked (AW.Job_Exit_Notice, False);
         AW.Set_Pending_Locked (AW.Job_Exit_Notice, True);
      end if;
      AW.Unlock;
   end Request_Exit_Notice;

   function Exit_Notice_Ready return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Exit_In_Flight and then Exit_Completed;
      AW.Unlock;
      return Result;
   end Exit_Notice_Ready;

   procedure Take_Exit_Notice
     (Found : out Boolean;
      Msg   : out CuBit.Messages.Message)
   is
      Again : Boolean;
   begin
      AW.Lock;
      Again := Exit_Retrigger;
      Found := Exit_Found;
      Msg := Exit_Msg;
      Exit_Completed := False;
      Exit_In_Flight := False;
      Exit_Retrigger := False;
      if Again or else Found then
         Exit_In_Flight := True;
         AW.Set_Pending_Locked (AW.Job_Exit_Notice, True);
      end if;
      AW.Set_Ready_Locked (AW.Job_Exit_Notice, False);
      AW.Unlock;
   end Take_Exit_Notice;

   function Has_Ready return Boolean is
     (Launch_Ready or else Exit_Notice_Ready or else Describe_Ready or else List_Ready);

   function Work_Pending return Boolean is (Has_Ready);

   procedure Stop is
   begin
      AW.Lock;
      Adapter_Ready := False;
      AW.Unlock;

      AW.Stop;

      AW.Lock;
      for I in Launch_Slot_Index loop
         if CuBit.Memory_Loans.Ready (Launch_Slots (I).Loan) then
            CuBit.Memory_Loans.Close (Launch_Slots (I).Loan);
         end if;
         Reset_Launch_Slot_Locked (I);
      end loop;
      AW.Set_Ready_Locked (AW.Job_Launch, False);
      AW.Set_Ready_Locked (AW.Job_Exit_Notice, False);
      AW.Set_Ready_Locked (AW.Job_App_Describe, False);
      AW.Set_Ready_Locked (AW.Job_Process_List, False);
      AW.Unlock;
   end Stop;
end Desktop_Procmgr_Worker;
