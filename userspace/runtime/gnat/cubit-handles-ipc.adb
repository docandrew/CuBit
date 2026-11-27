------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.IPC - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Wait_ABI;
with Ada.Unchecked_Conversion;
with System;
with System.Storage_Elements;
with CuBit.Handles.Kernel;

package body CuBit.Handles.IPC is

   package K renames CuBit.Handles.Kernel;
   use type ABI.Refusal;
   use type ABI.Kind;

   function Tag_Word is new Ada.Unchecked_Conversion (MessageTag, Unsigned_64);
   function Word_Tag is new Ada.Unchecked_Conversion (Unsigned_64, MessageTag);

   function Address_Word (A : System.Address) return Unsigned_64;
   function Closing (Word : Unsigned_64) return Close_Result;
   function Describing (Word : Unsigned_64) return Description;
   function Accepting (Msg : Message) return Message;
   function Kind_Of (Item : Carried) return Description;

   function Address_Word (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (A)));

   function Send (Target : Endpoint; Msg : Message; Deadline : Unsigned_64)
     return MessageTag is
     (Word_Tag (K.Call (K.Send_Via_Endpoint, K.Word (Target), Tag_Word (Msg.tag),
                        Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3),
                        Deadline)));

   function Call (Target : Endpoint; Msg : in out Message; Deadline : Unsigned_64)
     return MessageTag is
   begin
      return Word_Tag (K.Call (K.Call_Via_Endpoint, K.Word (Target),
                               Address_Word (Msg'Address), Deadline));
   end Call;

   function Submit (Target : Endpoint; Msg : Message; Token : Unsigned_64)
     return Boolean is
     (K.Call (K.Submit_Via_Endpoint, K.Word (Target), Tag_Word (Msg.tag),
              Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3), Token) = 1);

   function Save_Reply return Saved_Reply is
      Result : constant Unsigned_64 := K.Call (K.Move_Reply);
   begin
      if ABI.Is_Handle_Word (Result) then
         return (Saved => True, Handle => K.To_Reply (Result));
      end if;
      return (Saved => False, Why => K.Refusal_Of (Result));
   end Save_Reply;

   function Answer (Item : Reply; Msg : Message) return Boolean is
     (K.Call (K.Reply_And_Consume, K.Word (Item), Tag_Word (Msg.tag),
              Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3)) /= 0);

   function Closing (Word : Unsigned_64) return Close_Result is
      Result : constant Unsigned_64 := K.Call (K.Close_Handle, Word);
   begin
      if Result = 0 then
         return (Closed => True);
      end if;
      return (Closed => False, Why => K.Refusal_Of (Result));
   end Closing;

   function Close (Item : Endpoint) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Reply) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Process) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Cspace) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Device_Memory) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : IO_Ports) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Interrupt) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Notification) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Scheduling) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Carried) return Close_Result is
     (if Item.Kind = Present then Closing (Item.Word) else (Closed => True));

   function Describing (Word : Unsigned_64) return Description is
      Info   : aliased ABI.Inspection := [others => 0];
      Result : constant Unsigned_64 :=
        K.Call (K.Inspect, Word, Address_Word (Info'Address));
      Kind_Word : Unsigned_64;
   begin
      if Result /= 0 then   --  INSPECT_CAPABILITY: 0, or a refusal code
         return (Current => False, Why => K.Refusal_Of (Result));
      end if;
      Kind_Word := Info (ABI.Capability_Kind);
      if Kind_Word > ABI.Kind'Enum_Rep (ABI.Kind'Last) then
         return (Current => False, Why => ABI.Invalid_Argument);
      end if;
      return
        (Current       => True,
         Kind          => ABI.Kind'Enum_Val (Kind_Word),
         Held          =>
           (Read    => (Info (ABI.Rights_Mask) and ABI.Right_Read) /= 0,
            Write   => (Info (ABI.Rights_Mask) and ABI.Right_Write) /= 0,
            Execute => (Info (ABI.Rights_Mask) and ABI.Right_Execute) /= 0,
            Grant   => (Info (ABI.Rights_Mask) and ABI.Right_Grant) /= 0,
            Revoke  => (Info (ABI.Rights_Mask) and ABI.Right_Revoke) /= 0),
         Authority_Tag => Info (ABI.Authority_Tag),
         Object        => Info (ABI.Object),
         Parameter     => Info (ABI.Parameter));
   end Describing;

   function Describe (Item : Endpoint) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Process) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Device_Memory) return Description is
     (Describing (K.Word (Item)));
   function Describe (Item : IO_Ports) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Platform_Power) return Description is
     (Describing (K.Word (Item)));
   function Describe (Item : Trace) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Process_Listing) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Test_Console) return Description is (Describing (K.Word (Item)));
   function Describe (Item : VM_Create) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Interrupt) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Notification) return Description is
     (Describing (K.Word (Item)));
   function Describe (Item : Scheduling) return Description is (Describing (K.Word (Item)));

   function Carried_By (Reply_Message : Message) return Carried is
   begin
      if Reply_Message.tag.ipc.Capability_Transferred
        and then ABI.Is_Handle_Word (Reply_Message.authorityTag)
      then
         return (Kind => Present, Word => Reply_Message.authorityTag);
      elsif Reply_Message.tag.ipc.Capability_Refused then
         return (Kind => Refused, Why => K.Refusal_Of (Reply_Message.authorityTag));
      end if;
      return (Kind => Absent);
   end Carried_By;

   function Accepting (Msg : Message) return Message is
     ((tag => (label    => Msg.tag.label,
               length   => Msg.tag.length,
               protocol => Msg.tag.protocol,
               ipc      => (Msg.tag.ipc with delta Accepts_Capability => True),
               reserved => Msg.tag.reserved),
       authorityTag => Msg.authorityTag,
       words => Msg.words));

   function Call_Accepting
     (Target   : Endpoint;
      Msg      : in out Message;
      Deadline : Unsigned_64;
      Received : out Carried) return MessageTag
   is
      Result : MessageTag;
   begin
      Msg := Accepting (Msg);
      Result := Call (Target, Msg, Deadline);
      Received := Carried_By (Msg);
      return Result;
   end Call_Accepting;

   function Submit_Accepting (Target : Endpoint; Msg : Message; Token : Unsigned_64)
     return Boolean is (Submit (Target, Accepting (Msg), Token));

   --  The kind of a carried word, checked with the kernel.
   function Describe_Word (Word : Unsigned_64) return Description is (Describing (Word));

   function Kind_Of (Item : Carried) return Description is
     (if Item.Kind = Present then Describing (Item.Word)
      else (Current => False,
            Why => (if Item.Kind = Refused then Item.Why else ABI.Invalid_Handle)));

   function Accept_Endpoint (Item : Carried) return Accepted_Endpoint is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Endpoint then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Endpoint (Item.Word));
   end Accept_Endpoint;

   function Accept_Device_Memory (Item : Carried) return Accepted_Device_Memory is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Device_Memory then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Device_Memory (Item.Word));
   end Accept_Device_Memory;

   function Accept_IO_Ports (Item : Carried) return Accepted_IO_Ports is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.IO_Ports then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_IO_Ports (Item.Word));
   end Accept_IO_Ports;

   function Accept_Interrupt (Item : Carried) return Accepted_Interrupt is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Interrupt then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Interrupt (Item.Word));
   end Accept_Interrupt;

   function Accept_Notification (Item : Carried) return Accepted_Notification is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Notification then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Notification (Item.Word));
   end Accept_Notification;

   ---------------------------------------------------------------------------
   --  Handles in messages
   ---------------------------------------------------------------------------
   function Moved_Word (Word : Unsigned_64) return Sent_Handle;
   function Moved_Word (Word : Unsigned_64) return Sent_Handle is
     ((Words => [ABI.Source => Word, others => 0]));

   function Moved (Item : Endpoint) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Process) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Device_Memory) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : IO_Ports) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Interrupt) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Notification) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Scheduling) return Sent_Handle is (Moved_Word (K.Word (Item)));

   function Moved (Item : Carried) return Sent_Handle is (Moved_Word (Item.Word));

   function Copied (Copy : Derivation) return Sent_Handle is
      Words : ABI.Derivation := K.Derivation_Words (Copy);
   begin
      Words (ABI.Flags) := Words (ABI.Flags) or ABI.Copy_Handle;
      return (Words => Words);
   end Copied;

   --  A Capability_ABI.Transfer_List, as the kernel reads and writes it.
   type Entry_List is array (Handle_Index) of ABI.Derivation;
   type Transfer_List is record
      Header  : ABI.Transfer_Header := [others => 0];
      Entries : Entry_List := [others => [others => 0]];
      Words   : Handle_Words := [others => 0];
   end record
     with Size => ABI.Transfer_List_Bytes * 8;
   for Transfer_List use record
      Header  at 0 range 0 .. ABI.Transfer_Header_Bytes * 8 - 1;
      Entries at ABI.Transfer_Entries_Offset
        range 0 .. Max_Message_Handles * ABI.Derivation_Bytes * 8 - 1;
      Words   at ABI.Transfer_Words_Offset
        range 0 .. Max_Message_Handles * ABI.Word_Bytes * 8 - 1;
   end record;

   function List_Of (Handles : Sent_Handles; Capacity : Handle_Count) return Transfer_List;
   function Received_Of (List : Transfer_List) return Received_Handles;
   function Reply_Result_Of (Result : Unsigned_64; List : Transfer_List) return Reply_Result;

   function List_Of (Handles : Sent_Handles; Capacity : Handle_Count) return Transfer_List is
      List : Transfer_List;
   begin
      List.Header (ABI.Sent_Count) := Unsigned_64 (Handles'Length);
      List.Header (ABI.Take_Capacity) := Unsigned_64 (Capacity);
      for K in Handles'Range loop
         List.Entries (K - Handles'First + 1) := Handles (K).Words;
      end loop;
      return List;
   end List_Of;

   function Received_Of (List : Transfer_List) return Received_Handles is
      Count : constant Unsigned_64 := List.Header (ABI.Received_Count);
      Code  : constant Unsigned_64 := List.Header (ABI.Refusal_Code);
   begin
      if Count in 1 .. Max_Message_Handles then
         return (Count => Handle_Count (Count), Words => List.Words, Why => ABI.Not_Accepted);
      end if;
      return (Count => 0, Words => [others => 0],
              Why => (if ABI.Is_Refusal_Word (Code) then ABI.To_Refusal (Code)
                      else ABI.Not_Accepted));
   end Received_Of;

   function Carried_At (Item : Received_Handles; K : Handle_Index) return Carried is
     (if Item.Count = 0 then (Kind => Refused, Why => Item.Why)
      elsif K > Item.Count then (Kind => Absent)
      else (Kind => Present, Word => Item.Words (K)));

   function Reply_Result_Of (Result : Unsigned_64; List : Transfer_List) return Reply_Result is
      Why : Refusal;
      At_Entry : constant Unsigned_64 := List.Header (ABI.Refused_Entry);
   begin
      if ABI.Is_Handle_Word (Result) then
         return (Outcome => Transferred);
      end if;
      Why := K.Refusal_Of (Result);
      if Why in ABI.Limit_Reached | ABI.Table_Full | ABI.Out_Of_Memory then
         return (Outcome => Delivered_Refused, Why => Why, Refused_Entry => 0);
      end if;
      return (Outcome => Refused, Why => Why,
              Refused_Entry => (if At_Entry <= Max_Message_Handles
                                then Handle_Count (At_Entry) else 0));
   end Reply_Result_Of;

   function Reply_With
     (Requester : CuBit.Messages.Process_ID;
      Msg       : Message;
      Handles   : Sent_Handles) return Reply_Result
   is
      List   : aliased Transfer_List := List_Of (Handles, 0);
      Answer : aliased Message := Msg;
      Result : constant Unsigned_64 :=
        K.Call (K.Reply_With_Handles, CuBit.Messages.To_Word (Requester),
                Address_Word (Answer'Address), Address_Word (List'Address),
                ABI.Reply_Target'Enum_Rep (ABI.Current_Reply));
   begin
      return Reply_Result_Of (Result, List);
   end Reply_With;

   function Reply_Saved_With
     (Item : Reply; Msg : Message; Handles : Sent_Handles) return Reply_Result
   is
      List   : aliased Transfer_List := List_Of (Handles, 0);
      Answer : aliased Message := Msg;
      Result : constant Unsigned_64 :=
        K.Call (K.Reply_With_Handles, K.Word (Item),
                Address_Word (Answer'Address), Address_Word (List'Address),
                ABI.Reply_Target'Enum_Rep (ABI.Saved_Reply));
   begin
      return Reply_Result_Of (Result, List);
   end Reply_Saved_With;

   function Call_With
     (Target   : Endpoint;
      Msg      : in out Message;
      Deadline : Unsigned_64;
      Handles  : Sent_Handles;
      Capacity : Handle_Count) return Call_Result
   is
      List : aliased Transfer_List := List_Of (Handles, Capacity);
      Tag  : constant MessageTag :=
        Word_Tag (K.Call (K.Call_With_Handles, K.Word (Target),
                          Address_Word (Msg'Address), Address_Word (List'Address),
                          Deadline));
      At_Entry : constant Unsigned_64 := List.Header (ABI.Refused_Entry);
      Answered : constant Boolean :=
        List.Header (ABI.Outcome) = ABI.Call_Outcome'Enum_Rep (ABI.Answered);
   begin
      --  Answered (the kernel says so, never the tag): Refusal_Code is 0
      --  when the server took the handles and Not_Accepted when they are
      --  still this process's.
      return (Tag           => Tag,
              Received      => Received_Of (List),
              Refused_Entry => (if At_Entry <= Max_Message_Handles
                                then Handle_Count (At_Entry) else 0),
              Answered      => Answered,
              Sent_Taken    => Answered
                               and then Handles'Length > 0
                               and then List.Header (ABI.Refusal_Code) = 0);
   end Call_With;

   function Offers (Request : Message) return Boolean is
     (Request.tag.ipc.Capability_Offered);

   function Take_Offered
     (Requester : CuBit.Messages.Process_ID;
      Capacity  : Handle_Count := Max_Message_Handles) return Received_Handles
   is
      List   : aliased Transfer_List := List_Of ([], Capacity);
      Result : constant Unsigned_64 :=
        K.Call (K.Wait, Wait_ABI.Offered_Sources, Wait_ABI.Now,
                CuBit.Messages.To_Word (Requester), Address_Word (List'Address));
   begin
      if not ABI.Is_Handle_Word (Result) then
         return (Count => 0, Words => [others => 0], Why => K.Refusal_Of (Result));
      end if;
      return Received_Of (List);
   end Take_Offered;

end CuBit.Handles.IPC;
