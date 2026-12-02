------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Memory_Object_ABI;
with CuBit.Block_Devices;
with CuBit.Busy_Poll;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;

package body CuBit.Block_Driver_Runtime is

   package HIPC renames CuBit.Handles.IPC;
   package MA renames Memory_Object_ABI;
   package MO renames CuBit.Handles.Memory_Objects;
   package N renames CuBit.Handles.Notifications;

   Handles_Enabled : Boolean := False;

   procedure Ensure_Handles;
   procedure Ensure_Handles is
   begin
      if not Handles_Enabled then
         HIPC.Accept_Handles (4);
         Handles_Enabled := True;
      end if;
   end Ensure_Handles;

   procedure Next_Request
     (Sender : out Process_ID; Request : out Message; Found : out Boolean) is
   begin
      Ensure_Handles;
      Poll_Service_Request (Sender, Request, Found);
   end Next_Request;

   procedure Wait_Request (Sender : out Process_ID; Request : out Message) is
   begin
      Ensure_Handles;
      receive (Sender, Request);
   end Wait_Request;

   procedure Keep_Reply (Saved : out CuBit.Handles.Reply; Kept : out Boolean) is
      Result : constant HIPC.Saved_Reply := HIPC.Save_Reply;
   begin
      Kept := Result.Saved;
      Saved := (if Result.Saved then Result.Handle else CuBit.Handles.No_Reply);
   end Keep_Reply;

   procedure Answer (Saved : CuBit.Handles.Reply; Response : Message) is
      Ignored : Unsigned_64;
   begin
      Ignored := replyCap (Saved, Response);
   end Answer;

   procedure Respond (To : Process_ID; Response : Message) is
      Ignored : Unsigned_64;
   begin
      Ignored := reply (To, Response);
   end Respond;

   function Now return Unsigned_64 is (CuBit.Busy_Poll.Now);

   function Within (Since, Micros : Unsigned_64) return Boolean is
     (CuBit.Busy_Poll.Within (Since, Micros));

   procedure Accept_Ring
     (Sender          : Process_ID;
      Data_Pages      : Unsigned_64;
      Client_Base     : out System.Address;
      Server_Base     : out System.Address;
      Arena_Bytes     : out Unsigned_64;
      Client_Mem_Word : out Unsigned_64;
      Server_Mem_Word : out Unsigned_64;
      Peer_Waker_Word : out Unsigned_64;
      Accepted        : out Boolean)
   is
      Rec             : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 2);
      Client_Mem      : MO.Memory := MO.No_Memory;
      Mapped_Bytes    : Unsigned_64 := 0;
      Mapped_OK       : Boolean := False;
      Min_Client      : constant Unsigned_64 :=
        (CuBit.Block_Ring_Layout.Client_Ring_Pages + Data_Pages)
        * CuBit.Block_Ring_Layout.Page_Bytes;
      Server_Pages    : constant Unsigned_64 :=
        CuBit.Block_Ring_Layout.Server_Ring_Pages + Data_Pages;
      Server_Buf      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Server_OK       : Boolean := False;
      Peer_Wake       : HIPC.Accepted_Waker;
      Ignore_Close    : HIPC.Close_Result;
      Ignore_Waker    : Boolean;
      pragma Unreferenced (Ignore_Close, Ignore_Waker);
   begin
      Client_Base := System.Null_Address;
      Server_Base := System.Null_Address;
      Arena_Bytes := 0;
      Client_Mem_Word := 0;
      Server_Mem_Word := 0;
      Peer_Waker_Word := 0;
      Accepted := False;

      if Rec.Count /= 2 then
         for I in 1 .. Rec.Count loop
            Ignore_Close := HIPC.Close (HIPC.Carried_At (Rec, I));
         end loop;
         return;
      end if;

      --  Producer owns: map the client's SQ + write arena strictly read-only.
      CuBit.Memory_Loans.Map_Carried
        (Item         => HIPC.Carried_At (Rec, 1),
         Min_Bytes    => Min_Client,
         Writable     => False,
         Mem          => Client_Mem,
         Base         => Client_Base,
         Mapped_Bytes => Mapped_Bytes,
         OK           => Mapped_OK);
      if not Mapped_OK or else Mapped_Bytes < Min_Client then
         if MO.Valid (Client_Mem) then
            CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         end if;
         Ignore_Close := HIPC.Close (HIPC.Carried_At (Rec, 2));
         Client_Base := System.Null_Address;
         return;
      end if;

      Peer_Wake := HIPC.Accept_Waker (HIPC.Carried_At (Rec, 2));
      if not Peer_Wake.OK then
         Ignore_Close := HIPC.Close (HIPC.Carried_At (Rec, 2));
         CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         Client_Base := System.Null_Address;
         return;
      end if;

      --  Allocate the driver's own RW region (CQ + read arena); the client
      --  will receive a hardware read-only copy in Reply_Ring_Open.
      CuBit.Memory_Loans.Create_Mapped (Server_Pages, Server_Buf, Server_OK);
      if not Server_OK then
         Ignore_Waker := N.Close (Peer_Wake.Value);
         CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         Client_Base := System.Null_Address;
         return;
      end if;

      Server_Base := Server_Buf.Base;
      Arena_Bytes := Data_Pages * CuBit.Block_Ring_Layout.Page_Bytes;
      Client_Mem_Word := MO.Word_Of (Client_Mem);
      Server_Mem_Word := MO.Word_Of (Server_Buf.Mem);
      Peer_Waker_Word := N.Word_Of (Peer_Wake.Value);
      Accepted := True;
   end Accept_Ring;

   procedure Reply_Ring_Open
     (To              : Process_ID;
      Server_Mem_Word : Unsigned_64;
      Arena_Bytes     : Unsigned_64;
      Sent            : out Boolean)
   is
      use type N.ABI.Outcome;
      use type HIPC.Reply_Outcome;
      Server_Mem   : constant MO.Memory := MO.From_Word (Server_Mem_Word);
      Own_Waker    : N.Waker := N.No_Waker;
      Msg          : Message := NULL_MESSAGE;
      Result       : HIPC.Reply_Result;
      Ignore_Close : Boolean;
      Ignore_Reply : Unsigned_64;
      pragma Unreferenced (Ignore_Close, Ignore_Reply);
   begin
      Sent := False;
      if not MO.Valid (Server_Mem)
        or else N.Mint_Thread_Waker (N.Channel_Root_Badge, Grant => False, Result => Own_Waker)
          /= N.ABI.Ok
      then
         Msg.tag := (label => CuBit.Block_Devices.REPLY_ERROR, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Ignore_Reply := reply (To, Msg);
         return;
      end if;

      Msg.tag := (label => CuBit.Block_Devices.REPLY_OK, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Arena_Bytes, others => 0];
      Result := HIPC.Reply_With
        (To, Msg,
         [1 => HIPC.Copied (MO.Copy (Server_Mem, CuBit.Handles.Read_Only)),
          2 => HIPC.Moved (Own_Waker)]);
      if Result.Outcome /= HIPC.Transferred then
         Ignore_Close := N.Close (Own_Waker);
         if Result.Outcome = HIPC.Refused then
            Msg.tag.label := CuBit.Block_Devices.REPLY_ERROR;
            Msg.words := [others => 0];
            Ignore_Reply := reply (To, Msg);
         end if;
         return;
      end if;
      Sent := True;
   end Reply_Ring_Open;

   procedure Close_Ring
     (Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64)
   is
      Client_Mem   : MO.Memory := MO.From_Word (Client_Mem_Word);
      Server_Mem   : constant MO.Memory := MO.From_Word (Server_Mem_Word);
      Ignore_Rev   : MA.Outcome;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Rev, Ignore_Close);
   begin
      if MO.Valid (Client_Mem) then
         CuBit.Memory_Loans.Close_Mapped (Client_Mem);
      end if;
      if MO.Valid (Server_Mem) then
         Ignore_Rev := MO.Revoke (Server_Mem);
         Ignore_Close := MO.Close (Server_Mem);
      end if;
      if Peer_Waker_Word /= 0 then
         Ignore_Close := N.Close (N.To_Waker (Peer_Waker_Word));
      end if;
   end Close_Ring;

   procedure Wake_Ring_Peer (Peer_Waker_Word : Unsigned_64) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Peer_Waker_Word /= 0 then
         Ignore := N.Wake (N.To_Waker (Peer_Waker_Word));
      end if;
   end Wake_Ring_Peer;

   function Ring_Peer_Alive (Client_Mem_Word : Unsigned_64) return Boolean is
      use type MA.Outcome;
      Client_Mem : constant MO.Memory := MO.From_Word (Client_Mem_Word);
      Desc       : MO.Description;
   begin
      if not MO.Valid (Client_Mem) then
         return False;
      end if;
      if MO.Describe (Client_Mem, MA.Handle_View, Desc) /= MA.Done then
         return False;
      end if;
      return (Desc.Flags and MA.Describe_Current) /= 0
        and then (Desc.Flags and MA.Describe_Creator_Live) /= 0;
   end Ring_Peer_Alive;

   procedure Authorize_Wait
     (Guard  : CuBit.Block_Ring_Layout.Wait_Guard;
      Permit : out Armed_Wait)
   is
   begin
      Permit.Authorized := CuBit.Block_Ring_Layout.Sleep_Allowed (Guard);
   end Authorize_Wait;

   procedure Wait_Activity_Until
     (Permit         : Armed_Wait;
      Deadline       : Unsigned_64;
      Consume_Events : Boolean := False)
   is
      Event  : aliased Message;
      Wake   : Wake_Result;
      Ignore : Activity_Result;
      pragma Unreferenced (Ignore);
   begin
      if not Permit.Authorized then
         return;
      end if;
      Ensure_Handles;
      if Consume_Events then
         Wait_For_Activity_Or_Event (Deadline, Event, Wake);
         if Wake = Event_Taken and then Event.tag.label /= 0 then
            null;
         end if;
      else
         Ignore := Wait_For_Activity_Until (Deadline);
      end if;
   end Wait_Activity_Until;

   procedure Relax is
   begin
      CuBit.Busy_Poll.Relax;
   end Relax;
end CuBit.Block_Driver_Runtime;
