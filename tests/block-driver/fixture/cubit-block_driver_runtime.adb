--  Test fixture body: requests and the clock come from Block_Script.
with CuBit.Handles.Block_Fixture;
with Block_Script; use Block_Script;
package body CuBit.Block_Driver_Runtime is
   procedure Next_Request
     (Sender : out Process_ID; Request : out Message; Found : out Boolean) is
   begin
      Found := Waiting > 0;
      if Found then
         Taken := Taken + 1;
         Sender := Queue (Taken).Sender;
         Request := Queue (Taken).Request;
      else
         Sender := 0;
         Request := NULL_MESSAGE;
      end if;
   end Next_Request;

   procedure Wait_Request (Sender : out Process_ID; Request : out Message) is
      Found : Boolean;
   begin
      Next_Request (Sender, Request, Found);
      pragma Assert (Found, "Wait_Request would block forever");
   end Wait_Request;

   procedure Keep_Reply (Saved : out CuBit.Handles.Reply; Kept : out Boolean) is
   begin
      Kept := not Refuse_Keep;
      Saved := (if Kept then CuBit.Handles.Block_Fixture.Reply_Of
                               (Unsigned_64 (Taken))
                else CuBit.Handles.No_Reply);
      if Kept then
         Kept_Replies := Kept_Replies + 1;
      end if;
   end Keep_Reply;

   procedure Answer (Saved : CuBit.Handles.Reply; Response : Message) is
   begin
      pragma Assert (CuBit.Handles."/=" (Saved, CuBit.Handles.No_Reply));
      Answered := Answered + 1;
      Answers (Answered) :=
        (Saved => True,
         Reply_Word => CuBit.Handles.Block_Fixture.Word_Of (Saved),
         To => 0, Response => Response);
   end Answer;

   procedure Respond (To : Process_ID; Response : Message) is
   begin
      Answered := Answered + 1;
      Answers (Answered) :=
        (Saved => False, Reply_Word => 0, To => To, Response => Response);
   end Respond;

   function Now return Unsigned_64 is (Clock);

   function Within (Since, Micros : Unsigned_64) return Boolean is
     (Clock - Since < Micros);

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
      pragma Unreferenced (Sender, Data_Pages);
   begin
      Client_Base := System.Null_Address;
      Server_Base := System.Null_Address;
      Arena_Bytes := 0;
      Client_Mem_Word := 0;
      Server_Mem_Word := 0;
      Peer_Waker_Word := 0;
      Accepted := False;
   end Accept_Ring;

   procedure Reply_Ring_Open
     (To              : Process_ID;
      Server_Mem_Word : Unsigned_64;
      Arena_Bytes     : Unsigned_64;
      Sent            : out Boolean)
   is
      pragma Unreferenced (To, Server_Mem_Word, Arena_Bytes);
   begin
      Sent := False;
   end Reply_Ring_Open;

   procedure Close_Ring
     (Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64)
   is
      pragma Unreferenced (Client_Mem_Word, Server_Mem_Word, Peer_Waker_Word);
   begin
      null;
   end Close_Ring;

   procedure Wake_Ring_Peer (Peer_Waker_Word : Unsigned_64) is
      pragma Unreferenced (Peer_Waker_Word);
   begin
      null;
   end Wake_Ring_Peer;

   function Ring_Peer_Alive (Client_Mem_Word : Unsigned_64) return Boolean is
      pragma Unreferenced (Client_Mem_Word);
   begin
      return True;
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
      pragma Unreferenced (Permit, Deadline, Consume_Events);
   begin
      null;
   end Wait_Activity_Until;

   procedure Relax is
   begin
      null;
   end Relax;
end CuBit.Block_Driver_Runtime;
