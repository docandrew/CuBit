pragma Ada_2022;
with CuBit.Messages;
package body CuBit.Metric_Pages is

   procedure Bind (Item : in out Publisher; Target : CuBit.Handles.Endpoint) is
   begin
      Item.Slot := Target;
   end Bind;

   procedure Bind (Item : in out Observer; Target : CuBit.Handles.Endpoint) is
   begin
      Item.Slot := Target;
   end Bind;
   use CuBit.Messages;
   use type Protocol.Status;
   package Batches renames CuBit.Metric_Batches;
   package Loans renames CuBit.Memory_Loans;

   One_Page : constant := 1;

   function Request (Op : Protocol.Operation) return Message;
   function Reply_Status (Value : Message) return Protocol.Status;
   function Add (Left, Right : Unsigned_64) return Unsigned_64;

   function Request (Op : Protocol.Operation) return Message is
      Value : Message := NULL_MESSAGE;
   begin
      Value.tag := (label => Protocol.Operation'Enum_Rep (Op),
                    length => Protocol.Message_Words, protocol => 0, ipc => <>,
                    reserved => 0);
      return Value;
   end Request;

   function Reply_Status (Value : Message) return Protocol.Status is
   begin
      if Value.tag.length = Protocol.Message_Words and
        Value.tag.protocol = 0 and Value.tag.reserved = 0
      then
         for Candidate in Protocol.Status loop
            if Value.tag.label = Protocol.Status'Enum_Rep (Candidate) then
               return Candidate;
            end if;
         end loop;
      end if;
      return Protocol.Unavailable;
   end Reply_Status;

   function Add (Left, Right : Unsigned_64) return Unsigned_64 is
     (if Right > Unsigned_64'Last - Left then Unsigned_64'Last
      else Left + Right);

   function Dropped (Item : Publisher) return Unsigned_64 is
     (Batches.Dropped (Item.State));
   function Rejected (Item : Publisher) return Unsigned_64 is
     (Item.Refused);
   function Disabled (Item : Publisher) return Boolean is (Item.Off);
   function Has_Room (Item : Publisher) return Boolean is
     (Batches.Has_Room (Item.State));

   procedure Put
     (Item : in out Publisher; Value : Records.Metric_Record;
      Accepted : out Boolean) is
   begin
      Batches.Append (Item.State, Item.Pages, Value, Accepted);
   end Put;

   function Has_Group_Room (Item : Publisher) return Boolean is
     (not Item.Off and then Batches.Has_Group_Room (Item.State));

   procedure Put_Group
     (Item : in out Publisher; Values : Records.Trace_Group;
      Accepted : out Boolean) is
   begin
      if Item.Off then
         Item.Refused := Add (Item.Refused, 4);
         Accepted := False;
         return;
      end if;
      Batches.Append_Group (Item.State, Item.Pages, Values, Accepted);
   end Put_Group;

   procedure Flush
     (Item : in out Publisher; Submitted : out Boolean;
      Accepted_Count : out Unsigned_64)
   is
      Sealed, Created : Boolean;
      Page : Batches.Page_Id;
      Bytes : Unsigned_64;
      Msg : Message := Request (Protocol.Publish_Batch);
      Tag : MessageTag;
      Result : Protocol.Status;
   begin
      Submitted := False;
      Accepted_Count := 0;
      if Item.Off then
         return;
      end if;
      Batches.Seal (Item.State, Item.Pages, Sealed, Page, Bytes);
      if not Sealed then
         return;
      end if;
      if not Loans.Ready (Item.Bufs (Page)) then
         Loans.Create_Mapped (One_Page, Item.Bufs (Page), Created);
         if not Created then
            Item.Refused := Add (Item.Refused,
              Unsigned_64 (Batches.Used (Item.State, Page)));
            Batches.Complete (Item.State, Page);
            Item.Off := True;
            return;
         end if;
      end if;
      declare
         Shared : Records.Page_Words with Import, Address => Item.Bufs (Page).Base;
      begin
         Shared := Item.Pages (Page);
      end;
      Msg.words := [0, 0, Bytes, 0];
      Tag := Loans.Call_Lending
        (Item.Slot, Msg, Item.Bufs (Page), Writable => False,
         Deadline => CuBit.Messages.Deadline_After (2_000));
      if Ending_Of (Tag) /= Call_Answered then
         Item.Off := True;
         return;
      end if;
      Result := Reply_Status (Msg);
      if Result = Protocol.Unavailable then
         Item.Off := True;
         return;
      end if;
      if Result = Protocol.OK then
         Accepted_Count := Msg.words (0);
         Item.Refused := Add (Item.Refused, Msg.words (1));
         Submitted := True;
      else
         Item.Refused := Add (Item.Refused,
           Unsigned_64 (Batches.Used (Item.State, Page)));
         if Result = Protocol.Denied then
            Item.Off := True;
         end if;
      end if;
      Batches.Complete (Item.State, Page);
   end Flush;

   procedure Disconnect (Item : in out Publisher; Done : out Boolean) is
   begin
      Item.Off := True;
      for Page in Batches.Page_Id loop
         Loans.Close (Item.Bufs (Page));
      end loop;
      Done := True;
      for Page in Batches.Page_Id loop
         if Batches.In_Flight (Item.State, Page) then
            Done := False;
         end if;
      end loop;
   end Disconnect;

   procedure Query
     (Item : in out Observer; Cursor : Unsigned_64;
      Rows : out Protocol.Summary_Page; Written : out Protocol.Row_Count;
      Next : out Unsigned_64; Result : out Protocol.Status)
   is
      Msg : Message := Request (Protocol.Query_Summaries);
      Tag : MessageTag;
      Created : Boolean;
   begin
      Rows := [others => [others => 0]];
      Written := 0;
      Next := Cursor;
      Result := Protocol.Unavailable;
      if not Loans.Ready (Item.Buf) then
         Loans.Create_Mapped (One_Page, Item.Buf, Created);
         if not Created then
            return;
         end if;
      end if;
      Msg.words := [Cursor, 0, 0, Records.Page_Bytes];
      Tag := Loans.Call_Lending (Item.Slot, Msg, Item.Buf, Writable => True);
      Result := (if Ending_Of (Tag) /= Call_Answered then Protocol.Unavailable
                 else Reply_Status (Msg));
      if Result /= Protocol.OK then
         return;
      end if;
      if Msg.words (0) > Protocol.Rows_Per_Page or else
        Msg.words (1) < Cursor or else Msg.words (3) /= 0
      then
         Result := Protocol.Invalid_Request;
         return;
      end if;
      Written := Protocol.Row_Count (Msg.words (0));
      Next := Msg.words (1);
      declare
         Shared : Protocol.Summary_Page with Import, Address => Item.Buf.Base;
      begin
         Rows := Shared;
      end;
   end Query;
end CuBit.Metric_Pages;
