with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Metric_Records;
with Compositor_Requests;
with Observatory_Query_Lifetime;
package body Observatory_Metric_Observer with SPARK_Mode => Off is
   use Interfaces;
   use CuBit.Messages;
   package Loans renames CuBit.Memory_Loans;
   package P renames CuBit.Metric_Protocol;
   package Q renames Observatory_Metric_Queries;
   package L renames Observatory_Query_Lifetime;
   use type L.Phase;
   Page : P.Summary_Page := [others => [others => 0]];
   Buf : Loans.Buffer := Loans.Empty_Buffer;
   Has_Buf : Boolean := False;
   Life : L.State;
   Requested : Q.Cursor := 0;
   Reply : Q.Reply;
   function Disabled return Boolean is (L.Status (Life) = L.Failed);
   function Cleanup_Pending return Boolean is (Has_Buf);
   function Ready return Boolean is (L.Status (Life) = L.Ready);
   procedure Close is
   begin
      L.Fail (Life);
   end Close;
   procedure Begin_Query (Cursor : Q.Cursor; Sequence : in out Unsigned_64;
      Now : Unsigned_64; Submitted : out Boolean) is
      Token : Unsigned_64;
      Accepted : Boolean;
      Msg : Message := NULL_MESSAGE;
   begin
      Submitted := False;
      if L.Status (Life) /= L.Idle or else Has_Buf then return; end if;
      Compositor_Requests.Allocate (Sequence, Token);
      L.Start (Life, Token, Now, Accepted);
      if not Accepted then Close; return; end if;
      Requested := Cursor;
      Page := [others => [others => 0]];
      Loans.Create_Mapped (1, Buf, Has_Buf);
      if not Has_Buf then Close; return; end if;
      Msg.tag := (label => P.Operation'Enum_Rep (P.Query_Summaries), length => P.Message_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Cursor, 0, 0, CuBit.Metric_Records.Page_Bytes];
      declare
         Tag : constant MessageTag :=
           Loans.Call_Lending (Capability, Msg, Buf, Writable => True,
                               Deadline => Deadline_After (1_000));
      begin
         Submitted := Tag /= NULL_TAG;
         if not Submitted then
            Close;
            return;
         end if;
         declare
            Shared : P.Summary_Page with Import, Address => Buf.Base;
         begin
            Page := Shared;
         end;
         Reply := (True, 0, Tag.label, Tag.length,
                   CuBit.Messages.Flag_Byte (Tag), Tag.reserved,
                   [for I in Q.Words'Range => Msg.words (I)]);
         L.Receive (Life, Token, Q.Admitted (Reply, Requested));
      end;
   end Begin_Query;
   procedure Tick (Now : Unsigned_64) is
   begin
      L.Expire (Life, Now);
      if Has_Buf and then L.Status (Life) in L.Retiring | L.Failed then
         Loans.Close (Buf);
         Has_Buf := False;
         if L.Status (Life) = L.Retiring then
            if Q.Valid_Page (Reply, Requested, Page) then
               L.Retired (Life, True);
            else Close; end if;
         end if;
      end if;
   end Tick;
   procedure Take (Rows : out P.Summary_Page; Written : out P.Row_Count;
      Next : out Q.Cursor; Success : out Boolean) is
   begin
      Rows := [others => [others => 0]]; Written := 0; Next := Requested;
      Success := Ready;
      if not Success then return; end if;
      Rows := Page;
      Written := P.Row_Count (Reply.Payload (0)); Next := Q.Cursor (Reply.Payload (1));
      L.Consume (Life);
   end Take;
end Observatory_Metric_Observer;
