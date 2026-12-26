------------------------------------------------------------------------------
--  lexicon.svc (docs/lexicon.md): the dictionary, thesaurus and spelling
--  service. It registers the "lexicon" role, reads the lexicon image once,
--  and serves Lexicon_Channel channels: each request is one
--  Lexicon_Answers operation, answered with one page of Lexicon_Wire items.
--  Every client (the Dictionary app, CCL hosts, any app granted the
--  service) uses the same channel, so there is no app-private API.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Foundation;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Service;
with Interfaces; use Interfaces;
with CuBit.Channel_Servers;
with CuBit.Channels;
with CuBit.Control_Events;
with CuBit.Logging;
with CuBit.Log_Records;
with CuBit.Messages; use CuBit.Messages;
with Lexicon_Answers;
with Lexicon_Channel;
with Lexicon_Images;
with Lexicon_Loading;
with Startup;

procedure Main is
   use ASCII;
   package LC renames Lexicon_Channel;
   package LA renames Lexicon_Answers;
   use type Lexicon_Loading.Image_Access;

   --  Every process procmgr handed the service may open channels: the
   --  manifest's request is the authority; limits are the offer's.
   function Admit (Offer : Positive; From : Process_ID; Badge : Unsigned_64) return Boolean is
      pragma Unreferenced (Badge);
   begin
      return Offer = 1 and then From /= No_Process;
   end Admit;
   function Can_Serve_Another (Offer : Positive) return Boolean is (Offer = 1);

   package Servers is new CuBit.Channel_Servers
     (RC => LC.RC, Offer_Count => 1, Admit => Admit, Can_Serve_Another => Can_Serve_Another);

   --  Requests served per channel per turn before the next channel's.
   BUDGET : constant := 8;
   --  Reading the image at startup: one deadline for the whole read.
   LOAD_BUDGET_MS : constant := 30_000;
   REPLY_UNKNOWN : constant Unsigned_32 := 16#F001#;

   S : Servers.Server;
   Data : Lexicon_Loading.Image_Access;
   Layout : Lexicon_Images.Layout;
   Loaded : Lexicon_Loading.Load_Result;
   Logger : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);
   Served : Unsigned_64 := 0;

   procedure Log (Text : String) is
      Value : constant CuBit.Log_Records.Decoded := CuBit.Log_Records.Make (Text);
      Submitted : Boolean;
   begin
      debugPrint (Text & LF);
      if Value.Success then
         CuBit.Logging.Emit (Logger, Value.Value, Submitted);
      end if;
   end Log;

   --  One request, copied out of the client's region: validate, answer.
   function Answer_Of (Item : LC.Request) return LC.Result is
      Reply : LC.Result;
      Used : Natural;
   begin
      if Data = null then
         Reply.Status := LC.Answer_Status'Enum_Rep (LC.No_Lexicon);
         return Reply;
      end if;
      if Item.Operation > LA.Operation'Pos (LA.Operation'Last)
        or else Natural (Item.Length) > LC.REQUEST_TEXT_BYTES
        or else Natural (Item.Suggestions) > LA.MAXIMUM_SUGGESTIONS
      then
         Reply.Status := LC.Answer_Status'Enum_Rep (LC.Malformed);
         return Reply;
      end if;
      declare
         Text : String (1 .. Natural (Item.Length));
      begin
         for I in Text'Range loop
            Text (I) := Item.Text (I);
         end loop;
         LA.Answer (Data.all, Layout, LA.Operation'Val (Item.Operation), Text, Item.Resume,
                    Natural (Item.Suggestions), Reply.Bytes, Used);
      end;
      Reply.Status := LC.Answer_Status'Enum_Rep (LC.Answered);
      Reply.Length := Unsigned_16 (Used);
      return Reply;
   end Answer_Of;

   procedure Serve (I : Servers.Index) is
      Item : LC.RC.Queues.Submission;
      Got : Boolean;
   begin
      for K in 1 .. BUDGET loop
         Servers.Take (S, I, Item, Got);
         exit when not Got;
         Servers.Complete (S, I, Item.Tag, Answer_Of (Item.Item));
         Served := Served + 1;
      end loop;
      Servers.Served (S, I);
   end Serve;

   procedure Init_Lexicon (OK : out Boolean) is
      Configured : Boolean;
   begin
      OK := False;
      debugPrint ("lexicon: starting" & LF);
      Servers.Configure
        (S, [1 => (Element => LC.Element,
                   Per_Client => Startup.Channels.Com_Cubit_Lexicon_Per_Client,
                   Total => Startup.Channels.Com_Cubit_Lexicon_Total,
                   Service => Startup.Channels.Com_Cubit_Lexicon_Class)], Configured);
      if not Configured then
         debugPrint ("lexicon: no memory for the channel table" & LF);
         return;
      end if;
      Lexicon_Loading.Load (LOAD_BUDGET_MS, Data, Layout, Loaded);
      Log ("lexicon: image " & Lexicon_Loading.Describe (Loaded) &
           (if Data /= null then "," & Lexicon_Images.Word_Count (Layout)'Image & " words" else ""));
      OK := True;
   end Init_Lexicon;

   procedure On_Lexicon_Event
     (Event : CuBit.Control_Events.Event;
      Done  : in out Boolean)
   is
      pragma Unreferenced (Done);
      Ended : Boolean := False;
      I     : Servers.Index := Servers.Index'First;
      pragma Warnings (Off, Ended);
      pragma Warnings (Off, I);
   begin
      Servers.Handle_Event (S, Event, Ended, I);
   end On_Lexicon_Event;

   procedure Handle_Lexicon_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Is_Open, Is_Close : Boolean := False;
      Opened, Ended     : Boolean := False;
      I         : Servers.Index := Servers.Index'First;
      Reply_Msg : Message;
      Ignore    : Unsigned_64;
      pragma Warnings (Off, Opened);
      pragma Warnings (Off, Ended);
      pragma Warnings (Off, I);
      pragma Warnings (Off, Ignore);
   begin
      Servers.Handle_Close (S, From, Request, Is_Close, Ended, I);
      if not Is_Close then
         Servers.Handle_Open (S, From, Request, Is_Open, Reply_Msg, Opened, I);
         if Is_Open then
            Ignore := CuBit.Channels.Reply_Open (From, Reply_Msg);
         else
            Reply_Msg := NULL_MESSAGE;
            Reply_Msg.tag := (label => REPLY_UNKNOWN, length => 1, protocol => 0, ipc => <>,
                              reserved => 0);
            Reply_Msg.words (0) := Unsigned_64 (Request.tag.label);
            Ignore := reply (From, Reply_Msg);
         end if;
      end if;
   end Handle_Lexicon_Request;

   Need_Immediate_Turn : Boolean := False;

   procedure On_Lexicon_Registered is
   begin
      debugPrint ("lexicon: registered" & LF);
   end On_Lexicon_Registered;

   procedure Tick_Lexicon
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
      Found : Boolean;
      I     : Servers.Index;
   begin
      Servers.Look_All (S);
      loop
         Servers.Next (S, Found, I);
         exit when not Found;
         Serve (I);
      end loop;
      Servers.Wake_Owed (S);
      Need_Immediate_Turn := not Servers.Arm (S);
   end Tick_Lexicon;

   function Lexicon_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
   begin
      if Need_Immediate_Turn then
         return Now;
      end if;
      return CuBit.Foundation.Lifecycle.Forever_Deadline (Now);
   end Lexicon_Deadline;

   package Lexicon_Service is new CuBit.Foundation.Service
     (Service_Role           => CuBit.Foundation.Role_ID (LC.Service_Role),
      Max_Carried_Handles    => 4,
      Deliver_Control_Events => True,
      Init                   => Init_Lexicon,
      On_Registered          => On_Lexicon_Registered,
      Handle_Request         => Handle_Lexicon_Request,
      Tick                   => Tick_Lexicon,
      On_Event               => On_Lexicon_Event,
      Next_Deadline          => Lexicon_Deadline,
      Quiesce                => CuBit.Foundation.Stateless_Exit);
begin
   Lexicon_Service.Run (Startup.Registration);
end Main;
