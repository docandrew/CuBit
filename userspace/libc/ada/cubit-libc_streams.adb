------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Capability_ABI;
with Endpoint_ABI;
with Memory_Object_ABI;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Channel_Rings;
with CuBit.Child_Exits;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Libc_Startup;
with CuBit.Startup_Tables;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Control_Events;
with CuBit.Protocols;
with CuBit.Stream_Regions;
with CuBit.Stream_Rings;

package body CuBit.Libc_Streams is

   package K renames CuBit.Kernel_ABI;
   package Rings renames CuBit.Channel_Rings;
   package Regions renames CuBit.Stream_Regions;
   package SR renames CuBit.Stream_Rings;
   package CC renames CuBit.Channel_Contracts;
   package CP renames CuBit.Channel_Protocol;
   use type CC.Channel_Kind;
   use type CC.Channel_Policy;

   use type Interfaces.C.int;
   use type Interfaces.C.long;

   --  CuBit.Streams' limits (tests/libc-ada checks them). A reader opens a
   --  channel on an outlet's connector (CuBit.Outlet_Channels) and gets its
   --  own read-only grant of the region, with grant events; the ring is
   --  CuBit.Stream_Regions'.
   Maximum_Streams : constant := 4;
   Maximum_Subscribers : constant := 8;

   subtype Subscriber_Slot is Natural range 0 .. Maximum_Subscribers - 1;
   type Subscriber is record
      Process : Unsigned_64 := 0;          --  0: free
      Grant   : Unsigned_64 := 0;          --  its slot
      Generation : Unsigned_64 := 0;
   end record;
   type Subscriber_Array is array (Subscriber_Slot) of Subscriber;

   type Stream_State is record
      Active : Boolean := False;
      Id     : Unsigned_16 := 0;
      Pages  : Natural := 0;              --  declared
      Base   : Unsigned_64 := 0;          --  the region
      Mem    : Unsigned_64 := 0;          --  CAP_MEMORY handle (0 if adopted)
      Writer : Rings.Producer;
      Element : Unsigned_16 := 0;         --  CuBit.Stream_Rings.ELEMENT_*
      Subscribers : Subscriber_Array;
   end record;
   Streams : array (0 .. Maximum_Streams - 1) of Stream_State;
   pragma Suppress_Initialization (Streams);

   function Find (Id : Unsigned_16) return Integer;
   function Find (Id : Unsigned_16) return Integer is
   begin
      for I in Streams'Range loop
         if Streams (I).Active and then Streams (I).Id = Id then
            return I;
         end if;
      end loop;
      return -1;
   end Find;

   function Free_Stream return Integer;
   function Free_Stream return Integer is
   begin
      for I in Streams'Range loop
         if not Streams (I).Active then
            return I;
         end if;
      end loop;
      return -1;
   end Free_Stream;

   procedure Adopt (Stream : Unsigned_16; Pages : Interfaces.C.unsigned; Base : System.Address) is
      Address : constant Unsigned_64 := Unsigned_64 (To_Integer (Base));
      Slot : constant Integer := Free_Stream;
   begin
      if Find (Stream) >= 0 or else Slot < 0 then
         return;
      end if;
      Streams (Slot) := (Active => True, Id => Stream, Pages => Natural (Pages),
                         Base => Address, Mem => 0,
                         Writer => Regions.Writer_Of (Address, Natural (Pages)),
                         Element => Regions.Element (Address),
                         Subscribers => [others => <>]);
   end Adopt;

   procedure Create (Stream : Unsigned_16; Pages : Interfaces.C.unsigned;
                     Type_Tag : Unsigned_16)
   is
      Slot : constant Integer := Free_Stream;
      Region_Pages : constant Unsigned_64 :=
        Unsigned_64 (SR.Region_Pages (Regions.Declared (Natural (Pages))));
      Self_Proc : constant Unsigned_64 := CuBit.Libc_Startup.Granted
        (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process);
      M : aliased K.Message := (others => <>);
      Tag, Mem, Base, Ignore : Unsigned_64 := 0;
   begin
      if Find (Stream) >= 0 or else Slot < 0 or else Self_Proc = 0 then
         return;
      end if;
      M := (Label => Unsigned_32 (Memory_Object_ABI.Create_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Create_Words),
            Words => [Region_Pages,
                      Memory_Object_ABI.Right_Read + Memory_Object_ABI.Right_Write
                      + Memory_Object_ABI.Right_Grant, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (K.Call_Endpoint, Self_Proc, Unsigned_64 (To_Integer (M'Address)), 0, K.Forever);
      if Tag = 0 or else Tag = K.Failed
        or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         return;
      end if;
      Mem := M.Words (Memory_Object_ABI.Value_Word);
      M := (Label => Unsigned_32 (Memory_Object_ABI.Map_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Map_Words),
            Words => [Memory_Object_ABI.Map_Read_Write, 0, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (K.Call_Endpoint, Mem, Unsigned_64 (To_Integer (M'Address)), 0, K.Forever);
      if Tag = 0 or else Tag = K.Failed
        or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         Ignore := CuBit.Kernel_Calls.Call (K.Close_Handle, Mem);
         return;
      end if;
      Base := M.Words (Memory_Object_ABI.Value_Word);
      if Base = 0 then
         Ignore := CuBit.Kernel_Calls.Call (K.Close_Handle, Mem);
         return;
      end if;
      Regions.Initialize (Base, Type_Tag);
      Streams (Slot) := (Active => True, Id => Stream, Pages => Natural (Pages),
                         Base => Base, Mem => Mem,
                         Writer => SR.New_Writer (SR.Ring_Bytes (Regions.Declared (Natural (Pages)))),
                         Element => Type_Tag,
                         Subscribers => [others => <>]);
   end Create;

   --  REPLY_RECV, answering only (Endpoint_ABI): the label and words.
   procedure Reply (To : Interfaces.C.long; Label : Unsigned_32;
                    W0, W1, W2, W3 : Unsigned_64 := 0);
   procedure Reply (To : Interfaces.C.long; Label : Unsigned_32;
                    W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      pragma Unreferenced (To);
      Answer : aliased K.Message :=
        (Label => Label, Words => [W0, W1, W2, W3], others => <>);
      Ignore : constant Unsigned_64 := CuBit.Kernel_Calls.Call
        (K.Reply_Recv, Endpoint_ABI.Reply_Current, Unsigned_64 (To_Integer (Answer'Address)),
         0, 0, 0, 0, Endpoint_ABI.Now);
   begin
      null;
   end Reply;

   function Number_Of (Stream : Natural; Slot : Subscriber_Slot) return Unsigned_64 is
     (Unsigned_64 (Stream) * Maximum_Subscribers + Unsigned_64 (Slot) + 1);

   function Element_Contract (Element : Unsigned_16) return CuBit.Protocols.Schema_Contract is
     (if Element = SR.ELEMENT_TEXT_LINE then CuBit.Protocols.TEXT_LINE_CONTRACT
      else CuBit.Protocols.RAW_BYTES_CONTRACT);

   procedure Reply_Refused (To : Interfaces.C.long; Why : CP.Open_Refusal);
   procedure Reply_Refused (To : Interfaces.C.long; Why : CP.Open_Refusal) is
   begin
      Reply (To, K.Reply_Error, CP.Open_Refusal'Enum_Rep (Why));
   end Reply_Refused;

   --  A reader opens a channel on an outlet (CuBit.Outlet_Channels): it gets
   --  its own read-only grant of the region, with grant events. The reply:
   --  its number here, the grant, the ring's pages.
   procedure Open_Reader (From : Interfaces.C.long; M : K.Message);
   procedure Open_Reader (From : Interfaces.C.long; M : K.Message) is
      Offered : CC.Contract;
      Decoded : Boolean;
      Index : constant Integer := Find (M.Reserved);
      Who : constant Unsigned_64 := Unsigned_64'Mod (From);
   begin
      CC.Decode ([M.Words (0), M.Words (1), M.Words (2)], Offered, Decoded);
      if not Decoded or else Index < 0 or else M.Length /= CP.Open_Words
        or else Offered.Kind /= CC.Queue or else Offered.Policy /= CC.Drop_Oldest
        or else not CuBit.Protocols.Compatible
                      (Element_Contract (Streams (Index).Element), Offered.Element)
      then
         Reply_Refused (From, CP.Unknown_Type);
         return;
      end if;
      declare
         S : Stream_State renames Streams (Index);
         Ring_Pages : constant Positive := SR.Ring_Pages (Regions.Declared (S.Pages));
         Answer : aliased K.Message := (others => <>);
         Raw_List : aliased array (1 .. Capability_ABI.Transfer_List_Bytes / 8) of Unsigned_64 := [others => 0];
         Header : Capability_ABI.Transfer_Header with Import, Address => Raw_List'Address;
         Entries : array (1 .. Capability_ABI.Max_Message_Handles) of Capability_ABI.Derivation
           with Import, Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Entries_Offset);
         Ignore : Unsigned_64;
      begin
         if S.Mem = 0 then
            Reply_Refused (From, CP.No_Room);
            return;
         end if;
         for Reader in Subscriber_Slot loop
            if S.Subscribers (Reader).Process = 0 then
               S.Subscribers (Reader) := (Process => Who, Grant => 0, Generation => 0);
               Answer := (Label => K.Reply_OK, Length => CP.Reply_Words,
                          Words => [Number_Of (Index, Reader), 0, Unsigned_64 (Ring_Pages), 0],
                          others => <>);
               Header (Capability_ABI.Sent_Count) := 1;
               Entries (1) :=
                 [Capability_ABI.Source => S.Mem,
                  Capability_ABI.Rights => Capability_ABI.Right_Read,
                  Capability_ABI.Flags  => Capability_ABI.Copy_Handle,
                  Capability_ABI.Tag    => 0,
                  Capability_ABI.Base   => 0,
                  Capability_ABI.Length => 0];
               Ignore := CuBit.Kernel_Calls.Call
                 (K.Reply_Recv, Endpoint_ABI.Reply_Current,
                  Unsigned_64 (To_Integer (Answer'Address)),
                  Unsigned_64 (To_Integer (Raw_List'Address)), 0, 0, 0, Endpoint_ABI.Now);
               return;
            end if;
         end loop;
         Reply_Refused (From, CP.No_Room);
      end;
   end Open_Reader;

   procedure Let_Go (Item : in out Subscriber);
   procedure Let_Go (Item : in out Subscriber) is
   begin
      Item := (others => <>);
   end Let_Go;

   function Handle_Message (From : Interfaces.C.long; Message : System.Address)
     return Interfaces.C.int
   is
      M : constant K.Message with Import, Address => Message;
      Number : constant Unsigned_64 := M.Words (0) - 1;
   begin
      if M.Label = CP.OP_OPEN_CONSUMING and then From /= 0 then
         Open_Reader (From, M);
         return 1;
      elsif M.Label = CP.OP_CLOSE and then From /= 0 then
         --  One-way: a reader let go of its channel.
         if M.Words (0) in 1 .. Maximum_Streams * Maximum_Subscribers then
            declare
               Item : Subscriber renames Streams (Natural (Number / Maximum_Subscribers))
                                          .Subscribers (Natural (Number mod Maximum_Subscribers));
            begin
               if Item.Process /= 0 and then Item.Process = Unsigned_64'Mod (From)
                 and then M.Length = CP.Close_Words
               then
                  Let_Go (Item);
               end if;
            end;
         end if;
         return 1;
      end if;
      return 0;                         --  not a stream request
   end Handle_Message;

   --  One pending request, if any (a program without a mailbox owner).
   procedure Poll_Subscription;
   procedure Note_Event (Item : System.Address)
   with Import, Convention => C, External_Name => "__cubit_note_event";

   --  A look (REPLY_RECV, deadline Now) answers the sender, an event's
   --  sender is 0, and Nothing when nothing waits.
   procedure Poll_Subscription is
      M : aliased K.Message := (others => <>);
      From : constant Unsigned_64 := CuBit.Kernel_Calls.Call
        (K.Reply_Recv, Endpoint_ABI.No_Reply, 0, 0,
         CuBit.Libc_Startup.Own_Recv_Handle, Unsigned_64 (To_Integer (M'Address)),
         0, Endpoint_ABI.Now);
      Ignore : Interfaces.C.int;
   begin
      if not Endpoint_ABI.Received (From) or else (From = 0 and then M.Label = 0) then
         return;
      elsif From = 0 and then (M.Label = CuBit.Child_Exits.Event_Label
                               or else M.Label = CuBit.Child_Exits.Notice_Label
                               or else M.Label = CuBit.Control_Events.Control_Label)
      then
         --  A child's exit belongs to waitpid's bookkeeping, and a control
         --  message to the process's default action, not here.
         Note_Event (M'Address);
      else
         Ignore := Handle_Message (Interfaces.C.long (From), M'Address);
      end if;
   end Poll_Subscription;

   function Write (Stream : Unsigned_16; Data : System.Address; Length : Unsigned_32;
                   Type_Tag : Unsigned_16) return Unsigned_32
   is
      pragma Unreferenced (Type_Tag);   --  the stream's, in the region
      Index : constant Integer := Find (Stream);
   begin
      if Index < 0 or else Length = 0 or else Length > Unsigned_32 (Rings.Maximum_Size) then
         return 0;
      end if;
      if Poll_On_Write /= 0 then
         Poll_Subscription;
      end if;
      --  As records the ring takes (at most half of it each).
      declare
         S : Stream_State renames Streams (Index);
         Largest : constant Positive := SR.Largest_Payload (S.Writer.Size);
         Left : Natural := Natural (Length);
         Position : Unsigned_64 := Unsigned_64 (To_Integer (Data));
         Chunk : Positive;
      begin
         while Left > 0 loop
            Chunk := Natural'Min (Left, Largest);
            if not Regions.Write (S.Base, S.Writer, To_Address (Integer_Address (Position)), Chunk)
            then
               return Length - Unsigned_32 (Left);
            end if;
            Position := Position + Unsigned_64 (Chunk);
            Left := Left - Chunk;
         end loop;
      end;
      return Length;
   end Write;

end CuBit.Libc_Streams;
