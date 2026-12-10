------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Capability_ABI;
with Memory_Object_ABI;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Datagram_Rings;
with CuBit.Handles.IPC;
with CuBit.Kernel_ABI;
with CuBit.Protocols;
with CuBit.Stream_Regions;

package body CuBit.Channels is
   use type CuBit.Messages.Process_ID;

   package Rings renames CuBit.Channel_Rings;
   package DR renames CuBit.Datagram_Rings;
   package KA renames CuBit.Kernel_ABI;
   package MO renames CuBit.Handles.Memory_Objects;
   package MA renames Memory_Object_ABI;
   package N renames CuBit.Handles.Notifications;
   package HIPC renames CuBit.Handles.IPC;
   use type CC.Channel_Policy;
   use type DR.Put_Result;
   use type DR.Take_Result;
   use type CuBit.Protocols.Wire_Size_Kind;
   use type N.ABI.Outcome;
   use type MA.Outcome;
   use type HIPC.Reply_Outcome;

   Page_Bytes : constant := CC.Page_Bytes;
   Word_Bytes : constant := 8;
   Consumer_Words_Offset : constant := 128;
   Waiting : constant := 1;
   Not_Waiting : constant := 0;

   ---------------------------------------------------------------------------
   --  Shared words
   ---------------------------------------------------------------------------

   function At_Byte (Base : Unsigned_64; Offset : Natural) return System.Address is
     (To_Address (Integer_Address (Base + Unsigned_64 (Offset))));

   function Word (Base : Unsigned_64; Offset : Natural) return Unsigned_64;
   function Word (Base : Unsigned_64; Offset : Natural) return Unsigned_64 is
      Value : constant Unsigned_64 with Import, Volatile, Address => At_Byte (Base, Offset);
   begin
      return Value;
   end Word;

   procedure Set_Word (Base : Unsigned_64; Offset : Natural; Value : Unsigned_64);
   procedure Set_Word (Base : Unsigned_64; Offset : Natural; Value : Unsigned_64) is
      Target : Unsigned_64 with Import, Volatile, Address => At_Byte (Base, Offset);
   begin
      Target := Value;
   end Set_Word;

   function Index_Word (Base : Unsigned_64; Offset : Natural) return Rings.Index is
     (Rings.Index (Word (Base, Offset) and 16#FFFF_FFFF#));

   procedure Fence;
   procedure Fence is
   begin
      System.Machine_Code.Asm ("", Clobber => "memory", Volatile => True);
   end Fence;

   procedure Full_Fence;
   procedure Full_Fence is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end Full_Fence;

   --  CAP_MEMORY objects retire synchronously on Close/Revoke: no async
   --  retirement queue is needed.
   function Retiring_Regions return Natural is (0);

   ---------------------------------------------------------------------------
   --  Regions (CAP_MEMORY)
   ---------------------------------------------------------------------------

   function Data_Bytes (Item : CC.Contract) return Unsigned_64 is
     (Unsigned_64 (CP.Region_Pages (Item)) * Page_Bytes)
   with Pre => CC.Valid (Item);

   function Ring_Size (Item : CC.Contract) return Rings.Ring_Size is
     (Item.Pages * Page_Bytes)
   with Pre => CC.Valid (Item) and then Item.Kind = CC.Queue;

   function Own_Region_Bytes (Item : CC.Contract; S : Side) return Unsigned_64 is
     (if Item.Kind = CC.Duplex
      then (if S = Producing then Data_Bytes (Item)
            else Unsigned_64 (CP.Acceptor_Region_Pages (Item)) * Page_Bytes)
      else
        (case S is
           when Producing => Data_Bytes (Item),
           when Consuming =>
             (if Item.Kind = CC.Queue and then CP.Needs_Index (Item.Policy)
              then CP.INDEX_BYTES else 0)));

   function Writable (Item : CC.Contract) return Boolean is (Item.Kind = CC.Arena);

   function Peer_Rights (Is_Writable : Boolean) return CuBit.Handles.Rights is
     (if Is_Writable then CuBit.Handles.Read_Write else CuBit.Handles.Read_Only);

   function Peer_Region_Bytes (Item : CC.Contract; S : Side) return Unsigned_64 is
     (Own_Region_Bytes (Item, (if S = Producing then Consuming else Producing)));

   --  Create and map this side's CAP_MEMORY region (zero-filled by the kernel).
   procedure Make_Own (C : in out Channel; Made : out Boolean);
   procedure Make_Own (C : in out Channel; Made : out Boolean) is
      Bytes : constant Unsigned_64 := Own_Region_Bytes (C.Item, C.This_Side);
      Pages : Unsigned_64;
      Mapped : System.Address;
      Ignore_Close : Boolean;
   begin
      Made := True;
      if Bytes = 0 then
         return;
      end if;
      Made := False;
      Pages := Bytes / Page_Bytes;
      if Pages not in MA.Page_Count then
         return;
      end if;
      if MO.Create (MO.Own_Process, Pages, Writable => True,
                    Item => C.Own_Mem, Grant => True) /= MA.Done
      then
         C.Own_Mem := MO.No_Memory;
         return;
      end if;
      if MO.Map (C.Own_Mem, Writable => True, Address => Mapped) /= MA.Done
        or else System."=" (Mapped, System.Null_Address)
      then
         Ignore_Close := MO.Close (C.Own_Mem);
         C.Own_Mem := MO.No_Memory;
         return;
      end if;
      C.Own_Base := Unsigned_64 (To_Integer (Mapped));
      C.Own_Bytes := Bytes;
      if C.This_Side = Producing and then C.Item.Kind /= CC.Duplex then
         Set_Word (C.Own_Base, CP.ELEMENT_OFFSET,
                   Unsigned_64 (C.Item.Element.Identity) and 16#FFFF#);
         if C.Item.Kind = CC.Queue then
            C.Writer := Rings.New_Producer (Ring_Size (C.Item));
         end if;
      end if;
      C.Has_Own := True;
      Made := True;
   end Make_Own;

   --  Map a received CAP_MEMORY handle after verifying its page count.
   procedure Map_Peer
     (C : in out Channel; Peer_Bytes : Unsigned_64; Mapped_OK : out Boolean);
   procedure Map_Peer
     (C : in out Channel; Peer_Bytes : Unsigned_64; Mapped_OK : out Boolean)
   is
      Desc : MO.Description;
      Mapped : System.Address;
      Need_Pages : constant Unsigned_64 := Peer_Bytes / Page_Bytes;
   begin
      Mapped_OK := False;
      if not MO.Valid (C.Peer_Mem) then
         return;
      end if;
      if MO.Describe (C.Peer_Mem, MA.Handle_View, Desc) /= MA.Done then
         return;
      end if;
      if (Desc.Value and (2 ** MA.Half_Bits - 1)) < Need_Pages then
         return;
      end if;
      if MO.Map (C.Peer_Mem, Writable => Writable (C.Item), Address => Mapped) /= MA.Done
        or else System."=" (Mapped, System.Null_Address)
      then
         return;
      end if;
      C.Has_Peer := True;
      C.Peer_Base := Unsigned_64 (To_Integer (Mapped));
      Mapped_OK := True;
   end Map_Peer;

   --  Accept waker and/or memory handles from a received handle list (order-independent).
   procedure Absorb_Handles (C : in out Channel; Rec : HIPC.Received_Handles);
   procedure Absorb_Handles (C : in out Channel; Rec : HIPC.Received_Handles) is
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_C);
   begin
      for K in 1 .. Rec.Count loop
         declare
            Carried : constant HIPC.Carried := HIPC.Carried_At (Rec, K);
            AW : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (Carried);
         begin
            if AW.OK and then not N.Valid (C.Peer_Waker) then
               C.Peer_Waker := AW.Value;
            else
               declare
                  AM : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (Carried);
               begin
                  if AM.OK and then not MO.Valid (C.Peer_Mem) then
                     C.Peer_Mem := AM.Value;
                  else
                     Ignore_C := HIPC.Close (Carried);
                  end if;
               end;
            end if;
         end;
      end loop;
   end Absorb_Handles;

   procedure Start_Reading (C : in out Channel);
   procedure Start_Reading (C : in out Channel) is
   begin
      if C.This_Side = Consuming and then C.Item.Kind = CC.Queue then
         C.Reader := Rings.New_Consumer
           (Ring_Size (C.Item), Index_Word (C.Peer_Base, CP.PRODUCED_OFFSET));
         C.Cursor := Index_Word (C.Peer_Base, CP.PRODUCED_OFFSET);
      end if;
   end Start_Reading;

   ---------------------------------------------------------------------------
   --  Opening
   ---------------------------------------------------------------------------

   function Label_For (S : Side) return Unsigned_32 is
     (if S = Producing then CP.OP_OPEN_PRODUCING else CP.OP_OPEN_CONSUMING);

   procedure Prepare_Open
     (Endpoint : CuBit.Handles.Endpoint; Item : CC.Contract; This_Side : Side;
      Connector : Unsigned_16; C : out Channel; M : out CuBit.Messages.Message;
      Prepared : out Boolean);
   procedure Prepare_Open
     (Endpoint : CuBit.Handles.Endpoint; Item : CC.Contract; This_Side : Side;
      Connector : Unsigned_16; C : out Channel; M : out CuBit.Messages.Message;
      Prepared : out Boolean)
   is
      Words : constant CC.Words := CC.Encode (Item);
   begin
      C := (Active => False, Item => Item, This_Side => This_Side, Opener => True,
            Endpoint => Endpoint, others => <>);
      M := CuBit.Messages.NULL_MESSAGE;
      Make_Own (C, Prepared);
      if not Prepared then
         return;
      end if;
      M.tag := (label => Label_For (This_Side), length => CP.Open_Words, protocol => 0, ipc => <>,
                reserved => Connector);
      M.words := [Words (0), Words (1), Words (2), 0];
   end Prepare_Open;

   function Needs_Own_Waker (Item : CC.Contract; This_Side : Side) return Boolean is
     (Item.Policy = CC.Lossless
      or else (Item.Policy = CC.Shed_Newest and then This_Side = Consuming));

   procedure Finish_Open
     (C : in out Channel; Reply : CuBit.Messages.Message;
      Result : out Open_Result; Refusal : out CP.Open_Refusal);
   procedure Finish_Open
     (C : in out Channel; Reply : CuBit.Messages.Message;
      Result : out Open_Result; Refusal : out CP.Open_Refusal)
   is
      Peer_Bytes : Unsigned_64;
      Mapped_OK : Boolean;
      Accepted_Pages : constant Unsigned_64 := Reply.words (2);
   begin
      Result := Failed;
      Refusal := CP.Unsupported;
      if Reply.tag.label /= KA.Reply_OK then
         if Reply.tag.label = KA.Reply_Error then
            Result := Refused;
            Refusal := (if CP.Is_Refusal_Code (Reply.words (0))
                        then CP.Open_Refusal'Enum_Val (Reply.words (0)) else CP.Unsupported);
         end if;
         Close (C);
         return;
      end if;
      if C.Item.Kind = CC.Queue and then Accepted_Pages /= 0 then
         if Accepted_Pages > Unsigned_64 (CC.Ring_Pages'Last)
           or else not CC.Valid ((C.Item with delta Pages => Natural (Accepted_Pages)))
           or else (C.This_Side = Producing and then Natural (Accepted_Pages) /= C.Item.Pages)
         then
            Close (C);
            return;
         end if;
         C.Item.Pages := Natural (Accepted_Pages);
      end if;
      C.Peer_Number := Reply.words (0);
      Peer_Bytes := Peer_Region_Bytes (C.Item, C.This_Side);
      if Peer_Bytes > 0 then
         Map_Peer (C, Peer_Bytes, Mapped_OK);
         if not Mapped_OK then
            Close (C);
            return;
         end if;
      end if;
      C.Active := True;
      Start_Reading (C);
      Result := Opened;
   end Finish_Open;

   procedure Open
     (Endpoint : CuBit.Handles.Endpoint; Item : CC.Contract; This_Side : Side;
      C : out Channel; Result : out Open_Result; Refusal : out CP.Open_Refusal;
      Connector : Unsigned_16 := 0;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
   is
      M          : CuBit.Messages.Message;
      Prepared   : Boolean;
      Own_Waker  : N.Waker := N.No_Waker;
      Has_Waker  : Boolean := False;
      Sent       : HIPC.Sent_Handles (1 .. 2);
      Send_Count : Natural := 0;
      Res        : HIPC.Call_Result;
      Ignore_B   : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      Refusal := CP.Unsupported;
      Prepare_Open (Endpoint, Item, This_Side, Connector, C, M, Prepared);
      if not Prepared then
         Result := Failed;
         return;
      end if;
      if Needs_Own_Waker (Item, This_Side)
        and then N.Mint_Thread_Waker (N.Channel_Root_Badge, Grant => False, Result => Own_Waker)
                 = N.ABI.Ok
      then
         Has_Waker := True;
         Send_Count := Send_Count + 1;
         Sent (Send_Count) := HIPC.Moved (Own_Waker);
      end if;
      if C.Has_Own then
         Send_Count := Send_Count + 1;
         Sent (Send_Count) :=
           HIPC.Copied (MO.Copy (C.Own_Mem, Peer_Rights (Writable (Item))));
      end if;
      Res := HIPC.Call_With (Endpoint, M, Deadline, Sent (1 .. Send_Count), Capacity => 2);
      if Has_Waker and then not Res.Sent_Taken then
         Ignore_B := N.Close (Own_Waker);
      end if;
      if not Res.Answered then
         Close (C);
         C.Open_Kernel_Refused := True;
         C.Open_Kernel_Why := Res.Received.Why;
         C.Open_Refused_Entry := Natural (Res.Refused_Entry);
         Result := Failed;
         Refusal :=
           (if CuBit.Handles.ABI."=" (Res.Received.Why, CuBit.Handles.ABI.Cross_Domain_Refused)
            then CP.Not_Admitted
            else CP.Unsupported);
         return;
      end if;
      if Res.Received.Count > 0 then
         Absorb_Handles (C, Res.Received);
      end if;
      Finish_Open (C, M, Result, Refusal);
   end Open;

   procedure Introduce
     (Broker : CuBit.Handles.Endpoint; Item : CC.Contract;
      Peer : out CuBit.Handles.Endpoint; Result : out Introduction_Result;
      Refusal : out CP.Open_Refusal; Connector : Unsigned_16 := 0;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
   is
      Words : constant CC.Words := CC.Encode (Item);
      M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Carried : CuBit.Handles.IPC.Carried;
      Ignore_Tag : CuBit.Messages.MessageTag;
   begin
      Peer := CuBit.Handles.No_Endpoint;
      Result := Failed;
      Refusal := CP.Unsupported;
      M.tag := (label => CP.OP_INTRODUCE, length => CP.Introduce_Words, protocol => 0, ipc => <>,
                reserved => Connector);
      M.words := [Words (0), Words (1), Words (2), 0];
      Ignore_Tag := CuBit.Handles.IPC.Call_Accepting (Broker, M, Deadline, Carried);
      if M.tag.label = KA.Reply_Error then
         Result := Refused;
         Refusal := (if CP.Is_Refusal_Code (M.words (0))
                     then CP.Open_Refusal'Enum_Val (M.words (0)) else CP.Unsupported);
         return;
      elsif M.tag.label /= KA.Reply_OK then
         return;
      end if;
      declare
         Accepted : constant CuBit.Handles.IPC.Accepted_Endpoint :=
           CuBit.Handles.IPC.Accept_Endpoint (Carried);
      begin
         if Accepted.OK then
            Peer := Accepted.Value;
            Result := Introduced;
         end if;
      end;
   end Introduce;

   procedure Decode_Introduce
     (Request : CuBit.Messages.Message; Is_Introduce : out Boolean; Valid : out Boolean;
      Item : out CC.Contract; Connector : out Unsigned_16)
   is
      Accepted : Boolean;
   begin
      Is_Introduce := Request.tag.label = CP.OP_INTRODUCE;
      Connector := Request.tag.reserved;
      Valid := False;
      Item := (others => <>);
      if not Is_Introduce or else Request.tag.length /= CP.Introduce_Words then
         return;
      end if;
      CC.Decode ([Request.words (0), Request.words (1), Request.words (2)], Item, Accepted);
      Valid := Accepted;
   end Decode_Introduce;

   function Introduction_Reply return CuBit.Messages.Message is
      M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
   begin
      M.tag := (label => KA.Reply_OK, length => 0, protocol => 0, ipc => <>, reserved => 0);
      return M;
   end Introduction_Reply;

   procedure Decode_Open
     (Request : CuBit.Messages.Message; Is_Open : out Boolean; Valid : out Boolean;
      Item : out CC.Contract; Opener_Side : out Side; Connector : out Unsigned_16)
   is
      Accepted : Boolean;
   begin
      Is_Open := Request.tag.label in CP.OP_OPEN_PRODUCING | CP.OP_OPEN_CONSUMING;
      Opener_Side := (if Request.tag.label = CP.OP_OPEN_PRODUCING then Producing else Consuming);
      Connector := Request.tag.reserved;
      Valid := False;
      Item := (others => <>);
      if not Is_Open or else Request.tag.length /= CP.Open_Words then
         return;
      end if;
      CC.Decode ([Request.words (0), Request.words (1), Request.words (2)], Item, Accepted);
      Valid := Accepted;
   end Decode_Open;

   function Refusal_Reply (Why : CP.Open_Refusal) return CuBit.Messages.Message is
      M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
   begin
      M.tag := (label => KA.Reply_Error, length => 1, protocol => 0, ipc => <>, reserved => 0);
      M.words (0) := CP.Open_Refusal'Enum_Rep (Why);
      return M;
   end Refusal_Reply;

   procedure Accept_Open
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Number : Unsigned_64; C : out Channel; Reply : out CuBit.Messages.Message)
   is
      Is_Open, Valid, Made, Mapped_OK : Boolean;
      Item : CC.Contract;
      Opener_Side : Side;
      Ignore_Connector : Unsigned_16;
      Peer_Bytes : Unsigned_64;
   begin
      C := (others => <>);
      Decode_Open (Request, Is_Open, Valid, Item, Opener_Side, Ignore_Connector);
      if not Valid then
         Reply := Refusal_Reply (CP.Unsupported);
         return;
      end if;
      C := (Active => False, Item => Item,
            This_Side => (if Opener_Side = Producing then Consuming else Producing),
            Opener => False, Peer => From, Peer_Number => Number, others => <>);
      if HIPC.Offers (Request) then
         Absorb_Handles (C, HIPC.Take_Offered (From, 2));
      end if;
      Peer_Bytes := Peer_Region_Bytes (Item, C.This_Side);
      if Peer_Bytes > 0 then
         Map_Peer (C, Peer_Bytes, Mapped_OK);
         if not Mapped_OK then
            Close (C);
            Reply := Refusal_Reply (CP.Bad_Grant);
            return;
         end if;
      end if;
      Make_Own (C, Made);
      if not Made then
         Close (C);
         Reply := Refusal_Reply (CP.No_Room);
         return;
      end if;
      C.Active := True;
      Start_Reading (C);
      Reply := CuBit.Messages.NULL_MESSAGE;
      Reply.tag := (label => KA.Reply_OK, length => CP.Reply_Words,
                    protocol => 0, ipc => <>, reserved => 0);
      Reply.words (0) := Number;
      --  Internal handoff to Reply_Open (zeroed before going on the wire):
      --  words (1) = Own_Mem handle word, words (3) = Writable flag.
      Reply.words (1) := (if C.Has_Own then MO.Word_Of (C.Own_Mem) else 0);
      Reply.words (2) := Unsigned_64 (Item.Pages);
      Reply.words (3) := (if Writable (Item) then 1 else 0);
   end Accept_Open;

   procedure Accept_Shared
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Number : Unsigned_64; Shared_Mem : CuBit.Handles.Memory_Objects.Memory;
      Base : Unsigned_64; Pages : CC.Ring_Pages;
      C : out Channel; Reply : out CuBit.Messages.Message)
   is
      Is_Open, Valid : Boolean;
      Item : CC.Contract;
      Opener_Side : Side;
      Ignore_Connector : Unsigned_16;
   begin
      C := (others => <>);
      Decode_Open (Request, Is_Open, Valid, Item, Opener_Side, Ignore_Connector);
      if not Valid or else Opener_Side /= Consuming or else Item.Policy /= CC.Drop_Oldest
        or else not MO.Valid (Shared_Mem)
      then
         Reply := Refusal_Reply (CP.Unsupported);
         return;
      end if;
      Item.Pages := Pages;
      if not CC.Valid (Item) then
         Reply := Refusal_Reply (CP.Unsupported);
         return;
      end if;
      C := (Active => True, Item => Item, This_Side => Producing, Opener => False,
            Peer => From, Peer_Number => Number,
            Own_Base => Base, Own_Bytes => Data_Bytes (Item),
            Own_Mem => Shared_Mem, Has_Own => True, Shares_Region => True,
            others => <>);
      Reply := CuBit.Messages.NULL_MESSAGE;
      Reply.tag := (label => KA.Reply_OK, length => CP.Reply_Words,
                    protocol => 0, ipc => <>, reserved => 0);
      Reply.words (0) := Number;
      Reply.words (1) := MO.Word_Of (Shared_Mem);
      Reply.words (2) := Unsigned_64 (Pages);
      Reply.words (3) := 0;
   end Accept_Shared;

   function Reply_Open
     (From : CuBit.Messages.Process_ID; Reply : CuBit.Messages.Message)
      return Unsigned_64
   is
      Msg        : CuBit.Messages.Message := Reply;
      Own_Waker  : N.Waker := N.No_Waker;
      Has_Waker  : Boolean := False;
      Mem_Word   : Unsigned_64 := 0;
      Is_Write   : Boolean := False;
      Sent       : HIPC.Sent_Handles (1 .. 2);
      Send_Count : Natural := 0;
      Given      : HIPC.Reply_Result;
      Ignore_B   : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      if Msg.tag.label = KA.Reply_OK then
         Mem_Word := Msg.words (1);
         Is_Write := Msg.words (3) /= 0;
         Msg.words (1) := 0;
         Msg.words (3) := 0;
         if N.Mint_Thread_Waker (N.Channel_Root_Badge, Grant => False, Result => Own_Waker)
            = N.ABI.Ok
         then
            Has_Waker := True;
            Send_Count := Send_Count + 1;
            Sent (Send_Count) := HIPC.Moved (Own_Waker);
         end if;
         if Capability_ABI.Is_Handle_Word (Mem_Word) then
            Send_Count := Send_Count + 1;
            Sent (Send_Count) :=
              HIPC.Copied (MO.Copy (MO.From_Word (Mem_Word), Peer_Rights (Is_Write)));
         end if;
         if Send_Count > 0 then
            Given := HIPC.Reply_With (From, Msg, Sent (1 .. Send_Count));
            if Given.Outcome /= HIPC.Refused then
               return 0;
            end if;
            if Has_Waker then
               Ignore_B := N.Close (Own_Waker);
            end if;
         end if;
      end if;
      return CuBit.Messages.reply (From, Msg);
   end Reply_Open;

   ---------------------------------------------------------------------------
   --  The data plane
   ---------------------------------------------------------------------------

   procedure Kick (C : Channel) is
      Ignore : Unsigned_64;
   begin
      if N.Valid (C.Peer_Waker) then
         Ignore := N.Wake (C.Peer_Waker);
      end if;
   end Kick;

   function Consumer_Waiting (C : Channel) return Boolean is
     (C.Active and then C.This_Side = Producing and then C.Has_Peer
      and then Word (C.Peer_Base, CP.CONSUMER_WAITING_OFFSET) /= Not_Waiting);

   procedure Signal
     (C : Channel; Sync : Boolean; Result : out Signal_Result; Urgent : Boolean := False)
   is
      pragma Unreferenced (Sync);
   begin
      if not C.Active or else not C.Has_Own then
         Result := No_Region;
         return;
      end if;
      if not N.Valid (C.Peer_Waker) then
         Result := Ended;
         return;
      end if;
      Result := (if N.Wake (C.Peer_Waker, Urgent => Urgent) = N.ABI.Signalled
                 then Signalled else Ended);
   end Signal;

   procedure Learn_Consumed (C : in out Channel);
   procedure Learn_Consumed (C : in out Channel) is
      Ignore_Accepted : Boolean;
   begin
      if C.Has_Peer then
         Rings.Accept_Consumed (C.Writer, Index_Word (C.Peer_Base, CP.CONSUMED_OFFSET),
                                Ignore_Accepted);
      end if;
   end Learn_Consumed;

   function All_Taken (C : in out Channel) return Boolean is
   begin
      if not C.Active or else C.This_Side /= Producing or else not C.Has_Peer then
         return False;
      end if;
      Learn_Consumed (C);
      return C.Writer.Fill = 0;
   end All_Taken;

   function Free_Bytes (C : in out Channel) return Natural is
   begin
      if not C.Active or else C.This_Side /= Producing then
         return 0;
      end if;
      Learn_Consumed (C);
      return Rings.Space (C.Writer);
   end Free_Bytes;

   procedure Put
     (C : in out Channel; Data : System.Address; Length : Natural; Result : out Put_Result)
   is
      Put_Result_Of_Ring : DR.Put_Result;
   begin
      if not C.Active or else C.This_Side /= Producing or else C.Item.Kind /= CC.Queue then
         Result := Closed;
         return;
      end if;
      if Length > CC.Largest_Element or else Length > Natural (C.Item.Element.Wire_Size)
        or else (C.Item.Element.Sizing = CuBit.Protocols.Fixed_Size
                 and then Length /= Natural (C.Item.Element.Wire_Size))
      then
         Result := Too_Large;
         return;
      end if;
      if C.Item.Policy = CC.Drop_Oldest then
         Result := (if CuBit.Stream_Regions.Write (C.Own_Base, C.Writer, Data, Length)
                    then Put else Too_Large);
         return;
      end if;
      declare
         Ring : Rings.Bytes (0 .. C.Writer.Size - 1)
           with Import, Address => At_Byte (C.Own_Base, CP.CONTROL_BYTES);
         Source : constant Rings.Bytes (0 .. Length - 1) with Import, Address => Data;
      begin
         Learn_Consumed (C);
         DR.Put (C.Writer, Ring, Source, Put_Result_Of_Ring);
         if Put_Result_Of_Ring = DR.No_Room and then C.Item.Policy = CC.Lossless then
            Set_Word (C.Own_Base, CP.PRODUCER_WAITING_OFFSET, Waiting);
            Full_Fence;
            Learn_Consumed (C);
            DR.Put (C.Writer, Ring, Source, Put_Result_Of_Ring);
         end if;
         case Put_Result_Of_Ring is
            when DR.Put =>
               Set_Word (C.Own_Base, CP.PRODUCER_WAITING_OFFSET, Not_Waiting);
               Fence;
               Set_Word (C.Own_Base, CP.PRODUCED_OFFSET, Unsigned_64 (C.Writer.Produced));
               Full_Fence;
               if Word (C.Peer_Base, CP.CONSUMER_WAITING_OFFSET) /= Not_Waiting then
                  Kick (C);
               end if;
               Result := Put;
            when DR.No_Room =>
               if C.Item.Policy = CC.Shed_Newest then
                  Set_Word (C.Own_Base, CP.SHED_OFFSET, Word (C.Own_Base, CP.SHED_OFFSET) + 1);
                  Result := Shed;
               else
                  Result := Full;
               end if;
            when DR.Too_Large =>
               Result := Too_Large;
         end case;
      end;
   end Put;

   procedure Release (C : in out Channel) is
   begin
      if not C.Active or else C.This_Side /= Consuming or else C.Own_Base = 0 then
         return;
      end if;
      Fence;
      Set_Word (C.Own_Base, CP.CONSUMED_OFFSET, Unsigned_64 (C.Reader.Consumed));
      Full_Fence;
      if Word (C.Peer_Base, CP.PRODUCER_WAITING_OFFSET) /= Not_Waiting then
         Kick (C);
      end if;
   end Release;

   procedure Take
     (C : in out Channel; Into : System.Address; Maximum : Natural;
      Length : out Natural; Result : out Take_Result; Hold : Boolean := False)
   is
      Accepted, Ignore_Truncated : Boolean;
      Taken_From_Ring : DR.Take_Result;
   begin
      Length := 0;
      if not C.Active or else C.This_Side /= Consuming or else not C.Has_Peer
        or else C.Item.Kind /= CC.Queue
      then
         Result := Closed;
         return;
      end if;
      if C.Item.Policy = CC.Drop_Oldest then
         Length := CuBit.Stream_Regions.Read
           (C.Peer_Base, Ring_Size (C.Item), C.Cursor, Into, Maximum);
         Result := (if Length > 0 then Taken else Empty);
         return;
      end if;
      Rings.Accept_Produced (C.Reader, Index_Word (C.Peer_Base, CP.PRODUCED_OFFSET), Accepted);
      if not Accepted then
         Result := Malformed;
         return;
      end if;
      declare
         Ring : constant Rings.Bytes (0 .. C.Reader.Size - 1)
           with Import, Address => At_Byte (C.Peer_Base, CP.CONTROL_BYTES);
         Target : Rings.Bytes (0 .. Maximum - 1) with Import, Address => Into;
      begin
         DR.Take (C.Reader, Ring, Target, Length, Ignore_Truncated, Taken_From_Ring);
      end;
      case Taken_From_Ring is
         when DR.Taken =>
            if not Hold then
               Release (C);
            end if;
            if C.Item.Element.Sizing = CuBit.Protocols.Fixed_Size
              and then Length /= Natural (C.Item.Element.Wire_Size)
            then
               Length := 0;
               Result := Malformed;
            else
               Result := Taken;
            end if;
         when DR.Empty =>
            Result := Empty;
         when DR.Malformed =>
            Result := Malformed;
      end case;
   end Take;

   function Arm (C : Channel) return Boolean is
      Probe : Rings.Consumer := C.Reader;
      Accepted : Boolean;
   begin
      if not C.Active or else C.This_Side /= Consuming or else C.Own_Base = 0 then
         return True;
      end if;
      Set_Word (C.Own_Base, CP.CONSUMER_WAITING_OFFSET, Waiting);
      Full_Fence;
      Rings.Accept_Produced (Probe, Index_Word (C.Peer_Base, CP.PRODUCED_OFFSET), Accepted);
      if Accepted and then Probe.Available > 0 then
         Disarm (C);
         return False;
      end if;
      return True;
   end Arm;

   procedure Disarm (C : Channel) is
   begin
      if C.Own_Base /= 0 and then C.This_Side = Consuming then
         Set_Word (C.Own_Base, CP.CONSUMER_WAITING_OFFSET, Not_Waiting);
      end if;
   end Disarm;

   function Buffer_Address (C : Channel; Buffer : Natural) return System.Address is
     (At_Byte ((if C.This_Side = Producing then C.Own_Base else C.Peer_Base),
               CP.CONTROL_BYTES + Buffer * C.Item.Pages * Page_Bytes));

   function Number_Of (Request : CuBit.Messages.Message) return Unsigned_64 is
     (Request.words (0));

   function Closed_By
     (C : Channel; From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message)
      return Boolean is
     (C.Active and then C.Peer = From and then Request.tag.length = CP.Close_Words
      and then Request.words (0) = C.Peer_Number);

   function Shed_Count (C : Channel) return Unsigned_64 is
     (if not C.Active then 0
      elsif C.This_Side = Producing then Word (C.Own_Base, CP.SHED_OFFSET)
      elsif C.Has_Peer then Word (C.Peer_Base, CP.SHED_OFFSET)
      else 0);

   procedure Set_Consumer_Word (C : Channel; Index : Consumer_Word_Index; Value : Unsigned_64) is
   begin
      if C.Active and then C.This_Side = Consuming and then C.Own_Base /= 0 then
         Set_Word (C.Own_Base, Consumer_Words_Offset + Index * Word_Bytes, Value);
      end if;
   end Set_Consumer_Word;

   function Consumer_Word (C : Channel; Index : Consumer_Word_Index) return Unsigned_64 is
     (if C.Active and then C.This_Side = Producing and then C.Has_Peer
      then Word (C.Peer_Base, Consumer_Words_Offset + Index * Word_Bytes) else 0);

   function Ended (C : Channel; Event : CuBit.Control_Events.Event) return Boolean is
      pragma Unreferenced (C, Event);
   begin
      return False;
   end Ended;

   function Peer_Gone (C : Channel) return Boolean is
      Desc : MO.Description;
   begin
      if not C.Active then
         return True;
      end if;
      if C.Has_Peer and then MO.Valid (C.Peer_Mem) then
         if MO.Describe (C.Peer_Mem, MA.Handle_View, Desc) /= MA.Done then
            return True;
         end if;
         if (Desc.Flags and MA.Describe_Current) = 0 then
            return True;
         end if;
      end if;
      if C.Has_Own and then not C.Shares_Region and then MO.Valid (C.Own_Mem) then
         if MO.Describe (C.Own_Mem, MA.Counts_View, Desc) /= MA.Done then
            return True;
         end if;
         if (Desc.Value and (2 ** MA.Half_Bits - 1)) <= 1 then
            return True;
         end if;
      end if;
      return False;
   end Peer_Gone;

   procedure Close (C : in out Channel) is
      Done : Boolean;
      Ignore_Revoke : MA.Outcome;
      M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      pragma Unreferenced (Done, Ignore_Revoke);
   begin
      if C.Opener and then C.Active then
         declare
            Ignore_Send : HIPC.Send_Outcome;
            pragma Unreferenced (Ignore_Send);
         begin
            M.tag := (label => CP.OP_CLOSE, length => CP.Close_Words, protocol => 0, ipc => <>, reserved => 0);
            M.words (0) := C.Peer_Number;
            M.words (1) := 0;
            Ignore_Send := HIPC.Send_One_Way
              (C.Endpoint, M, Deadline => CuBit.Messages.Deadline_After (50));
         end;
      end if;
      if N.Valid (C.Peer_Waker) then
         Done := N.Close (C.Peer_Waker);
      end if;
      if MO.Valid (C.Peer_Mem) then
         Done := MO.Close (C.Peer_Mem);
      end if;
      if MO.Valid (C.Own_Mem) and then not C.Shares_Region then
         Ignore_Revoke := MO.Revoke (C.Own_Mem);
         Done := MO.Close (C.Own_Mem);
      end if;
      C := (others => <>);
   end Close;

end CuBit.Channels;
