------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Block_Ring_Client;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Loans;
with CuBit.Handles.IPC;

package body CuBit.Block_Client is

   Describe_Words : constant := 4;
   Transfer_Words : constant := 4;
   Status_Words : constant := 1;

   function Request
     (Label : Unsigned_32; Length : Unsigned_8; Flags : Protocol_Flags;
      Words : MessageWords) return Message is
     ((tag => (label => Label, length => Length, protocol => Flags, ipc => <>,
               reserved => 0),
       authorityTag => 0, words => Words, senderDomain => <>));

   procedure Open
     (Endpoint  : CuBit.Handles.Endpoint;
      Pages     : Page_Count;
      Within_Ms : Request_Ms;
      Item      : out Session;
      Result    : out Open_Result)
   is
      Msg : Message := Request (OP_DESCRIBE_DEVICE, 0, 0, [others => 0]);
      Ignore : MessageTag;
      Granted : Boolean;
   begin
      Item := (others => <>);
      Ignore := capCall (Endpoint, Msg, Deadline_After (Within_Ms));
      if Ignore.label = REPLY_TIMEOUT then
         Result := Describe_Timed_Out;
         return;
      elsif Msg.tag.label /= REPLY_OK or else Msg.tag.length /= Describe_Words
        or else not Decode_Description
          (Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3),
           Item.Device.description)
      then
         Result := Describe_Failed;
         return;
      end if;
      CuBit.Block_Ring_Client.Open_For_Endpoint
        (Endpoint   => Endpoint,
         Data_Pages => Unsigned_64 (Pages),
         Loan       => Item.Device.loan,
         Write_Base => Item.Device.grantBuffer,
         Read_Base  => Item.Device.Read_Buffer,
         Ring_Slot  => Item.Device.Ring_Slot,
         OK         => Granted,
         Deadline   => Deadline_After (Within_Ms));
      if not Granted then
         Result := No_Memory;
         return;
      end if;
      Item.Device.endpoint := Endpoint;
      Item.Device.grantBytes := Unsigned_32 (Pages * Page_Bytes);
      Item.Pages := Pages;
      Item.Within := Within_Ms;
      Item.Open := True;
      Result := Opened;
   end Open;

   function Transfer_Limit (Item : Session) return Unsigned_64 is
     (Unsigned_64'Min
        (Unsigned_64 (Item.Device.description.maxTransferBlocks),
         Unsigned_64 (Item.Device.grantBytes) /
           Unsigned_64 (Item.Device.description.logicalBlockSize)));

   function Write_Buffer (Item : Session) return System.Address is
     (Item.Device.grantBuffer);

   function Read_Buffer (Item : Session) return System.Address is
     (Item.Device.Read_Buffer);

   --  One OP_READ_BLOCKS or OP_WRITE_BLOCKS call through the grant.
   procedure Move
     (Item : Session; Label : Unsigned_32; Flags : Protocol_Flags;
      First, Count : Unsigned_64;
      Moved : out Unsigned_64; Result : out Transfer_Result);

   procedure Move
     (Item : Session; Label : Unsigned_32; Flags : Protocol_Flags;
      First, Count : Unsigned_64;
      Moved : out Unsigned_64; Result : out Transfer_Result)
   is
      Expected    : constant Unsigned_64 :=
        Count * Unsigned_64 (Item.Device.description.logicalBlockSize);
      Transfer_OK : Boolean;
      Did_Timeout : Boolean;
   begin
      CuBit.Block_Ring_Client.Transfer
        (Endpoint          => Item.Device.endpoint,
         Ring_Slot         => Item.Device.Ring_Slot,
         Loan              => Item.Device.loan,
         Write             => Label = OP_WRITE_BLOCKS,
         First_Block       => First,
         Block_Count       => Count,
         Logical_Size      => Item.Device.description.logicalBlockSize,
         Force_Unit_Access => Flags = WRITE_FLAG_FUA,
         Moved             => Moved,
         OK                => Transfer_OK,
         Timed_Out         => Did_Timeout,
         Deadline          => Deadline_After (Item.Within));
      if Did_Timeout then
         Moved := 0;
         Result := Timed_Out;
      elsif Transfer_OK and then Moved = Expected then
         Result := Transferred;
      elsif Moved = 0 then
         Result := Refused;
      else
         Result := Short_Transfer;
      end if;
   end Move;

   procedure Read
     (Item : Session; First : Unsigned_64; Count : Unsigned_64;
      Moved : out Unsigned_64; Result : out Transfer_Result) is
   begin
      Move (Item, OP_READ_BLOCKS, 0, First, Count, Moved, Result);
   end Read;

   procedure Write
     (Item : Session; First : Unsigned_64; Count : Unsigned_64;
      Force_Unit_Access : Boolean;
      Moved : out Unsigned_64; Result : out Transfer_Result) is
   begin
      Move (Item, OP_WRITE_BLOCKS,
            (if Force_Unit_Access then WRITE_FLAG_FUA else 0),
            First, Count, Moved, Result);
   end Write;

   procedure Identify
     (Item : Session; Identity : out CuBit.Device_Identities.Identity;
      Known : out Boolean)
   is
      package DId renames CuBit.Device_Identities;
      Msg        : Message := Request
        (OP_IDENTIFY_DEVICE, Transfer_Words, 0,
         [0, 0, 1, 0]);
      Ignore     : MessageTag;
      Scratch    : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Scratch_OK : Boolean := False;
   begin
      Identity := (others => <>);
      Known := False;
      if Item.Device.Ring_Slot /= 0 then
         --  Use a dedicated 1-page loan so OP_IDENTIFY_DEVICE never touches
         --  page 0 of the persistent ring buffer.
         CuBit.Memory_Loans.Create_Mapped (1, Scratch, Scratch_OK);
         if not Scratch_OK then
            return;
         end if;
         Ignore := CuBit.Memory_Loans.Call_Lending
           (Item.Device.endpoint, Msg, Scratch,
            Writable => True,
            Deadline => Deadline_After (Item.Within));
         Known := Msg.tag.label = REPLY_OK and then Msg.tag.length = Status_Words;
         if Known then
            declare
               Image : DId.Record_Image with Import, Address => Scratch.Base;
            begin
               DId.Decode (Image, Identity, Known);
            end;
         end if;
         CuBit.Memory_Loans.Close (Scratch);
      else
         declare
            Image : DId.Record_Image with Import, Address => Item.Device.grantBuffer;
         begin
            Ignore := CuBit.Memory_Loans.Call_Lending
              (Item.Device.endpoint, Msg, Item.Device.loan,
               Writable => True,
               Deadline => Deadline_After (Item.Within));
            Known := Msg.tag.label = REPLY_OK and then Msg.tag.length = Status_Words;
            if Known then
               DId.Decode (Image, Identity, Known);
            end if;
         end;
      end if;
   end Identify;

   procedure Close (Item : in out Session) is
      Ignore : CuBit.Handles.IPC.Close_Result;
   begin
      if Item.Open then
         CuBit.Block_Ring_Client.Close_Slot (Item.Device.Ring_Slot);
         CuBit.Memory_Loans.Close (Item.Device.loan);
         Ignore := CuBit.Handles.IPC.Close (Item.Device.endpoint);
      end if;
      Item.Open := False;
   end Close;

   procedure Flush (Item : Session; Durable : out Boolean; Timed_Out : out Boolean) is
   begin
      CuBit.Block_Ring_Client.Flush
        (Endpoint  => Item.Device.endpoint,
         Ring_Slot => Item.Device.Ring_Slot,
         Durable   => Durable,
         Timed_Out => Timed_Out,
         Deadline  => Deadline_After (Item.Within));
   end Flush;

   procedure Flush (Item : Session; Durable : out Boolean) is
      Ignore : Boolean;
   begin
      Flush (Item, Durable, Ignore);
   end Flush;

end CuBit.Block_Client;
