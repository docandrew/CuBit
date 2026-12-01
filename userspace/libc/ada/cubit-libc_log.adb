------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Channel_Rings;
with CuBit.Console_Lines;
with CuBit.Datagram_Rings;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Libc_ABI; use CuBit.Libc_ABI;
with CuBit.Libc_Imports;
with CuBit.Libc_Reports;
with CuBit.Libc_Startup;
with CuBit.Log_Publish_Rings;
with CuBit.Published_Clock;
with CuBit.Startup_Tables;
with Capability_ABI;
with Memory_Object_ABI;
with Notification_ABI;

package body CuBit.Libc_Log is
   package CC renames CuBit.Channel_Contracts;
   package CP renames CuBit.Channel_Protocol;
   package Rings renames CuBit.Channel_Rings;
   package DR renames CuBit.Datagram_Rings;
   package K renames CuBit.Kernel_ABI;
   package Lines renames CuBit.Console_Lines;
   package Publish renames CuBit.Log_Publish_Rings;
   use type Logs.Severity;
   use type Interfaces.C.size_t;
   use type Interfaces.C.int;
   use type Interfaces.C.long;
   use type System.Address;

   Contract : CC.Contract renames Publish.CONTRACT;
   Page_Bytes : constant := 4_096;
   --  The control page and the ring (CP.Region_Pages of a queue).
   Region_Pages : constant := 1 + Publish.RING_PAGES;
   Ring_Bytes : constant := Publish.RING_PAGES * Page_Bytes;
   Region_Bytes : constant := Region_Pages * Page_Bytes;
   --  The consumer's index page: its consumed index, its waiting word and
   --  the words it publishes to producers (CuBit.Channels' layout).
   Consumer_Words_Offset : constant := 128;
   Word_Bytes : constant := 8;
   Not_Waiting : constant Unsigned_64 := 0;
   Stderr_Field : constant String := "outlet.stderr";
   Syscall_Field : constant String := "syscall.number";
   Logstore_Entry : constant String := "logstore";

   type Channel_State is (Unopened, Open, Refused);

   Guard : aliased CuBit.Libc_Imports.Lock_Word := 0;
   --  The thread holding Guard is inside (its own failure would wait on it).
   Inside : Boolean := False with Thread_Local_Storage;
   State : Channel_State := Unopened;
   Endpoint : Unsigned_64 := 0;
   Region : Unsigned_64 := 0;        --  this side's pages: control page, ring
   Peer : Unsigned_64 := 0;          --  logstore's index page, mapped read-only
   Peer_Waker : Unsigned_64 := 0;    --  logstore's wake notification handle
   Writer : Rings.Producer := (Size => Ring_Bytes, Produced => 0, Fill => 0);
   --  Zero-filled (.bss): no line yet (a framer reads only what it holds).
   Console_Framer, Stderr_Framer : Lines.Framer;
   pragma Suppress_Initialization (Console_Framer);
   pragma Suppress_Initialization (Stderr_Framer);
   Losses : Unsigned_64 := 0;

   function Word (Base : Unsigned_64; Offset : Natural) return Unsigned_64;
   function Word (Base : Unsigned_64; Offset : Natural) return Unsigned_64 is
      Value : constant Unsigned_64 with Import, Volatile,
        Address => To_Address (Integer_Address (Base + Unsigned_64 (Offset)));
   begin
      return Value;
   end Word;

   procedure Set_Word (Base : Unsigned_64; Offset : Natural; Value : Unsigned_64);
   procedure Set_Word (Base : Unsigned_64; Offset : Natural; Value : Unsigned_64) is
      Target : Unsigned_64 with Import, Volatile,
        Address => To_Address (Integer_Address (Base + Unsigned_64 (Offset)));
   begin
      Target := Value;
   end Set_Word;

   --  x86-64 keeps stores, and loads, in program order; the compiler must
   --  too. A store, then a load of the peer's word, needs mfence.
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

   procedure Lose;
   procedure Lose is
   begin
      if Losses < Unsigned_64'Last then
         Losses := Losses + 1;
      end if;
   end Lose;

   function Logstore_Handle return Unsigned_64;
   function Logstore_Handle return Unsigned_64 is
     (CuBit.Libc_Startup.Granted (Logstore_Entry, CuBit.Startup_Tables.Endpoint));

   --  Under Guard: open the channel once (CuBit.Channel_Protocol, the
   --  opener producing), as CuBit.Channels.Open does for an Ada program.
   procedure Open_Channel;
   procedure Open_Channel is
      Words : constant CC.Words := CC.Encode (Contract);
      Self_Proc : constant Unsigned_64 := CuBit.Libc_Startup.Granted
        (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process);
      Own_Mem, Peer_Mem, Tag, Mapped, Ignore : Unsigned_64 := 0;
      M : aliased K.Message := (others => <>);
      Raw_List : aliased array (1 .. Capability_ABI.Transfer_List_Bytes / 8) of Unsigned_64 := [others => 0];
      Header : Capability_ABI.Transfer_Header with Import, Address => Raw_List'Address;
      Entries : array (1 .. Capability_ABI.Max_Message_Handles) of Capability_ABI.Derivation
        with Import, Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Entries_Offset);
      Words_Out : array (1 .. Capability_ABI.Max_Message_Handles) of Unsigned_64
        with Import, Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Words_Offset);

      procedure Give_Up;
      procedure Give_Up is
      begin
         if Peer_Mem /= 0 then
            Ignore := CuBit.Kernel_Calls.Call (K.Close_Handle, Peer_Mem);
            Peer_Mem := 0;
         end if;
         if Peer_Waker /= 0 then
            Ignore := CuBit.Kernel_Calls.Call (K.Close_Handle, Peer_Waker);
            Peer_Waker := 0;
         end if;
         if Own_Mem /= 0 then
            Ignore := CuBit.Kernel_Calls.Call (K.Close_Handle, Own_Mem);
            Own_Mem := 0;
         end if;
         Region := 0;
      end Give_Up;
   begin
      State := Refused;
      Endpoint := Logstore_Handle;
      if Endpoint = 0 or else Self_Proc = 0 then
         return;
      end if;
      M := (Label => Unsigned_32 (Memory_Object_ABI.Create_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Create_Words),
            Words => [Unsigned_64 (Region_Pages),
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
      Own_Mem := M.Words (Memory_Object_ABI.Value_Word);
      M := (Label => Unsigned_32 (Memory_Object_ABI.Map_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Map_Words),
            Words => [Memory_Object_ABI.Map_Read_Write, 0, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (K.Call_Endpoint, Own_Mem, Unsigned_64 (To_Integer (M'Address)), 0, K.Forever);
      if Tag = 0 or else Tag = K.Failed
        or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         Give_Up;
         return;
      end if;
      Region := M.Words (Memory_Object_ABI.Value_Word);
      Set_Word (Region, CP.ELEMENT_OFFSET, Unsigned_64 (Contract.Element.Identity) and 16#FFFF#);
      M := (Label => CP.OP_OPEN_PRODUCING, Length => CP.Open_Words, Reserved => 0,
            Words => [Words (0), Words (1), Words (2), 0], others => <>);
      Header (Capability_ABI.Sent_Count) := 1;
      Header (Capability_ABI.Take_Capacity) := 2;
      Entries (1) :=
        [Capability_ABI.Source => Own_Mem,
         Capability_ABI.Rights => Capability_ABI.Right_Read,
         Capability_ABI.Flags  => Capability_ABI.Copy_Handle,
         Capability_ABI.Tag    => 0,
         Capability_ABI.Base   => 0,
         Capability_ABI.Length => 0];
      Tag := CuBit.Kernel_Calls.Call
        (K.Call_Endpoint, Endpoint,
         Unsigned_64 (To_Integer (M'Address)),
         Unsigned_64 (To_Integer (Raw_List'Address)), K.Forever);
      if Unsigned_32 (Tag and 16#FFFF_FFFF#) /= K.Reply_OK
        or else (M.Words (2) /= 0 and then M.Words (2) /= Unsigned_64 (Contract.Pages))
      then
         Give_Up;
         return;
      end if;
      if Header (Capability_ABI.Received_Count) >= 2 then
         Peer_Waker := Words_Out (1);
         Peer_Mem := Words_Out (2);
      elsif Header (Capability_ABI.Received_Count) = 1 then
         Peer_Mem := Words_Out (1);
      else
         Give_Up;
         return;
      end if;
      M := (Label => Unsigned_32 (Memory_Object_ABI.Map_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Map_Words),
            Words => [Memory_Object_ABI.Map_Read, 0, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (K.Call_Endpoint, Peer_Mem, Unsigned_64 (To_Integer (M'Address)), 0, K.Forever);
      if Tag = 0 or else Tag = K.Failed
        or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         Give_Up;
         return;
      end if;
      Mapped := M.Words (Memory_Object_ABI.Value_Word);
      if Mapped = 0 then
         Give_Up;
         return;
      end if;
      Peer := Mapped;
      State := Open;
   end Open_Channel;

   function Minimum return Logs.Severity;
   function Minimum return Logs.Severity is
      Value : constant Unsigned_64 :=
        (if State = Open then Word (Peer, Consumer_Words_Offset + Publish.Minimum_Word * Word_Bytes)
         else 0);
   begin
      return (if Value <= Logs.Severity'Pos (Logs.Severity'Last) then Logs.Severity'Val (Value)
              else Logs.Trace);
   end Minimum;

   --  Under Guard: whether a record at Level is wanted (opening first).
   function Wanted (Level : Logs.Severity) return Boolean;
   function Wanted (Level : Logs.Severity) return Boolean is
   begin
      if State = Unopened then
         Open_Channel;
      end if;
      return State = Open and then Level >= Minimum;
   end Wanted;

   procedure Kick;
   procedure Kick is
      Ignore : Unsigned_64;
   begin
      if Peer_Waker /= 0 then
         Ignore := CuBit.Kernel_Calls.Call
           (K.Wake, Notification_ABI.Notification, Peer_Waker, Notification_ABI.Wake_Default);
      end if;
   end Kick;

   --  Under Guard, the channel open: Value into the ring (shed, counted,
   --  when full: logstore reports the channel's sheds as a gap).
   procedure Put (Value : Logs.Log_Record);
   procedure Put (Value : Logs.Log_Record) is
      Bytes : Logs.Wire_Buffer;
      Used : Logs.Wire_Count;
      Ring : Rings.Bytes (0 .. Ring_Bytes - 1)
        with Import, Address => To_Address (Integer_Address (Region + CP.CONTROL_BYTES));
      Accepted : Boolean;
      Result : DR.Put_Result;
   begin
      Logs.Encode (Value, Bytes, Used);
      declare
         Source : Rings.Bytes (0 .. Used - 1) with Import, Address => Bytes'Address;
      begin
         Rings.Accept_Consumed
           (Writer, Rings.Index (Word (Peer, CP.CONSUMED_OFFSET) and 16#FFFF_FFFF#), Accepted);
         DR.Put (Writer, Ring, Source, Result);
      end;
      case Result is
         when DR.Put =>
            Fence;
            Set_Word (Region, CP.PRODUCED_OFFSET, Unsigned_64 (Writer.Produced));
            Full_Fence;
            if Word (Peer, CP.CONSUMER_WAITING_OFFSET) /= Not_Waiting then
               Kick;
            end if;
         when DR.No_Room =>
            Set_Word (Region, CP.SHED_OFFSET, Word (Region, CP.SHED_OFFSET) + 1);
            Lose;
         when DR.Too_Large =>
            Lose;
      end case;
   end Put;

   --  Under Guard: the framed line as one record at Level, marked as
   --  console text (and Extra = 1 when Extra is a field name).
   procedure Publish_Line (Framer : Lines.Framer; Level : Logs.Severity; Extra : String);
   procedure Publish_Line (Framer : Lines.Framer; Level : Logs.Severity; Extra : String) is
      Text : Lines.Line_Buffer;
      Used : Lines.Line_Length;
      Made : Logs.Decoded;
   begin
      if Lines.Length (Framer) = 0 then
         return;
      elsif not Wanted (Level) then
         if State /= Open then
            Lose;
         end if;
         return;
      end if;
      Lines.Line (Framer, Text, Used);
      Lines.Plain (Text (1 .. Used));
      Made := Logs.Make (Text (1 .. Used), Level);
      if Made.Success then
         Made := Logs.With_Field (Made.Value, Lines.Console_Field, Logs.Truth, 1);
      end if;
      if Made.Success and then Extra'Length > 0 then
         Made := Logs.With_Field (Made.Value, Extra, Logs.Truth, 1);
      end if;
      if Made.Success then
         Put (Made.Value);
      else
         Lose;
      end if;
   end Publish_Line;

   procedure Feed
     (Framer : in out Lines.Framer; Text : System.Address; Length : Interfaces.C.size_t;
      Level : Logs.Severity; Extra : String);
   procedure Feed
     (Framer : in out Lines.Framer; Text : System.Address; Length : Interfaces.C.size_t;
      Level : Logs.Severity; Extra : String)
   is
      Complete : Boolean;
   begin
      if Length = 0 or else Text = System.Null_Address then
         return;
      elsif Inside then
         Lose;
         return;
      end if;
      Inside := True;
      CuBit.Libc_Imports.Lock (Guard'Access);
      declare
         Data : constant String (1 .. Natural (Length)) with Import, Address => Text;
      begin
         for C of Data loop
            Lines.Feed (Framer, C, Complete);
            if Complete then
               Publish_Line (Framer, Level, Extra);
               Lines.Clear (Framer);
            end if;
         end loop;
      end;
      CuBit.Libc_Imports.Unlock (Guard'Access);
      Inside := False;
   end Feed;

   procedure Write_Console (Text : System.Address; Length : Interfaces.C.size_t) is
   begin
      Feed (Console_Framer, Text, Length, Logs.Debug, "");
   end Write_Console;

   procedure Write_Stderr (Text : System.Address; Length : Interfaces.C.size_t) is
   begin
      Feed (Stderr_Framer, Text, Length, Logs.Information, Stderr_Field);
   end Write_Stderr;

   function Takes_Stderr return Boolean is (Logstore_Handle /= 0);

   procedure Report
     (Text : String; Level : Logs.Severity; Field : String; Value : Unsigned_64;
      Kind : Logs.Field_Kind := Logs.Unsigned_Integer)
   is
      Made : Logs.Decoded;
   begin
      if Inside then
         Lose;
         return;
      end if;
      Inside := True;
      CuBit.Libc_Imports.Lock (Guard'Access);
      if Wanted (Level) then
         Made := Logs.Make (Text, Level);
         --  Console text too: what the libc once wrote to the console (test
         --  builds' logstore mirrors it onto serial).
         if Made.Success then
            Made := Logs.With_Field (Made.Value, Lines.Console_Field, Logs.Truth, 1);
         end if;
         if Made.Success and then Field'Length > 0 then
            Made := Logs.With_Field (Made.Value, Field, Kind, Value);
         end if;
         if Made.Success then
            Put (Made.Value);
         else
            Lose;
         end if;
      elsif State /= Open then
         Lose;
      end if;
      CuBit.Libc_Imports.Unlock (Guard'Access);
      Inside := False;
   end Report;

   procedure Unimplemented_System_Call (Number : Unsigned_64) is
      Text : CuBit.Libc_Reports.Line;
      Length : CuBit.Libc_Reports.Line_Length;
   begin
      --  "cubit-libc: unimplemented system call N" (its line feed dropped).
      CuBit.Libc_Reports.Format ("unimplemented", "system call", Integer_64 (Number and 16#7FFF_FFFF_FFFF_FFFF#),
                                 Text, Length);
      Report (Text (1 .. Length - 1), Logs.Warning, Syscall_Field, Number);
   end Unimplemented_System_Call;

   procedure Flush is
      Waited : Natural := 0;
      Retry_Microseconds : constant := 1_000;
      Ignore : Unsigned_64;
   begin
      if State /= Open or else Inside then
         return;
      end if;
      while Waited < Flush_Wait_Ms loop
         exit when Unsigned_64 (Rings.Index (Word (Peer, CP.CONSUMED_OFFSET) and 16#FFFF_FFFF#))
                     = Unsigned_64 (Writer.Produced);
         if Waited = 0 then
            Kick;
         end if;
         Ignore := CuBit.Kernel_Calls.Call
           (K.Wait_One, Notification_ABI.Timer, 0, 0,
            CuBit.Published_Clock.Microseconds_Now + Retry_Microseconds);
         Waited := Waited + 1;
      end loop;
   end Flush;

   function Lost return Unsigned_64 is (Losses);
end CuBit.Libc_Log;
