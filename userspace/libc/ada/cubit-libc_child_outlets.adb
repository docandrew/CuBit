------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Capability_ABI;
with Memory_Object_ABI;
with CuBit.Kernel_ABI; use CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Launch_Arguments;
with CuBit.Libc_ABI; use CuBit.Libc_ABI;
with CuBit.Libc_Imports; use CuBit.Libc_Imports;
with CuBit.Program_Descriptions;
with CuBit.Stream_Regions;
with CuBit.Stream_Rings;

with CuBit.Libc_Startup;
with CuBit.Startup_Tables;
package body CuBit.Libc_Child_Outlets is

   --  The process manager endpoint its launcher granted (startup name
   --  "process-manager"), or 0: then spawning fails.
   function Process_Manager_Handle return Unsigned_64 is
     (CuBit.Libc_Startup.Granted ("process-manager", CuBit.Startup_Tables.Endpoint));

   use type Interfaces.C.int;
   use type Interfaces.C.long;
   use type System.Address;

   package LA renames CuBit.Launch_Arguments;
   package PD renames CuBit.Program_Descriptions;
   use type PD.Connector_Direction;
   package Regions renames CuBit.Stream_Regions;
   package SR renames CuBit.Stream_Rings;

   Stderr_Outlet : constant String := "unix.stderr";
   Stderr_Descriptor : constant := 2;
   --  The largest ring lent, in declared pages; a program declaring more
   --  gets none (and keeps its own).
   Maximum_Ring_Pages : constant := 16;
   --  A slot's pages: the region for the largest ring.
   Slot_Pages : constant := 1 + Maximum_Ring_Pages;
   --  One record copied at a time: the largest a lent ring holds (half of
   --  it; Stream_Rings.Fits).
   Copy_Bytes : constant := Maximum_Ring_Pages * Page_Bytes / 2;
   Copy : array (1 .. Copy_Bytes) of Unsigned_8;

   function Write (Descriptor : int; Data : System.Address; Length : Interfaces.C.size_t)
     return Interfaces.C.long
   with Import, Convention => C, External_Name => "write";


   --  A slot: its CAP_MEMORY handle and mapping (Slot_Pages, kept for the
   --  next child), the ring's declared pages, and the child watching them.
   type Slot_State is record
      Base       : Unsigned_64 := 0;            --  0: no pages yet
      Pages      : Natural := 0;                --  declared, of the ring lent
      Handle     : Unsigned_64 := 0;            --  root CAP_MEMORY handle
      Lent       : Boolean := False;            --  in use for a pending/running child
      Watched    : Boolean := False;
      Process    : int := 0;
   end record;
   --  Zero-filled (.bss): no pages, nothing lent or watched.
   Slots : array (1 .. Maximum_Forwarded) of Slot_State;
   pragma Suppress_Initialization (Slots);

   --  The description answer area (OP_PROGRAM_DESCRIPTION writes the
   --  descriptor after the name), backed by a CAP_MEMORY object once.
   Answer_Bytes : constant := LA.Maximum_Name_Bytes + PD.Maximum_Descriptor_Bytes;
   Answer_Pages : constant := (Answer_Bytes + Page_Bytes - 1) / Page_Bytes;
   Answer : System.Address := System.Null_Address;
   Answer_Mem : Unsigned_64 := 0;

   --  Create & map a grantable RW CAP_MEMORY object of Pages pages.
   procedure Make_Mem (Pages : Positive; Handle : out Unsigned_64; Area : out System.Address);
   procedure Make_Mem (Pages : Positive; Handle : out Unsigned_64; Area : out System.Address) is
      Self_Proc : constant Unsigned_64 := CuBit.Libc_Startup.Granted
        (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process);
      M : aliased Message := (others => <>);
      Tag, Ignore : Unsigned_64;
   begin
      Handle := 0;
      Area := System.Null_Address;
      if Self_Proc = 0 then
         return;
      end if;
      M := (Label => Unsigned_32 (Memory_Object_ABI.Create_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Create_Words),
            Words => [Unsigned_64 (Pages),
                      Memory_Object_ABI.Right_Read + Memory_Object_ABI.Right_Write
                      + Memory_Object_ABI.Right_Grant, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Self_Proc, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      if Tag = 0 or else Tag = Failed or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
      then
         return;
      end if;
      Handle := M.Words (Memory_Object_ABI.Value_Word);
      M := (Label => Unsigned_32 (Memory_Object_ABI.Map_Label),
            Length => Unsigned_8 (Memory_Object_ABI.Map_Words),
            Words => [Memory_Object_ABI.Map_Read_Write, 0, 0, 0],
            others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Handle, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      if Tag = 0 or else Tag = Failed or else Natural (M.Length) /= Memory_Object_ABI.Reply_Words
        or else M.Words (Memory_Object_ABI.Outcome_Word)
                /= Memory_Object_ABI.Outcome_Word_Of (Memory_Object_ABI.Done)
        or else M.Words (Memory_Object_ABI.Value_Word) = 0
      then
         Ignore := CuBit.Kernel_Calls.Call (Close_Handle, Handle);
         Handle := 0;
         return;
      end if;
      Area := To_Address (Integer_Address (M.Words (Memory_Object_ABI.Value_Word)));
   end Make_Mem;

   --  Program's description, decoded (OP_PROGRAM_DESCRIPTION).
   procedure Describe (Program : String; S : out PD.Signature; Ok : out Boolean);
   procedure Describe (Program : String; S : out PD.Signature; Ok : out Boolean) is
      Empty : constant PD.Bytes (1 .. 0) := [others => 0];
      Decoded : Boolean;
   begin
      --  An empty signature unless a description decodes below.
      PD.Decode (Empty, S, Decoded);
      Ok := False;
      if Program'Length not in 1 .. LA.Maximum_Name_Bytes then
         return;
      end if;
      if Answer = System.Null_Address then
         Make_Mem (Answer_Pages, Answer_Mem, Answer);
         if Answer = System.Null_Address then
            return;
         end if;
      end if;
      declare
         Area : String (1 .. Answer_Bytes) with Import, Address => Answer;
         M : aliased Message :=
           (Label => PD.Description_Operation, Length => PD.Description_Request_Words,
            Words => [0, Unsigned_64 (Program'Length), 0, 0],
            others => <>);
         Raw_List : aliased array (1 .. Capability_ABI.Transfer_List_Bytes / 8) of Unsigned_64 :=
           [others => 0];
         Header : Capability_ABI.Transfer_Header with Import, Address => Raw_List'Address;
         Entries : array (1 .. Capability_ABI.Max_Message_Handles) of Capability_ABI.Derivation
           with Import,
                Address => Raw_List'Address + Storage_Offset (Capability_ABI.Transfer_Entries_Offset);
         Label : Unsigned_32;
      begin
         Area (1 .. Program'Length) := Program;
         Header (Capability_ABI.Sent_Count) := 1;
         Header (Capability_ABI.Take_Capacity) := 0;
         Entries (1) :=
           [Capability_ABI.Source => Answer_Mem,
            Capability_ABI.Rights => Capability_ABI.Right_Read + Capability_ABI.Right_Write,
            Capability_ABI.Flags  => Capability_ABI.Copy_Handle,
            Capability_ABI.Tag    => 0,
            Capability_ABI.Base   => 0,
            Capability_ABI.Length => 0];
         Label := Unsigned_32 (CuBit.Kernel_Calls.Call
           (Call_Endpoint, Process_Manager_Handle,
            Unsigned_64 (To_Integer (M'Address)),
            Unsigned_64 (To_Integer (Raw_List'Address)), CuBit.Kernel_ABI.Forever) and 16#FFFF_FFFF#);
         if Label /= Reply_OK or else M.Words (0) not in 1 .. PD.Maximum_Descriptor_Bytes then
            return;
         end if;
         declare
            Length : constant Positive := Positive (M.Words (0));
            Descriptor : PD.Bytes (1 .. Length);
         begin
            for K in Descriptor'Range loop
               Descriptor (K) := Character'Pos (Area (Program'Length + K));
            end loop;
            PD.Decode (Descriptor, S, Ok);
         end;
      end;
   end Describe;

   --  A slot free for a ring: none watching it and not lent.
   function Free_Slot return Slot_Choice;
   function Free_Slot return Slot_Choice is
   begin
      for K in Slots'Range loop
         if not Slots (K).Watched and then not Slots (K).Lent then
            return K;
         end if;
      end loop;
      return No_Slot;
   end Free_Slot;

   procedure Prepare (Program : String; Rings : out CuBit.Outlet_Rings.Table;
                      Slot : out Slot_Choice)
   is
      S : PD.Signature;
      Ok, Found : Boolean;
      Index : PD.Connector_Index;
   begin
      Rings := (others => <>);
      Slot := No_Slot;
      Describe (Program, S, Ok);
      if not Ok then
         return;
      end if;
      PD.Find_Connector (S, Stderr_Outlet, Index, Found);
      if not Found or else S.Connectors (Index).Direction /= PD.Outlet then
         return;
      end if;
      declare
         Pages : constant Natural := S.Connectors (Index).Pages;
         Chosen : constant Slot_Choice :=
           (if Pages in 1 .. Maximum_Ring_Pages then Free_Slot else No_Slot);
         Area : System.Address;
      begin
         if Chosen = No_Slot then
            return;
         end if;
         declare
            T : Slot_State renames Slots (Chosen);
         begin
            if T.Base = 0 then
               --  The slot's CAP_MEMORY object, for this child and the ones after it.
               Make_Mem (Slot_Pages, T.Handle, Area);
               if Area = System.Null_Address then
                  return;
               end if;
               T.Base := Unsigned_64 (To_Integer (Area));
            end if;
            T.Pages := Pages;
            Regions.Initialize (T.Base, SR.ELEMENT_TEXT_LINE);
            T.Lent := True;
            Rings.Count := 1;
            --  1-based index of the carried ring handle in OP_LAUNCH's transfer list.
            Rings.Entries (1) := (Outlet => Index, Grant => 1);
            Slot := Chosen;
         end;
      end;
   end Prepare;

   function Ring_Handle (Slot : Slot_Choice) return Unsigned_64 is
     (if Slot /= No_Slot and then Slots (Slot).Lent then Slots (Slot).Handle else 0);

   procedure Give_Back (Slot : Slot_Choice);
   procedure Give_Back (Slot : Slot_Choice) is
      M : aliased Message :=
        (Label => Unsigned_32 (Memory_Object_ABI.Revoke_Label),
         Length => Unsigned_8 (Memory_Object_ABI.Revoke_Words),
         others => <>);
      Ignore : Unsigned_64;
   begin
      if Slot = No_Slot or else not Slots (Slot).Lent then
         return;
      end if;
      if Slots (Slot).Handle /= 0 then
         Ignore := CuBit.Kernel_Calls.Call
           (Call_Endpoint, Slots (Slot).Handle, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      end if;
      Slots (Slot).Lent := False;
      Slots (Slot).Watched := False;
      Slots (Slot).Process := 0;
   end Give_Back;

   procedure Started (Slot : Slot_Choice; Process : int) is
   begin
      if Slot /= No_Slot then
         Slots (Slot).Watched := True;
         Slots (Slot).Process := Process;
      end if;
   end Started;

   procedure Abandon (Slot : Slot_Choice) is
   begin
      Give_Back (Slot);
   end Abandon;

   --  Copy the records in Slot's ring to descriptor 2 (the owner's read in
   --  place).
   procedure Forward (Slot : Slot_Choice);
   procedure Forward (Slot : Slot_Choice) is
      Length : Natural;
      Ignore : Interfaces.C.long;
   begin
      loop
         Length := Regions.Read_Owned (Slots (Slot).Base, Slots (Slot).Pages, Copy'Address,
                                       Copy'Length);
         exit when Length = 0;
         Ignore := Write (Stderr_Descriptor, Copy'Address, Interfaces.C.size_t (Length));
      end loop;
   end Forward;

   procedure Forward_All is
   begin
      for K in Slots'Range loop
         if Slots (K).Watched then
            Forward (K);
         end if;
      end loop;
   end Forward_All;

   procedure Ended (Process : int) is
   begin
      for K in Slots'Range loop
         if Slots (K).Watched and then Slots (K).Process = Process then
            Forward (K);
            Give_Back (K);
         end if;
      end loop;
   end Ended;

   function Any_Watched return Boolean is
     (for some S of Slots => S.Watched);

end CuBit.Libc_Child_Outlets;
