-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Boot_Timeline body: see the specification.
-------------------------------------------------------------------------------
pragma Ada_2022;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with BuddyAllocator;
with Spinlocks;
with System_Publications;
with Util;
with x86;

package body Boot_Timeline with
   SPARK_Mode => Off
is
   package R renames Boot_Timeline_Records;
   package SP renames System_Publications;

   Lock  : Spinlocks.Spinlock;
   State : R.State;
   Open  : Boolean := False with Atomic;
   type Slot_Flags is array (R.Process_Slot) of Boolean with Atomic_Components;
   --  True while a slot's next Received event can still record First_Receive or Ready.
   Receive_Pending : Slot_Flags := [others => False];
   --  True once a slot's current process has recorded Ready (startup waits cease).
   Ready_Recorded  : Slot_Flags := [others => False];

   --  The published copy of State.Wire (System_Publications.Boot_Timeline):
   --  persistent buddy pages mapped read-only into declared readers (never
   --  kernel .bss, so hot-swap keeps reader PTEs valid without remapping).
   Page_Bytes : constant := 4096;
   Published_Bytes : constant := SP.Boot_Timeline_Pages * Page_Bytes;
   pragma Compile_Time_Error (Layout.Image_Bytes > Published_Bytes,
                              "the boot timeline outgrew its publication pages");
   Published_Order : constant BuddyAllocator.Order :=
     BuddyAllocator.getOrder (Storage_Count (Published_Bytes));

   Published_Phys : Virtmem.PhysAddress := 0;
   Published_Addr : System.Address := System.Null_Address;

   function Slot_Of (Slot : Natural) return R.Process_Slot is
     (R.Process_Slot (Slot mod R.Slot_Capacity));

   function Recording return Boolean is (Open);

   function Tracks_Startup_Wait (Slot : Natural) return Boolean is
     (Open and then not Ready_Recorded (Slot_Of (Slot)));

   function Now return Unsigned_64 is (x86.rdtsc);

   --  Call with Lock held, after every structural record: mirror the record's
   --  recording state and rewrite the published Image.
   procedure Publish_State is
      Source : Storage_Array (1 .. Layout.Image_Bytes)
        with Import, Address => State.Wire'Address;
   begin
      if Published_Addr /= System.Null_Address then
         declare
            Published : Storage_Array (1 .. Published_Bytes)
              with Import, Volatile, Address => Published_Addr;
         begin
            Published (1 .. Layout.Image_Bytes) := Source;
         end;
      end if;
      if not R.Recording (State) then
         Open := False;
      end if;
   end Publish_State;

   procedure Publish_Process_Counts (N : Layout.Process_Number) is
   begin
      if Published_Addr = System.Null_Address then
         return;
      end if;
      declare
         Published_Image : Layout.Image
           with Import, Address => Published_Addr;
      begin
         Published_Image.Processes (N).Calls       := State.Wire.Processes (N).Calls;
         Published_Image.Processes (N).Waits       := State.Wire.Processes (N).Waits;
         Published_Image.Processes (N).Call_Ticks  := State.Wire.Processes (N).Call_Ticks;
         Published_Image.Processes (N).Sleep_Ticks := State.Wire.Processes (N).Sleep_Ticks;
         Published_Image.Processes (N).Wait_Ticks  := State.Wire.Processes (N).Wait_Ticks;
      end;
   end Publish_Process_Counts;

   procedure Publish_Head is
   begin
      if Published_Addr = System.Null_Address then
         return;
      end if;
      declare
         Published_Image : Layout.Image
           with Import, Address => Published_Addr;
      begin
         Published_Image.Head := State.Wire.Head;
      end;
   end Publish_Head;

   procedure Publish_Process (N : Layout.Process_Number) is
   begin
      if Published_Addr = System.Null_Address then
         return;
      end if;
      declare
         Published_Image : Layout.Image
           with Import, Address => Published_Addr;
      begin
         Published_Image.Processes (N) := State.Wire.Processes (N);
      end;
   end Publish_Process;

   procedure Initialize (Entry_Ticks : Unsigned_64) is
   begin
      Spinlocks.Initialize (Lock);
      R.Initialize (State);
      Receive_Pending := [others => False];
      Ready_Recorded := [others => False];
      R.Mark_Stage (State, Layout.Kernel_Entry, Entry_Ticks);
      Open := True;
      Publish_State;
   end Initialize;

   procedure Setup_Publication is
      Block  : System.Address := System.Null_Address;
      Ignore : System.Address;
      pragma Unreferenced (Ignore);
   begin
      BuddyAllocator.alloc (Published_Order, Block);
      if Block = BuddyAllocator.NO_BLOCK_AVAILABLE then
         raise Program_Error with "Boot_Timeline: failed to allocate publication pages";
      end if;
      Ignore := Util.memset (Block, 0, Published_Bytes);
      Spinlocks.enterCriticalSection (Lock);
      Published_Addr := Block;
      Published_Phys := Virtmem.V2P (Block);
      Publish_State;
      Spinlocks.exitCriticalSection (Lock);
   end Setup_Publication;

   procedure Adopt_Publication (Phys : Virtmem.PhysAddress) is
   begin
      Spinlocks.Initialize (Lock);
      Published_Phys := Phys;
      Published_Addr := Virtmem.P2Va (Phys);
      Open := False;
   end Adopt_Publication;

   function Publication_Physical return Virtmem.PhysAddress is (Published_Phys);

   procedure Mark_Stage (Stage : Layout.Kernel_Stage) is
   begin
      if not Open then return; end if;
      Spinlocks.enterCriticalSection (Lock);
      R.Mark_Stage (State, Stage, Now);
      Publish_State;
      Spinlocks.exitCriticalSection (Lock);
   end Mark_Stage;

   procedure Set_Frequency (Frequency : Unsigned_64) is
   begin
      if not Open then return; end if;
      Spinlocks.enterCriticalSection (Lock);
      R.Set_Frequency (State, Frequency, Now);
      Publish_State;
      Spinlocks.exitCriticalSection (Lock);
   end Set_Frequency;

   procedure Note_Spawn (Slot         : Natural;
                         Identity     : Unsigned_64;
                         Spawner      : Unsigned_64;
                         Spawner_Slot : Natural;
                         Name         : String;
                         Started      : Unsigned_64)
   is
      Text : Layout.Name_Text := [others => ' '];
      S    : constant R.Process_Slot := Slot_Of (Slot);
      PS   : constant R.Process_Slot := Slot_Of (Spawner_Slot);
   begin
      if not Open then return; end if;
      for I in 0 .. Natural'Min (Name'Length, Layout.Name_Bytes) - 1 loop
         exit when Name (Name'First + I) = ASCII.NUL;
         Text (Text'First + I) := Name (Name'First + I);
      end loop;
      Spinlocks.enterCriticalSection (Lock);
      R.Note_Spawn (State, S, Identity, Spawner, PS, Text, Started, Now);
      Receive_Pending (S) := True;
      Ready_Recorded (S) := False;
      if Spawner /= Layout.No_Identity then
         Receive_Pending (PS) := True;
         Ready_Recorded (PS) := False;
      end if;
      Publish_State;
      Spinlocks.exitCriticalSection (Lock);
   end Note_Spawn;

   procedure Note_Event (Slot : Natural; Event : Process_Event) is
      use type R.Process_Event;
      use type Layout.Process_Count;
      S : constant R.Process_Slot := Slot_Of (Slot);
      N : Layout.Process_Count;
   begin
      if not Open then return; end if;
      if Event = Received and then not Receive_Pending (S) then
         return;
      end if;
      Spinlocks.enterCriticalSection (Lock);
      R.Note_Event (State, S, Event, Now);
      N := R.Entry_Of (State, S);
      if not R.Recording (State) then
         Publish_Head;
         Open := False;
      elsif N /= 0 then
         Publish_Process (N);
         if Event = Registered then
            if State.Wire.Processes (N).Ready = Layout.Not_Recorded then
               Receive_Pending (S) := True;
            end if;
         elsif Event = Received then
            if State.Wire.Processes (N).Ready /= Layout.Not_Recorded then
               Ready_Recorded (S) := True;
            end if;
            Receive_Pending (S) := False;
         end if;
      elsif Event = Received then
         Receive_Pending (S) := False;
      end if;
      Spinlocks.exitCriticalSection (Lock);
   end Note_Event;

   procedure Note_Wait (Slot    : Natural;
                        Waiter  : Unsigned_64;
                        Kind    : Layout.Wait_Kind;
                        Label   : Unsigned_32;
                        Target  : Unsigned_64;
                        Started : Unsigned_64)
   is
      use type Layout.Wait_Kind;
      use type Layout.Process_Count;
      S        : constant R.Process_Slot := Slot_Of (Slot);
      Finished : Unsigned_64;
      N        : Layout.Process_Count;
   begin
      if not Open or else Kind = Layout.No_Wait then return; end if;
      if Kind in Layout.Receive | Layout.Completion | Layout.Futex
        and then Ready_Recorded (S)
      then
         return;
      end if;
      Finished := Now;
      Spinlocks.enterCriticalSection (Lock);
      R.Note_Wait (State, S, Waiter, Kind, Label, Target, Started, Finished);
      if not R.Recording (State) then
         Publish_Head;
         Open := False;
      elsif State.Wire.Head.Minimum_Wait /= 0
        and then R.Elapsed (Started, Finished) >= State.Wire.Head.Minimum_Wait
      then
         Publish_State;
      else
         N := R.Entry_Of (State, S);
         if N /= 0 then
            Publish_Process_Counts (N);
         end if;
      end if;
      Spinlocks.exitCriticalSection (Lock);
   end Note_Wait;

   procedure Mark_Milestone (Item : Layout.Milestone; Marker : Unsigned_64) is
   begin
      if not Open then return; end if;
      Spinlocks.enterCriticalSection (Lock);
      R.Mark_Milestone (State, Item, Marker, Now);
      Publish_State;
      Spinlocks.exitCriticalSection (Lock);
   end Mark_Milestone;

   procedure Map_Into (Root : in out Virtmem.P4; Success : out Boolean) is
      procedure mapPage is new Virtmem.mapPage (BuddyAllocator.allocFrame);
      First : constant Virtmem.PhysAddress := Published_Phys;
   begin
      if First = 0 then
         Success := False;
         return;
      end if;
      Success := True;
      for Page in Integer_Address range 0 .. SP.Boot_Timeline_Pages - 1 loop
         declare
            Frame : constant Virtmem.PhysAddress := First + Page * Page_Bytes;
            Where : constant Virtmem.VirtAddress :=
              SP.Boot_Timeline_Address + Page * Page_Bytes;
         begin
            if Virtmem.tableWalk (Where, Root) /= Frame then
               mapPage (Frame, Where, Virtmem.PG_USERDATARO, Root, Success);
               exit when not Success;
            end if;
         end;
      end loop;
   end Map_Into;
end Boot_Timeline;
