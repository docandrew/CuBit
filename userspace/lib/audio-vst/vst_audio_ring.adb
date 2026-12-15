------------------------------------------------------------------------------
--  CuBit Real-Time Zero-Copy VST Audio Slot Ring (Implementation)
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;

package body VST_Audio_Ring with
   SPARK_Mode => On
is
   --  x86-64 TSO Acquire/Release atomic index helpers: prevent GCC -O2 from
   --  reordering Ring.Slots loads/stores across Produced/Consumed or caching
   --  peer-mutated header fields in registers across SMP ring operations.
   function Load_Acquire_U32 (Target : Unsigned_32) return Unsigned_32
   with Inline, Global => null;

   procedure Store_Release_U32 (Target : out Unsigned_32; Value : Unsigned_32)
   with Inline, Global => null, Post => Target = Value;

   function Load_Acquire_U32 (Target : Unsigned_32) return Unsigned_32
   with SPARK_Mode => Off
   is
      Atom : Unsigned_32 with Import, Address => Target'Address, Atomic;
      Res  : constant Unsigned_32 := Atom;
   begin
      System.Machine_Code.Asm ("", Volatile => True, Clobber => "memory");
      return Res;
   end Load_Acquire_U32;

   procedure Store_Release_U32 (Target : out Unsigned_32; Value : Unsigned_32)
   with SPARK_Mode => Off
   is
      Atom : Unsigned_32 with Import, Address => Target'Address, Atomic;
   begin
      System.Machine_Code.Asm ("", Volatile => True, Clobber => "memory");
      Atom := Value;
   end Store_Release_U32;

   procedure Initialize_Header
     (Header       : out Ring_Header;
      Generation   : Unsigned_64;
      Target_Depth : Unsigned_64 := Default_Plugin_Depth)
   is
   begin
      Header :=
        (Magic        => Ring_Magic,
         Version      => Ring_Version,
         Produced     => 0,
         Consumed     => 0,
         Generation   => Generation,
         Active       => 1,
         Overruns     => 0,
         Target_Depth => Target_Depth,
         Reserved_1   => 0,
         Reserved_2   => 0,
         Reserved_3   => 0);
   end Initialize_Header;

   procedure Mark_Inactive (Ring : in out Shared_Ring) is
   begin
      Store_Release_U32 (Ring.Header.Active, 0);
   end Mark_Inactive;

   function Is_Active (Ring : Shared_Ring) return Boolean is
     (Load_Acquire_U32 (Ring.Header.Active) /= 0);

   procedure Peek_Queued
     (State  : in out Block_Rings.Producer;
      Ring   : Shared_Ring;
      Queued : out Natural)
   is
      Peer_Consumed : constant Block_Rings.Index :=
        Block_Rings.Index (Load_Acquire_U32 (Ring.Header.Consumed));
      Accepted      : Boolean;
      Free_Slots    : Natural;
   begin
      Block_Rings.Accept_Consumed (State, Peer_Consumed, Accepted);
      pragma Unreferenced (Accepted);
      Free_Slots := Natural (Block_Rings.Space (State));
      if Free_Slots >= Slot_Count then
         Queued := 0;
      else
         Queued := Slot_Count - Free_Slots;
      end if;
   end Peek_Queued;

   procedure Peek_Available
     (State     : in out Block_Rings.Consumer;
      Ring      : Shared_Ring;
      Available : out Natural)
   is
      Peer_Produced : constant Block_Rings.Index :=
        Block_Rings.Index (Load_Acquire_U32 (Ring.Header.Produced));
      Accepted      : Boolean;
   begin
      Block_Rings.Accept_Produced (State, Peer_Produced, Accepted);
      pragma Unreferenced (Accepted);
      Available := Natural (State.Available);
   end Peek_Available;

   procedure Try_Push
     (State   : in out Block_Rings.Producer;
      Ring    : in out Shared_Ring;
      Block   : Audio_Block;
      Pushed  : out Boolean)
   is
      Peer_Consumed : constant Block_Rings.Index :=
        Block_Rings.Index (Load_Acquire_U32 (Ring.Header.Consumed));
      Accepted      : Boolean;
   begin
      Block_Rings.Accept_Consumed (State, Peer_Consumed, Accepted);
      pragma Unreferenced (Accepted);

      if Block_Rings.Space (State) = 0 then
         Ring.Header.Overruns := Ring.Header.Overruns + 1;
         Pushed := False;
         return;
      end if;

      Block_Rings.Push (State, Ring.Slots, Block);
      Store_Release_U32 (Ring.Header.Produced, Unsigned_32 (State.Produced));
      Pushed := True;
   end Try_Push;

   procedure Try_Take
     (State  : in out Block_Rings.Consumer;
      Ring   : in out Shared_Ring;
      Block  : out Audio_Block;
      Taken  : out Boolean)
   is
      Peer_Produced : constant Block_Rings.Index :=
        Block_Rings.Index (Load_Acquire_U32 (Ring.Header.Produced));
      Accepted      : Boolean;
   begin
      Block := (others => <>);
      Block_Rings.Accept_Produced (State, Peer_Produced, Accepted);
      pragma Unreferenced (Accepted);

      if State.Available = 0 then
         Taken := False;
         return;
      end if;

      Block_Rings.Take (State, Ring.Slots, Block);
      Store_Release_U32 (Ring.Header.Consumed, Unsigned_32 (State.Consumed));
      Taken := True;
   end Try_Take;

end VST_Audio_Ring;
