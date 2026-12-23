------------------------------------------------------------------------------
--  CuBit Pure-SPARK Zero-Copy UVC Isochronous Packet Ring Body
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;

package body UVC_Packet_Ring with
   SPARK_Mode => On
is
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
     (Header     : out Ring_Header;
      Generation : Unsigned_64)
   is
   begin
      Header :=
        (Magic      => Ring_Magic,
         Version    => Ring_Version,
         Produced   => 0,
         Consumed   => 0,
         Generation => Generation,
         Active     => 1,
         Overruns   => 0,
         Reserved_1 => 0,
         Reserved_2 => 0,
         Reserved_3 => 0,
         Reserved_4 => 0);
   end Initialize_Header;

   procedure Mark_Inactive (Ring : in out Shared_Ring) is
   begin
      Store_Release_U32 (Ring.Header.Active, 0);
   end Mark_Inactive;

   function Is_Active (Ring : Shared_Ring) return Boolean is
     (Load_Acquire_U32 (Ring.Header.Active) /= 0);

   procedure Try_Push
     (State  : in out Packet_Rings.Producer;
      Ring   : in out Shared_Ring;
      Packet : Video_Packet;
      Pushed : out Boolean)
   is
      Peer_Consumed : constant Packet_Rings.Index :=
        Packet_Rings.Index (Load_Acquire_U32 (Ring.Header.Consumed));
      Accepted      : Boolean;
   begin
      Packet_Rings.Accept_Consumed (State, Peer_Consumed, Accepted);
      pragma Unreferenced (Accepted);

      if Packet_Rings.Space (State) = 0 then
         Ring.Header.Overruns := Ring.Header.Overruns + 1;
         Pushed := False;
         return;
      end if;

      Packet_Rings.Push (State, Ring.Slots, Packet);
      Store_Release_U32 (Ring.Header.Produced, Unsigned_32 (State.Produced));
      Pushed := True;
   end Try_Push;

   procedure Try_Take
     (State  : in out Packet_Rings.Consumer;
      Ring   : in out Shared_Ring;
      Packet : out Video_Packet;
      Taken  : out Boolean)
   is
      Peer_Produced : constant Packet_Rings.Index :=
        Packet_Rings.Index (Load_Acquire_U32 (Ring.Header.Produced));
      Accepted      : Boolean;
   begin
      Packet := (others => <>);
      Packet_Rings.Accept_Produced (State, Peer_Produced, Accepted);
      pragma Unreferenced (Accepted);

      if State.Available = 0 then
         Taken := False;
         return;
      end if;

      Packet_Rings.Take (State, Ring.Slots, Packet);
      Store_Release_U32 (Ring.Header.Consumed, Unsigned_32 (State.Consumed));
      Taken := True;
   end Try_Take;

end UVC_Packet_Ring;
