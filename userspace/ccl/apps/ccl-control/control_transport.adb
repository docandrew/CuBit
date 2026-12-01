with System.Storage_Elements; use System.Storage_Elements;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Net_Channels;
with CCL_Native_Bindings;
with CuBit.Monotonic;
with CuBit.Process_Calls;

package body Control_Transport is
   package Channels renames CuBit.Net_Channels;
   Ring_Size : constant := 8192;
   Buffer_Bytes : constant := Channels.Layout.Header_Bytes + 2 * Ring_Size;
   Stream : Channels.Stream;       --  the connection: arena buffer 1, wait bit 1
   Listener : Channels.Stream;     --  the listener: arena buffer 0, wait bit 0
   Arena : Channels.Arena;
   Granted, Connected, Listening, Offered : Boolean := False;
   procedure Listen (Network_Process : out Unsigned_64; Success : out Boolean) is
   begin
      Success := False;
      Network_Process := To_Word (Registered_Driver (DRIVER_NETSTACK));
      if Network_Process = 0 or Network_Process = Unsigned_64'Last then return; end if;
      Channels.Create_Arena
        (Arena, CCL_Native_Bindings.Network, Ring_Size, Ring_Size, 2, Granted);
      if not Granted then return; end if;
      Channels.Prepare (Listener, Arena, 0, 0, CCL_Native_Bindings.Network);
      Channels.Open
        (Listener, CCL_Native_Bindings.Network, "@net:tcp-listen:10.0.2.15:8080",
         CuBit.Messages.Wait_Forever, Listening);
      Success := Listening;
   end Listen;
   --  One connection at a time: buffer 1 is offered for it, and stays
   --  offered across calls until a connection takes it.
   procedure Accept_Connection (Deadline : Unsigned_64; Success : out Boolean) is
      Item : Channels.Arrival;
      Found, Ready : Boolean;
   begin
      Success := False;
      if not Listening or Connected then return; end if;
      if not Offered then
         Channels.Prepare (Stream, Arena, 1, 1, CCL_Native_Bindings.Network);
         Channels.Offer (Listener, Arena, 1, Offered);
         if not Offered then return; end if;
      end if;
      loop
         Channels.Take_Arrival (Listener, Item, Found);
         if Found then
            Stream.Handle := Item.Channel;
            Offered := False;
            Connected := True;
            Success := True;
            return;
         end if;
         Channels.Await
           (Listener, CCL_Native_Bindings.Network, Channels.Layout.Want_Readable, Deadline, Ready);
         if not Ready or else Channels.Failed (Listener) then return; end if;
      end loop;
   end Accept_Connection;
   procedure Read_Some
     (Data : out String; Count : out Natural; Deadline : Unsigned_64; Success : out Boolean)
   is
      Ready : Boolean;
   begin
      Data := [others => Character'Val (0)]; Count := 0; Success := False;
      if not Connected or Data'Length = 0 then return; end if;
      Channels.Await
        (Stream, CCL_Native_Bindings.Network, Channels.Layout.Want_Readable, Deadline, Ready);
      Channels.Read (Stream, Data'Address, Data'Length, Count);
      Success := Ready and then Count > 0;
   end Read_Some;
   procedure Write_All (Data : String; Success : out Boolean) is
      Offset : Natural := 0;
      Put : Natural;
      Ready : Boolean;
   begin
      Success := False;
      if not Connected then return; end if;
      while Offset < Data'Length loop
         Channels.Write
           (Stream, Data'Address + Storage_Offset (Offset), Data'Length - Offset, Put);
         Offset := Offset + Put;
         if Put = 0 then
            if Channels.Failed (Stream) then return; end if;
            Channels.Await
              (Stream, CCL_Native_Bindings.Network, Channels.Layout.Want_Writable,
               CuBit.Monotonic.Milliseconds + 30_000, Ready);
            if not Ready then return; end if;
         end if;
      end loop;
      Success := True;
   end Write_All;
   procedure Close_Connection is
   begin
      if Connected then
         Channels.Close (Stream, CCL_Native_Bindings.Network); Connected := False;
      end if;
   end Close_Connection;
   procedure Close is
      Ignore : Boolean;
   begin
      Close_Connection;
      if Listening then
         --  An outstanding offer goes with the listener.
         Channels.Close (Listener, CCL_Native_Bindings.Network); Listening := False; Offered := False;
      end if;
      if Granted then Channels.Release_Arena (Arena, CCL_Native_Bindings.Network, Ignore); Granted := False; end if;
   end Close;
end Control_Transport;
