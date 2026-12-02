pragma Ada_2022;
package body UDP_Channels with SPARK_Mode is
   Ephemeral_Count : constant := Natural (Last_Ephemeral - First_Ephemeral) + 1;

   procedure Open
     (Item : in out Table; Index : Channel_Index;
      Remote : Address; Port : Unsigned_16; Start : Unsigned_16;
      Success : out Boolean)
   is
      --  Any Start maps into the ephemeral range, spread evenly.
      Candidate : Unsigned_16 :=
        First_Ephemeral + Start mod Unsigned_16 (Ephemeral_Count);
   begin
      Success := False;
      --  Neither :: nor 0.0.0.0 names a peer.
      if Item.Channels (Index).Active or else Remote = CuBit.Net_Address.Unspecified
        or else Remote = CuBit.Net_Address.Mapped (0) or else Port = 0
      then
         return;
      end if;
      for Attempt in 1 .. Ephemeral_Count loop
         pragma Loop_Invariant (Candidate >= First_Ephemeral);
         pragma Loop_Invariant (not Item.Channels (Index).Active);
         if not Port_In_Use (Item, Candidate) then
            Item.Channels (Index) :=
              (Active => True, Local_Port => Candidate,
               Remote_Address => Remote, Remote_Port => Port);
            Success := True;
            return;
         end if;
         Candidate :=
           (if Candidate = Last_Ephemeral then First_Ephemeral else Candidate + 1);
      end loop;
   end Open;

   procedure Deliver
     (Item : Table; Destination_Port : Unsigned_16;
      Source_Address : Address; Source_Port : Unsigned_16;
      Payload_Bytes : Natural; Index : out Channel_Index; Result : out Delivery)
   is
   begin
      Index := Channel_Index'First;
      if Payload_Bytes > Maximum_Payload then
         Result := Oversized;
         return;
      end if;
      for I in Channel_Index loop
         declare
            C : Channel renames Item.Channels (I);
         begin
            if C.Active and then C.Local_Port = Destination_Port and then
              C.Remote_Address = Source_Address and then C.Remote_Port = Source_Port
            then
               Index := I;
               Result := Matched;
               return;
            end if;
         end;
      end loop;
      Result := No_Channel;
   end Deliver;

   procedure Close (Item : in out Table; Index : Channel_Index) is
   begin
      Item.Channels (Index) := (others => <>);
   end Close;
end UDP_Channels;
