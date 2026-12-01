pragma Ada_2022;
package body I2C_Transfer_Wire with SPARK_Mode is
   use type Operation;
   function Encode_Completion (Item : Completion) return Completion_Words is
     ([Completion_Status_Index => Word (Completion_Status'Enum_Rep (Item.Status))
          + (if Item.Hardware_Succeeded then Hardware_Succeeded_Bit else 0)
          + (if Item.Effects_Possible then Effects_Possible_Bit else 0),
       Ticket_Index => Item.Ticket,
       Completion_Counts_Index => Word (Item.Requested_Writes)
          + Word (Item.Delivered_Reads) * Count_Base,
       Completion_Reserved_Index => 0]);
   function Decode_Completion
     (Label : Operation; Protocol : Word; Words : Message_Words)
      return Completion_Decoding
   is
      Header, Counts, Code : Word;
   begin
      if Label /= Transfer_Reply_Operation then
         return (Status => Completion_Wrong_Operation);
      elsif Protocol /= Protocol_Version then
         return (Status => Completion_Wrong_Protocol);
      elsif Word (Words'Length) /= Word (Completion_Word_Count) then
         return (Status => Completion_Wrong_Length);
      end if;
      Header := Words (Words'First);
      Counts := Words (Words'First + Completion_Counts_Index);
      if Header >= Completion_Reserved_Base or else Counts >= Reserved_Base or else
         Words (Words'Last) /= 0
      then return (Status => Completion_Reserved_Bits); end if;
      Code := Header mod Status_Radix;
      if Code > Word (Completion_Status'Enum_Rep (Completion_Status'Last)) then
         return (Status => Unknown_Status);
      end if;
      return (Status => Completion_Decoded,
         Value => (Status => Completion_Status'Enum_Val (Code),
                   Ticket => Words (Words'First + Ticket_Index),
                   Hardware_Succeeded => (Header / Hardware_Succeeded_Bit) mod 2 = 1,
                   Effects_Possible => (Header / Effects_Possible_Bit) mod 2 = 1,
                   Requested_Writes => Count (Counts mod Count_Base),
                   Delivered_Reads => Count (Counts / Count_Base)));
   end Decode_Completion;
end I2C_Transfer_Wire;
