package body Network_Channel_Handles with SPARK_Mode is
   Slot_Mask : constant Unsigned_64 := 16#FFFF#;

   procedure Allocate
     (Item : in out Table; Owner : Process_ID; Authority : Unsigned_64;
      Index : out Channel_Reference)
   is
      Slot : Channel_Index;
   begin
      Index := No_Channel;
      if Owner = No_Process or else Authority = 0 or else Item.Next_Gen = 0 then
         return;
      end if;

      if Item.Free_Top > 0 then
         Slot := Item.Free_Stack (Item.Free_Top - 1);
         Item.Free_Top := Item.Free_Top - 1;
         --  Defensive check in case Release was ever called twice on a slot.
         if Item.Slots (Slot).Id /= No_Handle then
            return;
         end if;
      elsif Item.High_Water < Maximum_Channels then
         Slot := Item.High_Water;
         Item.High_Water := Item.High_Water + 1;
      else
         return;
      end if;

      Item.Slots (Slot) :=
        (Id        => Handle (Shift_Left (Item.Next_Gen, 16) or Unsigned_64 (Slot)),
         Owner     => Owner,
         Authority => Authority);
      if Item.Next_Gen >= Max_Generation then
         Item.Next_Gen := 0;  --  permanently exhausted, never wrap
      else
         Item.Next_Gen := Item.Next_Gen + 1;
      end if;
      Index := Slot;
   end Allocate;

   function Value (Item : Table; Index : Channel_Index) return Handle is
     (Item.Slots (Index).Id);

   function Resolve
     (Item : Table; Owner : Process_ID; Authority : Unsigned_64; Id : Handle)
      return Channel_Reference
   is
      Raw_Idx : constant Unsigned_64 := Unsigned_64 (Id) and Slot_Mask;
   begin
      if Id /= No_Handle and then Raw_Idx <= Unsigned_64 (Channel_Index'Last) then
         declare
            Idx : constant Channel_Index := Channel_Index (Raw_Idx);
         begin
            if Item.Slots (Idx).Id = Id and then
              Item.Slots (Idx).Owner = Owner and then
              Item.Slots (Idx).Authority = Authority
            then
               return Idx;
            end if;
         end;
      end if;
      return No_Channel;
   end Resolve;

   procedure Release (Item : in out Table; Index : Channel_Index) is
   begin
      if Item.Slots (Index).Id /= No_Handle then
         Item.Slots (Index) := (others => <>);
         if Item.Free_Top < Maximum_Channels then
            Item.Free_Stack (Item.Free_Top) := Index;
            Item.Free_Top := Item.Free_Top + 1;
         end if;
      end if;
   end Release;
end Network_Channel_Handles;
