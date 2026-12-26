package body Proof_Device is
   Last_Outcome : Work_Outcome := (Passed => False, Moved => 0);

   procedure Transfer
     (Item : Transfer_Request; Buffer : System.Address; Moved : out Unsigned_64)
   is
      pragma Unreferenced (Buffer);
   begin
      pragma Assert (Valid_Transfer (Current, Item));
      Last_Item := Item;
      if Transfers < Natural'Last then
         Transfers := Transfers + 1;
      end if;
      Moved := (if Short_By <= Bytes (Item) then Bytes (Item) - Short_By else 0);
   end Transfer;

   procedure Flush (Durable : out Boolean) is
   begin
      pragma Assert (Flushes (Current));
      if Flush_Calls < Natural'Last then
         Flush_Calls := Flush_Calls + 1;
      end if;
      Durable := Flush_Result;
   end Flush;

   procedure Post (Item : Slot; Work : Work_Order) is
      pragma Unreferenced (Item);
      Durable : Boolean;
      Moved   : Unsigned_64;
   begin
      case Work.Kind is
         when Cache_Flush =>
            Flush (Durable);
            Last_Outcome := (Passed => Durable, Moved => 0);
         when Block_Transfer =>
            Transfer (Work.Granted.Item, Work.Granted.Buffer, Moved);
            Last_Outcome :=
              (Passed => Moved = Bytes (Work.Granted.Item),
               Moved  => Moved);
      end case;
   end Post;

   function Finished (Item : Slot) return Boolean is
      pragma Unreferenced (Item);
   begin
      return True;
   end Finished;

   procedure Collect (Item : Slot; Work : Work_Order; Outcome : out Work_Outcome) is
      pragma Unreferenced (Item, Work);
   begin
      Outcome := Last_Outcome;
   end Collect;

   procedure Cancel (Item : Slot) is null;
   procedure Note (Event : Driver_Event; Count : Unsigned_64) is null;
end Proof_Device;
