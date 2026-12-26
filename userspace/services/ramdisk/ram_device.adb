pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Block_Devices; use CuBit.Block_Devices;

package body Ram_Device is
   use CuBit.Block_Requests;
   use CuBit.Block_Work;
   use type System.Address;

   Storage      : System.Address := System.Null_Address;
   Blocks       : Unsigned_64 := 0;
   Quiesced     : Boolean := False;
   Last_Outcome : Work_Outcome := (Passed => False, Moved => 0);

   procedure Transfer
     (Item : Transfer_Request; Buffer : System.Address; Moved : out Unsigned_64)
   is
   begin
      if Quiesced or else Storage = System.Null_Address or else Blocks = 0
        or else Buffer = System.Null_Address
        or else Item.Block_Bytes /= Block_Size
        or else Item.Count > Maximum_Transfer_Blocks
        or else Item.First_Block >= Blocks
        or else Item.Count > Blocks - Item.First_Block
      then
         Moved := 0;
         return;
      end if;

      declare
         Device_Bytes : String (1 .. Natural (Bytes (Item)))
           with Import,
                Address => Storage + Storage_Offset (Item.First_Block * Block_Size);
         Grant_Bytes : String (1 .. Natural (Bytes (Item)))
           with Import, Address => Buffer;
      begin
         if Item.Direction = Device_Read then
            Grant_Bytes := Device_Bytes;
         else
            Device_Bytes := Grant_Bytes;
         end if;
      end;
      Moved := Bytes (Item);
   end Transfer;

   --  Never called: the device offers no FEATURE_FLUSH.
   procedure Flush (Durable : out Boolean) is
   begin
      Durable := False;
   end Flush;

   procedure Initialize
     (Base : System.Address; Bytes : Unsigned_64; Success : out Boolean)
   is
   begin
      Success := False;
      --  Storage cannot be rebound while clients may retain a device session.
      if Blocks /= 0 or else Base = System.Null_Address or else
        Bytes = 0 or else Bytes mod Block_Size /= 0 or else
        Bytes > Unsigned_64 (Storage_Offset'Last) or else
        Bytes > Unsigned_64 (Integer_Address'Last - To_Integer (Base))
      then
         return;
      end if;
      Storage := Base;
      Blocks := Bytes / Block_Size;
      Quiesced := False;
      Last_Outcome := (Passed => False, Moved => 0);
      Success := True;
   end Initialize;

   function State return Device_State is
   begin
      if Blocks = 0 or else Storage = System.Null_Address or else Quiesced then
         return (Presence => Faulted);
      end if;
      return
        (Presence      => Available,
         Blocks        => Blocks,
         Logical_Size  => Block_Size,
         Physical_Size => Block_Size,
         Max_Transfer  => Maximum_Transfer_Blocks,
         --  No flush and no FUA: RAM is not durable storage.
         Features      => FEATURE_VOLATILE,
         Media         => Memory_Media);
   end State;

   function Identity return CuBit.Device_Identities.Identity is
     (Model  => CuBit.Device_Identities.To_Text ("CuBit RAM disk"),
      Serial => CuBit.Device_Identities.To_Text (""));

   procedure Post
     (Item : Slot;
      Work : Work_Order)
   is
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

   procedure Collect
     (Item    : Slot;
      Work    : Work_Order;
      Outcome : out Work_Outcome)
   is
      pragma Unreferenced (Item, Work);
   begin
      Outcome := Last_Outcome;
   end Collect;

   procedure Cancel (Item : Slot) is null;

   procedure Note (Event : Driver_Event; Count : Unsigned_64) is null;

   procedure Quiesce is
   begin
      Quiesced := True;
   end Quiesce;
end Ram_Device;
