with Block_Script;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
package body Test_Device is
   function Offset (Item : Transfer_Request) return Positive is
     (Natural (Item.First_Block) * Block_Bytes + 1);

   procedure Post (Item : Slot; Work : Work_Order) is
   begin
      pragma Assert (not Posted (Item));
      Posts := Posts + 1;
      Posted (Item) := True;
      Work_Of (Item) := Work;
      Done (Item) := Instant;
      Cancelled (Item) := False;
      if Work.Kind = Block_Transfer
        and then Work.Granted.Item.Direction = Device_Write
      then
         declare
            Count : constant Positive := Positive (Bytes (Work.Granted.Item));
            Source : Bytes_View (1 .. Count) with Import, Address => Work.Granted.Buffer;
         begin
            Disk (Offset (Work.Granted.Item) .. Offset (Work.Granted.Item) + Count - 1)
              := Source;
         end;
      end if;
   end Post;

   function Finished (Item : Slot) return Boolean is (Done (Item));

   procedure Collect (Item : Slot; Work : Work_Order; Outcome : out Work_Outcome) is
   begin
      Collects := Collects + 1;
      Posted (Item) := False;
      if Work.Kind = Cache_Flush then
         Outcome := (Passed => not Fail (Item), Moved => 0);
         return;
      end if;
      declare
         Count : constant Positive := Positive (Bytes (Work.Granted.Item));
         Target : Bytes_View (1 .. Count) with Import, Address => Work.Granted.Buffer;
      begin
         --  A short read copies nothing; a short write reports its prefix;
         --  a failed command claims everything (the driver must not trust it).
         Outcome := (Passed => not Fail (Item),
                     Moved => Unsigned_64
                       (if not Short (Item) then Count
                        elsif Work.Granted.Item.Direction = Device_Read then 0
                        else Count - Block_Bytes));
         if Outcome.Passed and then not Short (Item)
           and then Work.Granted.Item.Direction = Device_Read
         then
            Target := Disk (Offset (Work.Granted.Item) .. Offset (Work.Granted.Item) + Count - 1);
         end if;
      end;
   end Collect;

   procedure Cancel (Item : Slot) is
   begin
      Cancelled (Item) := True;
      Posted (Item) := False;
   end Cancel;

   procedure Note (Event : Driver_Event; Count : Unsigned_64) is
   begin
      Notes (Event) := Notes (Event) + 1;
      Last_Count (Event) := Count;
   end Note;

   procedure Probe_Loop
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive;
      State     : out Device_State;
      Identity  : out CuBit.Device_Identities.Identity)
   is
   begin
      Present := True;
      IRQ := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      State :=
        (Presence      => Available,
         Blocks        => Disk_Blocks,
         Logical_Size  => Block_Bytes,
         Physical_Size => Block_Bytes,
         Max_Transfer  => 8,
         Features      => FEATURE_FLUSH or FEATURE_VOLATILE_CACHE,
         Media         => Fixed_Media);
      Identity :=
        (Model  => CuBit.Device_Identities.To_Text ("Fake Disk"),
         Serial => CuBit.Device_Identities.To_Text ("SN-1"));
   end Probe_Loop;

   procedure Quiesce_Loop is
   begin
      Block_Script.Quiesced_Calls := Block_Script.Quiesced_Calls + 1;
   end Quiesce_Loop;

   procedure Select_Unit (Badge : Unsigned_64) is
   begin
      Selected_Unit_Badge := Badge;
      Select_Unit_Calls := Select_Unit_Calls + 1;
   end Select_Unit;

   procedure Unit_Post (Item : Unit_Slot; Work : Work_Order) is
      pragma Unreferenced (Item);
   begin
      pragma Assert (not Unit_Posted);
      Unit_Posts := Unit_Posts + 1;
      Unit_Posted := True;
      Unit_Done := False;
      if Work.Kind = Block_Transfer
        and then Work.Granted.Item.Direction = Device_Write
      then
         declare
            Count : constant Positive := Positive (Bytes (Work.Granted.Item));
            Source : Bytes_View (1 .. Count) with Import, Address => Work.Granted.Buffer;
            First : constant Positive := Offset (Work.Granted.Item);
         begin
            if Selected_Unit_Badge = Unit_Badge_1 then
               Unit_Disk_1 (First .. First + Count - 1) := Source;
            elsif Selected_Unit_Badge = Unit_Badge_2 then
               Unit_Disk_2 (First .. First + Count - 1) := Source;
            else
               Unit_Disk_3 (First .. First + Count - 1) := Source;
            end if;
         end;
      end if;
   end Unit_Post;

   function Unit_Finished (Item : Unit_Slot) return Boolean is
      pragma Unreferenced (Item);
   begin
      return Unit_Done;
   end Unit_Finished;

   procedure Unit_Collect
     (Item    : Unit_Slot;
      Work    : Work_Order;
      Outcome : out Work_Outcome)
   is
      pragma Unreferenced (Item);
   begin
      Unit_Collects := Unit_Collects + 1;
      Unit_Posted := False;
      if Work.Kind = Cache_Flush then
         Outcome := (Passed => not Unit_Fail, Moved => 0);
         return;
      end if;
      declare
         Count  : constant Positive := Positive (Bytes (Work.Granted.Item));
         Target : Bytes_View (1 .. Count) with Import, Address => Work.Granted.Buffer;
         First  : constant Positive := Offset (Work.Granted.Item);
      begin
         Outcome := (Passed => not Unit_Fail,
                     Moved  => (if Unit_Fail then 0 else Unsigned_64 (Count)));
         if Outcome.Passed and then Work.Granted.Item.Direction = Device_Read then
            if Selected_Unit_Badge = Unit_Badge_1 then
               Target := Unit_Disk_1 (First .. First + Count - 1);
            elsif Selected_Unit_Badge = Unit_Badge_2 then
               Target := Unit_Disk_2 (First .. First + Count - 1);
            else
               Target := Unit_Disk_3 (First .. First + Count - 1);
            end if;
         end if;
      end;
   end Unit_Collect;

   procedure Unit_Cancel (Item : Unit_Slot) is
      pragma Unreferenced (Item);
   begin
      Unit_Cancels := Unit_Cancels + 1;
      Unit_Posted := False;
   end Unit_Cancel;

   procedure Poll (Progressed : out Boolean) is
   begin
      Driver.Collect_Finished (Progressed);
      while Driver.Slot_Free and then Block_Script.Waiting > 0 loop
         Block_Script.Taken := Block_Script.Taken + 1;
         Driver.Serve
           (Block_Script.Queue (Block_Script.Taken).Sender,
            Block_Script.Queue (Block_Script.Taken).Request);
         Progressed := True;
      end loop;
   end Poll;

   procedure Open_Poll (Progressed : out Boolean) is
   begin
      Open_Driver.Collect_Finished (Progressed);
      while Open_Driver.Slot_Free and then Block_Script.Waiting > 0 loop
         Block_Script.Taken := Block_Script.Taken + 1;
         Open_Driver.Serve
           (Block_Script.Queue (Block_Script.Taken).Sender,
            Block_Script.Queue (Block_Script.Taken).Request);
         Progressed := True;
      end loop;
   end Open_Poll;
end Test_Device;
