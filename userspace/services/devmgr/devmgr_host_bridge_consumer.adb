pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Host_Bridge_Windows;
with ACPI_Host_Bridge_Snapshot;
with ACPI_Host_Bridge_Wire;
with PCI_BAR_Placement;
with Host_Bridge_Rows;
with Devmgr_Host_Windows;
with Devmgr_Heap;
with Devmgr_Growable;

package body Devmgr_Host_Bridge_Consumer is
   package M renames CuBit.Host_Bridge_Windows;
   package S renames ACPI_Host_Bridge_Snapshot;
   package W renames ACPI_Host_Bridge_Wire;
   package PL renames PCI_BAR_Placement;
   package HW renames Devmgr_Host_Windows;
   use type M.Snapshot_State, HW.Update_Result;

   Page_Bytes : constant := 4_096;

   --  The last sequence accepted for each root.
   type Root_Sequence is record
      Root, Sequence : Unsigned_64 := 0;
   end record;
   package Sequences is new Devmgr_Growable (Root_Sequence, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   use type Sequences.Growth_Status;

   Last : Sequences.Store;

   procedure Note (Line : String) is
   begin
      Report (Line);
   end Note;

   function Image (V : Unsigned_64) return String is
      T : constant String := Unsigned_64'Image (V);
   begin
      return T (T'First + 1 .. T'Last);
   end Image;

   --  Sequence must rise per root; records it when it does.
   function Fresh (Root, Sequence : Unsigned_64) return Boolean is
      Room : Sequences.Capacity_Report;
   begin
      for I in 1 .. Sequences.Length (Last) loop
         declare
            E : constant Root_Sequence := Sequences.Element_At (Last, I);
         begin
            if E.Root = Root then
               if Sequence <= E.Sequence then
                  return False;
               end if;
               Sequences.Set_At (Last, I, (Root, Sequence));
               return True;
            end if;
         end;
      end loop;
      Sequences.Append (Last, (Root, Sequence), Room);
      return Room.Status = Sequences.Grown;
   end Fresh;

   --  Decode one copied packet and apply it. Returns the answer's code.
   procedure Apply
     (Root, Sequence : Unsigned_64; Packet : S.Bytes; Outcome : out M.Acceptance; Published : in out Boolean)
   is
      Row_Capacity : constant Natural :=
        Natural'Max (1, (if Packet'Length > S.Header_Bytes then (Packet'Length - S.Header_Bytes) / S.Row_Bytes else 0));
      Items  : W.Rows (1 .. Row_Capacity);
      Source : S.Bytes (1 .. Natural'Max (1, Packet'Length));
      Info   : S.Header;
      Result : S.Report;
      use type S.Outcome;
   begin
      S.Decode (Packet, Info, Items, Source, Result);
      if Result.Status /= S.Done then
         Outcome := M.Malformed;
         Note ("devmgr: host-bridge snapshot refused: " & S.Outcome'Image (Result.Status));
         return;
      end if;
      if Info.Root_ID /= Root or else Info.Sequence /= Sequence then
         Outcome := M.Identity_Mismatch;
         return;
      end if;
      if not Fresh (Root, Sequence) then
         Outcome := M.Stale_Sequence;
         return;
      end if;
      Outcome := M.Accepted;
      if Info.State /= M.Complete then
         Note ("devmgr: host-bridge root " & Image (Root) & " snapshot " & M.Snapshot_State'Image (Info.State) &
               ": " & M.Failure_Reason'Image (Info.Reason) & "; its windows are unchanged");
         return;
      end if;
      declare
         Rows : W.Rows renames Items (1 .. Natural'Min (Items'Length, Natural (Info.Required_Descriptors)));
         Spans : PL.Span_Array (1 .. Natural'Max (1, Rows'Length));
         Prefetch : Host_Bridge_Rows.Flags (1 .. Spans'Length);
         Count : Natural;
         First_Bus, Last_Bus : Unsigned_8;
         Segment : constant Unsigned_16 :=
           (if Info.Segment.Present and then Info.Segment.Value <= Unsigned_64 (Unsigned_16'Last)
            then Unsigned_16 (Info.Segment.Value) else 0);
         Update : HW.Update_Result;
      begin
         if Rows'Length = 0 then
            Count := 0;
            First_Bus := 0;
            Last_Bus := Host_Bridge_Rows.Last_Bus_Number;
         else
            Host_Bridge_Rows.Windows (Rows, Spans (1 .. Rows'Length), Prefetch (1 .. Rows'Length), Count);
            Host_Bridge_Rows.Buses (Rows, Info.Base_Bus.Present, Info.Base_Bus.Value, First_Bus, Last_Bus);
         end if;
         declare
            Windows : HW.Window_Array (1 .. Natural'Max (1, Count));
         begin
            for I in 1 .. Count loop
               Windows (I) := (Span => Spans (I), Prefetchable => Prefetch (I));
            end loop;
            HW.Replace_Root (Segment, First_Bus, Last_Bus, Windows (1 .. Count), Update);
            if Update = HW.Updated then
               Published := True;
               Note ("devmgr: host-bridge root " & Image (Root) & " (segment " & Image (Unsigned_64 (Segment)) &
                     ", buses " & Image (Unsigned_64 (First_Bus)) & ".." & Image (Unsigned_64 (Last_Bus)) & "): " &
                     Image (Unsigned_64 (Count)) & " memory window(s)");
               for I in 1 .. Count loop
                  Note ("devmgr: host-bridge window " & Image (Spans (I).First * Page_Bytes) & " .. " &
                        Image (Spans (I).Past * Page_Bytes - 1) & (if Prefetch (I) then " prefetchable" else ""));
               end loop;
            else
               Note ("devmgr: host-bridge root " & Image (Root) & " windows not recorded: no memory");
            end if;
         end;
      end;
   end Apply;

   procedure Reset is
   begin
      Sequences.Clear (Last);
   end Reset;

   procedure Take (Root : Unsigned_64; Packet : ACPI_Host_Bridge_Snapshot.Bytes;
                   Accepted : out Boolean; Published : out Boolean) is
      Outcome : M.Acceptance := M.Malformed;
      use type M.Acceptance;
   begin
      Published := False;
      Apply (Root, First_Sequence, Packet, Outcome, Published);
      Accepted := Outcome = M.Accepted;
      if Accepted then
         Note ("devmgr: host-bridge root " & Image (Root) & " ACCEPTED");
      else
         Note ("devmgr: host-bridge root " & Image (Root) & " " & M.Acceptance'Image (Outcome));
      end if;
   end Take;
end Devmgr_Host_Bridge_Consumer;
