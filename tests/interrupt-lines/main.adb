------------------------------------------------------------------------------
--  Hosted tests of legacy interrupt lines:
--  * Interrupt_Line_ABI: route and acknowledgement words;
--  * Interrupt_Line_Policy: the kernel's owners and mask-until-acknowledged
--    state machine (level lines held masked until every owner acknowledges;
--    edge lines never held; a level line left ownerless is masked);
--  * CuBit.ACPI_SCI_Route: the SCI's and ISA IRQs' GSI, trigger and
--    polarity from synthetic FADT/MADT bytes (q35's override, the ACPI
--    default, reserved flags, ambiguous and stolen overrides, several I/O
--    APICs, GSI 16+, hardware-reduced and malformed tables).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with Interrupt_Line_ABI; use Interrupt_Line_ABI;
with Interrupt_Line_Policy; use Interrupt_Line_Policy;
with CuBit.ACPI_SCI_Route;

procedure Main is
   package SR renames CuBit.ACPI_SCI_Route;
   use type SR.Refusal;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL " & Name);
      end if;
   end Check;

   ---------------------------------------------------------------------------
   --  Table builders
   ---------------------------------------------------------------------------
   Capacity : constant := 1024;
   type Table is record
      Bytes  : SR.Byte_Array (1 .. Capacity) := [others => 0];
      Length : Natural := 0;
   end record;

   procedure Put (T : in out Table; Offset : Natural; Value : Unsigned_64; Width : Positive) is
   begin
      for I in 0 .. Width - 1 loop
         T.Bytes (Offset + 1 + I) := Unsigned_8 (Shift_Right (Value, 8 * I) and 16#FF#);
      end loop;
   end Put;

   procedure Header (T : in out Table; Signature : String; Length : Natural) is
   begin
      for I in 0 .. 3 loop
         T.Bytes (1 + I) := Character'Pos (Signature (Signature'First + I));
      end loop;
      T.Length := Length;
      Put (T, SR.Length_Offset, Unsigned_64 (Length), 4);
   end Header;

   function FADT (SCI : Unsigned_16; Flags : Unsigned_32 := 0; Length : Natural := 276) return Table is
      T : Table;
   begin
      Header (T, SR.FADT_Signature, Length);
      if Length >= SR.SCI_INT_Offset + 2 then
         Put (T, SR.SCI_INT_Offset, Unsigned_64 (SCI), 2);
      end if;
      if Length >= SR.FADT_Flags_Offset + 4 then
         Put (T, SR.FADT_Flags_Offset, Unsigned_64 (Flags), 4);
      end if;
      return T;
   end FADT;

   function New_MADT return Table is
      T : Table;
   begin
      Header (T, SR.MADT_Signature, SR.MADT_Entries_Offset);
      return T;
   end New_MADT;

   procedure Grow (T : in out Table; By : Natural) is
   begin
      T.Length := T.Length + By;
      Put (T, SR.Length_Offset, Unsigned_64 (T.Length), 4);
   end Grow;

   procedure Add_LAPIC (T : in out Table; ID : Unsigned_8) is
      At_Byte : constant Natural := T.Length;
   begin
      Put (T, At_Byte, 0, 1);
      Put (T, At_Byte + 1, 8, 1);
      Put (T, At_Byte + 3, Unsigned_64 (ID), 1);
      Put (T, At_Byte + 4, 1, 4);
      Grow (T, 8);
   end Add_LAPIC;

   procedure Add_IO_APIC (T : in out Table; Base : Unsigned_32; Length : Natural := SR.IO_APIC_Bytes) is
      At_Byte : constant Natural := T.Length;
   begin
      Put (T, At_Byte, SR.IO_APIC_Type, 1);
      Put (T, At_Byte + 1, Unsigned_64 (Length), 1);
      Put (T, At_Byte + 4, 16#FEC0_0000#, 4);
      if Length >= SR.IO_APIC_Bytes then
         Put (T, At_Byte + SR.IO_APIC_GSI_Offset, Unsigned_64 (Base), 4);
      end if;
      Grow (T, Length);
   end Add_IO_APIC;

   procedure Add_Override
     (T : in out Table; Source : Unsigned_8; GSI : Unsigned_32; Flags : Unsigned_16;
      Bus : Unsigned_8 := SR.ISA_Bus)
   is
      At_Byte : constant Natural := T.Length;
   begin
      Put (T, At_Byte, SR.Override_Type, 1);
      Put (T, At_Byte + 1, SR.Override_Bytes, 1);
      Put (T, At_Byte + SR.Override_Bus_Offset, Unsigned_64 (Bus), 1);
      Put (T, At_Byte + SR.Override_Source_Offset, Unsigned_64 (Source), 1);
      Put (T, At_Byte + SR.Override_GSI_Offset, Unsigned_64 (GSI), 4);
      Put (T, At_Byte + SR.Override_Flags_Offset, Unsigned_64 (Flags), 2);
      Grow (T, SR.Override_Bytes);
   end Add_Override;

   --  q35 (QEMU's MADT): one I/O APIC at GSI 0, IRQ0 -> GSI 2, and IRQs 5,
   --  9, 10, 11 level / active high (flags 16#000D#).
   QEMU_Level_High : constant Unsigned_16 := 16#000D#;
   function Q35_MADT return Table is
      T : Table := New_MADT;
   begin
      Add_LAPIC (T, 0);
      Add_IO_APIC (T, 0);
      Add_Override (T, 0, 2, 0);
      Add_Override (T, 5, 5, QEMU_Level_High);
      Add_Override (T, 9, 9, QEMU_Level_High);
      Add_Override (T, 10, 10, QEMU_Level_High);
      Add_Override (T, 11, 11, QEMU_Level_High);
      return T;
   end Q35_MADT;

   function SCI_Route (F, M : Table) return SR.Resolution is
     (SR.Resolve_SCI (F.Bytes (1 .. F.Length), M.Bytes (1 .. M.Length)));

   function Refused (R : SR.Resolution; Why : SR.Refusal) return Boolean is
     (not R.Routed and then R.Why = Why);

   ---------------------------------------------------------------------------
   --  The ABI
   ---------------------------------------------------------------------------
   procedure Test_ABI is
      W : constant Unsigned_64 := Route_Word (3, Level, Active_Low);
   begin
      Check (CPU_Of (W) = 3 and then Trigger_Of (W) = Level and then Polarity_Of (W) = Active_Low
             and then Defined_Route (W), "route word round trip (level, low)");
      Check (Trigger_Of (Route_Word (0, Edge, Active_High)) = Edge
             and then Polarity_Of (Route_Word (0, Edge, Active_High)) = Active_High,
             "route word round trip (edge, high)");
      Check (not Defined_Route (16#800#), "undefined route bit refused");
      --  The owner form of ENABLE_IRQ (the acknowledgement): exactly the
      --  acknowledge bit, never a route, never mixed with one.
      Check (Is_Acknowledge_Route (Route_Acknowledge)
             and then not Defined_Route (Route_Acknowledge),
             "acknowledge word is the owner form, not a route");
      Check (not Is_Acknowledge_Route (Route_Acknowledge or Route_Level)
             and then not Defined_Route (Route_Acknowledge or Route_Level)
             and then not Is_Acknowledge_Route (Route_Word (0, Level, Active_Low)),
             "acknowledge mixed with route bits is neither");
      Check (not Is_Acknowledged (Outcome_Word (Route_Outcome'Last)),
             "refusal codes never carry the acknowledged flag");
      for O in Route_Outcome loop
         Check (Is_Outcome_Word (Outcome_Word (O)) and then To_Outcome (Outcome_Word (O)) = O,
                "outcome word round trip " & Route_Outcome'Image (O));
      end loop;
      Check (Outcome_Word (Routed) = 0, "Routed is 0");
      Check (Is_Acknowledged (Acknowledged_Word (0)) and then Count_Of (Acknowledged_Word (7)) = 7,
             "acknowledged word carries the count");
      Check (not Is_Acknowledged (15), "a refusal code is not an acknowledgement");
      Check (Next_Count (Delivery_Count'Last) = Delivery_Count'Last, "delivery count saturates");
      Check (Vector_Of (9) = 41 and then Input_Of (41) = 9, "GSI 9 is vector 41");
   end Test_ABI;

   ---------------------------------------------------------------------------
   --  The policy
   ---------------------------------------------------------------------------
   procedure Test_Policy is
      S : Line_State;
      Result : Route_Result;
      Action : Hardware_Action;
      Dispatch, Accepted : Boolean;
      A : constant Unsigned_64 := 11;
      B : constant Unsigned_64 := 12;
      C : constant Unsigned_64 := 13;
   begin
      --  A level line, one owner.
      Route (S, A, Level, Active_High, Result, Action);
      Check (Result = Routed and then Action = Program_Unmasked, "level route programs unmasked");
      Deliver (S, Action, Dispatch);
      Check (Action = Mask_Input and then Dispatch and then S.Held_Masked and then Is_Waiting (S, A),
             "level delivery masks and the owner waits");
      Deliver (S, Action, Dispatch);   --  a spurious repeat while masked
      Check (Action = Mask_Input and then S.Delivered = 2, "a second delivery keeps it masked");
      Acknowledge (S, B, Accepted, Action);
      Check (not Accepted and then Action = No_Change and then S.Held_Masked,
             "a non-owner's acknowledgement is refused");
      Acknowledge (S, A, Accepted, Action);
      Check (Accepted and then Action = Unmask_Input and then not S.Held_Masked,
             "the owner's acknowledgement unmasks");
      Acknowledge (S, A, Accepted, Action);
      Check (Accepted and then Action = No_Change, "acknowledging an open line changes nothing");

      --  A mode conflict.
      Route (S, B, Edge, Active_High, Result, Action);
      Check (Result = Mode_Conflict and then Action = No_Change and then not Is_Owner (S, B),
             "another trigger mode is a conflict");
      Route (S, B, Level, Active_Low, Result, Action);
      Check (Result = Mode_Conflict, "another polarity is a conflict");

      --  Shared: two owners; unmasked only when both acknowledged.
      Route (S, B, Level, Active_High, Result, Action);
      Check (Result = Routed and then Is_Owner (S, A) and then Is_Owner (S, B), "shared level line");
      Route (S, B, Level, Active_High, Result, Action);
      Check (Result = Routed, "routing an owner again is idempotent");
      Deliver (S, Action, Dispatch);
      Acknowledge (S, A, Accepted, Action);
      Check (Accepted and then Action = No_Change and then S.Held_Masked,
             "one of two acknowledgements keeps it masked");
      --  A third owner joining while masked does not unmask it.
      Route (S, C, Level, Active_High, Result, Action);
      Check (Result = Routed and then Action = Program_Masked and then not Is_Waiting (S, C),
             "an owner joining a held line programs it masked");
      Acknowledge (S, B, Accepted, Action);
      Check (Accepted and then Action = Unmask_Input, "the last waiter's acknowledgement unmasks");

      --  An owner leaving while waited on.
      Deliver (S, Action, Dispatch);
      Release (S, A, Action);
      Check (Action = No_Change and then S.Held_Masked, "others still waiting: stays masked");
      Release (S, B, Action);
      Check (Action = No_Change and then S.Held_Masked, "still one waiter");
      Acknowledge (S, C, Accepted, Action);
      Check (Accepted and then Action = Unmask_Input, "the remaining owner unmasks it");
      Deliver (S, Action, Dispatch);
      Release (S, C, Action);
      Check (Action = Mask_Input and then S.Held_Masked and then not Has_Owner (S),
             "an ownerless level line stays masked");
      Deliver (S, Action, Dispatch);
      Check (not Dispatch and then Action = Mask_Input, "nobody is told on an ownerless line");
      --  A new owner, even in another mode, opens it.
      Route (S, A, Edge, Active_High, Result, Action);
      Check (Result = Routed and then Action = Program_Unmasked and then not S.Held_Masked,
             "a new owner of an ownerless line reprograms it open");

      --  Edge: never held.
      Deliver (S, Action, Dispatch);
      Check (Action = No_Change and then Dispatch and then not S.Held_Masked
             and then not Is_Waiting (S, A), "edge delivery is not held");
      Acknowledge (S, A, Accepted, Action);
      Check (Accepted and then Action = No_Change, "edge acknowledgement changes nothing");
      Release (S, A, Action);
      Check (Action = No_Change and then not S.Held_Masked, "an ownerless edge line is left alone");

      --  The bounded owner set.
      declare
         T : Line_State;
      begin
         for I in 1 .. Maximum_Owners loop
            Route (T, Unsigned_64 (100 + I), Level, Active_Low, Result, Action);
         end loop;
         Check (Result = Routed, "Maximum_Owners owners fit");
         Route (T, 999, Level, Active_Low, Result, Action);
         Check (Result = Owners_Full and then Action = No_Change, "one more is Owners_Full");
      end;
   end Test_Policy;

   ---------------------------------------------------------------------------
   --  The SCI and ISA routes
   ---------------------------------------------------------------------------
   procedure Test_Routes is
      R : SR.Resolution;
      M : Table;
   begin
      --  q35: SCI_INT 9, overridden to GSI 9 level / active high.
      R := SCI_Route (FADT (9), Q35_MADT);
      Check (R.Routed and then R.Route.GSI = 9 and then R.Route.Overridden
             and then R.Route.Trigger = Level and then R.Route.Polarity = Active_High
             and then R.Vector = 41, "q35 SCI: GSI 9 level active high, vector 41");

      --  No override: GSI = SCI_INT, the SCI's default level / active low.
      M := New_MADT;
      Add_IO_APIC (M, 0);
      R := SCI_Route (FADT (9), M);
      Check (R.Routed and then R.Route.GSI = 9 and then not R.Route.Overridden
             and then R.Route.Trigger = Level and then R.Route.Polarity = Active_Low,
             "SCI without override: level active low");

      --  Conforming flags: the SCI's own default.
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 9, 0);
      R := SCI_Route (FADT (9), M);
      Check (R.Routed and then R.Route.Trigger = Level and then R.Route.Polarity = Active_Low,
             "SCI conforming flags: level active low");

      --  An override that moves the SCI to another GSI.
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 11, 16#000F#);
      R := SCI_Route (FADT (9), M);
      Check (R.Routed and then R.Route.GSI = 11 and then R.Vector = 43
             and then R.Route.Polarity = Active_Low, "SCI moved to GSI 11");

      --  ISA IRQ 1 (keyboard) on q35: identity, edge, high; IRQ 0 is moved.
      R := SR.Resolve_ISA (Q35_MADT.Bytes (1 .. Q35_MADT.Length), 1, SCI => False);
      Check (R.Routed and then R.Route.GSI = 1 and then R.Route.Trigger = Edge
             and then R.Route.Polarity = Active_High, "ISA IRQ 1 identity edge high");
      R := SR.Resolve_ISA (Q35_MADT.Bytes (1 .. Q35_MADT.Length), 2, SCI => False);
      Check (Refused (R, SR.GSI_Overridden_Away), "ISA IRQ 2's GSI belongs to IRQ 0");
      R := SR.Resolve_ISA (Q35_MADT.Bytes (1 .. Q35_MADT.Length), 0, SCI => False);
      Check (R.Routed and then R.Route.GSI = 2 and then R.Vector = 34, "ISA IRQ 0 is GSI 2");
      R := SR.Resolve_ISA (Q35_MADT.Bytes (1 .. Q35_MADT.Length), 12, SCI => False);
      Check (R.Routed and then R.Route.GSI = 12 and then R.Route.Trigger = Edge, "ISA IRQ 12 identity");
      --  A conforming ISA override is edge / active high.
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 1, 1, 0);
      R := SR.Resolve_ISA (M.Bytes (1 .. M.Length), 1, SCI => False);
      Check (R.Routed and then R.Route.Trigger = Edge and then R.Route.Polarity = Active_High,
             "ISA conforming override: edge active high");

      --  Refusals.
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 9, 2#10#);
      Check (Refused (SCI_Route (FADT (9), M), SR.Reserved_Override_Flags), "reserved polarity");
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 9, 2#1000#);
      Check (Refused (SCI_Route (FADT (9), M), SR.Reserved_Override_Flags), "reserved trigger");
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 9, QEMU_Level_High);
      Add_Override (M, 9, 10, QEMU_Level_High);
      Check (Refused (SCI_Route (FADT (9), M), SR.Ambiguous_Override), "two overrides for the SCI");
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 20, QEMU_Level_High);
      R := SCI_Route (FADT (9), M);
      Check (Refused (R, SR.Beyond_Legacy_Lines) and then R.Seen.GSI = 20,
             "SCI on GSI 20 is past the legacy lines");
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_IO_APIC (M, 8);
      Check (Refused (SCI_Route (FADT (9), M), SR.Other_IO_APIC), "a second I/O APIC serves GSI 9");
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_IO_APIC (M, 24);
      Check (SCI_Route (FADT (9), M).Routed, "a second I/O APIC above the lines is fine");
      M := New_MADT;
      Add_IO_APIC (M, 24);
      Add_IO_APIC (M, 0);
      Check (Refused (SCI_Route (FADT (9), M), SR.First_IO_APIC_Not_GSI_0),
             "the driven (first) I/O APIC does not start at GSI 0");
      M := New_MADT;
      Add_LAPIC (M, 0);
      Check (Refused (SCI_Route (FADT (9), M), SR.No_IO_APIC), "no I/O APIC");
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 0, QEMU_Level_High);
      Check (Refused (SCI_Route (FADT (9), M), SR.Timer_Input), "GSI 0 is the timer input");
      Check (Refused (SCI_Route (FADT (9, Flags => 2 ** SR.HW_Reduced_ACPI_Bit), Q35_MADT),
                      SR.Hardware_Reduced), "hardware-reduced: no SCI");
      Check (Refused (SCI_Route (FADT (0), Q35_MADT), SR.No_SCI_Line), "SCI_INT 0");
      Check (Refused (SCI_Route (FADT (300), Q35_MADT), SR.Beyond_Legacy_Lines), "SCI_INT 300");
      Check (Refused (SCI_Route (FADT (9, Length => 40), Q35_MADT), SR.No_FADT), "short FADT");
      --  A revision-1 FADT (no flags field) still has its SCI.
      Check (SCI_Route (FADT (9, Length => 116), Q35_MADT).Routed, "a 116-byte FADT has SCI_INT");
      Check (SCI_Route (FADT (9, Length => 100), Q35_MADT).Routed, "an FADT without flags has SCI_INT");
      declare
         Empty : constant Table := (others => <>);
      begin
         Check (Refused (SCI_Route (FADT (9), Empty), SR.No_MADT), "no MADT");
         Check (Refused (SCI_Route (Empty, Q35_MADT), SR.No_FADT), "no FADT");
      end;

      --  Malformed MADTs.
      M := New_MADT;
      Add_IO_APIC (M, 0, Length => 6);
      Check (Refused (SCI_Route (FADT (9), M), SR.Malformed_MADT), "short I/O APIC entry");
      M := New_MADT;
      Add_IO_APIC (M, 0);
      Add_Override (M, 9, 9, QEMU_Level_High, Bus => 1);
      Check (Refused (SCI_Route (FADT (9), M), SR.Malformed_MADT), "override on a non-ISA bus");
      M := Q35_MADT;
      M.Bytes (SR.MADT_Entries_Offset + 2) := 0;   --  first entry length 0
      Check (Refused (SCI_Route (FADT (9), M), SR.Malformed_MADT), "zero-length entry");
      M := Q35_MADT;
      M.Bytes (SR.MADT_Entries_Offset + 2) := 200;   --  past the table
      Check (Refused (SCI_Route (FADT (9), M), SR.Malformed_MADT), "entry past the table");
      M := Q35_MADT;
      Check (Refused (SR.Resolve_SCI (FADT (9).Bytes (1 .. 276), M.Bytes (1 .. M.Length - 1)),
                      SR.Malformed_MADT), "a MADT cut short of its Length");
      M := Q35_MADT;
      M.Length := M.Length + 1;   --  a trailing byte: half an entry header
      Put (M, SR.Length_Offset, Unsigned_64 (M.Length), 4);
      Check (Refused (SCI_Route (FADT (9), M), SR.Malformed_MADT), "a trailing half entry");
      M := Q35_MADT;
      Put (M, SR.Length_Offset, 16#0100_0000#, 4);
      Check (Refused (SCI_Route (FADT (9), M), SR.Too_Large), "a MADT stating 16 MiB");
   end Test_Routes;

   ---------------------------------------------------------------------------
   --  Decode_Flags, exhaustively over the four bits.
   ---------------------------------------------------------------------------
   procedure Test_Flags is
      D : SR.Flag_Decoding;
   begin
      for Flags in Unsigned_16 range 0 .. 15 loop
         for SCI in Boolean loop
            D := SR.Decode_Flags (Flags, SCI);
            declare
               P : constant Unsigned_16 := Flags and 3;
               T : constant Unsigned_16 := Shift_Right (Flags, 2) and 3;
            begin
               Check (D.Defined = (P /= 2 and then T /= 2), "flags defined" & Flags'Image);
               if D.Defined then
                  Check ((D.Polarity = Active_Low) = (P = 3 or else (SCI and then P = 0)),
                         "polarity" & Flags'Image & SCI'Image);
                  Check ((D.Trigger = Level) = (T = 3 or else (SCI and then T = 0)),
                         "trigger" & Flags'Image & SCI'Image);
               end if;
            end;
         end loop;
      end loop;
   end Test_Flags;

begin
   Test_ABI;
   Test_Policy;
   Test_Routes;
   Test_Flags;
   Put_Line ("interrupt-lines:" & Checks'Image & " checks," & Failures'Image & " failures");
   if Failures /= 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Main;
