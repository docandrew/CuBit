with Intel_GPU_ADLN_Devices;
with Interfaces; use Interfaces;
with Intel_GPU_PCI_Interrupts;
package body Intel_GPU_PCI_IRQ_Disable is
   use Intel_GPU_PCI_Power;
   Value : Phase := Fresh;
   Mismatch, Volatile : Byte_Diff := (others => <>);
   function State return Phase is (Value);
   function Last_Mismatch return Byte_Diff is (Mismatch);
   function Last_Volatile return Byte_Diff is (Volatile);
   function Admitted (Data : Configuration) return Boolean is
     (Intel_GPU_ADLN_Devices.Supported
        (Unsigned_16 (Data (0)) or Shift_Left (Unsigned_16 (Data (1)), 8),
         Unsigned_16 (Data (2)) or Shift_Left (Unsigned_16 (Data (3)), 8))
      and then Decode (Data) = D0);
   -- Bits that must stay invariant across snapshots (except our planned word
   -- writes): the Type-0 standard PCI header (0x00..0x3F, excluding volatile
   -- Status bits while preserving Cap-List bit 4), every capability chain
   -- header (ID, Next), PM (excluding volatile PMCSR.PME_Status bit 15), MSI
   -- (excluding hardware-volatile Pending Bits), and MSI-X. Unrelated
   -- capabilities (e.g. PCIe Device Status / Transactions Pending) and vendor-
   -- specific registers outside 0x00..0x3F may change under live hardware
   -- activity without invalidating IRQ disable.
   function Invariant_Mask (Data : Configuration) return Configuration is
      Mask : Configuration := [others => 0];
      Pointer : Natural := Natural (Data (16#34#));
      Seen : array (Configuration'Range) of Boolean := [others => False];
      procedure Keep_Range (First, Last : Natural) is
      begin
         for Offset in First .. Natural'Min (Last, Configuration'Last) loop
            Mask (Offset) := 16#FF#;
         end loop;
      end Keep_Range;
   begin
      Keep_Range (0, 5);
      Mask (6) := 16#10#;
      Mask (7) := 16#00#;
      Keep_Range (8, 16#3F#);
      if (Data (6) and 16#10#) = 0 then
         return Mask;
      end if;
      for Step in 1 .. 48 loop
         exit when Pointer = 0;
         exit when Pointer < 16#40# or else Pointer > 16#FC# or else
           Pointer mod 4 /= 0 or else Seen (Pointer);
         Seen (Pointer) := True;
         Mask (Pointer) := 16#FF#;
         Mask (Pointer + 1) := 16#FF#;
         case Data (Pointer) is
            when 1 =>
               -- Power Management: PMC + PMCSR (mask out RW1C PME_Status bit 15).
               Keep_Range (Pointer + 2, Pointer + 7);
               if Pointer + 5 <= Configuration'Last then
                  Mask (Pointer + 5) := 16#7F#;
               end if;
            when 5 =>
               -- MSI: control, address, data, and (if PVM) software Mask Bits;
               -- leave hardware-volatile Pending Bits unmasked.
               declare
                  Is_64 : constant Boolean := (Data (Pointer + 2) and 16#80#) /= 0;
                  Has_PVM : constant Boolean := (Data (Pointer + 3) and 1) /= 0;
               begin
                  Keep_Range (Pointer + 2, Pointer + (if Is_64 then 13 else 9));
                  if Has_PVM then
                     if Is_64 then
                        Keep_Range (Pointer + 16, Pointer + 19);
                     else
                        Keep_Range (Pointer + 12, Pointer + 15);
                     end if;
                  end if;
               end;
            when 16#11# =>
               -- MSI-X: control, Table Offset/BIR, PBA Offset/BIR.
               Keep_Range (Pointer + 2, Pointer + 11);
            when others =>
               null;
         end case;
         Pointer := Natural (Data (Pointer + 1));
      end loop;
      return Mask;
   end Invariant_Mask;
   function Matches (Mask, Expected, Actual : Configuration) return Boolean is
   begin
      for I in Configuration'Range loop
         if (Expected (I) and Mask (I)) /= (Actual (I) and Mask (I)) then
            Mismatch := (Observed => True, Offset => I,
                         Expected => Expected (I), Actual => Actual (I));
            return False;
         elsif not Volatile.Observed and then Expected (I) /= Actual (I) then
            Volatile := (Observed => True, Offset => I,
                         Expected => Expected (I), Actual => Actual (I));
         end if;
      end loop;
      return True;
   end Matches;
   procedure Execute (Owner_Ready : Boolean; Status : out Result) is
      use Intel_GPU_PCI_Interrupts;
      Expected, Actual, Mask : Configuration;
      Plan : Disable_Plan;
      IRQ : Snapshot;
      OK : Boolean;
   begin
      Status := Rejected;
      if Value /= Fresh or else not Owner_Ready then return; end if;
      Mismatch := (others => <>);
      Volatile := (others => <>);
      Value := Consumed_No_Writes;
      Read_Config (Expected, OK);
      if not OK then Status := Read_Failed; return; end if;
      if not Admitted (Expected) then Status := Invalid_Device; return; end if;
      Plan := Plan_Disable (Expected);
      if not Valid (Plan) then Status := Invalid_Plan; return; end if;
      Mask := Invariant_Mask (Expected);
      for I in 1 .. Count (Plan) loop
         Read_Config (Actual, OK);
         if not OK then Status := Read_Failed; return; end if;
         if not Matches (Mask, Expected, Actual) or else not Admitted (Actual) then
            Status := Configuration_Changed; return;
         end if;
         -- Mark uncertainty BEFORE calling a writer: failure can be reported
         -- after the PCI device accepted the transaction.
         Value := Uncertain;
         Write_Word (Offset (Plan, I), After (Plan, I), OK);
         if not OK then Status := Write_Failed; return; end if;
         Expected (Offset (Plan, I)) := Unsigned_8 (After (Plan, I) and 255);
         Expected (Offset (Plan, I) + 1) := Unsigned_8 (Shift_Right (After (Plan, I), 8));
      end loop;
      Read_Config (Actual, OK);
      if not OK then Status := Read_Failed; return; end if;
      if not Matches (Mask, Expected, Actual) or else not Admitted (Actual) then
         Status := Verification_Failed; return;
      end if;
      IRQ := Intel_GPU_PCI_Interrupts.Decode (Actual);
      if not IRQ.Valid or else not IRQ.INTx_Disabled or else IRQ.MSI_Enabled or else
        IRQ.MSIX_Enabled or else (IRQ.MSIX_Present and not IRQ.MSIX_Masked)
      then Status := Verification_Failed; return; end if;
      Value := PCI_Disabled;
      Status := Complete;
   end Execute;
   procedure Reset is
   begin
      Value := Fresh;
      Mismatch := (others => <>);
      Volatile := (others => <>);
   end Reset;
end Intel_GPU_PCI_IRQ_Disable;
