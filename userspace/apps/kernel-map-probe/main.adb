with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Console_Route;
with CuBit.Handles;
with CuBit.Handles.Control;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Owned_Reservations;

--  Kernel-map probe (KERN-014, docs/kernel-memory-map.md): writes a marker
--  into its own heap page, prints it, and asks a probe kernel
--  (KERN014_PROBE=1) to read that word through the kernel's linear map, as
--  a kernel read bug or a speculative gadget would. The headless test
--  kernel-map-probe compares the two: before KERN-014 unmaps process
--  memory the kernel reads the marker ("readable"); after, the read faults
--  ("unmapped").
procedure Main is
   use ASCII;
   Marker : constant Unsigned_64 := 16#4B45_524E_3031_3421#;
   --  Volatile: the marker must be in memory before the kernel looks.
   type Word_Array is array (Natural range <>) of Unsigned_64
     with Volatile_Components;
   type Word_Access is access Word_Array;
   --  Several pages, so the probed word is well inside one of them.
   Buffer : constant Word_Access := new Word_Array (0 .. 4 * 512 - 1);
   Probed : constant Natural := 2 * 512 + 8;

   function Hex (Value : Unsigned_64) return String is
      Digit_Text : constant String := "0123456789abcdef";
      Result : String (1 .. 16);
      V : Unsigned_64 := Value;
   begin
      for I in reverse Result'Range loop
         Result (I) := Digit_Text (Natural (V and 15) + 1);
         V := Shift_Right (V, 4);
      end loop;
      return Result;
   end Hex;
   procedure Request (Text : String) renames CuBit.Handles.Control.Probe_Request;

   --  KERN-014 slice 2: the kernel stores into this process's memory
   --  through its own mapping; the hardware decides. Into a writable page
   --  (stored), a page made read-only (refused, unchanged), a reserved page
   --  with no frame (refused), the kernel half (refused before any access).
   --  The last two faults are recovered, and counted.
   procedure Kernel_Stores is
      package Owned renames CuBit.Owned_Reservations;
      Page    : constant Unsigned_64 := Owned.Page_Bytes;
      Written : constant Unsigned_64 := 16#5752_4954_5445_4E21#;
      Base    : constant Unsigned_64 := Owned.Reserve (2 * Page);
      Word : Unsigned_64 with Import, Volatile, Address => To_Address (Integer_Address (Base));
   begin
      if Base = 0 or else not Owned.Change (Base, Page, Owned.Commit) then
         debugPrint ("kernel-map-probe: FAIL owned memory" & LF);
         return;
      end if;
      Word := 0;
      Request ("KERN014-PROBE-WRITE " & Hex (Base));
      debugPrint ("kernel-map-probe: writable page " &
                  (if Word = Written then "holds the store" else "FAIL lacks the store") & LF);
      Word := 0;
      if not Owned.Change (Base, Page, Owned.Make_Read_Only) then
         debugPrint ("kernel-map-probe: FAIL read-only" & LF);
         return;
      end if;
      Request ("KERN014-PROBE-WRITE " & Hex (Base));
      debugPrint ("kernel-map-probe: read-only page " &
                  (if Word = 0 then "unchanged" else "FAIL changed") & LF);
      Request ("KERN014-PROBE-WRITE " & Hex (Base + Page));
      Request ("KERN014-PROBE-WRITE " & Hex (16#FFFF_8000_0010_0000#));
      Request ("KERN014-PROBE-FAULTS");
   end Kernel_Stores;

   --  Verify IPC rev 2 Memory Object backing frames are also unmapped from the
   --  kernel's linear direct-map (Process_Pool, not kernel buddy lists).
   procedure Probe_Memory_Object is
      package MO renames CuBit.Handles.Memory_Objects;
      use type MO.ABI.Outcome;
      Obj_Marker : constant Unsigned_64 := 16#4D45_4D4F_424A_3031#;
      Self : constant CuBit.Handles.Process := MO.Own_Process;
      Obj  : MO.Memory := MO.No_Memory;
      Base : System.Address := Null_Address;
      Ignore_Close : Boolean;
      Ignore_Unmap : MO.ABI.Outcome;
   begin
      if MO.Create (Self, Pages => 2, Writable => True, Item => Obj) /= MO.ABI.Done then
         debugPrint ("kernel-map-probe: FAIL memory-object create" & LF);
         return;
      end if;
      if MO.Map (Obj, Writable => True, Address => Base) /= MO.ABI.Done
        or else Base = Null_Address
      then
         debugPrint ("kernel-map-probe: FAIL memory-object map" & LF);
         Ignore_Close := MO.Close (Obj);
         return;
      end if;
      declare
         Word : Unsigned_64 with Import, Volatile, Address => Base + 64;
      begin
         Word := Obj_Marker;
         debugPrint ("kernel-map-probe: memory-object marker 0x" & Hex (Obj_Marker) & LF);
         Request ("KERN014-PROBE-READ " & Hex (Unsigned_64 (To_Integer (Word'Address))));
         if Word /= Obj_Marker then
            debugPrint ("kernel-map-probe: FAIL memory-object marker changed" & LF);
         end if;
      end;
      Ignore_Unmap := MO.Unmap (Obj);
      Ignore_Close := MO.Close (Obj);
   end Probe_Memory_Object;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Buffer.all := (others => 0);
   Buffer (Probed) := Marker;
   debugPrint ("kernel-map-probe: marker 0x" & Hex (Marker) & LF);
   --  Straight to the kernel's console write, not debugPrint: a console
   --  sink would forward the text, and the kernel would read the
   --  forwarder's memory at this address.
   Request ("KERN014-PROBE-READ " & Hex (Unsigned_64 (To_Integer (Buffer (Probed)'Address))));
   if Buffer (Probed) /= Marker then
      debugPrint ("kernel-map-probe: FAIL marker changed" & LF);
   end if;
   Probe_Memory_Object;
   Kernel_Stores;
   debugPrint ("kernel-map-probe: done" & LF);
end Main;
