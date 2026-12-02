------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Bootstrap_Client;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Launch_Arguments;
with CuBit.Messages;
with CuBit.Outlet_Rings;
with Interfaces; use Interfaces;

package body CuBit.Service_Publications is
   use Catalog;
   package MO renames CuBit.Handles.Memory_Objects;
   package HIPC renames CuBit.Handles.IPC;
   use type CuBit.Launch_Arguments.Validation;
   use type MO.ABI.Outcome;

   OFFER_DEADLINE_MS : constant := 1_000;

   --  Root memory objects wrapped for offered publications (kept for the
   --  service's lifetime so children's read-only copies remain backed).
   Offered_Mem : array (Service_Publication) of MO.Memory := [others => MO.No_Memory];

   procedure Offer
     (P : Service_Publication; Process_Manager : CuBit.Handles.Endpoint; Page : System.Address;
      Accepted : out Boolean)
   is
      Read_Grant : constant CuBit.Handles.Rights :=
        (Read => True, Grant => True, others => False);
      Mem : MO.Memory := MO.No_Memory;
      Request : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Call_Res : HIPC.Call_Result;
      Ignore : Boolean;
   begin
      Accepted := False;
      if MO.Wrap_Owned
           (MO.Own_Process, Page, Unsigned_64 (Pages (P)), False, Mem, Grant => True) /= MO.ABI.Done
        or else not MO.Valid (Mem)
      then
         return;
      end if;
      Request.tag := (label => Offer_Operation, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Request.words (0) := Unsigned_64 (Code (P));
      Request.words (1) := 0;
      Call_Res := HIPC.Call_With
        (Process_Manager, Request, CuBit.Messages.Deadline_After (OFFER_DEADLINE_MS),
         [1 => HIPC.Copied (MO.Copy (Mem, Read_Grant))], Capacity => 0);
      Accepted := Call_Res.Tag.label = Offer_Accepted;
      if Accepted then
         if MO.Valid (Offered_Mem (P)) then
            Ignore := MO.Close (Offered_Mem (P));
         end if;
         Offered_Mem (P) := Mem;
      else
         Ignore := MO.Close (Mem);
      end if;
      pragma Unreferenced (Ignore);
   end Offer;

   --  Mapped pages, by publication (Null_Address: not yet, or not given).
   Mapped : array (Service_Publication) of System.Address := [others => System.Null_Address];
   Looked : array (Service_Publication) of Boolean := [others => False];

   function Address (P : Service_Publication) return System.Address is
      package LA renames CuBit.Launch_Arguments;
      package PR renames CuBit.Outlet_Rings;
      Launch_Length : Unsigned_64
      with Import, Convention => C, External_Name => "__cubit_launch_arguments_length";
      Mapped_Address : Unsigned_64
      with Import, Convention => C, External_Name => "__cubit_launch_block_address";
   begin
      if Looked (P) then
         return Mapped (P);
      end if;
      Looked (P) := True;
      if Launch_Length not in LA.Header_Bytes .. LA.Maximum_Block_Bytes
        or else Mapped_Address = 0
      then
         return System.Null_Address;
      end if;
      declare
         Item : constant LA.Block (1 .. Natural (Launch_Length))
         with Import, Address => System'To_Address (Mapped_Address);
         Table : PR.Table;
         Present, Valid : Boolean := False;
         Length : PR.Table_Length;
      begin
         if LA.Validate (Item) /= LA.Valid then
            return System.Null_Address;
         end if;
         declare
            --  After the strings: the ring table, which lists the memory
            --  handles procmgr installed for this program.
            First : constant Positive := LA.Strings_Last (Item) + 1;
            Trailer : PR.Bytes (1 .. Item'Last - First + 1);
         begin
            for K in Trailer'Range loop
               Trailer (K) := Item (First + K - 1);
            end loop;
            PR.Measure (Trailer, Present, Length);
            if Present then
               PR.Decode (Trailer (1 .. Length), Table, Valid);
            end if;
         end;
         if not Valid then
            return System.Null_Address;
         end if;
         for E of Table.Entries (1 .. Table.Count) loop
            if E.Outlet = Ring_Index (P) then
               declare
                  Resolved : constant Unsigned_64 :=
                    CuBit.Bootstrap_Client.Resolved_Handle (E.Grant);
                  Mem : constant MO.Memory :=
                    MO.From_Word (if Resolved /= 0 then Resolved else E.Grant);
                  Where : System.Address := System.Null_Address;
               begin
                  if MO.Valid (Mem)
                    and then MO.Page_Count_Of (Mem) >= Unsigned_64 (Pages (P))
                    and then MO.Map (Mem, Writable => False, Address => Where) = MO.ABI.Done
                  then
                     Mapped (P) := Where;
                  end if;
               end;
            end if;
         end loop;
      end;
      return Mapped (P);
   end Address;
end CuBit.Service_Publications;
