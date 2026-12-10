------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CuBit.Process_Results - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Bootstrap_Client;
with CuBit.Handles.Memory_Objects;
with CuBit.Launch_Arguments;
with CuBit.Messages;
with CuBit.Outlet_Rings;
with CuBit.Process_Result_Buffers;

package body CuBit.Process_Results is
   package LA renames CuBit.Launch_Arguments;
   package MO renames CuBit.Handles.Memory_Objects;
   package PR renames CuBit.Outlet_Rings;
   package RB renames CuBit.Process_Result_Buffers;
   use type LA.Validation;
   use type MO.ABI.Outcome;
   use type System.Address;

   Mapped_Page : System.Address := System.Null_Address;
   Looked_Up   : Boolean := False;

   function Result_Page_Address return System.Address;

   function Result_Page_Address return System.Address is
      Launch_Length : Unsigned_64
      with Import, Convention => C, External_Name => "__cubit_launch_arguments_length";
      Mapped_Address : Unsigned_64
      with Import, Convention => C, External_Name => "__cubit_launch_block_address";
   begin
      if Looked_Up then
         return Mapped_Page;
      end if;
      Looked_Up := True;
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
            if E.Outlet = RB.Ring_Index then
               declare
                  Resolved : constant Unsigned_64 :=
                    CuBit.Bootstrap_Client.Resolved_Handle (E.Grant);
                  Mem : constant MO.Memory :=
                    MO.From_Word (if Resolved /= 0 then Resolved else E.Grant);
                  Where : System.Address := System.Null_Address;
               begin
                  if MO.Valid (Mem)
                    and then MO.Page_Count_Of (Mem) >= 1
                    and then MO.Map (Mem, Writable => True, Address => Where) = MO.ABI.Done
                  then
                     Mapped_Page := Where;
                  end if;
               end;
               exit;
            end if;
         end loop;
      end;
      return Mapped_Page;
   end Result_Page_Address;

   procedure Publish
     (Expected  : CuBit.Result_Signatures.Identity;
      Canonical : String;
      Published : out Boolean)
   is
      Where : constant System.Address := Result_Page_Address;
   begin
      Published := False;
      if Where = System.Null_Address then
         return;
      end if;
      declare
         Page : RB.Page_Array with Import, Volatile, Address => Where;
         Local : RB.Page_Array;
      begin
         RB.Initialize (Local);
         RB.Write_Value (Local, Expected, Canonical, Published);
         if Published then
            --  Copy payload and header into the shared page; write state last.
            for I in RB.Page_Index loop
               if I not in RB.State_Offset + 1 .. RB.State_Offset + 4 then
                  Page (I) := Local (I);
               end if;
            end loop;
            for I in RB.State_Offset + 1 .. RB.State_Offset + 4 loop
               Page (I) := Local (I);
            end loop;
         end if;
      end;
   end Publish;

   procedure Exit_Success is
      Ignore : Unsigned_64;
   begin
      loop
         Ignore := CuBit.Messages.syscall (CuBit.Messages.SYSCALL_EXIT, 0);
      end loop;
   end Exit_Success;

end CuBit.Process_Results;
