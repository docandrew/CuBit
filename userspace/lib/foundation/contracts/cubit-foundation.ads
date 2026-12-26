------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Strongly-typed IPC, authority, and memory-loan contract primitives shared
--  by procmgr, services, drivers, canonical clients, and hosted audits
--  (FOUND-001.1).
--
--  @description
--  Eliminates raw hex authority tags, raw Unsigned_32 opcodes, and mismatched
--  client-vs-server Writable booleans. Every Foundation-backed protocol
--  declares one Operation_Contract table whose Loan_Access and Wipe_Loan
--  invariants are proved by SPARK and consumed directly by both server
--  dispatchers and canonical typed clients.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Foundation with
   Pure,
   SPARK_Mode => On
is
   --  Distinct strong scalar types enforcing domain boundaries at compile time.
   type Role_ID         is new Unsigned_64;
   type Authority_Badge is new Unsigned_64;
   type Operation_Label is new Unsigned_32;
   type Byte_Count      is new Unsigned_64;
   type Milliseconds    is new Unsigned_64;

   No_Role      : constant Role_ID         := 0;
   No_Badge     : constant Authority_Badge := 0;
   No_Operation : constant Operation_Label := 0;
   Zero_Bytes   : constant Byte_Count      := 0;
   Page_Bytes   : constant Byte_Count      := 4_096;

   --  Ordered authority tiers for role/badge admission checks.
   type Authority_Level is
     (Auth_Any,
      Auth_Observer,
      Auth_Client,
      Auth_Admin,
      Auth_Builder,
      Auth_Login_Helper,
      Auth_Policy,
      Auth_System_TCB);

   --  Shared client/server memory-loan contract.
   --  Both client Call_Lending and server Map_Offered read Contract (Op).Loan
   --  so Read_Only vs Read_Write mismatches become compile-time impossible.
   type Loan_Access is (None, Read_Only, Read_Write);

   type Operation_Contract is record
      Label          : Operation_Label := No_Operation;
      Required_Auth  : Authority_Level := Auth_Any;
      Loan           : Loan_Access     := None;
      Min_Loan_Bytes : Byte_Count      := Zero_Bytes;
      Wipe_Loan      : Boolean         := False;
   end record;

   --  Pure SPARK invariant every Operation_Contract entry must satisfy:
   --    * Label is non-zero;
   --    * Loan = None implies zero minimum loan size and no server-side wipe;
   --    * Wipe_Loan = True requires Loan = Read_Write (server cannot zeroize a
   --      read-only mapping).
   function Contract_Valid (Item : Operation_Contract) return Boolean is
     (Item.Label /= No_Operation
      and then (if Item.Loan = None then
                   Item.Min_Loan_Bytes = Zero_Bytes and then not Item.Wipe_Loan)
      and then (if Item.Wipe_Loan then Item.Loan = Read_Write));

   function Needs_Loan (Mode : Loan_Access) return Boolean is
     (Mode /= None);

   function Loan_Writable (Mode : Loan_Access) return Boolean is
     (Mode = Read_Write);

   function Raw_Role (R : Role_ID) return Unsigned_64 is
     (Unsigned_64 (R));

   function Raw_Badge (B : Authority_Badge) return Unsigned_64 is
     (Unsigned_64 (B));

   function Raw_Label (L : Operation_Label) return Unsigned_32 is
     (Unsigned_32 (L));

   --  Explicit opt-in for stateless services, drivers, and headless apps with
   --  no hardware or secret teardown required on Stop.
   procedure Stateless_Exit is null;

end CuBit.Foundation;
