------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The service-owned publications offered to procmgr
--  (CuBit.Service_Publication_Catalog): who offered each, and the read-only
--  CAP_MEMORY handle procmgr copies for every program that asks.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages;
with CuBit.Service_Publication_Catalog;

package Publication_Offers is
   package Catalog renames CuBit.Service_Publication_Catalog;
   package MO renames CuBit.Handles.Memory_Objects;

   type Offer_Result is (Accepted, Not_The_Owner, Unknown_Publication, Not_Acquired);

   --  Owner offers its read-only+grant CAP_MEMORY handle of publication Code;
   --  Identity is the identity procmgr launched Owner under.
   --  On Accepted, Publication_Offers takes ownership of Mem; otherwise the
   --  caller must close Mem (or Offer closes it: Offer always consumes Mem).
   procedure Offer
     (Code : Unsigned_32; Mem : in out MO.Memory; Owner : CuBit.Messages.Process_ID;
      Identity : String; Result : out Offer_Result);

   --  The held read-only CAP_MEMORY handle for P (borrowed; caller copies it
   --  with Read_Only for the child), or No_Memory when not offered.
   function Memory_Of (P : Catalog.Service_Publication) return MO.Memory;

   --  Process ended: whatever it had offered is withdrawn.
   procedure Owner_Ended (Process : CuBit.Messages.Process_ID);

   function Offered (P : Catalog.Service_Publication) return Boolean;
end Publication_Offers;
