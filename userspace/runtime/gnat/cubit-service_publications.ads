------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Service-owned publications, offered and mapped
--  (CuBit.Service_Publication_Catalog says what they are and how).
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.Handles;
with CuBit.Service_Publication_Catalog;

package CuBit.Service_Publications is
   package Catalog renames CuBit.Service_Publication_Catalog;
   subtype Service_Publication is Catalog.Service_Publication;
   Display_Timing : constant Service_Publication := Catalog.Display_Timing;

   --  The owner's side: offer the page at Page (page-aligned, the owner's
   --  for its lifetime) to procmgr through Process_Manager.
   procedure Offer
     (P : Service_Publication; Process_Manager : CuBit.Handles.Endpoint; Page : System.Address;
      Accepted : out Boolean);

   --  A reader's side: the page mapped read-only, or Null_Address when this
   --  program was not given it. Mapped once; later calls return the same.
   function Address (P : Service_Publication) return System.Address;
end CuBit.Service_Publications;
