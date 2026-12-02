------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Service-owned publications (the catalog; CuBit.Service_Publications
--  maps and offers them): a read-only page a service writes (Desktop's
--  display timing) mapped into the programs whose manifests ask for it, as
--  the kernel's publications are (KERN-002, CuBit.Publication_Grants).
--
--  @description
--  A manifest asks for one by name, as for a kernel publication:
--  (Request.Publication "display-timing"). The manifest tool writes the
--  same request kind with this catalog's code (Code_Base and up), and the
--  startup entry is a Publication.
--
--  The owner is fixed here, per publication (Owner): only that program may
--  offer it. At its start it offers the page to procmgr (Offer: a
--  forwardable, read-only grant over its Process_Manager endpoint and an
--  Offer_Operation call). procmgr keeps the offer, and at each launch whose
--  manifest asks for the publication derives a read-only grant of it for
--  the child (procmgr's grant namespace, as for lent rings) and lists it in
--  the child's launch block ring table (CuBit.Outlet_Rings) under index
--  Ring_Index, the startup entry Granted. A child launched before the offer,
--  or after its owner ended, gets the entry Absent: the publication is
--  then simply not there (declare it optional).
--
--  The child maps it on first use (Address): acquire the derived grant,
--  read only, naming procmgr (the ring table's owner). Never written by the
--  child; the owner alone writes the page, and its layout is the
--  publication's own (Display_Timing_Publication for Display_Timing).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Service_Publication_Catalog with Pure, SPARK_Mode is
   type Service_Publication is (Display_Timing);

   --  Request codes (a Publication request's Param0): kernel publications
   --  take 1 .. (CuBit.Publication_Grants.Code), service-owned ones these.
   Code_Base : constant Unsigned_32 := 16#100#;
   function Code (P : Service_Publication) return Unsigned_32 is
     (Code_Base + Unsigned_32 (Service_Publication'Pos (P)));
   function Known (Code : Unsigned_32) return Boolean is
     (Code in Code_Base .. Code_Base + Unsigned_32 (Service_Publication'Pos (Service_Publication'Last)));
   function Publication_Of (Code : Unsigned_32) return Service_Publication is
     (Service_Publication'Val (Code - Code_Base))
   with Pre => Known (Code);

   --  The manifest's name, the owner's identity and the page count.
   Display_Timing_Name : constant String := "display-timing";
   function Name (P : Service_Publication) return String is
     (case P is when Display_Timing => Display_Timing_Name);
   function Owner (P : Service_Publication) return String is
     (case P is when Display_Timing => "com.cubit.desktop");
   function Pages (P : Service_Publication) return Positive is
     (case P is when Display_Timing => 1);

   --  The child's ring table index of each (above any connector's).
   First_Ring_Index : constant := 16#F0#;
   function Ring_Index (P : Service_Publication) return Natural is
     (First_Ring_Index + Service_Publication'Pos (P));
   function Is_Publication_Index (Index : Natural) return Boolean is
     (Index in First_Ring_Index .. First_Ring_Index + Service_Publication'Pos (Service_Publication'Last));
   function Publication_At (Index : Natural) return Service_Publication is
     (Service_Publication'Val (Index - First_Ring_Index))
   with Pre => Is_Publication_Index (Index);

   --  procmgr's operation: words (0) = Code, words (1) = the owner's
   --  forwardable read-only grant (CuBit.Grant_References wire form) of
   --  Pages pages. Answered Offer_Accepted, or Offer_Refused (not the
   --  owner, an unknown code, a grant procmgr cannot acquire).
   Offer_Operation : constant := 16#0121#;
   Offer_Accepted : constant := 16#F000#;
   Offer_Refused : constant := 16#F001#;

end CuBit.Service_Publication_Catalog;
