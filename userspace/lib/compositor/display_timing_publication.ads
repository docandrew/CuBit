------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Display timing, published by Desktop (LAT-002, WEB-006): per display,
--  the last refresh latch, the refresh period, and how long before a latch
--  Desktop starts composing for it. A renderer in another process (the
--  browser's Compositor) reads it to finish its frame just before Desktop
--  composes, instead of on a timer grid of its own: on demand, aligned to
--  the real latch.
--
--  @description
--  One page, written only by Desktop and mapped read-only into readers.
--  Each display's slot is a sequence lock: Desktop makes the sequence odd,
--  writes the sample, makes it even again; a reader takes a sample only
--  when the sequence was even and unchanged around its reads. Every word
--  is atomic, so neither side ever sees a torn word.
--
--  Fire_At is Compositor_Pacing.Compose_At applied for the reader: start
--  at the next latch minus the reader's own frame cost, Desktop's lead and
--  the margin, or at once when the grid is unknown, stale or already too
--  close (proved there, level 2). The page layout is the protocol: Magic
--  changes with it.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with Compositor_Pacing;

package Display_Timing_Publication with SPARK_Mode is
   subtype Time_Us is Unsigned_64;

   --  "CDTIME" and the layout's version (1).
   Magic : constant Unsigned_64 := 16#4344_5449_4D45_0001#;
   --  As Desktop's outputs (Compositor_Latency.Maximum_Outputs).
   Maximum_Displays : constant := 2;
   type Display_Index is range 0 .. Maximum_Displays - 1;
   --  Desktop's lead before a latch is its frame cost plus its margin.
   Maximum_Lead_Us : constant := Compositor_Pacing.Maximum_Cost_Us + Compositor_Pacing.Margin_Us;
   --  A page; what readers map.
   Page_Bytes : constant := 4_096;

   type Sample is record
      Latch_Us : Time_Us := 0;    --  the last latch; 0: none yet
      Period_Us : Time_Us := 0;   --  the refresh period; 0: none known
      Lead_Us : Time_Us := 0;     --  Desktop composes this long before a latch
   end record;
   No_Sample : constant Sample := (others => 0);

   function Valid (S : Sample) return Boolean is
     (S.Period_Us <= Compositor_Pacing.Maximum_Period_Us and then S.Lead_Us <= Maximum_Lead_Us);

   --  When a renderer whose frames cost Cost_Us should start one that is
   --  pending at Now, so Desktop has it for the next latch.
   function Fire_At (S : Sample; Now, Cost_Us : Time_Us) return Time_Us
     with Pre => Valid (S),
          Post => Fire_At'Result >= Now;

   type Word is new Unsigned_64 with Atomic;
   type Slot is record
      Sequence : Word := 0;
      Latch_Us, Period_Us, Lead_Us : Word := 0;
   end record;
   type Slot_Array is array (Display_Index) of Slot;
   type Page is record
      Header : Word := 0;
      Slots : Slot_Array;
   end record with Volatile;
   pragma Compile_Time_Error (Page'Size / 8 > Page_Bytes, "the publication must fit one page");

   --  Desktop's side.
   procedure Initialize (P : in out Page) with SPARK_Mode => Off;
   procedure Publish (P : in out Page; Display : Display_Index; Value : Sample)
     with SPARK_Mode => Off, Pre => Valid (Value);

   --  A reader's: the display's last sample, if the page is Desktop's and a
   --  consistent sample was there within Attempts tries (Desktop writes a
   --  sample in a few stores, so a reader rarely retries).
   Attempts : constant := 8;
   procedure Read (P : Page; Display : Display_Index; Value : out Sample; Found : out Boolean)
     with SPARK_Mode => Off, Post => (if Found then Valid (Value));
end Display_Timing_Publication;
