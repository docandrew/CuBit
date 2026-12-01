-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Memory-object windows (IPC revision 2, S3a path 2; S3A-PATH2.md revision
-- c): where a mapping lies in its holder's address space, and how many
-- page-table pages its install may need, in SPARK.
--
-- @description
-- Mappings take runs of 16 MiB windows (Grant_Windows) in their own range
-- of the received region, [72 TiB, 72 TiB + 256 GiB), apart from grants'
-- [64 TiB, 64 TiB + 256 GiB). A window is 16 MiB aligned, so each run of
-- 512 pages from a mapping's base is exactly one P1 table that only that
-- mapping uses (the install's chunk), and the range is 512 GiB aligned and
-- inside one P3's span.
--
-- Need is the exact number of page-table pages an install of Pages pages
-- at Base may have to allocate when none exists yet: one P1 per chunk, one
-- P2 per 1 GiB region touched, one P3 per 512 GiB region touched, plus the
-- mapping's roster page. Map reserves it before installing (S3A-PATH2.md
-- 3.1, review F4).
--
-- Proved (gnatprove level 2, tests/memory-objects): the addresses lie in
-- the range and are window aligned; Need counts at least a P1 per chunk,
-- a P2, a P3 and the roster. Tested hosted: Need equals a page-by-page
-- enumeration of the regions, over run sizes and windows (never short).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Grant_Windows;

package Memory_Object_Windows with SPARK_Mode, Pure is

    Page_Bytes   : constant := 4096;
    Window_Pages : constant := 4096;
    Window_Bytes : constant := Window_Pages * Page_Bytes;

    -- The x86-64 table spans: a P1 maps 2 MiB, a P2 1 GiB, a P3 512 GiB.
    P1_Pages : constant := 512;
    P1_Span  : constant := P1_Pages * Page_Bytes;
    P2_Span  : constant := 512 * P1_Span;
    P3_Span  : constant := 512 * P2_Span;

    -- The range: [72 TiB, 72 TiB + 256 GiB).
    Range_First : constant Unsigned_64 := 16#0000_4800_0000_0000#;
    Range_Bytes : constant Unsigned_64 := Grant_Windows.Window_Count * Window_Bytes;
    Range_Limit : constant Unsigned_64 := Range_First + Range_Bytes;

    pragma Compile_Time_Error (Range_First mod P3_Span /= 0, "the range is P3 aligned");
    pragma Compile_Time_Error (Range_Bytes > P3_Span, "the range is inside one P3 span");
    pragma Compile_Time_Error (Window_Bytes mod P1_Span /= 0, "windows are P1 aligned");

    -- The largest mapping (Memory_Objects.Maximum_Pages).
    Maximum_Pages : constant := 512 * 512;
    subtype Page_Count is Positive range 1 .. Maximum_Pages;

    -- The windows a mapping of Pages pages takes.
    function Windows_For (Pages : Page_Count) return Grant_Windows.Run_Length is
      ((Pages + Window_Pages - 1) / Window_Pages)
    with Post => Windows_For'Result * Window_Pages >= Pages;

    function Window_Address (W : Grant_Windows.Window) return Unsigned_64 is
      (Range_First + Unsigned_64 (W) * Window_Bytes)
    with Post => Window_Address'Result >= Range_First
                 and then Window_Address'Result <= Range_Limit - Window_Bytes
                 and then Window_Address'Result mod Window_Bytes = 0;

    -- A run of Pages pages from window First fits the range.
    function Fits (First : Grant_Windows.Window; Pages : Page_Count) return Boolean is
      (Grant_Windows.Fits (First, Windows_For (Pages)));

    -- Chunks (P1 tables) a mapping of Pages pages uses.
    function Chunks (Pages : Page_Count) return Positive is
      ((Pages + P1_Pages - 1) / P1_Pages)
    with Post => Chunks'Result <= 512 and then Chunks'Result * P1_Pages >= Pages;

    -- The regions of span Span that [Base, Base + Pages pages) touches.
    function Regions (Base : Unsigned_64; Pages : Page_Count; Span : Unsigned_64) return Unsigned_64 is
      ((Base + Unsigned_64 (Pages) * Page_Bytes - 1) / Span - Base / Span + 1)
    with Pre => Span > 0 and then Base <= Range_Limit;

    -- The page-table pages an install at Base may allocate, and the roster.
    Roster_Pages : constant := 1;
    function Need (First : Grant_Windows.Window; Pages : Page_Count) return Unsigned_64 is
      (Unsigned_64 (Chunks (Pages))
       + Regions (Window_Address (First), Pages, P2_Span)
       + Regions (Window_Address (First), Pages, P3_Span)
       + Roster_Pages)
    with Pre  => Fits (First, Pages),
         Post => Need'Result >= Unsigned_64 (Chunks (Pages)) + 2 + Roster_Pages;

    -- Whether [First, First + Bytes) overlaps the memory-object mapping
    -- aperture [Range_First, Range_Limit). Wrapping ranges are rejected as
    -- overlapping; empty ranges never overlap.
    function Overlaps_Bytes (First, Bytes : Unsigned_64) return Boolean is
      (Bytes > 0 and then
       (Bytes > Unsigned_64'Last - First
        or else (First < Range_Limit and then First + Bytes > Range_First)));

    function Overlaps_Pages (First, Pages : Unsigned_64) return Boolean is
      (Pages > 0 and then
       (Pages > Unsigned_64'Last / Page_Bytes
        or else Overlaps_Bytes (First, Pages * Page_Bytes)));

end Memory_Object_Windows;
