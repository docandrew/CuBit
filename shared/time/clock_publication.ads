------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The clock publication (KERN-002, docs/fast-clock.md): one page the kernel
--  maps read-only into every process, from which user space reads monotonic
--  time with a memory load and RDTSC instead of a system call.
--
--  @description
--  Shared by the kernel (the writer) and the runtimes (the readers). The
--  page holds a seqlock counter and the parameters of one conversion:
--
--     nanoseconds = Base_Time + floor ((counter - Base_Ticks) * Scale / 2**32)
--
--  where counter is the invariant TSC and Scale is nanoseconds per tick in
--  32.32 fixed point. The kernel's own millisecond clock (Time.msTicks) is
--  this conversion sampled at its last CPU 0 tick, so a reader's
--  Milliseconds is never behind msTicks (docs/fast-clock.md, "Clocks").
--
--  Proved (tests/fast-clock): no wrap-around anywhere, for every page
--  content, not only a well-formed one (the reader validates first); the
--  conversion is monotonic in the counter and bounded below 2**63
--  nanoseconds; 10 years at Maximum_Hz (and at the fastest sub-GHz rate)
--  stays inside the convertible range. The seqlock model there proves that
--  a stable read returns one version the writer completed, and that a
--  rebased conversion never runs backward.
--
--  Readers retry at most Read_Attempts times and then fall back to the
--  system call, so a stalled writer cannot make them spin.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Clock_Publication with Pure, SPARK_Mode is

   --  Distinct unit types so ticks, frequencies, 32.32 scales, seqlock
   --  counters, nanoseconds, microseconds, and milliseconds cannot be mixed.
   type Layout_Word     is new Unsigned_64;
   type Hertz           is new Unsigned_64;
   type Fixed_Scale     is new Unsigned_64;
   type Counter_Ticks   is new Unsigned_64;
   type Nanoseconds     is new Unsigned_64;
   type Microseconds    is new Unsigned_64;
   type Milliseconds    is new Unsigned_64;
   type Sequence_Number is new Unsigned_64;

   --  Where the kernel maps the page in every process (read-only, never
   --  executable): its own top-level slot, above the launch arguments.
   Page_Address : constant := 16#0000_5B00_0000_0000#;
   Page_Bytes   : constant := 4096;

   --  Version word: the layout below, or not published (user space then
   --  uses the fallback). The page stays mapped either way.
   Layout_Version : constant Layout_Word := 1;
   Unpublished    : constant Layout_Word := 0;

   Nanoseconds_Per_Second      : constant := 1_000_000_000;
   Nanoseconds_Per_Millisecond : constant := 1_000_000;
   Nanoseconds_Per_Microsecond : constant := 1_000;

   --  Scale is nanoseconds per counter tick in 32.32 fixed point. Splitting
   --  Scale into whole nanoseconds (Scale / 2**32 <= Maximum_Ns_Per_Tick) and
   --  a 32-bit fractional part keeps every product inside 64 bits without a
   --  division on the read path, for both >= 1 GHz and sub-GHz invariant TSCs
   --  (e.g. Intel N150 at 806 MHz).
   Fraction_Bits       : constant := 32;
   One_Nanosecond_Unit : constant := 2 ** Fraction_Bits;
   One_Nanosecond      : constant Fixed_Scale := One_Nanosecond_Unit;
   Maximum_Ns_Per_Tick : constant := 10;
   Maximum_Scale       : constant Fixed_Scale :=
     Maximum_Ns_Per_Tick * One_Nanosecond;
   subtype Tick_Scale is Fixed_Scale range 1 .. Maximum_Scale;
   subtype Fractional_Scale is Fixed_Scale range 0 .. One_Nanosecond - 1;

   --  Counter rates the publication accepts: 100 MHz through 16 GHz covers
   --  both low-power sub-GHz nominal TSCs (such as 800/806 MHz Alder Lake-N)
   --  and high-frequency CPUs; slower or faster counters keep the fallback.
   Minimum_Hz : constant Hertz := Nanoseconds_Per_Second / Maximum_Ns_Per_Tick;
   Maximum_Hz : constant Hertz := 16_000_000_000;
   subtype Counter_Frequency is Hertz range Minimum_Hz .. Maximum_Hz;

   --  Ticks since Base_Ticks that a reader converts; beyond, it reports
   --  unavailable. Fast counters (>= 1 GHz, Scale <= One_Nanosecond) convert
   --  up to Maximum_Ticks (> 18 years at 16 GHz); slower counters (< 1 GHz,
   --  up to 10 ns/tick) convert up to Slow_Maximum_Ticks (> 18 years at
   --  999.999 MHz, > 22 years at 806 MHz) so elapsed nanoseconds always stay
   --  below Maximum_Elapsed.
   Maximum_Ticks      : constant Counter_Ticks := 2 ** 63 - 1;
   Slow_Maximum_Ticks : constant Counter_Ticks := 2 ** 59 - 1;
   subtype Elapsed_Ticks is Counter_Ticks range 0 .. Maximum_Ticks;

   Maximum_Elapsed : constant Nanoseconds := 2 ** 63 - 1;
   subtype Elapsed_Nanosecond_Count is Nanoseconds range 0 .. Maximum_Elapsed;

   function Tick_Limit (Scale : Tick_Scale) return Elapsed_Ticks is
     (if Scale <= One_Nanosecond then Maximum_Ticks else Slow_Maximum_Ticks);

   --  The time at Base_Ticks. Base plus elapsed nanoseconds (at most
   --  Maximum_Elapsed) stays below 2**64.
   Maximum_Base : constant Nanoseconds := 2 ** 62;
   subtype Base_Nanoseconds is Nanoseconds range 0 .. Maximum_Base;

   --  The uptime the conversion is guaranteed for without a rebase: ten
   --  Julian years at both the fastest counter and the fastest sub-GHz
   --  counter. Checked when compiled.
   Seconds_Per_Year   : constant := 31_557_600;
   Horizon_Years      : constant := 10;
   Horizon_Ticks      : constant :=
     Horizon_Years * Seconds_Per_Year * 16_000_000_000;
   Slow_Horizon_Ticks : constant :=
     Horizon_Years * Seconds_Per_Year * (Nanoseconds_Per_Second - 1);
   pragma Compile_Time_Error
     (Horizon_Ticks > 2 ** 63 - 1,
      "ten years at Maximum_Hz exceed the convertible range");
   pragma Compile_Time_Error
     (Slow_Horizon_Ticks > 2 ** 59 - 1,
      "ten years at sub-GHz rates exceed the slow convertible range");

   --  The conversion as published. Readers validate it (Valid) before use:
   --  the kernel writes it, but nothing here trusts the bytes.
   type Parameters is record
      Version    : Layout_Word   := Unpublished;
      Frequency  : Hertz         := 0;   --  counter ticks per second
      Scale      : Fixed_Scale   := 0;   --  nanoseconds per tick, 32.32
      Base_Ticks : Counter_Ticks := 0;   --  counter value at Base_Time
      Base_Time  : Nanoseconds   := 0;   --  nanoseconds at Base_Ticks
   end record;
   for Parameters use record
      Version    at  0 range 0 .. 63;
      Frequency  at  8 range 0 .. 63;
      Scale      at 16 range 0 .. 63;
      Base_Ticks at 24 range 0 .. 63;
      Base_Time  at 32 range 0 .. 63;
   end record;
   for Parameters'Size use 5 * 64;

   --  The page: the seqlock counter, then the parameters it guards.
   type Page is record
      Sequence : Sequence_Number := 0;
      Fields   : Parameters;
   end record;
   for Page use record
      Sequence at 0 range 0 .. 63;
      Fields   at 8 range 0 .. 5 * 64 - 1;
   end record;
   for Page'Size use 6 * 64;

   --  Beside the conversion, outside its seqlock: the kernel's millisecond
   --  clock (Time.msTicks) itself, one atomic word the kernel stores at
   --  every CPU 0 tick that advances it, published always (with or without
   --  an invariant TSC). Readers without a usable conversion use it, at a
   --  tick's resolution; there is no system call for the time.
   Milliseconds_Offset  : constant := 64;
   Milliseconds_Address : constant := Page_Address + Milliseconds_Offset;
   pragma Compile_Time_Error
     (Milliseconds_Offset < Page'Size / 8 or else Milliseconds_Offset mod 8 /= 0,
      "the millisecond word must follow the seqlocked page, aligned");

   --  Online CPU count, beside the millisecond word: one atomic word the
   --  kernel writes once at boot (1) and updates after SMP bringup so user
   --  space (sched_getaffinity, thread pools, ccl-build) observes real online
   --  CPUs with zero system calls.
   Online_CPUs_Offset  : constant := 72;
   Online_CPUs_Address : constant := Page_Address + Online_CPUs_Offset;
   Max_Published_CPUs  : constant := 64;
   pragma Compile_Time_Error
     (Online_CPUs_Offset < Milliseconds_Offset + 8
      or else Online_CPUs_Offset mod 8 /= 0
      or else Online_CPUs_Offset + 8 > Page_Bytes,
      "the online CPU word must follow the millisecond word, aligned");

   Not_Published : constant Parameters :=
     (Version    => Unpublished,
      Frequency  => 0,
      Scale      => 0,
      Base_Ticks => 0,
      Base_Time  => 0);

   function Valid (P : Parameters) return Boolean is
     (P.Version = Layout_Version
      and then P.Frequency in Counter_Frequency
      and then P.Scale in Tick_Scale
      and then P.Base_Time in Base_Nanoseconds);

   --  32.32 nanoseconds per tick of a counter running at Frequency.
   function Scale_Of (Frequency : Counter_Frequency) return Tick_Scale is
     (Fixed_Scale
        (Unsigned_64 (One_Nanosecond_Unit) * Nanoseconds_Per_Second
         / Unsigned_64 (Frequency)));

   --  The kernel's conversion: time Base_Time at counter Base_Ticks.
   function Initial
     (Frequency  : Counter_Frequency;
      Base_Ticks : Counter_Ticks;
      Base_Time  : Base_Nanoseconds) return Parameters
   is ((Version    => Layout_Version,
        Frequency  => Frequency,
        Scale      => Scale_Of (Frequency),
        Base_Ticks => Base_Ticks,
        Base_Time  => Base_Time))
   with Post => Valid (Initial'Result);

   --  floor (Ticks * Scale / 2**32), without a 128-bit product.
   function Elapsed_Nanoseconds
     (Ticks : Elapsed_Ticks; Scale : Tick_Scale)
      return Elapsed_Nanosecond_Count
   with Pre  => Ticks <= Tick_Limit (Scale),
        Post => Elapsed_Nanoseconds'Result
                  = Nanoseconds (Unsigned_64 (Ticks)
                                   * Unsigned_64 (Scale / One_Nanosecond))
                    + (Nanoseconds (Unsigned_64 (Ticks / One_Nanosecond_Unit)
                                      * Unsigned_64 (Scale mod One_Nanosecond))
                       + Nanoseconds (Unsigned_64 (Ticks mod One_Nanosecond_Unit)
                                        * Unsigned_64 (Scale mod One_Nanosecond)
                                        / One_Nanosecond_Unit)),
        Inline;

   --  Ticks since Base_Ticks. A counter behind the base (another CPU's TSC
   --  a little behind the one that sampled the base) counts as the base.
   function Ticks_Since (P : Parameters; Counter : Counter_Ticks)
     return Counter_Ticks
   is (if Counter <= P.Base_Ticks then 0 else Counter - P.Base_Ticks);

   function Readable (P : Parameters; Counter : Counter_Ticks) return Boolean is
     (Valid (P) and then Ticks_Since (P, Counter) <= Tick_Limit (P.Scale));

   --  Nanoseconds at Counter. Never wraps: Base_Time <= 2**62 and the
   --  elapsed part is at most Maximum_Elapsed (2**63 - 1).
   function Time_At (P : Parameters; Counter : Counter_Ticks)
     return Nanoseconds
   is (P.Base_Time + Elapsed_Nanoseconds (Ticks_Since (P, Counter), P.Scale))
   with Pre => Readable (P, Counter);

   function To_Microseconds (Time : Nanoseconds) return Microseconds is
     (Microseconds (Time / Nanoseconds_Per_Microsecond));
   function To_Milliseconds (Time : Nanoseconds) return Milliseconds is
     (Milliseconds (Time / Nanoseconds_Per_Millisecond));

   --  Validate and convert in one step: what a reader does with a stable
   --  snapshot and the counter it read inside it.
   procedure Convert
     (P       : Parameters;
      Counter : Counter_Ticks;
      Time    : out Nanoseconds;
      Success : out Boolean)
   with Post => Success = Readable (P, Counter)
                and then (if Success then Time = Time_At (P, Counter)
                          else Time = 0),
        Inline;

   ---------------------------------------------------------------------------
   --  Seqlock protocol. The writer makes the counter odd, writes the
   --  parameters, then makes it even again. A reader keeps a snapshot only
   --  if it saw the same even counter before and after copying it.
   ---------------------------------------------------------------------------
   Read_Attempts : constant := 4;
   subtype Read_Attempt is Positive range 1 .. Read_Attempts;

   function Writing (Sequence : Sequence_Number) return Boolean is
     (Sequence mod 2 = 1);

   function Stable (Before, After : Sequence_Number) return Boolean is
     (Before = After and then not Writing (Before));

   --  The writer's two counter steps. The counter never wraps: 2**63
   --  updates are not reachable.
   function Opened (Sequence : Sequence_Number) return Sequence_Number is
     (Sequence + 1)
   with Pre  => not Writing (Sequence)
                and then Sequence < Sequence_Number'Last - 1,
        Post => Writing (Opened'Result);
   function Closed (Sequence : Sequence_Number) return Sequence_Number is
     (Sequence + 1)
   with Pre  => Writing (Sequence) and then Sequence < Sequence_Number'Last,
        Post => not Writing (Closed'Result) and then Closed'Result > Sequence;

   ---------------------------------------------------------------------------
   --  Lemmas (proved; used by tests/fast-clock).
   ---------------------------------------------------------------------------
   procedure Lemma_Elapsed_Monotonic
     (Earlier, Later : Elapsed_Ticks; Scale : Tick_Scale)
   with Ghost,
        Pre  => Earlier <= Later and then Later <= Tick_Limit (Scale),
        Post => Elapsed_Nanoseconds (Earlier, Scale)
                  <= Elapsed_Nanoseconds (Later, Scale);

   procedure Lemma_Time_Monotonic
     (P : Parameters; Earlier, Later : Counter_Ticks)
   with Ghost,
        Pre  => Readable (P, Earlier) and then Readable (P, Later)
                and then Earlier <= Later,
        Post => Time_At (P, Earlier) <= Time_At (P, Later);

end Clock_Publication;
