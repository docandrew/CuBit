-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary System call census (ABI-002): which processes call which calls
-------------------------------------------------------------------------------
with System;
with Process;
with Process_Identities;
with Spinlocks;
with TextIO; use TextIO;
with Time;

package body Syscall_Census is
    Report_Interval : constant Time.Duration := 1 * Time.Seconds;

    type Count_Table is array (Slot, Call) of aliased Unsigned_32
        with Volatile_Components;
    type Number_Table is array (Call) of Unsigned_64 with Atomic_Components;
    type Flags is array (Slot) of Boolean with Atomic_Components;

    Counts  : Count_Table := (others => (others => 0));

    -- Unknown numbers, per process: Unknown_Kinds of them by number, the
    -- rest in Other. Under Unknown_Lock (an unknown call is rare).
    subtype Unknown_Index is Positive range 1 .. Unknown_Kinds;
    type Unknown_Entry is record
        Number : Unsigned_64 := 0;
        Count  : Unsigned_32 := 0;
    end record;
    type Unknown_Entries is array (Unknown_Index) of Unknown_Entry;
    type Unknown_Table is array (Slot) of Unknown_Entries;
    type Other_Table is array (Slot) of Unsigned_32;
    Unknowns : Unknown_Table := (others => (others => (Number => 0, Count => 0)));
    Others_Count : Other_Table := (others => 0);
    Unknown_Lock : Spinlocks.Spinlock;
    -- The raw number of each call index, learnt as calls arrive.
    Numbers : Number_Table := (others => 0);
    Dirty   : Flags := (others => False);

    function Fetch_Add_32 (Ptr : System.Address; Val : Unsigned_32) return Unsigned_32
      with Import, Convention => Intrinsic,
           External_Name => "__sync_fetch_and_add_4";

    procedure Note (S : Slot; C : Call; Number : Unsigned_64) is
        Ignore : Unsigned_32;
        pragma Unreferenced (Ignore);
    begin
        Ignore := Fetch_Add_32 (Counts (S, C)'Address, 1);
        Numbers (C) := Number;
        Dirty (S) := True;
    end Note;

    procedure Note_Unknown (S : Slot; Number : Unsigned_64) is
        Placed : Boolean := False;
    begin
        Spinlocks.enterCriticalSection (Unknown_Lock);
        for K in Unknown_Index loop
            if Unknowns (S) (K).Count = 0 or else Unknowns (S) (K).Number = Number then
                Unknowns (S) (K) := (Number => Number, Count => Unknowns (S) (K).Count + 1);
                Placed := True;
                exit;
            end if;
        end loop;
        if not Placed then
            Others_Count (S) := Others_Count (S) + 1;
        end if;
        Dirty (S) := True;
        Spinlocks.exitCriticalSection (Unknown_Lock);
    end Note_Unknown;

    -- One line, built in a buffer and printed with one println so other
    -- CPUs' output cannot split it. One buffer (kernel stacks are small),
    -- shared by the reporter and the reaper under Line_Lock.
    Line_Length : constant := 4096;
    Decimal_Width : constant := 20;
    Line : String (1 .. Line_Length);
    Last : Natural := 0;
    Line_Lock : Spinlocks.Spinlock;

    procedure Report (S : Slot; Final : Boolean) is
        Any  : Boolean := False;

        procedure Put (Text : String) is
        begin
            if Last + Text'Length <= Line'Last then
                Line (Last + 1 .. Last + Text'Length) := Text;
                Last := Last + Text'Length;
            end if;
        end Put;

        procedure Put (Value : Unsigned_64) is
            Digits_Of : String (1 .. Decimal_Width);
            First : Natural := Digits_Of'Last + 1;
            V : Unsigned_64 := Value;
        begin
            loop
                First := First - 1;
                Digits_Of (First) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
                V := V / 10;
                exit when V = 0;
            end loop;
            Put (Digits_Of (First .. Digits_Of'Last));
        end Put;

        Name : constant Process.ProcessName := Process.proctab (S).name;
    begin
        Spinlocks.enterCriticalSection (Line_Lock);
        Last := 0;
        Put ("CENSUS: id=");
        Put (Process_Identities.To_Word (Process.identityOf (S)));
        Put (" name=");
        for Ch of Name loop
            Put ((1 => (if Ch in ' ' | ASCII.NUL then '_' else Ch)));
        end loop;
        Put ((if Final then " final=1" else " final=0"));
        for C in Call loop
            declare
                N : constant Unsigned_32 := Counts (S, C);
            begin
                if N /= 0 then
                    Any := True;
                    Put (" ");
                    Put (Numbers (C));
                    Put ("=");
                    Put (Unsigned_64 (N));
                end if;
            end;
        end loop;
        Spinlocks.enterCriticalSection (Unknown_Lock);
        for K in Unknown_Index loop
            exit when Unknowns (S) (K).Count = 0;
            Any := True;
            Put (" unknown:");
            Put (Unknowns (S) (K).Number);
            Put ("=");
            Put (Unsigned_64 (Unknowns (S) (K).Count));
        end loop;
        if Others_Count (S) /= 0 then
            Any := True;
            Put (" unknown:other=");
            Put (Unsigned_64 (Others_Count (S)));
        end if;
        Spinlocks.exitCriticalSection (Unknown_Lock);
        if Any then
            println (Line (1 .. Last));
        end if;
        Spinlocks.exitCriticalSection (Line_Lock);
    end Report;

    procedure Report_Exit (S : Slot) is
    begin
        Dirty (S) := False;
        Report (S, Final => True);
        for C in Call loop
            Counts (S, C) := 0;
        end loop;
        Spinlocks.enterCriticalSection (Unknown_Lock);
        Unknowns (S) := (others => (Number => 0, Count => 0));
        Others_Count (S) := 0;
        Spinlocks.exitCriticalSection (Unknown_Lock);
    end Report_Exit;

    -- Each round starts with the uptime, so a tool can turn the cumulative
    -- counts into rates: CENSUS: round ms=<Time.msTicks>.
    procedure Report_Round is
    begin
        Spinlocks.enterCriticalSection (Line_Lock);
        Last := 0;
        declare
            Value : Unsigned_64 := Time.msTicks;
            Digits_Of : String (1 .. Decimal_Width);
            First : Natural := Digits_Of'Last + 1;
            Text : constant String := "CENSUS: round ms=";
        begin
            loop
                First := First - 1;
                Digits_Of (First) := Character'Val (Character'Pos ('0') + Natural (Value mod 10));
                Value := Value / 10;
                exit when Value = 0;
            end loop;
            Line (1 .. Text'Length) := Text;
            Last := Text'Length + Digits_Of'Last - First + 1;
            Line (Text'Length + 1 .. Last) := Digits_Of (First .. Digits_Of'Last);
        end;
        println (Line (1 .. Last));
        Spinlocks.exitCriticalSection (Line_Lock);
    end Report_Round;

    procedure Reporter with No_Return is
    begin
        loop
            Process.sleep (Report_Interval);
            Report_Round;
            for S in Slot loop
                if Dirty (S) then
                    Dirty (S) := False;
                    Report (S, Final => False);
                end if;
            end loop;
        end loop;
    end Reporter;

    procedure Start is
    begin
        Process.startWorker (Reporter'Address, "Syscall census  ");
    end Start;
end Syscall_Census;
