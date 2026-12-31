-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- The kernel's side of the clock publication (clock_page.ads).
-------------------------------------------------------------------------------
with System;
with BuddyAllocator;
with Util;

package body Clock_Page with
    SPARK_Mode => Off
is
    package CP renames Clock_Publication;
    use type Virtmem.PhysAddress;

    Frame : Virtmem.PhysAddress := 0;
    Kernel_Copy : CP.Parameters := CP.Not_Published;
    Converting_State : Boolean := False;
    Shared_State : Boolean := False;

    function Converting return Boolean is (Converting_State);
    function Shared return Boolean is (Shared_State);

    -- The seqlock writer: odd while the fields change. Before the first
    -- process exists nobody reads it, but a later rebase would use this
    -- same sequence (the new base counter sampled after the opening store).
    procedure Write (Fields : CP.Parameters) is
        Target : CP.Page with
            Import, Volatile, Address => Virtmem.P2Va (Frame);
    begin
        Target.Sequence := CP.Opened (Target.Sequence);
        Target.Fields := Fields;
        Target.Sequence := CP.Closed (Target.Sequence);
    end Write;

    procedure Publish (Frequency         : Unsigned_64;
                       Base_Ticks        : Unsigned_64;
                       Base_Milliseconds : Unsigned_64;
                       Invariant         : Boolean)
    is
        Ignore : System.Address;
    begin
        if Frame /= 0 then
            raise Program_Error with "Clock publication published twice";
        end if;
        BuddyAllocator.allocFrame (Frame);
        if Frame = 0 then
            raise Program_Error with "No frame for the clock publication";
        end if;
        Ignore := Util.memset (Virtmem.P2Va (Frame), 0, CP.Page_Bytes);
        if CP.Hertz (Frequency) in CP.Counter_Frequency and then
           Base_Milliseconds <= Unsigned_64 (CP.Maximum_Base) / CP.Nanoseconds_Per_Millisecond
        then
            Kernel_Copy := CP.Initial
              (CP.Hertz (Frequency), CP.Counter_Ticks (Base_Ticks),
               CP.Nanoseconds (Base_Milliseconds * CP.Nanoseconds_Per_Millisecond));
            Converting_State := True;
            Shared_State := Invariant;
            if Invariant then
                Write (Kernel_Copy);
            end if;
        end if;
        Note_Milliseconds (Base_Milliseconds);
        Note_Online_CPUs (1);
    end Publish;

    procedure Withdraw_Sharing is
    begin
        if not Shared_State then
            return;
        end if;
        Shared_State := False;
        Write (CP.Not_Published);
    end Withdraw_Sharing;

    procedure Note_Milliseconds (Milliseconds : Unsigned_64) is
    begin
        if Frame = 0 then
            return;
        end if;
        declare
            Word : Unsigned_64 with Import, Volatile, Atomic,
                Address => Virtmem.P2Va (Frame + CP.Milliseconds_Offset);
        begin
            Word := Milliseconds;
        end;
    end Note_Milliseconds;

    procedure Note_Online_CPUs (Count : Positive) is
    begin
        if Frame = 0 then
            return;
        end if;
        declare
            Clamped : constant Unsigned_64 :=
              Unsigned_64 (Natural'Min (Count, CP.Max_Published_CPUs));
            Word : Unsigned_64 with Import, Volatile, Atomic,
                Address => Virtmem.P2Va (Frame + CP.Online_CPUs_Offset);
        begin
            Word := Clamped;
        end;
    end Note_Online_CPUs;

    procedure Read (Counter : CP.Counter_Ticks;
                    Time    : out CP.Nanoseconds;
                    Success : out Boolean)
    is
    begin
        CP.Convert (Kernel_Copy, Counter, Time, Success);
    end Read;

    procedure Map (Root : in out Virtmem.P4; Success : out Boolean) is
        procedure mapPage is new Virtmem.mapPage (BuddyAllocator.allocFrame);
    begin
        Success := False;
        if Frame = 0 then
            return;
        end if;
        mapPage (Frame, CP.Page_Address, Virtmem.PG_USERDATARO, Root, Success);
    end Map;

    procedure Export_Snapshot (Snap : out Hot_Swap_Snapshot) is
    begin
        Snap :=
          (Frame_Phys  => Unsigned_64 (Frame),
           Kernel_Copy => Kernel_Copy,
           Converting  => Converting_State,
           Shared      => Shared_State);
    end Export_Snapshot;

    procedure Adopt_Snapshot (Snap : Hot_Swap_Snapshot) is
    begin
        Frame            := Virtmem.PhysAddress (Snap.Frame_Phys);
        Kernel_Copy      := Snap.Kernel_Copy;
        Converting_State := Snap.Converting;
        Shared_State     := Snap.Shared;
    end Adopt_Snapshot;
end Clock_Page;
