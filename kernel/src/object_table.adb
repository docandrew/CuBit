with System.Address_To_Access_Conversions;
with System.Storage_Elements; use System.Storage_Elements;

-- Adapter over the proved Id_Ledger and Quiescent_Reclamation rules: memory
-- mapping, publication and locking are not proved (see tests/object-table).
package body Object_Table with SPARK_Mode => Off is
    use type System.Address;

    type Element_Array is array (0 .. Entries_Per_Page - 1) of aliased Element;
    package Conv is new System.Address_To_Access_Conversions (Element_Array);
    subtype Page_Ptr is Conv.Object_Pointer;
    use type Conv.Object_Pointer;

    Page_Bytes : constant Natural :=
      Natural ((Element_Array'Size + System.Storage_Unit - 1) / System.Storage_Unit);

    -- Published page per directory slot; null when the page is not live.
    Directory : array (Ledger.Page_Index) of Page_Ptr := (others => null)
      with Atomic_Components;

    L : Ledger.Ledger;

    -- A record is readable only once published: the ledger marks an ID used
    -- before its record is reset, so lock-free readers check this instead.
    -- Set after Reset, cleared before release.
    Published : array (Valid_Id) of Boolean := (others => False)
      with Atomic_Components;

    -- Quiescent-point counter per CPU, written only by that CPU.
    type Atomic_Counters is array (Quiescent_Reclamation.CPU_Index)
      of Quiescent_Reclamation.Count with Atomic_Components;
    Counts : Atomic_Counters := (others => 0);

    -- The record seen for unused IDs, and a reference copy to detect writes.
    Absent, Pristine : aliased Element;

    type Retired_Entry is record
        Page       : Page_Ptr := null;
        Retired_At : Quiescent_Reclamation.Counters := (others => 0);
    end record;
    Retired_Capacity : constant Positive := 2 * (Ledger.Page_Index'Last + 1);
    Retired : array (1 .. Retired_Capacity) of Retired_Entry;
    Retired_Count : Natural := 0;

    High : Id := 0 with Atomic;
    Live : Natural := 0;

    function Offset_Of (I : Valid_Id) return Natural is (I mod Entries_Per_Page);

    -- Full fence. x86 lets a later load complete before an earlier store is
    -- visible to other CPUs; the grace-period protocol needs both of these
    -- orders:
    -- * unlink store, then counter snapshot loads (Release);
    -- * counter store, then the CPU's next directory loads (Quiescent).
    -- Without them a reader can take a page pointer after its quiescent
    -- point while the snapshot records its old count, and the page is freed
    -- under it. This is required by the x86 memory model (a store-then-load
    -- pattern between two CPUs); the hosted stress test does not reach this
    -- window, so it is reasoned, not tested.
    procedure Memory_Barrier
      with Import, Convention => Intrinsic,
           External_Name => "__sync_synchronize";

    procedure Full_Fence is
    begin
        Memory_Barrier;
    end Full_Fence;

    function Present (I : Id) return Boolean is
      (I /= 0 and then Published (I) and then
       Directory (Ledger.Page_Of (I)) /= null);

    function Lookup (I : Id) return Element_Ref is
    begin
        if I /= 0 and then Published (I) then
            declare
                Page : constant Page_Ptr := Directory (Ledger.Page_Of (I));
            begin
                if Page /= null then
                    return (E => Page (Offset_Of (I))'Access);
                end if;
            end;
        end if;
        return (E => Absent'Access);
    end Lookup;

    function Is_Absent (R : Element_Ref) return Boolean is (R.E.all'Address = Absent'Address);

    function Generation_Of (I : Valid_Id) return Generation is
      (Ledger.Generation_Of (L, I));

    -- Map I's page if needed and reset I's record. Called with the lock held
    -- after the ledger marked I used. False if page memory is exhausted.
    function Materialize (I : Valid_Id) return Boolean is
        P : constant Ledger.Page_Index := Ledger.Page_Of (I);
        Addr : System.Address;
    begin
        if Directory (P) = null then
            Alloc_Page (Page_Bytes, Addr);
            if Addr = System.Null_Address then
                return False;
            end if;
            -- Only I's record is initialized; the others stay unreachable
            -- (Lookup returns Absent) until allocated and reset themselves.
            Reset (Conv.To_Pointer (Addr) (Offset_Of (I)));
            Directory (P) := Conv.To_Pointer (Addr);
            Live := Live + 1;
        else
            Reset (Directory (P) (Offset_Of (I)));
        end if;
        Published (I) := True;
        if I > High then
            High := I;
        end if;
        return True;
    end Materialize;

    procedure Allocate (I : out Id) is
        First, Last : Boolean;
    begin
        Lock;
        Ledger.Allocate (L, I, First);
        if I /= 0 and then not Materialize (I) then
            Ledger.Release (L, I, Last);
            I := 0;
        end if;
        Unlock;
    end Allocate;

    procedure Allocate_Specific (I : Valid_Id; Success : out Boolean) is
        First, Last : Boolean;
    begin
        Lock;
        Ledger.Allocate_Specific (L, I, Success, First);
        if Success and then not Materialize (I) then
            Ledger.Release (L, I, Last);
            Success := False;
        end if;
        Unlock;
    end Allocate_Specific;

    procedure Invalidate (I : Valid_Id; Saturated : out Boolean) is
    begin
        Lock;
        if Ledger.Used (L, I) then
            Ledger.Invalidate (L, I, Saturated);
        else
            Saturated := False;
        end if;
        Unlock;
    end Invalidate;

    procedure Release (I : Valid_Id; Advance : Boolean := True) is
        Last : Boolean;
        P : constant Ledger.Page_Index := Ledger.Page_Of (I);
    begin
        Lock;
        if Ledger.Used (L, I) then
            Published (I) := False;
            Ledger.Release (L, I, Last, Advance);
            -- Unlink the emptied page, then snapshot: readers that could have
            -- seen it are exactly those that have not yet passed a quiescent
            -- point. With the retired list full, keep the empty page mapped
            -- for reuse instead (fails safe: memory stays valid).
            if Last and then Directory (P) /= null and then
               Retired_Count < Retired_Capacity
            then
                Retired_Count := Retired_Count + 1;
                Retired (Retired_Count).Page := Directory (P);
                Directory (P) := null;
                Full_Fence;
                for C in Quiescent_Reclamation.CPU_Index loop
                    Retired (Retired_Count).Retired_At (C) := Counts (C);
                end loop;
                Live := Live - 1;
            end if;
        end if;
        Unlock;
    end Release;

    procedure Quiescent (CPU : Quiescent_Reclamation.CPU_Index) is
    begin
        Counts (CPU) := Quiescent_Reclamation.Next_Count (Counts (CPU));
        Full_Fence;
    end Quiescent;

    procedure Reclaim (Online : Quiescent_Reclamation.CPU_Set) is
        Now : Quiescent_Reclamation.Counters;
        K : Natural;
    begin
        Lock;
        for C in Quiescent_Reclamation.CPU_Index loop
            Now (C) := Counts (C);
        end loop;
        K := 1;
        while K <= Retired_Count loop
            if Quiescent_Reclamation.Grace_Elapsed
                 (Now, Retired (K).Retired_At, Online)
            then
                Free_Page (Page_Bytes, Conv.To_Address (Retired (K).Page));
                Retired (K) := Retired (Retired_Count);
                Retired_Count := Retired_Count - 1;
            else
                K := K + 1;
            end if;
        end loop;
        Unlock;
    end Reclaim;

    function High_Water return Id is (High);
    function Live_Pages return Natural is (Live);
    function Retired_Pages return Natural is (Retired_Count);

    function Absent_Is_Pristine return Boolean is
        Bytes : constant Storage_Offset :=
          Storage_Offset ((Element'Size + System.Storage_Unit - 1) / System.Storage_Unit);
        A : Storage_Array (1 .. Bytes) with Import, Address => Absent'Address;
        B : Storage_Array (1 .. Bytes) with Import, Address => Pristine'Address;
    begin
        return A = B;
    end Absent_Is_Pristine;

    procedure Initialize is
    begin
        Ledger.Initialize (L);
        Reset (Absent);
        Reset (Pristine);
    end Initialize;

    type Dir_Wire is array (Ledger.Page_Index) of System.Address;
    type Pub_Wire is array (Valid_Id) of Boolean;
    type Retired_Wire_Entry is record
        Page_Addr  : System.Address := System.Null_Address;
        Retired_At : Quiescent_Reclamation.Counters := (others => 0);
    end record;
    type Retired_Wire is array (1 .. Retired_Capacity) of Retired_Wire_Entry;

    type Table_Wire_State is record
        Dir           : Dir_Wire;
        Saved_Ledger  : Ledger.Ledger;
        Pub           : Pub_Wire;
        Ret           : Retired_Wire;
        Ret_Count     : Natural;
        Saved_High    : Id;
        Saved_Live    : Natural;
    end record;

    function Hot_Swap_State_Bytes return Interfaces.Unsigned_64 is
      (Interfaces.Unsigned_64 (Table_Wire_State'Size / System.Storage_Unit));

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Interfaces.Unsigned_64;
       Written   : out Interfaces.Unsigned_64)
    is
        use type Interfaces.Unsigned_64;
        Need : constant Interfaces.Unsigned_64 := Hot_Swap_State_Bytes;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        declare
            Wire : Table_Wire_State with Import, Address => Dest;
        begin
            for P in Ledger.Page_Index loop
                Wire.Dir (P) :=
                  (if Directory (P) = null then System.Null_Address
                   else Conv.To_Address (Directory (P)));
            end loop;
            Wire.Saved_Ledger := L;
            for I in Valid_Id loop
                Wire.Pub (I) := Published (I);
            end loop;
            for K in 1 .. Retired_Capacity loop
                if K <= Retired_Count and then Retired (K).Page /= null then
                    Wire.Ret (K) :=
                      (Page_Addr  => Conv.To_Address (Retired (K).Page),
                       Retired_At => Retired (K).Retired_At);
                else
                    Wire.Ret (K) := (Page_Addr => System.Null_Address, Retired_At => (others => 0));
                end if;
            end loop;
            Wire.Ret_Count  := Retired_Count;
            Wire.Saved_High := High;
            Wire.Saved_Live := Live;
        end;
        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Interfaces.Unsigned_64;
       OK    : out Boolean)
    is
        use type Interfaces.Unsigned_64;
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
            return;
        end if;
        Reset (Absent);
        Reset (Pristine);
        for C in Quiescent_Reclamation.CPU_Index loop
            Counts (C) := 0;
        end loop;
        declare
            Wire : Table_Wire_State with Import, Address => Src;
        begin
            for P in Ledger.Page_Index loop
                Directory (P) :=
                  (if Wire.Dir (P) = System.Null_Address then null
                   else Conv.To_Pointer (Wire.Dir (P)));
            end loop;
            L := Wire.Saved_Ledger;
            for I in Valid_Id loop
                Published (I) := Wire.Pub (I);
            end loop;
            Retired_Count := Wire.Ret_Count;
            for K in 1 .. Retired_Capacity loop
                if K <= Retired_Count and then Wire.Ret (K).Page_Addr /= System.Null_Address then
                    Retired (K) :=
                      (Page       => Conv.To_Pointer (Wire.Ret (K).Page_Addr),
                       Retired_At => (others => 0));
                else
                    Retired (K) := (Page => null, Retired_At => (others => 0));
                end if;
            end loop;
            High := Wire.Saved_High;
            Live := Wire.Saved_Live;
        end;
        OK := True;
    end Adopt_Hot_Swap_State;

end Object_Table;
