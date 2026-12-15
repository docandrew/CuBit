pragma Ada_2022;
with System;
with System.Machine_Code; use System.Machine_Code;
with Interfaces; use Interfaces;
with IPI;
with VM_Objects;

package body CPU_Parking is
    use type System.Address;
    No_Owner : constant Unsigned_64 := 0;

    -- The parking CPU plus one, or No_Owner.
    owner : aliased Unsigned_64 := No_Owner with Volatile;
    requestedFlag : Boolean := False with Atomic;
    type Parked_Flags is array (CPU_Index) of Boolean with Atomic_Components;
    parked : Parked_Flags := [others => False];
    type Parked_Thread_Array is array (CPU_Index) of Unsigned_64 with Atomic_Components;
    parkedThreads : Parked_Thread_Array := [others => 0];
    parkedSeen : Natural := 0 with Volatile;
    hotswapEntry : System.Address := System.Null_Address with Volatile;
    hotswapData  : System.Address := System.Null_Address with Volatile;

    procedure Call_AP_Park
      (AP_Park_Virt    : System.Address;
       Tramp_Data_Virt : System.Address;
       CPU_Num         : Unsigned_64)
      with Import, Convention => C, External_Name => "hotswap_call_ap_park";

    function compareAndSwap (Ptr : System.Address; Expected, Desired : Unsigned_64)
      return Unsigned_64
      with Import, Convention => Intrinsic,
           External_Name => "__sync_val_compare_and_swap_8";

    procedure pause is
    begin
        Asm ("pause", Volatile => True);
    end pause;

    function Requested return Boolean is (requestedFlag);

    function Is_Hotswap_Rendezvous return Boolean is
      (hotswapEntry /= System.Null_Address);

    procedure Set_Hotswap_Rendezvous
      (AP_Park_Virt    : System.Address;
       Tramp_Data_Virt : System.Address)
    is
    begin
        parkedThreads := [others => 0];
        hotswapData  := Tramp_Data_Virt;
        hotswapEntry := AP_Park_Virt;
    end Set_Hotswap_Rendezvous;

    procedure Clear_Hotswap_Rendezvous is
    begin
        hotswapEntry := System.Null_Address;
        hotswapData  := System.Null_Address;
    end Clear_Hotswap_Rendezvous;

    function Parked_Thread (CPU : CPU_Index) return Unsigned_64 is
      (parkedThreads (CPU));

    procedure Hold
      (Self           : CPU_Index;
       Current_Thread : Unsigned_64 := 0)
    is
        Entry_Virt : constant System.Address := hotswapEntry;
        Data_Virt  : constant System.Address := hotswapData;
    begin
        if not requestedFlag or else owner = Unsigned_64 (Self) + 1 then
            return;
        end if;
        parkedThreads (Self) := Current_Thread;
        parked (Self) := True;
        if Entry_Virt /= System.Null_Address then
            -- Quiesce VMX/SVM on this AP before jumping to the W^X trampoline;
            -- re-enable if BSP signals Layer-1 abort-back (AP_Release_Epoch = 2).
            VM_Objects.Teardown_This_CPU;
            Call_AP_Park (Entry_Virt, Data_Virt, Unsigned_64 (Self));
            VM_Objects.Setup_This_CPU;
        end if;
        while requestedFlag loop
            pause;
        end loop;
        parked (Self) := False;
    end Hold;

    procedure Park_Others (Self : CPU_Index; Online : CPU_Set; Result : out Outcome) is
        function All_Stopped return Boolean is
          (for all C in CPU_Index => C = Self or else not Online (C) or else parked (C));
        Count : Natural := 0;
    begin
        if compareAndSwap (owner'Address, No_Owner, Unsigned_64 (Self) + 1) /= No_Owner then
            Result := Busy;
            return;
        end if;
        requestedFlag := True;
        IPI.broadcastReschedule;
        Result := Some_Running;
        for Poll in 1 .. Wait_Iterations loop
            if All_Stopped then
                Result := All_Parked;
                exit;
            end if;
            pause;
        end loop;
        for C in CPU_Index loop
            if C /= Self and then parked (C) then
                Count := Count + 1;
            end if;
        end loop;
        parkedSeen := Count;
    end Park_Others;

    procedure Release is
    begin
        requestedFlag := False;
        owner := No_Owner;
    end Release;

    function Parked_Count return Natural is (parkedSeen);
end CPU_Parking;
