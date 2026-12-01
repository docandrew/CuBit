pragma Ada_2022;

package body Process.Charges is

    package OC renames Object_Charges;

    chargeLockName : aliased String := "object-charge";
    chargeLock : Spinlocks.Spinlock;

    procedure Setup is
    begin
        Spinlocks.Initialize (chargeLock, chargeLockName'Access);
    end Setup;

    procedure Charge (pid   : ProcessID;
                      Kind  : OC.Object_Kind;
                      Limit : OC.Held_Count;
                      who   : out Payer)
    is
        R : constant Process_Table.Element_Ref := Process_Table.Lookup (pid);
        life : constant OC.Life := OC.Life (generationOf (pid));
        granted : Boolean := False;
    begin
        who := No_Payer;
        if pid = NO_PROCESS or else Process_Table.Is_Absent (R) or else life = OC.No_Life then
            return;
        end if;
        Spinlocks.enterCriticalSection (chargeLock);
        OC.Charge (R.E.charges, Kind, life, Limit, granted);
        Spinlocks.exitCriticalSection (chargeLock);
        if granted then
            who := (PID => pid, Life => life);
        end if;
    end Charge;

    procedure Refund (who : Payer; Kind : OC.Object_Kind) is
        R : constant Process_Table.Element_Ref := Process_Table.Lookup (who.PID);
        ignore : Boolean;
    begin
        if who.PID = NO_PROCESS or else Process_Table.Is_Absent (R) then
            return;
        end if;
        Spinlocks.enterCriticalSection (chargeLock);
        OC.Refund (R.E.charges, Kind, who.Life, ignore);
        Spinlocks.exitCriticalSection (chargeLock);
    end Refund;

    procedure Close (pid : ProcessID; left : out OC.Held_Counts; who : out Payer) is
        R : constant Process_Table.Element_Ref := Process_Table.Lookup (pid);
    begin
        left := [others => 0];
        who := No_Payer;
        if pid = NO_PROCESS or else Process_Table.Is_Absent (R) then
            return;
        end if;
        Spinlocks.enterCriticalSection (chargeLock);
        who := (PID => pid, Life => R.E.charges.Charged_Life);
        OC.Close (R.E.charges, left);
        Spinlocks.exitCriticalSection (chargeLock);
    end Close;

end Process.Charges;
