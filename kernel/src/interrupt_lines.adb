-------------------------------------------------------------------------------
--  CuBitOS
--  Copyright (C) 2026 Jon Andrew
--
--  Legacy interrupt lines - implementation
-------------------------------------------------------------------------------
with InterruptNumbers;
with ioapic;
with Pic;
with Process.Notifications;
with Spinlocks;
with TextIO; use TextIO;
with Virtmem;

package body Interrupt_Lines with
    SPARK_Mode => Off   -- MMIO controller instantiation and the spinlock
is
    package Policy renames Interrupt_Line_Policy;
    use type Policy.Hardware_Action;
    use type Policy.Route_Result;
    use type ABI.Trigger_Mode;
    use type ABI.Pin_Polarity;
    use type ABI.Route_Outcome;
    use type System.Address;

    type Line_Table is array (Line_Vector) of Policy.Line_State;
    type Line_Targets is array (Line_Vector, Policy.Owner_Slot) of Notification_Target;
    type Line_Pending is array (Line_Vector, Policy.Owner_Slot) of Boolean;

    Lines      : Line_Table;
    Targets    : Line_Targets := (others => (others => Unbound_Target));
    Pending    : Line_Pending := (others => (others => False));
    Lines_Lock : Spinlocks.Spinlock;

    --  The driven I/O APIC; Null_Address in PIC mode.
    Controller_Base : System.Address := System.Null_Address;
    --  Whether its inputs are GSIs 0 .., i.e. the legacy lines.
    Serves_Lines    : Boolean := False;
    --  How many inputs it has (0 until Set_IO_APIC).
    Input_Count     : Natural := 0;

    ---------------------------------------------------------------------------
    --  The I/O APIC operations, under Lines_Lock.
    ---------------------------------------------------------------------------
    procedure Program
      (Vector : Line_Vector; CPU : ABI.Route_CPU;
       Trigger : ABI.Trigger_Mode; Polarity : ABI.Pin_Polarity;
       Masked : Boolean)
    is
        package Controller is new ioapic (Controller_Base);
    begin
        Controller.enableIRQ
          (InterruptNumbers.x86Interrupt (Vector), Unsigned_32 (CPU),
           levelTriggered => Trigger = ABI.Level,
           activeLow      => Polarity = ABI.Active_Low,
           masked         => Masked);
    end Program;

    procedure Set_Mask (Vector : Line_Vector; Masked : Boolean) is
    begin
        if Controller_Base /= System.Null_Address then
            declare
                package Controller is new ioapic (Controller_Base);
            begin
                Controller.setMasked (InterruptNumbers.x86Interrupt (Vector), Masked);
            end;
        end if;
    end Set_Mask;

    procedure Apply (Vector : Line_Vector; Action : Policy.Hardware_Action) is
    begin
        case Action is
            when Policy.Mask_Input   => Set_Mask (Vector, True);
            when Policy.Unmask_Input => Set_Mask (Vector, False);
            when Policy.No_Change | Policy.Program_Unmasked | Policy.Program_Masked =>
                null;   --  Route programs the whole entry itself
        end case;
    end Apply;

    ---------------------------------------------------------------------------
    -- Set_IO_APIC
    ---------------------------------------------------------------------------
    procedure Set_IO_APIC (Base : System.Address; GSI_Base : Unsigned_32) is
        package Controller is new ioapic (Base);
    begin
        Spinlocks.enterCriticalSection (Lines_Lock);
        Controller_Base := Base;
        Serves_Lines := GSI_Base = 0;
        Input_Count := Controller.redirectionEntries;
        Spinlocks.exitCriticalSection (Lines_Lock);
        print ("Interrupt lines: I/O APIC inputs");
        print (Unsigned_32 (Input_Count));
        print (", first GSI");
        println (GSI_Base);
        if not Serves_Lines then
            println (" WARNING: the driven I/O APIC does not serve GSI 0; legacy lines refused");
        end if;
    end Set_IO_APIC;

    ---------------------------------------------------------------------------
    -- Route
    ---------------------------------------------------------------------------
    procedure Route
      (Vector   : Line_Vector;
       Owner    : Owner_Word;
       CPU      : ABI.Route_CPU;
       Trigger  : ABI.Trigger_Mode;
       Polarity : ABI.Pin_Polarity;
       Outcome  : out ABI.Route_Outcome)
    is
        Result   : Policy.Route_Result;
        Action   : Policy.Hardware_Action;
        Was_Here : Boolean;
    begin
        Spinlocks.enterCriticalSection (Lines_Lock);
        Was_Here := Policy.Is_Owner (Lines (Vector), Owner);
        if Controller_Base = System.Null_Address then
            --  The 8259: edge lines only (no per-line hold across an
            --  acknowledgement here).
            if Trigger = ABI.Level then
                Outcome := ABI.Level_Needs_IO_APIC;
            else
                Policy.Route (Lines (Vector), Owner, Trigger, Polarity, Result, Action);
                case Result is
                    when Policy.Routed =>
                        Pic.enableIRQ (InterruptNumbers.x86Interrupt (Vector));
                        Outcome := ABI.Routed;
                    when Policy.Owners_Full   => Outcome := ABI.Owners_Full;
                    when Policy.Mode_Conflict => Outcome := ABI.Mode_Conflict;
                end case;
            end if;
        elsif not Serves_Lines then
            Outcome := ABI.No_Controller;
        elsif ABI.Input_Of (Vector) >= Input_Count then
            Outcome := ABI.Input_Absent;
        else
            Policy.Route (Lines (Vector), Owner, Trigger, Polarity, Result, Action);
            case Result is
                when Policy.Routed =>
                    Program (Vector, CPU, Trigger, Polarity,
                             Masked => Action = Policy.Program_Masked);
                    Outcome := ABI.Routed;
                when Policy.Owners_Full   => Outcome := ABI.Owners_Full;
                when Policy.Mode_Conflict => Outcome := ABI.Mode_Conflict;
            end case;
        end if;
        if Outcome = ABI.Routed and then not Was_Here then
            for S in Policy.Owner_Slot loop
                if Lines (Vector).Owners (S) = Owner then
                    Targets (Vector, S) := Unbound_Target;
                    Pending (Vector, S) := False;
                end if;
            end loop;
        end if;
        Spinlocks.exitCriticalSection (Lines_Lock);
    end Route;

    ---------------------------------------------------------------------------
    -- Bind_Notification
    ---------------------------------------------------------------------------
    procedure Bind_Notification
      (Vector      : Line_Vector;
       Owner       : Owner_Word;
       Target      : Notification_Target;
       Accepted    : out Boolean;
       Was_Pending : out Boolean)
    is
    begin
        Accepted := False;
        Was_Pending := False;
        Spinlocks.enterCriticalSection (Lines_Lock);
        for S in Policy.Owner_Slot loop
            if Lines (Vector).Owners (S) = Owner then
                Targets (Vector, S) := Target;
                Was_Pending := Pending (Vector, S) and then Target.Bound;
                Pending (Vector, S) := False;
                Accepted := True;
                exit;
            end if;
        end loop;
        Spinlocks.exitCriticalSection (Lines_Lock);
    end Bind_Notification;

    ---------------------------------------------------------------------------
    -- Deliver
    ---------------------------------------------------------------------------
    procedure Deliver (Vector : Line_Vector; Targets : out Target_List) is
        Action   : Policy.Hardware_Action;
        Dispatch : Boolean;
    begin
        Targets := (others => Unbound_Target);
        Spinlocks.enterCriticalSection (Lines_Lock);
        Policy.Deliver (Lines (Vector), Action, Dispatch);
        Apply (Vector, Action);
        if Dispatch then
            for S in Policy.Owner_Slot loop
                if Lines (Vector).Owners (S) /= Policy.No_Owner then
                    if Interrupt_Lines.Targets (Vector, S).Bound then
                        Targets (S) := Interrupt_Lines.Targets (Vector, S);
                    else
                        Pending (Vector, S) := True;
                    end if;
                end if;
            end loop;
        end if;
        Spinlocks.exitCriticalSection (Lines_Lock);
    end Deliver;

    ---------------------------------------------------------------------------
    -- Signal
    ---------------------------------------------------------------------------
    procedure Signal (Targets : Target_List) is
    begin
        for T of Targets loop
            if T.Bound then
                Process.Notifications.Signal_Kernel
                  ((Bound => True, Id => T.Id, Gen => T.Gen, Badge => T.Badge),
                   From_IRQ => True);
            end if;
        end loop;
    end Signal;

    ---------------------------------------------------------------------------
    -- Acknowledge
    ---------------------------------------------------------------------------
    procedure Acknowledge
      (Vector    : Line_Vector;
       Owner     : Owner_Word;
       Accepted  : out Boolean;
       Delivered : out ABI.Delivery_Count)
    is
        Action : Policy.Hardware_Action;
    begin
        Spinlocks.enterCriticalSection (Lines_Lock);
        Policy.Acknowledge (Lines (Vector), Owner, Accepted, Action);
        Apply (Vector, Action);
        Delivered := Lines (Vector).Delivered;
        Spinlocks.exitCriticalSection (Lines_Lock);
    end Acknowledge;

    ---------------------------------------------------------------------------
    -- Release_Process
    ---------------------------------------------------------------------------
    procedure Release_Process (Owner : Owner_Word) is
        Action : Policy.Hardware_Action;
    begin
        Spinlocks.enterCriticalSection (Lines_Lock);
        for Vector in Line_Vector loop
            for S in Policy.Owner_Slot loop
                if Lines (Vector).Owners (S) = Owner then
                    Targets (Vector, S) := Unbound_Target;
                    Pending (Vector, S) := False;
                end if;
            end loop;
            Policy.Release (Lines (Vector), Owner, Action);
            Apply (Vector, Action);
        end loop;
        Spinlocks.exitCriticalSection (Lines_Lock);
    end Release_Process;

    type Lines_Wire_State is record
        Lines_Data      : Line_Table;
        Targets_Data    : Line_Targets;
        Pending_Data    : Line_Pending;
        Controller_Phys : Unsigned_64;
        Serves          : Boolean;
        Inputs          : Natural;
    end record;

    function Hot_Swap_State_Bytes return Unsigned_64 is
      (Unsigned_64 (Lines_Wire_State'Size / System.Storage_Unit));

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        Need : constant Unsigned_64 := Hot_Swap_State_Bytes;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        declare
            Wire : Lines_Wire_State with Import, Address => Dest;
        begin
            Wire.Lines_Data      := Lines;
            Wire.Targets_Data    := Targets;
            Wire.Pending_Data    := Pending;
            Wire.Controller_Phys :=
              (if Controller_Base = System.Null_Address then 0
               else Unsigned_64 (Virtmem.V2P (Controller_Base)));
            Wire.Serves          := Serves_Lines;
            Wire.Inputs          := Input_Count;
        end;
        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
            return;
        end if;
        Spinlocks.Initialize (Lines_Lock);
        declare
            Wire : Lines_Wire_State with Import, Address => Src;
        begin
            Lines           := Wire.Lines_Data;
            Targets         := Wire.Targets_Data;
            Pending         := Wire.Pending_Data;
            Controller_Base :=
              (if Wire.Controller_Phys = 0 then System.Null_Address
               else Virtmem.P2Va (Virtmem.PhysAddress (Wire.Controller_Phys)));
            Serves_Lines    := Wire.Serves;
            Input_Count     := Wire.Inputs;
        end;
        OK := True;
    end Adopt_Hot_Swap_State;

end Interrupt_Lines;
