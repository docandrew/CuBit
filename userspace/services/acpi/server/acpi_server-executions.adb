-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The executions acpi.svc runs, and which runs next.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server_Platform;

package body ACPI_Server.Executions with SPARK_Mode is

    use type AML.Exceptions.Exception_Kind;
    use type AML.Execution_Index;

    --  An execution's life: Free; Queued (submitted, not started); Started
    --  (its evaluation under way: running or blocked); Done (ended, its
    --  result waiting for Take).
    type Phase is (Free, Queued, Started, Done);

    type Entry_State is record
        Phase    : Executions.Phase := Free;
        Item     : Request;
        Since    : AML.Word := 0;        --  when it was queued, or last blocked: who waited longest
        Result   : Core.Value := Core.Uninitialized_Value;
        Outcome  : Status := AML.Exceptions.Ok;
    end record;

    type Entry_Array is array (Slot) of Entry_State;

    --  The executions' control states (each a few hundred KB, zeroed, so
    --  they cost the image nothing).
    type Machine_Array is array (Slot) of Machine.Execution;

    Entries : Entry_Array;
    Runs    : Machine_Array;

    --  The one whose turn ran out, which goes on before any other.
    Current : Slot_Index := No_Slot;

    --  A counter that orders who waited longest.
    Clock : AML.Word := 0;

    function Tick return AML.Word is (Clock);

    procedure Advance is
    begin
        if Clock < AML.Word'Last then
            Clock := Clock + 1;
        end if;
    end Advance;

    procedure Initialize (Result : out Status) is
    begin
        for I in Slot loop
            Runs (I).Id := I;
        end loop;

        Machine.Initialize (Data, Runs (Slot'First), Result);
    end Initialize;

    procedure Add_Table (Table : Machine.Text.Byte_String; Handle : out Core.Object_Index; Result : out Status) is
    begin
        Machine.Install_Table (Data, Table, Handle, Result);
    end Add_Table;

    procedure Submit (Item : Request; Taken : out Slot_Index) is
    begin
        Taken := No_Slot;

        for I in Slot loop
            if Entries (I).Phase = Free then
                Advance;
                Entries (I) := (Phase => Queued, Item => Item, Since => Tick, others => <>);
                Taken := I;
                return;
            end if;
        end loop;
    end Submit;

    --  Whether the execution in I could go on now.
    function Can_Run (I : Slot; Now : AML.Word) return Boolean is
        (case Entries (I).Phase is
             when Queued  => True,
             when Started =>
                 not Machine.Blocked (Runs (I))
                 or else (if Machine.On_Region (Runs (I))
                          then ACPI_Server_Platform.Ready (Machine.Region_Space (Runs (I)))
                          else Machine.Can_Go_On (Data, Runs (I), Now)),
             when others  => False);

    --  The one to run next, by kind, then by who waited longest.
    function Next (Now : AML.Word) return Slot_Index is
        Best : Slot_Index := No_Slot;
    begin
        for I in Slot loop
            if Can_Run (I, Now)
              and then (Best = No_Slot
                        or else Entries (I).Item.Kind < Entries (Best).Item.Kind
                        or else (Entries (I).Item.Kind = Entries (Best).Item.Kind
                                 and then Entries (I).Since < Entries (Best).Since))
            then
                Best := I;
            end if;
        end loop;

        return Best;
    end Next;

    --  What a turn left: ended, its turn ran out (Current), or blocked.
    procedure Settle (I : Slot; Item : in out Core.Value; Outcome : Status) is
    begin
        if Outcome /= AML.Exceptions.Ok or else Machine.Idle (Runs (I)) then
            Entries (I).Phase := Done;
            Entries (I).Result := Item;
            Entries (I).Outcome := Outcome;
            Item := Core.Uninitialized_Value;
            Current := No_Slot;
        elsif Machine.Blocked (Runs (I)) then
            Advance;
            Entries (I).Since := Tick;
            Current := No_Slot;
        else
            Current := I;
        end if;
    end Settle;

    procedure Step (Fuel : Natural; Ran : out Boolean) is
        Now     : constant AML.Word := ACPI_Server_Platform.Read_Timer;
        Chosen  : constant Slot_Index := (if Current /= No_Slot then Current else Next (Now));
        Item    : Core.Value := Core.Uninitialized_Value;
        Outcome : Status := AML.Exceptions.Ok;
    begin
        Ran := Chosen /= No_Slot;

        if Chosen = No_Slot then
            return;
        end if;

        if Entries (Chosen).Phase = Queued then
            Entries (Chosen).Phase := Started;

            case Entries (Chosen).Item.Does is
                when Evaluate_Node =>
                    if Entries (Chosen).Item.Node = Core.No_Node then
                        Outcome := AML.Exceptions.Not_Found;
                    else
                        Machine.Evaluate
                            (Data, Runs (Chosen), Entries (Chosen).Item.Node, Entries (Chosen).Item.Args,
                             Entries (Chosen).Item.Count, Fuel, Item, Outcome);
                    end if;

                when Load_Code =>
                    if Entries (Chosen).Item.Table = Core.No_Object then
                        Outcome := AML.Exceptions.Not_Found;
                    else
                        Machine.Load_Installed (Data, Runs (Chosen), Entries (Chosen).Item.Table, Fuel, Outcome);
                    end if;
            end case;
        else
            Machine.Resume (Data, Runs (Chosen), Fuel, Item, Outcome);
        end if;

        Settle (Chosen, Item, Outcome);
    end Step;

    function Ended (Item : Slot) return Boolean is
        (Entries (Item).Phase = Done);

    procedure Take (Item : Slot; Result : out Core.Value; Outcome : out Status) is
    begin
        Result := Entries (Item).Result;
        Outcome := Entries (Item).Outcome;
        Entries (Item) := (others => <>);
    end Take;

    procedure Release (Item : in out Core.Value) is
    begin
        Machine.Release (Data, Item);
    end Release;

    function Next_Wake return AML.Word is
        Earliest : AML.Word := AML.Word'Last;
    begin
        for I in Slot loop
            if Entries (I).Phase = Started and then Machine.Blocked (Runs (I))
              and then not Machine.On_Region (Runs (I))
            then
                Earliest := AML.Word'Min (Earliest, Machine.Wake_Time (Runs (I)));
            end if;
        end loop;

        return Earliest;
    end Next_Wake;

end ACPI_Server.Executions;
