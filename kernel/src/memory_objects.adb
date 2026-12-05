-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Memory_Objects - implementation (decisions only; no locks, no tables).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Memory_Objects with SPARK_Mode is

    procedure Create (O : out Object; Gen : Generation; Pages : Page_Count;
                      Rights : CapabilityRights; Result : out Create_Result) is
    begin
        if Gen <= Generation_Limit - 1 then
            O := (State => Live, Gen => Gen, Pages => Pages, Sealed => False,
                  Creator_Live => True, Handles => 1,
                  Writers => Bit (Rights (RIGHT_WRITE)), Adopters => 0,
                  Attached => 0, Read_Attached => 0, Writable_Attached => 0, Exec_Attached => 0,
                  Retiring_Marked => 0, Mapped_By => No_Holders, Released => False);
            Result := Created;
        else
            O := (State => Ended, Gen => Gen, Pages => Pages, Sealed => False,
                  Creator_Live => True, Handles => 0, Writers => 0, Adopters => 0,
                  Attached => 0, Read_Attached => 0, Writable_Attached => 0, Exec_Attached => 0,
                  Retiring_Marked => 0, Mapped_By => No_Holders, Released => True);
            Result := Generation_Exhausted;
        end if;
    end Create;

    procedure Copy_Counted (O : in out Object; Gen : Generation; Writable : Boolean) is
    begin
        if Current (O, Gen) then
            O.Handles := O.Handles + 1;
            O.Writers := O.Writers + Bit (Writable);
        end if;
    end Copy_Counted;

    -- The generation advances and every capability goes stale: Ending.
    procedure Begin_Ending (O : in out Object)
    with Pre  => O.State = Live and then O.Gen <= Generation_Limit - 1,
         Post => O = (O'Old with delta State => Ending, Gen => O'Old.Gen + 1,
                                       Handles => 0, Writers => 0, Adopters => 0)
    is
    begin
        O.State := Ending;
        O.Gen := O.Gen + 1;
        O.Handles := 0;
        O.Writers := 0;
        O.Adopters := 0;
    end Begin_Ending;

    procedure Close (O : in out Object; Gen : Generation; Writable, Adopted : Boolean;
                     Result : out Close_Result) is
        Was_Releasable : constant Boolean := Releasable (O);
    begin
        Result := (others => False);
        if not Current (O, Gen) then
            return;
        end if;
        Result.Counted := True;
        O.Handles := O.Handles - 1;
        O.Writers := O.Writers - Bit (Writable);
        O.Adopters := O.Adopters - Bit (Adopted);
        if not O.Creator_Live and then Adopted and then O.Adopters = 0 then
            Begin_Ending (O);
            Result.Began_Ending := True;
        end if;
        Result.Release := Releasable (O) and then not Was_Releasable;
        O.Released := Result.Release;
    end Close;

    procedure Adopt (O : in out Object; Gen : Generation; Already, Reserved : Boolean;
                     Result : out Adopt_Result) is
    begin
        if not Current (O, Gen) then
            Result := Stale;
        elsif Already then
            Result := Already_Adopted;
        elsif not Reserved then
            Result := Not_Reserved;
        else
            O.Adopters := O.Adopters + 1;
            Result := Adopted;
        end if;
    end Adopt;

    procedure Unadopt (O : in out Object; Gen : Generation; Result : out Close_Result) is
    begin
        Result := (others => False);
        if not Current (O, Gen) then
            return;
        end if;
        Result.Counted := True;
        if not O.Creator_Live and then O.Adopters = 1 then
            Begin_Ending (O);
            Result.Began_Ending := True;
        else
            O.Adopters := O.Adopters - 1;
        end if;
    end Unadopt;

    procedure Creator_Exit (O : in out Object; Began_Ending : out Boolean) is
    begin
        Began_Ending := O.State = Live and then O.Adopters = 0;
        O.Creator_Live := False;
        if Began_Ending then
            Begin_Ending (O);
        end if;
    end Creator_Exit;

    procedure Note_Exit_Accounting
      (O        : Object;
       Creator  : Creator_Id;
       Exiting  : Valid_Exiting_Id;
       Mode     : Freeing_Mode;
       Deferred : in out Boolean)
    is
    begin
        if Creator_Matches (Creator, Exiting)
          and then (Mode = Async_Reaper or else not O.Released)
        then
            Deferred := True;
        end if;
    end Note_Exit_Accounting;

    procedure Revoke (O : in out Object; Gen : Generation; Rights : CapabilityRights;
                      Adopter : Boolean;
                      Result : out Revoke_Result; Began_Ending : out Boolean) is
    begin
        Began_Ending := False;
        if not Current (O, Gen) then
            Result := Stale;
        elsif not Rights (RIGHT_REVOKE) then
            Result := Rights_Refused;
        elsif O.Gen >= Generation_Limit - 1 then
            Result := Epoch_Exhausted;
        else
            Result := Revoked;
            if not O.Creator_Live and then not Adopter then
                Begin_Ending (O);
                Began_Ending := True;
            else
                O.Gen := O.Gen + 1;
                O.Handles := 1;
                O.Writers := Bit (Rights (RIGHT_WRITE));
                O.Adopters := Bit (Adopter);
            end if;
        end if;
    end Revoke;

    procedure End_Object (O : in out Object) is
    begin
        Begin_Ending (O);
    end End_Object;

    procedure End_For_Domain_Teardown
      (O            : in out Object;
       Began_Ending : out Boolean)
    is
    begin
        if O.State = Live then
            Begin_Ending (O);
            Began_Ending := True;
        else
            Began_Ending := False;
        end if;
    end End_For_Domain_Teardown;

    procedure Finish_Ending (O : in out Object) is
    begin
        if O.State = Ending and then O.Retiring_Marked = 0 then
            O.State := Ended;
        end if;
    end Finish_Ending;

    procedure Release_Ended (O : in out Object; Release : out Boolean) is
    begin
        Release := O.State = Ended and then Releasable (O);
        O.Released := Release;
    end Release_Ended;

    procedure Seal (O : in out Object; Gen : Generation; Rights : CapabilityRights;
                    Authority_Current : Boolean; Result : out Seal_Result) is
    begin
        if not Current (O, Gen) then
            Result := Stale;
        elsif not (Rights (RIGHT_WRITE) and then Rights (RIGHT_EXECUTE)) then
            Result := Rights_Refused;
        elsif not Authority_Current then
            Result := Not_Authorized;
        elsif O.Sealed then
            Result := Already_Sealed;
        elsif O.Writable_Attached > 0 then
            Result := Writable_Mapped;
        else
            O.Sealed := True;
            Result := Sealed_Now;
        end if;
    end Seal;

    procedure Quarantine (O : in out Object) is
    begin
        O.State := Quarantined;
        O.Handles := 0;
        O.Writers := 0;
        O.Adopters := 0;
    end Quarantine;

    procedure Map_Begin (O : in out Object; Gen : Generation; Rights : CapabilityRights;
                         Mode : Mapping_Mode; Holder : Holder_Id;
                         M : out Mapping; Result : out Map_Result) is
    begin
        M := (Phase => Gone, Mode => Map_Read, Holder => 0, Gen => 1,
              Marked => False, Detached => False);
        if not Current (O, Gen) then
            Result := Stale;
        elsif not Permits (Rights, Mode) then
            Result := Rights_Refused;
        elsif Mode = Map_Read_Write and then O.Sealed then
            Result := Sealed_Refused;
        elsif Mode = Map_Read_Execute and then not O.Sealed then
            Result := Not_Sealed;
        elsif O.Mapped_By (Holder) then
            Result := Already_Mapped;
        else
            O.Attached := O.Attached + 1;
            O.Read_Attached := O.Read_Attached + Bit (Mode = Map_Read);
            O.Writable_Attached := O.Writable_Attached + Bit (Mode = Map_Read_Write);
            O.Exec_Attached := O.Exec_Attached + Bit (Mode = Map_Read_Execute);
            O.Mapped_By (Holder) := True;
            M := (Phase => Installing, Mode => Mode, Holder => Holder, Gen => O.Gen,
                  Marked => False, Detached => False);
            Result := Mapped;
        end if;
    end Map_Begin;

    procedure Map_Done (M : in out Mapping) is
    begin
        if M.Phase = Installing then
            M.Phase := (if M.Marked or else M.Detached then Retiring else Live_Mapping);
        end if;
    end Map_Done;

    procedure Mark (O : in out Object; M : in out Mapping; Own : Boolean;
                    Marked_Now : out Boolean) is
    begin
        Marked_Now := Attached (M) and then not M.Marked and then M.Gen /= O.Gen
                      and then not Own;
        if Marked_Now then
            M.Marked := True;
            if M.Phase = Live_Mapping then
                M.Phase := Retiring;
            end if;
            O.Retiring_Marked := O.Retiring_Marked + 1;
        end if;
    end Mark;

    procedure Lemma_Domain_Teardown_Overrides_Adoption
      (O            : in out Object;
       M            : in out Mapping;
       Began_Ending : out Boolean;
       Marked_Now   : out Boolean)
    is
    begin
        End_For_Domain_Teardown (O, Began_Ending);
        Mark (O, M, Own => False, Marked_Now => Marked_Now);
    end Lemma_Domain_Teardown_Overrides_Adoption;

    procedure Restamp_Own (O : Object; M : in out Mapping) is
    begin
        M.Gen := O.Gen;
    end Restamp_Own;

    procedure Detach (M : in out Mapping; Closed : Boolean) is
    begin
        if Attached (M) then
            M.Phase := Retiring;
            M.Detached := M.Detached or else Closed;
        end if;
    end Detach;

    procedure Install_Chunk (P : in out Progress; K : Chunk; First, Count : out Page_Total;
                             Stopped : out Boolean) is
    begin
        First := P.Installed;
        Count := 0;
        Stopped := P.Pass /= None;
        if not Stopped then
            Count := Natural'Min (K, P.Pages - P.Installed);
            P.Installed := P.Installed + Count;
        end if;
    end Install_Chunk;

    procedure Deliver_Mark (P : in out Progress) is
    begin
        if P.Pass = None then
            P.Pass := Swap;
        end if;
    end Deliver_Mark;

    procedure Deliver_Unmap (P : in out Progress) is
    begin
        case P.Pass is
            when None  => P.Pass := Clear;
            when Swap  => P.Unmap_After := True;
            when Clear => null;
        end case;
    end Deliver_Unmap;

    procedure Retire_Chunk (P : in out Progress; K : Chunk; Begun : Round_Number;
                            First, Count : out Page_Total) is
    begin
        First := P.Cursor;
        Count := 0;
        if P.Cursor < P.Installed then
            Count := Natural'Min (K, P.Installed - P.Cursor);
            P.Cursor := P.Cursor + Count;
            P.Edited := Begun;
        elsif P.Pass = Swap and then P.Unmap_After then
            P.Pass := Clear;
            P.Cursor := 0;
            P.Unmap_After := False;
        end if;
    end Retire_Chunk;

    procedure Finalize (O : in out Object; M : in out Mapping; P : Progress;
                        Completed : Round_Number; Result : out Finalize_Result;
                        Release : out Boolean) is
        Was_Releasable : constant Boolean := Releasable (O);
    begin
        Release := False;
        if not Attached (M) then
            Result := Already_Final;
        elsif not (Pass_Done (P) and then Covered (P, Completed)) then
            Result := Not_Yet;
        else
            O.Attached := O.Attached - 1;
            O.Read_Attached := O.Read_Attached - Bit (M.Mode = Map_Read);
            O.Writable_Attached := O.Writable_Attached - Bit (M.Mode = Map_Read_Write);
            O.Exec_Attached := O.Exec_Attached - Bit (M.Mode = Map_Read_Execute);
            O.Retiring_Marked := O.Retiring_Marked - Bit (M.Marked);
            O.Mapped_By (M.Holder) := False;
            M.Marked := False;
            M.Detached := False;
            if P.Pass = Swap then
                M.Phase := Swapped;
                Result := Rehomed;
            else
                M.Phase := Gone;
                Result := Gone_Now;
            end if;
            Release := Releasable (O) and then not Was_Releasable;
            O.Released := Release;
        end if;
    end Finalize;

    procedure Finalize_Rehomed (M : in out Mapping; P : Progress; Completed : Round_Number;
                                Result : out Finalize_Result) is
    begin
        if M.Phase /= Swapped then
            Result := Already_Final;
        elsif not (P.Pass = Clear and then Pass_Done (P) and then Covered (P, Completed)) then
            Result := Not_Yet;
        else
            M.Phase := Gone;
            Result := Gone_Now;
        end if;
    end Finalize_Rehomed;

    function With_Param (C : Capability; Pages : Pages_Word; Slot : Mapping_Slot)
      return Capability
    is
        Param : constant Unsigned_64 := Param_Of (Pages, Slot);
        Result : constant Capability :=
          (C with delta object => (ref => C.object.ref, param => Param));
    begin
        pragma Assert (Result.object.param mod Half = Pages);
        pragma Assert (Result.object.param / Half = Unsigned_64 (Slot));
        return Result;
    end With_Param;

end Memory_Objects;
