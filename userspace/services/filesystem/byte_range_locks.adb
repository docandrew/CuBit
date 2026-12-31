package body Byte_Range_Locks with SPARK_Mode is

   procedure Find_Free_Lock
     (T     : Table;
      Slot  : out Lock_Slot;
      Found : out Boolean)
   with Post => (if Found then not T.Locks (Slot).Active)
   is
   begin
      Slot := Lock_Slot'First;
      Found := False;
      for I in Lock_Slot loop
         if not T.Locks (I).Active then
            Slot := I;
            Found := True;
            return;
         end if;
      end loop;
   end Find_Free_Lock;

   function Has_Free_Locks (T : Table; Needed : Positive) return Boolean is
      Count : Natural := 0;
   begin
      for I in Lock_Slot loop
         pragma Loop_Invariant (Count <= I - Lock_Slot'First);
         pragma Loop_Invariant (Count < Needed);
         if not T.Locks (I).Active then
            Count := Count + 1;
            if Count >= Needed then
               return True;
            end if;
         end if;
      end loop;
      return False;
   end Has_Free_Locks;

   procedure Stop_Waiting (T : in out Table; Slot : Wait_Slot)
   with Pre  => Consistent (T),
        Post => Consistent (T)
                and then not T.Waiters (Slot).Waiting
                and then T.Locks = T'Old.Locks
                and then (for all W in Wait_Slot =>
                            (if W /= Slot then T.Waiters (W) = T'Old.Waiters (W)))
   is
   begin
      if T.Waiters (Slot).Waiting then
         T.Waiters (Slot).Waiting := False;
         if T.Waiting_Count > 0 then
            T.Waiting_Count := T.Waiting_Count - 1;
         end if;
      end if;
   end Stop_Waiting;

   --  True if any existing lock of (Owner, Object) strictly contains [Start, Stop)
   --  and would therefore split into two entries when cleared.
   function Would_Split
     (T      : Table;
      Owner  : Owner_ID;
      Object : Object_Key;
      Start  : Byte_Offset;
      Stop   : Byte_Offset) return Boolean
   is
   begin
      for I in Lock_Slot loop
         if T.Locks (I).Active
           and then T.Locks (I).Owner = Owner
           and then T.Locks (I).Object = Object
           and then T.Locks (I).Start < Start
           and then Stop < T.Locks (I).Stop
         then
            return True;
         end if;
      end loop;
      return False;
   end Would_Split;

   --  Remove or trim/split every lock of (Owner, Object) overlapping [Start, Stop).
   --  Preserves all other owners' locks and leaves no (Owner, Object) lock
   --  overlapping [Start, Stop).
   procedure Clear_Range
     (T       : in out Table;
      Owner   : Owner_ID;
      Object  : Object_Key;
      Start   : Byte_Offset;
      Stop    : Byte_Offset;
      Cleared : out Boolean;
      OK      : out Boolean)
   with Pre  => Consistent (T) and then Owner /= No_Owner and then Start < Stop,
        Post => Consistent (T)
                and then (for all I in Lock_Slot =>
                            (if T.Locks (I).Active and then T.Locks (I).Owner /= Owner
                             then T.Locks (I) = T'Old.Locks (I)))
                and then (for all I in Lock_Slot =>
                            (if T'Old.Locks (I).Active and then T'Old.Locks (I).Owner /= Owner
                             then T.Locks (I) = T'Old.Locks (I)))
                and then (if OK then
                            (for all I in Lock_Slot =>
                               not (T.Locks (I).Active
                                    and then T.Locks (I).Owner = Owner
                                    and then T.Locks (I).Object = Object
                                    and then Overlaps (T.Locks (I).Start, T.Locks (I).Stop,
                                                       Start, Stop))))
   is
      Split_Slot : Lock_Slot := Lock_Slot'First;
      Have_Split : Boolean := False;
   begin
      Cleared := False;
      if Would_Split (T, Owner, Object, Start, Stop) then
         Find_Free_Lock (T, Split_Slot, Have_Split);
         if not Have_Split then
            OK := False;
            return;
         end if;
      end if;

      OK := True;
      for I in Lock_Slot loop
         if T.Locks (I).Active
           and then T.Locks (I).Owner = Owner
           and then T.Locks (I).Object = Object
           and then Overlaps (T.Locks (I).Start, T.Locks (I).Stop, Start, Stop)
         then
            Cleared := True;
            if Start <= T.Locks (I).Start and then T.Locks (I).Stop <= Stop then
               T.Locks (I).Active := False;
            elsif T.Locks (I).Start < Start and then Stop < T.Locks (I).Stop then
               --  At most one entry of (Owner, Object) can strictly contain [Start, Stop)
               --  because same-owner entries on Object are pairwise disjoint.
               declare
                  Right_Stop : constant Byte_Offset := T.Locks (I).Stop;
                  Right_Held : constant Lock_Mode := T.Locks (I).Held;
                  Free_Idx   : Lock_Slot := Split_Slot;
                  Got_Free   : Boolean := Have_Split and then not T.Locks (Split_Slot).Active;
               begin
                  if not Got_Free then
                     Find_Free_Lock (T, Free_Idx, Got_Free);
                  end if;
                  --  [Stop, Right_Stop) is a strict subrange of T.Locks(I), so by
                  --  Consistent(T) no other slot of (Owner, Object) overlaps it, and
                  --  any other owner overlapping it must be Shared (with Right_Held = Shared).
                  pragma Assert
                    (for all K in Lock_Slot =>
                       (if K /= I and then T.Locks (K).Active
                           and then T.Locks (K).Object = Object
                           and then Overlaps (T.Locks (K).Start, T.Locks (K).Stop, Stop, Right_Stop)
                        then T.Locks (K).Owner /= Owner
                             and then T.Locks (K).Held = Shared
                             and then Right_Held = Shared));
                  T.Locks (I).Stop := Start;
                  if Got_Free then
                     if Free_Idx = Split_Slot then
                        Have_Split := False;
                     end if;
                     T.Locks (Free_Idx) :=
                       (Active => True,
                        Owner  => Owner,
                        Object => Object,
                        Start  => Stop,
                        Stop   => Right_Stop,
                        Held   => Right_Held);
                  end if;
               end;
            elsif T.Locks (I).Start < Start then
               T.Locks (I).Stop := Start;
            else
               T.Locks (I).Start := Stop;
            end if;
         end if;
         pragma Loop_Invariant (Consistent (T));
         pragma Loop_Invariant
           (for all K in Lock_Slot =>
              (if T.Locks (K).Active and then T.Locks (K).Owner /= Owner
               then T.Locks (K) = T'Loop_Entry.Locks (K)));
         pragma Loop_Invariant
           (for all K in Lock_Slot =>
              (if T'Loop_Entry.Locks (K).Active and then T'Loop_Entry.Locks (K).Owner /= Owner
               then T.Locks (K) = T'Loop_Entry.Locks (K)));
         pragma Loop_Invariant
           (for all K in Lock_Slot'First .. I =>
              not (T.Locks (K).Active
                   and then T.Locks (K).Owner = Owner
                   and then T.Locks (K).Object = Object
                   and then Overlaps (T.Locks (K).Start, T.Locks (K).Stop, Start, Stop)));
      end loop;
   end Clear_Range;

   --  Insert (Owner, Object, [Start, Stop), Wanted) after Clear_Range,
   --  coalescing with at most one left-adjacent and one right-adjacent
   --  same-mode entry of (Owner, Object).
   procedure Apply_Lock
     (T      : in out Table;
      Owner  : Owner_ID;
      Object : Object_Key;
      Start  : Byte_Offset;
      Stop   : Byte_Offset;
      Wanted : Lock_Mode;
      OK     : out Boolean)
   with Pre  => Consistent (T)
                and then Owner /= No_Owner
                and then Start < Stop
                and then Compatible (T, Owner, Object, Start, Stop, Wanted),
        Post => Consistent (T)
   is
      Cleared    : Boolean;
      pragma Warnings (Off, Cleared);
      New_Start  : Byte_Offset := Start;
      New_Stop   : Byte_Offset := Stop;
      Left_Idx   : Lock_Slot := Lock_Slot'First;
      Right_Idx  : Lock_Slot := Lock_Slot'First;
      Have_Left  : Boolean := False;
      Have_Right : Boolean := False;
      Target     : Lock_Slot;
      Have_Slot  : Boolean;
   begin
      --  Up-front space check: worst case is 1 split + 1 new entry (2 free slots),
      --  or 1 free slot if no split occurs (or 0 if we reuse an overwritten/adjacent entry).
      declare
         Splits : constant Boolean := Would_Split (T, Owner, Object, Start, Stop);
      begin
         if Splits and then not Has_Free_Locks (T, 2) then
            OK := False;
            return;
         elsif not Splits and then not Has_Free_Locks (T, 1) then
            --  Check if at least one existing entry will be fully covered or coalesced.
            declare
               Reusable : Boolean := False;
            begin
               for I in Lock_Slot loop
                  if T.Locks (I).Active
                    and then T.Locks (I).Owner = Owner
                    and then T.Locks (I).Object = Object
                    and then ((Start <= T.Locks (I).Start and then T.Locks (I).Stop <= Stop)
                              or else (T.Locks (I).Held = Wanted
                                       and then (T.Locks (I).Stop = Start
                                                 or else T.Locks (I).Start = Stop)))
                  then
                     Reusable := True;
                     exit;
                  end if;
               end loop;
               if not Reusable then
                  OK := False;
                  return;
               end if;
            end;
         end if;
      end;

      Clear_Range (T, Owner, Object, Start, Stop, Cleared, OK);
      if not OK then
         return;
      end if;

      --  Find adjacent same-mode entries to coalesce with.
      for I in Lock_Slot loop
         if T.Locks (I).Active
           and then T.Locks (I).Owner = Owner
           and then T.Locks (I).Object = Object
           and then T.Locks (I).Held = Wanted
         then
            if not Have_Left and then T.Locks (I).Stop = Start then
               Have_Left := True;
               Left_Idx := I;
               New_Start := T.Locks (I).Start;
            elsif not Have_Right and then T.Locks (I).Start = Stop then
               Have_Right := True;
               Right_Idx := I;
               New_Stop := T.Locks (I).Stop;
            end if;
         end if;
         pragma Loop_Invariant (Consistent (T));
         pragma Loop_Invariant (New_Start <= Start and then Stop <= New_Stop);
         pragma Loop_Invariant
           (if Have_Left then
              T.Locks (Left_Idx).Active
              and then T.Locks (Left_Idx).Owner = Owner
              and then T.Locks (Left_Idx).Object = Object
              and then T.Locks (Left_Idx).Held = Wanted
              and then T.Locks (Left_Idx).Start = New_Start
              and then T.Locks (Left_Idx).Stop = Start
            else New_Start = Start);
         pragma Loop_Invariant
           (if Have_Right then
              T.Locks (Right_Idx).Active
              and then T.Locks (Right_Idx).Owner = Owner
              and then T.Locks (Right_Idx).Object = Object
              and then T.Locks (Right_Idx).Held = Wanted
              and then T.Locks (Right_Idx).Start = Stop
              and then T.Locks (Right_Idx).Stop = New_Stop
            else New_Stop = Stop);
      end loop;

      --  Prove before clearing Left_Idx/Right_Idx that [New_Start, New_Stop)
      --  is disjoint from all other locks of (Owner, Object) and compatible
      --  with all locks of other owners (each sub-interval [New_Start, Start),
      --  [Start, Stop), [Stop, New_Stop) satisfies these properties).
      pragma Assert
        (for all K in Lock_Slot =>
           (if T.Locks (K).Active and then T.Locks (K).Object = Object
               and then (not Have_Left or else K /= Left_Idx)
               and then (not Have_Right or else K /= Right_Idx)
               and then Overlaps (T.Locks (K).Start, T.Locks (K).Stop, New_Start, New_Stop)
            then T.Locks (K).Owner /= Owner
                 and then Wanted = Shared
                 and then T.Locks (K).Held = Shared));

      if Have_Left then
         T.Locks (Left_Idx).Active := False;
      end if;
      if Have_Right then
         T.Locks (Right_Idx).Active := False;
      end if;

      Find_Free_Lock (T, Target, Have_Slot);
      if not Have_Slot then
         OK := False;
         return;
      end if;

      pragma Assert
        (for all K in Lock_Slot =>
           (if T.Locks (K).Active and then T.Locks (K).Object = Object
               and then Overlaps (T.Locks (K).Start, T.Locks (K).Stop, New_Start, New_Stop)
            then T.Locks (K).Owner /= Owner
                 and then Wanted = Shared
                 and then T.Locks (K).Held = Shared));

      T.Locks (Target) :=
        (Active => True,
         Owner  => Owner,
         Object => Object,
         Start  => New_Start,
         Stop   => New_Stop,
         Held   => Wanted);
      OK := True;
   end Apply_Lock;

   procedure Query
     (T        : Table;
      Owner    : Owner_ID;
      Object   : Object_Key;
      Start    : Byte_Offset;
      Stop     : Byte_Offset;
      Wanted   : Lock_Mode;
      Conflict : out Boolean;
      Blocker  : out Lock_Entry)
   is
   begin
      Conflict := False;
      Blocker := (others => <>);
      for I in Lock_Slot loop
         if T.Locks (I).Active
           and then T.Locks (I).Object = Object
           and then T.Locks (I).Owner /= Owner
           and then Overlaps (T.Locks (I).Start, T.Locks (I).Stop, Start, Stop)
           and then (Wanted = Exclusive or else T.Locks (I).Held = Exclusive)
         then
            Conflict := True;
            Blocker := T.Locks (I);
            return;
         end if;
         pragma Loop_Invariant
           (for all K in Lock_Slot'First .. I =>
              (if T.Locks (K).Active
                  and then T.Locks (K).Object = Object
                  and then T.Locks (K).Owner /= Owner
                  and then Overlaps (T.Locks (K).Start, T.Locks (K).Stop, Start, Stop)
               then Wanted = Shared and then T.Locks (K).Held = Shared));
      end loop;
   end Query;

   procedure Set_Lock
     (T         : in out Table;
      Owner     : Owner_ID;
      Object    : Object_Key;
      Start     : Byte_Offset;
      Stop      : Byte_Offset;
      Wanted    : Mode;
      Wait      : Boolean;
      Until_At  : Deadline;
      Result    : out Outcome;
      Queued_At : out Wait_Slot;
      Changed   : out Boolean)
   is
      OK : Boolean;
   begin
      Queued_At := Wait_Slot'First;
      Changed := False;
      if Wanted = Unlocked then
         Clear_Range (T, Owner, Object, Start, Stop, Changed, OK);
         Result := (if OK then Granted else No_Space);
         return;
      end if;

      if Compatible (T, Owner, Object, Start, Stop, Wanted) then
         Apply_Lock (T, Owner, Object, Start, Stop, Wanted, OK);
         if OK then
            Result := Granted;
            Changed := True;
         else
            Result := No_Space;
         end if;
         return;
      end if;

      if Wait and then T.Next_Order < Arrival'Last and then T.Waiting_Count < Wait_Capacity then
         for W in Wait_Slot loop
            if not T.Waiters (W).Waiting then
               T.Waiters (W) :=
                 (Waiting  => True,
                  Owner    => Owner,
                  Object   => Object,
                  Start    => Start,
                  Stop     => Stop,
                  Wanted   => Wanted,
                  Order    => T.Next_Order,
                  Until_At => Until_At);
               T.Next_Order := T.Next_Order + 1;
               T.Waiting_Count := T.Waiting_Count + 1;
               Queued_At := W;
               Result := Queued;
               return;
            end if;
         end loop;
      end if;

      Result := Busy;
   end Set_Lock;

   procedure Release_Object
     (T        : in out Table;
      Owner    : Owner_ID;
      Object   : Object_Key;
      Released : out Boolean)
   is
   begin
      Released := False;
      for I in Lock_Slot loop
         if T.Locks (I).Active
           and then T.Locks (I).Owner = Owner
           and then T.Locks (I).Object = Object
         then
            T.Locks (I).Active := False;
            Released := True;
         end if;
         pragma Loop_Invariant (Consistent (T));
         pragma Loop_Invariant
           (for all K in Lock_Slot'First .. I =>
              not (T.Locks (K).Active
                   and then T.Locks (K).Owner = Owner
                   and then T.Locks (K).Object = Object));
      end loop;
   end Release_Object;

   procedure Release_Owner
     (T        : in out Table;
      Owner    : Owner_ID;
      Released : out Boolean)
   is
   begin
      Released := False;
      for I in Lock_Slot loop
         if T.Locks (I).Active and then T.Locks (I).Owner = Owner then
            T.Locks (I).Active := False;
            Released := True;
         end if;
         pragma Loop_Invariant (Consistent (T));
         pragma Loop_Invariant
           (for all K in Lock_Slot'First .. I =>
              not (T.Locks (K).Active and then T.Locks (K).Owner = Owner));
      end loop;
   end Release_Owner;

   procedure Settle_One
     (T      : in out Table;
      Object : Object_Key;
      Slot   : out Wait_Slot;
      Result : out Outcome;
      Found  : out Boolean)
   is
      Have   : Boolean := False;
      Oldest : Wait_Slot := Wait_Slot'First;
      OK     : Boolean;
   begin
      Slot := Wait_Slot'First;
      Result := Busy;
      Found := False;
      for W in Wait_Slot loop
         if T.Waiters (W).Waiting
           and then T.Waiters (W).Object = Object
           and then Compatible (T, T.Waiters (W).Owner, Object,
                                T.Waiters (W).Start, T.Waiters (W).Stop,
                                T.Waiters (W).Wanted)
           and then (not Have or else T.Waiters (W).Order < T.Waiters (Oldest).Order)
         then
            Oldest := W;
            Have := True;
         end if;
         pragma Loop_Invariant
           (if Have then
              T.Waiters (Oldest).Waiting
              and then T.Waiters (Oldest).Object = Object
              and then Compatible (T, T.Waiters (Oldest).Owner, Object,
                                   T.Waiters (Oldest).Start, T.Waiters (Oldest).Stop,
                                   T.Waiters (Oldest).Wanted));
      end loop;

      if Have then
         declare
            W : constant Wait_Entry := T.Waiters (Oldest);
         begin
            Apply_Lock (T, W.Owner, Object, W.Start, W.Stop, W.Wanted, OK);
            Stop_Waiting (T, Oldest);
            Slot := Oldest;
            Result := (if OK then Granted else No_Space);
            Found := True;
         end;
      end if;
   end Settle_One;

   procedure Cancel_Wait
     (T           : in out Table;
      Slot        : Wait_Slot;
      Was_Waiting : out Boolean)
   is
   begin
      Was_Waiting := T.Waiters (Slot).Waiting;
      Stop_Waiting (T, Slot);
   end Cancel_Wait;

   procedure Expire
     (T       : in out Table;
      Now     : Deadline;
      Expired : out Wait_Slot;
      Found   : out Boolean)
   is
   begin
      Expired := Wait_Slot'First;
      Found := False;
      for W in Wait_Slot loop
         if T.Waiters (W).Waiting
           and then T.Waiters (W).Until_At /= No_Deadline
           and then T.Waiters (W).Until_At <= Now
         then
            Stop_Waiting (T, W);
            Expired := W;
            Found := True;
            return;
         end if;
      end loop;
   end Expire;

   function Earliest_Deadline (T : Table) return Deadline is
      Earliest : Deadline := No_Deadline;
   begin
      for W in Wait_Slot loop
         if T.Waiters (W).Waiting and then T.Waiters (W).Until_At < Earliest then
            Earliest := T.Waiters (W).Until_At;
         end if;
      end loop;
      return Earliest;
   end Earliest_Deadline;

end Byte_Range_Locks;
