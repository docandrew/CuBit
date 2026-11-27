pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
package body Message_Path with SPARK_Mode is

   function No_Handle return T.Handle is (T.From_Word (0));
   No_Entries : constant Entry_Array := [others => (others => <>)];

   procedure Bind_If_Current (Tab : in out T.Table; Word : Unsigned_64; Bound : out Boolean) is
      H : constant T.Handle := T.From_Word (Word);
   begin
      Bound := T.Check (Tab, H) = T.Current;
      if Bound then
         T.Bind (Tab, T.Slot_Of (H));
      end if;
   end Bind_If_Current;

   procedure Interfere
     (From    : in out T.Table;
      Entries : Entry_Array;
      N       : Handle_Count;
      How     : Interference;
      Other   : Capabilities.Capability)
   is
      Old_Model : constant T.Model_Array := T.Model (From) with Ghost;
      Old_High  : constant T.Slot_Count := T.High_Water (From) with Ghost;
   begin
      case How is
         when None =>
            pragma Assert
              (for all K in 1 .. N =>
                 (if Entries (K).Mode = Move
                  then T.Same_But_Link
                         (T.Model (From) (M.Slot_Of (Entries (K))),
                          Old_Model (M.Slot_Of (Entries (K))))));
         when Sibling_Stage =>
            --  The same handles sent again: every move is in flight, so
            --  the batch is refused (or, with no move in it, stages copies
            --  only, which change no entry).
            declare
               Items  : Bundle;
               Result : M.Check_Result;
            begin
               M.Stage (From, Entries, N, Items, Result);
               pragma Assert (Items.Count = (if Result.OK then N else 0));
               if Result.OK then
                  pragma Assert (for all K in 1 .. N => Entries (K).Mode /= Move);
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Same_But_Link
                               (T.Model (From) (M.Slot_Of (Entries (K))),
                                Old_Model (M.Slot_Of (Entries (K))))));
               else
                  pragma Assert (T.Unchanged (Old_Model, T.Model (From)));
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Model (From) (M.Slot_Of (Entries (K))) =
                             Old_Model (M.Slot_Of (Entries (K)))));
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Same_But_Link
                               (T.Model (From) (M.Slot_Of (Entries (K))),
                                Old_Model (M.Slot_Of (Entries (K))))));
               end if;
            end;
         when Sibling_Close =>
            if N >= 1 then
               declare
                  Removed : T.Remove_Result;
               begin
                  --  Refused for a move (Travelling); a copy's source may go.
                  T.Close (From, T.From_Word (Entries (1).Source), Removed);
                  if Removed.Check = T.Current then
                     --  Closed: so not a move, and in no move's slot.
                     pragma Assert (Entries (1).Mode /= Move);
                     pragma Assert
                       (for all K in 1 .. N =>
                          (if Entries (K).Mode = Move
                           then M.Slot_Of (Entries (K)) /= M.Slot_Of (Entries (1))));
                     pragma Assert
                       (for all K in 1 .. N =>
                          (if Entries (K).Mode = Move
                           then T.Same_But_Link
                                  (T.Model (From) (M.Slot_Of (Entries (K))),
                                   Old_Model (M.Slot_Of (Entries (K))))));
                  else
                     pragma Assert (T.Unchanged (Old_Model, T.Model (From)));
                     pragma Assert
                       (for all K in 1 .. N =>
                          (if Entries (K).Mode = Move
                           then T.Model (From) (M.Slot_Of (Entries (K))) =
                                Old_Model (M.Slot_Of (Entries (K)))));
                     pragma Assert
                       (for all K in 1 .. N =>
                          (if Entries (K).Mode = Move
                           then T.Same_But_Link
                                  (T.Model (From) (M.Slot_Of (Entries (K))),
                                   Old_Model (M.Slot_Of (Entries (K))))));
                  end if;
               end;
            end if;
         when Sibling_Bind =>
            if N >= 1 then
               declare
                  Bound : Boolean;
               begin
                  Bind_If_Current (From, Entries (1).Source, Bound);
                  if Bound then
                     pragma Assert (Entries (1).Mode /= Move);
                     pragma Assert
                       (for all K in 1 .. N =>
                          (if Entries (K).Mode = Move
                           then M.Slot_Of (Entries (K)) /= M.Slot_Of (Entries (1))));
                     pragma Assert
                       (for all K in 1 .. N =>
                          (if Entries (K).Mode = Move
                           then T.Model (From) (M.Slot_Of (Entries (K))) =
                                Old_Model (M.Slot_Of (Entries (K)))));
                     pragma Assert
                       (for all K in 1 .. N =>
                          (if Entries (K).Mode = Move
                           then T.Same_But_Link
                                  (T.Model (From) (M.Slot_Of (Entries (K))),
                                   Old_Model (M.Slot_Of (Entries (K))))));
                  end if;
               end;
            end if;
         when Sibling_Insert =>
            declare
               Inserted : T.Insert_Result;
            begin
               T.Insert (From, Other, Inserted);
               if Inserted.Status = T.Opened then
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Occupied (Old_Model (M.Slot_Of (Entries (K))))
                             and then M.Slot_Of (Entries (K)) /=
                                      T.Slot_Of (Inserted.Opened_Handle)));
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Model (From) (M.Slot_Of (Entries (K))) =
                             Old_Model (M.Slot_Of (Entries (K)))));
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Same_But_Link
                               (T.Model (From) (M.Slot_Of (Entries (K))),
                                Old_Model (M.Slot_Of (Entries (K))))));
               else
                  pragma Assert (T.Unchanged (Old_Model, T.Model (From)));
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Model (From) (M.Slot_Of (Entries (K))) =
                             Old_Model (M.Slot_Of (Entries (K)))));
                  pragma Assert
                    (for all K in 1 .. N =>
                       (if Entries (K).Mode = Move
                        then T.Same_But_Link
                               (T.Model (From) (M.Slot_Of (Entries (K))),
                                Old_Model (M.Slot_Of (Entries (K))))));
               end if;
            end;
      end case;
      pragma Assert (T.High_Water (From) >= Old_High);
      pragma Assert
        (for all K in 1 .. N =>
           (if Entries (K).Mode = Move
            then T.Same_But_Link
                   (T.Model (From) (M.Slot_Of (Entries (K))), Old_Model (M.Slot_Of (Entries (K))))));
   end Interfere;

   procedure Send_Then_End
     (From, To : in out T.Table;
      Entries  : Entry_Array;
      N        : Handle_Count;
      How      : Ending;
      Between  : Interference;
      Other    : Capabilities.Capability;
      Handles  : out M.Handle_Array;
      Staged   : out Boolean;
      Arrived  : out Boolean)
   is
      Items  : Bundle;
      Result : M.Check_Result;
      Took   : M.Install_Result;
   begin
      Handles := [others => No_Handle];
      Arrived := False;
      M.Stage (From, Entries, N, Items, Result);
      Staged := Result.OK;
      if not Staged then
         --  Refused: nothing moved; every handle is where it was.
         return;
      end if;
      --  In flight: in the sender only.
      pragma Assert (All_Once (From, To, Entries, N, Handles, False));
      --  Another thread of the sender acts meanwhile.
      Interfere (From, Entries, N, Between, Other);
      pragma Assert (All_Once (From, To, Entries, N, Handles, False));
      case How is
         when Take_Attempted =>
            M.Take (From, To, Entries, N, Items, Handles, Took);
            if Took.Status = M.Installed then
               Arrived := True;
               --  Arrived: in the receiver only.
               pragma Assert (All_Once (From, To, Entries, N, Handles, True));
            else
               pragma Assert (All_Once (From, To, Entries, N, Handles, False));
               M.Restore_Moves (From, Entries, N);
            end if;
         when Not_Taken =>
            M.Restore_Moves (From, Entries, N);
      end case;
   end Send_Then_End;

   procedure Reply_Then_Use
     (Replier, Requester, Third : in out T.Table;
      Entries   : Entry_Array;
      N         : Handle_Count;
      Step      : Requester_Step;
      Handles   : out M.Handle_Array;
      Forwarded : out M.Handle_Array;
      Replied   : out Boolean;
      Onward    : out Boolean)
   is
      Items  : Bundle;
      Result : M.Direct_Result;
   begin
      Forwarded := [others => No_Handle];
      Onward := False;
      M.Transfer_Direct (Replier, Requester, Entries, N, Handles, Items, Result);
      Replied := Result.Status = M.Transferred;
      pragma Assert (if Replied then Items.Count = N);
      if not Replied then
         Handles := [others => No_Handle];
         return;
      end if;
      --  Moved: Stale in the replier, current in the requester, in one step.
      pragma Assert
        (for all K in 1 .. N =>
           (if Entries (K).Mode = Move then not In_Sender (Replier, Entries (K).Source)));
      pragma Assert (Held (Requester, Handles (1)));
      case Step is
         when Keep =>
            pragma Assert (Holders (Requester, Third, Handles (1), Forwarded (1), Onward) = 1);
         when Close_First =>
            declare
               Removed : T.Remove_Result;
            begin
               T.Close (Requester, Handles (1), Removed);
               pragma Assert (Removed.Check = T.Current);
               pragma Assert (T.Check (Requester, Handles (1)) = T.Stale);
            end;
         when Forward_First =>
            declare
               Onward_Entries : Entry_Array := No_Entries;
               Onward_Items   : Bundle;
               Staged         : M.Check_Result;
               Took           : M.Install_Result;
            begin
               Onward_Entries (1) := (Source => T.To_Word (Handles (1)), others => <>);
               pragma Assert (Onward_Entries (1).Mode = Move);
               M.Stage (Requester, Onward_Entries, 1, Onward_Items, Staged);
               if Staged.OK then
                  M.Take (Requester, Third, Onward_Entries, 1, Onward_Items, Forwarded, Took);
                  if Took.Status = M.Installed then
                     Onward := True;
                     pragma Assert
                       (T.Check (Requester, Acted_On (Step, Handles (1))) = T.Stale);
                     pragma Assert (T.Check (Third, Forwarded (1)) = T.Current);
                  else
                     M.Restore_Moves (Requester, Onward_Entries, 1);
                  end if;
               end if;
            end;
      end case;
   end Reply_Then_Use;

   procedure Bind_And_Send
     (From, To   : in out T.Table;
      Word       : Unsigned_64;
      Bind_First : Boolean;
      Handles    : out M.Handle_Array;
      Bound      : out Boolean;
      Staged     : out Boolean;
      Arrived    : out Boolean)
   is
      Entries : Entry_Array := No_Entries;
      Items   : Bundle;
      Result  : M.Check_Result;
      Took    : M.Install_Result;
   begin
      Handles := [others => No_Handle];
      Bound := False;
      Arrived := False;
      Entries (1) := (Source => Word, others => <>);
      pragma Assert (Entries (1).Mode = Move);
      if Bind_First then
         Bind_If_Current (From, Word, Bound);
      end if;
      M.Stage (From, Entries, 1, Items, Result);
      Staged := Result.OK;
      if not Staged then
         return;
      end if;
      --  Staged, so it was not bound first; the bind now finds it in
      --  flight and binds nothing.
      pragma Assert (not Bound);
      if not Bind_First then
         Bind_If_Current (From, Word, Bound);
         pragma Assert (not Bound);
      end if;
      M.Take (From, To, Entries, 1, Items, Handles, Took);
      if Took.Status = M.Installed then
         Arrived := True;
      else
         M.Restore_Moves (From, Entries, 1);
      end if;
   end Bind_And_Send;

end Message_Path;
