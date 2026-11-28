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

   procedure Meet
     (From, To : in out T.Table;
      Entries  : Entry_Array;
      N        : Handle_Count;
      Before   : Interference;
      Other    : Capabilities.Capability;
      Handles  : out M.Handle_Array;
      Met      : out Boolean)
   is
      Items  : Bundle;
      Result : M.Direct_Result;
   begin
      --  Another thread of the sender, before the meeting.
      case Before is
         when None =>
            null;
         when Sibling_Close =>
            declare
               Removed : T.Remove_Result;
            begin
               T.Close (From, T.From_Word (Entries (1).Source), Removed);
            end;
         when Sibling_Bind =>
            declare
               Bound : Boolean;
            begin
               Bind_If_Current (From, Entries (1).Source, Bound);
            end;
         when Sibling_Insert =>
            declare
               Opened : T.Insert_Result;
            begin
               T.Insert (From, Other, Opened);
            end;
      end case;
      --  The meeting: both tables locked, one step.
      M.Transfer_Direct (From, To, Entries, N, Handles, Items, Result);
      Met := Result.Status = M.Transferred;
      if not Met then
         Handles := [others => No_Handle];
      end if;
   end Meet;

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
               Moved          : M.Direct_Result;
            begin
               Onward_Entries (1) := (Source => T.To_Word (Handles (1)), others => <>);
               pragma Assert (Onward_Entries (1).Mode = Move);
               M.Transfer_Direct (Requester, Third, Onward_Entries, 1, Forwarded,
                                  Onward_Items, Moved);
               if Moved.Status = M.Transferred then
                  Onward := True;
                  pragma Assert
                    (T.Check (Requester, Acted_On (Step, Handles (1))) = T.Stale);
                  pragma Assert (T.Check (Third, Forwarded (1)) = T.Current);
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
      Arrived    : out Boolean)
   is
      Entries : Entry_Array := No_Entries;
      Items   : Bundle;
      Result  : M.Direct_Result;
   begin
      Bound := False;
      Entries (1) := (Source => Word, others => <>);
      pragma Assert (Entries (1).Mode = Move);
      if Bind_First then
         Bind_If_Current (From, Word, Bound);
      end if;
      M.Transfer_Direct (From, To, Entries, 1, Handles, Items, Result);
      Arrived := Result.Status = M.Transferred;
      if not Arrived then
         return;
      end if;
      --  Moved, so it was not bound first; the bind now finds it gone from
      --  this table and binds nothing.
      pragma Assert (not Bound);
      if not Bind_First then
         Bind_If_Current (From, Word, Bound);
         pragma Assert (not Bound);
      end if;
   end Bind_And_Send;

end Message_Path;
