package body W2_Retire.Broken with SPARK_Mode => Off is

   procedure Apply (S : in out State; T : Step) is

      procedure Edit (P : Party) is
         I : Chunk_Index;
      begin
         if S.Cursor < 2 then
            I := Chunk_Index (S.Cursor + 1);
            if S.PTE (I) = Object_Frame then
               S.Chunk_Epoch (I) := S.Begun;
            end if;
            S.PTE (I) := (if S.Pass = Clear then Cleared else Zero_Frame);
            S.Edited_Epoch := S.Begun;
            S.Cursor := S.Cursor + 1;
            if P = Holder then
               S.Holder_Unflushed := True;
            end if;
         elsif S.Pass = Swap and then S.Unmap_After then
            S.Pass := Clear;
            S.Cursor := 0;
            S.Unmap_After := False;
         else
            -- No_Epoch: the edits are taken as done at once, no covering
            -- round asked for.
            S.Stage (P) := (if V = No_Epoch then Final else Flush);
         end if;
      end Edit;

      procedure Flush_Start (P : Party) is
      begin
         if S.Completed > S.Edited_Epoch then
            if P = Holder then
               S.Holder_Unflushed := False;
            end if;
            S.Stage (P) := Final;
         else
            S.Begun := S.Begun + 1;
            S.Active := True;
            S.Owner := P;
            for I in Chunk_Index loop
               S.Snap (I) := S.PTE (I) /= Object_Frame and then S.Chunk_Epoch (I) < S.Begun;
            end loop;
            S.Stage (P) := Flushing;
         end if;
      end Flush_Start;

      procedure Flush_End (P : Party) is
      begin
         for I in Chunk_Index loop
            if S.Snap (I) then
               S.TLB (I) := False;
            end if;
         end loop;
         S.Completed := S.Begun;
         S.Active := False;
         S.Snap := [others => False];
         if P = Holder then
            S.Holder_Unflushed := False;
         end if;
         S.Stage (P) := Final;
      end Flush_End;

      function Clear_Done return Boolean is
        (S.Pass = Clear and then S.Cursor = 2 and then S.Completed > S.Edited_Epoch);

      function Can_Finalize return Boolean is
        (case V is
           when No_Epoch  => No_Object_PTE (S),
           when No_Rehome => Retired (S),
           when Own_Flush => Retired (S) and then not S.Holder_Unflushed);

      procedure Final (P : Party) is
      begin
         if S.Phase = Retiring then
            if Can_Finalize then
               S.Phase := (if Clear_Done then Gone else Rehomed);
               if S.Handles = 0 then
                  S.Freed := True;
                  S.Record_Released := True;
               end if;
            elsif No_Object_PTE (S) then
               S.Stage (P) := Flush;
               return;
            else
               S.Stage (P) := Edit;
               return;
            end if;
         end if;
         if P = Revoker then
            S.Stage (P) := Done;
         elsif S.Phase = Gone then
            S.Stage (P) := Done;
         elsif Clear_Done then
            -- No re-home: the swapped mapping is still on the object's list,
            -- so its end takes the object's lock.
            if V = No_Rehome and then S.Record_Released then
               S.Touch_After_Release := True;
            end if;
            S.Phase := Gone;
            S.Stage (P) := Done;
         elsif S.Pass = Clear and then S.Cursor = 2 then
            S.Stage (P) := Flush;
         else
            S.Stage (P) := Edit;
         end if;
      end Final;
   begin
      case T is
         when Revoker_Edit        => Edit (Revoker);
         when Revoker_Flush_Start => Flush_Start (Revoker);
         when Revoker_Flush_End   => Flush_End (Revoker);
         when Revoker_Final       => Final (Revoker);
         when Holder_Deliver      =>
            S.Unmap_After := True;
            S.Stage (Holder) := Edit;
         when Holder_Edit         => Edit (Holder);
         when Holder_Flush_Start  => Flush_Start (Holder);
         when Holder_Flush_End    => Flush_End (Holder);
         when Holder_Final        => Final (Holder);
         when Holder_Freeze       => S.Stage (Holder) := Frozen;
         when Close_Last          =>
            S.Handles := 0;
            if S.Phase /= Retiring then
               S.Freed := True;
               S.Record_Released := True;
            end if;
      end case;
   end Apply;

end W2_Retire.Broken;
