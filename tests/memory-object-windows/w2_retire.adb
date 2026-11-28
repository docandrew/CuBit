package body W2_Retire with SPARK_Mode is

   -- One address-space hold of party P: edit the chunk at Cursor, or start
   -- the clear pass a swap pass owes, or nothing is left (flush next).
   procedure Edit (S : in out State; P : Party) is
      I : Chunk_Index;
   begin
      if S.Cursor < 2 then
         I := Chunk_Index (S.Cursor + 1);
         if S.PTE (I) = Object_Frame then
            -- After the fence: the epoch a covering round must pass.
            S.Chunk_Epoch (I) := S.Begun;
         end if;
         S.PTE (I) := (if S.Pass = Clear then Cleared else Zero_Frame);
         S.Edited_Epoch := S.Begun;
         S.Cursor := S.Cursor + 1;
      elsif S.Pass = Swap and then S.Unmap_After then
         S.Pass := Clear;
         S.Cursor := 0;
         S.Unmap_After := False;
      else
         S.Stage (P) := Flush;
      end if;
   end Edit;

   -- Invalidate_All begins (Round_Lock), unless a round that began after
   -- the last edit has already completed.
   procedure Flush_Start (S : in out State; P : Party) is
   begin
      if S.Completed > S.Edited_Epoch then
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

   -- Every CPU acknowledged: translations edited before the round are gone.
   procedure Flush_End (S : in out State; P : Party) is
   begin
      for I in Chunk_Index loop
         if S.Snap (I) then
            S.TLB (I) := False;
         end if;
      end loop;
      S.Completed := S.Begun;
      S.Active := False;
      S.Snap := [others => False];
      S.Stage (P) := Final;
   end Flush_End;

   -- The clear pass is over and flushed.
   function Clear_Done (S : State) return Boolean is
     (S.Pass = Clear and then S.Cursor = 2 and then S.Completed > S.Edited_Epoch);

   -- Finalize while attached (the object lock). Again: P must edit or
   -- flush once more first.
   procedure Finalize_Attached (S : in out State; P : Party; Again : out Boolean) is
   begin
      Again := False;
      if S.Phase = Retiring then
         if Retired (S) then
            S.Phase := (if Clear_Done (S) then Gone else Rehomed);
            if S.Handles = 0 then
               S.Freed := True;
               S.Record_Released := True;
            end if;
         else
            S.Stage (P) := (if No_Object_PTE (S) then Flush else Edit);
            Again := True;
         end if;
      end if;
   end Finalize_Attached;

   -- The revoker is done once the mapping no longer shows the object.
   procedure Revoker_Final (S : in out State) is
      Again : Boolean;
   begin
      Finalize_Attached (S, Revoker, Again);
      if not Again then
         S.Stage (Revoker) := Done;
      end if;
   end Revoker_Final;

   -- The holder ends its clear pass on the re-homed record (its own locks).
   procedure Holder_Final (S : in out State) is
      Again : Boolean;
   begin
      Finalize_Attached (S, Holder, Again);
      if Again then
         return;
      elsif S.Phase = Gone then
         S.Stage (Holder) := Done;
      elsif Clear_Done (S) then
         S.Phase := Gone;
         S.Stage (Holder) := Done;
      elsif S.Pass = Clear and then S.Cursor = 2 then
         S.Stage (Holder) := Flush;
      else
         S.Stage (Holder) := Edit;
      end if;
   end Holder_Final;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Revoker_Edit        => Edit (S, Revoker);
         when Revoker_Flush_Start => Flush_Start (S, Revoker);
         when Revoker_Flush_End   => Flush_End (S, Revoker);
         when Revoker_Final       => Revoker_Final (S);
         when Holder_Deliver      =>
            S.Unmap_After := True;
            S.Stage (Holder) := Edit;
         when Holder_Edit         => Edit (S, Holder);
         when Holder_Flush_Start  => Flush_Start (S, Holder);
         when Holder_Flush_End    => Flush_End (S, Holder);
         when Holder_Final        => Holder_Final (S);
         when Holder_Freeze       => S.Stage (Holder) := Frozen;
         when Close_Last          =>
            S.Handles := 0;
            if S.Phase /= Retiring then
               S.Freed := True;
               S.Record_Released := True;
            end if;
      end case;
   end Apply;

end W2_Retire;
