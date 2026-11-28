package body W1_Install with SPARK_Mode is

   -- One retire hold (either party). Done: nothing is left for this party.
   procedure Retire (S : in out State; Done : out Boolean)
   is
   begin
      Done := False;
      if S.Cursor < S.Installed then
         S.C (Chunk_Index (S.Cursor + 1)) := (if S.Pass = Clear then Cleared else Zero_Frame);
         S.Cursor := S.Cursor + 1;
      elsif S.Pass = Swap and then S.Unmap_After then
         S.Pass := Clear;
         S.Cursor := 0;
         S.Unmap_After := False;
      else
         Done := True;
      end if;
   end Retire;

   procedure Apply (S : in out State; T : Step) is
      Done : Boolean;
   begin
      case T is
         when Install =>
            -- One address-space hold: the pass check and the chunk.
            if S.Pass /= None then
               S.Stopped := True;
            else
               S.C (Chunk_Index (S.Installed + 1)) := Object_Frames;
               S.Installed := S.Installed + 1;
            end if;
         when Install_Put =>
            null;
         when Mark =>
            S.Marked := True;
         when Deliver_Mark =>
            if S.Pass = None then
               S.Pass := Swap;
            end if;
            S.Mark_Delivered := True;
         when Revoker_Retire =>
            Retire (S, Done);
            if Done then
               S.Revoke_Done := True;
            end if;
         when Detach =>
            S.Detached := True;
         when Deliver_Detach =>
            if S.Pass = Swap then
               S.Unmap_After := True;
            elsif S.Pass = None then
               S.Pass := Clear;
            end if;
            S.Detach_Delivered := True;
         when Closer_Retire =>
            Retire (S, Done);
            if Done then
               S.Close_Done := True;
            end if;
      end case;
   end Apply;

   procedure Lemma_Settled (S : State) is null;

end W1_Install;
