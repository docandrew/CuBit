package body W1_Install.Broken with SPARK_Mode => Off is

   -- The installer checks the object-lock mark and detach (Check), then
   -- installs in a separate address-space hold that does not look at Pass
   -- (Put). Every other step is the correct model's, without its contract.
   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Install     => not S.Stopped and then S.Installed < 2 and then not S.Checked,
        when Install_Put => S.Checked,
        when others      => W1_Install.Enabled (S, T));

   procedure Retire (S : in out State; Done : out Boolean) is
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
            if S.Marked or else S.Detached then
               S.Stopped := True;
            else
               S.Checked := True;
            end if;
         when Install_Put =>
            S.C (Chunk_Index (S.Installed + 1)) := Object_Frames;
            S.Installed := S.Installed + 1;
            S.Checked := False;
         when Mark =>
            S.Marked := True;
         when Deliver_Mark =>
            if S.Pass = None then
               S.Pass := Swap;
            end if;
            S.Mark_Delivered := True;
         when Revoker_Retire =>
            Retire (S, Done);
            S.Revoke_Done := S.Revoke_Done or else Done;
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
            S.Close_Done := S.Close_Done or else Done;
      end case;
   end Apply;

end W1_Install.Broken;
