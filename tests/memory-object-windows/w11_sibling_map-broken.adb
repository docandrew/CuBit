package body W11_Sibling_Map.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when T2_Clear => S.T2 = Detached_Only,
        when R_Finalize =>
          S.St = Mapped and then S.Cleared and then S.Cursor = S.Installed
          and then (S.Flushed or else V = Uncovered),
        when T3_Prepare =>
          S.T3 = Start and then S.T1 not in Start | Prepared and then S.St = Free
          and then S.Slot = 0,
        when others => W11_Sibling_Map.Enabled (S, T));

   procedure Detach (S : in out State; V : Variant) is
   begin
      if not (V = Keep_Installing and then S.Phase = Installing) then
         S.Phase := Retiring;
      end if;
      S.Unmap_Req := True;
   end Detach;

   procedure Map_Done (S : in out State; L : Real_Life; V : Variant) is
   begin
      if (S.Rec_Life = L or else V = No_Life_Check) and then S.St = Mapped then
         if S.Rec_Life /= L then
            S.Wrote_Other := True;
         end if;
         if S.Phase = Installing then
            S.Phase := Live;
         end if;
         S.Cancels (S.Rec_Life) := S.Cancels (S.Rec_Life) + S.Unbound;
         if V /= Double_Cancel then
            S.Unbound := 0;
         end if;
      end if;
   end Map_Done;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when T1_Fail =>
            S.Fail_Used := True;
            S.T1 := Failed;
            if V = Record_First then
               S.Installed := S.Installed + 1;
               S.Missing_P1 := True;
            end if;
         when T1_Done =>
            Map_Done (S, 1, V);
            S.T1 := Finished;
         when T3_Done =>
            Map_Done (S, 2, V);
            S.T3 := Finished;
         when T1_Rollback =>
            if (if V = Rollback_Reuse then S.Slot /= 0
                else S.Slot = 1 and then S.Rec_Life = 1)
              and then S.St = Mapped
            then
               if S.Rec_Life /= 1 then
                  S.Victim := True;
               end if;
               Detach (S, V);
               S.Slot := 0;
            end if;
            S.T1 := Finished;
         when T2_Unmap =>
            Detach (S, V);
            if V = Late_Clear then
               S.T2 := Detached_Only;
            else
               S.Slot := 0;
               S.T2 := Finished;
            end if;
         when T2_Clear =>
            S.Slot := 0;
            S.T2 := Finished;
         when R_Chunk =>
            S.Cursor := S.Cursor + 1;
            S.Flushed := False;
            if S.Missing_P1 and then S.Cursor = S.Installed then
               S.Lost := True;
            end if;
         when R_Finalize =>
            if not S.Flushed then
               S.Freed_Uncovered := True;
            end if;
            if S.Slot /= 0 and then S.Slot = S.Rec_Life then
               S.Dangling := True;
            end if;
            S.Cancels (S.Rec_Life) := S.Cancels (S.Rec_Life) + S.Unbound;
            S.Unbound := 0;
            S.Rec_Life := 0;
            S.St := Free;
            S.Phase := Installing;
            S.Installed := 0;
            S.Cursor := 0;
            S.Cleared := False;
            S.Unmap_Req := False;
            S.Flushed := True;
            S.Missing_P1 := False;
         -- The rest as the correct model (re-stated: a broken state need
         -- not satisfy the correct Apply's precondition).
         when T1_Prepare | T3_Prepare =>
            declare
               L : constant Real_Life := (if T = T1_Prepare then 1 else 2);
            begin
               S.Rec_Life := L;
               S.St := Preparing;
               S.Unbound := 1;
               S.Prepared (L) := True;
               if T = T1_Prepare then S.T1 := Prepared; else S.T3 := Prepared; end if;
            end;
         when T1_Hold | T3_Hold =>
            S.St := Mapped;
            S.Phase := Installing;
            S.Slot := S.Rec_Life;
            if T = T1_Hold then S.T1 := Held; else S.T3 := Held; end if;
         when T1_Chunk | T3_Chunk =>
            S.Installed := S.Installed + 1;
         when R_Deliver =>
            S.Cleared := True;
         when R_Flush =>
            S.Flushed := True;
      end case;
   end Apply;

end W11_Sibling_Map.Broken;
