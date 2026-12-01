package body W11_Sibling_Map with SPARK_Mode is

   -- The claim (S3A-PATH2.md 3.5, F1): Unbound read and zeroed in one hold,
   -- cancelled by the claimer alone.
   procedure Claim (S : in out State; L : Real_Life)
   with Pre  => S.Rec_Life = L and then S.Cancels (L) <= 1,
        Post => S = (S'Old with delta
                       Unbound => 0,
                       Cancels => [S'Old.Cancels with delta
                                     L => S'Old.Cancels (L) + S'Old.Unbound])
   is
   begin
      S.Cancels (L) := S.Cancels (L) + S.Unbound;
      S.Unbound := 0;
   end Claim;

   procedure Prepare (S : in out State; L : Real_Life)
   with Pre  => S.St = Free and then S.Rec_Life = 0,
        Post => S = (S'Old with delta Rec_Life => L, St => Preparing, Unbound => 1,
                                      Prepared => [S'Old.Prepared with delta L => True])
   is
   begin
      S.Rec_Life := L;
      S.St := Preparing;
      S.Unbound := 1;
      S.Prepared (L) := True;
   end Prepare;

   procedure Hold (S : in out State; L : Real_Life)
   with Pre  => S.Rec_Life = L and then S.St = Preparing,
        Post => S = (S'Old with delta St => Mapped, Phase => Installing, Slot => L)
   is
   begin
      S.St := Mapped;
      S.Phase := Installing;
      S.Slot := L;
   end Hold;

   procedure Map_Done (S : in out State; L : Real_Life) is
   begin
      -- The record looked up again, its life checked.
      if S.Rec_Life = L and then S.St = Mapped then
         if S.Phase = Installing then
            S.Phase := Live;
         end if;
         Claim (S, L);
      end if;
   end Map_Done;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when T1_Prepare =>
            Prepare (S, 1);
            S.T1 := Prepared;
         when T1_Hold =>
            Hold (S, 1);
            S.T1 := Held;
         when T1_Chunk =>
            S.Installed := S.Installed + 1;
         when T1_Fail =>
            -- The tables first: nothing was recorded.
            S.Fail_Used := True;
            S.T1 := Failed;
         when T1_Done =>
            Map_Done (S, 1);
            S.T1 := Finished;
         when T1_Rollback =>
            -- Only if h still names this mapping, and this life (F5).
            if S.Slot = 1 and then S.Rec_Life = 1 and then S.St = Mapped then
               S.Phase := Retiring;
               S.Unmap_Req := True;
               S.Slot := 0;
            end if;
            S.T1 := Finished;
         when T2_Unmap =>
            -- Detach and the slot cleared in one hold (Installing included,
            -- F9).
            S.Phase := Retiring;
            S.Unmap_Req := True;
            S.Slot := 0;
            S.T2 := Finished;
         when T2_Clear =>
            null;
         when R_Deliver =>
            S.Cleared := True;
         when R_Chunk =>
            S.Cursor := S.Cursor + 1;
            S.Flushed := False;
         when R_Flush =>
            S.Flushed := True;
         when R_Finalize =>
            Claim (S, S.Rec_Life);
            S.Rec_Life := 0;
            S.St := Free;
            S.Phase := Installing;
            S.Installed := 0;
            S.Cursor := 0;
            S.Cleared := False;
            S.Unmap_Req := False;
            S.Flushed := True;
         when T3_Prepare =>
            Prepare (S, 2);
            S.T3 := Prepared;
         when T3_Hold =>
            Hold (S, 2);
            S.T3 := Held;
         when T3_Chunk =>
            S.Installed := S.Installed + 1;
         when T3_Done =>
            Map_Done (S, 2);
            S.T3 := Finished;
      end case;
   end Apply;

end W11_Sibling_Map;
