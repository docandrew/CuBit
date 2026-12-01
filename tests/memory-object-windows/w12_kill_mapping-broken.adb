package body W12_Kill_Mapping.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when T_Record   => S.E = Running and then S.T = Reserved_Only,
        when R_Takeover =>
          (case V is
             when Tables_First  => S.E = Tables_First,
             when Account_First => S.E = Account_First,
             when others        => S.E = Handles_Closed),
        when R_Account  =>
          (case V is
             when Account_First => S.E = Handles_Closed,
             when Tables_First  => S.E = Taken_Over,
             when others        => S.E = Taken_Over),
        when R_Tables   =>
          (case V is
             when Tables_First  => S.E = Account_Closed and then False,
             when Account_First => S.E = Taken_Over,
             when others        => S.E = Account_Closed),
        when others     => W12_Kill_Mapping.Enabled (S, T));

   procedure Claim (S : in out State) is
   begin
      S.Outstanding := S.Outstanding - S.Unbound;
      S.Unbound := 0;
   end Claim;

   procedure Free_Record (S : in out State) is
   begin
      S.St := Free;
      S.On_List := False;
      S.Installed := 0;
      S.Cursor := 0;
      S.Cleared := False;
      S.Unmap_Req := False;
      S.Covered := True;
   end Free_Record;

   procedure Retire (S : in out State; V : Variant) is
   begin
      if S.E in Tables_First then
         S.Edit_After_Teardown := S.Cursor < S.Installed or else S.Edit_After_Teardown;
      end if;
      S.Unmap_Req := True;
      S.Cleared := True;
      if S.Cursor < S.Installed then
         S.Cursor := S.Installed;
         S.Covered := False;
      end if;
      if V /= Early_Finalize then
         S.Covered := True;
      end if;
      if not S.Covered then
         S.Freed_Uncovered := True;
      end if;
      if V /= No_Claim then
         Claim (S);
      end if;
      S.Unbound := 0;
      Free_Record (S);
   end Retire;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when T_Prepare =>
            S.Outstanding := 1;
            if V = Split_Reserve then
               S.T := Reserved_Only;
            else
               S.St := Preparing;
               S.On_List := True;
               S.Unbound := 1;
               S.T := Prepared;
            end if;
         when T_Record =>
            S.St := Preparing;
            S.On_List := True;
            S.Unbound := 1;
            S.T := Prepared;
         when T_Hold =>
            S.St := Mapped;
            S.Slot := True;
            S.T := Held;
         when T_Chunk =>
            S.Installed := S.Installed + 1;
         when T_Done =>
            Claim (S);
            S.T := Done;
         when T_Unmap =>
            S.Unmap_Req := True;
            S.Slot := False;
            S.T := Detached;
         when T_Close =>
            S.Handle := False;
            S.Slot := False;
            S.Unmap_Req := True;
            S.T := Detached;
         when T_Deliver =>
            S.Cleared := True;
            S.T := Delivered;
         when T_Retire =>
            S.Cursor := S.Cursor + 1;
            S.Covered := False;
         when T_Flush =>
            S.Covered := True;
            S.T := Flushed_Own;
         when T_Finalize =>
            Claim (S);
            Free_Record (S);
            S.T := Finished;
         when Kill =>
            S.E := Killed;
         when R_Handles =>
            if S.Slot then
               S.Slot := False;
               if V = Table_Walk then
                  -- The mapping reached through its handle: retired here.
                  Retire (S, V);
               else
                  S.Unmap_Req := True;
               end if;
            end if;
            S.Handle := False;
            S.E := (if V = Tables_First then Tables_First else Handles_Closed);
         when R_Takeover =>
            if S.St = Preparing then
               if V /= No_Claim then
                  Claim (S);
               end if;
               S.Unbound := 0;
               Free_Record (S);
            elsif S.St = Mapped and then V /= Table_Walk then
               Retire (S, V);
            end if;
            S.E := (if V = Tables_First then Tables_Gone else Taken_Over);
         when R_Account =>
            if S.Outstanding > 0 then
               S.Leak := True;
            end if;
            S.E := (if V = Account_First then Account_First else Account_Closed);
         when R_Tables =>
            S.E := Tables_Gone;
      end case;
   end Apply;

end W12_Kill_Mapping.Broken;
