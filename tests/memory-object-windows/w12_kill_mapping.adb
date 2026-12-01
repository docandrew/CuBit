package body W12_Kill_Mapping with SPARK_Mode is

   -- The claim (S3A-PATH2.md 3.5, F1): read and zero Unbound, then cancel it.
   procedure Claim (S : in out State)
   with Pre  => S.Outstanding = S.Unbound,
        Post => S = (S'Old with delta Unbound => 0, Outstanding => 0)
   is
   begin
      S.Outstanding := S.Outstanding - S.Unbound;
      S.Unbound := 0;
   end Claim;

   procedure Free_Record (S : in out State)
   with Post => S = (S'Old with delta St => Free, On_List => False, Installed => 0, Cursor => 0,
                                      Cleared => False, Unmap_Req => False, Covered => True)
   is
   begin
      S.St := Free;
      S.On_List := False;
      S.Installed := 0;
      S.Cursor := 0;
      S.Cleared := False;
      S.Unmap_Req := False;
      S.Covered := True;
   end Free_Record;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when T_Prepare =>
            -- The record on the holder list, the reservation and its record
            -- in one stretch (S3A-PATH2.md 3.1).
            S.St := Preparing;
            S.On_List := True;
            S.Outstanding := 1;
            S.Unbound := 1;
            S.T := Prepared;
         when T_Record =>
            null;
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
               S.Unmap_Req := True;
               S.Slot := False;
            end if;
            S.Handle := False;
            S.E := Handles_Closed;
         when R_Takeover =>
            -- Through the holder list: whatever the record's state.
            if S.St = Preparing then
               Claim (S);
               Free_Record (S);
            elsif S.St = Mapped then
               S.Unmap_Req := True;
               S.Cleared := True;
               if S.Cursor < S.Installed then
                  S.Cursor := S.Installed;
                  S.Covered := False;
               end if;
               -- One round, then Finalize.
               S.Covered := True;
               Claim (S);
               Free_Record (S);
            end if;
            S.E := Taken_Over;
         when R_Account =>
            S.E := Account_Closed;
         when R_Tables =>
            S.E := Tables_Gone;
      end case;
   end Apply;

end W12_Kill_Mapping;
