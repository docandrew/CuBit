package body W7_Seal with SPARK_Mode is

   -- A TLB round: every CPU drops translations that have no PTE behind them.
   procedure Flush_All (S : in out State) is
   begin
      S.TLB_W_A := S.PTE_A = Writable;
      S.TLB_X_A := S.PTE_A = Executable;
      S.TLB_W_B := S.PTE_B = Writable;
      S.TLB_X_B := S.PTE_B = Executable;
   end Flush_All;

   procedure Do_A_Retire (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, A_Retire),
        Post => Invariant (S)
   is
   begin
      S.PTE_A := None;
      S.A := Flush;
   end Do_A_Retire;

   procedure Do_A_Flush (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, A_Flush),
        Post => Invariant (S)
   is
   begin
      Flush_All (S);
      S.A := Final;
   end Do_A_Flush;

   procedure Do_A_Final (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, A_Final),
        Post => Invariant (S)
   is
   begin
      -- Final: only now does the writable count fall.
      S.Writable_Attached := S.Writable_Attached - 1;
      S.A := Seal;
   end Do_A_Final;

   procedure Do_A_Seal (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, A_Seal),
        Post => Invariant (S)
   is
   begin
      if S.Writable_Attached = 0 then
         S.Sealed := True;
         S.A := Begin_X;
      else
         S.A := Refused;
      end if;
   end Do_A_Seal;

   procedure Do_A_Begin_X (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, A_Begin_X),
        Post => Invariant (S)
   is
   begin
      S.Exec_Attached := S.Exec_Attached + 1;
      S.A := Install_X;
   end Do_A_Begin_X;

   procedure Do_A_Install_X (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, A_Install_X),
        Post => Invariant (S)
   is
   begin
      S.PTE_A := Executable;
      S.TLB_X_A := True;
      S.A := Done;
   end Do_A_Install_X;

   procedure Do_B_Begin (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, B_Begin),
        Post => Invariant (S)
   is
   begin
      if S.Want = Want_RW and then not S.Sealed then
         S.Writable_Attached := S.Writable_Attached + 1;
         S.B := Install;
      elsif S.Want = Want_RX and then S.Sealed then
         S.Exec_Attached := S.Exec_Attached + 1;
         S.B := Install;
      else
         S.B := Refused;
      end if;
   end Do_B_Begin;

   procedure Do_B_Install (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, B_Install),
        Post => Invariant (S)
   is
   begin
      if S.Want = Want_RW then
         S.PTE_B := Writable;
         S.TLB_W_B := True;
      else
         S.PTE_B := Executable;
         S.TLB_X_B := True;
      end if;
      S.B := Live;
   end Do_B_Install;

   procedure Do_B_Retire (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, B_Retire),
        Post => Invariant (S)
   is
   begin
      S.PTE_B := None;
      S.B := Flush;
   end Do_B_Retire;

   procedure Do_B_Flush (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, B_Flush),
        Post => Invariant (S)
   is
   begin
      Flush_All (S);
      S.B := Final;
   end Do_B_Flush;

   procedure Do_B_Final (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, B_Final),
        Post => Invariant (S)
   is
   begin
      if S.Want = Want_RW then
         S.Writable_Attached := S.Writable_Attached - 1;
      else
         S.Exec_Attached := S.Exec_Attached - 1;
      end if;
      S.B := Done;
   end Do_B_Final;

   procedure Do_Write (S : in out State)
   with Pre  => Invariant (S) and then Enabled (S, Write),
        Post => Invariant (S)
   is
   begin
      S.Write_After_Seal := True;
   end Do_Write;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when A_Retire => Do_A_Retire (S);
         when A_Flush => Do_A_Flush (S);
         when A_Final => Do_A_Final (S);
         when A_Seal => Do_A_Seal (S);
         when A_Begin_X => Do_A_Begin_X (S);
         when A_Install_X => Do_A_Install_X (S);
         when B_Begin => Do_B_Begin (S);
         when B_Install => Do_B_Install (S);
         when B_Retire => Do_B_Retire (S);
         when B_Flush => Do_B_Flush (S);
         when B_Final => Do_B_Final (S);
         when Write => Do_Write (S);
      end case;
   end Apply;

end W7_Seal;
