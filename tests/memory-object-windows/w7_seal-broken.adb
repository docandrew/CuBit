package body W7_Seal.Broken with SPARK_Mode => Off is

   procedure Apply (S : in out State; T : Step) is
      procedure Flush_All is
      begin
         S.TLB_W_A := S.PTE_A = Writable;
         S.TLB_X_A := S.PTE_A = Executable;
         S.TLB_W_B := S.PTE_B = Writable;
         S.TLB_X_B := S.PTE_B = Executable;
      end Flush_All;
   begin
      case T is
         when A_Retire =>
            S.PTE_A := None;
            if V = Early_Count then
               S.Writable_Attached := S.Writable_Attached - 1;
            end if;
            S.A := Flush;
         when A_Flush =>
            Flush_All;
            S.A := Final;
         when A_Final =>
            if V /= Early_Count then
               S.Writable_Attached := S.Writable_Attached - 1;
            end if;
            S.A := Seal;
         when A_Seal =>
            if S.Writable_Attached = 0 then
               S.Sealed := True;
               S.A := Begin_X;
            else
               S.A := Refused;
            end if;
         when A_Begin_X =>
            S.Exec_Attached := S.Exec_Attached + 1;
            S.A := Install_X;
         when A_Install_X =>
            S.PTE_A := Executable;
            S.TLB_X_A := True;
            S.A := Done;
         when B_Begin =>
            if S.Want = Want_RW and then (V = RW_After_Seal or else not S.Sealed) then
               S.Writable_Attached := S.Writable_Attached + 1;
               S.B := Install;
            elsif S.Want = Want_RX
              and then (if V = RX_Unsealed then S.Writable_Attached = 0 else S.Sealed)
            then
               S.Exec_Attached := S.Exec_Attached + 1;
               S.B := Install;
            else
               S.B := Refused;
            end if;
         when B_Install =>
            if S.Want = Want_RW then
               S.PTE_B := Writable;
               S.TLB_W_B := True;
            else
               S.PTE_B := Executable;
               S.TLB_X_B := True;
            end if;
            S.B := Live;
         when B_Retire =>
            S.PTE_B := None;
            if V = Early_Count and then S.Want = Want_RW then
               S.Writable_Attached := S.Writable_Attached - 1;
            end if;
            S.B := Flush;
         when B_Flush =>
            Flush_All;
            S.B := Final;
         when B_Final =>
            if S.Want = Want_RW then
               if V /= Early_Count then
                  S.Writable_Attached := S.Writable_Attached - 1;
               end if;
            else
               S.Exec_Attached := S.Exec_Attached - 1;
            end if;
            S.B := Done;
         when Write =>
            S.Write_After_Seal := True;
      end case;
   end Apply;

end W7_Seal.Broken;
