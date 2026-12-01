pragma Ada_2022;

package body Object_Charges with SPARK_Mode => On is

    procedure Charge (A       : in out Account;
                      Kind    : Object_Kind;
                      Current : Life;
                      Limit   : Held_Count;
                      Granted : out Boolean) is
    begin
        Granted := not A.Closed
                   and then (A.Charged_Life = No_Life or else A.Charged_Life = Current)
                   and then A.Held (Kind) < Limit;
        if Granted then
            A.Charged_Life := Current;
            A.Held (Kind) := A.Held (Kind) + 1;
        end if;
    end Charge;

    procedure Refund (A          : in out Account;
                      Kind       : Object_Kind;
                      Payer_Life : Life;
                      Matched    : out Boolean) is
    begin
        Matched := not A.Closed and then Payer_Life /= No_Life
                   and then A.Charged_Life = Payer_Life
                   and then A.Held (Kind) > 0;
        if Matched then
            A.Held (Kind) := A.Held (Kind) - 1;
        end if;
    end Refund;

    procedure Close (A : in out Account; Left : out Held_Counts) is
    begin
        Left := A.Held;
        A.Held := [others => 0];
        A.Closed := True;
    end Close;

end Object_Charges;
