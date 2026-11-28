-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Transfer_Bundles - implementation.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Charged_Metadata_Pages;

package body Transfer_Bundles with SPARK_Mode => Off is
    use type System.Address;

    procedure Allocate (Owner : Memory_Accounting.Identity; Page : out System.Address) is
        OK : Boolean;
    begin
        Charged_Metadata_Pages.Allocate (Owner, Page, OK);
        if not OK then
            Page := System.Null_Address;
        end if;
    end Allocate;

    procedure Allocate_Call
      (Owner    : Memory_Accounting.Identity;
       Capacity : CT.Handle_Count;
       Page     : out System.Address) is
    begin
        Allocate (Owner, Page);
        if Page = System.Null_Address then
            return;
        end if;
        declare
            Fresh : Call_Page with Import, Address => Page;
        begin
            Fresh.Reply_Capacity := Capacity;
            Fresh.Reply_Count := 0;
            Fresh.Answered := False;
        end;
    end Allocate_Call;

    procedure Mark_Answered (Page : System.Address) is
    begin
        if Page /= System.Null_Address then
            declare
                P : Call_Page with Import, Address => Page;
            begin
                P.Answered := True;
            end;
        end if;
    end Mark_Answered;

    procedure Release (Page : System.Address) is
    begin
        if Page /= System.Null_Address then
            Charged_Metadata_Pages.Release (Page);
        end if;
    end Release;

end Transfer_Bundles;
