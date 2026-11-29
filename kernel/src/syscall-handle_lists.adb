-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Syscall.Handle_Lists - implementation.
-------------------------------------------------------------------------------
pragma Ada_2022;

with System.Storage_Elements; use System.Storage_Elements;
with Capabilities;
with Platform_Pool;
with Process_Capabilities;
with Process.User_Memory;
with Spinlocks;

package body Syscall.Handle_Lists with SPARK_Mode => Off is
    use type Platform_Pool.Claim_Outcome;

    procedure Read
      (Caller  : Process.ProcessID;
       Address : Unsigned_64;
       Item    : out List;
       Refusal : out Unsigned_64;
       Refused : out CT.Handle_Count)
    is
        Header : aliased ABI.Transfer_Header := [others => 0];
        Words  : aliased ABI.Derivation := [others => 0];
        OK     : Boolean;
    begin
        Item.Count := 0;
        Item.Capacity := 0;
        Refusal := ABI.Refusal_Word (ABI.Invalid_Argument);
        Refused := 0;
        Process.User_Memory.Copy
          (Caller, Address, Header'Address, ABI.Transfer_Header_Bytes, OK);
        if not OK
          or else Header (ABI.Sent_Count) > ABI.Max_Message_Handles
          or else Header (ABI.Take_Capacity) > ABI.Max_Message_Handles
          or else ABI.Takes_Unsupported (Header)
        then
            return;
        end if;
        -- One entry at a time: the list itself is in the caller's page.
        for K in 1 .. CT.Handle_Count (Header (ABI.Sent_Count)) loop
            Process.User_Memory.Copy
              (Caller,
               Address + ABI.Transfer_Entries_Offset
                 + Unsigned_64 (K - 1) * ABI.Derivation_Bytes,
               Words'Address, ABI.Derivation_Bytes, OK);
            if not OK then
                return;
            end if;
            if not CT.Entry_Well_Formed (Words) then
                Refused := K;
                return;
            end if;
            Item.Entries (K) := CT.Decode_Entry (Words);
        end loop;
        Item.Count := CT.Handle_Count (Header (ABI.Sent_Count));
        Item.Capacity := CT.Handle_Count (Header (ABI.Take_Capacity));
        Refusal := 0;
    end Read;

    function Claim
      (Caller, Target : Process.ProcessID; Item : List) return Boolean
    is
        Found : Process_Capabilities.Found;
        Sent  : Capabilities.Capability;
    begin
        if Target = Process.NO_PROCESS or else Target = Caller then
            return True;
        end if;
        for K in 1 .. Item.Count loop
            Spinlocks.enterCriticalSection (Process.tableLock (Caller));
            Found := Process_Capabilities.Find_Any
              (Process.proctab(Caller).caps, Item.Entries (K).Source);
            Spinlocks.exitCriticalSection (Process.tableLock (Caller));
            if Found.OK and then CT.Allowed (Found.Cap, Item.Entries (K)) then
                Sent := CT.Sent_As (Found.Cap, Item.Entries (K));
                if Platform_Pool.Delegating (Target, Sent) = Platform_Pool.Refused_Capacity then
                    return False;
                end if;
            end if;
        end loop;
        return True;
    end Claim;

    procedure Write_Results
      (Caller   : Process.ProcessID;
       Address  : Unsigned_64;
       Received : CT.Handle_Count;
       Words    : CT.Word_Array;
       Refused  : CT.Handle_Count;
       Refusal  : Unsigned_64;
       Outcome  : ABI.Call_Outcome;
       OK       : out Boolean)
    is
        subtype Result_Field is ABI.Transfer_Header_Field
          range ABI.Received_Count .. ABI.Transfer_Header_Field'Last;
        type Results is array (Result_Field) of Unsigned_64;
        Out_Words : aliased Results :=
          [ABI.Received_Count => Unsigned_64 (Received),
           ABI.Refused_Entry  => Unsigned_64 (Refused),
           ABI.Refusal_Code   => Refusal,
           ABI.Outcome        => ABI.Call_Outcome'Enum_Rep (Outcome)];
        Copy : aliased CT.Word_Array := Words;
    begin
        Process.User_Memory.Copy_To_User
          (Caller, Address + ABI.Transfer_Results_Offset, Out_Words'Address,
           ABI.Transfer_Results_Bytes, OK);
        if OK and then Received > 0 then
            Process.User_Memory.Copy_To_User
              (Caller, Address + ABI.Transfer_Words_Offset, Copy'Address,
               Storage_Count (Received * ABI.Word_Bytes), OK);
        end if;
    end Write_Results;

end Syscall.Handle_Lists;
