-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Handles in messages (IPC-013 H1): a caller's Capability_ABI.Transfer_List
-- copied in, checked and decoded, and its results copied out, for
-- CALL_WITH_HANDLES, REPLY_WITH_HANDLES, and
-- WAIT's Offered form.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Process;
with Capability_ABI;
with Capability_Transfer;

package Syscall.Handle_Lists with SPARK_Mode => Off is
    package CT renames Capability_Transfer;
    package ABI renames Capability_ABI;

    -- A decoded list: kilobytes, so it lives in a page the system call
    -- allocates (Transfer_Bundles.Allocate), never on the kernel stack.
    type List is record
        Count    : CT.Handle_Count := 0;
        Capacity : CT.Handle_Count := 0;
        Entries  : CT.Entry_Array;
    end record;
    List_Page_Bytes : constant := 4096;
    pragma Compile_Time_Error
      (List'Size > List_Page_Bytes * 8, "a decoded handle list must fit one page");

    -- The list at Address: its header and Sent_Count entries, decoded into
    -- Item (in a page).
    -- Refusal: 0, or why the list is malformed (Invalid_Argument: unreadable,
    -- a count over Max_Message_Handles, or entry Refused malformed).
    procedure Read
      (Caller  : Process.ProcessID;
       Address : Unsigned_64;
       Item    : out List;
       Refusal : out Unsigned_64;
       Refused : out CT.Handle_Count);

    -- Device memory the list sends to Target is a claim on the platform
    -- pool, recorded before the handles move (Platform_Pool). False: no
    -- room for a claim; the caller refuses the message (Table_Full).
    function Claim
      (Caller, Target : Process.ProcessID; Item : List) return Boolean;

    -- Writes Received_Count, Refused_Entry, Refusal_Code and Outcome into
    -- the list at Address, and Received words of Words.
    procedure Write_Results
      (Caller   : Process.ProcessID;
       Address  : Unsigned_64;
       Received : CT.Handle_Count;
       Words    : CT.Word_Array;
       Refused  : CT.Handle_Count;
       Refusal  : Unsigned_64;
       Outcome  : ABI.Call_Outcome;
       OK       : out Boolean);

end Syscall.Handle_Lists;
