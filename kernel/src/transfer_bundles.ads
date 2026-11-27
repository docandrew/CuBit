-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Handles in messages (IPC-013 H1): the kernel pages a handle-carrying
-- system call works in. A handle list is kilobytes (Max_Message_Handles
-- entries and capabilities) and a kernel stack is 4 KiB, so nothing of it
-- lives on the stack.
--
-- @description
-- * A list page: the caller's Transfer_List as decoded
--   (Syscall.Handle_Lists.List), for the length of the system call.
-- * Call_Page: CALL_WITH_HANDLES stages the caller's handles into Items
--   (Capability_Transfer.Moves.Stage) before the call is made, and the
--   calling thread holds the page (ThreadEntry.callTransfer) until the call
--   ends. The server takes Items whole with WAIT's Offered form while it
--   answers the call (Taken once taken). The call's moves are In_Flight in
--   the caller's table meanwhile; if the call ends without a take they are
--   restored there under the same words, never dropped (Entries_At names
--   the caller's entries for the take). Reply_Capacity is how many handles the caller
--   takes back; a reply with handles puts them in Handles (Reply_Count),
--   which is scratch for whoever holds the caller's mailbox lock before.
--   Answered says a server's reply arrived.
-- * Reply_Page: a reply's handles while they cross (Transfer_Direct),
--   scratch for the length of REPLY_WITH_HANDLES.
--
-- Pages are charged to the caller's memory account, like its handle
-- table's pages. A Call_Page's fields are protected by the caller's mailbox
-- lock.
-------------------------------------------------------------------------------
pragma Ada_2022;

with System;
with Memory_Accounting;
with Capability_Transfer;
with Process_Capabilities;

package Transfer_Bundles with SPARK_Mode => Off is
    package CT renames Capability_Transfer;
    package PT renames Process_Capabilities.Transfers;

    Page_Bytes : constant := 4096;

    type Call_Page is record
        Items          : CT.Bundle         := CT.Empty_Bundle;
        Reply_Capacity : CT.Handle_Count   := 0;
        Reply_Count    : CT.Handle_Count   := 0;
        -- The reply's handles in the caller's table (Reply_Count of them);
        -- before the reply, scratch for a take.
        Handles        : PT.Handle_Array;
        -- The call's entries (a CT.Entry_Array of Entry_Count, the caller's
        -- decoded list, which lives until its call returns): its moves are
        -- In_Flight in the caller's table until the server takes them
        -- (Taken) or the call ends and they are restored.
        Entries_At     : System.Address    := System.Null_Address;
        Entry_Count    : CT.Handle_Count   := 0;
        Taken          : Boolean           := False;
        -- A server answered the call (Process.IPC.completeReplyLocked, the
        -- caller's mailbox lock held): delivery is this, never the reply's
        -- tag, which a label-0 reply makes NULL_TAG (review MC-3).
        Answered       : Boolean           := False;
    end record;
    pragma Compile_Time_Error
      (Call_Page'Size > Page_Bytes * 8, "a call's transfer page must fit one page");

    type Reply_Page is record
        Items   : CT.Bundle := CT.Empty_Bundle;
        Handles : PT.Handle_Array;
    end record;
    pragma Compile_Time_Error
      (Reply_Page'Size > Page_Bytes * 8, "a reply's transfer page must fit one page");

    -- A page charged to Owner, or Null_Address when the account or memory
    -- refuses. Its contents are undefined: the caller initialises the
    -- record it overlays.
    procedure Allocate (Owner : Memory_Accounting.Identity; Page : out System.Address);

    -- A Call_Page with Reply_Capacity, or Null_Address.
    procedure Allocate_Call
      (Owner    : Memory_Accounting.Identity;
       Capacity : CT.Handle_Count;
       Page     : out System.Address);

    -- Returns the page and its charge. Null_Address: nothing.
    procedure Release (Page : System.Address);

    -- The call whose page this is was answered (Answered). Null_Address:
    -- a call without handles, nothing to mark.
    procedure Mark_Answered (Page : System.Address);

    --  Record where a staged call's entries are (Entries_At: the caller's
    --  CT.Entry_Array, valid until its call returns) and how many.
    procedure Record_Entries
      (Page       : System.Address;
       Entries_At : System.Address;
       Count      : CT.Handle_Count);

end Transfer_Bundles;
