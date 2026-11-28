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
-- * Call_Page: a call that takes handles back (its Take_Capacity) holds
--   one (ThreadEntry.callTransfer) until it ends. Reply_Capacity is how
--   many handles the caller takes back; a reply with handles puts them in
--   Handles (Reply_Count). Answered says a server's reply arrived. (The
--   call's own handles stay in the caller's table until its meeting:
--   ThreadEntry.callEntries.)
-- * Reply_Page: a meeting's handles while they cross (Transfer_Direct):
--   scratch for the length of a reply with handles, and a receiving
--   thread's page (ThreadEntry.recvPage) for what a request brings.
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
        Reply_Capacity : CT.Handle_Count   := 0;
        Reply_Count    : CT.Handle_Count   := 0;
        -- The reply's handles in the caller's table (Reply_Count of them).
        Handles        : PT.Handle_Array;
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


end Transfer_Bundles;
