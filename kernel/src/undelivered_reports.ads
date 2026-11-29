-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Undelivered reports: what the kernel says on the console when a request
-- was taken by a receiver but could not be written to it (another thread
-- unmapped the receive buffer after the receive's check; S2 review).
--
-- @description
-- Every such loss is counted in the receiver's mailbox (Mailbox.
-- undelivered), and none is silent. A process that races its own unmaps
-- could make the kernel print without limit, so the console lines are
-- bounded: at most Lines_Per_Window per receiving process in a window of
-- Window_Ms milliseconds. A window opens at the first loss after the last
-- window closed. The losses a window did not print are counted, and the
-- count is printed on the first line of the next window. Nothing is
-- random or keyed: the same losses at the same times print the same lines.
--
-- Classify names what became of the request, so a line tells a caller
-- that was answered from one that had already given up and from a
-- one-way message that nobody will hear about.
--
-- Proved (level 2, tests/undelivered-reports): Note prints at most
-- Lines_Per_Window lines in a window; every loss it does not print is
-- counted (saturating) and carried to the next window's first line; a
-- window's first loss is always printed; the window opens at that loss.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Undelivered_Reports with SPARK_Mode is

    -- What became of a request taken but never written to its receiver.
    type Outcome is
      (Caller_Answered,  -- its caller was still waiting and was answered now
       Caller_Gave_Up,   -- a reply was owed, but its caller had stopped waiting
       One_Way);         -- nothing was owed: a one-way message or an event

    -- Reply_Owed: the request came with a reply authority (a call, or an
    -- asynchronous request). Answered: ending that authority woke a caller
    -- or completed a request, which only an owed reply can do.
    function Classify (Reply_Owed, Answered : Boolean) return Outcome is
      (if Answered then Caller_Answered
       elsif Reply_Owed then Caller_Gave_Up
       else One_Way)
    with Pre => (if Answered then Reply_Owed);

    -- The bound. Four lines name the receiver, the senders and what became
    -- of their requests; the count in the mailbox keeps the rest.
    Lines_Per_Window : constant := 4;
    Window_Ms        : constant := 5_000;

    subtype Milliseconds is Unsigned_64;
    subtype Line_Count is Natural range 0 .. Lines_Per_Window;
    subtype Loss_Count is Unsigned_64;

    type Limiter is record
        Open      : Boolean := False;      -- a window is open
        Opened    : Milliseconds := 0;     -- when it opened
        Printed   : Line_Count := 0;       -- lines printed in it
        Unprinted : Loss_Count := 0;       -- losses it did not print
    end record;

    Closed : constant Limiter :=
      (Open => False, Opened => 0, Printed => 0, Unprinted => 0);

    -- A window open at Opened is over at Now (the clock never goes back;
    -- a Now before Opened closes it too, so the bound holds regardless).
    function Expired (Opened, Now : Milliseconds) return Boolean is
      (Now < Opened or else Now - Opened >= Window_Ms);

    function Opens_Window (L : Limiter; Now : Milliseconds) return Boolean is
      (not L.Open or else Expired (L.Opened, Now));

    function Plus_One (N : Loss_Count) return Loss_Count is
      (if N = Loss_Count'Last then N else N + 1);

    -- One loss at Now. Print: print its line. Carried: losses the previous
    -- window did not print, to be said on this line (0 unless this loss
    -- opens a window).
    procedure Note (L : in out Limiter; Now : Milliseconds;
                    Print : out Boolean; Carried : out Loss_Count)
    with Post =>
      (if Opens_Window (L'Old, Now) then
         Print
         and then L = (Open => True, Opened => Now, Printed => 1, Unprinted => 0)
         and then Carried = (if L'Old.Open then L'Old.Unprinted else 0)
       else
         Carried = 0
         and then L.Open
         and then L.Opened = L'Old.Opened
         and then Print = (L'Old.Printed < Lines_Per_Window)
         and then (if Print then
                     L.Printed = L'Old.Printed + 1
                     and then L.Unprinted = L'Old.Unprinted
                   else
                     L.Printed = L'Old.Printed
                     and then L.Unprinted = Plus_One (L'Old.Unprinted)));

end Undelivered_Reports;
