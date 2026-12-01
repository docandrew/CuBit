with Interfaces;
with TLB_Reclamation;

-- Trusted x86/SMP adapter for TLB_Reclamation. No CPU hot-unplug support.
-- Each round drops every address-space tag's translations on every online
-- CPU (TLB_Context.Flush_All), not only the tag a CPU runs.
package TLB_Shootdown is
    procedure Register_CPU (CPU : TLB_Reclamation.CPU_Index);
    -- This CPU takes part in rounds: Invalidate_All may be called here.
    function This_CPU_Online return Boolean;
    -- Lock-free, allocation-free, called with maskable interrupts disabled.
    procedure Service (CPU : TLB_Reclamation.CPU_Index);
    -- Called after removing mappings, before releasing their lifetime pins.
    -- Covers all online CPUs, including other threads sharing an address space.
    -- Returns only after every target flushed; timeout is fatal, never success.
    procedure Invalidate_All;

    -- Round counters (IPC revision 2, S3a path 2; S3A-DESIGN.md 6, L2), read
    -- with acquire. Rounds_Begun advances under the round lock before the
    -- round's requests reach any CPU; Rounds_Completed is stored (release)
    -- after every target acknowledged it, with the round's number. So a
    -- reader that saw Rounds_Begun = E after its fenced page-table edit and
    -- later sees Rounds_Completed > E knows that a round begun after the
    -- edit was visible has been flushed on every CPU. Unsigned_64: they
    -- never wrap.
    function Rounds_Begun return Interfaces.Unsigned_64 with Inline;
    function Rounds_Completed return Interfaces.Unsigned_64 with Inline;
end TLB_Shootdown;
