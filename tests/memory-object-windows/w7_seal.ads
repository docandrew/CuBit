-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W7 (S3A-DESIGN.md sections 6.1 and 8): procmgr's flow from a
-- written code object to an executable one (retire its RW mapping, flush,
-- Seal, map RX), racing another process that maps the same object RW or
-- RX, writes through any writable translation, and unmaps.
--
-- @description
-- A is procmgr's mapping (RW, installed), B another process's (asking RW
-- or RX: both initial states are explored). Writable_Attached and
-- Exec_Attached count mappings from Map_Begin until their retirement is
-- final (after the flush). Seal needs Writable_Attached = 0; Map RW needs
-- not Sealed; Map RX needs Sealed. A TLB flush drops every translation that
-- no longer has a PTE; a translation may linger until then.
-- Proved (level 2): every step keeps Invariant, so in every interleaving
-- no CPU writes the object once it is Sealed (the provenance check sees
-- what runs), no executable translation exists unless Sealed, and no
-- writable and executable translations exist together. Broken variants
-- (W7_Seal.Broken): (a) the writable count falls at the PTE edit, before
-- the flush; (b) Map RW ignores Sealed; (c) Map RX needs only that no
-- writable mapping is counted, not Sealed.
-------------------------------------------------------------------------------
package W7_Seal with SPARK_Mode is

   type PTE_Mode is (None, Writable, Executable);
   type B_Want is (Want_RW, Want_RX);
   type A_Stage is (Retire, Flush, Final, Seal, Begin_X, Install_X, Done, Refused);
   type B_Stage is (Begin_Map, Install, Live, Retire, Flush, Final, Done, Refused);

   type State is record
      PTE_A, PTE_B : PTE_Mode := None;
      -- A translation of each kind may still be cached (refilled from the
      -- PTE; dropped only by a flush).
      TLB_W_A, TLB_W_B, TLB_X_A, TLB_X_B : Boolean := False;
      Writable_Attached, Exec_Attached : Natural range 0 .. 3 := 0;
      Sealed : Boolean := False;
      A : A_Stage := Retire;
      B : B_Stage := Begin_Map;
      Want : B_Want := Want_RW;
      Write_After_Seal : Boolean := False;
   end record;

   function Start (W : B_Want) return State is
     ((PTE_A => Writable, PTE_B => None, TLB_W_A => True, TLB_W_B => False,
       TLB_X_A => False, TLB_X_B => False, Writable_Attached => 1, Exec_Attached => 0,
       Sealed => False, A => Retire, B => Begin_Map, Want => W, Write_After_Seal => False));

   RW_Initial : constant State := Start (Want_RW);
   RX_Initial : constant State := Start (Want_RX);

   type Step is
     (A_Retire, A_Flush, A_Final, A_Seal, A_Begin_X, A_Install_X,
      B_Begin, B_Install, B_Retire, B_Flush, B_Final, Write);

   function W_Translation (S : State) return Boolean is
     (S.PTE_A = Writable or else S.TLB_W_A or else S.PTE_B = Writable or else S.TLB_W_B);
   function X_Translation (S : State) return Boolean is
     (S.PTE_A = Executable or else S.TLB_X_A or else S.PTE_B = Executable or else S.TLB_X_B);

   function Safe (S : State) return Boolean is
     (not S.Write_After_Seal
      and then (if X_Translation (S) then S.Sealed)
      and then not (W_Translation (S) and then X_Translation (S)));

   function A_Counts_W (S : State) return Boolean is (S.A in Retire | Flush | Final);
   function B_Counted (S : State) return Boolean is (S.B in Install | Live | Retire | Flush | Final);
   function Bit (B : Boolean) return Natural is (if B then 1 else 0);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then S.Writable_Attached =
                 Bit (A_Counts_W (S)) + Bit (S.Want = Want_RW and then B_Counted (S))
      and then S.Exec_Attached =
                 Bit (S.A in Install_X | Done) + Bit (S.Want = Want_RX and then B_Counted (S))
      and then (if S.PTE_A = Writable or else S.TLB_W_A then A_Counts_W (S))
      and then (if S.PTE_A = Writable then S.A = Retire)
      and then (if S.PTE_A = Executable or else S.TLB_X_A then S.A = Done)
      and then (if S.PTE_A = Executable then S.TLB_X_A)
      and then (if S.PTE_B = Writable or else S.TLB_W_B then
                  S.Want = Want_RW and then B_Counted (S))
      and then (if S.PTE_B = Executable or else S.TLB_X_B then
                  S.Want = Want_RX and then B_Counted (S))
      and then (if S.PTE_B /= None then S.B = Live)
      -- B_Retire goes straight from Live to Flush.
      and then S.B /= Retire
      and then (if S.B = Live then (if S.Want = Want_RW then S.TLB_W_B else S.TLB_X_B))
      and then (if S.B = Live then S.PTE_B /= None)
      and then (if S.Sealed then S.Writable_Attached = 0)
      -- Where a cached translation may still be: A's writable one only up to
      -- its flush, B's only from its install to its flush.
      and then (if S.A not in Retire | Flush then not S.TLB_W_A)
      and then (if S.B in Begin_Map | Install | Refused | Final | Done then
                  not S.TLB_W_B and then not S.TLB_X_B)
      and then (if S.A in Begin_X | Install_X | Done then S.Sealed)
      and then (if S.Want = Want_RX and then B_Counted (S) then S.Sealed));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when A_Retire    => S.A = Retire,
        when A_Flush     => S.A = Flush,
        when A_Final     => S.A = Final,
        when A_Seal      => S.A = Seal,
        when A_Begin_X   => S.A = Begin_X,
        when A_Install_X => S.A = Install_X,
        when B_Begin     => S.B = Begin_Map,
        when B_Install   => S.B = Install,
        when B_Retire    => S.B = Live,
        when B_Flush     => S.B = Flush,
        when B_Final     => S.B = Final,
        -- A write is only interesting once Sealed (before, it is allowed).
        when Write       => S.Sealed and then W_Translation (S)
                            and then not S.Write_After_Seal);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled_Ok (S : State) return Boolean is (Safe (S));

end W7_Seal;
