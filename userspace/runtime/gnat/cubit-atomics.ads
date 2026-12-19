------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Atomic memory operations and fences with explicit memory ordering for
--  32-bit and 64-bit words, wrapping GCC __atomic builtins.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

package CuBit.Atomics with Preelaborate, SPARK_Mode is

   type Memory_Order is (Relaxed, Acquire, Release, Acq_Rel, Seq_Cst);

   function Load_32
     (Where : System.Address;
      Order : Memory_Order := Seq_Cst) return Unsigned_32
   with Inline;

   procedure Store_32
     (Where : System.Address;
      Value : Unsigned_32;
      Order : Memory_Order := Seq_Cst)
   with Inline;

   function Exchange_32
     (Where : System.Address;
      Value : Unsigned_32;
      Order : Memory_Order := Seq_Cst) return Unsigned_32
   with Inline;

   function Compare_Exchange_32
     (Where         : System.Address;
      Expected      : in out Unsigned_32;
      Desired       : Unsigned_32;
      Success_Order : Memory_Order := Seq_Cst;
      Failure_Order : Memory_Order := Seq_Cst;
      Weak          : Boolean := False) return Boolean
   with Inline, SPARK_Mode => Off;

   function Fetch_Add_32
     (Where : System.Address;
      Value : Unsigned_32;
      Order : Memory_Order := Seq_Cst) return Unsigned_32
   with Inline;

   function Load_64
     (Where : System.Address;
      Order : Memory_Order := Seq_Cst) return Unsigned_64
   with Inline;

   procedure Store_64
     (Where : System.Address;
      Value : Unsigned_64;
      Order : Memory_Order := Seq_Cst)
   with Inline;

   function Exchange_64
     (Where : System.Address;
      Value : Unsigned_64;
      Order : Memory_Order := Seq_Cst) return Unsigned_64
   with Inline;

   function Compare_Exchange_64
     (Where         : System.Address;
      Expected      : in out Unsigned_64;
      Desired       : Unsigned_64;
      Success_Order : Memory_Order := Seq_Cst;
      Failure_Order : Memory_Order := Seq_Cst;
      Weak          : Boolean := False) return Boolean
   with Inline, SPARK_Mode => Off;

   function Fetch_Add_64
     (Where : System.Address;
      Value : Unsigned_64;
      Order : Memory_Order := Seq_Cst) return Unsigned_64
   with Inline;

   procedure Fence (Order : Memory_Order := Seq_Cst)
   with Inline;

   function Load_Acquire_32 (Where : System.Address) return Unsigned_32 is
     (Load_32 (Where, Acquire))
   with Inline;

   procedure Store_Release_32 (Where : System.Address; Value : Unsigned_32)
   with Inline;

   function Load_Acquire_64 (Where : System.Address) return Unsigned_64 is
     (Load_64 (Where, Acquire))
   with Inline;

   procedure Store_Release_64 (Where : System.Address; Value : Unsigned_64)
   with Inline;

end CuBit.Atomics;
