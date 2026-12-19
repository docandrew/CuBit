------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Atomics with SPARK_Mode => Off is

   Atomic_Relaxed : constant := 0;
   Atomic_Acquire : constant := 2;
   Atomic_Release : constant := 3;
   Atomic_Acq_Rel : constant := 4;
   Atomic_Seq_Cst : constant := 5;

   subtype Mem_Model is Integer range Atomic_Relaxed .. Atomic_Seq_Cst;

   function To_Model (Order : Memory_Order) return Mem_Model;
   function Load_Model (Order : Memory_Order) return Mem_Model;
   function Store_Model (Order : Memory_Order) return Mem_Model;
   function Failure_Model
     (Failure : Memory_Order;
      Success : Memory_Order) return Mem_Model;

   function To_Model (Order : Memory_Order) return Mem_Model is
     (case Order is
        when Relaxed => Atomic_Relaxed,
        when Acquire => Atomic_Acquire,
        when Release => Atomic_Release,
        when Acq_Rel => Atomic_Acq_Rel,
        when Seq_Cst => Atomic_Seq_Cst);

   function Load_Model (Order : Memory_Order) return Mem_Model is
     (case Order is
        when Relaxed           => Atomic_Relaxed,
        when Acquire | Acq_Rel => Atomic_Acquire,
        when Release | Seq_Cst => Atomic_Seq_Cst);

   function Store_Model (Order : Memory_Order) return Mem_Model is
     (case Order is
        when Relaxed           => Atomic_Relaxed,
        when Release | Acq_Rel => Atomic_Release,
        when Acquire | Seq_Cst => Atomic_Seq_Cst);

   function Failure_Model
     (Failure : Memory_Order;
      Success : Memory_Order) return Mem_Model
   is
      F : Memory_Order :=
        (case Failure is
           when Relaxed           => Relaxed,
           when Acquire           => Acquire,
           when Release | Acq_Rel => Acquire,
           when Seq_Cst           => Seq_Cst);
   begin
      if Success = Relaxed then
         F := Relaxed;
      elsif (Success = Acquire or else Success = Release or else Success = Acq_Rel)
        and then F = Seq_Cst
      then
         F := Acquire;
      end if;
      if Success = Release and then F = Acquire then
         F := Relaxed;
      end if;
      return To_Model (F);
   end Failure_Model;

   generic
      type Word_Type is mod <>;
   function Builtin_Load
     (Ptr   : System.Address;
      Model : Mem_Model) return Word_Type
   with Import, Convention => Intrinsic, External_Name => "__atomic_load_n";

   generic
      type Word_Type is mod <>;
   procedure Builtin_Store
     (Ptr   : System.Address;
      Value : Word_Type;
      Model : Mem_Model)
   with Import, Convention => Intrinsic, External_Name => "__atomic_store_n";

   generic
      type Word_Type is mod <>;
   function Builtin_Exchange
     (Ptr   : System.Address;
      Value : Word_Type;
      Model : Mem_Model) return Word_Type
   with Import, Convention => Intrinsic, External_Name => "__atomic_exchange_n";

   generic
      type Word_Type is mod <>;
   function Builtin_Compare_Exchange
     (Ptr           : System.Address;
      Expected      : System.Address;
      Desired       : Word_Type;
      Weak          : Boolean;
      Success_Model : Mem_Model;
      Failure_Model : Mem_Model) return Boolean
   with Import, Convention => Intrinsic, External_Name => "__atomic_compare_exchange_n";

   generic
      type Word_Type is mod <>;
   function Builtin_Fetch_Add
     (Ptr   : System.Address;
      Value : Word_Type;
      Model : Mem_Model) return Word_Type
   with Import, Convention => Intrinsic, External_Name => "__atomic_fetch_add";

   procedure Builtin_Thread_Fence (Model : Mem_Model)
   with Import, Convention => Intrinsic, External_Name => "__atomic_thread_fence";

   function Raw_Load_32 is new Builtin_Load (Unsigned_32);
   procedure Raw_Store_32 is new Builtin_Store (Unsigned_32);
   function Raw_Exchange_32 is new Builtin_Exchange (Unsigned_32);
   function Raw_CAS_32 is new Builtin_Compare_Exchange (Unsigned_32);
   function Raw_Fetch_Add_32 is new Builtin_Fetch_Add (Unsigned_32);

   function Raw_Load_64 is new Builtin_Load (Unsigned_64);
   procedure Raw_Store_64 is new Builtin_Store (Unsigned_64);
   function Raw_Exchange_64 is new Builtin_Exchange (Unsigned_64);
   function Raw_CAS_64 is new Builtin_Compare_Exchange (Unsigned_64);
   function Raw_Fetch_Add_64 is new Builtin_Fetch_Add (Unsigned_64);

   function Load_32
     (Where : System.Address;
      Order : Memory_Order := Seq_Cst) return Unsigned_32 is
   begin
      return Raw_Load_32 (Where, Load_Model (Order));
   end Load_32;

   procedure Store_32
     (Where : System.Address;
      Value : Unsigned_32;
      Order : Memory_Order := Seq_Cst) is
   begin
      Raw_Store_32 (Where, Value, Store_Model (Order));
   end Store_32;

   function Exchange_32
     (Where : System.Address;
      Value : Unsigned_32;
      Order : Memory_Order := Seq_Cst) return Unsigned_32 is
   begin
      return Raw_Exchange_32 (Where, Value, To_Model (Order));
   end Exchange_32;

   function Compare_Exchange_32
     (Where         : System.Address;
      Expected      : in out Unsigned_32;
      Desired       : Unsigned_32;
      Success_Order : Memory_Order := Seq_Cst;
      Failure_Order : Memory_Order := Seq_Cst;
      Weak          : Boolean := False) return Boolean
   is
      Local_Expected : aliased Unsigned_32 := Expected;
      Matched        : Boolean;
   begin
      Matched := Raw_CAS_32
        (Where,
         Local_Expected'Address,
         Desired,
         Weak,
         To_Model (Success_Order),
         Failure_Model (Failure_Order, Success_Order));
      Expected := Local_Expected;
      return Matched;
   end Compare_Exchange_32;

   function Fetch_Add_32
     (Where : System.Address;
      Value : Unsigned_32;
      Order : Memory_Order := Seq_Cst) return Unsigned_32 is
   begin
      return Raw_Fetch_Add_32 (Where, Value, To_Model (Order));
   end Fetch_Add_32;

   function Load_64
     (Where : System.Address;
      Order : Memory_Order := Seq_Cst) return Unsigned_64 is
   begin
      return Raw_Load_64 (Where, Load_Model (Order));
   end Load_64;

   procedure Store_64
     (Where : System.Address;
      Value : Unsigned_64;
      Order : Memory_Order := Seq_Cst) is
   begin
      Raw_Store_64 (Where, Value, Store_Model (Order));
   end Store_64;

   function Exchange_64
     (Where : System.Address;
      Value : Unsigned_64;
      Order : Memory_Order := Seq_Cst) return Unsigned_64 is
   begin
      return Raw_Exchange_64 (Where, Value, To_Model (Order));
   end Exchange_64;

   function Compare_Exchange_64
     (Where         : System.Address;
      Expected      : in out Unsigned_64;
      Desired       : Unsigned_64;
      Success_Order : Memory_Order := Seq_Cst;
      Failure_Order : Memory_Order := Seq_Cst;
      Weak          : Boolean := False) return Boolean
   is
      Local_Expected : aliased Unsigned_64 := Expected;
      Matched        : Boolean;
   begin
      Matched := Raw_CAS_64
        (Where,
         Local_Expected'Address,
         Desired,
         Weak,
         To_Model (Success_Order),
         Failure_Model (Failure_Order, Success_Order));
      Expected := Local_Expected;
      return Matched;
   end Compare_Exchange_64;

   function Fetch_Add_64
     (Where : System.Address;
      Value : Unsigned_64;
      Order : Memory_Order := Seq_Cst) return Unsigned_64 is
   begin
      return Raw_Fetch_Add_64 (Where, Value, To_Model (Order));
   end Fetch_Add_64;

   procedure Fence (Order : Memory_Order := Seq_Cst) is
   begin
      Builtin_Thread_Fence (To_Model (Order));
   end Fence;

   procedure Store_Release_32 (Where : System.Address; Value : Unsigned_32) is
   begin
      Store_32 (Where, Value, Release);
   end Store_Release_32;

   procedure Store_Release_64 (Where : System.Address; Value : Unsigned_64) is
   begin
      Store_64 (Where, Value, Release);
   end Store_Release_64;

end CuBit.Atomics;
