------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  The clock publication's conversion (clock_publication.ads).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Clock_Publication with SPARK_Mode is

   --  Unsigned arithmetic GNATprove checks for wrap-around like signed
   --  overflow, so a proof of this body is a proof that nothing wraps.
   type Exact is mod 2 ** 64 with Annotate => (GNATprove, No_Wrap_Around);

   --  The two 32-bit halves of a tick count below 2**63 (or 2**59 for slow).
   High_Limit : constant := 2 ** 31;

   --  floor (Ticks * Frac / 2**32) for a sub-nanosecond fractional scale.
   --  Returns whole Nanoseconds contributed by the fractional scale, bounded
   --  by Ticks (hence <= Maximum_Elapsed). Kept separate so its proof matches
   --  the 32-bit split directly without any ghost loop on the read path.
   function Fractional_Nanoseconds
     (Ticks : Elapsed_Ticks; Frac : Fractional_Scale)
      return Elapsed_Nanosecond_Count
   with Post => Fractional_Nanoseconds'Result
                  = Nanoseconds (Unsigned_64 (Ticks / One_Nanosecond_Unit)
                                   * Unsigned_64 (Frac))
                    + Nanoseconds (Unsigned_64 (Ticks mod One_Nanosecond_Unit)
                                     * Unsigned_64 (Frac)
                                     / One_Nanosecond_Unit)
                and then Fractional_Nanoseconds'Result <= Nanoseconds (Ticks)
                and then (if Frac = 0 then Fractional_Nanoseconds'Result = 0),
        Inline;

   function Fractional_Nanoseconds
     (Ticks : Elapsed_Ticks; Frac : Fractional_Scale)
      return Elapsed_Nanosecond_Count
   is
      S    : constant Exact := Exact (Frac);
      High : constant Exact := Exact (Ticks) / One_Nanosecond_Unit;
      Low  : constant Exact := Exact (Ticks) mod One_Nanosecond_Unit;
      Whole, Part : Exact;
   begin
      pragma Assert (High < High_Limit);
      pragma Assert (Exact (Ticks) = High * One_Nanosecond_Unit + Low);
      --  High * S <= High * 2**32 < 2**63.
      pragma Assert (High * S <= High * One_Nanosecond_Unit);
      Whole := High * S;
      --  Low * S <= (2**32 - 1) * 2**32 < 2**64.
      pragma Assert (Low * S <= Low * One_Nanosecond_Unit);
      Part := Low * S / One_Nanosecond_Unit;
      pragma Assert (Part <= Low);
      return Elapsed_Nanosecond_Count (Whole + Part);
   end Fractional_Nanoseconds;

   function Elapsed_Nanoseconds
     (Ticks : Elapsed_Ticks; Scale : Tick_Scale)
      return Elapsed_Nanosecond_Count
   is
      T      : constant Exact := Exact (Ticks);
      Q      : constant Exact := Exact (Scale) / One_Nanosecond_Unit;
      R      : constant Fractional_Scale := Scale mod One_Nanosecond;
      Int_Ns : Exact;
      Frac   : Exact;
   begin
      pragma Assert (Q <= Maximum_Ns_Per_Tick);

      --  Integer nanoseconds per tick: T * Q.
      --  If Scale <= One_Nanosecond, Q <= 1 (and R = 0 when Q = 1).
      --  Otherwise T <= Slow_Maximum_Ticks (2**59 - 1) and Q <= 10 (R = 0 when Q = 10).
      if Scale <= One_Nanosecond then
         pragma Assert (Q = 0 or else (Q = 1 and then R = 0));
      else
         pragma Assert (T <= Exact (Slow_Maximum_Ticks));
         pragma Assert (Q < Maximum_Ns_Per_Tick or else R = 0);
      end if;
      Int_Ns := T * Q;
      Frac := Exact (Fractional_Nanoseconds (Ticks, R));
      pragma Assert (Frac <= T);
      if R = 0 then
         pragma Assert (Frac = 0);
      end if;
      pragma Assert (Int_Ns + Frac <= Exact (Maximum_Elapsed));
      return Elapsed_Nanosecond_Count (Int_Ns + Frac);
   end Elapsed_Nanoseconds;

   procedure Convert
     (P       : Parameters;
      Counter : Counter_Ticks;
      Time    : out Nanoseconds;
      Success : out Boolean)
   is
   begin
      Success := Readable (P, Counter);
      Time := (if Success then Time_At (P, Counter) else 0);
   end Convert;

   --  A product of a 32-bit value and a fractional scale stays below 2**64.
   procedure Lemma_Bounded_Product (A, S : Exact)
   with Ghost,
        Pre  => A < One_Nanosecond_Unit and then S <= One_Nanosecond_Unit,
        Post => A * S <= A * One_Nanosecond_Unit;

   procedure Lemma_Bounded_Product (A, S : Exact) is
   begin
      --  Induction on A: each step adds S <= 2**32 to the product.
      for I in 0 .. A loop
         if I > 0 then
            pragma Assert (I * S = (I - 1) * S + S);
         end if;
         pragma Loop_Invariant (I * S <= I * One_Nanosecond_Unit);
      end loop;
   end Lemma_Bounded_Product;

   --  X * S <= Y * S for X <= Y, both products below 2**64.
   procedure Lemma_Scaled_Monotonic (X, Y, S : Exact)
   with Ghost,
        Pre  => X <= Y and then Y < One_Nanosecond_Unit
                and then S <= One_Nanosecond_Unit,
        Post => X * S <= Y * S;

   procedure Lemma_Scaled_Monotonic (X, Y, S : Exact) is
      D : constant Exact := Y - X;
   begin
      Lemma_Bounded_Product (Y, S);
      Lemma_Bounded_Product (X, S);
      Lemma_Bounded_Product (D, S);
      pragma Assert (Y * S = X * S + D * S);
   end Lemma_Scaled_Monotonic;

   --  Addition is monotonic when the larger sum does not wrap.
   procedure Lemma_Add_Monotonic (A, B, C : Exact)
   with Ghost,
        Pre  => A <= B and then B <= Exact'Last - C,
        Post => A + C <= B + C and then C + A <= C + B;

   procedure Lemma_Add_Monotonic (A, B, C : Exact) is
      pragma Unreferenced (A, B, C);
   begin
      null;
   end Lemma_Add_Monotonic;

   --  Strict addition monotonicity when the larger sum does not wrap.
   procedure Lemma_Add_Strict (A, B, C : Exact)
   with Ghost,
        Pre  => A < B and then B <= Exact'Last - C,
        Post => C + A < C + B;

   procedure Lemma_Add_Strict (A, B, C : Exact) is
      pragma Unreferenced (A, B, C);
   begin
      null;
   end Lemma_Add_Strict;

   --  Converting a non-wrapping Exact sum to Nanoseconds preserves addition.
   procedure Lemma_Exact_Sum (A, B : Exact)
   with Ghost,
        Pre  => A <= Exact'Last - B,
        Post => Nanoseconds (A + B) = Nanoseconds (A) + Nanoseconds (B);

   procedure Lemma_Exact_Sum (A, B : Exact) is
      pragma Unreferenced (A, B);
   begin
      null;
   end Lemma_Exact_Sum;

   --  X * Q <= Y * Q for bounded whole-nanosecond multiplier Q.
   procedure Lemma_Whole_Monotonic (X, Y, Q : Exact)
   with Ghost,
        Pre  => X <= Y and then Q <= Maximum_Ns_Per_Tick
                and then (Q <= 1 or else Y <= Exact (Slow_Maximum_Ticks))
                and then Y <= Exact (Maximum_Ticks),
        Post => X * Q <= Y * Q;

   procedure Lemma_Whole_Monotonic (X, Y, Q : Exact) is
   begin
      if Q = 0 then
         pragma Assert (X * Q = 0 and then Y * Q = 0);
      elsif Q = 1 then
         pragma Assert (X * Q = X and then Y * Q = Y);
      else
         for I in 0 .. Q loop
            if I > 0 then
               pragma Assert (X * (I - 1) <= Y * (I - 1));
               pragma Assert
                 (Y * (I - 1) <= Exact (Slow_Maximum_Ticks) * (I - 1));
               pragma Assert (X * I = X * (I - 1) + X);
               pragma Assert (Y * I = Y * (I - 1) + Y);
               Lemma_Add_Monotonic (X * (I - 1), Y * (I - 1), X);
               Lemma_Add_Monotonic (X, Y, Y * (I - 1));
            end if;
            pragma Loop_Invariant (X * I <= Y * I);
            pragma Loop_Invariant (Y * I <= Exact (Slow_Maximum_Ticks) * I);
         end loop;
      end if;
   end Lemma_Whole_Monotonic;

   --  The fraction a low half contributes is less than one whole step.
   procedure Lemma_Fraction_Below_Step (L, S : Exact)
   with Ghost,
        Pre  => L < One_Nanosecond_Unit and then S in 1 .. One_Nanosecond_Unit,
        Post => L * S / One_Nanosecond_Unit < S;

   procedure Lemma_Fraction_Below_Step (L, S : Exact) is
   begin
      if S = One_Nanosecond_Unit then
         pragma Assert (L * One_Nanosecond_Unit / One_Nanosecond_Unit = L);
         pragma Assert (L * S = L * One_Nanosecond_Unit);
      else
         Lemma_Scaled_Monotonic (L, One_Nanosecond_Unit - 1, S);
         pragma Assert
           ((One_Nanosecond_Unit - 1) * S + S = One_Nanosecond_Unit * S);
         pragma Assert (L * S < One_Nanosecond_Unit * S);
      end if;
   end Lemma_Fraction_Below_Step;

   procedure Lemma_Fractional_Monotonic
     (Earlier, Later : Elapsed_Ticks; Frac : Fractional_Scale)
   with Ghost,
        Pre  => Earlier <= Later,
        Post => Fractional_Nanoseconds (Earlier, Frac)
                  <= Fractional_Nanoseconds (Later, Frac);

   procedure Lemma_Fractional_Monotonic
     (Earlier, Later : Elapsed_Ticks; Frac : Fractional_Scale)
   is
      S  : constant Exact := Exact (Frac);
      HE : constant Exact := Exact (Earlier) / One_Nanosecond_Unit;
      LE : constant Exact := Exact (Earlier) mod One_Nanosecond_Unit;
      HL : constant Exact := Exact (Later) / One_Nanosecond_Unit;
      LL : constant Exact := Exact (Later) mod One_Nanosecond_Unit;
   begin
      if S = 0 then
         return;
      end if;
      pragma Assert (HE <= HL and then HL < High_Limit);
      Lemma_Scaled_Monotonic (HE, HL, S);
      Lemma_Bounded_Product (HE, S);
      Lemma_Bounded_Product (LE, S);
      Lemma_Bounded_Product (HL, S);
      Lemma_Bounded_Product (LL, S);
      if HE = HL then
         Lemma_Scaled_Monotonic (LE, LL, S);
         pragma Assert
           (LE * S / One_Nanosecond_Unit <= LL * S / One_Nanosecond_Unit);
         Lemma_Add_Monotonic
           (LE * S / One_Nanosecond_Unit,
            LL * S / One_Nanosecond_Unit,
            HE * S);
      else
         Lemma_Fraction_Below_Step (LE, S);
         Lemma_Scaled_Monotonic (HE + 1, HL, S);
         pragma Assert (HE * S + S = (HE + 1) * S);
         Lemma_Add_Strict (LE * S / One_Nanosecond_Unit, S, HE * S);
         pragma Assert (HE * S + LE * S / One_Nanosecond_Unit < HL * S);
         Lemma_Add_Monotonic (0, LL * S / One_Nanosecond_Unit, HL * S);
      end if;
      pragma Assert
        (HE * S + LE * S / One_Nanosecond_Unit
         <= HL * S + LL * S / One_Nanosecond_Unit);
      Lemma_Exact_Sum (HE * S, LE * S / One_Nanosecond_Unit);
      Lemma_Exact_Sum (HL * S, LL * S / One_Nanosecond_Unit);
   end Lemma_Fractional_Monotonic;

   procedure Lemma_Elapsed_Decompose
     (Ticks : Elapsed_Ticks; Scale : Tick_Scale)
   with Ghost,
        Pre  => Ticks <= Tick_Limit (Scale),
        Post => Elapsed_Nanoseconds (Ticks, Scale)
                  = Nanoseconds
                      (Exact (Ticks) * (Exact (Scale) / One_Nanosecond_Unit)
                       + Exact (Fractional_Nanoseconds
                                  (Ticks, Scale mod One_Nanosecond)));

   procedure Lemma_Elapsed_Decompose
     (Ticks : Elapsed_Ticks; Scale : Tick_Scale)
   is
      T    : constant Exact := Exact (Ticks);
      Q    : constant Exact := Exact (Scale) / One_Nanosecond_Unit;
      R    : constant Fractional_Scale := Scale mod One_Nanosecond;
      Frac : constant Exact := Exact (Fractional_Nanoseconds (Ticks, R));
   begin
      if Scale <= One_Nanosecond then
         if Q = 0 then
            pragma Assert (T * Q = 0);
         else
            pragma Assert (Q = 1 and then R = 0 and then Frac = 0);
         end if;
      else
         pragma Assert (T <= Exact (Slow_Maximum_Ticks));
         if R = 0 then
            pragma Assert (Frac = 0);
            pragma Assert
              (T * Q <= Exact (Slow_Maximum_Ticks) * Maximum_Ns_Per_Tick);
         else
            pragma Assert (Q <= Maximum_Ns_Per_Tick - 1);
            pragma Assert (Frac <= T);
            pragma Assert
              (T * Q
               <= Exact (Slow_Maximum_Ticks) * (Maximum_Ns_Per_Tick - 1));
         end if;
      end if;
      Lemma_Exact_Sum (T * Q, Frac);
      pragma Assert
        (Nanoseconds (T * Q)
         = Nanoseconds
             (Unsigned_64 (Ticks) * Unsigned_64 (Scale / One_Nanosecond)));
      pragma Assert
        (Nanoseconds (Frac)
         = Nanoseconds (Unsigned_64 (Ticks / One_Nanosecond_Unit)
                          * Unsigned_64 (Scale mod One_Nanosecond))
           + Nanoseconds (Unsigned_64 (Ticks mod One_Nanosecond_Unit)
                            * Unsigned_64 (Scale mod One_Nanosecond)
                            / One_Nanosecond_Unit));
      pragma Assert
        (Nanoseconds (T * Q) + Nanoseconds (Frac)
         = Elapsed_Nanoseconds (Ticks, Scale));
   end Lemma_Elapsed_Decompose;

   procedure Lemma_Elapsed_Monotonic
     (Earlier, Later : Elapsed_Ticks; Scale : Tick_Scale)
   is
      TE     : constant Exact := Exact (Earlier);
      TL     : constant Exact := Exact (Later);
      Q      : constant Exact := Exact (Scale) / One_Nanosecond_Unit;
      R      : constant Fractional_Scale := Scale mod One_Nanosecond;
      Frac_E : constant Exact := Exact (Fractional_Nanoseconds (Earlier, R));
      Frac_L : constant Exact := Exact (Fractional_Nanoseconds (Later, R));
   begin
      Lemma_Whole_Monotonic (TE, TL, Q);
      Lemma_Fractional_Monotonic (Earlier, Later, R);
      pragma Assert (Frac_E <= TE and then Frac_L <= TL);
      pragma Assert (Frac_E <= Frac_L);
      if Scale <= One_Nanosecond then
         if Q = 0 then
            pragma Assert (TE * Q = 0 and then TL * Q = 0);
         else
            pragma Assert (Q = 1 and then R = 0);
            pragma Assert (Frac_E = 0 and then Frac_L = 0);
         end if;
      else
         pragma Assert (TL <= Exact (Slow_Maximum_Ticks));
         if R = 0 then
            pragma Assert (Frac_E = 0 and then Frac_L = 0);
            pragma Assert
              (TL * Q <= Exact (Slow_Maximum_Ticks) * Maximum_Ns_Per_Tick);
         else
            pragma Assert (Q <= Maximum_Ns_Per_Tick - 1);
            pragma Assert
              (TL * Q
               <= Exact (Slow_Maximum_Ticks) * (Maximum_Ns_Per_Tick - 1));
            pragma Assert
              (TL * Q + Frac_L
               <= Exact (Slow_Maximum_Ticks) * Maximum_Ns_Per_Tick);
         end if;
      end if;
      Lemma_Add_Monotonic (TE * Q, TL * Q, Frac_E);
      Lemma_Add_Monotonic (Frac_E, Frac_L, TL * Q);
      pragma Assert (TE * Q + Frac_E <= TL * Q + Frac_L);
      Lemma_Elapsed_Decompose (Earlier, Scale);
      Lemma_Elapsed_Decompose (Later, Scale);
   end Lemma_Elapsed_Monotonic;

   procedure Lemma_Time_Monotonic
     (P : Parameters; Earlier, Later : Counter_Ticks)
   is
      EE : Exact;
      EL : Exact;
      B  : constant Exact := Exact (P.Base_Time);
   begin
      pragma Assert (Ticks_Since (P, Earlier) <= Ticks_Since (P, Later));
      Lemma_Elapsed_Monotonic
        (Ticks_Since (P, Earlier), Ticks_Since (P, Later), P.Scale);
      EE := Exact (Elapsed_Nanoseconds (Ticks_Since (P, Earlier), P.Scale));
      EL := Exact (Elapsed_Nanoseconds (Ticks_Since (P, Later), P.Scale));
      Lemma_Add_Monotonic (EE, EL, B);
      Lemma_Exact_Sum (B, EE);
      Lemma_Exact_Sum (B, EL);
   end Lemma_Time_Monotonic;

end Clock_Publication;
