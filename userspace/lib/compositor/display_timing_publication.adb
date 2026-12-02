------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body Display_Timing_Publication is
   function Fire_At (S : Sample; Now, Cost_Us : Time_Us) return Time_Us with SPARK_Mode is
      --  The reader's frame and Desktop's lead, as Compose_At's cost (its
      --  margin then covers the hand-off between the processes).
      Lead : constant Time_Us :=
        (if Cost_Us > Compositor_Pacing.Maximum_Cost_Us then Compositor_Pacing.Maximum_Cost_Us + 1
         else Time_Us'Min (Cost_Us + S.Lead_Us, Compositor_Pacing.Maximum_Cost_Us + 1));
      State : constant Compositor_Pacing.State :=
        (Latch_Us => S.Latch_Us, Period_Us => S.Period_Us, Cost_Us => Lead);
   begin
      return Compositor_Pacing.Compose_At (State, Now);
   end Fire_At;

   procedure Initialize (P : in out Page) is
   begin
      for Display in Display_Index loop
         P.Slots (Display).Sequence := 0;
         P.Slots (Display).Latch_Us := 0;
         P.Slots (Display).Period_Us := 0;
         P.Slots (Display).Lead_Us := 0;
      end loop;
      P.Header := Word (Magic);
   end Initialize;

   procedure Publish (P : in out Page; Display : Display_Index; Value : Sample) is
      Sequence : constant Word := P.Slots (Display).Sequence;
   begin
      --  Odd while the sample changes.
      P.Slots (Display).Sequence := Sequence + 1;
      P.Slots (Display).Latch_Us := Word (Value.Latch_Us);
      P.Slots (Display).Period_Us := Word (Value.Period_Us);
      P.Slots (Display).Lead_Us := Word (Value.Lead_Us);
      P.Slots (Display).Sequence := Sequence + 2;
   end Publish;

   procedure Read (P : Page; Display : Display_Index; Value : out Sample; Found : out Boolean) is
      Before, After : Word;
      Taken : Sample;
   begin
      Value := No_Sample;
      Found := False;
      if Unsigned_64 (P.Header) /= Magic then
         return;
      end if;
      for Attempt in 1 .. Attempts loop
         Before := P.Slots (Display).Sequence;
         if Before mod 2 = 0 then
            Taken := (Latch_Us => Time_Us (P.Slots (Display).Latch_Us),
                      Period_Us => Time_Us (P.Slots (Display).Period_Us),
                      Lead_Us => Time_Us (P.Slots (Display).Lead_Us));
            After := P.Slots (Display).Sequence;
            if After = Before then
               if Valid (Taken) then
                  Value := Taken;
                  Found := True;
               end if;
               return;
            end if;
         end if;
      end loop;
   end Read;
end Display_Timing_Publication;
