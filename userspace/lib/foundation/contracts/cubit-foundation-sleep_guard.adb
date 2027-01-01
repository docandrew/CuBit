------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.Sleep_Guard with
   SPARK_Mode => On
is

   procedure Mark_Armed (G : in out Guard) is
   begin
      G.Current := Armed;
   end Mark_Armed;

   procedure Abort_Prepare (G : in out Guard) is
   begin
      G.Current := Idle;
   end Abort_Prepare;

   procedure Enter_Sleep (G : in out Guard) is
   begin
      G.Current := Sleeping;
   end Enter_Sleep;

   procedure Finish_Sleep (G : in out Guard) is
   begin
      G.Current := Idle;
   end Finish_Sleep;

   procedure Lemma_Sleep_Protocol_Round_Trip is
      G_Abort : Guard := Begin_Prepare;
      G_Sleep : Guard := Begin_Prepare;
   begin
      pragma Assert (Phase (G_Abort) = Preparing);
      Abort_Prepare (G_Abort);
      pragma Assert (Is_Idle (G_Abort));

      Mark_Armed (G_Sleep);
      pragma Assert (Sleep_Ready (G_Sleep));
      Enter_Sleep (G_Sleep);
      pragma Assert (Phase (G_Sleep) = Sleeping);
      Finish_Sleep (G_Sleep);
      pragma Assert (Is_Idle (G_Sleep));
   end Lemma_Sleep_Protocol_Round_Trip;

end CuBit.Foundation.Sleep_Guard;
