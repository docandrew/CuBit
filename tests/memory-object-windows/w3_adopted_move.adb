package body W3_Adopted_Move with SPARK_Mode is

   -- An adopter left (its capability closed): with the creator dead and no
   -- adopter left, the object ends.
   procedure Adopter_Left (S : in out State) is
   begin
      S.Adopters := S.Adopters - 1;
      if not S.Creator_Live and then S.Adopters = 0 then
         S.Ending := True;
      end if;
   end Adopter_Left;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Meet =>
            -- One step under both table locks (phase 1).
            S.Loc := In_Receiver;
            S.Receive_Held := S.Receive_Held - 1;
            S.Receiver_Res := S.Receiver_Res + 1;
            S.Sender_Res := S.Sender_Res - 1;
            S.Met := True;
         when Meet_Second_Half =>
            null;
         when Creator_Exit =>
            S.Creator_Live := False;
            if S.Adopters = 0 then
               S.Ending := True;
            end if;
         when Sender_Exit =>
            if S.Loc = In_Sender then
               S.Loc := Gone;
               S.Sender_Res := S.Sender_Res - 1;
               Adopter_Left (S);
            end if;
            S.Sender_Leak := S.Sender_Res /= 0;
            S.Sender_Alive := False;
         when Receiver_Close =>
            S.Loc := Gone;
            S.Receiver_Res := S.Receiver_Res - 1;
            Adopter_Left (S);
         when Receive_End =>
            if not S.Met then
               S.Receive_Held := S.Receive_Held - 1;
            end if;
            S.Receiving := False;
      end case;
   end Apply;

end W3_Adopted_Move;
