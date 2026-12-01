package body W3_Adopted_Move.Broken with SPARK_Mode => Off is

   procedure Apply (S : in out State; T : Step) is
      procedure Adopter_Left is
      begin
         S.Adopters := S.Adopters - 1;
         if not S.Creator_Live and then S.Adopters = 0 then
            S.Ending := True;
         end if;
      end Adopter_Left;
   begin
      case T is
         when Meet =>
            S.Loc := In_Receiver;
            S.Receive_Held := S.Receive_Held - 1;
            S.Receiver_Res := S.Receiver_Res + 1;
            S.Met := True;
            case V is
               when Late_Refund => null;
               when Split_Count =>
                  S.Sender_Res := S.Sender_Res - 1;
                  Adopter_Left;
            end case;
            S.Second_Half := True;
         when Meet_Second_Half =>
            case V is
               when Late_Refund => S.Sender_Res := S.Sender_Res - 1;
               when Split_Count => S.Adopters := S.Adopters + 1;
            end case;
            S.Second_Half := False;
         when Creator_Exit =>
            S.Creator_Live := False;
            if S.Adopters = 0 then
               S.Ending := True;
            end if;
         when Sender_Exit =>
            if S.Loc = In_Sender then
               S.Loc := Gone;
               S.Sender_Res := S.Sender_Res - 1;
               Adopter_Left;
            end if;
            S.Sender_Leak := S.Sender_Res /= 0;
            S.Sender_Alive := False;
         when Receiver_Close =>
            S.Loc := Gone;
            S.Receiver_Res := S.Receiver_Res - 1;
            Adopter_Left;
         when Receive_End =>
            if not S.Met then
               S.Receive_Held := S.Receive_Held - 1;
            end if;
            S.Receiving := False;
      end case;
   end Apply;

end W3_Adopted_Move.Broken;
