-- W3's broken variants: the meeting in two steps, the second after the
-- table locks are released (phase 2). Late_Refund: the sender's refund is
-- the second step. Split_Count: the capability leaves the object's adopter
-- count in the first step and rejoins it in the second.
package W3_Adopted_Move.Broken with SPARK_Mode => Off is
   type Variant is (Late_Refund, Split_Count);
   -- Between the halves no table lock is held: exits and closes may come.
   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Meet             => S.Loc = In_Sender and then S.Sender_Alive
                                 and then S.Receiving and then S.Receive_Held = 1
                                 and then not S.Second_Half,
        when Meet_Second_Half => S.Second_Half,
        when Creator_Exit     => S.Creator_Live,
        when Sender_Exit      => S.Sender_Alive,
        when Receiver_Close   => S.Loc = In_Receiver,
        when Receive_End      => S.Receiving);
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W3_Adopted_Move.Broken;
