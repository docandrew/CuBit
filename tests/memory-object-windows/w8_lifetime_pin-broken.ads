-- W8's broken variants. No_Pin: the revoker checks H's life (and that it
-- is not exiting) under the object lock, takes no pin, and edits in a later
-- hold. No_Wake: the last unpin does not put H back on the reaper's queue.
-- Freeze_Pinned: the revoker may be descheduled while it holds a pin.
package W8_Lifetime_Pin.Broken with SPARK_Mode => Off is
   type Variant is (No_Pin, No_Wake, Freeze_Pinned);
   generic
      V : Variant;
   function Enabled (S : State; T : Step) return Boolean;
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W8_Lifetime_Pin.Broken;
