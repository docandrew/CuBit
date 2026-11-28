-- W8's broken variant: the revoker checks H's life (and that it is not
-- exiting) under the object lock, takes no pin, and edits in a later hold.
package W8_Lifetime_Pin.Broken with SPARK_Mode => Off is
   function Enabled (S : State; T : Step) return Boolean;
   procedure Apply (S : in out State; T : Step);
end W8_Lifetime_Pin.Broken;
