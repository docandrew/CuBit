-- W6's broken variant: the event reads the object binding without checking
-- the binder's generation, so a binding cut by Revoke still carries events.
package W6_Bindings.Broken with SPARK_Mode => Off is
   procedure Apply (S : in out State; T : Step);
end W6_Bindings.Broken;
