-- W1's broken variant: the installer checks the mark in one hold and
-- installs in the next, so a Revoke or Close between them is missed.
package W1_Install.Broken with SPARK_Mode => Off is
   function Enabled (S : State; T : Step) return Boolean;
   procedure Apply (S : in out State; T : Step);
end W1_Install.Broken;
