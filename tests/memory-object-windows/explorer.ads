------------------------------------------------------------------------------
--  Every interleaving of a window model's steps, enumerated depth first
--  over distinct states. A model's steps are its critical sections, so any
--  interleaving of the parties is a sequence of them. Safe is checked at
--  every state reached, Settled_Ok at every state where no step is enabled.
--  A cycle (a state reached again on its own path) or a path longer than
--  Max_Depth counts as unsafe: a livelock. Correct models have neither.
--  Test-only (memory objects, IPC revision 2, S3a).
------------------------------------------------------------------------------
generic
   type State is private;
   type Step is (<>);
   Initial : State;
   with function Enabled (S : State; T : Step) return Boolean;
   with procedure Apply (S : in out State; T : Step);
   with function Safe (S : State) return Boolean;
   with function Settled_Ok (S : State) return Boolean;
   Max_Depth : Positive := 200;
package Explorer with SPARK_Mode => Off is

   type Result is record
      Visits : Natural := 0;
      Ends   : Natural := 0;
      Unsafe : Natural := 0;
      Livelocks : Natural := 0;
   end record;

   function Run return Result;

end Explorer;
