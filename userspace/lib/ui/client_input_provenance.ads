with Interfaces;
-- A handled-input watermark is a lower bound on application state included in
-- a frame, not proof that that input changed pixels or was physically visible.
--
-- Held inputs: an app that hands inputs on to another process (a browser's
-- page) has finished with them before their effect can be in its frame.
-- Hold_From names the first input not shown yet; a paint then captures no
-- input from it on (but never less than was published already: the
-- watermark only moves forward).
package Client_Input_Provenance with SPARK_Mode, Pure is
   subtype Serial is Interfaces.Unsigned_64;
   use type Serial;
   type State is private;
   function Handled (S : State) return Serial;
   function Active (S : State) return Serial;
   function Painting (S : State) return Boolean;
   function Frozen (S : State) return Serial;
   function Last_Published (S : State) return Serial;
   -- The first input held (0: none).
   function Held (S : State) return Serial;
   -- What a paint begun now captures.
   function Visible (S : State) return Serial;
   procedure Hold_From (S : in out State; First : Serial)
     with Post => Held (S) = First and Handled (S) = Handled (S'Old) and Active (S) = Active (S'Old) and
       Painting (S) = Painting (S'Old) and Frozen (S) = Frozen (S'Old) and
       Last_Published (S) = Last_Published (S'Old);
   procedure Begin_Event (S : in out State; ID : Serial; Accepted : out Boolean)
     with Post => (Accepted =
       (not Painting (S'Old) and Active (S'Old) = 0 and ID > Handled (S'Old))) and
       (if Accepted then Active (S) = ID and Handled (S) = Handled (S'Old) and
          Painting (S) = Painting (S'Old) and Frozen (S) = Frozen (S'Old) and
          Last_Published (S) = Last_Published (S'Old) and Held (S) = Held (S'Old)
        else S = S'Old);
   procedure Finish_Event (S : in out State; ID : Serial; Accepted : out Boolean)
     with Post => (Accepted = (ID /= 0 and Active (S'Old) = ID)) and
       (if Accepted then Handled (S) = ID and Active (S) = 0 and
          Painting (S) = Painting (S'Old) and Frozen (S) = Frozen (S'Old) and
          Last_Published (S) = Last_Published (S'Old) and Held (S) = Held (S'Old)
        else S = S'Old);
   procedure Begin_Paint (S : in out State; Accepted : out Boolean)
     with Post => (Accepted = not Painting (S'Old)) and
       (if Accepted then Painting (S) and Frozen (S) = Visible (S'Old) and
          Handled (S) = Handled (S'Old) and Active (S) = Active (S'Old) and
          Last_Published (S) = Last_Published (S'Old) and Held (S) = Held (S'Old)
        else S = S'Old);
   -- Zero means unknown/no completed input. Close the capture on every result,
   -- including rejection/cancellation/uncertainty; retry starts a fresh paint.
   procedure End_Paint
     (S : in out State; Published : Boolean; Watermark : out Serial)
     with Post => Watermark =
       (if Painting (S'Old) and Published then Frozen (S'Old) else 0) and
       not Painting (S) and Frozen (S) = 0 and
       Handled (S) = Handled (S'Old) and Active (S) = Active (S'Old) and Held (S) = Held (S'Old) and
       Last_Published (S) =
         (if Painting (S'Old) and Published then Frozen (S'Old)
          else Last_Published (S'Old)) and
       Last_Published (S) >= Last_Published (S'Old);
private
   type State is record
      Completed, In_Progress, Captured, Published_Input : Serial := 0;
      Paint_Open : Boolean := False;
      Held_From : Serial := 0;
   end record with Dynamic_Predicate =>
     Captured <= Completed and Published_Input <= Completed and
     (In_Progress = 0 or In_Progress > Completed) and
     (Paint_Open or Captured = 0) and
     (if Paint_Open then Captured >= Published_Input);
   function Handled (S : State) return Serial is (S.Completed);
   function Active (S : State) return Serial is (S.In_Progress);
   function Painting (S : State) return Boolean is (S.Paint_Open);
   function Frozen (S : State) return Serial is (S.Captured);
   function Last_Published (S : State) return Serial is (S.Published_Input);
   function Held (S : State) return Serial is (S.Held_From);
   function Visible (S : State) return Serial is
     (if S.Held_From = 0 then S.Completed
      else Serial'Max (S.Published_Input, Serial'Min (S.Completed, S.Held_From - 1)));
end Client_Input_Provenance;
