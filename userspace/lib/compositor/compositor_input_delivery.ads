with Compositor_Input_Batch_Wire;

-- Callbacks are the audited boundary: acquisition maps the offered memory
-- object for write access and checks complete snapshot extent. A failed
-- acquisition transfers no ownership. Return confirms that the mapping is gone.
generic
   with procedure Acquire
     (Owner : Compositor_Input_Batch_Wire.Identity;
      Loan_Id : Compositor_Input_Batch_Wire.Word;
      Mapping : out Compositor_Input_Batch_Wire.Word; Acquired : out Boolean);
   with procedure Write
     (Mapping : Compositor_Input_Batch_Wire.Word;
      Payload : Compositor_Input_Batch_Wire.Snapshot_Words;
      Written : out Boolean);
   with procedure Return_Loan
     (Loan_Id : Compositor_Input_Batch_Wire.Word; Confirmed : out Boolean);
package Compositor_Input_Delivery with SPARK_Mode is
   package W renames Compositor_Input_Batch_Wire;
   use type W.Word;
   type State is private;
   function Pending (S : State) return Boolean;
   function Reference (S : State) return W.Word;
   type Outcome is (Published, Acquisition_Failed, Publication_Failed,
                    Quarantined, Busy);

   -- At most one acquire, one write and one return. No waiting, allocation,
   -- source-queue mutation or implicit retry. Never overwrite a pending loan.
   procedure Deliver
     (S : in out State; Owner : W.Identity; Loan_Id : W.Word;
      Payload : W.Snapshot_Words; Result : out Outcome)
   with Post =>
     (if Pending (S'Old) then Result = Busy and S = S'Old
      else Result /= Busy and then
        Pending (S) = (Result = Quarantined) and then
        (if Pending (S) then Reference (S) = Loan_Id));

   -- One cleanup attempt, including after surface/process destruction.
   -- The containing storage must outlive any channel and keep pending states.
   procedure Retire (S : in out State)
   with Post => Reference (S) = Reference (S'Old) and then
     (if not Pending (S'Old) then S = S'Old);
private
   type State is record
      Held : Boolean := False;
      Loan : W.Word := 0;
   end record;
   function Pending (S : State) return Boolean is (S.Held);
   function Reference (S : State) return W.Word is (S.Loan);
end Compositor_Input_Delivery;
