pragma Ada_2022;
with CuBit.Futex_Locks;
package body Desktop_Renderer_Worker with SPARK_Mode => Off is
   Result_Lock : CuBit.Futex_Locks.Mutex;
   Ran : Boolean := False;
   Result : Compositor_Backend_Selection.Readiness := (others => False);
   Diagnosis : Desktop_Renderer_Startup.Pipeline_Diagnostic := (others => <>);

   procedure Start
     (Configuration : Boolean; Policy : Compositor_Backend_Selection.Composition;
      Width, Height : Interfaces.Unsigned_64;
      Epoch : Compositor_Pool.ID; Started : out Boolean)
   is
      Local_Result : Compositor_Backend_Selection.Readiness := (others => False);
      Local_Diag   : Desktop_Renderer_Startup.Pipeline_Diagnostic := (others => <>);
   begin
      Desktop_Renderer_Startup.Run
        (Configuration, Policy, Width, Height, Epoch, Local_Result, Local_Diag);
      CuBit.Futex_Locks.Lock (Result_Lock);
      Result := Local_Result;
      Diagnosis := Local_Diag;
      Ran := True;
      CuBit.Futex_Locks.Unlock (Result_Lock);
      Started := True;
   end Start;

   function Finished return Boolean is
      Is_Done : Boolean;
   begin
      CuBit.Futex_Locks.Lock (Result_Lock);
      Is_Done := Ran;
      CuBit.Futex_Locks.Unlock (Result_Lock);
      return Is_Done;
   end Finished;

   procedure Take
     (Evidence : out Compositor_Backend_Selection.Readiness;
      Diagnostic : out Desktop_Renderer_Startup.Pipeline_Diagnostic) is
   begin
      CuBit.Futex_Locks.Lock (Result_Lock);
      Evidence := Result;
      Diagnostic := Diagnosis;
      CuBit.Futex_Locks.Unlock (Result_Lock);
   end Take;
end Desktop_Renderer_Worker;
