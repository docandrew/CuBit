------------------------------------------------------------------------------
--  CuBitOS — Per-thread saved EL0 exception frame for AArch64 Debug_Observe
------------------------------------------------------------------------------
pragma Ada_2022;

package body AArch64_EL0_Frames with SPARK_Mode => Off is

   use type Capabilities.Generation;
   use type Process.ThreadID;

   Frames : array (Process.ThreadID) of Saved_Frame;

   procedure Save
     (T          : Process.ThreadID;
      Gen        : Capabilities.Generation;
      GPRs       : GPR_Array;
      SP_EL0     : Unsigned_64;
      ELR_EL1    : Unsigned_64;
      SPSR_EL1   : Unsigned_64;
      Int_Num    : Unsigned_64;
      Error_Code : Unsigned_64)
   is
   begin
      if T = Process.NO_THREAD then
         return;
      end if;
      Frames (T) :=
        (Active     => True,
         Generation => Gen,
         GPRs       => GPRs,
         SP_EL0     => SP_EL0,
         ELR_EL1    => ELR_EL1,
         SPSR_EL1   => SPSR_EL1,
         Int_Num    => Int_Num,
         Error_Code => Error_Code);
   end Save;

   procedure Clear (T : Process.ThreadID) is
   begin
      if T /= Process.NO_THREAD then
         Frames (T).Active := False;
      end if;
   end Clear;

   procedure Get
     (T         : Process.ThreadID;
      Gen       : Capabilities.Generation;
      Out_Frame : out Saved_Frame;
      Found     : out Boolean)
   is
   begin
      if T /= Process.NO_THREAD
        and then Frames (T).Active
        and then Frames (T).Generation = Gen
      then
         Out_Frame := Frames (T);
         Found := True;
      else
         Out_Frame := (others => <>);
         Found := False;
      end if;
   end Get;

end AArch64_EL0_Frames;
