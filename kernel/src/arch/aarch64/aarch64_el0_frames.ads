------------------------------------------------------------------------------
--  CuBitOS — Per-thread saved EL0 exception frame for AArch64 Debug_Observe
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Capabilities;
with Process;

package AArch64_EL0_Frames with SPARK_Mode => Off is

   type GPR_Array is array (0 .. 30) of Unsigned_64;

   type Saved_Frame is record
      Active     : Boolean := False;
      Generation : Capabilities.Generation := 0;
      GPRs       : GPR_Array := [others => 0];
      SP_EL0     : Unsigned_64 := 0;
      ELR_EL1    : Unsigned_64 := 0;
      SPSR_EL1   : Unsigned_64 := 0;
      Int_Num    : Unsigned_64 := 0;
      Error_Code : Unsigned_64 := 0;
   end record;

   procedure Save
     (T          : Process.ThreadID;
      Gen        : Capabilities.Generation;
      GPRs       : GPR_Array;
      SP_EL0     : Unsigned_64;
      ELR_EL1    : Unsigned_64;
      SPSR_EL1   : Unsigned_64;
      Int_Num    : Unsigned_64;
      Error_Code : Unsigned_64);

   procedure Clear (T : Process.ThreadID);

   procedure Get
     (T         : Process.ThreadID;
      Gen       : Capabilities.Generation;
      Out_Frame : out Saved_Frame;
      Found     : out Boolean);

end AArch64_EL0_Frames;
