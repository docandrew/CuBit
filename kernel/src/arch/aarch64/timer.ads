------------------------------------------------------------------------------
--  CuBitOS — ARM Generic Virtual Timer Driver (CNTV_*, PPI 27)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Timer with SPARK_Mode => Off is

   Virtual_Timer_IRQ : constant Unsigned_32 := 27;

   procedure Initialize;
   procedure Init_CPU (Ticks_Per_Sec : Unsigned_64 := 1000);
   procedure Handle_IRQ;
   procedure Set_One_Shot (Enabled : Boolean);
   procedure Arm_Tval (Ticks : Unsigned_64);
   procedure Arm_One_Shot_Us (Us : Unsigned_64);
   procedure Set_Periodic_Tval (Ticks : Unsigned_64);
   procedure Mask;
   procedure Unmask;
   function Get_Ticks return Unsigned_64;
   function Get_Frequency return Unsigned_64;
   function Read_Counter return Unsigned_64;

end Timer;
