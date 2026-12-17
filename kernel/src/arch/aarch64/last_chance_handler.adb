------------------------------------------------------------------------------
--  CuBitOS — AArch64 Ada Last Chance Exception Handler
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with PL011;
with x86;

package body Last_Chance_Handler with SPARK_Mode => Off is

   procedure Put_C_String (Addr : System.Address) is
      use type System.Address;
      Offset : Storage_Offset := 0;
   begin
      if Addr = System.Null_Address then
         PL011.Put ("<null>");
         return;
      end if;

      while Offset < 256 loop
         declare
            Ch : Unsigned_8
              with Import, Address => Addr + Offset;
         begin
            exit when Ch = 0;
            PL011.Put (Character'Val (Ch));
            Offset := Offset + 1;
         end;
      end loop;
   end Put_C_String;

   procedure Last_Chance_Handler (Msg : System.Address; Line : Integer) is
   begin
      Asm ("msr daifset, #15", Volatile => True);
      x86.panicked := True;

      PL011.Put_Line ("");
      PL011.Put ("CUBIT AARCH64 PANIC: ");
      Put_C_String (Msg);
      if Line /= 0 then
         PL011.Put (" line=");
         if Line > 0 then
            PL011.Put_U64 (Unsigned_64 (Line));
         else
            PL011.Put ("<neg>");
         end if;
      end if;
      PL011.Put_Line ("");

      loop
         Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
              Volatile => True);
      end loop;
   end Last_Chance_Handler;

end Last_Chance_Handler;
