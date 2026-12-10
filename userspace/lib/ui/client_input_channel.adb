pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Machine_Code; use System.Machine_Code;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Loans;
with CuBit.Desktop_Messages;
with Client_Input_Channel_Policy;
with UI_Desktop_Service;
package body Client_Input_Channel with SPARK_Mode => Off is
   package Policy renames Client_Input_Channel_Policy;
   package W renames Cache.W;
   use type Policy.Phase;
   use type Cache.DP.Status_Code;
   Control : Policy.State;
   Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Guard : Unsigned_32 := 0 with Atomic;
   Disabled : Boolean := False with Atomic;
   function Is_Disabled return Boolean is (Disabled);
   function Exchange (Value : Unsigned_32) return Unsigned_32 is
      Previous : Unsigned_32 := Value;
   begin
      Asm ("xchgl %0, %1",
        Outputs => [Unsigned_32'Asm_Output ("+r", Previous), Unsigned_32'Asm_Output ("+m", Guard)],
        Clobber => "memory", Volatile => True);
      return Previous;
   end Exchange;
   procedure Fetch
     (S : in out Cache.State; Surface : W.Identity;
      After : W.Word; Loaded : out Boolean)
   is
      Ignore : Unsigned_32;
      procedure Locked_Fetch is
         Needed, OK : Boolean;
         Identity : W.Word;
         Reply : Message;
      begin
         if Cache.Remaining (S) /= 0 then return; end if;
         Policy.Begin_Setup (Control, Needed);
         if Needed then
            CuBit.Memory_Loans.Create_Mapped (1, Loan, OK);
            Policy.Finish_Setup (Control, OK);
         end if;
         if Policy.Mode (Control) /= Policy.Ready then return; end if;
         Policy.Reserve (Control, Identity);
         if Identity = 0 then return; end if;
         Reply := CuBit.Desktop_Messages.From_Wire
           (Cache.P.Encode (Cache.P.Request'(Surface, After, Identity)));
         Reply.tag := CuBit.Memory_Loans.Call_Lending
           (UI_Desktop_Service.Endpoint, Reply, Loan, Writable => True,
            Deadline => CuBit.Messages.Wait_Forever);
         if Cache.P.Decode (CuBit.Desktop_Messages.To_Wire (Reply), Identity).Status /= Cache.DP.Success then
            Policy.Disable (Control);
            return;
         end if;
         declare
            Shared : W.Snapshot_Words
              with Import, Address => Loan.Base, Volatile;
            Local : constant W.Snapshot_Words := Shared;
         begin
            Cache.Load (S, Local, CuBit.Desktop_Messages.To_Wire (Reply), Surface, Identity, After, Loaded);
         end;
         if not Loaded then Policy.Disable (Control); end if;
      end Locked_Fetch;
   begin
      Loaded := False;
      if Exchange (1) /= 0 then return; end if;
      Locked_Fetch;
      Disabled := Policy.Mode (Control) = Policy.Disabled;
      Ignore := Exchange (0);
   end Fetch;
end Client_Input_Channel;
