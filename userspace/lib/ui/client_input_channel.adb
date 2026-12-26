pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Desktop.Client;
with CuBit.Foundation.Contracts.Desktop;
with CuBit.Memory_Loans;
with Client_Input_Channel_Policy;
with UI_Desktop_Service;
package body Client_Input_Channel with SPARK_Mode => Off is
   package Policy renames Client_Input_Channel_Policy;
   package DC     renames CuBit.Desktop.Client;
   package CD     renames CuBit.Foundation.Contracts.Desktop;
   package W      renames Cache.W;
   use type Policy.Phase;
   use type Cache.DP.Status_Code;
   SEQ_CST : constant := 5;
   function Atomic_Exchange_4
     (Ptr : System.Address; Value : Unsigned_32; Model : Integer) return Unsigned_32
   with Import, Convention => Intrinsic,
        External_Name => "__atomic_exchange_4";
   Control : Policy.State;
   Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Guard : aliased Unsigned_32 := 0 with Atomic;
   Disabled : Boolean := False with Atomic;
   function Is_Disabled return Boolean is (Disabled);
   function Exchange (Value : Unsigned_32) return Unsigned_32 is
     (Atomic_Exchange_4 (Guard'Address, Value, SEQ_CST));
   procedure Fetch
     (S : in out Cache.State; Surface : W.Identity;
      After : W.Word; Loaded : out Boolean)
   is
      Ignore : Unsigned_32;
      procedure Locked_Fetch is
         Needed, OK : Boolean;
         Identity   : W.Word;
         Reply_Wire : Cache.DP.Wire_Message;
         Outcome    : DC.Call_Outcome;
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
         DC.Call_Wire_With_Loan
           (UI_Desktop_Service.Endpoint, CD.Op_Input_Batch,
            Cache.P.Encode (Cache.P.Request'(Surface, After, Identity)),
            Loan, Reply_Wire, Outcome,
            Deadline_Ms  => 2_000,
            Check_Status => False,
            Revoke_After => True,
            Wipe_After   => False);
         if not DC.Succeeded (Outcome) or else
           Cache.P.Decode (Reply_Wire, Identity).Status /= Cache.DP.Success
         then
            Policy.Disable (Control);
            return;
         end if;
         declare
            Shared : W.Snapshot_Words
              with Import, Address => Loan.Base, Volatile;
            Local : constant W.Snapshot_Words := Shared;
         begin
            Cache.Load (S, Local, Reply_Wire, Surface, Identity, After, Loaded);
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
