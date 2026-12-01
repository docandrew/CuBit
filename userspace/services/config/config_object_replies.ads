with Interfaces;
with System;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages;

--  Setting the current request's reply aside and mapping offered CAP_MEMORY
--  loans, for Config_Object_Native.
package Config_Object_Replies is
   procedure Save (Handle : out CuBit.Handles.Reply; Saved : out Boolean);
   procedure Take_Loan
     (Sender    : CuBit.Messages.Process_ID;
      Min_Bytes : Interfaces.Unsigned_64;
      Writable  : Boolean;
      Loan      : out CuBit.Handles.Memory_Objects.Memory;
      Base      : out System.Address;
      Success   : out Boolean);
   procedure Release_Loan
     (Loan    : in out CuBit.Handles.Memory_Objects.Memory;
      Success : out Boolean);
end Config_Object_Replies;
