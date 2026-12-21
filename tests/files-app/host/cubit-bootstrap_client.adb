------------------------------------------------------------------------------
--  Hosted no-op stub for CuBit.Bootstrap_Client (no kernel bootstrap on Linux).
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bootstrap_Client is

   procedure Receive_Words
     (Self_Recv : Unsigned_64;
      Words     : in out Word_Array;
      OK        : out Boolean)
   is
      pragma Unreferenced (Self_Recv, Words);
   begin
      OK := True;
   end Receive_Words;

   procedure Receive_Table
     (Self_Recv : Unsigned_64;
      T         : in out CuBit.Startup_Tables.Table;
      OK        : out Boolean)
   is
      pragma Unreferenced (Self_Recv, T);
   begin
      OK := True;
   end Receive_Table;

   function Resolved_Handle (Pending_Word : Unsigned_64) return Unsigned_64 is
      pragma Unreferenced (Pending_Word);
   begin
      return 0;
   end Resolved_Handle;

   function Has_Deferred return Boolean is (False);

   procedure Pop_Deferred
     (Msg_Address : System.Address;
      From        : out Unsigned_64;
      Found       : out Boolean)
   is
      pragma Unreferenced (Msg_Address);
   begin
      From := 0;
      Found := False;
   end Pop_Deferred;

end CuBit.Bootstrap_Client;
