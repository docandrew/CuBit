------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Encrypted secrets.svc client for wifi.svc (SEC-029).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Machine_Code;
with CuBit.Introductions;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Secrets_Protocol;
with CuBit.Secure_Zero;
with SPARKNaCl;
with Wifi_Secret_Names;

package body Wifi_Secrets_Client is

   package SP  renames CuBit.Secrets_Protocol;
   package WSN renames Wifi_Secret_Names;
   package M   renames CuBit.Messages;
   use type M.Call_Ending;

   Call_Deadline_Ms : constant := 2_000;
   Page_Bytes       : constant := 4_096;

   Secrets_EP     : H.Endpoint := H.No_Endpoint;
   Pending_EP     : H.Endpoint := H.No_Endpoint;
   Arrived_Flag   : Unsigned_32 := 0 with Atomic;
   Just_Arrived   : Boolean := False;

   procedure Memory_Barrier is
   begin
      System.Machine_Code.Asm ("mfence", Volatile => True);
   end Memory_Barrier;

   procedure On_Secrets_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if H.Valid (Value) then
         Pending_EP := Value;
         Memory_Barrier;
         Arrived_Flag := 1;
         CuBit.Log.Info ("wifi: secrets.svc introduced (encrypted Tier_System passphrase vault active)");
      end if;
   end On_Secrets_Arrived;

   procedure Sync_Endpoint is
   begin
      if Arrived_Flag = 1 then
         Memory_Barrier;
         Secrets_EP := Pending_EP;
         Arrived_Flag := 2;
         Just_Arrived := True;
      end if;
   end Sync_Endpoint;

   procedure Initialize
     (Present  : Boolean;
      Endpoint : H.Endpoint)
   is
      Started : Boolean := False;
   begin
      if Present and then H.Valid (Endpoint) then
         Secrets_EP := Endpoint;
         Arrived_Flag := 2;
         CuBit.Log.Info ("wifi: secrets.svc bound at startup");
      elsif CuBit.Introductions.Awaitable ("secrets") then
         CuBit.Introductions.In_Background ("secrets", On_Secrets_Arrived'Access, Started);
         if Started then
            CuBit.Log.Info ("wifi: awaiting late introduction of secrets.svc");
         else
            CuBit.Log.Warning ("wifi: could not start late-introduction waiter for secrets.svc");
         end if;
      else
         CuBit.Log.Warning ("wifi: secrets.svc unavailable (no passphrase vault)");
      end if;
   end Initialize;

   function Available return Boolean is
   begin
      Sync_Endpoint;
      return H.Valid (Secrets_EP);
   end Available;

   function Consume_Just_Arrived return Boolean is
   begin
      Sync_Endpoint;
      if Just_Arrived then
         Just_Arrived := False;
         return True;
      end if;
      return False;
   end Consume_Just_Arrived;

   procedure Secret_Name_For
     (S    : C.SSID;
      Name : out WSN.Secret_Name_Buffer;
      Len  : out WSN.Secret_Name_Length)
   is
      Raw : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (S.Length) - 1);
   begin
      for I in 0 .. S.Length - 1 loop
         Raw (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (S.Octets (I + 1));
      end loop;
      WSN.Make_Secret_Name (Raw, Name, Len);
   end Secret_Name_For;

   procedure Store_Passphrase
     (S          : in  C.SSID;
      Passphrase : in  String;
      Outcome    : out Secret_Outcome)
   is
      Name : WSN.Secret_Name_Buffer;
      NLen : WSN.Secret_Name_Length;
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      Msg  : M.Message := M.NULL_MESSAGE;
      Tag  : M.MessageTag;
   begin
      Outcome := Unavailable;
      if not Available then
         return;
      end if;
      Secret_Name_For (S, Name, NLen);
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
         Page (1 .. NLen) := Name (1 .. NLen);
         Page (NLen + 1 .. NLen + Passphrase'Length) := Passphrase;
         Msg.tag := (label => SP.Store_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, Unsigned_64 (NLen), Unsigned_64 (Passphrase'Length)];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_EP, Msg, Buf, Writable => True,
            Deadline => M.Deadline_After (Call_Deadline_Ms));
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
      end;
      CuBit.Memory_Loans.Close (Buf);
      if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK then
         Outcome := Done;
      end if;
   end Store_Passphrase;

   procedure Read_Passphrase
     (S          : in  C.SSID;
      Buffer     : out String;
      Length     : out Natural;
      Outcome    : out Secret_Outcome)
   is
      Name : WSN.Secret_Name_Buffer;
      NLen : WSN.Secret_Name_Length;
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      Msg  : M.Message := M.NULL_MESSAGE;
      Tag  : M.MessageTag;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Outcome := Unavailable;
      if not Available then
         return;
      end if;
      Secret_Name_For (S, Name, NLen);
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
         Page (1 .. NLen) := Name (1 .. NLen);
         Msg.tag := (label => SP.Use_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, Unsigned_64 (NLen), 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_EP, Msg, Buf, Writable => True,
            Deadline => M.Deadline_After (Call_Deadline_Ms));
         if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK then
            declare
               VLen : constant Unsigned_64 := Msg.words (0);
            begin
               if VLen in Unsigned_64 (C.Passphrase_Length'First) .. Unsigned_64 (C.Passphrase_Length'Last)
                 and then Natural (VLen) <= Buffer'Length
               then
                  Length := Natural (VLen);
                  Buffer (Buffer'First .. Buffer'First + Length - 1) := Page (1 .. Length);
                  Outcome := Done;
               else
                  Outcome := Not_Found;
               end if;
            end;
         elsif M.Ending_Of (Tag) = M.Call_Answered
           and then Tag.label = SP.Reply_Error
           and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Stored))
         then
            Outcome := Not_Found;
         end if;
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
      end;
      CuBit.Memory_Loans.Close (Buf);
   end Read_Passphrase;

   procedure Has_Passphrase
     (S       : in  C.SSID;
      Present : out Boolean;
      Outcome : out Secret_Outcome)
   is
      Name : WSN.Secret_Name_Buffer;
      NLen : WSN.Secret_Name_Length;
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      Msg  : M.Message := M.NULL_MESSAGE;
      Tag  : M.MessageTag;
   begin
      Present := False;
      Outcome := Unavailable;
      if not Available then
         return;
      end if;
      Secret_Name_For (S, Name, NLen);
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
         Page (1 .. NLen) := Name (1 .. NLen);
         Msg.tag := (label => SP.Status_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, Unsigned_64 (NLen), 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_EP, Msg, Buf, Writable => True,
            Deadline => M.Deadline_After (Call_Deadline_Ms));
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
      end;
      CuBit.Memory_Loans.Close (Buf);
      if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK then
         Present := Msg.words (0) = 1;
         Outcome := Done;
      end if;
   end Has_Passphrase;

   procedure Forget_Passphrase
     (S       : in  C.SSID;
      Outcome : out Secret_Outcome)
   is
      Name : WSN.Secret_Name_Buffer;
      NLen : WSN.Secret_Name_Length;
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      Msg  : M.Message := M.NULL_MESSAGE;
      Tag  : M.MessageTag;
   begin
      Outcome := Unavailable;
      if not Available then
         return;
      end if;
      Secret_Name_For (S, Name, NLen);
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
         Page (1 .. NLen) := Name (1 .. NLen);
         Msg.tag := (label => SP.Forget_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0, 0, Unsigned_64 (NLen), 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_EP, Msg, Buf, Writable => True,
            Deadline => M.Deadline_After (Call_Deadline_Ms));
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
      end;
      CuBit.Memory_Loans.Close (Buf);
      if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK then
         Outcome := Done;
      end if;
   end Forget_Passphrase;

end Wifi_Secrets_Client;
