------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Encrypted secrets.svc client for wifi.svc (SEC-029 / FOUND-001.4), backed
--  by the canonical typed CuBit.Secrets.Client package.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Log;
with CuBit.Secrets.Client;
with SPARKNaCl;
with Wifi_Secret_Names;

package body Wifi_Secrets_Client is

   package WSN renames Wifi_Secret_Names;
   package SC  renames CuBit.Secrets.Client;

   Vault : SC.Session;

   procedure Initialize
     (Present  : Boolean;
      Endpoint : H.Endpoint)
   is
   begin
      SC.Bind (Vault, Present => Present, Endpoint => Endpoint, Late_Name => "secrets");
      if Present and then H.Valid (Endpoint) then
         CuBit.Log.Info ("wifi: secrets.svc bound at startup");
      elsif SC.Available (Vault) then
         CuBit.Log.Info ("wifi: secrets.svc bound");
      else
         CuBit.Log.Info ("wifi: awaiting late introduction of secrets.svc");
      end if;
   end Initialize;

   function Available return Boolean is
   begin
      return SC.Available (Vault);
   end Available;

   function Consume_Just_Arrived return Boolean is
   begin
      if SC.Consume_Just_Arrived (Vault) then
         CuBit.Log.Info ("wifi: secrets.svc introduced (encrypted Tier_System passphrase vault active)");
         return True;
      end if;
      return False;
   end Consume_Just_Arrived;

   procedure Secret_Name_For
     (S    : C.SSID;
      Name : out WSN.Secret_Name_Buffer;
      Len  : out WSN.Secret_Name_Length)
   is
      use type SPARKNaCl.N32;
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
      Res  : SC.Call_Outcome;
   begin
      Secret_Name_For (S, Name, NLen);
      SC.Store (Vault, Name (1 .. NLen), Passphrase, Res);
      if SC.Succeeded (Res) then
         Outcome := Done;
      else
         CuBit.Log.Warning ("wifi: store passphrase refused: " & SC.Describe (Res));
         Outcome := Unavailable;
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
      Res  : SC.Call_Outcome;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Secret_Name_For (S, Name, NLen);
      SC.Read_Value (Vault, Name (1 .. NLen), Buffer, Length, Res);
      if SC.Succeeded (Res) then
         if Length in C.Passphrase_Length then
            Outcome := Done;
         else
            Length := 0;
            Outcome := Not_Found;
         end if;
      elsif SC.Not_Found (Res) then
         Outcome := Not_Found;
      else
         Outcome := Unavailable;
      end if;
   end Read_Passphrase;

   procedure Has_Passphrase
     (S       : in  C.SSID;
      Present : out Boolean;
      Outcome : out Secret_Outcome)
   is
      Name : WSN.Secret_Name_Buffer;
      NLen : WSN.Secret_Name_Length;
      Res  : SC.Call_Outcome;
   begin
      Present := False;
      Secret_Name_For (S, Name, NLen);
      SC.Has_Secret (Vault, Name (1 .. NLen), Present, Res);
      Outcome := (if SC.Succeeded (Res) then Done else Unavailable);
   end Has_Passphrase;

   procedure Forget_Passphrase
     (S       : in  C.SSID;
      Outcome : out Secret_Outcome)
   is
      Name : WSN.Secret_Name_Buffer;
      NLen : WSN.Secret_Name_Length;
      Res  : SC.Call_Outcome;
   begin
      Secret_Name_For (S, Name, NLen);
      SC.Forget (Vault, Name (1 .. NLen), Res);
      Outcome := (if SC.Succeeded (Res) then Done else Unavailable);
   end Forget_Passphrase;

   procedure Close is
   begin
      SC.Close (Vault);
   end Close;

end Wifi_Secrets_Client;
