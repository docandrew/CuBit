------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit_Gatekeeper_Policy with SPARK_Mode => On is

   function Has_Prefix_Label (Identity : String; Prefix : String) return Boolean is
   begin
      if Identity'Length < Prefix'Length then
         return False;
      end if;
      for I in 0 .. Prefix'Length - 1 loop
         if Identity (Identity'First + I) /= Prefix (Prefix'First + I) then
            return False;
         end if;
      end loop;
      return Identity'Length = Prefix'Length
        or else Identity (Identity'First + Prefix'Length) = '.';
   end Has_Prefix_Label;

   function Is_Reserved_OS_Namespace (Identity : String) return Boolean is
     (Identity'Length = 0
      or else Identity (Identity'First) = '*'
      or else Has_Prefix_Label (Identity, "com.cubit-os")
      or else Has_Prefix_Label (Identity, "com.cubit")
      or else Has_Prefix_Label (Identity, "org.cubit-os")
      or else Has_Prefix_Label (Identity, "local")
      or else Has_Prefix_Label (Identity, "localhost"));

   function Is_Lower_Alpha (C : Character) return Boolean is
     (C in 'a' .. 'z');

   function Is_Label_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | '0' .. '9' | '-');

   function Valid_DNS_Label (S : String) return Boolean is
   begin
      if S'Length = 0 or else S'Length > 63 then
         return False;
      end if;
      if S (S'First) = '-' or else S (S'Last) = '-' then
         return False;
      end if;
      for I in S'Range loop
         if not Is_Label_Char (S (I)) then
            return False;
         end if;
      end loop;
      return True;
   end Valid_DNS_Label;

   function All_Alpha (S : String) return Boolean is
   begin
      if S'Length < 2 or else S'Length > 24 then
         return False;
      end if;
      for I in S'Range loop
         if not Is_Lower_Alpha (S (I)) then
            return False;
         end if;
      end loop;
      return True;
   end All_Alpha;

   procedure Derive_Publisher_URL
     (Identity : String;
      URL      : out String;
      URL_Len  : out URL_Length;
      Valid    : out Boolean)
   is
      Prefix : constant String := "https://";
      Suffix : constant String := "/.well-known/cubit-ca.ccl";
      Dot_1  : Natural := 0;
      Dot_2  : Natural := 0;
   begin
      URL     := [others => ' '];
      URL_Len := 0;
      Valid   := False;

      if Identity'Length < 4 or else Identity'Length > 120 then
         return;
      end if;
      if Is_Reserved_OS_Namespace (Identity) then
         return;
      end if;

      --  Locate first two dots in reverse-DNS ("tld.domain" or "tld.domain.app").
      --  Also verify every character is valid lowercase DNS label or '.'.
      for I in 0 .. Identity'Length - 1 loop
         pragma Loop_Invariant (Dot_1 <= I);
         pragma Loop_Invariant (Dot_2 <= I);
         pragma Loop_Invariant (if Dot_1 > 0 then Dot_1 < Identity'Length - 1);
         pragma Loop_Invariant (if Dot_2 > 0 then Dot_1 > 0 and then Dot_1 + 1 < Dot_2 and then Dot_2 < Identity'Length - 1);
         declare
            C : constant Character := Identity (Identity'First + I);
         begin
            if C = '.' then
               if I = 0 or else I = Identity'Length - 1
                 or else Identity (Identity'First + I - 1) = '.'
               then
                  return;
               end if;
               if Dot_1 = 0 then
                  Dot_1 := I;
               elsif Dot_2 = 0 then
                  if I <= Dot_1 + 1 then
                     return;
                  end if;
                  Dot_2 := I;
               end if;
            elsif not Is_Label_Char (C) then
               return;
            end if;
         end;
      end loop;

      if Dot_1 = 0 then
         return;
      end if;

      declare
         TLD_First : constant Positive := Identity'First;
         TLD_Last  : constant Positive := Identity'First + (Dot_1 - 1);
         Dom_First : constant Positive := Identity'First + Dot_1 + 1;
         Dom_Last  : constant Positive :=
           (if Dot_2 > 0 then Identity'First + (Dot_2 - 1) else Identity'Last);
         TLD_Len   : constant Natural := TLD_Last - TLD_First + 1;
         Dom_Len   : constant Natural := Dom_Last - Dom_First + 1;
         Total     : constant Natural := Prefix'Length + Dom_Len + 1 + TLD_Len + Suffix'Length;
      begin
         if not All_Alpha (Identity (TLD_First .. TLD_Last))
           or else not Valid_DNS_Label (Identity (Dom_First .. Dom_Last))
           or else Total > Max_URL_Length
         then
            return;
         end if;

         --  Build "https://<domain>.<tld>/.well-known/cubit-ca.ccl"
         URL (1 .. Prefix'Length) := Prefix;
         for I in 0 .. Dom_Len - 1 loop
            URL (Prefix'Length + 1 + I) := Identity (Dom_First + I);
         end loop;
         URL (Prefix'Length + Dom_Len + 1) := '.';
         for I in 0 .. TLD_Len - 1 loop
            URL (Prefix'Length + Dom_Len + 2 + I) := Identity (TLD_First + I);
         end loop;
         URL (Prefix'Length + Dom_Len + 2 + TLD_Len .. Total) := Suffix;

         URL_Len := Total;
         Valid   := True;
      end;
   end Derive_Publisher_URL;

   function Evaluate
     (Failure                : Verification_Failure;
      Identity               : String;
      Policy_Allows_Unsigned : Boolean;
      Publisher_URL_Valid    : Boolean) return Gatekeeper_Options
   is
      Reserved : constant Boolean := Is_Reserved_OS_Namespace (Identity);
   begin
      case Failure is
         when Fail_Tampered | Fail_Revoked | Fail_Malformed =>
            return
              (Hard_Block             => True,
               Allow_Run_Sandboxed    => False,
               Allow_Trust_This_App   => False,
               Allow_Lookup_Publisher => False,
               Max_Grant_Ceiling      => Ceiling_None);

         when Fail_Unsigned =>
            return
              (Hard_Block             => not Policy_Allows_Unsigned,
               Allow_Run_Sandboxed    => Policy_Allows_Unsigned,
               Allow_Trust_This_App   => False,
               Allow_Lookup_Publisher => False,
               Max_Grant_Ceiling      => Ceiling_None);

         when Fail_Unknown_Signer =>
            if Reserved then
               return
                 (Hard_Block             => True,
                  Allow_Run_Sandboxed    => False,
                  Allow_Trust_This_App   => False,
                  Allow_Lookup_Publisher => False,
                  Max_Grant_Ceiling      => Ceiling_None);
            end if;
            return
              (Hard_Block             => False,
               Allow_Run_Sandboxed    => True,
               Allow_Trust_This_App   => True,
               Allow_Lookup_Publisher => Publisher_URL_Valid,
               Max_Grant_Ceiling      => Ceiling_Application_Only);
      end case;
   end Evaluate;

end CuBit_Gatekeeper_Policy;
