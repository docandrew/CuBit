------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The Linux preview has no netstack: a Linux-hosted stand-in, not CuBit.
--  Lookups and explanations are refused as unavailable; nothing is sent.
------------------------------------------------------------------------------
package body CCL_DNS is
   function To_Text (Item : String) return Text is
      N : constant Natural := Natural'Min (Item'Length, MAXIMUM_TEXT);
      Result : Text;
   begin
      Result.Data (1 .. N) := Item (Item'First .. Item'First + N - 1);
      Result.Length := N;
      return Result;
   end To_Text;

   procedure Start
     (Name : String; Id : out Unsigned_64; Started : out Boolean; Outcome : out N.Dns_Outcome;
      Detail : out Text)
   is
      pragma Unreferenced (Name);
   begin
      Id := 0;
      Started := False;
      Outcome := N.Unavailable;
      Detail := To_Text ("the Linux preview has no netstack");
   end Start;

   procedure Poll (Id : Unsigned_64; Item : out Lookup_Report; Found : out Boolean) is
      pragma Unreferenced (Id);
   begin
      Item := (others => <>);
      Found := False;
   end Poll;

   procedure Forget (Id : Unsigned_64) is null;
   function Running return Boolean is (False);

   procedure Explain (Name : String; Item : out Explanation) is
   begin
      Item := (Outcome => N.Unavailable, Name => To_Text (Name),
               Detail => To_Text ("the Linux preview has no netstack"), others => <>);
   end Explain;
end CCL_DNS;
