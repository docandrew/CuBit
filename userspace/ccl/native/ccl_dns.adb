------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  net.dns.* on CuBit: CCL_DNS_Engine does the work.
------------------------------------------------------------------------------
with CCL_DNS_Engine;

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
      Detail : out Text) renames CCL_DNS_Engine.Start;
   procedure Poll (Id : Unsigned_64; Item : out Lookup_Report; Found : out Boolean)
     renames CCL_DNS_Engine.Poll;
   procedure Forget (Id : Unsigned_64) renames CCL_DNS_Engine.Forget;
   function Running return Boolean renames CCL_DNS_Engine.Running;
   procedure Explain (Name : String; Item : out Explanation) renames CCL_DNS_Engine.Explain;
end CCL_DNS;
