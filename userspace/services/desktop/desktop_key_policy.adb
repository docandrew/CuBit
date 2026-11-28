------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body Desktop_Key_Policy with SPARK_Mode is

   procedure Collect_Held
     (B        : KS.Board;
      Releases : out Release_List;
      Count    : out Release_Count)
   with Post =>
     (for all I in 1 .. Count =>
        Releases (I) in Keys.Known_Key and then KS.Held (B, Releases (I)))
     and then (for all I in 1 .. Count =>
                 (for all J in 1 .. Count =>
                    (if I /= J then Releases (I) /= Releases (J))))
     and then (for all K in Keys.Known_Key =>
                 (if KS.Held (B, K) then
                    (for some I in 1 .. Count => Releases (I) = K)))
   is
      N : Release_Count := 0;
   begin
      Releases := [others => Keys.Unknown];
      for K in Keys.Known_Key loop
         if KS.Held (B, K) then
            N := N + 1;
            Releases (N) := K;
         end if;
         pragma Loop_Invariant (N <= Keys.Key'Pos (K));
         pragma Loop_Invariant
           (for all I in 1 .. N =>
              Releases (I) in Keys.Known_Key
              and then Releases (I) <= K
              and then KS.Held (B, Releases (I)));
         pragma Loop_Invariant
           (for all I in 1 .. N =>
              (for all J in 1 .. N =>
                 (if I /= J then Releases (I) /= Releases (J))));
         pragma Loop_Invariant
           (for all M in Keys.Known_Key'First .. K =>
              (if KS.Held (B, M) then
                 (for some I in 1 .. N => Releases (I) = M)));
      end loop;
      Count := N;
   end Collect_Held;

   procedure Record_Physical
     (S        : in out State;
      Code     : Keys.Set1_Code;
      Extended : Boolean;
      Released : Boolean;
      Decoded  : out Keys.Key;
      Ignored  : out Boolean)
   is
   begin
      if Is_Fake_Shift (Code, Extended) then
         Decoded := Keys.Unknown;
         Ignored := True;
         return;
      end if;
      Ignored := False;
      Decoded := Keys.From_Set1 (Code, Extended);
      if Decoded /= Keys.Unknown then
         if Released then
            KS.Release (S.Physical, Decoded, At_Time => 0);
         else
            KS.Press (S.Physical, Decoded, Repeat => False, At_Time => 0);
         end if;
      end if;
   end Record_Physical;

   procedure Record_Surface_Key
     (S        : in out State;
      Surface  : Surface_ID;
      K        : Keys.Key;
      Released : Boolean)
   is
   begin
      if Surface = NO_SURFACE or else Surface /= S.Surface_Owner
        or else K = Keys.Unknown
      then
         return;
      end if;
      if Released then
         KS.Release (S.Surface_Held, K, At_Time => 0);
      else
         KS.Press (S.Surface_Held, K, Repeat => False, At_Time => 0);
      end if;
   end Record_Surface_Key;

   procedure Switch_Focus
     (S           : in out State;
      New_Surface : Surface_ID;
      Emit_To_Old : Boolean;
      Old_Surface : out Surface_ID;
      Releases    : out Release_List;
      Count       : out Release_Count)
   is
   begin
      Releases := [others => Keys.Unknown];
      Count := 0;
      Old_Surface := NO_SURFACE;
      if New_Surface = S.Surface_Owner then
         return;
      end if;
      if Emit_To_Old and then S.Surface_Owner /= NO_SURFACE then
         Old_Surface := S.Surface_Owner;
         Collect_Held (S.Surface_Held, Releases, Count);
      end if;
      KS.Release_All (S.Surface_Held, At_Time => 0);
      S.Surface_Owner := New_Surface;
   end Switch_Focus;

   procedure Release_Surface_Keys
     (S        : in out State;
      Owner    : out Surface_ID;
      Releases : out Release_List;
      Count    : out Release_Count)
   is
   begin
      Releases := [others => Keys.Unknown];
      Count := 0;
      Owner := NO_SURFACE;
      if S.Surface_Owner /= NO_SURFACE then
         Owner := S.Surface_Owner;
         Collect_Held (S.Surface_Held, Releases, Count);
      end if;
      KS.Release_All (S.Surface_Held, At_Time => 0);
   end Release_Surface_Keys;

   procedure Reset_All (S : in out State) is
   begin
      KS.Release_All (S.Physical, At_Time => 0);
      KS.Release_All (S.Surface_Held, At_Time => 0);
   end Reset_All;
end Desktop_Key_Policy;
