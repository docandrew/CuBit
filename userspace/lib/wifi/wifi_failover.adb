------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Wifi_Failover with SPARK_Mode is

   function Later (Now, Span : M.Milliseconds) return M.Milliseconds is
     (if Span > M.Milliseconds'Last - Now then M.Milliseconds'Last else Now + Span);

   function Backoff_Span (Count : Attempt_Count; Persistent : Boolean) return M.Milliseconds is
     (if Persistent then
        (case Count is
           when 0 => Base_Backoff_Ms,
           when 1 => 2 * Base_Backoff_Ms,
           when 2 => 4 * Base_Backoff_Ms,
           when 3 => 8 * Base_Backoff_Ms,
           when 4 => 15 * Base_Backoff_Ms,
           when others => Max_Reconnect_Backoff_Ms)
      else
        (case Count is
           when 0 => Base_Backoff_Ms,
           when 1 => 2 * Base_Backoff_Ms,
           when others => 4 * Base_Backoff_Ms));

   function Is_Penalized (P : Policy; BSSID : NL.Hardware_Address; Now : M.Milliseconds)
     return Boolean is
   begin
      for I in Penalty_Index loop
         if P.Penalties (I).Used
           and then P.Penalties (I).BSSID = BSSID
           and then Now < P.Penalties (I).Until_Ms
         then
            return True;
         end if;
      end loop;
      return False;
   end Is_Penalized;

   procedure Begin_Join (P : in out Policy; SSID : C.SSID) is
   begin
      P.Active := True;
      P.Desired := True;
      P.Was_Connected := False;
      P.Target := SSID;
      P.Attempts := 1;
      P.Backoffs := 0;
      P.Backoff_Until := 0;
   end Begin_Join;

   procedure Note_Connected (P : in out Policy) is
   begin
      P.Active := False;
      P.Desired := True;
      P.Was_Connected := True;
      P.Attempts := 0;
      P.Backoffs := 0;
      P.Backoff_Until := 0;
   end Note_Connected;

   procedure Cancel (P : in out Policy) is
   begin
      P.Active := False;
      P.Desired := False;
      P.Was_Connected := False;
      P.Attempts := 0;
      P.Backoffs := 0;
      P.Backoff_Until := 0;
   end Cancel;

   procedure Penalize (P : in out Policy; BSSID : NL.Hardware_Address; Now : M.Milliseconds) is
      Expiry : constant M.Milliseconds := Later (Now, Cooldown_Ms);
      Slot   : Penalty_Index := 1;
      Oldest : M.Milliseconds := M.Milliseconds'Last;
   begin
      --  Update existing slot for this BSSID first.
      for I in Penalty_Index loop
         if P.Penalties (I).Used and then P.Penalties (I).BSSID = BSSID then
            P.Penalties (I).Until_Ms := Expiry;
            return;
         end if;
      end loop;
      --  Reuse an empty or expired slot, otherwise evict the soonest-expiring slot.
      for I in Penalty_Index loop
         if not P.Penalties (I).Used or else Now >= P.Penalties (I).Until_Ms then
            P.Penalties (I) := (Used => True, BSSID => BSSID, Until_Ms => Expiry);
            return;
         elsif P.Penalties (I).Until_Ms < Oldest then
            Oldest := P.Penalties (I).Until_Ms;
            Slot := I;
         end if;
      end loop;
      P.Penalties (Slot) := (Used => True, BSSID => BSSID, Until_Ms => Expiry);
   end Penalize;

   procedure Select_Candidate
     (P             : Policy;
      Scan          : WS.Scan_Result;
      SSID          : C.SSID;
      Now           : M.Milliseconds;
      Found         : out Boolean;
      Index         : out Natural;
      Was_Penalized : out Boolean)
   is
      Best_Fresh     : Natural := 0;
      Best_Penalized : Natural := 0;
   begin
      for I in 1 .. Scan.Summary.Count loop
         pragma Loop_Invariant (Best_Fresh in 0 .. Scan.Summary.Count);
         pragma Loop_Invariant (Best_Penalized in 0 .. Scan.Summary.Count);
         if Matches (Scan.Entries (I), SSID) then
            if Is_Penalized (P, Scan.Entries (I).BSSID, Now) then
               if Best_Penalized = 0
                 or else Scan.Entries (I).Signal > Scan.Entries (Best_Penalized).Signal
               then
                  Best_Penalized := I;
               end if;
            else
               if Best_Fresh = 0
                 or else Scan.Entries (I).Signal > Scan.Entries (Best_Fresh).Signal
               then
                  Best_Fresh := I;
               end if;
            end if;
         end if;
      end loop;

      if Best_Fresh /= 0 then
         Found := True;
         Index := Best_Fresh;
         Was_Penalized := False;
      elsif Best_Penalized /= 0 then
         Found := True;
         Index := Best_Penalized;
         Was_Penalized := True;
      else
         Found := False;
         Index := 0;
         Was_Penalized := False;
      end if;
   end Select_Candidate;

   procedure Note_Disconnected
     (P                   : in out Policy;
      Failed_BSSID        : NL.Hardware_Address;
      Reason              : M.Failure;
      Has_Fresh_Candidate : Boolean;
      Now                 : M.Milliseconds;
      Action              : out Next_Action)
   is
      Delay_Ms : M.Milliseconds;
   begin
      if not P.Desired or else Reason = M.Left then
         P.Active := False;
         P.Desired := False;
         P.Was_Connected := False;
         P.Backoff_Until := 0;
         Action := Give_Up;
         return;
      end if;

      Penalize (P, Failed_BSSID, Now);
      P.Active := True;
      P.Attempts := 1;
      if Has_Fresh_Candidate then
         P.Backoff_Until := 0;
         Action := Retry_Now;
      else
         Delay_Ms := Backoff_Span (P.Backoffs, Persistent => True);
         if P.Backoffs < Max_Attempts then
            P.Backoffs := P.Backoffs + 1;
         end if;
         P.Backoff_Until := Later (Now, Delay_Ms);
         if P.Backoff_Until = 0 then
            P.Backoff_Until := 1;
         end if;
         Action := Wait_Backoff;
      end if;
   end Note_Disconnected;

   procedure Schedule_Reconnect_Backoff
     (P   : in out Policy;
      Now : M.Milliseconds)
   is
      Delay_Ms : constant M.Milliseconds := Backoff_Span (P.Backoffs, Persistent => True);
   begin
      P.Active := True;
      if P.Backoffs < Max_Attempts then
         P.Backoffs := P.Backoffs + 1;
      end if;
      P.Backoff_Until := Later (Now, Delay_Ms);
      if P.Backoff_Until = 0 then
         P.Backoff_Until := 1;
      end if;
   end Schedule_Reconnect_Backoff;

   procedure Note_Failure
     (P                   : in out Policy;
      Failed_BSSID        : NL.Hardware_Address;
      Reason              : M.Failure;
      Reached_Handshake   : Boolean;
      Has_Fresh_Candidate : Boolean;
      Now                 : M.Milliseconds;
      Action              : out Next_Action)
   is
      Delay_Ms : M.Milliseconds;
   begin
      Penalize (P, Failed_BSSID, Now);

      --  A previously-connected network keeps reconnecting automatically with
      --  bounded backoff until the user explicitly leaves, forgets, or joins
      --  another network.
      if P.Active and then P.Desired and then P.Was_Connected and then Reason /= M.Left then
         if P.Attempts < Max_Attempts then
            P.Attempts := P.Attempts + 1;
         end if;
         if Has_Fresh_Candidate then
            P.Backoff_Until := 0;
            Action := Retry_Now;
         else
            Delay_Ms := Backoff_Span (P.Backoffs, Persistent => True);
            if P.Backoffs < Max_Attempts then
               P.Backoffs := P.Backoffs + 1;
            end if;
            P.Backoff_Until := Later (Now, Delay_Ms);
            if P.Backoff_Until = 0 then
               P.Backoff_Until := 1;
            end if;
            Action := Wait_Backoff;
         end if;
         return;
      end if;

      if not P.Active
        or else not Retryable (Reason, Reached_Handshake)
        or else P.Attempts = Max_Attempts
      then
         P.Active := False;
         P.Desired := False;
         P.Backoff_Until := 0;
         Action := Give_Up;
         return;
      end if;

      P.Attempts := P.Attempts + 1;
      if Has_Fresh_Candidate then
         P.Backoff_Until := 0;
         Action := Retry_Now;
      else
         --  Bounded exponential backoff: 1 s, 2 s, 4 s.
         Delay_Ms := Backoff_Span (P.Backoffs, Persistent => False);
         if P.Backoffs < Max_Attempts then
            P.Backoffs := P.Backoffs + 1;
         end if;
         P.Backoff_Until := Later (Now, Delay_Ms);
         if P.Backoff_Until = 0 then
            P.Backoff_Until := 1;
         end if;
         Action := Wait_Backoff;
      end if;
   end Note_Failure;

   procedure Clear_Backoff (P : in out Policy) is
   begin
      P.Backoff_Until := 0;
   end Clear_Backoff;

end Wifi_Failover;
