------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Deskbar unforgeable camera privacy indicator backed by CuBit.Camera.Client
--  (FOUND-001.4).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Camera.Client;
with CuBit.Handles;
with Desktop_Endpoints;

package body Desktop_Camera_Privacy is
   package CC renames CuBit.Camera.Client;

   Poll_Interval_Ms : constant Unsigned_64 := 500;
   IPC_Timeout_Ms   : constant := 50;

   Sess         : CC.Session;
   Bound        : Boolean := False;

   Cam_Present  : Boolean := False;
   Cam_Active   : Boolean := False;
   Cam_Sessions : Natural := 0;
   Cam_Pulse    : Boolean := False;
   Due_Ms       : Unsigned_64 := 0;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   procedure Poll (Now_Ms : Unsigned_64; Changed : out Boolean) is
      Prev_Present : constant Boolean := Cam_Present;
      Prev_Active  : constant Boolean := Cam_Active;
      Prev_Sess    : constant Natural := Cam_Sessions;
      Prev_Pulse   : constant Boolean := Cam_Pulse;
      Snap         : CC.Privacy_Snapshot;
      Outcome      : CC.Outcome_Kind;
   begin
      Changed := False;

      if not Bound then
         Bound := True;
         CC.Bind
           (Sess,
            Present   => CuBit.Handles.Valid (Desktop_Endpoints.Camera_Service),
            Endpoint  => Desktop_Endpoints.Camera_Service,
            Late_Name => "camera");
      end if;

      if CC.Consume_Just_Arrived (Sess) then
         Due_Ms := 0;
      end if;

      if not CC.Available (Sess) then
         return;
      end if;

      if Now_Ms = Unsigned_64'Last or else Now_Ms < Due_Ms then
         return;
      end if;
      Due_Ms :=
        (if Now_Ms < Unsigned_64'Last - Poll_Interval_Ms
         then Now_Ms + Poll_Interval_Ms
         else Unsigned_64'Last - 1);

      CC.Get_Privacy_Status (Sess, Snap, Outcome, Deadline_Ms => IPC_Timeout_Ms);
      if CC.Succeeded (Outcome) then
         Cam_Present := Snap.Camera_Present;
         Cam_Active := Snap.Privacy_LED_On;
         Cam_Sessions := Natural'Min (64, Snap.Active_Count);
      else
         Cam_Present := False;
         Cam_Active := False;
         Cam_Sessions := 0;
      end if;

      if Cam_Active then
         Cam_Pulse := not Cam_Pulse;
      else
         Cam_Pulse := False;
      end if;

      Changed :=
        Cam_Present /= Prev_Present
        or else Cam_Active /= Prev_Active
        or else Cam_Sessions /= Prev_Sess
        or else Cam_Pulse /= Prev_Pulse;
   end Poll;

   function Present return Boolean is (Cam_Present);
   function Active return Boolean is (Cam_Active);
   function Active_Sessions return Natural is (Cam_Sessions);
   function Pulse_Phase return Boolean is (Cam_Active and then Cam_Pulse);

   function Next_Due_Ms return Unsigned_64 is
     (if Bound and then CC.Available (Sess) and then Due_Ms /= 0
      then Due_Ms
      else Unsigned_64'Last);

   function Row_Text return String is
   begin
      if Cam_Active then
         if Cam_Sessions = 1 then
            return "Active (1 app, LED on)";
         else
            return "Active (" & Trim_Nat (Cam_Sessions) & " apps, LED on)";
         end if;
      elsif Cam_Present then
         return "Idle (camera off)";
      else
         return "No camera attached";
      end if;
   end Row_Text;

end Desktop_Camera_Privacy;
