------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Camera_Protocol;
with CuBit.Handles;
with CuBit.Introductions;
with CuBit.Messages; use CuBit.Messages;
with Desktop_Endpoints;

package body Desktop_Camera_Privacy is
   package CP renames CuBit.Camera_Protocol;

   Poll_Interval_Ms : constant Unsigned_64 := 500;
   IPC_Timeout_Ms   : constant Unsigned_64 := 50;

   Cam_Ep       : CuBit.Handles.Endpoint := Desktop_Endpoints.Camera_Service;
   Intro_Armed  : Boolean := False;
   Introduced   : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint with Volatile;
   Arrived_Late : Boolean := False with Atomic;

   Cam_Present  : Boolean := False;
   Cam_Active   : Boolean := False;
   Cam_Sessions : Natural := 0;
   Cam_Pulse    : Boolean := False;
   Due_Ms       : Unsigned_64 := 0;

   procedure On_Camera_Arrived (Value : CuBit.Handles.Endpoint) is
   begin
      Introduced := Value;
      Arrived_Late := True;
   end On_Camera_Arrived;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   procedure Poll (Now_Ms : Unsigned_64; Changed : out Boolean) is
      Msg          : Message := NULL_MESSAGE;
      Tag          : MessageTag;
      Prev_Present : constant Boolean := Cam_Present;
      Prev_Active  : constant Boolean := Cam_Active;
      Prev_Sess    : constant Natural := Cam_Sessions;
      Prev_Pulse   : constant Boolean := Cam_Pulse;
   begin
      Changed := False;

      if Arrived_Late then
         Arrived_Late := False;
         Cam_Ep := Introduced;
         Due_Ms := 0;
      end if;

      if not CuBit.Handles.Valid (Cam_Ep) then
         if not Intro_Armed then
            declare
               Waits : Boolean := False;
               pragma Unreferenced (Waits);
            begin
               Intro_Armed := True;
               CuBit.Introductions.In_Background ("camera", On_Camera_Arrived'Access, Waits);
            end;
         end if;
         return;
      end if;

      if Now_Ms = Unsigned_64'Last or else Now_Ms < Due_Ms then
         return;
      end if;
      Due_Ms :=
        (if Now_Ms < Unsigned_64'Last - Poll_Interval_Ms
         then Now_Ms + Poll_Interval_Ms
         else Unsigned_64'Last - 1);

      Msg.tag :=
        (label => CP.Op_Camera_Privacy_Status, length => 0,
         protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (Cam_Ep, Msg, Deadline_After (IPC_Timeout_Ms));
      if Tag /= NULL_TAG and then Msg.tag.label = CP.Reply_OK then
         declare
            Flags : constant Unsigned_64 := Msg.words (0);
         begin
            Cam_Present := (Flags and CP.Flag_Camera_Present) /= 0;
            Cam_Active := (Flags and CP.Flag_Privacy_LED_On) /= 0;
            Cam_Sessions := Natural (Unsigned_64'Min (64, Msg.words (1)));
         end;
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
     (if CuBit.Handles.Valid (Cam_Ep) and then Due_Ms /= 0
      then Due_Ms
      else Unsigned_64'Last);

   function Row_Text return String is
   begin
      if Cam_Active then
         if Cam_Sessions = 1 then
            return "Active (1 stream, hardware LED ON)";
         else
            return "Active (" & Trim_Nat (Cam_Sessions) & " streams, hardware LED ON)";
         end if;
      elsif Cam_Present then
         return "Idle (Alt 0, hardware LED OFF)";
      else
         return "No camera attached";
      end if;
   end Row_Text;

end Desktop_Camera_Privacy;
