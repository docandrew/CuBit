------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Native CuBit bridge for deskbar.* (CCL.Interfaces.Deskbar) over IPC to
--  desktop.svc (CuBit.Desktop_Protocol.Set_Deskbar_Widget / Clear_Deskbar_Widget).
------------------------------------------------------------------------------
with CuBit.Desktop_Messages;
with CuBit.Desktop_Protocol;
with CuBit.Handles;
with CuBit.Messages;
with UI_Desktop_Service;

package body CCL_Deskbar is
   package DP renames CuBit.Desktop_Protocol;
   use type CuBit.Messages.Call_Ending;
   use type DP.Status_Code;
   use type Interfaces.Unsigned_32;

   function Available return Boolean is
     (CuBit.Handles.Valid (UI_Desktop_Service.Endpoint));

   --  Call desktop.svc through UI_Desktop_Service.Endpoint; if desktop.svc
   --  restarted (HOTSWAP-001.4), transparently refresh the handle from procmgr
   --  via UI_Desktop_Service.Reconnect and retry once.
   procedure Call_Desktop
     (Msg      : in out CuBit.Messages.Message;
      Answered : out Boolean)
   is
      Saved       : constant CuBit.Messages.Message := Msg;
      Tag         : CuBit.Messages.MessageTag;
      Reconnected : Boolean := False;
   begin
      Answered := False;
      if not CuBit.Handles.Valid (UI_Desktop_Service.Endpoint) then
         UI_Desktop_Service.Reconnect (Reconnected);
         if not Reconnected then
            return;
         end if;
      end if;
      Tag := CuBit.Messages.capCall
        (UI_Desktop_Service.Endpoint, Msg, CuBit.Messages.Deadline_After (300));
      if CuBit.Messages.Ending_Of (Tag) = CuBit.Messages.Call_Answered then
         Answered := True;
         return;
      end if;
      UI_Desktop_Service.Reconnect (Reconnected);
      if Reconnected then
         Msg := Saved;
         Tag := CuBit.Messages.capCall
           (UI_Desktop_Service.Endpoint, Msg, CuBit.Messages.Deadline_After (300));
         Answered := CuBit.Messages.Ending_Of (Tag) = CuBit.Messages.Call_Answered;
      end if;
   end Call_Desktop;

   procedure Set_Widget
     (Slot     : Natural;
      Icon     : String;
      Reading  : String;
      Ribbon   : String;
      Dot_RGB  : Interfaces.Unsigned_32;
      Success  : out Boolean;
      Why      : out CuBit.Failures.Failure)
   is
      Req      : DP.Deskbar_Widget_Request;
      Msg      : CuBit.Messages.Message;
      Answered : Boolean;
   begin
      Success := False;
      Why := (others => <>);
      if not Available then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted, "deskbar: this program has no desktop endpoint");
         return;
      end if;
      if Slot > DP.Deskbar_Widget_Slot'Last then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Invalid_Argument, "deskbar.widget: slot must be in 0..5");
         return;
      end if;
      Req := DP.Make_Deskbar_Widget
        (Slot     => DP.Deskbar_Widget_Slot (Slot),
         Icon     => Icon,
         Reading  => Reading,
         Ribbon   => Ribbon,
         Has_Dot  => Dot_RGB /= 0,
         Dot_Fill => DP.RGB24 (Dot_RGB and 16#FF_FFFF#));
      if not DP.Valid_Deskbar_Widget (Req) then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Invalid_Argument,
            "deskbar.widget: icon must be 1..12 ASCII chars (e.g. ""co2"", ""temperature"", ""humidity"")");
         return;
      end if;
      Msg := CuBit.Desktop_Messages.From_Wire (DP.Encode_Deskbar_Widget (Req));
      Call_Desktop (Msg, Answered);
      if not Answered then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Unavailable, "deskbar: desktop.svc did not answer");
         return;
      end if;
      declare
         St : constant DP.Status_Code :=
           DP.Decode_Status (CuBit.Desktop_Messages.To_Wire (Msg), DP.Set_Deskbar_Widget);
      begin
         if St = DP.Success then
            Success := True;
         elsif St = DP.Resources_Exhausted then
            Why := CuBit.Failures.Failed
              (CuBit.Failures.Exhausted, "deskbar: all 8 Deskbar widget slots are in use");
         else
            Why := CuBit.Failures.Failed
              (CuBit.Failures.Invalid_Argument,
               "deskbar: unknown CVIF stock icon name or invalid widget fields");
         end if;
      end;
   end Set_Widget;

   procedure Clear_Widget
     (Slot      : Natural;
      Clear_All : Boolean;
      Success   : out Boolean;
      Why       : out CuBit.Failures.Failure)
   is
      Req : constant DP.Deskbar_Clear_Request :=
        (Clear_All => Clear_All,
         Slot      => (if Clear_All or else Slot > DP.Deskbar_Widget_Slot'Last
                       then 0 else DP.Deskbar_Widget_Slot (Slot)));
      Msg : CuBit.Messages.Message :=
        CuBit.Desktop_Messages.From_Wire (DP.Encode_Deskbar_Clear (Req));
      Answered : Boolean;
   begin
      Success := False;
      Why := (others => <>);
      if not Available then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted, "deskbar: this program has no desktop endpoint");
         return;
      end if;
      Call_Desktop (Msg, Answered);
      Success := Answered
        and then DP.Decode_Status
                   (CuBit.Desktop_Messages.To_Wire (Msg), DP.Clear_Deskbar_Widget) = DP.Success;
      if not Success then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Unavailable, "deskbar: desktop.svc refused clear");
      end if;
   end Clear_Widget;
end CCL_Deskbar;
