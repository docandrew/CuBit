------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  CCL RPC dispatcher implementation for signal.app (APP-010.15).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Signal;

package body Signal_CCL is
   package SM renames Signal_Model;
   package CS renames CuBit.Signal;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Write_Out (Text : String; Buf : out String; Len : out Natural) is
      L : constant Natural := Natural'Min (Text'Length, Buf'Length);
   begin
      Buf := [others => ' '];
      if L > 0 then
         Buf (Buf'First .. Buf'First + L - 1) := Text (Text'First .. Text'First + L - 1);
      end if;
      Len := L;
   end Write_Out;

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length
      and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function After_Prefix (S, Prefix : String) return String is
      F : Natural := S'First + Prefix'Length;
   begin
      while F <= S'Last and then S (F) = ' ' loop F := F + 1; end loop;
      if F > S'Last then return ""; end if;
      return S (F .. S'Last);
   end After_Prefix;

   function Messages_Outlet_Payload (M : SM.App_State) return String is
      Active_Name : constant String :=
        (if M.Selected_Chat <= M.Chat_Count then SM.Chat_Name (M.Chats (M.Selected_Chat)) else "none");
   begin
      return "protocol=" & CS.Protocol_Version_String
        & ";pq_kem=ML-KEM-1024"
        & ";active=" & Active_Name
        & ";chats=" & Trim_Nat (M.Chat_Count)
        & ";unread=" & Trim_Nat (SM.Total_Unread (M))
        & ";alerts=" & (if M.Desktop_Alerts then "on" else "off")
        & ";alerts_posted=" & Trim_Nat (M.Alerts_Posted)
        & ";vault=" & (if M.Vault_Sealed then "aes-256-gcm" else "unsealed");
   end Messages_Outlet_Payload;

   procedure Dispatch
     (M        : in out SM.App_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean)
   is
   begin
      Changed := False;

      if Request = "chats" or else Request = "signal.chats" then
         declare
            Buf : String (1 .. 1024) := [others => ' '];
            Pos : Natural := 0;
            procedure Append (S : String) is
               L : constant Natural := Natural'Min (S'Length, Buf'Length - Pos);
            begin
               if L > 0 then
                  Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
                  Pos := Pos + L;
               end if;
            end Append;
         begin
            for I in 1 .. M.Chat_Count loop
               if M.Chats (I).Active then
                  Append (Trim_Nat (I) & " " & SM.Chat_Name (M.Chats (I))
                          & " unread=" & Trim_Nat (M.Chats (I).Unread_Count)
                          & (if M.Chats (I).Muted then " muted" else "")
                          & ASCII.LF);
               end if;
            end loop;
            Write_Out (Buf (1 .. Pos), Response, Resp_Len);
         end;

      elsif Starts_With (Request, "send ") or else Starts_With (Request, "signal.send ") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "signal.send ")
               then After_Prefix (Request, "signal.send")
               else After_Prefix (Request, "send"));
            Ok  : Boolean := False;
         begin
            SM.Send_Text (M, Arg, Ok);
            if Ok then
               Changed := True;
               Write_Out ("ok encrypted_msgs=" & Trim_Nat (M.Total_Encrypted), Response, Resp_Len);
            else
               Write_Out ("err send failed", Response, Resp_Len);
            end if;
         end;

      elsif Starts_With (Request, "receive ") or else Starts_With (Request, "signal.receive ") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "signal.receive ")
               then After_Prefix (Request, "signal.receive")
               else After_Prefix (Request, "receive"));
            Ok  : Boolean := False;
         begin
            SM.Receive_Peer_Message (M, M.Selected_Chat, Arg, "18:06", Ok);
            if Ok then
               Changed := True;
               Write_Out ("ok alerts_posted=" & Trim_Nat (M.Alerts_Posted), Response, Resp_Len);
            else
               Write_Out ("err receive failed", Response, Resp_Len);
            end if;
         end;

      elsif Request = "history" or else Request = "signal.history" then
         declare
            C   : SM.Chat_Thread renames M.Chats (M.Selected_Chat);
            Buf : String (1 .. 1536) := [others => ' '];
            Pos : Natural := 0;
            procedure Append (S : String) is
               L : constant Natural := Natural'Min (S'Length, Buf'Length - Pos);
            begin
               if L > 0 then
                  Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
                  Pos := Pos + L;
               end if;
            end Append;
         begin
            for I in 1 .. C.Msg_Count loop
               Append (SM.Msg_Time (C.Messages (I)) & " " & SM.Msg_Sender (C.Messages (I))
                       & ": " & SM.Msg_Body (C.Messages (I)) & ASCII.LF);
            end loop;
            Write_Out (Buf (1 .. Pos), Response, Resp_Len);
         end;

      elsif Starts_With (Request, "alerts") or else Starts_With (Request, "signal.alerts") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "signal.alerts")
               then After_Prefix (Request, "signal.alerts")
               else After_Prefix (Request, "alerts"));
         begin
            if Arg = "on" then
               SM.Set_Desktop_Alerts (M, True);
            elsif Arg = "off" then
               SM.Set_Desktop_Alerts (M, False);
            else
               SM.Toggle_Desktop_Alerts (M);
            end if;
            Changed := True;
            Write_Out ("ok alerts=" & (if M.Desktop_Alerts then "on" else "off"), Response, Resp_Len);
         end;

      elsif Request = "mute" or else Request = "signal.mute" then
         SM.Toggle_Chat_Mute (M);
         Changed := True;
         Write_Out ("ok muted=" & (if M.Chats (M.Selected_Chat).Muted then "true" else "false"),
                    Response, Resp_Len);

      elsif Request = "verify" or else Request = "signal.verify" then
         Write_Out
           ("safety_number=" & M.Chats (M.Selected_Chat).Safety_Digits
            & " verified=" & (if M.Chats (M.Selected_Chat).Verified then "true" else "false"),
            Response, Resp_Len);

      elsif Starts_With (Request, "timer") or else Starts_With (Request, "signal.timer") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "signal.timer")
               then After_Prefix (Request, "signal.timer")
               else After_Prefix (Request, "timer"));
         begin
            if Arg = "off" then SM.Set_Disappear_Timer (M, SM.Timer_Off);
            elsif Arg = "5m" then SM.Set_Disappear_Timer (M, SM.Timer_5m);
            elsif Arg = "1h" then SM.Set_Disappear_Timer (M, SM.Timer_1h);
            elsif Arg = "1d" then SM.Set_Disappear_Timer (M, SM.Timer_1d);
            elsif Arg = "1w" then SM.Set_Disappear_Timer (M, SM.Timer_1w);
            else SM.Cycle_Disappear_Timer (M);
            end if;
            Changed := True;
            Write_Out ("ok timer=" & SM.Timer_Label (M.Chats (M.Selected_Chat).Timer), Response, Resp_Len);
         end;

      elsif Request = "link-uri" or else Request = "signal.link-uri" then
         Write_Out (SM.Link_URI_Str (M), Response, Resp_Len);

      elsif Request = "status" or else Request = "signal.status" then
         Write_Out (Messages_Outlet_Payload (M), Response, Resp_Len);

      else
         Write_Out ("err unknown op", Response, Resp_Len);
      end if;
   end Dispatch;
end Signal_CCL;
