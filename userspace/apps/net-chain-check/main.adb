------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  NET-001's regression test: a network scope passed down a launch chain
--  reserves once, at its root, and the chain shares the root's channels.
--
--  Started by the plan, it is the root: it launches itself with "middle",
--  which launches one leaf with "hold" (it only holds its scope, as Ladybird's
--  Hub does) and one with "open", which opens TCP connections to the host
--  peer (tests/net-chain/peer.py) until netstack refuses one. Every holder
--  declares 32 connections; before NET-001 each reserved them apart and the
--  leaves' launch was refused (NOT_AVAILABLE). Now the chain shares the
--  root's 32: the middle holds 8 of them, the open leaf gets the other 24,
--  and the 25th is refused as its launcher's (the root's) scope.
--  Each instance's role is its typed launch parameter (Net_Chain_Role).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Net_Channels;
with CuBit.Launch_Arguments;
with CuBit.Launching;
with CuBit.Child_Exits;
with CuBit.Waits;
with Startup;
with Parameters;

procedure Main is
   package Channels renames CuBit.Net_Channels;
   package LA renames CuBit.Launch_Arguments;
   use type CuBit.Launching.Launch_Result;
   use type CuBit.Child_Exits.Termination_Kind;

   Program : constant String := "net-chain-check.app";
   --  A child's parameter value, in canonical source.
   function Role_Value (Role : String) return String is
     ("(Net_Chain_Parameters role => Net_Chain_Role." & Role & ")");
   Middle_Role : constant String := "Middle";
   Hold_Role : constant String := "Hold";
   Open_Role : constant String := "Open";
   --  What every instance declares, and so what the root reserves.
   Declared : constant := 32;
   --  The middle's own connections, opened before its leaves start.
   Middle_Holds : constant := 8;
   Target : constant String := "@net:tcp:10.0.2.2:18490";
   Open_Label : constant Unsigned_32 := 16#0420#;
   Shut_Label : constant Unsigned_32 := 16#0423#;
   OK_Label : constant Unsigned_32 := 16#F000#;
   Success_Code : constant := 0;
   Failure_Code : constant := 1;
   Ring_Size : constant := 4_096;
   Hold_Poll_Ms : constant := 50;
   Network : constant CuBit.Handles.Endpoint := Startup.Network;

   Passed : Boolean := True;
   procedure Check (Condition : Boolean; Name : String) is
   begin
      if not Condition then Passed := False; end if;
      debugPrint ("net-chain-check: " & Name & (if Condition then " PASS" else " FAIL") & ASCII.LF);
   end Check;

   Role : constant Parameters.Net_Chain_Role_Value := Parameters.Value.role;
   use type Parameters.Net_Chain_Role_Value;

   procedure Start (Child_Role : String; Started : out CuBit.Launching.Child; OK : out Boolean) is
      Outcome : CuBit.Launching.Launch_Result;
      Failure : LA.Launch_Failure;
   begin
      CuBit.Launching.Launch
        (CuBit.Launching.Using (Startup.Process_Manager), Program,
         [], [], Started, Outcome, Failure, Parameters => Role_Value (Child_Role));
      OK := Outcome = CuBit.Launching.Launched;
   end Start;

   function Ended_Well (Started : CuBit.Launching.Child) return Boolean is
      Ended : CuBit.Child_Exits.Report;
   begin
      CuBit.Launching.Wait (Started, Ended);
      return Ended.Kind = CuBit.Child_Exits.Exited and then Ended.Code = Success_Code;
   end Ended_Well;

   --  Up to Limit connections to the host peer, each in its own buffer of
   --  one arena, until netstack refuses one; Close_All shuts them.
   Maximum_Open : constant := Declared + 1;
   type Handle_List is array (1 .. Maximum_Open) of Unsigned_64;
   Handles : Handle_List := [others => 0];

   procedure Open_Connections (Limit : Positive; Opened : out Natural)
   with Pre => Limit <= Maximum_Open
   is
      Arena : Channels.Arena;
      Made : Boolean;
      Request : Message;
      Tag : MessageTag;
   begin
      Opened := 0;
      Channels.Create_Arena
        (Arena, Network, Ring_Size, Ring_Size, Limit, Made);
      if not Made then
         Check (False, "channel arena lent");
         return;
      end if;
      for I in 1 .. Limit loop
         declare
            Stream : Channels.Stream;
         begin
            Channels.Prepare (Stream, Arena, I - 1, (I - 1) mod (Channels.Layout.Maximum_Wait_Bit + 1),
                              Network);
            declare
               View : String (1 .. Target'Length) with Import,
                 Address => Stream.Base + Storage_Offset (Channels.Layout.Target_At);
            begin
               View := Target;
            end;
            Request := NULL_MESSAGE;
            Request.tag.label := Open_Label;
            Request.tag.length := Unsigned_8 (Target'Length);
            Request.words (0) := Arena.Handle;
            Request.words (1) := Unsigned_64 (I - 1);
            Tag := capCall (Network, Request, CuBit.Messages.Wait_Forever);
            exit when Tag.label /= OK_Label;
            Opened := Opened + 1;
            Handles (I) := Request.words (0);
         end;
      end loop;
   end Open_Connections;

   procedure Close_All is
      Request : Message;
      Tag : MessageTag;
   begin
      for H of Handles loop
         if H /= 0 then
            Request := NULL_MESSAGE;
            Request.tag.label := Shut_Label;
            Request.tag.length := 1;
            Request.words (0) := H;
            Tag := capCall (Network, Request, CuBit.Messages.Wait_Forever);
            if Tag.label /= OK_Label then
               Check (False, "a connection shut");
            end if;
            H := 0;
         end if;
      end loop;
   end Close_All;

begin
   CuBit.Console_Route.Route_Named ("logstore");
   if Role = Parameters.Open then
      --  The middle holds Middle_Holds of the root's channels: the rest
      --  are this leaf's, though it declares all 32 itself.
      declare
         Opened : Natural;
      begin
         Open_Connections (Maximum_Open, Opened);
         Check (Opened = Declared - Middle_Holds,
                "the leaf opened the" & Natural'Image (Declared - Middle_Holds) &
                " connections its root had left, and the next was refused");
         Close_All;
      end;
   elsif Role = Parameters.Hold then
      --  Hold the scope until the middle ends this leaf.
      loop
         CuBit.Waits.Sleep_For (Hold_Poll_Ms);
      end loop;
   elsif Role = Parameters.Middle then
      declare
         Holder, Opener : CuBit.Launching.Child;
         Held, Started : Boolean;
         Ended : CuBit.Launching.Launch_Result;
         Middle_Opened : Natural;
      begin
         Open_Connections (Middle_Holds, Middle_Opened);
         Check (Middle_Opened = Middle_Holds,
                "the middle opened" & Natural'Image (Middle_Holds) & " connections");
         Start (Hold_Role, Holder, Held);
         Check (Held, "a leaf that only holds the scope launched");
         Start (Open_Role, Opener, Started);
         Check (Started, "a leaf that connects launched");
         if Started then
            Check (Ended_Well (Opener), "the connecting leaf ended well");
         end if;
         if Held then
            CuBit.Launching.End_Child (Holder, Ended);
            declare
               Ignored : constant Boolean := Ended_Well (Holder);
            begin
               null;
            end;
         end if;
         Close_All;
      end;
   else
      declare
         Middle : CuBit.Launching.Child;
         Started : Boolean;
      begin
         Start (Middle_Role, Middle, Started);
         Check (Started, "the middle launched");
         if Started then
            Check (Ended_Well (Middle), "the middle ended well");
         end if;
         if Passed then
            debugPrint ("TEST: PASS net-chain" & ASCII.LF);
         end if;
      end;
   end if;
   Ada.Command_Line.Set_Exit_Status
     (if Passed then Success_Code else Failure_Code);
end Main;
