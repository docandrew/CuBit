--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Typed parameters for a C program over OP_LAUNCH: param-check.app gets a
--  raw argv ("param-check.app" "extra") and a Param_Check value in one
--  launch, and must exit 0; launched without a value it is refused
--  (Parameters_Missing), since it declares parameters. param-defaults.app,
--  whose type gives every field a default, runs without a value;
--  param-partial.app, one field without, is still refused. Results go to
--  the kernel console.
pragma Ada_2022;
with CuBit.Console_Route;
with Notification_ABI;
with Interfaces; use Interfaces;
with CuBit.Child_Exits;
with CuBit.Launch_Arguments;
with CuBit.Launch_Grants;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Launching;
with Startup;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;

procedure Main is
   Launcher : constant CuBit.Launching.Launcher := CuBit.Launching.Using (Startup.Process_Manager);
   package LA renames CuBit.Launch_Arguments;
   package LG renames CuBit.Launch_Grants;
   use type CuBit.Launching.Launch_Result;
   use type LA.Launch_Failure;
   use type CuBit.Child_Exits.Termination_Kind;

   Program : constant String := "param-check.app";
   Value : constant String := "(Param_Check data_file => ""@nvme:0/data/x.dat"" count => 3)";
   Failed : Boolean := False;

   procedure Say (Text : String; Pass : Boolean) is
   begin
      debugPrint ("c-parameters: " & Text & (if Pass then " PASS" else " FAIL") & ASCII.LF);
      Failed := Failed or else not Pass;
   end Say;

   procedure Sleep_Milliseconds (Milliseconds : Natural) is
      Microseconds_Per_Millisecond : constant := 1_000;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Kernel_Calls.Call
        (CuBit.Kernel_ABI.Wait_One, Notification_ABI.Timer, 0, 0,
         CuBit.Monotonic.Microseconds
           + Unsigned_64 (Milliseconds) * Microseconds_Per_Millisecond);
   end Sleep_Milliseconds;

   Not_Exited : constant Integer := -1;

   procedure Run (Parameters : String; Code : out Integer; Failure : out LA.Launch_Failure;
                  Name : String := Program) is
      Block : LA.Builder;
      Length : LA.Present_Length;
      Added : Boolean;
      Child : CuBit.Launching.Child;
      Result : CuBit.Launching.Launch_Result;
      Ended : CuBit.Child_Exits.Report;
      Has_Ended : Boolean := False;
      Places : LG.Builder;
      Region : LG.Bytes (1 .. LG.Maximum_Bytes);
      Region_Length : LG.Byte_Count;
   begin
      Code := Not_Exited;
      LA.Start (Block);
      LA.Add_Argument (Block, Name, Added);
      LA.Add_Argument (Block, "extra", Added);
      LA.Finish (Block, Length, Added);
      LG.Start (Places);
      LG.Finish (Places, Region, Region_Length);
      CuBit.Launching.Launch
        (Launcher, Name, Block.Data (1 .. Length), Region (1 .. Region_Length), Child, Result,
         Failure, Parameters => Parameters);
      if Result /= CuBit.Launching.Launched then
         return;
      end if;
      loop
         CuBit.Launching.Poll_Exit (Child, Has_Ended, Ended);
         exit when Has_Ended;
         Sleep_Milliseconds (1);
      end loop;
      if Ended.Kind = CuBit.Child_Exits.Exited then
         Code := Integer (Ended.Code);
      end if;
   end Run;

   Code : Integer;
   Failure : LA.Launch_Failure;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Run (Value, Code, Failure);
   Say ("param-check gets its argv and its typed value in one launch, and exits with 0", Code = 0);
   Run ("", Code, Failure);
   Say ("param-check without a value is refused: it declares parameters",
        Code = Not_Exited and then Failure = LA.Parameters_Missing);
   --  Declared defaults (UI-062): every field has one, so no value gets
   --  them all; one field without, and the launch is still refused.
   Run ("", Code, Failure, Name => "param-defaults.app");
   Say ("param-defaults without a value runs with its type's defaults, and exits with 0", Code = 0);
   Run ("", Code, Failure, Name => "param-partial.app");
   Say ("param-partial without a value is refused: a field has no default",
        Code = Not_Exited and then Failure = LA.Parameters_Missing);
   debugPrint ((if Failed then "C-PARAMETERS: FAIL" else "C-PARAMETERS: PASS") & ASCII.LF);
end Main;
