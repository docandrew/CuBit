-------------------------------------------------------------------------------
--  CuBit models.svc — Live llm.svc (Role 37) Ask/Pull Streaming Client
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Executes a complete CuBit.Llm_Protocol Ask + Pull streaming exchange over
--  a loaned 64 KiB Memory_Loans window to llm.svc (Role 37), strictly after
--  SPARK-proved Models.Policy has admitted Remote_Cloud for the caller domain.
-------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with Models;

package Llm_Client is

   type Exchange_Status is
     (Exchange_Ok,
      Err_No_Window,
      Err_Request_Too_Large,
      Err_Refused,
      Err_Ipc_Failed,
      Err_Remote_Error);

   type Exchange_Result is record
      Status        : Exchange_Status := Err_Ipc_Failed;
      Text          : String (1 .. 384) := [others => ' '];
      Text_Len      : Natural := 0;
      Cost_Nano_Usd : Models.Nano_Usd := 0;
      Output_Tokens : Natural := 0;
      Detail        : String (1 .. 96) := [others => ' '];
      Detail_Len    : Natural := 0;
   end record;

   procedure Ask_And_Stream
     (Endpoint     : CuBit.Handles.Endpoint;
      Model_Name   : String;
      System_Text  : String;
      User_Prompt  : String;
      Max_Tokens   : Positive := 64;
      Cost_Ceiling : Models.Nano_Usd := Models.Unlimited_Cost;
      Deadline_Ms  : Positive := 30_000;
      Result       : out Exchange_Result);

end Llm_Client;
