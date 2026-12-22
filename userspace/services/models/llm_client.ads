-------------------------------------------------------------------------------
--  CuBit models.svc — Live llm.svc (Role 37) Ask/Pull Streaming Client
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Executes CuBit.Llm_Protocol Ask + Pull + Cancel streaming exchanges over
--  a loaned 64 KiB Memory_Loans window to llm.svc (Role 37), strictly after
--  SPARK-proved Models.Policy has admitted Remote_Cloud for the caller domain.
--  Supports both incremental chunk-by-chunk streaming (Start/Poll/Cancel/Close)
--  and buffered Ask_And_Stream with cooperative abort checks.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Handles;
with CuBit.Memory_Loans;
with Models;

package Llm_Client is

   type Exchange_Status is
     (Exchange_Ok,
      Exchange_Cancelled,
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

   type Abort_Predicate is access function return Boolean;

   type Stream_Session is limited record
      Active        : Boolean := False;
      Endpoint      : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Loan          : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Exchange      : Interfaces.Unsigned_64 := 0;
      Deadline_Ms   : Interfaces.Unsigned_64 := 0;
      Cost_Nano_Usd : Models.Nano_Usd := 0;
      Output_Tokens : Natural := 0;
   end record;

   --  Start a streaming Ask exchange with llm.svc. When Status = Exchange_Ok,
   --  Sess is active and caller must Poll_Stream until Done, then Close_Stream
   --  (or Cancel_Stream on abort).
   procedure Start_Stream
     (Sess         : in out Stream_Session;
      Endpoint     : CuBit.Handles.Endpoint;
      Model_Name   : String;
      System_Text  : String;
      User_Prompt  : String;
      Max_Tokens   : Positive := 64;
      Cost_Ceiling : Models.Nano_Usd := Models.Unlimited_Cost;
      Deadline_Ms  : Positive := 30_000;
      Status       : out Exchange_Status;
      Detail       : out String;
      Detail_Len   : out Natural);

   --  Non-blocking poll for the next text chunk from llm.svc.
   --  Chunk_Len = 0 and Done = False means no new bytes yet.
   --  When Done = True, Final_Status carries Exchange_Ok or error status.
   procedure Poll_Stream
     (Sess         : in out Stream_Session;
      Chunk        : out String;
      Chunk_Len    : out Natural;
      Done         : out Boolean;
      Final_Status : out Exchange_Status;
      Detail       : out String;
      Detail_Len   : out Natural);

   --  Cancel an active llm.svc exchange immediately and scrub/close its window.
   procedure Cancel_Stream (Sess : in out Stream_Session);

   --  Scrub and close the loaned window for a completed or inactive session.
   procedure Close_Stream (Sess : in out Stream_Session);

   --  Buffered request helper (supports optional cooperative abort predicate).
   procedure Ask_And_Stream
     (Endpoint     : CuBit.Handles.Endpoint;
      Model_Name   : String;
      System_Text  : String;
      User_Prompt  : String;
      Max_Tokens   : Positive := 64;
      Cost_Ceiling : Models.Nano_Usd := Models.Unlimited_Cost;
      Deadline_Ms  : Positive := 30_000;
      Result       : out Exchange_Result;
      Should_Abort : Abort_Predicate := null);

end Llm_Client;
