-------------------------------------------------------------------------------
--  CuBit models.svc — Library-Level Async Generation & Streaming Worker
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Runs local GGUF generation (micro-batched prefill + token-by-token decode)
--  and incremental llm.svc cloud streaming on a dedicated CuBit.Threads worker
--  so the main IPC loop stays responsive (<5 ms) to Domain_Control_ABI
--  (Op_Freeze_Domain / Op_Revoke_Domain), Stream Cancel, and Stream Pull.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CCL.IPC;
with CCL.IPC.Models_Contract;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages;
with Domain_Identities;
with Llm_Client;
with Models.Inkling2_Core;
with Models.Policy;
with Models.Tokenizer;
with Models.Transformer_Core;

package Models_Async_Worker is
   package DI renames Domain_Identities;
   package H  renames CuBit.Handles;
   package I2 renames Models.Inkling2_Core;
   package MC renames CCL.IPC.Models_Contract;
   package MO renames CuBit.Handles.Memory_Objects;
   package P  renames Models.Policy;
   package TC renames Models.Transformer_Core;
   package Tok renames Models.Tokenizer;

   type Job_Kind is
     (Job_None,
      Job_Stream_Local,
      Job_Stream_Cloud,
      Job_Sync_Local_Gen,
      Job_Sync_Cloud_Gen,
      Job_Sync_Load_GGUF);

   type Load_Runner_Proc is access procedure;

   Worker_Idle    : constant Unsigned_32 := 0;
   Worker_Running : constant Unsigned_32 := 1;
   Worker_Done    : constant Unsigned_32 := 2;

   Stream_Ring_Size : constant := 8192;
   Stream_Ring_Mask : constant Unsigned_32 := 8191;

   type Prompt_Ids_Buf is array (0 .. 2047) of Natural;
   type Compiled_Model_Access is access all TC.Compiled_Model;
   type Inkling2_Model_Access is access all I2.Compiled_Model;
   type Tokenizer_Access is access all Tok.BPE_Tokenizer;
   type Session_Access is access all TC.Runtime_Session;
   type Inkling2_Session_Access is access all I2.Runtime_Session;

   type Job_State is limited record
      Active           : Boolean := False;
      Kind             : Job_Kind := Job_None;
      Stream_Id        : Unsigned_64 := 0;
      Owner_PID        : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Owner_Dom        : DI.Domain_Identity := DI.No_Domain;
      Caller_Env       : P.Caller_Envelope;
      Mode_Shielded    : Boolean := False;
      Is_Cloud         : Boolean := False;
      Max_New          : Positive := 64;
      Sys_Prompt       : String (1 .. 512) := [others => ' '];
      Sys_Len          : Natural := 0;
      User_Prompt      : String (1 .. MC.Stream_Max_Prompt_Bytes) := [others => ' '];
      User_Len         : Natural := 0;
      Adapter_Hint     : String (1 .. 64) := [others => ' '];
      Adapter_Hint_Len : Natural := 0;
      --  External model references & heap-owned scratch (keeps worker stack <4 KiB).
      Is_Inkling2      : Boolean := False;
      Ext_Model        : Compiled_Model_Access := null;
      Ext_Ink_Model    : Inkling2_Model_Access := null;
      Ext_Tok          : Tokenizer_Access := null;
      Ext_Sess         : Session_Access := null;
      Ext_Ink_Sess     : Inkling2_Session_Access := null;
      Llm_Endpoint     : H.Endpoint := H.No_Endpoint;
      Prompt_Ids       : Tok.Int_Array (0 .. 2047) := [others => 0];
      Token_Ids        : TC.Token_Id_Array (0 .. 2047) := [others => 0];
      Chat_Buf         : String (1 .. 3072) := [others => ' '];
      Cloud_Chunk      : String (1 .. 512) := [others => ' '];
      Cloud_Sess       : Llm_Client.Stream_Session;
      --  Cross-thread atomics.
      Worker_State     : aliased Unsigned_32 := Worker_Idle;
      Abort_Code       : aliased Unsigned_32 := 0;
      Gen_Tokens       : aliased Unsigned_32 := 0;
      Elapsed_Ms       : aliased Unsigned_32 := 1;
      Stop_Reason      : MC.Stream_Stop_Reason := MC.Stop_Running;
      Zeroized         : Boolean := False;
      Done_Since_Ms    : Unsigned_64 := 0;
      Detail           : String (1 .. 160) := [others => ' '];
      Detail_Len       : Natural := 0;
      --  Lock-free SPSC byte ring buffer.
      Ring_Data        : String (1 .. Stream_Ring_Size) := [others => ' '];
      Ring_Head        : aliased Unsigned_32 := 0;
      Ring_Tail        : aliased Unsigned_32 := 0;
      --  Streaming loaned window & optional saved Pull reply.
      Window_Mem       : MO.Memory := MO.No_Memory;
      Window_Base      : System.Address := System.Null_Address;
      Window_Bytes     : Natural := 0;
      Has_Pull_Waiter  : Boolean := False;
      Pull_Reply       : H.Reply := H.No_Reply;
      --  Legacy sync CCL_IPC saved reply & loan mapping.
      Sync_Role        : CCL.IPC.Role_Index := 0;
      Sync_Ordinal     : CCL.IPC.Op_Ordinal := 1;
      Sync_Reply       : H.Reply := H.No_Reply;
      Sync_Loan_Mem    : MO.Memory := MO.No_Memory;
      Sync_Loan_Base   : System.Address := System.Null_Address;
      Sync_Out_Text    : String (1 .. 384) := [others => ' '];
      Sync_Out_Len     : Natural := 0;
      Sync_Succeeded   : Boolean := False;
      Load_Runner      : Load_Runner_Proc := null;
   end record;

   type Job_State_Access is access all Job_State;

   procedure Copy_Bounded (Dst : out String; Len : out Natural; Src : String);

   --  Start the background generation worker bound to Job (call once at boot).
   procedure Start (Job : not null Job_State_Access; Started : out Boolean);

   --  Wake the background worker after main thread populated Job fields.
   procedure Wake (Job : in out Job_State);

   --  Request cooperative abort (Cancel / Domain_Frozen / Domain_Revoked).
   procedure Request_Abort (Job : in out Job_State; Reason : MC.Stream_Stop_Reason);

   function Current_State (Job : Job_State) return Unsigned_32;
   function Abort_Pending (Job : Job_State) return Boolean;
   function Tokens_Generated (Job : Job_State) return Unsigned_64;
   function Elapsed_Milliseconds (Job : Job_State) return Unsigned_64;
   function Ring_Available (Job : Job_State) return Unsigned_32;

   procedure Pop_Ring_Into_Window
     (Job   : in out Job_State;
      Count : out Natural);

end Models_Async_Worker;
