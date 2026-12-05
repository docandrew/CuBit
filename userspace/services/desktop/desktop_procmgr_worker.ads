------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Offloads synchronous procmgr.svc calls (Process_Observer process-list reads,
--  Desktop_App_Describe queries, and Launch requests) from desktop.svc's
--  compositor loop so slow ELF spawns in procmgr never stall cursor motion or
--  frame presentation.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Process_IDs;
with Desktop_App_Describe;

package Desktop_Procmgr_Worker is
   procedure Start
     (Self_Process : CuBit.Handles.Process;
      Observer     : CuBit.Handles.Endpoint);

   function Ready return Boolean;

   procedure Request_List;
   function List_Busy return Boolean;
   function List_Ready return Boolean;
   procedure Take_List
     (Into  : System.Address;
      Bytes : Unsigned_64;
      Count : out Unsigned_64);

   procedure Request_Describe (Owner : CuBit.Process_IDs.Process_ID);
   function Describe_Busy return Boolean;
   function Describe_Ready return Boolean;
   procedure Take_Describe (Result : out Desktop_App_Describe.Answer);

   procedure Request_Launch
     (Token   : Unsigned_64;
      Name    : String;
      Request : CuBit.Messages.Message;
      Started : out Boolean);
   function Launch_Busy return Boolean;
   function Launch_Ready return Boolean;
   procedure Take_Launch
     (Token     : out Unsigned_64;
      Delivered : out Boolean;
      Reply     : out CuBit.Messages.Message);

   procedure Request_Exit_Notice;
   function Exit_Notice_Ready return Boolean;
   procedure Take_Exit_Notice
     (Found : out Boolean;
      Msg   : out CuBit.Messages.Message);

   procedure Stop;
end Desktop_Procmgr_Worker;
