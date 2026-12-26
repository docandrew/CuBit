------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared lifecycle defaults, policy enums, and wake helpers used by
--  CuBit.Foundation.Service, CuBit.Foundation.Driver, CuBit.Foundation.App,
--  and specialized driver generics.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Control_Events;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Foundation.Runtime;

package CuBit.Foundation.Lifecycle is

   subtype Process_ID is CuBit.Messages.Process_ID;
   subtype Message    is CuBit.Messages.Message;

   --  Driver devmgr readiness reporting policy (SPEC §2.2).
   type Readiness_Mode is
     (Immediate_Zero_Word,
      Custom_Report,
      Deferred_From_Loop,
      No_Ready_Endpoint);

   --  Driver behavior when hardware probe / configure reports Present = False.
   type Missing_Device_Policy is
     (Exit_On_Missing,
      Serve_Faulted_State,
      Wait_Retained);

   --  Driver two-phase devmgr configure handshake policy.
   type Configure_Policy is
     (No_Configure_Handshake,
      Wait_Configure_IPC);

   procedure Default_Init (OK : out Boolean);

   procedure No_Tick (Now : Milliseconds; Done : in out Boolean) is null;

   procedure No_Driver_Tick
     (Now      : Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean);

   procedure No_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is null;

   procedure No_Raw_Report
     (Report : Message;
      Done   : in out Boolean) is null;

   procedure No_IRQ_Work
     (Bits : Unsigned_64;
      Done : in out Boolean) is null;

   function Always_Poll return Boolean;

   function Always_False return Boolean;

   procedure Allow_Sleep (Sleep_Allowed : out Boolean);

   procedure No_Pending_Work (Work_Pending : out Boolean);

   procedure No_Readiness (Ready : Boolean) is null;

   function Forever_Deadline (Now : Milliseconds) return Milliseconds;

   function No_Handoff
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean) return Boolean;

   procedure No_Other_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean;
      Handled : out Boolean);

   procedure No_Configure
     (Has_Config            : Boolean;
      From                  : Process_ID;
      Request               : Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean);

   procedure Refuse_Unexpected_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean);

   procedure No_Deferred_Work (Done : in out Boolean) is null;

   procedure No_Poll_While_Busy
     (Found_Work  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean);

   procedure No_Before_Sleep
     (Skip_Sleep  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean);

   --  Wake the main loop from a background/pump thread (requires
   --  Enable_Main_Wake => True on the Service, Driver, or App instantiation).
   procedure Wake_Main renames CuBit.Foundation.Runtime.Wake_Main;

end CuBit.Foundation.Lifecycle;
