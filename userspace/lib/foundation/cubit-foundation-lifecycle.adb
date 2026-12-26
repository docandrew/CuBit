------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.Lifecycle is

   package RT renames CuBit.Foundation.Runtime;

   procedure Default_Init (OK : out Boolean) is
   begin
      OK := True;
   end Default_Init;

   procedure No_Driver_Tick
     (Now      : Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      Did_Work := False;
   end No_Driver_Tick;

   function Always_Poll return Boolean is
   begin
      return True;
   end Always_Poll;

   function Always_False return Boolean is
   begin
      return False;
   end Always_False;

   procedure Allow_Sleep (Sleep_Allowed : out Boolean) is
   begin
      Sleep_Allowed := True;
   end Allow_Sleep;

   procedure No_Pending_Work (Work_Pending : out Boolean) is
   begin
      Work_Pending := False;
   end No_Pending_Work;

   function Forever_Deadline (Now : Milliseconds) return Milliseconds is
      pragma Unreferenced (Now);
   begin
      return RT.Wait_Forever_Ms;
   end Forever_Deadline;

   function No_Handoff
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean) return Boolean
   is
      pragma Unreferenced (From, Request, Done);
   begin
      return False;
   end No_Handoff;

   procedure No_Other_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean;
      Handled : out Boolean)
   is
      pragma Unreferenced (From, Request, Done);
   begin
      Handled := False;
   end No_Other_Request;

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
      Bind_IRQ_Before_Reply : out Boolean)
   is
      pragma Unreferenced (Has_Config, From, Request);
   begin
      Config_OK             := True;
      IRQ                   := CuBit.Handles.No_Interrupt;
      IRQ_Count             := 1;
      Bind_IRQ_To_Thread    := True;
      Send_Reply            := False;
      Reply_Label           := 16#F000#;
      Bind_IRQ_Before_Reply := False;
   end No_Configure;

   procedure Refuse_Unexpected_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Request, Done);
   begin
      RT.Reply_Message (From, Label => 16#F001#, Length => 0);
   end Refuse_Unexpected_Request;

   procedure No_Poll_While_Busy
     (Found_Work  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Found_Work  := False;
      From        := CuBit.Messages.No_Process;
      Request     := CuBit.Messages.NULL_MESSAGE;
      Got_Request := False;
   end No_Poll_While_Busy;

   procedure No_Before_Sleep
     (Skip_Sleep  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Skip_Sleep  := False;
      From        := CuBit.Messages.No_Process;
      Request     := CuBit.Messages.NULL_MESSAGE;
      Got_Request := False;
   end No_Before_Sleep;

end CuBit.Foundation.Lifecycle;
