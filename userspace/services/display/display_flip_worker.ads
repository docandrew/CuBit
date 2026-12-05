------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Offloads synchronous GPU Present calls from display.svc's main thread so
--  hardware-cursor moves (Move_Request) are never blocked behind 60 Hz vblank
--  flip latches.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Messages; use CuBit.Messages;

package Display_Flip_Worker is
   procedure Start
     (Self_Process : CuBit.Handles.Process;
      GPU_Endpoint : CuBit.Handles.Endpoint;
      Urgency      : CuBit.Handles.Scheduling := CuBit.Handles.No_Scheduling);

   function Ready return Boolean;
   function Busy return Boolean;
   function Completed return Boolean;

   procedure Submit (Request : Message; Deadline_Ms : Unsigned_64);

   procedure Take (Tag : out MessageTag; Reply : out Message);

   procedure Wait_Done (Timeout_Ms : Unsigned_64 := 0);

   procedure Stop;
end Display_Flip_Worker;
