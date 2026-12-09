------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Desktop's pointer as a display plane request (docs/display-planes.md).
--
--  The desktop owns one request, the primary pointer. When the display's
--  newest plan puts it on a hardware plane the desktop stops compositing it:
--  no overlay, no save/restore, and motion is a coalesced asynchronous Move
--  instead of a frame. Frames are tagged with the plan epoch whose cursor
--  composition they show, so display swaps plane and composite in one frame.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with System;
with CuBit.Display_Planes;

package Desktop_Pointer_Plane is
   package DPL renames CuBit.Display_Planes;

   --  After output zero's display lease: query planes, create the pointer.
   --  Without cursor planes the pointer simply stays composited.
   procedure Start;
   function Active return Boolean;
   --  Every output was released, and display dropped the request with the
   --  lease: forget it (no completion of it is awaited any more). The next
   --  Start re-creates it in the current mode with the newest shape.
   procedure Reset;

   --  The pointer's input mode follows the source that moved it last. A
   --  host-pointer plane (a virtual GPU's cursor, which the host draws as
   --  its own pointer) is eligible only while the pointer is absolute:
   --  QEMU shows it as the host pointer only for absolute input. A change
   --  re-creates the request with the new mode (and its shape) once no
   --  request is in flight; until then the old mode stays in force.
   procedure Set_Absolute (Absolute : Boolean; Sequence : in out Interfaces.Unsigned_64);
   function Absolute return Boolean;

   --  Desktop space: output Output's top-left in pointer coordinates. Unrotated
   --  outputs sharing a uniform scale Scale_Num / Scale_Den (>= 1) can show a
   --  hardware pointer (coordinates and cursor sprite are scaled into physical
   --  scanout pixels); rotated or mixed-scale setups keep it composited.
   procedure Place
     (Output    : Natural;
      X, Y      : Integer;
      Exact     : Boolean;
      Scale_Num : Positive := 1;
      Scale_Den : Positive := 1);

   --  Premultiplied ARGB, Width * 4 pitch, read during this call. Submitted
   --  asynchronously like Move (the image carries its hotspot): one shape
   --  request in flight, and a newer shape replaces one not yet sent, so the
   --  event loop never waits for display.
   procedure Set_Shape
     (Pixels : System.Address; Width, Height, Hot_X, Hot_Y : Natural;
      Sequence : in out Interfaces.Unsigned_64);

   --  Newest pointer position; sent at once or after the move in flight.
   procedure Move
     (X, Y : Integer; Sequence : in out Interfaces.Unsigned_64);
   --  Non-blocking visual-only preview move sent asynchronously by the
   --  Band-0 cursor worker while the main thread is mid-CPU-repaint.
   procedure Preview_Move (X, Y : Integer);
   --  Once per loop turn: send the newest position if a send is due (a
   --  move display.svc's queue refused is never left behind).
   procedure Retry (Sequence : in out Interfaces.Unsigned_64);
   --  Stop the asynchronous cursor worker cleanly on compositor shutdown.
   procedure Stop;

   --  The newest plan puts the pointer on a hardware plane.
   function Hardware return Boolean;
   --  Called by the pointer present, which restores and draws the pointer
   --  footprints into the frame damage: from here on frames composite the
   --  pointer exactly when Composed_Hardware is False.
   procedure Note_Composed;
   function Composed_Hardware return Boolean;
   --  Plan epoch to tag frames with (No_Epoch before any plan).
   function Frame_Epoch return DPL.Plan_Epoch;
   --  Hardware changed since the last call: the pointer area needs a frame.
   function Take_Change return Boolean;
end Desktop_Pointer_Plane;
