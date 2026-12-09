with Compositor_Damage;
with Compositor_Text;
with Compositor_Backend_Selection;
with Desktop_Backdrop_Style;
with System;
with Compositor_Formats;
with Desktop_Composition;
with CuBit.Display_Geometry;
with Compositor_Pool;
-- CPU renderer for the native output pass. Only text is drawn here, through
-- the retained software glyph cache; every other operation reports Drawn =
-- False so Desktop's CPU fill, row-copy, sampling and shadow loops render it.
-- The legacy build uses it alone; the Vulkan build selects it whenever GPU
-- rendering is not selected (Mesa softpipe costs about 5x more per pixel).
generic
   type Recovery_Result is (<>);
   Recovery_Unsafe : Recovery_Result;
   type Output_Start is (<>);
   Started, Start_Unsafe : Output_Start;
   type Render_Completion is (<>);
   Complete, Unsafe : Render_Completion;
   type Source_Release is (<>);
   Source_Retired, Source_Unsafe : Source_Release;
   type Target_Release is (<>);
   Targets_Retired, Targets_Unsafe : Target_Release;
package Desktop_CPU_Software_Renderer with SPARK_Mode, Abstract_State => State, Initializes => State is
   pragma Unreferenced (Source_Unsafe, Targets_Unsafe);
   procedure Configure_Renderer
     (Evidence : Compositor_Backend_Selection.Readiness;
      Policy : Compositor_Backend_Selection.Composition; Accepted : out Boolean)
     with Global => (In_Out => State);
   procedure Recover_Renderer (Key : Compositor_Backend_Selection.Recovery_Key;
      Writer_Retired, Repaint_Queued : Boolean; Result : out Recovery_Result)
     with Global => null;
   function Selected return Boolean with Global => null;
   -- Deferred GPU output owns command capture and readback. This flag routes
   -- drawing through the renderer; Begin_Output returns required repaint regions.
   function Full_Output return Boolean with Global => null;
   function Software_Text return Boolean with Global => (Input => State);
   -- Selected renderers receive Begin before any native-output drawing or
   -- damage consumption. Deferred must retain no new scope/readers and lets
   -- Desktop keep fresh input/damage pending. Started binds this output until
   -- Complete_Output finishes it; subsequent Pending observations only poll.
   -- Repaint contains new scene changes on entry. On Started it contains the
   -- selected renderer target repair; do not requeue repair as new damage.
   -- CPU/softpipe start synchronously. Buffer mapping authority remains with
   -- the existing output owner; this hook grants no GPU import/scanout rights.
   procedure Begin_Output
     (Target : Compositor_Formats.Image; Target_Bytes : Compositor_Formats.Byte_Count;
      Writer : Compositor_Pool.Ticket; Screen : CuBit.Display_Geometry.Output;
      Secondary : Boolean; Result : out Output_Start;
      Repaint : in out Compositor_Damage.State;
      Writer_Repair : Compositor_Damage.State)
     with Global => (In_Out => State),
       Post => Compositor_Damage.Valid (Repaint) = Compositor_Damage.Valid (Repaint'Old);

   -- Completes or cancels the complete batch before return. Repaint means a
   -- known-quiescent failure may have modified the target: replay its scene
   -- before publication. Must_Restart prohibits ordinary reuse/retirement.
   -- Synchronous fill of an already clipped physical-output rectangle.
   -- Preserves all packed BGRA bytes; known-quiescent failure permits CPU fill.
   procedure Draw_Fill
     (Target : Compositor_Formats.Image; Target_Bytes : Compositor_Formats.Byte_Count;
      Area : CuBit.Display_Geometry.Physical_Rectangle; Color : Compositor_Formats.Word;
      Secondary : Boolean; Drawn, Must_Restart : out Boolean)
     with Global => (Proof_In => State);
   -- Capture checker strips as bounded scene work, not one layer per pixel.
   procedure Draw_Backdrop
     (Target : Compositor_Formats.Image; Target_Bytes : Compositor_Formats.Byte_Count;
      Damage : CuBit.Display_Geometry.Physical_Rectangle;
      Style : Desktop_Backdrop_Style.Backdrop; Secondary : Boolean;
      Drawn, Must_Restart : out Boolean)
     with Global => (Proof_In => State);
   procedure Draw_Preview
     (Target : Compositor_Formats.Image; Target_Bytes : Compositor_Formats.Byte_Count;
      Bounds : CuBit.Display_Geometry.Logical_Rectangle;
      Damage : CuBit.Display_Geometry.Physical_Rectangle;
      Style : Desktop_Backdrop_Style.Backdrop; Secondary : Boolean;
      Drawn, Must_Restart : out Boolean)
     with Global => null;
   procedure Draw_Shadow
     (Target : Compositor_Formats.Image; Target_Bytes : Compositor_Formats.Byte_Count;
      Window : CuBit.Display_Geometry.Logical_Rectangle;
      Damage : CuBit.Display_Geometry.Physical_Rectangle;
      Color : Compositor_Formats.Word; Secondary : Boolean;
      Drawn, Must_Restart : out Boolean)
     with Global => (Proof_In => State);
   --  Rasterize Face's glyph Code at Scale into the glyph cache if it is not
   --  there (idle warming); Resident: it is there now.
   procedure Prepare_Text
     (Face : Compositor_Text.L.Face_Index; Code : Compositor_Text.L.Code_Point;
      Scale : CuBit.Display_Geometry.UI_Scale; Resident : out Boolean)
     with Global => (In_Out => State);
   procedure Draw_Text
     (Target : Compositor_Formats.Image; Target_Bytes : Compositor_Formats.Byte_Count;
      Screen : CuBit.Display_Geometry.Output; Items : Compositor_Text.Glyphs;
      Length : Compositor_Text.Count; Damage : CuBit.Display_Geometry.Physical_Rectangle;
      Tint : Compositor_Formats.Word; Face : Compositor_Text.L.Face_Index; Secondary : Boolean;
      Drawn, Repaint, Must_Restart : out Boolean)
     with Global => (In_Out => State);
   procedure Draw_Client
     (Target, Source : Compositor_Formats.Image;
      Target_Bytes, Source_Bytes : Compositor_Formats.Byte_Count;
      Plan : Desktop_Composition.Blit_Plan; Drag_Target : Boolean;
      Drawn, Must_Restart : out Boolean)
     with Global => (Proof_In => State);
   -- Client surface pixels; Desktop's CPU row copy/sampling draws them.
   procedure Draw_Output
     (Target, Source : Compositor_Formats.Image;
      Target_Bytes, Source_Bytes : Compositor_Formats.Byte_Count;
      Screen : CuBit.Display_Geometry.Output;
      Surface : CuBit.Display_Geometry.Logical_Rectangle;
      Damage : CuBit.Display_Geometry.Physical_Rectangle;
      Secondary : Boolean; Drawn, Must_Restart : out Boolean)
     with Global => (Proof_In => State);
   -- Finish the output's drawing scope (Poll=False), then observe it only
   -- (Poll=True). Pending retains all source/target/descriptor leases and
   -- prohibits further writes to this target. Complete means every renderer
   -- reader/writer retired, not display retirement. Unsafe prohibits reuse.
   -- Retry confirms renderer quiescence but no publishable frame: restore
   -- captured damage and repaint the failed writer before any later reuse.
   -- CPU/softpipe complete synchronously. A deferred backend must be Selected
   -- and retain all captured source leases until completion; per-draw fallback
   -- is forbidden after it has queued any work. Calls must not wait for GPU.
   procedure Complete_Output
     (Target : System.Address; Writer : Compositor_Pool.Ticket;
      Secondary, Poll : Boolean; Result : out Render_Completion)
     with Global => (Input => State);
   -- Busy retains every source reference and may be polled without waiting.
   -- Retired permits grant return; Unsafe forbids return or slot reuse.
   procedure Forget_Source (Pixels : System.Address; Result : out Source_Release)
     with Global => (Proof_In => State);
   -- Retire/cancel all accepted work and drop target imports without new work.
   -- Busy retains every target; only Retired permits Display/grant teardown.
   procedure Forget_Targets (Result : out Target_Release)
     with Global => (Proof_In => State);
end Desktop_CPU_Software_Renderer;
