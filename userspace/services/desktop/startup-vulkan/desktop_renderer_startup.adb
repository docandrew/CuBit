with Vulkan_Device_Pipeline_FFI;
with Vulkan_Device_Owner;
with CuBit.Handles;
with Desktop_Endpoints;
with Desktop_Scanout_Token;
with Desktop_Breadcrumbs;
package body Desktop_Renderer_Startup with SPARK_Mode,
  Refined_State => (Observed => (Admission, Device_Created, Zero_Copy_Ready, Mode_Width, Mode_Height, Composing)) is
   use Interfaces;
   --  The longest one GPU-service reply may take before Desktop gives up the
   --  GPU path for software (IPC-004). A legitimate operation is far below it;
   --  one that is not is itself a fault worth reporting.
   GPU_Call_Timeout_Ms : constant := 5_000;
   package GPU renames Desktop_Vulkan_Startup;
   procedure debugPrint (Text : String) renames Desktop_Logs.Write;
   -- Shared staging for batched source uploads (GPU-004): one transfer
   -- submission carries every stale image that fits, so a full-screen
   -- window (1920x1080 BGRA, about 8 MiB) still goes in one chunk.
   Upload_Staging_Bytes : constant := 8 * 1024 * 1024;
   -- What Run observed, for Report on the main thread.
   type Slot_Admission is (Admitted, Empty_Slot, Unknown_Slot);
   Admission : Slot_Admission := Unknown_Slot;
   Device_Created : Boolean := False;
   Zero_Copy_Ready : Boolean := False;
   -- The mode Run was asked for (its frame and GPU budget derive from it).
   Mode_Width, Mode_Height : Unsigned_64 := 0;
   -- The composition policy Run was asked for.
   Composing : Compositor_Backend_Selection.Composition :=
     Compositor_Backend_Selection.CPU_Composition;
   procedure Run
     (Configuration : Boolean; Policy : Compositor_Backend_Selection.Composition;
      Width, Height : Unsigned_64;
      Epoch : Compositor_Pool.ID;
      Evidence : out Compositor_Backend_Selection.Readiness;
      Diagnostic : out Pipeline_Diagnostic) is
      use type Vulkan_Device_Owner.Phase;
      package Step renames Desktop_Startup_Progress;
      Render : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Bytes : Natural;
   begin
      Evidence := (others => False);
      Diagnostic := (others => <>);
      Admission := Unknown_Slot;
      Zero_Copy_Ready := False;
      Mode_Width := Width;
      Mode_Height := Height;
      Composing := Policy;
      Desktop_GPU_Calls.Bound (GPU_Call_Timeout_Ms);
      --  procmgr installs the render entry only for an admitted session.
      Evidence.Admitted := CuBit.Handles.Valid (Desktop_Endpoints.Render);
      if Evidence.Admitted then Render := Desktop_Endpoints.Render; Admission := Admitted;
      else Admission := Empty_Slot;
      end if;
      Step.Enter (Desktop_Breadcrumbs.Init_Before);
      GPU.Initialize (Render);
      Step.Enter (Desktop_Breadcrumbs.Init_After);
      Device_Created := GPU.Current = Vulkan_Device_Owner.Ready;
      Evidence.Device := Device_Created;
      if Evidence.Device then Step.Enter (Desktop_Breadcrumbs.Health_Before);
      GPU.Check_Health (Evidence.Device);
      Step.Enter (Desktop_Breadcrumbs.Health_After); end if;
      Bytes := Desktop_Startup_Layout.Required_Bytes (Width, Height);
      Evidence.Configuration := Configuration and then Epoch /= 0 and then Bytes /= 0;
      -- CPU composition needs none of the GPU composition resources.
      if Evidence.Device and then Evidence.Configuration and then
        Policy = Compositor_Backend_Selection.GPU_Composition
      then
         Step.Enter (Desktop_Breadcrumbs.Targets_Before);
         declare
            Sec_Lo : constant Unsigned_64 := Desktop_Scanout_Token.Secret_Lo;
            Sec_Hi : constant Unsigned_64 := Desktop_Scanout_Token.Secret_Hi;
            Pitch  : constant Unsigned_32 := Desktop_Scanout_Token.Pitch;
            Budget : constant Natural := Desktop_Startup_Layout.GPU_Budget_Bytes (Width, Height);
         begin
            if (Sec_Lo /= 0 or else Sec_Hi /= 0) and then Pitch >= Unsigned_32 (Width) * 4 then
               GPU.Configure_Scanout_Targets
                 (Unsigned_32 (Width), Unsigned_32 (Height), Pitch, Sec_Lo, Sec_Hi,
                  Epoch, Budget, Evidence.Targets);
            end if;
            if not Evidence.Targets then
               GPU.Configure_Targets (Unsigned_32 (Width), Unsigned_32 (Height),
                 Epoch, Budget, Evidence.Targets);
            end if;
         end;
         Zero_Copy_Ready := Evidence.Targets and then GPU.Zero_Copy_Scanout;
         Step.Enter (Desktop_Breadcrumbs.Targets_After);
         if Evidence.Targets then Step.Enter (Desktop_Breadcrumbs.Pipeline_Before);
      GPU.Prepare_Pipeline (Evidence.Pipeline);
      if not Evidence.Pipeline then
         declare
            Stage, Index : Unsigned_32;
            Result : Integer_32;
            Valid : Boolean;
         begin
            Vulkan_Device_Pipeline_FFI.Last_Failure (Stage, Index, Result, Valid);
            if Valid then
               Diagnostic.Stage := Stage;
               Diagnostic.Index := Index;
               Diagnostic.Result := Result;
               Diagnostic.Valid := True;
            end if;
         end;
      end if;
      Step.Enter (Desktop_Breadcrumbs.Pipeline_After); end if;
         if Evidence.Pipeline then
            Step.Enter (Desktop_Breadcrumbs.Upload_Before);
      GPU.Configure_Upload (Natural'Max (Upload_Staging_Bytes, Bytes), Evidence.Upload);
      Step.Enter (Desktop_Breadcrumbs.Upload_After);
            -- Upload storage is required for this backend. Once it is denied,
            -- readback cannot make the renderer usable; retain failure evidence
            -- and avoid another allocation before software recovery.
            if Evidence.Upload then
               Step.Enter (Desktop_Breadcrumbs.Readback_Before);
               if Zero_Copy_Ready then
                  -- Zero-copy VRAM scanout renders directly into the display
                  -- flip slots; no 32 MiB readback staging buffer is needed.
                  Evidence.Readback := True;
               else
                  GPU.Configure_Readback (Bytes, Evidence.Readback);
               end if;
               Step.Enter (Desktop_Breadcrumbs.Readback_After);
            end if;
         end if;
      end if;
   end Run;

   procedure Report
     (Evidence : Compositor_Backend_Selection.Readiness;
      Diagnostic : Pipeline_Diagnostic) is
   begin
      case Admission is
         when Empty_Slot =>
            debugPrint ("DESKTOP-OPTIONAL-RENDER: PASS empty slot" & ASCII.LF);
         when Unknown_Slot =>
            debugPrint ("desktop: render slot invalid; software selected" & ASCII.LF);
         when Admitted => null;
      end case;
      if Evidence.Targets and then not Evidence.Pipeline then
         if Diagnostic.Valid then
            debugPrint ("DESKTOP-VULKAN: pipeline failure stage=" &
              Diagnostic.Stage'Image & " index=" & Diagnostic.Index'Image &
              " vk=" & Diagnostic.Result'Image & ASCII.LF);
         else
            debugPrint ("DESKTOP-VULKAN: pipeline failure diagnostic unavailable" & ASCII.LF);
         end if;
      end if;
      -- A mode past the representational ceilings is a named refusal.
      if Mode_Width /= 0 and then Mode_Height /= 0 and then
        not Desktop_Startup_Layout.Supported (Mode_Width, Mode_Height)
      then
         debugPrint ("DESKTOP-VULKAN: CAPACITY desktop-gpu-budget mode=" &
           Mode_Width'Image & "x" & Mode_Height'Image & " limit=" &
           Desktop_Startup_Layout.Capacity_Limit'Image & " demand=" &
           Desktop_Startup_Layout.GPU_Budget_Demand (Mode_Width, Mode_Height)'Image &
           (if Mode_Width > Desktop_Startup_Layout.Maximum_Edge or else
               Mode_Height > Desktop_Startup_Layout.Maximum_Edge
            then " edge-limit=" & Desktop_Startup_Layout.Maximum_Edge'Image else "") &
           ASCII.LF);
      end if;
      -- Report the first unmet gate, not an inferred allocation/quota cause.
      -- Under CPU composition the session is the only gate: admission,
      -- device and health.
      if Composing = Compositor_Backend_Selection.CPU_Composition then
         if not Evidence.Admitted then
            debugPrint ("DESKTOP-VULKAN: setup unavailable stage=admission" & ASCII.LF);
         elsif not Device_Created then
            debugPrint ("DESKTOP-VULKAN: setup unavailable stage=device" & ASCII.LF);
         elsif not Evidence.Device then
            debugPrint ("DESKTOP-VULKAN: setup unavailable stage=health" & ASCII.LF);
         else
            debugPrint ("DESKTOP-VULKAN: GPU session ready; UI composed on the CPU" & ASCII.LF);
         end if;
      elsif not Evidence.Admitted then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=admission" & ASCII.LF);
      elsif not Device_Created then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=device" & ASCII.LF);
      elsif not Evidence.Device then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=health" & ASCII.LF);
      elsif not Evidence.Configuration then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=configuration" & ASCII.LF);
      elsif not Evidence.Targets then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=targets" & ASCII.LF);
      elsif not Evidence.Pipeline then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=pipeline" & ASCII.LF);
      elsif not Evidence.Upload then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=upload" & ASCII.LF);
      elsif not Evidence.Readback then
         debugPrint ("DESKTOP-VULKAN: setup unavailable stage=readback" & ASCII.LF);
      elsif Zero_Copy_Ready then
         debugPrint ("DESKTOP-VULKAN: zero-copy VRAM scanout ACTIVE (readback=0B, sdma_copy=0B)" & ASCII.LF);
      else
         debugPrint ("DESKTOP-VULKAN: zero-copy VRAM scanout inactive (using readback staging; token_pitch=" &
           Desktop_Scanout_Token.Pitch'Image & ")" & ASCII.LF);
      end if;
      Report_Timeouts;
   end Report;

   procedure Report_Timeouts is
      Timeouts, Label : Unsigned_32;
   begin
      Desktop_GPU_Calls.Read (Timeouts, Label);
      if Timeouts /= 0 then
         debugPrint ("DESKTOP-VULKAN: GPU service call timed out count=" &
           Timeouts'Image & " label=" & Label'Image & ASCII.LF);
      end if;
   end Report_Timeouts;

   procedure Initialize
     (Configuration : Boolean; Policy : Compositor_Backend_Selection.Composition;
      Width, Height : Unsigned_64;
      Epoch : Compositor_Pool.ID;
      Evidence : out Compositor_Backend_Selection.Readiness;
      Diagnostic : out Pipeline_Diagnostic) is
   begin
      Run (Configuration, Policy, Width, Height, Epoch, Evidence, Diagnostic);
      Report (Evidence, Diagnostic);
   end Initialize;
   procedure Stop is
   begin
      GPU.Stop;
   end Stop;
end Desktop_Renderer_Startup;
