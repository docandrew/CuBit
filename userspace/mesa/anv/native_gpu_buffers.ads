with Interfaces; use Interfaces;
with Native_GPU_Calls;
package Native_GPU_Buffers is
   -- Own-account snapshot through the same pinned, serialized session endpoint.
   -- 0 success,1 denied,2 bad request,3 unavailable,4 invalid transport/reply.
   -- Distinct nonnull outputs clear on failure; unknown is NOT zero usage.
   -- Charged includes retained backing; NOT residency or retirement authority.
   function Query_Accounting
     (Endpoint : Native_GPU_Calls.C_Endpoint; Limit, Charged : access Unsigned_64)
      return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_query_accounting";
   -- Owned WB RAM contract:0 unavailable/invalid,1 explicit maintenance,
   -- 2 coherent. Discovery only; same stable endpoint as allocation.
   function Memory_Contract (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_memory_contract";
   -- Active-session health observation:0 ready,1 denied,2 malformed,
   -- 3 unavailable,4 invalid transport. Not a submission authorization lease.
   function Session_Status (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_session_status";
   -- Read-only query after admission close:0 quiescent,1 denied,2 malformed,
   -- 3 unavailable/uncertain,4 still retiring,5 invalid transport/reply.
   -- May poll with the SAME retained capability; never reissue Close as a
   -- poll. Quiescence does not reclaim backing, context IDs or capability handles.
   function Poll_Session_Retirement (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_poll_session_retirement";
   -- Close only the session selected by this stable capability. Returned tag
   -- is diagnostic identity, NOT authority or completed GPU/grant retirement.
   -- Output clears on failure. One attempt; uncertainty must not be replayed.
   function Close_Session (Endpoint : Native_GPU_Calls.C_Endpoint; Retired_Tag : access Unsigned_64)
      return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_close_session";
   -- Pending live VM bind/unbind transport (driver dispatch not enabled yet).
   -- Remove=0 binds,1 unbinds; generation0 is the initial prepared VM.
   -- Success requires an exact successor after completed publication,
   -- invalidation and resume, NOT merely candidate preparation. Output clears
   -- on failure. Same status codes as Create; never replay uncertain updates.
   -- Plus Update_Capacity: refused before any change (the driver's table
   -- ceiling, the session's byte budget or allocation records). The VM and
   -- its generation are unchanged and the session stays usable; only this
   -- binding failed (BUG-001). A bind may be retried after freeing memory.
   Update_Capacity : constant := 5;
   function Update_Binding
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; GPU, Offset, Bytes : Unsigned_64;
      Remove, Previous : Unsigned_32; Generation : access Unsigned_32)
      return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_update_binding";
   -- Register and initialize the prepared context, once per session.
   -- Success means driver setup completed and scheduling disable acknowledged,
   -- NOT permission to submit application batches. Same uncertainty rules as Create.
   function Register_Context (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_register_context";
   -- One-shot seal/materialize/publish of the session's bound context VM.
   -- NOT GuC registration, scheduling, submission or a GPU completion fence.
   -- Same status codes as Create. Any uncertain result requires session
   -- retirement, never replay; no further offline binds after success.
   function Prepare_Context (Endpoint : Native_GPU_Calls.C_Endpoint) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_prepare_context";
   -- Offline GPU binding of a whole-page BO slice. Same codes as Create. No live
   -- remapping, publication or execution; uncertain replies require retirement
   -- of the session rather than replay. Caller pins endpoint/BO lifetimes.
   function Bind_GPU
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; GPU, Offset, Bytes : Unsigned_64)
      return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_bind_buffer";
   -- Unbind only an unpublished VM slice. Does not free backing or alter a
   -- sealed/live image; same status and no-replay rules as Bind_GPU.
   function Unbind_GPU
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; GPU, Offset, Bytes : Unsigned_64)
      return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_unbind_buffer";
   -- Caller keeps the render endpoint open and serializes BO lifetime changes.
   -- 0=success, 1..3=service denial/bad request/unavailable, 4=invalid transport
   -- or reply. Failed/uncertain create can leave a retained server allocation;
   -- it must not be blindly retried. Session retirement invalidates names,
   -- but the initial driver does not yet reclaim that backing.
   function Create
     (Endpoint : Native_GPU_Calls.C_Endpoint; Bytes : Unsigned_64; Handle : access Unsigned_32) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_create_buffer";
   function Close (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_close_buffer";
   -- Close retires a name, not CPU mappings, GPU work or physical backing.
   -- Mapping protocol: 0 success, 1..3 service errors, 4 retirement pending,
   -- 5 local/transport/protocol error (unlike create/close's local error4).
   -- Outputs clear on failure. This requests a grant, not a CPU address;
   -- acquire it separately with the memory FFI. Never blindly retry Map.
   function Map
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; Offset, Bytes : Unsigned_64;
      Writable : Unsigned_32; Mapping : access Unsigned_32;
      Reference : access Unsigned_64) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_map_buffer";
   -- Presentation requests a read-only, terminal-forwardable grant of an app
   -- BO. Acquire then derive to Desktop; no GPU completion is implied. Same
   -- status codes and uncertainty rules as Map; never blindly retry.
   function Map_Presentation
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32; Offset, Bytes : Unsigned_64;
      Mapping : access Unsigned_32; Reference : access Unsigned_64)
      return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_map_presentation";
   -- Return any CPU acquisition before retiring its grant. Pending is polled
   -- by repeating Retire_Map, never by repeating Map. No GPU fence implied.
   function Retire_Map
     (Endpoint : Native_GPU_Calls.C_Endpoint; Mapping : Unsigned_32) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_retire_mapping";
   function Import_Scanout
     (Endpoint : Native_GPU_Calls.C_Endpoint; Slot : Unsigned_32;
      Secret_Lo, Secret_Hi : Unsigned_64;
      Handle : access Unsigned_32; Bytes : access Unsigned_64) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_import_scanout";

   --  Cross-session zero-copy Vulkan client surface sharing (0x0A34..0x0A36):
   --  Exporter mints a 128-bit capability token; importer (desktop.svc) creates
   --  a read-only GPUVM alias BO referencing the exact same backing pages.
   function Export_Surface
     (Endpoint : Native_GPU_Calls.C_Endpoint; Handle : Unsigned_32;
      Width, Height : Unsigned_16; Pitch_Bytes : Unsigned_32;
      Format_Code : Unsigned_16; Tiling : Unsigned_8;
      Export_ID : access Unsigned_32;
      Token_Lo, Token_Hi : access Unsigned_64) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_radeon_export_surface";

   function Import_Surface
     (Endpoint : Native_GPU_Calls.C_Endpoint; Export_ID : Unsigned_32;
      Token_Lo, Token_Hi : Unsigned_64;
      Handle : access Unsigned_32; Bytes, Meta : access Unsigned_64) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_radeon_import_surface";

   function Release_Export
     (Endpoint : Native_GPU_Calls.C_Endpoint; Export_ID : Unsigned_32) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_radeon_release_export";
end Native_GPU_Buffers;
