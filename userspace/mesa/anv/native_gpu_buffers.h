#pragma once
#include <stdint.h>
#include "cubit_handles.h"
/* Own-account snapshot using the same pinned, serialized session endpoint.
 * 0 success,1 denied,2 bad request,3 unavailable,4 invalid transport/reply.
 * Distinct nonnull outputs required; writable outputs clear on failure.
 * Only status0 makes the values valid; unavailable is NOT zero usage.
 * Charged includes retained backing, not residency or permission to reuse.
 * Synchronous service query, not an out-of-band health check or quota setter. */
uint32_t cubit_intel_query_accounting(cubit_endpoint endpoint, uint64_t *limit,
                                    uint64_t *charged);
/* Same pinned endpoint as allocation:0 unavailable/invalid,1 owned WB with
 * explicit maintenance,2 owned coherent WB. No aperture/import guarantee. */
uint32_t cubit_intel_memory_contract(cubit_endpoint endpoint);
/* Active-session observation:0 ready,1 denied,2 malformed,3 unavailable,
 * 4 invalid transport. Read-only; success is not an ownership lease. */
uint32_t cubit_intel_session_status(cubit_endpoint endpoint);
/* Poll the SAME stable capability after close: 0 quiescent,1 denied,2 bad
 * request,3 unavailable/uncertain,4 pending,5 invalid transport/reply.
 * Read-only; never repeat close to poll. No backing/ID/cap-endpoint reuse implied. */
uint32_t cubit_intel_poll_session_retirement(cubit_endpoint endpoint);
/* One-shot admission close of this capability's own session. Output clears
 * on failure; nonzero returned tag is opaque identity, not authority.
 * NOT GPU disable/grant drain/backing release or permission to reuse endpoint.
 * Same statuses as create below. Never replay an uncertain close. */
uint32_t cubit_intel_close_session(cubit_endpoint endpoint, uint64_t *retired_tag);
/* Slot is an authorized, stable render-session endpoint. No PID/address input.
 * 0 success; 1 denied; 2 bad request; 3 unavailable; 4 invalid transport/reply.
 * Create clears *handle on failure. An uncertain create must not be retried
 * blindly: server-side backing can remain retained. Session retirement
 * invalidates names; it does not yet reclaim backing in the initial driver.
 * These calls do not advertise a usable Vulkan device by themselves. */
uint32_t cubit_intel_create_buffer(cubit_endpoint endpoint, uint64_t bytes, uint32_t *handle);
/* Retire a BO name, NOT GPU completion, unmapping or backing reclamation. */
uint32_t cubit_intel_close_buffer(cubit_endpoint endpoint, uint32_t handle);
/* One-shot context VM seal/materialize/publication after offline binds.
 * No registration, execution or fence implied; same status codes as create.
 * Retire the session on uncertain replies; never replay preparation. */
uint32_t cubit_intel_prepare_context(cubit_endpoint endpoint);
/* One-shot registration and driver-owned setup execution after preparation.
 * Success means setup completed and scheduling disable acknowledged;
 * no application batch is executed and this does not authorize submission.
 * Same codes as create. Retire on uncertainty; never automatically retry. */
uint32_t cubit_intel_register_context(cubit_endpoint endpoint);
/* Bind a whole-page BO slice into the session's unsealed GPU VM. No live
 * remap or execution. Same codes as create; status4 may mean binding occurred,
 * so retire the session instead of blindly retrying or recycling backing. */
uint32_t cubit_intel_bind_buffer(cubit_endpoint endpoint, uint32_t handle,
   uint64_t gpu_address, uint64_t bo_offset, uint64_t bytes);
/* Remove an exact owned slice from an unpublished VM. Sealed VMs reject this;
 * use update_binding for live changes. No backing release, same status codes. */
uint32_t cubit_intel_unbind_buffer(cubit_endpoint endpoint, uint32_t handle,
   uint64_t gpu_address, uint64_t bo_offset, uint64_t bytes);
/* Live VM update. remove=0 bind,1 unbind; previous=0 for the initial VM.
 * Caller serializes the session and retains both generations. Success checks
 * the exact successor after hardware completion, not just preparation;
 * *generation clears on failure. Same codes as create, plus
 * CUBIT_INTEL_UPDATE_CAPACITY: refused before any change (the driver's table
 * ceiling, the session's byte budget or allocation records); the VM and its
 * generation are unchanged, the session stays usable and only this binding
 * failed. Retire on uncertain replies (1-4), never replay them. */
#define CUBIT_INTEL_UPDATE_CAPACITY 5u
uint32_t cubit_intel_update_binding(cubit_endpoint endpoint, uint32_t handle,
   uint64_t gpu_address, uint64_t bo_offset, uint64_t bytes,
   uint32_t remove, uint32_t previous, uint32_t *generation);
/* Map requests a grant only; acquire a CPU mapping separately. Outputs clear
 * on failure. Writable must be 0/1; ranges are whole 4KiB pages. Never blindly
 * retry an uncertain map. Mapping calls use 5 for local/protocol failure;
 * retire additionally returns 4 while grant revocation is pending.
 * Return the CPU acquisition before retiring; neither is a GPU fence. */
uint32_t cubit_intel_map_buffer(cubit_endpoint endpoint, uint32_t handle,
   uint64_t offset, uint64_t bytes, uint32_t writable,
   uint32_t *mapping, uint64_t *reference);
uint32_t cubit_intel_retire_mapping(cubit_endpoint endpoint, uint32_t mapping);
/* Explicit read-only forwarding grant for presentation. Acquire then derive
 * to Desktop. Neither publication nor GPU completion is implied. Same mapping
 * statuses and no-retry rule. Ordinary map_buffer never enables forwarding. */
uint32_t cubit_intel_map_presentation(cubit_endpoint endpoint, uint32_t handle,
   uint64_t offset, uint64_t bytes, uint32_t *mapping, uint64_t *reference);
/* Import a pre-reserved DCN/display scanout VRAM slot (0..2) into the active
 * compositor render session using the 128-bit scanout token issued by display.
 * 0 success; 1 denied; 2 bad request; 3 unavailable; 4 invalid transport/reply. */
uint32_t cubit_intel_import_scanout(cubit_endpoint endpoint, uint32_t slot,
   uint64_t secret_lo, uint64_t secret_hi, uint32_t *handle, uint64_t *bytes);
/* Cross-session zero-copy Vulkan client surface sharing (0x0A34..0x0A36).
 * Export mints a 128-bit capability token; Import creates a read-only GPUVM
 * alias BO in the compositor session referencing the same physical pages. */
uint32_t cubit_radeon_export_surface(cubit_endpoint endpoint, uint32_t handle,
   uint16_t width, uint16_t height, uint32_t pitch_bytes,
   uint16_t format_code, uint8_t tiling, uint32_t *export_id,
   uint64_t *token_lo, uint64_t *token_hi);
uint32_t cubit_radeon_import_surface(cubit_endpoint endpoint, uint32_t export_id,
   uint64_t token_lo, uint64_t token_hi, uint32_t *handle,
   uint64_t *bytes, uint64_t *meta);
uint32_t cubit_radeon_release_export(cubit_endpoint endpoint, uint32_t export_id);
