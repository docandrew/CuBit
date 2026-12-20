/*
 * CuBit native Venus IPC client header (exported by native_venus_ipc.ads).
 */
#ifndef NATIVE_VENUS_IPC_H
#define NATIVE_VENUS_IPC_H

#include <stdint.h>
#include "cubit_handles.h"

#ifdef __cplusplus
extern "C" {
#endif

#define CUBIT_VIRTGPU_CAPSET_VENUS          4u
#define CUBIT_VIRTGPU_BLOB_MEM_HOST3D       2u
#define CUBIT_VIRTGPU_BLOB_FLAG_MAPPABLE    1u
#define CUBIT_VIRTGPU_BLOB_FLAG_SHAREABLE   2u
#define CUBIT_VIRTGPU_BLOB_FLAG_CROSS_DEV   4u

uint32_t cubit_venus_get_capset(cubit_endpoint endpoint,
                                void *out_buf,
                                uint32_t max_bytes,
                                uint32_t *out_size,
                                uint32_t *out_max_version,
                                uint32_t *out_max_timelines);

uint32_t cubit_venus_ctx_init(cubit_endpoint endpoint,
                              uint32_t capset_id,
                              uint32_t *out_ctx_id,
                              uint32_t *out_max_timelines);

uint32_t cubit_venus_open_submit_buf(cubit_endpoint endpoint,
                                     uint64_t *out_ptr,
                                     uint64_t *out_bytes,
                                     uint64_t *out_mem_handle);

uint32_t cubit_venus_close_submit_buf(uint64_t mem_handle, uint64_t ptr);

uint32_t cubit_venus_create_blob(cubit_endpoint endpoint,
                                 uint32_t blob_mem,
                                 uint32_t blob_flags,
                                 uint64_t size,
                                 uint64_t blob_id,
                                 uint32_t *out_res_id,
                                 uint64_t *out_aligned_size);

uint32_t cubit_venus_map_blob(cubit_endpoint endpoint,
                              uint32_t res_id,
                              uint64_t aligned_size,
                              uint64_t *out_ptr,
                              uint32_t *out_map_info);

uint32_t cubit_venus_destroy_resource(cubit_endpoint endpoint,
                                      uint32_t res_id);

uint32_t cubit_venus_submit_3d(cubit_endpoint endpoint,
                               uint64_t cs_size,
                               uint32_t ring_idx,
                               uint32_t want_fence,
                               uint64_t *out_fence,
                               uint32_t *out_completed);

uint32_t cubit_venus_wait_fence(cubit_endpoint endpoint,
                                uint32_t ring_idx,
                                uint64_t fence_id,
                                uint64_t timeout_ms,
                                uint32_t *out_signaled);

#ifdef __cplusplus
}
#endif

#endif /* NATIVE_VENUS_IPC_H */
