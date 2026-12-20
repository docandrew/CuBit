/*
 * CuBit native Mesa Venus renderer backend (vn_renderer_cubit.c).
 *
 * Implements Mesa 26.2.3's `struct vn_renderer` directly on top of CuBit's
 * capability IPC to `virtio-gpu.drv` (0x0A40 .. 0x0A48), with zero Linux DRM,
 * zero libdrm, and zero file descriptors.
 */
#include "vn_renderer_cubit.h"

#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "virtio/virtio-gpu/venus_hw.h"
#include "util/os_time.h"
#include "util/sparse_array.h"
#include "util/u_math.h"

#include "vn_instance.h"
#include "vn_renderer_internal.h"
#include "native_venus_ipc.h"
#include "native_gpu_buffers.h"

#define CUBIT_VENUS_PCI_VENDOR_ID 0x1af4u
#define CUBIT_VENUS_PCI_DEVICE_ID 0x1050u

static cubit_endpoint g_cubit_venus_endpoint = CUBIT_NO_ENDPOINT;

void
vn_cubit_install_provider(cubit_endpoint endpoint)
{
   g_cubit_venus_endpoint = endpoint;
}

VkResult
vn_cubit_check_status(void)
{
   if (!cubit_endpoint_present(g_cubit_venus_endpoint))
      return VK_ERROR_DEVICE_LOST;
   return cubit_intel_session_status(g_cubit_venus_endpoint) == 0
             ? VK_SUCCESS
             : VK_ERROR_DEVICE_LOST;
}

struct cubit_shmem {
   struct vn_renderer_shmem base;
   uint64_t aligned_size;
};

struct cubit_bo {
   struct vn_renderer_bo base;
   uint64_t aligned_size;
   uint32_t blob_flags;
};

struct cubit_sync {
   struct vn_renderer_sync base;
   mtx_t mutex;
   uint64_t value;
   uint64_t fence_id;
   uint64_t pending_value;
   uint32_t ring_idx;
};

struct cubit_renderer {
   struct vn_renderer base;
   struct vn_instance *instance;
   cubit_endpoint endpoint;

   mtx_t ipc_mutex;
   uint8_t *submit_buf;
   uint64_t submit_buf_bytes;
   uint64_t submit_mem_handle;

   uint32_t ctx_id;
   uint32_t max_timeline_count;

   struct {
      uint32_t id;
      uint32_t version;
      uint32_t size;
      struct virgl_renderer_capset_venus data;
   } capset;

   struct util_sparse_array shmem_array;
   struct util_sparse_array bo_array;
   struct vn_renderer_shmem_cache shmem_cache;
};

/* --------------------------------------------------------------------------
 * Sync operations (backed directly by virtio-gpu.drv per-ring fences)
 * -------------------------------------------------------------------------- */

static bool
cubit_sync_poll_locked(struct cubit_renderer *cr,
                       struct cubit_sync *sync,
                       uint64_t timeout_ms)
{
   if (sync->fence_id == 0)
      return true;
   uint32_t signaled = 0;
   mtx_lock(&cr->ipc_mutex);
   const uint32_t st = cubit_venus_wait_fence(
      cr->endpoint, sync->ring_idx, sync->fence_id, timeout_ms, &signaled);
   mtx_unlock(&cr->ipc_mutex);
   if (st == 0 && signaled != 0) {
      if (sync->pending_value > sync->value)
         sync->value = sync->pending_value;
      sync->fence_id = 0;
      return true;
   }
   return false;
}

static VkResult
cubit_sync_create(struct vn_renderer *renderer,
                  uint64_t initial_val,
                  struct vn_renderer_sync **out_sync)
{
   (void)renderer;
   struct cubit_sync *sync = calloc(1, sizeof(*sync));
   if (!sync)
      return VK_ERROR_OUT_OF_HOST_MEMORY;
   mtx_init(&sync->mutex, mtx_plain);
   sync->value = initial_val;
   *out_sync = &sync->base;
   return VK_SUCCESS;
}

static void
cubit_sync_destroy(struct vn_renderer *renderer,
                   struct vn_renderer_sync *_sync)
{
   (void)renderer;
   struct cubit_sync *sync = (struct cubit_sync *)_sync;
   if (!sync)
      return;
   mtx_destroy(&sync->mutex);
   free(sync);
}

static VkResult
cubit_sync_reset(struct vn_renderer *renderer,
                 struct vn_renderer_sync *_sync)
{
   (void)renderer;
   struct cubit_sync *sync = (struct cubit_sync *)_sync;
   mtx_lock(&sync->mutex);
   sync->value = 0;
   sync->fence_id = 0;
   sync->pending_value = 0;
   sync->ring_idx = 0;
   mtx_unlock(&sync->mutex);
   return VK_SUCCESS;
}

static VkResult
cubit_sync_read(struct vn_renderer *renderer,
                struct vn_renderer_sync *_sync,
                uint64_t *val)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   struct cubit_sync *sync = (struct cubit_sync *)_sync;
   mtx_lock(&sync->mutex);
   (void)cubit_sync_poll_locked(cr, sync, 0);
   *val = sync->value;
   mtx_unlock(&sync->mutex);
   return VK_SUCCESS;
}

static VkResult
cubit_sync_write(struct vn_renderer *renderer,
                 struct vn_renderer_sync *_sync,
                 uint64_t val)
{
   (void)renderer;
   struct cubit_sync *sync = (struct cubit_sync *)_sync;
   mtx_lock(&sync->mutex);
   if (val > sync->value)
      sync->value = val;
   sync->fence_id = 0;
   mtx_unlock(&sync->mutex);
   return VK_SUCCESS;
}

/* --------------------------------------------------------------------------
 * Submit & Wait
 * -------------------------------------------------------------------------- */

static VkResult
cubit_submit_locked(struct cubit_renderer *cr,
                    const struct vn_renderer_submit_batch *batch)
{
   if (batch->cs_size > cr->submit_buf_bytes) {
      vn_log(cr->instance, "submit_3d cs_size=%zu exceeds submit_buf=%llu",
             batch->cs_size, (unsigned long long)cr->submit_buf_bytes);
      return VK_ERROR_OUT_OF_HOST_MEMORY;
   }
   if (batch->cs_size > 0)
      memcpy(cr->submit_buf, batch->cs_data, batch->cs_size);

   const uint32_t want_fence = batch->sync_count > 0 ? 1u : 0u;
   uint64_t fence_id = 0;
   uint32_t completed_now = 0;
   const uint32_t st = cubit_venus_submit_3d(
      cr->endpoint, batch->cs_size, batch->ring_idx, want_fence,
      &fence_id, &completed_now);
   if (st != 0)
      return VK_ERROR_DEVICE_LOST;

   for (uint32_t i = 0; i < batch->sync_count; i++) {
      struct cubit_sync *sync = (struct cubit_sync *)batch->syncs[i];
      const uint64_t target = batch->sync_values[i];
      mtx_lock(&sync->mutex);
      if (completed_now || fence_id == 0) {
         if (target > sync->value)
            sync->value = target;
         sync->fence_id = 0;
      } else {
         sync->ring_idx = batch->ring_idx;
         sync->fence_id = fence_id;
         sync->pending_value = target;
      }
      mtx_unlock(&sync->mutex);
   }
   return VK_SUCCESS;
}

static VkResult
cubit_submit(struct vn_renderer *renderer,
             const struct vn_renderer_submit_batch *batch)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   mtx_lock(&cr->ipc_mutex);
   const VkResult res = cubit_submit_locked(cr, batch);
   mtx_unlock(&cr->ipc_mutex);
   return res;
}

static VkResult
cubit_wait(struct vn_renderer *renderer,
           const struct vn_renderer_wait *wait)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   if (wait->sync_count == 0)
      return VK_SUCCESS;

   const int64_t abs_timeout = os_time_get_absolute_timeout(wait->timeout);

   for (;;) {
      uint32_t satisfied = 0;
      for (uint32_t i = 0; i < wait->sync_count; i++) {
         struct cubit_sync *sync = (struct cubit_sync *)wait->syncs[i];
         const uint64_t target = wait->sync_values[i];
         mtx_lock(&sync->mutex);
         if (sync->value < target && sync->fence_id != 0) {
            const uint64_t slice_ms = (wait->timeout == 0) ? 0u : 10u;
            (void)cubit_sync_poll_locked(cr, sync, slice_ms);
         }
         const bool ok = (sync->value >= target);
         mtx_unlock(&sync->mutex);
         if (ok) {
            satisfied++;
            if (wait->wait_any)
               return VK_SUCCESS;
         }
      }
      if (satisfied == wait->sync_count)
         return VK_SUCCESS;
      if (wait->timeout == 0)
         return VK_TIMEOUT;
      if (abs_timeout != OS_TIMEOUT_INFINITE &&
          os_time_get_nano() >= abs_timeout)
         return VK_TIMEOUT;
   }
}

/* --------------------------------------------------------------------------
 * Shmem operations (VIRTIO_GPU_BLOB_MEM_HOST3D with blob_id = 0)
 * -------------------------------------------------------------------------- */

static void
cubit_shmem_destroy_now(struct vn_renderer *renderer,
                        struct vn_renderer_shmem *_shmem)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   struct cubit_shmem *shmem = (struct cubit_shmem *)_shmem;
   mtx_lock(&cr->ipc_mutex);
   (void)cubit_venus_destroy_resource(cr->endpoint, shmem->base.res_id);
   mtx_unlock(&cr->ipc_mutex);
}

static void
cubit_shmem_destroy(struct vn_renderer *renderer,
                    struct vn_renderer_shmem *shmem)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   if (vn_renderer_shmem_cache_add(&cr->shmem_cache, shmem))
      return;
   cubit_shmem_destroy_now(&cr->base, shmem);
}

static struct vn_renderer_shmem *
cubit_shmem_create(struct vn_renderer *renderer, size_t size)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;

   struct vn_renderer_shmem *cached =
      vn_renderer_shmem_cache_get(&cr->shmem_cache, size);
   if (cached) {
      cached->refcount = VN_REFCOUNT_INIT(1);
      return cached;
   }

   uint32_t res_id = 0;
   uint64_t aligned_size = 0;
   uint64_t mapped_ptr = 0;
   uint32_t map_info = 0;

   mtx_lock(&cr->ipc_mutex);
   uint32_t st = cubit_venus_create_blob(
      cr->endpoint, CUBIT_VIRTGPU_BLOB_MEM_HOST3D,
      CUBIT_VIRTGPU_BLOB_FLAG_MAPPABLE, size, 0, &res_id, &aligned_size);
   if (st == 0 && res_id > 0) {
      st = cubit_venus_map_blob(
         cr->endpoint, res_id, aligned_size, &mapped_ptr, &map_info);
      if (st != 0 || mapped_ptr == 0) {
         (void)cubit_venus_destroy_resource(cr->endpoint, res_id);
         res_id = 0;
      }
   }
   mtx_unlock(&cr->ipc_mutex);

   if (st != 0 || res_id == 0 || mapped_ptr == 0)
      return NULL;

   struct cubit_shmem *shmem =
      util_sparse_array_get(&cr->shmem_array, res_id);
   *shmem = (struct cubit_shmem){
      .base = {
         .refcount = VN_REFCOUNT_INIT(1),
         .res_id = res_id,
         .mmap_size = size,
         .mmap_ptr = (void *)(uintptr_t)mapped_ptr,
      },
      .aligned_size = aligned_size,
   };
   return &shmem->base;
}

/* --------------------------------------------------------------------------
 * Device Memory BO operations (VIRTIO_GPU_BLOB_MEM_HOST3D with blob_id = mem_id)
 * -------------------------------------------------------------------------- */

static uint32_t
cubit_bo_blob_flags(VkMemoryPropertyFlags flags,
                    VkExternalMemoryHandleTypeFlags external_handles)
{
   uint32_t blob_flags = 0;
   if (flags & VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT)
      blob_flags |= CUBIT_VIRTGPU_BLOB_FLAG_MAPPABLE;
   if (external_handles)
      blob_flags |= CUBIT_VIRTGPU_BLOB_FLAG_SHAREABLE;
   return blob_flags;
}

static VkResult
cubit_bo_create_from_device_memory(
   struct vn_renderer *renderer,
   struct vn_renderer_submit_batch *batch,
   VkDeviceSize size,
   vn_object_id mem_id,
   VkMemoryPropertyFlags flags,
   VkExternalMemoryHandleTypeFlags external_handles,
   struct vn_renderer_bo **out_bo)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   const uint32_t blob_flags = cubit_bo_blob_flags(flags, external_handles);

   uint32_t res_id = 0;
   uint64_t aligned_size = 0;

   mtx_lock(&cr->ipc_mutex);
   if (batch) {
      VkResult res = cubit_submit_locked(cr, batch);
      if (res != VK_SUCCESS) {
         mtx_unlock(&cr->ipc_mutex);
         return res;
      }
   }
   const uint32_t st = cubit_venus_create_blob(
      cr->endpoint, CUBIT_VIRTGPU_BLOB_MEM_HOST3D, blob_flags,
      size, mem_id, &res_id, &aligned_size);
   mtx_unlock(&cr->ipc_mutex);

   if (st != 0 || res_id == 0)
      return VK_ERROR_OUT_OF_DEVICE_MEMORY;

   struct cubit_bo *bo = util_sparse_array_get(&cr->bo_array, res_id);
   *bo = (struct cubit_bo){
      .base = {
         .refcount = VN_REFCOUNT_INIT(1),
         .res_id = res_id,
         .mmap_size = (size_t)size,
         .mmap_ptr = NULL,
      },
      .aligned_size = aligned_size,
      .blob_flags = blob_flags,
   };
   *out_bo = &bo->base;
   return VK_SUCCESS;
}

static bool
cubit_bo_destroy(struct vn_renderer *renderer, struct vn_renderer_bo *_bo)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   struct cubit_bo *bo = (struct cubit_bo *)_bo;
   mtx_lock(&cr->ipc_mutex);
   (void)cubit_venus_destroy_resource(cr->endpoint, bo->base.res_id);
   mtx_unlock(&cr->ipc_mutex);
   bo->base.mmap_ptr = NULL;
   return true;
}

static void *
cubit_bo_map(struct vn_renderer *renderer,
             struct vn_renderer_bo *_bo,
             void *placed_addr)
{
   (void)placed_addr;
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;
   struct cubit_bo *bo = (struct cubit_bo *)_bo;

   if (!(bo->blob_flags & CUBIT_VIRTGPU_BLOB_FLAG_MAPPABLE))
      return NULL;
   if (bo->base.mmap_ptr)
      return bo->base.mmap_ptr;

   uint64_t mapped_ptr = 0;
   uint32_t map_info = 0;
   mtx_lock(&cr->ipc_mutex);
   const uint32_t st = cubit_venus_map_blob(
      cr->endpoint, bo->base.res_id, bo->aligned_size, &mapped_ptr, &map_info);
   mtx_unlock(&cr->ipc_mutex);
   if (st != 0 || mapped_ptr == 0)
      return NULL;

   bo->base.mmap_ptr = (void *)(uintptr_t)mapped_ptr;
   return bo->base.mmap_ptr;
}

static void
cubit_bo_flush(struct vn_renderer *renderer,
               struct vn_renderer_bo *bo,
               VkDeviceSize offset,
               VkDeviceSize size)
{
   (void)renderer;
   (void)bo;
   (void)offset;
   (void)size;
   __sync_synchronize();
}

static void
cubit_bo_invalidate(struct vn_renderer *renderer,
                    struct vn_renderer_bo *bo,
                    VkDeviceSize offset,
                    VkDeviceSize size)
{
   (void)renderer;
   (void)bo;
   (void)offset;
   (void)size;
   __sync_synchronize();
}

/* --------------------------------------------------------------------------
 * Renderer lifecycle & initialization
 * -------------------------------------------------------------------------- */

static void
cubit_init_renderer_info(struct cubit_renderer *cr)
{
   struct vn_renderer_info *info = &cr->base.info;
   const struct virgl_renderer_capset_venus *capset = &cr->capset.data;

   info->pci.vendor_id = CUBIT_VENUS_PCI_VENDOR_ID;
   info->pci.device_id = CUBIT_VENUS_PCI_DEVICE_ID;
   info->pci.has_bus_info = false;

   info->has_dma_buf_import = false;
   info->has_external_sync = false;
   info->has_timeline_sync = true;
   info->has_implicit_fencing = false;
   info->has_guest_vram = false;

   info->wire_format_version = capset->wire_format_version;
   info->vk_xml_version = capset->vk_xml_version;
   info->vk_ext_command_serialization_spec_version =
      capset->vk_ext_command_serialization_spec_version;
   info->vk_mesa_venus_protocol_spec_version =
      capset->vk_mesa_venus_protocol_spec_version;

   STATIC_ASSERT(sizeof(info->vk_extension_mask) >=
                 sizeof(capset->vk_extension_mask1));
   memcpy(info->vk_extension_mask, capset->vk_extension_mask1,
          sizeof(capset->vk_extension_mask1));

   info->max_timeline_count = cr->max_timeline_count;
}

static void
cubit_destroy(struct vn_renderer *renderer,
              const VkAllocationCallbacks *alloc)
{
   struct cubit_renderer *cr = (struct cubit_renderer *)renderer;

   vn_renderer_shmem_cache_fini(&cr->shmem_cache);

   if (cr->submit_buf || cr->submit_mem_handle) {
      (void)cubit_venus_close_submit_buf(cr->submit_mem_handle,
                                         (uint64_t)(uintptr_t)cr->submit_buf);
      cr->submit_buf = NULL;
      cr->submit_mem_handle = 0;
   }

   mtx_destroy(&cr->ipc_mutex);
   util_sparse_array_finish(&cr->shmem_array);
   util_sparse_array_finish(&cr->bo_array);
   vk_free(alloc, cr);
}

static VkResult
cubit_init(struct cubit_renderer *cr)
{
   if (!cubit_endpoint_present(g_cubit_venus_endpoint))
      return VK_ERROR_INITIALIZATION_FAILED;

   cr->endpoint = g_cubit_venus_endpoint;
   util_sparse_array_init(&cr->shmem_array, sizeof(struct cubit_shmem), 256);
   util_sparse_array_init(&cr->bo_array, sizeof(struct cubit_bo), 256);
   mtx_init(&cr->ipc_mutex, mtx_plain);

   cr->capset.id = CUBIT_VIRTGPU_CAPSET_VENUS;
   uint32_t capset_size = 0, capset_ver = 0, max_timelines = 0;
   if (cubit_venus_get_capset(cr->endpoint, &cr->capset.data,
                              sizeof(cr->capset.data), &capset_size,
                              &capset_ver, &max_timelines) != 0 ||
       capset_size < offsetof(struct virgl_renderer_capset_venus,
                              use_guest_vram)) {
      vn_log(cr->instance, "cubit_venus_get_capset failed (size=%u)", capset_size);
      return VK_ERROR_INITIALIZATION_FAILED;
   }
   cr->capset.version = capset_ver;
   cr->capset.size = capset_size;
   cr->max_timeline_count = max_timelines ? max_timelines : 64u;

   uint64_t buf_ptr = 0, buf_bytes = 0, buf_handle = 0;
   if (cubit_venus_open_submit_buf(cr->endpoint, &buf_ptr, &buf_bytes,
                                   &buf_handle) != 0 ||
       buf_ptr == 0 || buf_bytes == 0) {
      vn_log(cr->instance, "cubit_venus_open_submit_buf failed");
      return VK_ERROR_INITIALIZATION_FAILED;
   }
   cr->submit_buf = (uint8_t *)(uintptr_t)buf_ptr;
   cr->submit_buf_bytes = buf_bytes;
   cr->submit_mem_handle = buf_handle;

   uint32_t ctx_id = 0, ctx_timelines = 0;
   if (cubit_venus_ctx_init(cr->endpoint, CUBIT_VIRTGPU_CAPSET_VENUS,
                            &ctx_id, &ctx_timelines) != 0 ||
       ctx_id == 0) {
      vn_log(cr->instance, "cubit_venus_ctx_init failed");
      return VK_ERROR_INITIALIZATION_FAILED;
   }
   cr->ctx_id = ctx_id;
   if (ctx_timelines > 0)
      cr->max_timeline_count = ctx_timelines;

   vn_renderer_shmem_cache_init(&cr->shmem_cache, &cr->base,
                                cubit_shmem_destroy_now);

   cubit_init_renderer_info(cr);

   cr->base.ops.destroy = cubit_destroy;
   cr->base.ops.submit = cubit_submit;
   cr->base.ops.wait = cubit_wait;

   cr->base.shmem_ops.create = cubit_shmem_create;
   cr->base.shmem_ops.destroy = cubit_shmem_destroy;

   cr->base.bo_ops.create_from_device_memory = cubit_bo_create_from_device_memory;
   cr->base.bo_ops.create_from_dma_buf = NULL;
   cr->base.bo_ops.destroy = cubit_bo_destroy;
   cr->base.bo_ops.export_dma_buf = NULL;
   cr->base.bo_ops.export_sync_file = NULL;
   cr->base.bo_ops.map = cubit_bo_map;
   cr->base.bo_ops.flush = cubit_bo_flush;
   cr->base.bo_ops.invalidate = cubit_bo_invalidate;

   cr->base.sync_ops.create = cubit_sync_create;
   cr->base.sync_ops.create_from_syncobj = NULL;
   cr->base.sync_ops.destroy = cubit_sync_destroy;
   cr->base.sync_ops.export_syncobj = NULL;
   cr->base.sync_ops.reset = cubit_sync_reset;
   cr->base.sync_ops.read = cubit_sync_read;
   cr->base.sync_ops.write = cubit_sync_write;

   return VK_SUCCESS;
}

VkResult
vn_renderer_create_cubit(struct vn_instance *instance,
                         const VkAllocationCallbacks *alloc,
                         struct vn_renderer **renderer)
{
   struct cubit_renderer *cr = vk_zalloc(alloc, sizeof(*cr), VN_DEFAULT_ALIGN,
                                         VK_SYSTEM_ALLOCATION_SCOPE_INSTANCE);
   if (!cr)
      return VK_ERROR_OUT_OF_HOST_MEMORY;

   cr->instance = instance;
   VkResult result = cubit_init(cr);
   if (result != VK_SUCCESS) {
      cubit_destroy(&cr->base, alloc);
      return result;
   }

   *renderer = &cr->base;
   return VK_SUCCESS;
}
