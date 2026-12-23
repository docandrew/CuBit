/*
 * CuBit native RADV winsys (Granite Ridge / Raphael GFX10.3 / RDNA2).
 *
 * Implements Mesa 26.3.3's `struct radeon_winsys` directly on top of CuBit's
 * vendor-neutral capability IPC (0x0A20..0x0A32) and `CuBit.GPU_Queues`
 * shared-memory submission/completion ring, with zero Linux DRM or libdrm.
 */
#include "radv_cubit_winsys.h"

#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "ac_gpu_info.h"
#include "ac_linux_drm.h"
#include "addrlib/src/amdgpu_asic_addr.h"
#include "radv_device.h"
#include "radv_instance.h"
#include "radv_physical_device.h"
#include "radv_radeon_winsys.h"
#include "util/simple_mtx.h"
#include "util/u_math.h"
#include "vk_sync.h"
#include "vk_sync_binary.h"
#include "vk_sync_dummy.h"

#include "native_gpu_buffers.h"
#include "native_gpu_memory.h"
#include "native_gpu_query.h"
#include "native_gpu_queue.h"

struct radv_cubit_bo {
   struct radeon_winsys_bo base;
   uint32_t handle;
   uint32_t map_token;
   uint64_t map_ref;
   void *cpu_ptr;
   bool mapped;
   bool bound;
   struct radeon_bo_metadata md;
};

struct radv_cubit_cs {
   struct ac_cmdbuf base;
   struct radv_cubit_winsys *ws;
   struct radv_cubit_bo *bo;
   enum amd_ip_type ip_type;
   bool is_secondary;
   uint32_t *last_cp_dma_header;
};

struct radv_cubit_ctx {
   struct radv_cubit_winsys *ws;
   uint64_t last_signal;
};

struct radv_cubit_winsys {
   struct radeon_winsys base;
   cubit_endpoint endpoint;
   simple_mtx_t lock;
   uint64_t next_va;
   uint64_t next_va_32;
   uint32_t vm_generation;
   bool context_ready;
   bool queue_open;
   bool lost;
   uint64_t allocated_bytes;
   uint64_t next_obj_id;
};

static inline struct radv_cubit_winsys *
radv_cubit_ws(struct radeon_winsys *ws)
{
   return (struct radv_cubit_winsys *)ws;
}

static inline struct radv_cubit_bo *
radv_cubit_bo_cast(struct radeon_winsys_bo *bo)
{
   return (struct radv_cubit_bo *)bo;
}

static inline struct radv_cubit_cs *
radv_cubit_cs_cast(struct ac_cmdbuf *cs)
{
   return (struct radv_cubit_cs *)cs;
}

/* --------------------------------------------------------------------------
 * Device discovery & Granite Ridge (GFX10.3 / CHIP_RAPHAEL_MENDOCINO) info
 * -------------------------------------------------------------------------- */

struct radv_cubit_sync {
   struct vk_sync base;
   cubit_endpoint endpoint;
   uint64_t signal_seq;
   bool signaled;
};

static uint64_t
radv_cubit_now_ns(void)
{
   struct timespec ts;
   if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0)
      return 0;
   return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

static bool
radv_cubit_sync_poll(struct radv_cubit_sync *s, bool *lost_out)
{
   if (!s || s->signaled)
      return true;
   if (s->signal_seq == 0 || !cubit_endpoint_present(s->endpoint))
      return false;
   struct native_gpu_values completed = {0}, submitted = {0};
   enum cubit_gpu_queue_status st = cubit_gpu_queue_observe(s->endpoint, &completed, &submitted);
   if (st == CUBIT_GPU_QUEUE_OK) {
      if (completed.value[0] >= s->signal_seq) {
         s->signaled = true;
         s->signal_seq = 0;
         return true;
      }
      return false;
   }
   if (st == CUBIT_GPU_QUEUE_FAILED || st == CUBIT_GPU_QUEUE_CLOSED) {
      if (lost_out)
         *lost_out = true;
   }
   return false;
}

static VkResult
radv_cubit_sync_init(struct vk_device *device, struct vk_sync *sync, uint64_t initial_value)
{
   (void)device;
   struct radv_cubit_sync *s = (struct radv_cubit_sync *)sync;
   s->endpoint = CUBIT_NO_ENDPOINT;
   s->signal_seq = 0;
   s->signaled = (initial_value != 0);
   return VK_SUCCESS;
}

static void
radv_cubit_sync_finish(struct vk_device *device, struct vk_sync *sync)
{
   (void)device;
   (void)sync;
}

static VkResult
radv_cubit_sync_signal(struct vk_device *device, struct vk_sync *sync, uint64_t value)
{
   (void)device;
   (void)value;
   struct radv_cubit_sync *s = (struct radv_cubit_sync *)sync;
   s->signal_seq = 0;
   s->signaled = true;
   return VK_SUCCESS;
}

static VkResult
radv_cubit_sync_reset(struct vk_device *device, struct vk_sync *sync)
{
   (void)device;
   struct radv_cubit_sync *s = (struct radv_cubit_sync *)sync;
   s->signal_seq = 0;
   s->signaled = false;
   return VK_SUCCESS;
}

static VkResult
radv_cubit_sync_move(struct vk_device *device, struct vk_sync *dst, struct vk_sync *src)
{
   (void)device;
   struct radv_cubit_sync *d = (struct radv_cubit_sync *)dst;
   struct radv_cubit_sync *s = (struct radv_cubit_sync *)src;
   d->endpoint = s->endpoint;
   d->signal_seq = s->signal_seq;
   d->signaled = s->signaled;
   s->endpoint = CUBIT_NO_ENDPOINT;
   s->signal_seq = 0;
   s->signaled = false;
   return VK_SUCCESS;
}

static VkResult
radv_cubit_sync_wait_many(struct vk_device *device,
                          uint32_t wait_count,
                          const struct vk_sync_wait *waits,
                          enum vk_sync_wait_flags wait_flags,
                          uint64_t abs_timeout_ns)
{
   (void)device;
   if (wait_count == 0)
      return VK_SUCCESS;

   const bool any = (wait_flags & VK_SYNC_WAIT_ANY) != 0;
   const bool pending = (wait_flags & VK_SYNC_WAIT_PENDING) != 0;

   for (;;) {
      bool lost = false;
      uint32_t satisfied = 0;
      cubit_endpoint wait_ep = CUBIT_NO_ENDPOINT;
      uint64_t wait_seq = 0;

      for (uint32_t i = 0; i < wait_count; i++) {
         struct radv_cubit_sync *s = (struct radv_cubit_sync *)waits[i].sync;
         if (!s || radv_cubit_sync_poll(s, &lost) || (pending && s->signal_seq != 0)) {
            satisfied++;
         } else if (s->signal_seq != 0 && cubit_endpoint_present(s->endpoint)) {
            if (wait_seq == 0 || (any && s->signal_seq < wait_seq) ||
                (!any && s->signal_seq > wait_seq)) {
               wait_ep = s->endpoint;
               wait_seq = s->signal_seq;
            }
         }
      }

      if (lost)
         return VK_ERROR_DEVICE_LOST;
      if (satisfied == wait_count || (any && satisfied > 0))
         return VK_SUCCESS;
      if (abs_timeout_ns == 0 || wait_seq == 0)
         return VK_TIMEOUT;

      uint64_t remaining_ns = CUBIT_GPU_NO_TIMEOUT;
      if (abs_timeout_ns != UINT64_MAX) {
         const uint64_t now = radv_cubit_now_ns();
         if (now >= abs_timeout_ns)
            return VK_TIMEOUT;
         remaining_ns = abs_timeout_ns - now;
      }

      enum cubit_gpu_queue_status st = cubit_gpu_queue_wait(wait_ep, 0, wait_seq, remaining_ns);
      if (st == CUBIT_GPU_QUEUE_TIMED_OUT)
         return VK_TIMEOUT;
      if (st != CUBIT_GPU_QUEUE_OK)
         return VK_ERROR_DEVICE_LOST;
   }
}

static const struct vk_sync_type radv_cubit_sync_type = {
   .size = sizeof(struct radv_cubit_sync),
   .features = VK_SYNC_FEATURE_BINARY |
               VK_SYNC_FEATURE_GPU_WAIT |
               VK_SYNC_FEATURE_GPU_MULTI_WAIT |
               VK_SYNC_FEATURE_CPU_WAIT |
               VK_SYNC_FEATURE_CPU_RESET |
               VK_SYNC_FEATURE_CPU_SIGNAL |
               VK_SYNC_FEATURE_WAIT_ANY |
               VK_SYNC_FEATURE_WAIT_PENDING,
   .init = radv_cubit_sync_init,
   .finish = radv_cubit_sync_finish,
   .signal = radv_cubit_sync_signal,
   .reset = radv_cubit_sync_reset,
   .move = radv_cubit_sync_move,
   .wait_many = radv_cubit_sync_wait_many,
};

static const struct vk_sync_type *cubit_radv_sync_types[] = {
   &radv_cubit_sync_type,
   NULL,
};

VkResult
radv_cubit_query_info(const struct radv_cubit_provider *provider,
                      struct radeon_info *info,
                      const struct vk_sync_type ***sync_types_out)
{
   if (!provider || !info || !cubit_endpoint_present(provider->endpoint))
      return VK_ERROR_INITIALIZATION_FAILED;

   uint64_t q0[4] = {0}, q1[4] = {0}, q2[4] = {0};
   if (cubit_intel_query(provider->endpoint, 0, q0) != 0 || q0[0] != 0)
      return VK_ERROR_INITIALIZATION_FAILED;
   (void)cubit_intel_query(provider->endpoint, 1, q1);
   (void)cubit_intel_query(provider->endpoint, 2, q2);

   const uint16_t vendor = (uint16_t)(q0[2] & 0xFFFFu);
   const uint16_t dev_id = (uint16_t)((q0[2] >> 16) & 0xFFFFu);
   const uint8_t rev_id = (uint8_t)((q0[2] >> 32) & 0xFFu);
   if (vendor != 0x1002u)
      return VK_ERROR_INCOMPATIBLE_DRIVER;

   memset(info, 0, sizeof(*info));

   info->pci_id = dev_id ? dev_id : provider->device_id;
   info->pci_rev_id = rev_id ? rev_id : provider->revision;
   info->family = CHIP_RAPHAEL_MENDOCINO;
   info->gfx_level = GFX10_3;
   info->family_id = FAMILY_RPL;
   info->chip_external_rev = 0x01;
   snprintf(info->marketing_name, sizeof(info->marketing_name), "%s",
            (info->pci_id == 0x13C0u)
               ? "AMD Radeon Graphics (Granite Ridge, CuBit)"
               : "AMD Radeon Graphics (Raphael, CuBit)");

   info->is_amdgpu = true;
   info->has_dedicated_vram = false;
   info->all_vram_visible = true;
   info->vram_size_kb = 512u * 1024u;
   info->vram_vis_size_kb = 512u * 1024u;
   info->gart_size_kb = 512u * 1024u;
   info->max_heap_size_kb = 512u * 1024u;
   info->min_alloc_size = 4096u;
   info->vram_type = 10; /* DDR5 on AM5 Granite Ridge / Raphael */
   info->l1_cache_size = 16384;
   info->l2_cache_size = 262144;
   info->l3_cache_size_mb = 0;
   info->num_tcc_blocks = 2;
   info->max_tcc_blocks = 2;
   info->tcc_cache_line_size = 128;
   info->max_alignment = 256 * 1024;
   info->pte_fragment_size = 256 * 1024;
   info->gart_page_size = 4096;

   info->address32_hi = 0;
   info->virtual_address_max = 1ull << 47;
   info->virtual_address_alignment = 4096u;
   info->high_va_offset = 0x0000000100000000ull;
   info->high_va_max = 1ull << 47;
   info->r600_has_virtual_memory = true;
   info->has_syncobj = true;
   info->has_timeline_syncobj = false;
   info->has_eqaa_surface_allocator = false;
   info->has_image_opcodes = true;
   info->has_distributed_tess = true;
   info->has_dcc_constant_encode = true;
   info->has_rbplus = true;
   info->rbplus_allowed = true;
   info->has_graphics = true;
   info->has_clear_state = true;
   info->has_cp_dma = true;
   info->can_chain_ib2 = true;
   info->has_set_context_pairs_packed = false;
   info->has_tmz_support = false;
   info->has_trap_handler_support = false;
   info->has_vm_always_valid = true;
   info->has_userptr = false;
   info->has_fence_to_handle = false;

   /* Granite Ridge / Raphael GC 10.3.6 topology: 1 SE, 1 SA, 2 CUs (1 WGP). */
   info->max_se = 1;
   info->num_se = 1;
   info->max_sa_per_se = 1;
   info->num_cu_per_sh = 2;
   info->num_cu = 2;
   info->min_good_cu_per_sa = 2;
   info->max_good_cu_per_sa = 2;
   info->cu_mask[0][0] = 0x3u;
   /* Real GC 10.3.6 / Raphael hardware dump (amdgpu_devices.c): 1 RB, 4 tile pipes, GB_ADDR_CONFIG=0x42. */
   info->max_render_backends = 1;
   info->enabled_rb_mask = 0x1u;
   info->num_rb = 1;
   info->max_scratch_waves = 32 * info->num_cu;
   info->max_gpu_freq_mhz = 2200;
   info->clock_crystal_freq = (q2[0] == 0 && q2[2] >= 1000) ? (uint32_t)(q2[2] / 1000u) : 100000u;

   /* GC 10.3.6 golden GB_ADDR_CONFIG = 0x00000042 (4 tile pipes, 1 RB/SE, 256B interleave, 2 frags). */
   info->gb_addr_config = 0x00000042u;
   info->num_tile_pipes = 4;
   info->r600_pipe_interleave_bytes = 256;

   /* Advertise GFX10.3 IP + SDMA5.2 IP queues. */
   info->ip[AMD_IP_GFX].ver_major = 10;
   info->ip[AMD_IP_GFX].ver_minor = 3;
   info->ip[AMD_IP_GFX].ver_rev = 6;
   info->ip[AMD_IP_GFX].num_queues = 1;
   info->ip[AMD_IP_GFX].ib_alignment = 256;
   info->ip[AMD_IP_GFX].ib_pad_dw_mask = 0x7;
   info->max_submitted_ibs[AMD_IP_GFX] = 4;

   info->ip[AMD_IP_COMPUTE].ver_major = 10;
   info->ip[AMD_IP_COMPUTE].ver_minor = 3;
   info->ip[AMD_IP_COMPUTE].ver_rev = 6;
   info->ip[AMD_IP_COMPUTE].num_queues = 1;
   info->ip[AMD_IP_COMPUTE].ib_alignment = 256;
   info->ip[AMD_IP_COMPUTE].ib_pad_dw_mask = 0x7;
   info->max_submitted_ibs[AMD_IP_COMPUTE] = 4;

   info->ip[AMD_IP_SDMA].ver_major = 5;
   info->ip[AMD_IP_SDMA].ver_minor = 2;
   info->ip[AMD_IP_SDMA].ver_rev = 6;
   info->ip[AMD_IP_SDMA].num_queues = 1;
   info->ip[AMD_IP_SDMA].ib_alignment = 256;
   info->ip[AMD_IP_SDMA].ib_pad_dw_mask = 0x7;
   info->max_submitted_ibs[AMD_IP_SDMA] = 4;
   info->sdma_ip_version = SDMA_5_2;

   info->me_fw_version = 14;
   info->pfp_fw_version = 18;
   info->mec_fw_version = 26;
   info->gfx_ib_pad_with_type2 = false;
   info->cp_sdma_ge_use_system_memory_scope = true;
   info->use_display_dcc_unaligned = true;
   info->use_display_dcc_with_retile_blit = false;

   /* Populate compiler & bug info using upstream Mesa 26.3.3 helpers. */
   struct drm_amdgpu_info_device dev_info;
   memset(&dev_info, 0, sizeof(dev_info));
   dev_info.device_id = info->pci_id;
   dev_info.chip_rev = info->pci_rev_id;
   dev_info.external_rev = info->chip_external_rev;
   dev_info.num_shader_engines = info->max_se;
   dev_info.num_shader_arrays_per_engine = info->max_sa_per_se;
   dev_info.gpu_counter_freq = info->clock_crystal_freq;
   dev_info.max_engine_clock = info->max_gpu_freq_mhz * 1000u;
   dev_info.num_rb_pipes = info->max_render_backends;
   dev_info.enabled_rb_pipes_mask = info->enabled_rb_mask;
   dev_info.cu_active_number = info->num_cu;
   dev_info.cu_bitmap[0][0] = info->cu_mask[0][0];
   dev_info.vram_type = info->vram_type;
   dev_info.vram_bit_width = 128;
   dev_info.gc_double_offchip_lds_buf = 1;

   ac_fill_bug_info(info);
   ac_fill_tess_info(info);
   ac_fill_compiler_info(info, &dev_info, false);

   if (sync_types_out)
      *sync_types_out = cubit_radv_sync_types;

   return VK_SUCCESS;
}

/* --------------------------------------------------------------------------
 * Winsys internal session helpers
 * -------------------------------------------------------------------------- */

static VkResult
radv_cubit_ensure_queue_locked(struct radv_cubit_winsys *ws)
{
   if (ws->lost)
      return VK_ERROR_DEVICE_LOST;
   if (!ws->context_ready) {
      if (cubit_intel_prepare_context(ws->endpoint) != 0) {
         ws->lost = true;
         return VK_ERROR_DEVICE_LOST;
      }
      if (cubit_intel_register_context(ws->endpoint) != 0) {
         ws->lost = true;
         return VK_ERROR_DEVICE_LOST;
      }
      ws->context_ready = true;
   }
   if (!ws->queue_open) {
      if (cubit_gpu_queue_open(ws->endpoint) != CUBIT_GPU_QUEUE_OK) {
         ws->lost = true;
         return VK_ERROR_DEVICE_LOST;
      }
      ws->queue_open = true;
   }
   return VK_SUCCESS;
}

static VkResult
radv_cubit_bind_bo_locked(struct radv_cubit_winsys *ws, struct radv_cubit_bo *bo, bool remove)
{
   if (!ws->context_ready) {
      uint32_t st = remove
         ? cubit_intel_unbind_buffer(ws->endpoint, bo->handle, bo->base.va, 0, bo->base.size)
         : cubit_intel_bind_buffer(ws->endpoint, bo->handle, bo->base.va, 0, bo->base.size);
      if (st != 0)
         return VK_ERROR_OUT_OF_DEVICE_MEMORY;
      return VK_SUCCESS;
   }
   uint32_t next_gen = 0;
   uint32_t st = cubit_intel_update_binding(ws->endpoint, bo->handle, bo->base.va, 0,
                                            bo->base.size, remove ? 1u : 0u,
                                            ws->vm_generation, &next_gen);
   if (st != 0)
      return VK_ERROR_OUT_OF_DEVICE_MEMORY;
   ws->vm_generation = next_gen;
   return VK_SUCCESS;
}

/* --------------------------------------------------------------------------
 * struct radeon_winsys callbacks
 * -------------------------------------------------------------------------- */

static void
radv_cubit_ws_destroy(struct radeon_winsys *rws)
{
   struct radv_cubit_winsys *ws = radv_cubit_ws(rws);
   simple_mtx_lock(&ws->lock);
   if (ws->queue_open) {
      cubit_gpu_queue_close(ws->endpoint);
      ws->queue_open = false;
   }
   simple_mtx_unlock(&ws->lock);
   simple_mtx_destroy(&ws->lock);
   free(ws);
}

static uint64_t
radv_cubit_query_value(struct radeon_winsys *rws, enum radeon_value_id value)
{
   struct radv_cubit_winsys *ws = radv_cubit_ws(rws);
   switch (value) {
   case RADEON_ALLOCATED_VRAM:
   case RADEON_ALLOCATED_VRAM_VIS:
   case RADEON_VRAM_USAGE:
   case RADEON_VRAM_VIS_USAGE:
      return ws->allocated_bytes;
   case RADEON_ALLOCATED_GTT:
   case RADEON_GTT_USAGE:
      return ws->allocated_bytes;
   case RADEON_CURRENT_SCLK:
      return 2200;
   case RADEON_CURRENT_MCLK:
      return 2400;
   default:
      return 0;
   }
}

static bool
radv_cubit_read_registers(struct radeon_winsys *rws, unsigned reg_offset,
                          unsigned num_registers, uint32_t *out)
{
   (void)rws;
   (void)reg_offset;
   if (out && num_registers)
      memset(out, 0, num_registers * sizeof(uint32_t));
   return true;
}

static bool
radv_cubit_query_gpuvm_fault(struct radeon_winsys *rws,
                             struct radv_winsys_gpuvm_fault_info *fault_info)
{
   (void)rws;
   if (fault_info)
      memset(fault_info, 0, sizeof(*fault_info));
   return false;
}

static VkResult
radv_cubit_buffer_create(struct radeon_winsys *rws, uint64_t size, unsigned alignment,
                         enum radeon_bo_domain domain, enum radeon_bo_flag flags,
                         unsigned priority, uint64_t address,
                         struct radeon_winsys_bo **out_bo)
{
   (void)priority;
   struct radv_cubit_winsys *ws = radv_cubit_ws(rws);
   if (!out_bo || size == 0)
      return VK_ERROR_OUT_OF_DEVICE_MEMORY;
   *out_bo = NULL;

   const uint64_t aligned_size = align64(size, 4096u);
   const uint64_t min_va_align = (aligned_size >= 2ull * 1024ull * 1024ull)
      ? (2ull * 1024ull * 1024ull) : 65536ull;
   const uint64_t align_va = MAX2((uint64_t)alignment, min_va_align);

   struct radv_cubit_bo *bo = calloc(1, sizeof(*bo));
   if (!bo)
      return VK_ERROR_OUT_OF_HOST_MEMORY;

   simple_mtx_lock(&ws->lock);

   if (flags & RADEON_FLAG_VIRTUAL) {
      uint64_t va = address ? address : align64(ws->next_va, align_va);
      if (!address)
         ws->next_va = va + align64(aligned_size, 65536ull);
      bo->base.va = va;
      bo->base.size = aligned_size;
      bo->base.is_virtual = true;
      bo->base.initial_domain = domain;
      bo->base.obj_id = ++ws->next_obj_id;
      simple_mtx_unlock(&ws->lock);
      *out_bo = &bo->base;
      return VK_SUCCESS;
   }

   uint32_t handle = 0;
   if (cubit_intel_create_buffer(ws->endpoint, aligned_size, &handle) != 0 || handle == 0) {
      simple_mtx_unlock(&ws->lock);
      free(bo);
      return VK_ERROR_OUT_OF_DEVICE_MEMORY;
   }

   uint64_t va = 0;
   if (address) {
      va = address;
   } else if (flags & RADEON_FLAG_32BIT) {
      va = align64(ws->next_va_32, align_va);
      if (va + aligned_size >= 0xF0000000ull) {
         (void)cubit_intel_close_buffer(ws->endpoint, handle);
         simple_mtx_unlock(&ws->lock);
         free(bo);
         return VK_ERROR_OUT_OF_DEVICE_MEMORY;
      }
      ws->next_va_32 = va + align64(aligned_size, 65536ull);
   } else {
      va = align64(ws->next_va, align_va);
      ws->next_va = va + align64(aligned_size, 65536ull);
   }

   bo->handle = handle;
   bo->base.va = va;
   bo->base.size = aligned_size;
   bo->base.is_local = true;
   bo->base.use_global_list = true;
   bo->base.initial_domain = domain;
   bo->base.obj_id = ++ws->next_obj_id;

   VkResult bind_res = radv_cubit_bind_bo_locked(ws, bo, false);
   if (bind_res != VK_SUCCESS) {
      (void)cubit_intel_close_buffer(ws->endpoint, handle);
      simple_mtx_unlock(&ws->lock);
      free(bo);
      return bind_res;
   }
   bo->bound = true;
   ws->allocated_bytes += aligned_size;

   simple_mtx_unlock(&ws->lock);
   *out_bo = &bo->base;
   return VK_SUCCESS;
}

static void *
radv_cubit_buffer_map(struct radeon_winsys *rws, struct radeon_winsys_bo *rbo,
                      bool use_fixed_addr, void *fixed_addr)
{
   (void)use_fixed_addr;
   (void)fixed_addr;
   struct radv_cubit_winsys *ws = radv_cubit_ws(rws);
   struct radv_cubit_bo *bo = radv_cubit_bo_cast(rbo);
   if (!bo || bo->base.is_virtual)
      return NULL;

   simple_mtx_lock(&ws->lock);
   if (bo->mapped && bo->cpu_ptr) {
      void *ptr = bo->cpu_ptr;
      simple_mtx_unlock(&ws->lock);
      return ptr;
   }

   uint32_t token = 0;
   uint64_t ref = 0;
   if (cubit_intel_map_buffer(ws->endpoint, bo->handle, 0, bo->base.size, 1u, &token, &ref) != 0) {
      simple_mtx_unlock(&ws->lock);
      return NULL;
   }

   uint64_t cpu_addr = 0;
   if (cubit_intel_acquire_view(ws->endpoint, ref, 0, bo->base.size, 1u, &cpu_addr) != 0 || !cpu_addr) {
      (void)cubit_intel_retire_mapping(ws->endpoint, token);
      simple_mtx_unlock(&ws->lock);
      return NULL;
   }

   bo->map_token = token;
   bo->map_ref = ref;
   bo->cpu_ptr = (void *)(uintptr_t)cpu_addr;
   bo->mapped = true;
   simple_mtx_unlock(&ws->lock);
   return bo->cpu_ptr;
}

static void
radv_cubit_buffer_unmap(struct radeon_winsys *rws, struct radeon_winsys_bo *rbo, bool replace)
{
   (void)replace;
   struct radv_cubit_winsys *ws = radv_cubit_ws(rws);
   struct radv_cubit_bo *bo = radv_cubit_bo_cast(rbo);
   if (!bo)
      return;

   simple_mtx_lock(&ws->lock);
   if (bo->mapped) {
      (void)cubit_intel_return_view(bo->map_ref);
      (void)cubit_intel_retire_mapping(ws->endpoint, bo->map_token);
      bo->mapped = false;
      bo->cpu_ptr = NULL;
      bo->map_token = 0;
      bo->map_ref = 0;
   }
   simple_mtx_unlock(&ws->lock);
}

static void
radv_cubit_buffer_destroy(struct radeon_winsys *rws, struct radeon_winsys_bo *rbo)
{
   struct radv_cubit_winsys *ws = radv_cubit_ws(rws);
   struct radv_cubit_bo *bo = radv_cubit_bo_cast(rbo);
   if (!bo)
      return;

   if (bo->mapped)
      radv_cubit_buffer_unmap(rws, rbo, false);

   simple_mtx_lock(&ws->lock);
   if (!bo->base.is_virtual && bo->handle != 0) {
      if (bo->bound) {
         (void)radv_cubit_bind_bo_locked(ws, bo, true);
         bo->bound = false;
      }
      (void)cubit_intel_close_buffer(ws->endpoint, bo->handle);
      if (ws->allocated_bytes >= bo->base.size)
         ws->allocated_bytes -= bo->base.size;
   }
   simple_mtx_unlock(&ws->lock);
   free(bo);
}

#define CUBIT_SCANOUT_IMPORT_MAGIC 0x4355425453434E31ull
#define CUBIT_SURFACE_IMPORT_MAGIC 0x4355425453524631ull

struct cubit_scanout_import_desc {
   uint64_t magic;
   uint64_t slot;
   uint64_t secret_lo;
   uint64_t secret_hi;
   uint64_t pitch;
};

struct cubit_surface_import_desc {
   uint64_t magic;
   uint64_t export_id;
   uint64_t token_lo;
   uint64_t token_hi;
   uint64_t width_height_pitch;
   uint64_t format_tiling;
};

static VkResult
radv_cubit_buffer_from_ptr(struct radeon_winsys *rws, void *pointer, uint64_t size,
                           unsigned priority, struct radeon_winsys_bo **out_bo)
{
   (void)priority;
   struct radv_cubit_winsys *ws = radv_cubit_ws(rws);
   if (!ws || !pointer || !out_bo || size == 0)
      return VK_ERROR_INVALID_EXTERNAL_HANDLE;
   *out_bo = NULL;

   const uint64_t magic = *(const uint64_t *)pointer;
   const bool is_scanout = (magic == CUBIT_SCANOUT_IMPORT_MAGIC);
   const bool is_surface = (magic == CUBIT_SURFACE_IMPORT_MAGIC);
   if (!is_scanout && !is_surface)
      return VK_ERROR_INVALID_EXTERNAL_HANDLE;

   const uint64_t aligned_size = align64(size, 4096u);
   struct radv_cubit_bo *bo = calloc(1, sizeof(*bo));
   if (!bo)
      return VK_ERROR_OUT_OF_HOST_MEMORY;

   simple_mtx_lock(&ws->lock);
   uint32_t handle = 0;
   uint64_t bo_bytes = 0;
   uint64_t meta = 0;
   if (is_scanout) {
      const struct cubit_scanout_import_desc *desc =
         (const struct cubit_scanout_import_desc *)pointer;
      if (desc->slot > 2 ||
          cubit_intel_import_scanout(ws->endpoint, (uint32_t)desc->slot,
                                     desc->secret_lo, desc->secret_hi,
                                     &handle, &bo_bytes) != 0 ||
          handle == 0 || bo_bytes < aligned_size) {
         if (handle != 0)
            (void)cubit_intel_close_buffer(ws->endpoint, handle);
         simple_mtx_unlock(&ws->lock);
         free(bo);
         return VK_ERROR_INVALID_EXTERNAL_HANDLE;
      }
      bo->base.initial_domain = RADEON_DOMAIN_VRAM;
   } else {
      const struct cubit_surface_import_desc *sdesc =
         (const struct cubit_surface_import_desc *)pointer;
      if (sdesc->export_id == 0 || sdesc->export_id > UINT32_MAX ||
          cubit_radeon_import_surface(ws->endpoint, (uint32_t)sdesc->export_id,
                                      sdesc->token_lo, sdesc->token_hi,
                                      &handle, &bo_bytes, &meta) != 0 ||
          handle == 0 || bo_bytes < aligned_size) {
         if (handle != 0)
            (void)cubit_intel_close_buffer(ws->endpoint, handle);
         simple_mtx_unlock(&ws->lock);
         free(bo);
         return VK_ERROR_INVALID_EXTERNAL_HANDLE;
      }
      (void)meta;
      bo->base.initial_domain = RADEON_DOMAIN_VRAM | RADEON_DOMAIN_GTT;
   }

   const uint64_t align_va = (aligned_size >= 2ull * 1024ull * 1024ull)
      ? (2ull * 1024ull * 1024ull) : (256u * 1024u);
   const uint64_t va = align64(ws->next_va, align_va);
   ws->next_va = va + align64(aligned_size, 65536ull);

   bo->handle = handle;
   bo->base.va = va;
   bo->base.size = aligned_size;
   bo->base.is_local = is_scanout;
   bo->base.use_global_list = true;
   bo->base.obj_id = ++ws->next_obj_id;

   VkResult bind_res = radv_cubit_bind_bo_locked(ws, bo, false);
   if (bind_res != VK_SUCCESS) {
      (void)cubit_intel_close_buffer(ws->endpoint, handle);
      simple_mtx_unlock(&ws->lock);
      free(bo);
      return bind_res;
   }
   bo->bound = true;
   ws->allocated_bytes += aligned_size;

   simple_mtx_unlock(&ws->lock);
   *out_bo = &bo->base;
   return VK_SUCCESS;
}

static VkResult
radv_cubit_buffer_from_fd(struct radeon_winsys *rws, int fd, unsigned priority,
                          struct radeon_winsys_bo **out_bo, uint64_t *alloc_size)
{
   (void)rws; (void)fd; (void)priority; (void)out_bo; (void)alloc_size;
   return VK_ERROR_FEATURE_NOT_PRESENT;
}

static bool
radv_cubit_buffer_get_fd(struct radeon_winsys *rws, struct radeon_winsys_bo *bo, int *fd)
{
   (void)rws; (void)bo; (void)fd;
   return false;
}

static bool
radv_cubit_buffer_get_flags_from_fd(struct radeon_winsys *rws, int fd,
                                    enum radeon_bo_domain *domains,
                                    enum radeon_bo_flag *flags)
{
   (void)rws; (void)fd; (void)domains; (void)flags;
   return false;
}

static void
radv_cubit_buffer_set_metadata(struct radeon_winsys *rws, struct radeon_winsys_bo *rbo,
                               struct radeon_bo_metadata *md)
{
   (void)rws;
   struct radv_cubit_bo *bo = radv_cubit_bo_cast(rbo);
   if (bo && md)
      bo->md = *md;
}

static void
radv_cubit_buffer_get_metadata(struct radeon_winsys *rws, struct radeon_winsys_bo *rbo,
                               struct radeon_bo_metadata *md)
{
   (void)rws;
   struct radv_cubit_bo *bo = radv_cubit_bo_cast(rbo);
   if (bo && md)
      *md = bo->md;
}

static VkResult
radv_cubit_buffer_virtual_bind(struct radeon_winsys *rws, struct radeon_winsys_bo *parent,
                               uint64_t offset, uint64_t size, struct radeon_winsys_bo *bo,
                               uint64_t bo_offset)
{
   (void)rws; (void)parent; (void)offset; (void)size; (void)bo; (void)bo_offset;
   return VK_SUCCESS;
}

static VkResult
radv_cubit_buffer_make_resident(struct radeon_winsys *rws, struct radeon_winsys_bo *bo,
                                bool resident)
{
   (void)rws; (void)bo; (void)resident;
   return VK_SUCCESS;
}

static VkResult
radv_cubit_ctx_create(struct radeon_winsys *rws, enum radeon_ctx_priority priority,
                      struct radeon_winsys_ctx **out_ctx)
{
   (void)priority;
   struct radv_cubit_ctx *ctx = calloc(1, sizeof(*ctx));
   if (!ctx)
      return VK_ERROR_OUT_OF_HOST_MEMORY;
   ctx->ws = radv_cubit_ws(rws);
   *out_ctx = (struct radeon_winsys_ctx *)ctx;
   return VK_SUCCESS;
}

static void
radv_cubit_ctx_destroy(struct radeon_winsys_ctx *rctx)
{
   free(rctx);
}

static bool
radv_cubit_ctx_wait_idle(struct radeon_winsys_ctx *rctx, enum amd_ip_type ip_type, int ring_index)
{
   (void)ip_type;
   (void)ring_index;
   struct radv_cubit_ctx *ctx = (struct radv_cubit_ctx *)rctx;
   if (!ctx || !ctx->ws)
      return true;
   if (ctx->last_signal == 0 || !ctx->ws->queue_open)
      return true;
   return cubit_gpu_queue_wait(ctx->ws->endpoint, 0, ctx->last_signal, CUBIT_GPU_NO_TIMEOUT) ==
          CUBIT_GPU_QUEUE_OK;
}

static int
radv_cubit_ctx_set_pstate(struct radeon_winsys_ctx *rctx, uint32_t pstate, uint64_t timeout)
{
   (void)rctx; (void)pstate; (void)timeout;
   return 0;
}

static enum radeon_bo_domain
radv_cubit_cs_domain(const struct radeon_winsys *rws)
{
   (void)rws;
   return RADEON_DOMAIN_VRAM;
}

static struct ac_cmdbuf *
radv_cubit_cs_create(struct radeon_winsys *rws, enum amd_ip_type ip_type, bool is_secondary)
{
   struct radv_cubit_cs *cs = calloc(1, sizeof(*cs));
   if (!cs)
      return NULL;
   cs->ws = radv_cubit_ws(rws);
   cs->ip_type = ip_type;
   cs->is_secondary = is_secondary;

   const uint64_t init_bytes = 64 * 1024;
   struct radeon_winsys_bo *rbo = NULL;
   if (radv_cubit_buffer_create(rws, init_bytes, 4096, RADEON_DOMAIN_VRAM,
                                RADEON_FLAG_CPU_ACCESS, RADV_BO_PRIORITY_CS, 0, &rbo) != VK_SUCCESS) {
      free(cs);
      return NULL;
   }
   void *ptr = radv_cubit_buffer_map(rws, rbo, false, NULL);
   if (!ptr) {
      radv_cubit_buffer_destroy(rws, rbo);
      free(cs);
      return NULL;
   }
   cs->bo = radv_cubit_bo_cast(rbo);
   cs->base.buf = (uint32_t *)ptr;
   cs->base.max_dw = (uint32_t)(init_bytes / 4u);
   cs->base.cdw = 0;
   return &cs->base;
}

static void
radv_cubit_cs_destroy(struct ac_cmdbuf *rcs)
{
   struct radv_cubit_cs *cs = radv_cubit_cs_cast(rcs);
   if (!cs)
      return;
   if (cs->bo)
      radv_cubit_buffer_destroy(&cs->ws->base, &cs->bo->base);
   free(cs);
}

static void
radv_cubit_cs_reset(struct ac_cmdbuf *rcs)
{
   if (rcs) {
      struct radv_cubit_cs *cs = radv_cubit_cs_cast(rcs);
      rcs->cdw = 0;
      rcs->reserved_dw = 0;
      cs->last_cp_dma_header = NULL;
   }
}

static void
radv_cubit_cs_set_last_cp_dma_header(struct ac_cmdbuf *rcs, uint32_t *ib_ptr)
{
   struct radv_cubit_cs *cs = radv_cubit_cs_cast(rcs);
   if (cs)
      cs->last_cp_dma_header = ib_ptr;
}

static uint32_t *
radv_cubit_cs_get_last_cp_dma_header(struct ac_cmdbuf *rcs)
{
   struct radv_cubit_cs *cs = radv_cubit_cs_cast(rcs);
   return cs ? cs->last_cp_dma_header : NULL;
}

static bool
radv_cubit_cs_chain(struct ac_cmdbuf *cs, struct ac_cmdbuf *next_cs, bool pre_en)
{
   (void)cs; (void)next_cs; (void)pre_en;
   return false;
}

static void
radv_cubit_cs_unchain(struct ac_cmdbuf *cs)
{
   (void)cs;
}

static void
radv_cubit_cs_pad(struct ac_cmdbuf *rcs, unsigned leave_dw_space)
{
   if (!rcs)
      return;
   while ((rcs->cdw & 7u) != 0 && rcs->cdw + leave_dw_space < rcs->max_dw)
      rcs->buf[rcs->cdw++] = 0xFFFF1000u; /* GFX10 PM4 Type-3 NOP */
}

static VkResult
radv_cubit_cs_finalize(struct ac_cmdbuf *rcs)
{
   radv_cubit_cs_pad(rcs, 0);
   return VK_SUCCESS;
}

static void
radv_cubit_cs_grow(struct ac_cmdbuf *rcs, size_t min_size)
{
   struct radv_cubit_cs *cs = radv_cubit_cs_cast(rcs);
   if (!cs || !cs->ws)
      return;
   uint64_t new_dw = MAX2((uint64_t)cs->base.max_dw * 2ull,
                          (uint64_t)cs->base.cdw + (uint64_t)min_size + 1024ull);
   uint64_t new_bytes = align64(new_dw * 4ull, 65536ull);
   if (new_bytes > 16ull * 1024ull * 1024ull)
      return;

   struct radeon_winsys_bo *rbo = NULL;
   if (radv_cubit_buffer_create(&cs->ws->base, new_bytes, 4096, RADEON_DOMAIN_VRAM,
                                RADEON_FLAG_CPU_ACCESS, RADV_BO_PRIORITY_CS, 0, &rbo) != VK_SUCCESS)
      return;
   void *ptr = radv_cubit_buffer_map(&cs->ws->base, rbo, false, NULL);
   if (!ptr) {
      radv_cubit_buffer_destroy(&cs->ws->base, rbo);
      return;
   }
   ptrdiff_t dma_hdr_off = -1;
   if (cs->last_cp_dma_header && cs->base.buf &&
       cs->last_cp_dma_header >= cs->base.buf &&
       cs->last_cp_dma_header < cs->base.buf + cs->base.cdw) {
      dma_hdr_off = cs->last_cp_dma_header - cs->base.buf;
   }
   if (cs->base.buf && cs->base.cdw > 0)
      memcpy(ptr, cs->base.buf, (size_t)cs->base.cdw * 4u);
   if (cs->bo)
      radv_cubit_buffer_destroy(&cs->ws->base, &cs->bo->base);
   cs->bo = radv_cubit_bo_cast(rbo);
   cs->base.buf = (uint32_t *)ptr;
   cs->base.max_dw = (uint32_t)(new_bytes / 4u);
   cs->last_cp_dma_header = (dma_hdr_off >= 0) ? (cs->base.buf + dma_hdr_off) : NULL;
}

static void
radv_cubit_cs_add_buffer(struct ac_cmdbuf *cs, struct radeon_winsys_bo *bo)
{
   (void)cs; (void)bo;
}

static void
radv_cubit_cs_execute_secondary(struct ac_cmdbuf *parent, struct ac_cmdbuf *child, bool allow_ib2)
{
   (void)allow_ib2;
   if (!parent || !child || child->cdw == 0)
      return;
   if (parent->cdw + child->cdw > parent->max_dw)
      radv_cubit_cs_grow(parent, child->cdw);
   if (parent->cdw + child->cdw <= parent->max_dw) {
      memcpy(parent->buf + parent->cdw, child->buf, (size_t)child->cdw * 4u);
      parent->cdw += child->cdw;
   }
}

static void
radv_cubit_cs_execute_ib(struct ac_cmdbuf *rcs, struct radeon_winsys_bo *bo,
                         const uint64_t va, const uint32_t cdw, const bool predicate)
{
   const uint64_t ib_va = bo ? bo->va : va;
   if (!rcs || cdw == 0 || ib_va == 0)
      return;
   if (rcs->cdw + 4 > rcs->max_dw)
      radv_cubit_cs_grow(rcs, 4);
   if (rcs->cdw + 4 <= rcs->max_dw) {
      rcs->buf[rcs->cdw++] = 0xC0023F00u | (predicate ? 1u : 0u); /* PM4 Type-3 INDIRECT_BUFFER */
      rcs->buf[rcs->cdw++] = (uint32_t)(ib_va & 0xFFFFFFFCu);
      rcs->buf[rcs->cdw++] = (uint32_t)(ib_va >> 32);
      rcs->buf[rcs->cdw++] = cdw & 0x000FFFFFu;
   }
}

static void
radv_cubit_cs_chain_dgc_ib(struct ac_cmdbuf *cs, uint64_t va, uint32_t cdw,
                           uint64_t trailer_va, const bool predicate)
{
   (void)trailer_va;
   radv_cubit_cs_execute_ib(cs, NULL, va, cdw, predicate);
}

static void
radv_cubit_cs_dump(struct ac_cmdbuf *cs, FILE *file, const int *trace_ids,
                   int trace_id_count, enum radv_cs_dump_type type)
{
   (void)cs; (void)file; (void)trace_ids; (void)trace_id_count; (void)type;
}

static void
radv_cubit_cs_annotate(struct ac_cmdbuf *cs, const char *marker)
{
   (void)cs; (void)marker;
}

static VkResult
radv_cubit_submit_one_cs(struct radv_cubit_ctx *ctx, struct ac_cmdbuf *rcs)
{
   struct radv_cubit_cs *cs = radv_cubit_cs_cast(rcs);
   if (!cs || !cs->bo || cs->base.cdw == 0)
      return VK_SUCCESS;

   struct cubit_gpu_job job;
   memset(&job, 0, sizeof(job));
   job.operation = CUBIT_GPU_EXECUTE;
   job.context = 0;
   job.handle = cs->bo->handle;
   job.offset = 0;
   job.bytes = cs->base.cdw * 4u;
   job.kinds = CUBIT_GPU_KIND_RENDER;
   job.gpu = cs->bo->base.va;
   job.deadline_us = CUBIT_GPU_NO_DEADLINE;

   uint64_t sig = 0;
   enum cubit_gpu_queue_status st = cubit_gpu_queue_submit(ctx->ws->endpoint, &job, &sig);
   if (st != CUBIT_GPU_QUEUE_OK) {
      ctx->ws->lost = true;
      return VK_ERROR_DEVICE_LOST;
   }
   ctx->last_signal = sig;
   return VK_SUCCESS;
}

static VkResult
radv_cubit_cs_submit(struct radeon_winsys_ctx *rctx,
                     const struct radv_winsys_submit_info *submit,
                     uint32_t wait_count, const struct vk_sync_wait *waits,
                     uint32_t signal_count, const struct vk_sync_signal *signals)
{
   (void)wait_count; (void)waits; (void)signal_count; (void)signals;
   struct radv_cubit_ctx *ctx = (struct radv_cubit_ctx *)rctx;
   if (!ctx || !ctx->ws || !submit)
      return VK_ERROR_INITIALIZATION_FAILED;

   struct radv_cubit_winsys *ws = ctx->ws;
   simple_mtx_lock(&ws->lock);
   VkResult res = radv_cubit_ensure_queue_locked(ws);
   if (res != VK_SUCCESS) {
      simple_mtx_unlock(&ws->lock);
      return res;
   }

   for (unsigned i = 0; i < submit->initial_preamble_count; i++) {
      res = radv_cubit_submit_one_cs(ctx, submit->initial_preamble_cs[i]);
      if (res != VK_SUCCESS) {
         simple_mtx_unlock(&ws->lock);
         return res;
      }
   }
   if (submit->initial_preamble_count == 0) {
      for (unsigned i = 0; i < submit->continue_preamble_count; i++) {
         res = radv_cubit_submit_one_cs(ctx, submit->continue_preamble_cs[i]);
         if (res != VK_SUCCESS) {
            simple_mtx_unlock(&ws->lock);
            return res;
         }
      }
   }
   for (unsigned i = 0; i < submit->cs_count; i++) {
      res = radv_cubit_submit_one_cs(ctx, submit->cs_array[i]);
      if (res != VK_SUCCESS) {
         simple_mtx_unlock(&ws->lock);
         return res;
      }
   }
   for (unsigned i = 0; i < submit->postamble_count; i++) {
      res = radv_cubit_submit_one_cs(ctx, submit->postamble_cs[i]);
      if (res != VK_SUCCESS) {
         simple_mtx_unlock(&ws->lock);
         return res;
      }
   }

   if (ctx->last_signal == 0) {
      struct cubit_gpu_job sig_job;
      memset(&sig_job, 0, sizeof(sig_job));
      sig_job.operation = CUBIT_GPU_SIGNAL;
      sig_job.context = 0;
      sig_job.deadline_us = CUBIT_GPU_NO_DEADLINE;
      uint64_t sig = 0;
      if (cubit_gpu_queue_submit(ws->endpoint, &sig_job, &sig) == CUBIT_GPU_QUEUE_OK)
         ctx->last_signal = sig;
   }
   const uint64_t submit_seq = ctx->last_signal;
   simple_mtx_unlock(&ws->lock);

   for (uint32_t i = 0; i < wait_count; i++) {
      if (waits && waits[i].sync && waits[i].sync->type == &radv_cubit_sync_type) {
         struct radv_cubit_sync *s = (struct radv_cubit_sync *)waits[i].sync;
         s->signal_seq = 0;
         s->signaled = false;
      }
   }
   bool attached_gpu_sync = false;
   for (uint32_t i = 0; i < signal_count; i++) {
      if (signals && signals[i].sync && signals[i].sync->type == &radv_cubit_sync_type) {
         struct radv_cubit_sync *s = (struct radv_cubit_sync *)signals[i].sync;
         if (submit_seq != 0) {
            s->endpoint = ws->endpoint;
            s->signal_seq = submit_seq;
            s->signaled = false;
            attached_gpu_sync = true;
         } else {
            s->signal_seq = 0;
            s->signaled = true;
         }
      }
   }
   if (!attached_gpu_sync && submit_seq != 0) {
      if (cubit_gpu_queue_wait(ws->endpoint, 0, submit_seq, CUBIT_GPU_NO_TIMEOUT) !=
          CUBIT_GPU_QUEUE_OK) {
         ws->lost = true;
         return VK_ERROR_DEVICE_LOST;
      }
   }
   return VK_SUCCESS;
}

static void
radv_cubit_dump_bo_ranges(struct radeon_winsys *ws, FILE *file)
{
   (void)ws; (void)file;
}

static void
radv_cubit_dump_bo_log(struct radeon_winsys *ws, FILE *file)
{
   (void)ws; (void)file;
}

static bool
radv_cubit_bo_wait_for_idle(struct radeon_winsys *ws, struct radeon_winsys_bo *bo)
{
   (void)ws; (void)bo;
   return true;
}

static int
radv_cubit_get_fd(struct radeon_winsys *ws)
{
   (void)ws;
   return -1;
}

static struct util_sync_provider *
radv_cubit_get_sync_provider(struct radeon_winsys *ws)
{
   (void)ws;
   return NULL;
}

static VkResult
radv_cubit_copy_sync_payloads(struct vk_device *device,
                              uint32_t wait_count, const struct vk_sync_wait *waits,
                              uint32_t signal_count, const struct vk_sync_signal *signals)
{
   (void)device;
   for (uint32_t i = 0; i < wait_count; i++) {
      if (waits && waits[i].sync && waits[i].sync->type == &radv_cubit_sync_type)
         ((struct radv_cubit_sync *)waits[i].sync)->signaled = false;
   }
   for (uint32_t i = 0; i < signal_count; i++) {
      if (signals && signals[i].sync && signals[i].sync->type == &radv_cubit_sync_type)
         ((struct radv_cubit_sync *)signals[i].sync)->signaled = true;
   }
   return VK_SUCCESS;
}

static int
radv_cubit_reserve_vmid(struct radeon_winsys *ws)
{
   (void)ws;
   return 0;
}

static void
radv_cubit_unreserve_vmid(struct radeon_winsys *ws)
{
   (void)ws;
}

VkResult
radv_cubit_winsys_create(struct radv_physical_device *pdev, struct radeon_winsys **out_ws)
{
   if (!pdev || !out_ws)
      return VK_ERROR_INITIALIZATION_FAILED;
   struct radv_instance *instance = radv_physical_device_instance(pdev);
   if (!instance || !cubit_endpoint_present(instance->cubit_provider.endpoint))
      return VK_ERROR_INITIALIZATION_FAILED;

   struct radv_cubit_winsys *ws = calloc(1, sizeof(*ws));
   if (!ws)
      return VK_ERROR_OUT_OF_HOST_MEMORY;

   ws->endpoint = instance->cubit_provider.endpoint;
   simple_mtx_init(&ws->lock, mtx_plain);
   ws->next_va = 0x0000000100000000ull; /* 4 GiB base in 48-bit GMC GPUVM */
   ws->next_va_32 = 0x00100000ull;      /* 1 MiB..3.75 GiB 32-bit VA bump arena */

   ws->base.destroy = radv_cubit_ws_destroy;
   ws->base.query_value = radv_cubit_query_value;
   ws->base.read_registers = radv_cubit_read_registers;
   ws->base.query_gpuvm_fault = radv_cubit_query_gpuvm_fault;
   ws->base.buffer_create = radv_cubit_buffer_create;
   ws->base.buffer_destroy = radv_cubit_buffer_destroy;
   ws->base.buffer_map = radv_cubit_buffer_map;
   ws->base.buffer_from_ptr = radv_cubit_buffer_from_ptr;
   ws->base.buffer_from_fd = radv_cubit_buffer_from_fd;
   ws->base.buffer_get_fd = radv_cubit_buffer_get_fd;
   ws->base.buffer_get_flags_from_fd = radv_cubit_buffer_get_flags_from_fd;
   ws->base.buffer_unmap = radv_cubit_buffer_unmap;
   ws->base.buffer_set_metadata = radv_cubit_buffer_set_metadata;
   ws->base.buffer_get_metadata = radv_cubit_buffer_get_metadata;
   ws->base.buffer_virtual_bind = radv_cubit_buffer_virtual_bind;
   ws->base.buffer_make_resident = radv_cubit_buffer_make_resident;
   ws->base.ctx_create = radv_cubit_ctx_create;
   ws->base.ctx_destroy = radv_cubit_ctx_destroy;
   ws->base.ctx_wait_idle = radv_cubit_ctx_wait_idle;
   ws->base.ctx_set_pstate = radv_cubit_ctx_set_pstate;
   ws->base.cs_domain = radv_cubit_cs_domain;
   ws->base.cs_create = radv_cubit_cs_create;
   ws->base.cs_destroy = radv_cubit_cs_destroy;
   ws->base.cs_reset = radv_cubit_cs_reset;
   ws->base.cs_chain = radv_cubit_cs_chain;
   ws->base.cs_unchain = radv_cubit_cs_unchain;
   ws->base.cs_finalize = radv_cubit_cs_finalize;
   ws->base.cs_grow = radv_cubit_cs_grow;
   ws->base.cs_set_last_cp_dma_header = radv_cubit_cs_set_last_cp_dma_header;
   ws->base.cs_get_last_cp_dma_header = radv_cubit_cs_get_last_cp_dma_header;
   ws->base.cs_submit = radv_cubit_cs_submit;
   ws->base.cs_add_buffer = radv_cubit_cs_add_buffer;
   ws->base.cs_execute_secondary = radv_cubit_cs_execute_secondary;
   ws->base.cs_execute_ib = radv_cubit_cs_execute_ib;
   ws->base.cs_chain_dgc_ib = radv_cubit_cs_chain_dgc_ib;
   ws->base.cs_dump = radv_cubit_cs_dump;
   ws->base.cs_annotate = radv_cubit_cs_annotate;
   ws->base.cs_pad = radv_cubit_cs_pad;
   ws->base.dump_bo_ranges = radv_cubit_dump_bo_ranges;
   ws->base.dump_bo_log = radv_cubit_dump_bo_log;
   ws->base.bo_wait_for_idle = radv_cubit_bo_wait_for_idle;
   ws->base.get_fd = radv_cubit_get_fd;
   ws->base.get_sync_provider = radv_cubit_get_sync_provider;
   ws->base.copy_sync_payloads = radv_cubit_copy_sync_payloads;
   ws->base.reserve_vmid = radv_cubit_reserve_vmid;
   ws->base.unreserve_vmid = radv_cubit_unreserve_vmid;

   *out_ws = &ws->base;
   return VK_SUCCESS;
}

VkResult
radv_cubit_check_status(struct vk_device *vk_dev)
{
   if (!vk_dev)
      return VK_ERROR_DEVICE_LOST;
   struct radv_device *device = container_of(vk_dev, struct radv_device, vk);
   if (!device->ws)
      return VK_ERROR_DEVICE_LOST;
   struct radv_cubit_winsys *ws = radv_cubit_ws(device->ws);
   if (ws->lost)
      return VK_ERROR_DEVICE_LOST;
   if (cubit_intel_session_status(ws->endpoint) != 0) {
      ws->lost = true;
      return VK_ERROR_DEVICE_LOST;
   }
   return VK_SUCCESS;
}
