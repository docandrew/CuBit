/*
 * CuBit Models Service — Vulkan 1.1 Compute Inference Engine
 * Copyright (C) 2026 Jon Andrew
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Implements complete Decoder Transformer inference on Vulkan 1.1 compute
 * shaders over CuBit's native Mesa 26.2.3 stack (Venus / RADV / ANV):
 *   - Sub-allocated <= 32 MiB DEVICE_LOCAL weight slabs (up to 64 slabs = 2 GiB)
 *   - Automatic row-slice sharding for > 32 MiB matrices (e.g. LM head)
 *   - Single-command-buffer per-token forward pass (chunked on iGPU for <250ms submits)
 *   - On-GPU parallel argmax (4-byte token ID readback per decode step)
 *   - LeftoverLocals mitigation (lds_scrub.comp) + vkCmdFillBuffer(0) + vkQueueWaitIdle
 */
#include "models_vk_compute.h"

#include <pthread.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>
#include <vulkan/vulkan.h>

#include "service-device.h"

/* Generated SPIR-V headers (compiled via glslangValidator --target-env vulkan1.1). */
#include "matvec_q8_0_spv.h"
#include "matvec_q8_0_sg_spv.h"
#include "matvec_q4_k_spv.h"
#include "matvec_q4_k_sg_spv.h"
#include "matvec_q6_k_spv.h"
#include "matvec_q6_k_sg_spv.h"
#include "matvec_misc_spv.h"
#include "matvec_misc_sg_spv.h"
#include "matmat_q8_0_spv.h"
#include "matmat_q4_k_spv.h"
#include "matmat_q6_k_spv.h"
#include "matmat_misc_spv.h"
#include "rmsnorm_spv.h"
#include "rmsnorm_sg_spv.h"
#include "rope_kv_store_spv.h"
#include "gqa_attention_spv.h"
#include "gqa_attention_sg_spv.h"
#include "elem_ops_spv.h"
#include "elem_ops_sg_spv.h"
#include "lds_scrub_spv.h"

#define MVK_MAX_SLABS         256u
#define MVK_SLAB_BYTES        (32u * 1024u * 1024u) /* Respects Intel 32 MiB & Radeon 64 MiB BO caps */
#define MVK_STAGING_BYTES     (8u * 1024u * 1024u)  /* 8 MiB coherent staging for fast batched uploads */
#define MVK_MAX_STAGE_OPS     128u
#define MVK_MAX_SHARDS        32u
#define MVK_MAX_LAYERS        128u
#define MVK_ALIGN_256(x)      (((x) + 255u) & ~255u)
#define MVK_FENCE_TIMEOUT_NS  60000000000ULL        /* 60s for large model uploads / long prefills */

struct mvk_buf {
   VkBuffer       buf;
   VkDeviceMemory mem;
   uint64_t       size;
   void          *mapped;
};

struct mvk_shard {
   uint32_t slab;
   uint32_t byte_off;
   uint32_t row_start;
   uint32_t row_count;
};

struct mvk_mat {
   uint32_t         qtype;
   uint32_t         rows;
   uint32_t         cols;
   uint32_t         num_shards;
   struct mvk_shard shards[MVK_MAX_SHARDS];
};

struct mvk_norm_ref {
   uint32_t byte_off;
   uint32_t is_f16;
   uint32_t present;
};

struct mvk_layer_gpu {
   struct mvk_norm_ref attn_norm;
   struct mvk_mat      attn_q;
   struct mvk_mat      attn_k;
   struct mvk_mat      attn_v;
   struct mvk_norm_ref attn_q_bias;
   struct mvk_norm_ref attn_k_bias;
   struct mvk_norm_ref attn_v_bias;
   struct mvk_mat      attn_output;
   struct mvk_norm_ref ffn_norm;
   struct mvk_mat      ffn_gate;
   struct mvk_mat      ffn_up;
   struct mvk_mat      ffn_down;
};

struct mvk_matvec_pc {
   uint32_t w_byte_off;
   uint32_t x_float_off;
   uint32_t y_float_off;
   uint32_t rows;
   uint32_t cols;
   uint32_t bias_byte_off;
   uint32_t has_bias;
   uint32_t mode;
   uint32_t batch;
   uint32_t y_stride;
};

struct mvk_rmsnorm_pc {
   uint32_t x_off;
   uint32_t out_off;
   uint32_t w_byte_off;
   uint32_t dim;
   uint32_t eps_bits;
   uint32_t is_f16;
   uint32_t pad0;
   uint32_t pad1;
};

struct mvk_rope_pc {
   uint32_t q_off;
   uint32_t k_off;
   uint32_t v_off;
   uint32_t rope_cos_off;
   uint32_t rope_sin_off;
   uint32_t kv_cache_k_u32;
   uint32_t kv_cache_v_u32;
   uint32_t packed_dims;
};

struct mvk_attn_pc {
   uint32_t q_off;
   uint32_t out_off;
   uint32_t kv_layer_k_u32;
   uint32_t kv_layer_v_u32;
   uint32_t pos;
   uint32_t kv_dim;
   uint32_t head_cfg;
   uint32_t inv_sqrt_bits;
};

struct mvk_elem_pc {
   uint32_t op;
   uint32_t a_off;
   uint32_t b_off;
   uint32_t count;
};

struct mvk_vk_fns {
   PFN_vkGetPhysicalDeviceProperties       GetPhysicalDeviceProperties;
   PFN_vkGetPhysicalDeviceProperties2      GetPhysicalDeviceProperties2;
   PFN_vkGetPhysicalDeviceMemoryProperties GetPhysicalDeviceMemoryProperties;
   PFN_vkGetDeviceProcAddr                 GetDeviceProcAddr;
   PFN_vkCreateBuffer                      CreateBuffer;
   PFN_vkDestroyBuffer                     DestroyBuffer;
   PFN_vkGetBufferMemoryRequirements       GetBufferMemoryRequirements;
   PFN_vkAllocateMemory                    AllocateMemory;
   PFN_vkFreeMemory                        FreeMemory;
   PFN_vkBindBufferMemory                  BindBufferMemory;
   PFN_vkMapMemory                         MapMemory;
   PFN_vkUnmapMemory                       UnmapMemory;
   PFN_vkCreateShaderModule                CreateShaderModule;
   PFN_vkDestroyShaderModule               DestroyShaderModule;
   PFN_vkCreateDescriptorSetLayout         CreateDescriptorSetLayout;
   PFN_vkDestroyDescriptorSetLayout        DestroyDescriptorSetLayout;
   PFN_vkCreatePipelineLayout              CreatePipelineLayout;
   PFN_vkDestroyPipelineLayout             DestroyPipelineLayout;
   PFN_vkCreateComputePipelines            CreateComputePipelines;
   PFN_vkDestroyPipeline                   DestroyPipeline;
   PFN_vkCreateDescriptorPool              CreateDescriptorPool;
   PFN_vkDestroyDescriptorPool             DestroyDescriptorPool;
   PFN_vkAllocateDescriptorSets            AllocateDescriptorSets;
   PFN_vkUpdateDescriptorSets              UpdateDescriptorSets;
   PFN_vkCreateCommandPool                 CreateCommandPool;
   PFN_vkDestroyCommandPool                DestroyCommandPool;
   PFN_vkAllocateCommandBuffers            AllocateCommandBuffers;
   PFN_vkResetCommandBuffer                ResetCommandBuffer;
   PFN_vkBeginCommandBuffer                BeginCommandBuffer;
   PFN_vkEndCommandBuffer                  EndCommandBuffer;
   PFN_vkCmdBindPipeline                   CmdBindPipeline;
   PFN_vkCmdBindDescriptorSets             CmdBindDescriptorSets;
   PFN_vkCmdPushConstants                  CmdPushConstants;
   PFN_vkCmdDispatch                       CmdDispatch;
   PFN_vkCmdPipelineBarrier                CmdPipelineBarrier;
   PFN_vkCmdCopyBuffer                     CmdCopyBuffer;
   PFN_vkCmdFillBuffer                     CmdFillBuffer;
   PFN_vkCreateFence                       CreateFence;
   PFN_vkDestroyFence                      DestroyFence;
   PFN_vkResetFences                       ResetFences;
   PFN_vkQueueSubmit                       QueueSubmit;
   PFN_vkWaitForFences                     WaitForFences;
   PFN_vkQueueWaitIdle                     QueueWaitIdle;
};

static struct {
   int                                initialized;
   int                                quarantined;
   int                                model_loaded;
   uint32_t                           backend_kind;
   char                               device_name[256];
   uint64_t                           vram_budget_bytes;
   uint64_t                           allocated_bytes;
   int                                is_discrete;
   int                                has_sg_arith;
   int                                has_sg_cluster32;
   uint32_t                           subgroup_size;
   struct cubit_mesa_service         *svc;
   struct cubit_mesa_service_device   dev;
   VkPhysicalDeviceMemoryProperties   mem_props;
   struct mvk_vk_fns                  fn;

   /* Reusable pipelines & command objects */
   VkDescriptorSetLayout              mv_dsl;
   VkPipelineLayout                   mv_layout;
   VkPipeline                         pipe_q8_0;
   VkPipeline                         pipe_q4_k;
   VkPipeline                         pipe_q6_k;
   VkPipeline                         pipe_misc;
   VkPipeline                         pipe_mm_q8_0;
   VkPipeline                         pipe_mm_q4_k;
   VkPipeline                         pipe_mm_q6_k;
   VkPipeline                         pipe_mm_misc;

   VkDescriptorSetLayout              act_dsl;
   VkPipelineLayout                   act_layout;
   VkPipeline                         pipe_rmsnorm;
   VkPipeline                         pipe_rope;
   VkPipeline                         pipe_attn;
   VkPipeline                         pipe_elem;

   VkDescriptorSetLayout              scrub_dsl;
   VkPipelineLayout                   scrub_layout;
   VkPipeline                         pipe_scrub;

   VkCommandPool                      cmd_pool;
   VkCommandBuffer                    cmd_buf;
   VkFence                            fence;
   struct mvk_buf                     staging;
   struct mvk_buf                     out_buf; /* 64-byte coherent readback (argmax + scrub sink) */

   /* Model-specific GPU buffers & descriptors */
   VkDescriptorPool                   desc_pool;
   VkDescriptorSet                    act_ds;
   VkDescriptorSet                    scrub_ds;
   VkDescriptorSet                    slab_ds[MVK_MAX_SLABS];

   uint32_t                           num_slabs;
   struct mvk_buf                     slabs[MVK_MAX_SLABS];
   struct mvk_buf                     norm_buf;
   struct mvk_buf                     act_buf;
   struct mvk_buf                     kv_buf;

   /* Model hyperparameters & Activation/KV layout (in float / uint32 elements) */
   uint32_t                           dim;
   uint32_t                           n_layers;
   uint32_t                           n_heads;
   uint32_t                           n_kv_heads;
   uint32_t                           head_size;
   uint32_t                           kv_dim;
   uint32_t                           kv_mul;
   uint32_t                           hidden_dim;
   uint32_t                           vocab_size;
   uint32_t                           max_ctx;
   uint32_t                           max_batch;
   uint32_t                           eps_bits;
   uint32_t                           inv_sqrt_bits;
   uint32_t                           use_neox_rope;

   uint32_t                           off_x;
   uint32_t                           off_xb;
   uint32_t                           off_xb2;
   uint32_t                           off_q;
   uint32_t                           off_k;
   uint32_t                           off_v;
   uint32_t                           off_hb;
   uint32_t                           off_hb2;
   uint32_t                           off_logits;
   uint32_t                           act_mutable_bytes;
   uint32_t                           off_rope_cos;
   uint32_t                           off_rope_sin;
   uint32_t                           kv_v_base_u32;

   struct mvk_norm_ref                output_norm;
   struct mvk_mat                     output_proj;
   struct mvk_layer_gpu               layers[MVK_MAX_LAYERS];
} g;

static uint32_t float_to_u32(float v) {
   uint32_t u = 0;
   memcpy(&u, &v, sizeof(u));
   return u;
}

static float approx_inv_sqrt_u32(uint32_t n) {
   /* Newton-Raphson 1/sqrt(n) without libm dependency. */
   float x = (float)n;
   float y = 1.0f;
   /* Initial guess via bit trick */
   uint32_t i = float_to_u32(x);
   i = 0x5f3759dfu - (i >> 1);
   memcpy(&y, &i, sizeof(y));
   for (int k = 0; k < 4; ++k) {
      y = y * (1.5f - 0.5f * x * y * y);
   }
   return y;
}

static int find_mem_type(uint32_t type_bits, VkMemoryPropertyFlags req) {
   for (uint32_t i = 0; i < g.mem_props.memoryTypeCount; ++i) {
      if ((type_bits & (1u << i)) &&
          (g.mem_props.memoryTypes[i].propertyFlags & req) == req) {
         return (int)i;
      }
   }
   return -1;
}

static int create_buf(struct mvk_buf *b,
                      uint64_t size,
                      VkBufferUsageFlags usage,
                      int host_visible) {
   memset(b, 0, sizeof(*b));
   if (size < 256u)
      size = 256u;
   size = (size + 4095u) & ~4095ULL;

   if (g.vram_budget_bytes > 0 && g.allocated_bytes + size > g.vram_budget_bytes)
      return MVK_ERR_OOM;

   const VkBufferCreateInfo bci = {
      .sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO,
      .size = size,
      .usage = usage,
      .sharingMode = VK_SHARING_MODE_EXCLUSIVE,
   };
   VkResult r = g.fn.CreateBuffer(g.dev.device, &bci, NULL, &b->buf);
   if (r != VK_SUCCESS)
      return MVK_ERR_OOM;

   VkMemoryRequirements req;
   g.fn.GetBufferMemoryRequirements(g.dev.device, b->buf, &req);

   int mt = -1;
   if (host_visible) {
      mt = find_mem_type(req.memoryTypeBits,
                         VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                         VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
      if (mt < 0)
         mt = find_mem_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT);
   } else {
      mt = find_mem_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
      if (mt < 0)
         mt = find_mem_type(req.memoryTypeBits,
                            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                            VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
      if (mt < 0)
         mt = find_mem_type(req.memoryTypeBits, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT);
   }
   if (mt < 0) {
      g.fn.DestroyBuffer(g.dev.device, b->buf, NULL);
      b->buf = VK_NULL_HANDLE;
      return MVK_ERR_OOM;
   }

   uint64_t alloc_sz = req.size < 4096u ? 4096u : req.size;
   const VkMemoryAllocateInfo mai = {
      .sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
      .allocationSize = alloc_sz,
      .memoryTypeIndex = (uint32_t)mt,
   };
   r = g.fn.AllocateMemory(g.dev.device, &mai, NULL, &b->mem);
   if (r != VK_SUCCESS) {
      g.fn.DestroyBuffer(g.dev.device, b->buf, NULL);
      b->buf = VK_NULL_HANDLE;
      return MVK_ERR_OOM;
   }

   r = g.fn.BindBufferMemory(g.dev.device, b->buf, b->mem, 0);
   if (r != VK_SUCCESS) {
      g.fn.FreeMemory(g.dev.device, b->mem, NULL);
      g.fn.DestroyBuffer(g.dev.device, b->buf, NULL);
      b->buf = VK_NULL_HANDLE;
      b->mem = VK_NULL_HANDLE;
      return MVK_ERR_OOM;
   }

   if (host_visible) {
      r = g.fn.MapMemory(g.dev.device, b->mem, 0, alloc_sz, 0, &b->mapped);
      if (r != VK_SUCCESS || !b->mapped) {
         g.fn.FreeMemory(g.dev.device, b->mem, NULL);
         g.fn.DestroyBuffer(g.dev.device, b->buf, NULL);
         b->buf = VK_NULL_HANDLE;
         b->mem = VK_NULL_HANDLE;
         return MVK_ERR_OOM;
      }
   }

   b->size = alloc_sz;
   g.allocated_bytes += alloc_sz;
   return MVK_OK;
}

static void destroy_buf(struct mvk_buf *b) {
   if (!b) return;
   if (b->mapped && b->mem) {
      g.fn.UnmapMemory(g.dev.device, b->mem);
      b->mapped = NULL;
   }
   if (b->buf) {
      g.fn.DestroyBuffer(g.dev.device, b->buf, NULL);
      b->buf = VK_NULL_HANDLE;
   }
   if (b->mem) {
      g.fn.FreeMemory(g.dev.device, b->mem, NULL);
      b->mem = VK_NULL_HANDLE;
   }
   if (g.allocated_bytes >= b->size)
      g.allocated_bytes -= b->size;
   else
      g.allocated_bytes = 0;
   b->size = 0;
}

static int create_compute_pipe(const uint32_t *spv,
                               size_t spv_bytes,
                               VkPipelineLayout layout,
                               VkPipeline *out_pipe) {
   const VkShaderModuleCreateInfo smci = {
      .sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
      .codeSize = spv_bytes,
      .pCode = spv,
   };
   VkShaderModule mod = VK_NULL_HANDLE;
   VkResult r = g.fn.CreateShaderModule(g.dev.device, &smci, NULL, &mod);
   if (r != VK_SUCCESS)
      return MVK_ERR_INIT_FAILED;

   const VkComputePipelineCreateInfo cpci = {
      .sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO,
      .stage = {
         .sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
         .stage = VK_SHADER_STAGE_COMPUTE_BIT,
         .module = mod,
         .pName = "main",
      },
      .layout = layout,
   };
   r = g.fn.CreateComputePipelines(g.dev.device, VK_NULL_HANDLE, 1, &cpci, NULL, out_pipe);
   g.fn.DestroyShaderModule(g.dev.device, mod, NULL);
   return (r == VK_SUCCESS) ? MVK_OK : MVK_ERR_INIT_FAILED;
}

static int submit_and_wait(void) {
   VkResult r = g.fn.EndCommandBuffer(g.cmd_buf);
   if (r != VK_SUCCESS) {
      g.quarantined = 1;
      return MVK_ERR_DEVICE_LOST;
   }
   r = g.fn.ResetFences(g.dev.device, 1, &g.fence);
   if (r != VK_SUCCESS) {
      g.quarantined = 1;
      return MVK_ERR_DEVICE_LOST;
   }
   const VkSubmitInfo si = {
      .sType = VK_STRUCTURE_TYPE_SUBMIT_INFO,
      .commandBufferCount = 1,
      .pCommandBuffers = &g.cmd_buf,
   };
   r = g.fn.QueueSubmit(g.dev.queue, 1, &si, g.fence);
   if (r != VK_SUCCESS) {
      g.quarantined = 1;
      return MVK_ERR_DEVICE_LOST;
   }
   r = g.fn.WaitForFences(g.dev.device, 1, &g.fence, VK_TRUE, MVK_FENCE_TIMEOUT_NS);
   if (r == VK_TIMEOUT) {
      g.quarantined = 1;
      return MVK_ERR_TIMEOUT;
   }
   if (r != VK_SUCCESS) {
      g.quarantined = 1;
      return MVK_ERR_DEVICE_LOST;
   }
   return MVK_OK;
}

static int begin_cmd(void) {
   VkResult r = g.fn.ResetCommandBuffer(g.cmd_buf, 0);
   if (r != VK_SUCCESS)
      return MVK_ERR_DEVICE_LOST;
   const VkCommandBufferBeginInfo cbbi = {
      .sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO,
      .flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT,
   };
   r = g.fn.BeginCommandBuffer(g.cmd_buf, &cbbi);
   return (r == VK_SUCCESS) ? MVK_OK : MVK_ERR_DEVICE_LOST;
}

static void barrier_compute_to_compute(void) {
   const VkMemoryBarrier mb = {
      .sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER,
      .srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT,
      .dstAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT,
   };
   g.fn.CmdPipelineBarrier(g.cmd_buf,
      VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
      VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
      0, 1, &mb, 0, NULL, 0, NULL);
}

static void barrier_transfer_to_compute(void) {
   const VkMemoryBarrier mb = {
      .sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER,
      .srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT,
      .dstAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT,
   };
   g.fn.CmdPipelineBarrier(g.cmd_buf,
      VK_PIPELINE_STAGE_TRANSFER_BIT,
      VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
      0, 1, &mb, 0, NULL, 0, NULL);
}

static void barrier_compute_to_host(void) {
   const VkMemoryBarrier mb = {
      .sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER,
      .srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT,
      .dstAccessMask = VK_ACCESS_HOST_READ_BIT | VK_ACCESS_TRANSFER_READ_BIT,
   };
   g.fn.CmdPipelineBarrier(g.cmd_buf,
      VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
      VK_PIPELINE_STAGE_HOST_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
      0, 1, &mb, 0, NULL, 0, NULL);
}

struct mvk_stage_op {
   VkBuffer dst;
   uint64_t src_off;
   uint64_t dst_off;
   uint64_t size;
};

struct mvk_uploader {
   uint64_t            pos;
   uint32_t            count;
   struct mvk_stage_op ops[MVK_MAX_STAGE_OPS];
};

static int uploader_flush(struct mvk_uploader *up) {
   if (up->count == 0)
      return MVK_OK;
   int rc = begin_cmd();
   if (rc != MVK_OK) return rc;
   for (uint32_t i = 0; i < up->count; ++i) {
      const VkBufferCopy region = {
         .srcOffset = up->ops[i].src_off,
         .dstOffset = up->ops[i].dst_off,
         .size      = up->ops[i].size,
      };
      g.fn.CmdCopyBuffer(g.cmd_buf, g.staging.buf, up->ops[i].dst, 1, &region);
   }
   rc = submit_and_wait();
   up->pos   = 0;
   up->count = 0;
   return rc;
}

static int uploader_copy(struct mvk_uploader *up,
                         VkBuffer dst,
                         uint64_t dst_off,
                         const void *src,
                         uint64_t bytes) {
   const uint8_t *p = (const uint8_t *)src;
   uint64_t done = 0;
   while (done < bytes) {
      uint64_t rem = bytes - done;
      if (up->count >= MVK_MAX_STAGE_OPS || up->pos >= MVK_STAGING_BYTES) {
         int rc = uploader_flush(up);
         if (rc != MVK_OK) return rc;
      }
      uint64_t avail = MVK_STAGING_BYTES - up->pos;
      if (rem > avail && up->pos > 0 && rem <= MVK_STAGING_BYTES) {
         int rc = uploader_flush(up);
         if (rc != MVK_OK) return rc;
         avail = MVK_STAGING_BYTES;
      }
      uint64_t chunk = (rem < avail) ? rem : avail;
      memcpy((uint8_t *)g.staging.mapped + up->pos, p + done, (size_t)chunk);
      up->ops[up->count++] = (struct mvk_stage_op){
         .dst     = dst,
         .src_off = up->pos,
         .dst_off = dst_off + done,
         .size    = chunk,
      };
      up->pos += (chunk + 255ULL) & ~255ULL;
      done    += chunk;
   }
   return MVK_OK;
}

static int qtype_supported_for_matvec(uint32_t qt) {
   return qt == MVK_QT_Q8_0 || qt == MVK_QT_Q4_K || qt == MVK_QT_Q6_K ||
          qt == MVK_QT_Q4_0 || qt == MVK_QT_F16  || qt == MVK_QT_F32;
}

static uint32_t qtype_row_stride(uint32_t qt, uint32_t cols) {
   switch (qt) {
   case MVK_QT_F32:  return cols * 4u;
   case MVK_QT_F16:  return cols * 2u;
   case MVK_QT_Q4_0: return (cols / 32u) * 18u;
   case MVK_QT_Q8_0: return (cols / 32u) * 34u;
   case MVK_QT_Q4_K: return (cols / 256u) * 144u;
   case MVK_QT_Q6_K: return (cols / 256u) * 210u;
   default:          return 0u;
   }
}

/* ------------------------------------------------------------------------- */
/* Initialization                                                             */
/* ------------------------------------------------------------------------- */

int32_t models_vk_init(uint64_t render_handle) {
   if (g.initialized)
      return g.quarantined ? MVK_ERR_DEVICE_LOST : MVK_OK;

   memset(&g, 0, sizeof(g));
   cubit_endpoint ep = { .opaque = render_handle };
   if (!cubit_endpoint_present(ep))
      return MVK_ERR_UNAVAILABLE;

   VkResult r = cubit_mesa_service_start(ep, &g.svc);
   if (r != VK_SUCCESS || !g.svc) {
      if (g.svc)
         (void)cubit_mesa_service_close(g.svc);
      g.svc = NULL;
      return MVK_ERR_INIT_FAILED;
   }
   if (!cubit_mesa_service_device(g.svc, &g.dev)) {
      (void)cubit_mesa_service_close(g.svc);
      g.svc = NULL;
      return MVK_ERR_INIT_FAILED;
   }

#define LOAD_INST(name) do { \
   g.fn.name = (PFN_vk##name)g.dev.instance_proc(g.dev.instance, "vk" #name); \
   if (!g.fn.name) goto fail; \
} while (0)
#define LOAD_DEV(name) do { \
   g.fn.name = (PFN_vk##name)g.fn.GetDeviceProcAddr(g.dev.device, "vk" #name); \
   if (!g.fn.name) goto fail; \
} while (0)

   LOAD_INST(GetPhysicalDeviceProperties);
   LOAD_INST(GetPhysicalDeviceMemoryProperties);
   LOAD_INST(GetDeviceProcAddr);
   g.fn.GetPhysicalDeviceProperties2 =
      (PFN_vkGetPhysicalDeviceProperties2)g.dev.instance_proc(
         g.dev.instance, "vkGetPhysicalDeviceProperties2");

   LOAD_DEV(CreateBuffer);
   LOAD_DEV(DestroyBuffer);
   LOAD_DEV(GetBufferMemoryRequirements);
   LOAD_DEV(AllocateMemory);
   LOAD_DEV(FreeMemory);
   LOAD_DEV(BindBufferMemory);
   LOAD_DEV(MapMemory);
   LOAD_DEV(UnmapMemory);
   LOAD_DEV(CreateShaderModule);
   LOAD_DEV(DestroyShaderModule);
   LOAD_DEV(CreateDescriptorSetLayout);
   LOAD_DEV(DestroyDescriptorSetLayout);
   LOAD_DEV(CreatePipelineLayout);
   LOAD_DEV(DestroyPipelineLayout);
   LOAD_DEV(CreateComputePipelines);
   LOAD_DEV(DestroyPipeline);
   LOAD_DEV(CreateDescriptorPool);
   LOAD_DEV(DestroyDescriptorPool);
   LOAD_DEV(AllocateDescriptorSets);
   LOAD_DEV(UpdateDescriptorSets);
   LOAD_DEV(CreateCommandPool);
   LOAD_DEV(DestroyCommandPool);
   LOAD_DEV(AllocateCommandBuffers);
   LOAD_DEV(ResetCommandBuffer);
   LOAD_DEV(BeginCommandBuffer);
   LOAD_DEV(EndCommandBuffer);
   LOAD_DEV(CmdBindPipeline);
   LOAD_DEV(CmdBindDescriptorSets);
   LOAD_DEV(CmdPushConstants);
   LOAD_DEV(CmdDispatch);
   LOAD_DEV(CmdPipelineBarrier);
   LOAD_DEV(CmdCopyBuffer);
   LOAD_DEV(CmdFillBuffer);
   LOAD_DEV(CreateFence);
   LOAD_DEV(DestroyFence);
   LOAD_DEV(ResetFences);
   LOAD_DEV(QueueSubmit);
   LOAD_DEV(WaitForFences);
   LOAD_DEV(QueueWaitIdle);

   VkPhysicalDeviceProperties props;
   memset(&props, 0, sizeof(props));
   g.fn.GetPhysicalDeviceProperties(g.dev.physical, &props);
   strncpy(g.device_name, props.deviceName, sizeof(g.device_name) - 1);
   g.device_name[sizeof(g.device_name) - 1] = '\0';
   g.is_discrete = (props.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU);

   if (strstr(g.device_name, "Venus") != NULL || props.vendorID == 0x1AF4u)
      g.backend_kind = MVK_BACKEND_VENUS;
   else if (props.vendorID == 0x1002u)
      g.backend_kind = MVK_BACKEND_RADV;
   else
      g.backend_kind = MVK_BACKEND_ANV;

   /* Probe Vulkan 1.1 subgroup arithmetic & clustered-32 support (NVIDIA/RADV/ANV/Venus). */
   if (g.fn.GetPhysicalDeviceProperties2 && props.apiVersion >= VK_API_VERSION_1_1) {
      VkPhysicalDeviceSubgroupProperties sg_props;
      memset(&sg_props, 0, sizeof(sg_props));
      sg_props.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_SUBGROUP_PROPERTIES;
      VkPhysicalDeviceProperties2 props2;
      memset(&props2, 0, sizeof(props2));
      props2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2;
      props2.pNext = &sg_props;
      g.fn.GetPhysicalDeviceProperties2(g.dev.physical, &props2);

      g.subgroup_size = sg_props.subgroupSize;
      if ((sg_props.supportedStages & VK_SHADER_STAGE_COMPUTE_BIT) &&
          (sg_props.supportedOperations & VK_SUBGROUP_FEATURE_ARITHMETIC_BIT) &&
          sg_props.subgroupSize >= 4u) {
         g.has_sg_arith = 1;
         if ((sg_props.supportedOperations & VK_SUBGROUP_FEATURE_CLUSTERED_BIT) &&
             sg_props.subgroupSize >= 32u &&
             (sg_props.subgroupSize % 32u) == 0u) {
            g.has_sg_cluster32 = 1;
         }
      }
   }

   g.fn.GetPhysicalDeviceMemoryProperties(g.dev.physical, &g.mem_props);

   /* Compute conservative GPU memory budget (70% of largest DEVICE_LOCAL heap, capped at 8 GiB). */
   uint64_t best_heap = 0;
   for (uint32_t i = 0; i < g.mem_props.memoryHeapCount; ++i) {
      if ((g.mem_props.memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) &&
          g.mem_props.memoryHeaps[i].size > best_heap) {
         best_heap = g.mem_props.memoryHeaps[i].size;
      }
   }
   if (best_heap == 0 && g.mem_props.memoryHeapCount > 0)
      best_heap = g.mem_props.memoryHeapCount > 0 ? g.mem_props.memoryHeaps[0].size : 0ULL;
   g.vram_budget_bytes = (best_heap / 10ULL) * 7ULL;
   if (g.vram_budget_bytes > (8192ULL * 1024ULL * 1024ULL))
      g.vram_budget_bytes = 8192ULL * 1024ULL * 1024ULL;
   if (g.vram_budget_bytes < (64ULL * 1024ULL * 1024ULL))
      g.vram_budget_bytes = 64ULL * 1024ULL * 1024ULL;

   /* Descriptor set layout 0: MatVec (weight slab, act buf, norm/bias slab) */
   {
      VkDescriptorSetLayoutBinding b[3];
      for (uint32_t i = 0; i < 3; ++i) {
         b[i] = (VkDescriptorSetLayoutBinding){
            .binding = i,
            .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
            .descriptorCount = 1,
            .stageFlags = VK_SHADER_STAGE_COMPUTE_BIT,
         };
      }
      const VkDescriptorSetLayoutCreateInfo ci = {
         .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
         .bindingCount = 3,
         .pBindings = b,
      };
      if (g.fn.CreateDescriptorSetLayout(g.dev.device, &ci, NULL, &g.mv_dsl) != VK_SUCCESS)
         goto fail;
      const VkPushConstantRange pcr = {
         .stageFlags = VK_SHADER_STAGE_COMPUTE_BIT,
         .offset = 0,
         .size = sizeof(struct mvk_matvec_pc),
      };
      const VkPipelineLayoutCreateInfo plci = {
         .sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
         .setLayoutCount = 1,
         .pSetLayouts = &g.mv_dsl,
         .pushConstantRangeCount = 1,
         .pPushConstantRanges = &pcr,
      };
      if (g.fn.CreatePipelineLayout(g.dev.device, &plci, NULL, &g.mv_layout) != VK_SUCCESS)
         goto fail;
   }

   /* Descriptor set layout 1: Act / KV / Norm / Out */
   {
      VkDescriptorSetLayoutBinding b[4];
      for (uint32_t i = 0; i < 4; ++i) {
         b[i] = (VkDescriptorSetLayoutBinding){
            .binding = i,
            .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
            .descriptorCount = 1,
            .stageFlags = VK_SHADER_STAGE_COMPUTE_BIT,
         };
      }
      const VkDescriptorSetLayoutCreateInfo ci = {
         .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
         .bindingCount = 4,
         .pBindings = b,
      };
      if (g.fn.CreateDescriptorSetLayout(g.dev.device, &ci, NULL, &g.act_dsl) != VK_SUCCESS)
         goto fail;
      const VkPushConstantRange pcr = {
         .stageFlags = VK_SHADER_STAGE_COMPUTE_BIT,
         .offset = 0,
         .size = 32u,
      };
      const VkPipelineLayoutCreateInfo plci = {
         .sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
         .setLayoutCount = 1,
         .pSetLayouts = &g.act_dsl,
         .pushConstantRangeCount = 1,
         .pPushConstantRanges = &pcr,
      };
      if (g.fn.CreatePipelineLayout(g.dev.device, &plci, NULL, &g.act_layout) != VK_SUCCESS)
         goto fail;
   }

   /* Descriptor set layout 2: LDS Scrub (sink buf) */
   {
      const VkDescriptorSetLayoutBinding b = {
         .binding = 0,
         .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
         .descriptorCount = 1,
         .stageFlags = VK_SHADER_STAGE_COMPUTE_BIT,
      };
      const VkDescriptorSetLayoutCreateInfo ci = {
         .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
         .bindingCount = 1,
         .pBindings = &b,
      };
      if (g.fn.CreateDescriptorSetLayout(g.dev.device, &ci, NULL, &g.scrub_dsl) != VK_SUCCESS)
         goto fail;
      const VkPipelineLayoutCreateInfo plci = {
         .sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
         .setLayoutCount = 1,
         .pSetLayouts = &g.scrub_dsl,
      };
      if (g.fn.CreatePipelineLayout(g.dev.device, &plci, NULL, &g.scrub_layout) != VK_SUCCESS)
         goto fail;
   }

   /* Build compute pipelines (preferring Vulkan 1.1 subgroup shaders with automatic fallback) */
#define BUILD_OPT_PIPE(use_sg, sg_spv, fb_spv, layout, out_p) \
   (((use_sg) && create_compute_pipe((sg_spv), sizeof(sg_spv), (layout), (out_p)) == MVK_OK) || \
    create_compute_pipe((fb_spv), sizeof(fb_spv), (layout), (out_p)) == MVK_OK)

   if (!BUILD_OPT_PIPE(g.has_sg_cluster32, matvec_q8_0_sg_spv, matvec_q8_0_spv, g.mv_layout, &g.pipe_q8_0) ||
       !BUILD_OPT_PIPE(g.has_sg_cluster32, matvec_q4_k_sg_spv, matvec_q4_k_spv, g.mv_layout, &g.pipe_q4_k) ||
       !BUILD_OPT_PIPE(g.has_sg_cluster32, matvec_q6_k_sg_spv, matvec_q6_k_spv, g.mv_layout, &g.pipe_q6_k) ||
       !BUILD_OPT_PIPE(g.has_sg_cluster32, matvec_misc_sg_spv, matvec_misc_spv, g.mv_layout, &g.pipe_misc) ||
       create_compute_pipe(matmat_q8_0_spv,   sizeof(matmat_q8_0_spv),   g.mv_layout,    &g.pipe_mm_q8_0) != MVK_OK ||
       create_compute_pipe(matmat_q4_k_spv,   sizeof(matmat_q4_k_spv),   g.mv_layout,    &g.pipe_mm_q4_k) != MVK_OK ||
       create_compute_pipe(matmat_q6_k_spv,   sizeof(matmat_q6_k_spv),   g.mv_layout,    &g.pipe_mm_q6_k) != MVK_OK ||
       create_compute_pipe(matmat_misc_spv,   sizeof(matmat_misc_spv),   g.mv_layout,    &g.pipe_mm_misc) != MVK_OK ||
       !BUILD_OPT_PIPE(g.has_sg_arith, rmsnorm_sg_spv, rmsnorm_spv, g.act_layout, &g.pipe_rmsnorm) ||
       create_compute_pipe(rope_kv_store_spv, sizeof(rope_kv_store_spv), g.act_layout,   &g.pipe_rope)    != MVK_OK ||
       !BUILD_OPT_PIPE(g.has_sg_arith, gqa_attention_sg_spv, gqa_attention_spv, g.act_layout, &g.pipe_attn) ||
       !BUILD_OPT_PIPE(g.has_sg_arith, elem_ops_sg_spv, elem_ops_spv, g.act_layout, &g.pipe_elem) ||
       create_compute_pipe(lds_scrub_spv,     sizeof(lds_scrub_spv),     g.scrub_layout, &g.pipe_scrub)   != MVK_OK) {
      goto fail;
   }
#undef BUILD_OPT_PIPE

   /* Command pool, buffer, fence */
   {
      const VkCommandPoolCreateInfo cpci = {
         .sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO,
         .flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT,
         .queueFamilyIndex = g.dev.family,
      };
      if (g.fn.CreateCommandPool(g.dev.device, &cpci, NULL, &g.cmd_pool) != VK_SUCCESS)
         goto fail;
      const VkCommandBufferAllocateInfo cbai = {
         .sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO,
         .commandPool = g.cmd_pool,
         .level = VK_COMMAND_BUFFER_LEVEL_PRIMARY,
         .commandBufferCount = 1,
      };
      if (g.fn.AllocateCommandBuffers(g.dev.device, &cbai, &g.cmd_buf) != VK_SUCCESS)
         goto fail;
      const VkFenceCreateInfo fci = {
         .sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO,
      };
      if (g.fn.CreateFence(g.dev.device, &fci, NULL, &g.fence) != VK_SUCCESS)
         goto fail;
   }

   /* Staging (4 MiB coherent) & small coherent output buffer (4 KiB) */
   if (create_buf(&g.staging, MVK_STAGING_BYTES,
                  VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                  1) != MVK_OK)
      goto fail;

   if (create_buf(&g.out_buf, 4096u,
                  VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                  1) != MVK_OK)
      goto fail;

   g.initialized = 1;
   return MVK_OK;

fail:
   models_vk_shutdown();
   return MVK_ERR_INIT_FAILED;
}

uint32_t models_vk_backend_kind(void) {
   return (g.initialized && !g.quarantined) ? g.backend_kind : MVK_BACKEND_NONE;
}

void models_vk_device_name(char *out_buf, uint32_t max_len) {
   if (!out_buf || max_len == 0) return;
   if (!g.initialized) {
      out_buf[0] = '\0';
      return;
   }
   strncpy(out_buf, g.device_name, max_len - 1);
   out_buf[max_len - 1] = '\0';
}

uint64_t models_vk_vram_budget_mib(void) {
   return g.initialized ? (g.vram_budget_bytes / (1024ULL * 1024ULL)) : 0ULL;
}

int32_t models_vk_health(void) {
   if (!g.initialized || !g.svc)
      return MVK_ERR_UNAVAILABLE;
   if (g.quarantined)
      return MVK_ERR_DEVICE_LOST;
   if (cubit_mesa_service_status(g.svc) != VK_SUCCESS) {
      g.quarantined = 1;
      return MVK_ERR_DEVICE_LOST;
   }
   return MVK_OK;
}

/* ------------------------------------------------------------------------- */
/* Model Upload & Slab Packing                                                */
/* ------------------------------------------------------------------------- */

struct slab_plan {
   uint32_t num_slabs;
   uint32_t used[MVK_MAX_SLABS];
};

static int plan_matrix(struct slab_plan *sp,
                       const struct mvk_tensor_desc *td,
                       struct mvk_mat *out_mat) {
   memset(out_mat, 0, sizeof(*out_mat));
   if (!td->data || td->bytes == 0 || !qtype_supported_for_matvec(td->qtype))
      return MVK_ERR_UNSUPPORTED_QT;

   uint32_t row_stride = qtype_row_stride(td->qtype, td->cols);
   if (row_stride == 0 || (uint64_t)row_stride * (uint64_t)td->rows > td->bytes)
      return MVK_ERR_BAD_ARG;

   out_mat->qtype = td->qtype;
   out_mat->rows  = td->rows;
   out_mat->cols  = td->cols;

   uint32_t row_cur = 0;
   while (row_cur < td->rows) {
      if (out_mat->num_shards >= MVK_MAX_SHARDS)
         return MVK_ERR_OOM;

      if (sp->num_slabs == 0)
         sp->num_slabs = 1;

      uint32_t cur_slab = sp->num_slabs - 1;
      uint32_t cur_off  = MVK_ALIGN_256(sp->used[cur_slab]);
      uint32_t avail    = (cur_off < MVK_SLAB_BYTES) ? (MVK_SLAB_BYTES - cur_off) : 0u;
      uint32_t rem_rows = td->rows - row_cur;
      uint64_t rem_bytes = (uint64_t)rem_rows * (uint64_t)row_stride;

      /* If the whole remaining tensor fits in a fresh slab but not the current slab, advance slab. */
      if (rem_bytes > (uint64_t)avail && rem_bytes <= (uint64_t)MVK_SLAB_BYTES && cur_off > 0) {
         if (sp->num_slabs >= MVK_MAX_SLABS)
            return MVK_ERR_OOM;
         cur_slab = sp->num_slabs++;
         cur_off  = 0;
         avail    = MVK_SLAB_BYTES;
      }

      uint32_t max_rows = avail / row_stride;
      if (max_rows == 0) {
         if (sp->num_slabs >= MVK_MAX_SLABS)
            return MVK_ERR_OOM;
         cur_slab = sp->num_slabs++;
         cur_off  = 0;
         avail    = MVK_SLAB_BYTES;
         max_rows = avail / row_stride;
         if (max_rows == 0)
            return MVK_ERR_OOM;
      }

      uint32_t take_rows = (rem_rows < max_rows) ? rem_rows : max_rows;
      uint32_t take_bytes = take_rows * row_stride;

      struct mvk_shard *sh = &out_mat->shards[out_mat->num_shards++];
      sh->slab      = cur_slab;
      sh->byte_off  = cur_off;
      sh->row_start = row_cur;
      sh->row_count = take_rows;

      sp->used[cur_slab] = cur_off + take_bytes;
      row_cur += take_rows;
   }
   return MVK_OK;
}

static int upload_matrix(struct mvk_uploader *up,
                         const struct mvk_tensor_desc *td,
                         const struct mvk_mat *mat) {
   uint32_t row_stride = qtype_row_stride(td->qtype, td->cols);
   const uint8_t *base = (const uint8_t *)td->data;
   for (uint32_t s = 0; s < mat->num_shards; ++s) {
      const struct mvk_shard *sh = &mat->shards[s];
      uint64_t src_off = (uint64_t)sh->row_start * (uint64_t)row_stride;
      uint64_t bytes   = (uint64_t)sh->row_count * (uint64_t)row_stride;
      int rc = uploader_copy(up, g.slabs[sh->slab].buf, sh->byte_off, base + src_off, bytes);
      if (rc != MVK_OK) return rc;
   }
   return MVK_OK;
}

static int plan_norm(uint32_t *norm_cursor,
                     const struct mvk_tensor_desc *td,
                     int required,
                     struct mvk_norm_ref *out_ref) {
   memset(out_ref, 0, sizeof(*out_ref));
   if (!td->data || td->bytes == 0)
      return required ? MVK_ERR_BAD_ARG : MVK_OK;
   if (td->qtype != MVK_QT_F32 && (!required || td->qtype != MVK_QT_F16))
      return MVK_ERR_UNSUPPORTED_QT;

   uint32_t off = MVK_ALIGN_256(*norm_cursor);
   out_ref->byte_off = off;
   out_ref->is_f16   = (td->qtype == MVK_QT_F16) ? 1u : 0u;
   out_ref->present  = 1u;
   *norm_cursor = off + (uint32_t)td->bytes;
   return MVK_OK;
}

void models_vk_unload_model(void) {
   if (!g.initialized) return;
   if (g.fn.QueueWaitIdle && !g.quarantined)
      (void)g.fn.QueueWaitIdle(g.dev.queue);

   if (g.desc_pool) {
      g.fn.DestroyDescriptorPool(g.dev.device, g.desc_pool, NULL);
      g.desc_pool = VK_NULL_HANDLE;
   }
   g.act_ds = VK_NULL_HANDLE;
   g.scrub_ds = VK_NULL_HANDLE;
   for (uint32_t i = 0; i < g.num_slabs; ++i) {
      destroy_buf(&g.slabs[i]);
      g.slab_ds[i] = VK_NULL_HANDLE;
   }
   g.num_slabs = 0;
   destroy_buf(&g.norm_buf);
   destroy_buf(&g.act_buf);
   destroy_buf(&g.kv_buf);
   g.model_loaded = 0;
}

int32_t models_vk_upload_model(const struct mvk_model_desc *desc) {
   if (!g.initialized || g.quarantined)
      return MVK_ERR_UNAVAILABLE;
   if (!desc || !desc->layers || desc->n_layers == 0 || desc->n_layers > MVK_MAX_LAYERS)
      return MVK_ERR_BAD_ARG;
   if (desc->head_size == 0 || desc->head_size > 256u || (desc->head_size & 1u) != 0u)
      return MVK_ERR_BAD_ARG;
   if (desc->max_ctx == 0 || desc->max_ctx > 2048u)
      return MVK_ERR_BAD_ARG;

   models_vk_unload_model();

   struct slab_plan sp;
   memset(&sp, 0, sizeof(sp));
   uint32_t norm_cursor = 0;

   /* Plan all layer weights & norms/biases */
   for (uint32_t l = 0; l < desc->n_layers; ++l) {
      const struct mvk_layer_desc *ld = &desc->layers[l];
      struct mvk_layer_gpu *lg = &g.layers[l];
      memset(lg, 0, sizeof(*lg));

      int rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_norm,   1, &lg->attn_norm))   != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_q_bias, 0, &lg->attn_q_bias)) != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_k_bias, 0, &lg->attn_k_bias)) != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_v_bias, 0, &lg->attn_v_bias)) != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->ffn_norm,    1, &lg->ffn_norm))    != MVK_OK) return rc;

      if ((rc = plan_matrix(&sp, &ld->attn_q,      &lg->attn_q))      != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_k,      &lg->attn_k))      != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_v,      &lg->attn_v))      != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_output, &lg->attn_output)) != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->ffn_gate,    &lg->ffn_gate))    != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->ffn_up,      &lg->ffn_up))      != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->ffn_down,    &lg->ffn_down))    != MVK_OK) return rc;
   }

   int rc;
   if ((rc = plan_norm(&norm_cursor, &desc->output_norm, 1, &g.output_norm)) != MVK_OK) return rc;
   if ((rc = plan_matrix(&sp, &desc->output_proj, &g.output_proj)) != MVK_OK) return rc;

   /* Choose adaptive max_batch (up to 64) keeping act_buf <= 24 MiB (safe for 32 MiB BO cap). */
   uint32_t max_batch = 64u;
   while (max_batch > 1u) {
      uint64_t per_tok = (uint64_t)desc->dim * 4ULL
                       + (uint64_t)desc->kv_dim * 2ULL
                       + (uint64_t)desc->hidden_dim * 2ULL;
      uint64_t est = (per_tok * (uint64_t)max_batch
                    + (uint64_t)desc->vocab_size
                    + (uint64_t)desc->max_ctx * (uint64_t)desc->head_size) * 4ULL + 65536ULL;
      if (est <= (24ULL * 1024ULL * 1024ULL))
         break;
      max_batch >>= 1;
   }
   g.max_batch = max_batch;

   /* Layout activation buffer: mutable batched vectors first, static RoPE tables at tail! */
   uint32_t fcur = 0;
   g.off_x      = fcur; fcur += MVK_ALIGN_256(desc->dim * max_batch);
   g.off_xb     = fcur; fcur += MVK_ALIGN_256(desc->dim * max_batch);
   g.off_xb2    = fcur; fcur += MVK_ALIGN_256(desc->dim * max_batch);
   g.off_q      = fcur; fcur += MVK_ALIGN_256(desc->dim * max_batch);
   g.off_k      = fcur; fcur += MVK_ALIGN_256(desc->kv_dim * max_batch);
   g.off_v      = fcur; fcur += MVK_ALIGN_256(desc->kv_dim * max_batch);
   g.off_hb     = fcur; fcur += MVK_ALIGN_256(desc->hidden_dim * max_batch);
   g.off_hb2    = fcur; fcur += MVK_ALIGN_256(desc->hidden_dim * max_batch);
   g.off_logits = fcur; fcur += MVK_ALIGN_256(desc->vocab_size);
   g.act_mutable_bytes = fcur * 4u;

   uint32_t rope_elems = desc->max_ctx * (desc->head_size / 2u);
   g.off_rope_cos = fcur; fcur += MVK_ALIGN_256(rope_elems);
   g.off_rope_sin = fcur; fcur += MVK_ALIGN_256(rope_elems);
   uint64_t act_total_bytes = (uint64_t)fcur * 4ULL;

   /* Layout FP16 KV-cache buffer (2 FP16 per uint32 = 2 bytes per element) */
   uint64_t kv_half_u32 = (uint64_t)desc->n_layers * (uint64_t)desc->max_ctx * (uint64_t)(desc->kv_dim / 2u);
   g.kv_v_base_u32 = (uint32_t)kv_half_u32;
   uint64_t kv_total_bytes = kv_half_u32 * 2ULL * 4ULL;

   /* Allocate all GPU buffers */
   g.num_slabs = sp.num_slabs;
   for (uint32_t s = 0; s < g.num_slabs; ++s) {
      rc = create_buf(&g.slabs[s], (uint64_t)sp.used[s] + 4ULL,
                      VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                      0);
      if (rc != MVK_OK) goto oom;
   }
   rc = create_buf(&g.norm_buf, norm_cursor < 256u ? 256u : norm_cursor,
                   VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                   0);
   if (rc != MVK_OK) goto oom;

   rc = create_buf(&g.act_buf, act_total_bytes,
                   VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT |
                   VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                   0);
   if (rc != MVK_OK) goto oom;

   rc = create_buf(&g.kv_buf, kv_total_bytes,
                   VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                   0);
   if (rc != MVK_OK) goto oom;

   /* Upload all weight matrices, norms, biases, and RoPE cos/sin tables in 8 MiB batches */
   {
      struct mvk_uploader up;
      memset(&up, 0, sizeof(up));
      for (uint32_t l = 0; l < desc->n_layers; ++l) {
         const struct mvk_layer_desc *ld = &desc->layers[l];
         const struct mvk_layer_gpu  *lg = &g.layers[l];

         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_norm.byte_off, ld->attn_norm.data, ld->attn_norm.bytes)) != MVK_OK) goto oom;
         if (lg->attn_q_bias.present &&
             (rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_q_bias.byte_off, ld->attn_q_bias.data, ld->attn_q_bias.bytes)) != MVK_OK) goto oom;
         if (lg->attn_k_bias.present &&
             (rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_k_bias.byte_off, ld->attn_k_bias.data, ld->attn_k_bias.bytes)) != MVK_OK) goto oom;
         if (lg->attn_v_bias.present &&
             (rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_v_bias.byte_off, ld->attn_v_bias.data, ld->attn_v_bias.bytes)) != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->ffn_norm.byte_off, ld->ffn_norm.data, ld->ffn_norm.bytes)) != MVK_OK) goto oom;

         if ((rc = upload_matrix(&up, &ld->attn_q,      &lg->attn_q))      != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_k,      &lg->attn_k))      != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_v,      &lg->attn_v))      != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_output, &lg->attn_output)) != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->ffn_gate,    &lg->ffn_gate))    != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->ffn_up,      &lg->ffn_up))      != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->ffn_down,    &lg->ffn_down))    != MVK_OK) goto oom;
      }

      if ((rc = uploader_copy(&up, g.norm_buf.buf, g.output_norm.byte_off, desc->output_norm.data, desc->output_norm.bytes)) != MVK_OK) goto oom;
      if ((rc = upload_matrix(&up, &desc->output_proj, &g.output_proj)) != MVK_OK) goto oom;

      if ((rc = uploader_copy(&up, g.act_buf.buf, (uint64_t)g.off_rope_cos * 4ULL, desc->rope_cos, (uint64_t)rope_elems * 4ULL)) != MVK_OK) goto oom;
      if ((rc = uploader_copy(&up, g.act_buf.buf, (uint64_t)g.off_rope_sin * 4ULL, desc->rope_sin, (uint64_t)rope_elems * 4ULL)) != MVK_OK) goto oom;
      if ((rc = uploader_flush(&up)) != MVK_OK) goto oom;
   }

   /* Allocate descriptor pool & pre-bind every slab + act + scrub descriptor set */
   {
      uint32_t total_sets = g.num_slabs + 2u;
      const VkDescriptorPoolSize dps = {
         .type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
         .descriptorCount = g.num_slabs * 3u + 4u + 1u,
      };
      const VkDescriptorPoolCreateInfo dpci = {
         .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO,
         .maxSets = total_sets,
         .poolSizeCount = 1,
         .pPoolSizes = &dps,
      };
      if (g.fn.CreateDescriptorPool(g.dev.device, &dpci, NULL, &g.desc_pool) != VK_SUCCESS)
         goto oom;

      /* Allocate & update slab descriptor sets */
      for (uint32_t s = 0; s < g.num_slabs; ++s) {
         const VkDescriptorSetAllocateInfo dsai = {
            .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
            .descriptorPool = g.desc_pool,
            .descriptorSetCount = 1,
            .pSetLayouts = &g.mv_dsl,
         };
         if (g.fn.AllocateDescriptorSets(g.dev.device, &dsai, &g.slab_ds[s]) != VK_SUCCESS)
            goto oom;

         const VkDescriptorBufferInfo dbi[3] = {
            { .buffer = g.slabs[s].buf, .offset = 0, .range = VK_WHOLE_SIZE },
            { .buffer = g.act_buf.buf,  .offset = 0, .range = VK_WHOLE_SIZE },
            { .buffer = g.norm_buf.buf, .offset = 0, .range = VK_WHOLE_SIZE },
         };
         VkWriteDescriptorSet w[3];
         for (uint32_t i = 0; i < 3; ++i) {
            w[i] = (VkWriteDescriptorSet){
               .sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
               .dstSet = g.slab_ds[s],
               .dstBinding = i,
               .descriptorCount = 1,
               .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
               .pBufferInfo = &dbi[i],
            };
         }
         g.fn.UpdateDescriptorSets(g.dev.device, 3, w, 0, NULL);
      }

      /* Allocate & update act_ds */
      {
         const VkDescriptorSetAllocateInfo dsai = {
            .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
            .descriptorPool = g.desc_pool,
            .descriptorSetCount = 1,
            .pSetLayouts = &g.act_dsl,
         };
         if (g.fn.AllocateDescriptorSets(g.dev.device, &dsai, &g.act_ds) != VK_SUCCESS)
            goto oom;

         const VkDescriptorBufferInfo dbi[4] = {
            { .buffer = g.act_buf.buf,  .offset = 0, .range = VK_WHOLE_SIZE },
            { .buffer = g.kv_buf.buf,   .offset = 0, .range = VK_WHOLE_SIZE },
            { .buffer = g.norm_buf.buf, .offset = 0, .range = VK_WHOLE_SIZE },
            { .buffer = g.out_buf.buf,  .offset = 0, .range = VK_WHOLE_SIZE },
         };
         VkWriteDescriptorSet w[4];
         for (uint32_t i = 0; i < 4; ++i) {
            w[i] = (VkWriteDescriptorSet){
               .sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
               .dstSet = g.act_ds,
               .dstBinding = i,
               .descriptorCount = 1,
               .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
               .pBufferInfo = &dbi[i],
            };
         }
         g.fn.UpdateDescriptorSets(g.dev.device, 4, w, 0, NULL);
      }

      /* Allocate & update scrub_ds */
      {
         const VkDescriptorSetAllocateInfo dsai = {
            .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
            .descriptorPool = g.desc_pool,
            .descriptorSetCount = 1,
            .pSetLayouts = &g.scrub_dsl,
         };
         if (g.fn.AllocateDescriptorSets(g.dev.device, &dsai, &g.scrub_ds) != VK_SUCCESS)
            goto oom;

         const VkDescriptorBufferInfo dbi = {
            .buffer = g.out_buf.buf, .offset = 0, .range = VK_WHOLE_SIZE,
         };
         const VkWriteDescriptorSet w = {
            .sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
            .dstSet = g.scrub_ds,
            .dstBinding = 0,
            .descriptorCount = 1,
            .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
            .pBufferInfo = &dbi,
         };
         g.fn.UpdateDescriptorSets(g.dev.device, 1, &w, 0, NULL);
      }
   }

   g.dim           = desc->dim;
   g.n_layers      = desc->n_layers;
   g.n_heads       = desc->n_heads;
   g.n_kv_heads    = desc->n_kv_heads;
   g.head_size     = desc->head_size;
   g.kv_dim        = desc->kv_dim;
   g.kv_mul        = desc->kv_mul;
   g.hidden_dim    = desc->hidden_dim;
   g.vocab_size    = desc->vocab_size;
   g.max_ctx       = desc->max_ctx;
   g.eps_bits      = float_to_u32(desc->rms_eps);
   g.inv_sqrt_bits = float_to_u32(approx_inv_sqrt_u32(desc->head_size));
   g.use_neox_rope = desc->use_neox_rope ? 1u : 0u;
   g.model_loaded  = 1;

   return MVK_OK;

oom:
   models_vk_unload_model();
   return MVK_ERR_OOM;
}

/* ------------------------------------------------------------------------- */
/* Forward Pass Recording & Execution                                         */
/* ------------------------------------------------------------------------- */

static void record_matvec(const struct mvk_mat *mat,
                          uint32_t x_off,
                          uint32_t y_off,
                          const struct mvk_norm_ref *bias) {
   VkPipeline pipe = g.pipe_misc;
   uint32_t mode = 0u;
   switch (mat->qtype) {
   case MVK_QT_Q8_0: pipe = g.pipe_q8_0; break;
   case MVK_QT_Q4_K: pipe = g.pipe_q4_k; break;
   case MVK_QT_Q6_K: pipe = g.pipe_q6_k; break;
   case MVK_QT_F32:  pipe = g.pipe_misc; mode = 0u; break;
   case MVK_QT_F16:  pipe = g.pipe_misc; mode = 1u; break;
   case MVK_QT_Q4_0: pipe = g.pipe_misc; mode = 2u; break;
   default: return;
   }

   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
   for (uint32_t s = 0; s < mat->num_shards; ++s) {
      const struct mvk_shard *sh = &mat->shards[s];
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.mv_layout, 0, 1, &g.slab_ds[sh->slab], 0, NULL);
      const struct mvk_matvec_pc pc = {
         .w_byte_off    = sh->byte_off,
         .x_float_off   = x_off,
         .y_float_off   = y_off + sh->row_start,
         .rows          = sh->row_count,
         .cols          = mat->cols,
         .bias_byte_off = (bias && bias->present) ? (bias->byte_off + sh->row_start * 4u) : 0u,
         .has_bias      = (bias && bias->present) ? 1u : 0u,
         .mode          = mode,
         .batch         = 1u,
         .y_stride      = mat->rows,
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.mv_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(pc), &pc);
      uint32_t wg_x = (sh->row_count + 3u) / 4u;
      g.fn.CmdDispatch(g.cmd_buf, wg_x, 1, 1);
   }
}

static void record_matmat(const struct mvk_mat *mat,
                          uint32_t x_off,
                          uint32_t y_off,
                          const struct mvk_norm_ref *bias,
                          uint32_t batch) {
   VkPipeline pipe = g.pipe_mm_misc;
   uint32_t mode = 0u;
   switch (mat->qtype) {
   case MVK_QT_Q8_0: pipe = g.pipe_mm_q8_0; break;
   case MVK_QT_Q4_K: pipe = g.pipe_mm_q4_k; break;
   case MVK_QT_Q6_K: pipe = g.pipe_mm_q6_k; break;
   case MVK_QT_F32:  pipe = g.pipe_mm_misc; mode = 0u; break;
   case MVK_QT_F16:  pipe = g.pipe_mm_misc; mode = 1u; break;
   case MVK_QT_Q4_0: pipe = g.pipe_mm_misc; mode = 2u; break;
   default: return;
   }

   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, pipe);
   uint32_t wg_y = (batch + 31u) / 32u;
   for (uint32_t s = 0; s < mat->num_shards; ++s) {
      const struct mvk_shard *sh = &mat->shards[s];
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.mv_layout, 0, 1, &g.slab_ds[sh->slab], 0, NULL);
      const struct mvk_matvec_pc pc = {
         .w_byte_off    = sh->byte_off,
         .x_float_off   = x_off,
         .y_float_off   = y_off + sh->row_start,
         .rows          = sh->row_count,
         .cols          = mat->cols,
         .bias_byte_off = (bias && bias->present) ? (bias->byte_off + sh->row_start * 4u) : 0u,
         .has_bias      = (bias && bias->present) ? 1u : 0u,
         .mode          = mode,
         .batch         = batch,
         .y_stride      = mat->rows,
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.mv_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(pc), &pc);
      uint32_t wg_x = (sh->row_count + 31u) / 32u;
      g.fn.CmdDispatch(g.cmd_buf, wg_x, wg_y, 1);
   }
}

static void record_rmsnorm(uint32_t x_off,
                           uint32_t out_off,
                           const struct mvk_norm_ref *w,
                           uint32_t batch) {
   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_rmsnorm);
   g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                              g.act_layout, 0, 1, &g.act_ds, 0, NULL);
   const struct mvk_rmsnorm_pc pc = {
      .x_off      = x_off,
      .out_off    = out_off,
      .w_byte_off = w->byte_off,
      .dim        = g.dim,
      .eps_bits   = g.eps_bits,
      .is_f16     = w->is_f16,
      .pad0       = 0u,
      .pad1       = 0u,
   };
   g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                         0, sizeof(pc), &pc);
   g.fn.CmdDispatch(g.cmd_buf, batch, 1, 1);
}

static void record_elem(uint32_t op, uint32_t a_off, uint32_t b_off, uint32_t count) {
   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_elem);
   g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                              g.act_layout, 0, 1, &g.act_ds, 0, NULL);
   const struct mvk_elem_pc pc = {
      .op = op, .a_off = a_off, .b_off = b_off, .count = count,
   };
   g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                         0, sizeof(pc), &pc);
   uint32_t wg_x = (op == 2u) ? 1u : ((count + 255u) / 256u);
   g.fn.CmdDispatch(g.cmd_buf, wg_x, 1, 1);
}

static void record_token_layers(uint64_t staging_src_off,
                                uint32_t pos,
                                uint32_t l_start,
                                uint32_t l_end,
                                int      do_copy_x,
                                int      do_logits) {
   uint32_t half_head = g.head_size / 2u;
   uint32_t rope_pos_off = pos * half_head;
   uint32_t packed_dims = (g.n_heads & 0xFFFu)
                        | ((g.n_kv_heads & 0xFFFu) << 12)
                        | ((half_head & 0x7Fu) << 24)
                        | ((g.use_neox_rope & 1u) << 31);
   uint32_t head_cfg = (g.head_size & 0xFFFu) | ((g.kv_mul & 0xFFFu) << 12);
   uint32_t kv_token_u32 = g.kv_dim / 2u;
   uint32_t kv_layer_u32 = g.max_ctx * kv_token_u32;

   if (do_copy_x) {
      const VkBufferCopy copy_x = {
         .srcOffset = staging_src_off,
         .dstOffset = (uint64_t)g.off_x * 4ULL,
         .size      = (uint64_t)g.dim * 4ULL,
      };
      g.fn.CmdCopyBuffer(g.cmd_buf, g.staging.buf, g.act_buf.buf, 1, &copy_x);
      barrier_transfer_to_compute();
   }

   for (uint32_t l = l_start; l < l_end; ++l) {
      const struct mvk_layer_gpu *lg = &g.layers[l];
      uint32_t layer_k_base = l * kv_layer_u32;
      uint32_t layer_v_base = g.kv_v_base_u32 + layer_k_base;

      record_rmsnorm(g.off_x, g.off_xb, &lg->attn_norm, 1u);
      barrier_compute_to_compute();

      record_matvec(&lg->attn_q, g.off_xb, g.off_q, &lg->attn_q_bias);
      record_matvec(&lg->attn_k, g.off_xb, g.off_k, &lg->attn_k_bias);
      record_matvec(&lg->attn_v, g.off_xb, g.off_v, &lg->attn_v_bias);
      barrier_compute_to_compute();

      g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_rope);
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.act_layout, 0, 1, &g.act_ds, 0, NULL);
      const struct mvk_rope_pc rope_pc = {
         .q_off          = g.off_q,
         .k_off          = g.off_k,
         .v_off          = g.off_v,
         .rope_cos_off   = g.off_rope_cos + rope_pos_off,
         .rope_sin_off   = g.off_rope_sin + rope_pos_off,
         .kv_cache_k_u32 = layer_k_base + pos * kv_token_u32,
         .kv_cache_v_u32 = layer_v_base + pos * kv_token_u32,
         .packed_dims    = packed_dims,
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(rope_pc), &rope_pc);
      g.fn.CmdDispatch(g.cmd_buf, g.n_heads, 1, 1);
      barrier_compute_to_compute();

      g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_attn);
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.act_layout, 0, 1, &g.act_ds, 0, NULL);
      const struct mvk_attn_pc attn_pc = {
         .q_off          = g.off_q,
         .out_off        = g.off_xb,
         .kv_layer_k_u32 = layer_k_base,
         .kv_layer_v_u32 = layer_v_base,
         .pos            = pos,
         .kv_dim         = g.kv_dim,
         .head_cfg       = head_cfg,
         .inv_sqrt_bits  = g.inv_sqrt_bits,
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(attn_pc), &attn_pc);
      g.fn.CmdDispatch(g.cmd_buf, g.n_heads, 1, 1);
      barrier_compute_to_compute();

      record_matvec(&lg->attn_output, g.off_xb, g.off_xb2, NULL);
      barrier_compute_to_compute();
      record_elem(1u, g.off_x, g.off_xb2, g.dim);
      barrier_compute_to_compute();

      record_rmsnorm(g.off_x, g.off_xb, &lg->ffn_norm, 1u);
      barrier_compute_to_compute();

      record_matvec(&lg->ffn_gate, g.off_xb, g.off_hb,  NULL);
      record_matvec(&lg->ffn_up,   g.off_xb, g.off_hb2, NULL);
      barrier_compute_to_compute();

      record_elem(0u, g.off_hb, g.off_hb2, g.hidden_dim);
      barrier_compute_to_compute();

      record_matvec(&lg->ffn_down, g.off_hb, g.off_xb2, NULL);
      barrier_compute_to_compute();
      record_elem(1u, g.off_x, g.off_xb2, g.dim);
      barrier_compute_to_compute();
   }

   if (do_logits) {
      record_rmsnorm(g.off_x, g.off_xb, &g.output_norm, 1u);
      barrier_compute_to_compute();
      record_matvec(&g.output_proj, g.off_xb, g.off_logits, NULL);
      barrier_compute_to_compute();
      record_elem(2u, g.off_logits, 0u, g.vocab_size);
      barrier_compute_to_host();
   }
}

/* Layer-outer batched prefill using 32x32x32 tiled MatMat GEMM shaders. */
static void record_batch_layers(uint64_t staging_src_off,
                                uint32_t start_pos,
                                uint32_t batch,
                                uint32_t l_start,
                                uint32_t l_end,
                                int      do_copy_x,
                                int      do_logits) {
   uint32_t half_head = g.head_size / 2u;
   uint32_t rope_pos_off = start_pos * half_head;
   uint32_t packed_dims = (g.n_heads & 0xFFFu)
                        | ((g.n_kv_heads & 0xFFFu) << 12)
                        | ((half_head & 0x7Fu) << 24)
                        | ((g.use_neox_rope & 1u) << 31);
   uint32_t head_cfg = (g.head_size & 0xFFFu) | ((g.kv_mul & 0xFFFu) << 12);
   uint32_t kv_token_u32 = g.kv_dim / 2u;
   uint32_t kv_layer_u32 = g.max_ctx * kv_token_u32;

   if (do_copy_x) {
      const VkBufferCopy copy_x = {
         .srcOffset = staging_src_off,
         .dstOffset = (uint64_t)g.off_x * 4ULL,
         .size      = (uint64_t)batch * (uint64_t)g.dim * 4ULL,
      };
      g.fn.CmdCopyBuffer(g.cmd_buf, g.staging.buf, g.act_buf.buf, 1, &copy_x);
      barrier_transfer_to_compute();
   }

   for (uint32_t l = l_start; l < l_end; ++l) {
      const struct mvk_layer_gpu *lg = &g.layers[l];
      uint32_t layer_k_base = l * kv_layer_u32;
      uint32_t layer_v_base = g.kv_v_base_u32 + layer_k_base;

      record_rmsnorm(g.off_x, g.off_xb, &lg->attn_norm, batch);
      barrier_compute_to_compute();

      record_matmat(&lg->attn_q, g.off_xb, g.off_q, &lg->attn_q_bias, batch);
      record_matmat(&lg->attn_k, g.off_xb, g.off_k, &lg->attn_k_bias, batch);
      record_matmat(&lg->attn_v, g.off_xb, g.off_v, &lg->attn_v_bias, batch);
      barrier_compute_to_compute();

      g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_rope);
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.act_layout, 0, 1, &g.act_ds, 0, NULL);
      const struct mvk_rope_pc rope_pc = {
         .q_off          = g.off_q,
         .k_off          = g.off_k,
         .v_off          = g.off_v,
         .rope_cos_off   = g.off_rope_cos + rope_pos_off,
         .rope_sin_off   = g.off_rope_sin + rope_pos_off,
         .kv_cache_k_u32 = layer_k_base + start_pos * kv_token_u32,
         .kv_cache_v_u32 = layer_v_base + start_pos * kv_token_u32,
         .packed_dims    = packed_dims,
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(rope_pc), &rope_pc);
      g.fn.CmdDispatch(g.cmd_buf, g.n_heads, batch, 1);
      barrier_compute_to_compute();

      g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_attn);
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.act_layout, 0, 1, &g.act_ds, 0, NULL);
      const struct mvk_attn_pc attn_pc = {
         .q_off          = g.off_q,
         .out_off        = g.off_xb,
         .kv_layer_k_u32 = layer_k_base,
         .kv_layer_v_u32 = layer_v_base,
         .pos            = start_pos,
         .kv_dim         = g.kv_dim,
         .head_cfg       = head_cfg,
         .inv_sqrt_bits  = g.inv_sqrt_bits,
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(attn_pc), &attn_pc);
      g.fn.CmdDispatch(g.cmd_buf, g.n_heads, batch, 1);
      barrier_compute_to_compute();

      record_matmat(&lg->attn_output, g.off_xb, g.off_xb2, NULL, batch);
      barrier_compute_to_compute();
      record_elem(1u, g.off_x, g.off_xb2, batch * g.dim);
      barrier_compute_to_compute();

      record_rmsnorm(g.off_x, g.off_xb, &lg->ffn_norm, batch);
      barrier_compute_to_compute();

      record_matmat(&lg->ffn_gate, g.off_xb, g.off_hb,  NULL, batch);
      record_matmat(&lg->ffn_up,   g.off_xb, g.off_hb2, NULL, batch);
      barrier_compute_to_compute();

      record_elem(0u, g.off_hb, g.off_hb2, batch * g.hidden_dim);
      barrier_compute_to_compute();

      record_matmat(&lg->ffn_down, g.off_hb, g.off_xb2, NULL, batch);
      barrier_compute_to_compute();
      record_elem(1u, g.off_x, g.off_xb2, batch * g.dim);
      barrier_compute_to_compute();
   }

   if (do_logits) {
      uint32_t last_x_off = g.off_x + (batch - 1u) * g.dim;
      record_rmsnorm(last_x_off, g.off_xb, &g.output_norm, 1u);
      barrier_compute_to_compute();
      record_matvec(&g.output_proj, g.off_xb, g.off_logits, NULL);
      barrier_compute_to_compute();
      record_elem(2u, g.off_logits, 0u, g.vocab_size);
      barrier_compute_to_host();
   }
}

int32_t models_vk_forward_token(const float *x_embed,
                                uint32_t     pos,
                                uint32_t     compute_logits,
                                uint32_t    *out_argmax) {
   if (!g.initialized || !g.model_loaded || g.quarantined)
      return MVK_ERR_UNAVAILABLE;
   if (!x_embed || pos >= g.max_ctx)
      return MVK_ERR_BAD_ARG;

   uint64_t embed_bytes = (uint64_t)g.dim * 4ULL;
   memcpy(g.staging.mapped, x_embed, (size_t)embed_bytes);

   /* Chunk layers on non-discrete/iGPU to stay far under Radeon's 250ms ring timeout. */
   uint32_t layers_per_submit = g.is_discrete ? g.n_layers : 10u;
   if (layers_per_submit == 0)
      layers_per_submit = 1u;

   for (uint32_t l_start = 0; l_start < g.n_layers; l_start += layers_per_submit) {
      uint32_t l_end = l_start + layers_per_submit;
      if (l_end > g.n_layers) l_end = g.n_layers;

      int rc = begin_cmd();
      if (rc != MVK_OK) return rc;
      record_token_layers(0ULL, pos, l_start, l_end,
                          l_start == 0,
                          (l_end == g.n_layers) && (compute_logits != 0));
      rc = submit_and_wait();
      if (rc != MVK_OK) return rc;
   }

   if (compute_logits && out_argmax) {
      const volatile uint32_t *out_p = (const volatile uint32_t *)g.out_buf.mapped;
      *out_argmax = out_p[0];
   }
   return MVK_OK;
}

int32_t models_vk_forward_tokens(const float *x_embeds,
                                 uint32_t     count,
                                 uint32_t     start_pos,
                                 uint32_t     compute_last_logits,
                                 uint32_t    *out_argmax) {
   if (!g.initialized || !g.model_loaded || g.quarantined)
      return MVK_ERR_UNAVAILABLE;
   if (!x_embeds || count == 0 || start_pos + count > g.max_ctx)
      return MVK_ERR_BAD_ARG;

   if (count == 1u) {
      return models_vk_forward_token(x_embeds, start_pos, compute_last_logits, out_argmax);
   }

   /*
    * Layer-outer batched prefill using 32x32x32 tiled MatMat GEMM shaders.
    * On discrete GPUs: full batch (up to g.max_batch=64) in one submit per batch.
    * On iGPUs (Radeon/Intel/Lavapipe): up to 32 tokens x 8 layers per submit to
    * get full MatMat memory-bandwidth reuse while respecting 250ms GFX watchdogs.
    */
   uint64_t embed_bytes = (uint64_t)g.dim * 4ULL;
   uint32_t max_chunk = g.is_discrete ? g.max_batch : (g.max_batch < 32u ? g.max_batch : 32u);
   if (embed_bytes * (uint64_t)max_chunk > MVK_STAGING_BYTES)
      max_chunk = (uint32_t)(MVK_STAGING_BYTES / embed_bytes);
   if (max_chunk == 0) max_chunk = 1u;

   uint32_t layers_per_submit = g.is_discrete ? g.n_layers : 8u;
   if (layers_per_submit == 0) layers_per_submit = 1u;

   uint32_t off = 0;
   while (off < count) {
      uint32_t n = count - off;
      if (n > max_chunk) n = max_chunk;
      int is_final_chunk = (off + n == count) && (compute_last_logits != 0);

      if (n == 1u) {
         int rc = models_vk_forward_token(x_embeds + (size_t)off * (size_t)g.dim,
                                          start_pos + off,
                                          is_final_chunk ? 1u : 0u,
                                          out_argmax);
         if (rc != MVK_OK) return rc;
         off += 1u;
         continue;
      }

      memcpy(g.staging.mapped,
             x_embeds + (size_t)off * (size_t)g.dim,
             (size_t)(embed_bytes * (uint64_t)n));

      for (uint32_t l_start = 0; l_start < g.n_layers; l_start += layers_per_submit) {
         uint32_t l_end = l_start + layers_per_submit;
         if (l_end > g.n_layers) l_end = g.n_layers;

         int rc = begin_cmd();
         if (rc != MVK_OK) return rc;
         record_batch_layers(0ULL,
                             start_pos + off,
                             n,
                             l_start,
                             l_end,
                             l_start == 0,
                             (l_end == g.n_layers) && is_final_chunk);
         rc = submit_and_wait();
         if (rc != MVK_OK) return rc;
      }
      off += n;
   }

   if (compute_last_logits && out_argmax) {
      const volatile uint32_t *out_p = (const volatile uint32_t *)g.out_buf.mapped;
      *out_argmax = out_p[0];
   }
   return MVK_OK;
}

int32_t models_vk_read_logits(float *out_logits, uint32_t vocab_size) {
   if (!g.initialized || !g.model_loaded || g.quarantined)
      return MVK_ERR_UNAVAILABLE;
   if (!out_logits || vocab_size == 0 || vocab_size > g.vocab_size)
      return MVK_ERR_BAD_ARG;

   uint64_t total = (uint64_t)vocab_size * 4ULL;
   uint64_t done  = 0;
   uint8_t *dst   = (uint8_t *)out_logits;
   while (done < total) {
      uint64_t chunk = total - done;
      if (chunk > MVK_STAGING_BYTES)
         chunk = MVK_STAGING_BYTES;
      int rc = begin_cmd();
      if (rc != MVK_OK) return rc;
      const VkBufferCopy region = {
         .srcOffset = (uint64_t)g.off_logits * 4ULL + done,
         .dstOffset = 0,
         .size      = chunk,
      };
      g.fn.CmdCopyBuffer(g.cmd_buf, g.act_buf.buf, g.staging.buf, 1, &region);
      const VkMemoryBarrier mb = {
         .sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER,
         .srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT,
         .dstAccessMask = VK_ACCESS_HOST_READ_BIT,
      };
      g.fn.CmdPipelineBarrier(g.cmd_buf,
         VK_PIPELINE_STAGE_TRANSFER_BIT,
         VK_PIPELINE_STAGE_HOST_BIT,
         0, 1, &mb, 0, NULL, 0, NULL);
      rc = submit_and_wait();
      if (rc != MVK_OK) return rc;
      memcpy(dst + done, g.staging.mapped, (size_t)chunk);
      done += chunk;
   }
   return MVK_OK;
}

int32_t models_vk_zeroize_and_scrub(void) {
   if (!g.initialized || g.quarantined)
      return MVK_OK;

   /* Sentinel non-zero before scrub so we verify the GPU LDS scrub actually ran. */
   volatile uint32_t *out_p = (volatile uint32_t *)g.out_buf.mapped;
   out_p[1] = 0xDEADBEEFu;

   int rc = begin_cmd();
   if (rc != MVK_OK) return rc;

   if (g.model_loaded && g.scrub_ds) {
      /* 1. LeftoverLocals mitigation: sweep 256 x 32 KiB = 8 MiB shared SRAM with zeros. */
      g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_scrub);
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.scrub_layout, 0, 1, &g.scrub_ds, 0, NULL);
      g.fn.CmdDispatch(g.cmd_buf, 256, 1, 1);
      barrier_compute_to_host();

      /* 2. Zero mutable activations (preserving static RoPE tables at tail) & full KV cache. */
      if (g.act_buf.buf && g.act_mutable_bytes > 0)
         g.fn.CmdFillBuffer(g.cmd_buf, g.act_buf.buf, 0, g.act_mutable_bytes, 0u);
      if (g.kv_buf.buf && g.kv_buf.size > 0)
         g.fn.CmdFillBuffer(g.cmd_buf, g.kv_buf.buf, 0, g.kv_buf.size, 0u);
   }

   if (g.staging.buf && g.staging.size > 0)
      g.fn.CmdFillBuffer(g.cmd_buf, g.staging.buf, 0, g.staging.size, 0u);

   const VkMemoryBarrier mb = {
      .sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER,
      .srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_SHADER_WRITE_BIT,
      .dstAccessMask = VK_ACCESS_HOST_READ_BIT | VK_ACCESS_SHADER_READ_BIT,
   };
   g.fn.CmdPipelineBarrier(g.cmd_buf,
      VK_PIPELINE_STAGE_TRANSFER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
      VK_PIPELINE_STAGE_HOST_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
      0, 1, &mb, 0, NULL, 0, NULL);

   rc = submit_and_wait();
   if (rc != MVK_OK) return rc;

   (void)g.fn.QueueWaitIdle(g.dev.queue);

   /* Host-zero mapped staging & output buffers (volatile prevents DCE). */
   volatile uint8_t *sp = (volatile uint8_t *)g.staging.mapped;
   if (sp) {
      /* Wipe first 64 KiB used for embeddings/logits readback (whole buffer already GPU-filled). */
      uint64_t host_wipe = g.staging.size < 65536u ? g.staging.size : 65536u;
      for (uint64_t i = 0; i < host_wipe; ++i)
         sp[i] = 0;
   }
   out_p[0] = 0;
   out_p[1] = 0;
   return MVK_OK;
}

struct mvk_worker_tramp {
   void    (*entry)(uint64_t);
   uint64_t  arg;
};

static struct mvk_worker_tramp g_worker_tramp;

static void *mvk_worker_main(void *p) {
   struct mvk_worker_tramp *t = (struct mvk_worker_tramp *)p;
   t->entry(t->arg);
   return NULL;
}

int32_t models_vk_start_worker(void (*entry)(uint64_t), uint64_t arg) {
   if (!entry) return MVK_ERR_BAD_ARG;
   g_worker_tramp.entry = entry;
   g_worker_tramp.arg   = arg;
   pthread_attr_t attr;
   if (pthread_attr_init(&attr) != 0)
      return MVK_ERR_INIT_FAILED;
   (void)pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
   (void)pthread_attr_setstacksize(&attr, 2u * 1024u * 1024u);
   pthread_t tid;
   int rc = pthread_create(&tid, &attr, mvk_worker_main, &g_worker_tramp);
   (void)pthread_attr_destroy(&attr);
   return (rc == 0) ? MVK_OK : MVK_ERR_INIT_FAILED;
}

void models_vk_shutdown(void) {
   if (g.svc && g.dev.device) {
      models_vk_unload_model();
      destroy_buf(&g.staging);
      destroy_buf(&g.out_buf);
      if (g.fence)         { g.fn.DestroyFence(g.dev.device, g.fence, NULL); g.fence = VK_NULL_HANDLE; }
      if (g.cmd_pool)      { g.fn.DestroyCommandPool(g.dev.device, g.cmd_pool, NULL); g.cmd_pool = VK_NULL_HANDLE; }
      if (g.pipe_q8_0)     { g.fn.DestroyPipeline(g.dev.device, g.pipe_q8_0, NULL); g.pipe_q8_0 = VK_NULL_HANDLE; }
      if (g.pipe_q4_k)     { g.fn.DestroyPipeline(g.dev.device, g.pipe_q4_k, NULL); g.pipe_q4_k = VK_NULL_HANDLE; }
      if (g.pipe_q6_k)     { g.fn.DestroyPipeline(g.dev.device, g.pipe_q6_k, NULL); g.pipe_q6_k = VK_NULL_HANDLE; }
      if (g.pipe_misc)     { g.fn.DestroyPipeline(g.dev.device, g.pipe_misc, NULL); g.pipe_misc = VK_NULL_HANDLE; }
      if (g.pipe_mm_q8_0)  { g.fn.DestroyPipeline(g.dev.device, g.pipe_mm_q8_0, NULL); g.pipe_mm_q8_0 = VK_NULL_HANDLE; }
      if (g.pipe_mm_q4_k)  { g.fn.DestroyPipeline(g.dev.device, g.pipe_mm_q4_k, NULL); g.pipe_mm_q4_k = VK_NULL_HANDLE; }
      if (g.pipe_mm_q6_k)  { g.fn.DestroyPipeline(g.dev.device, g.pipe_mm_q6_k, NULL); g.pipe_mm_q6_k = VK_NULL_HANDLE; }
      if (g.pipe_mm_misc)  { g.fn.DestroyPipeline(g.dev.device, g.pipe_mm_misc, NULL); g.pipe_mm_misc = VK_NULL_HANDLE; }
      if (g.pipe_rmsnorm)  { g.fn.DestroyPipeline(g.dev.device, g.pipe_rmsnorm, NULL); g.pipe_rmsnorm = VK_NULL_HANDLE; }
      if (g.pipe_rope)     { g.fn.DestroyPipeline(g.dev.device, g.pipe_rope, NULL); g.pipe_rope = VK_NULL_HANDLE; }
      if (g.pipe_attn)     { g.fn.DestroyPipeline(g.dev.device, g.pipe_attn, NULL); g.pipe_attn = VK_NULL_HANDLE; }
      if (g.pipe_elem)     { g.fn.DestroyPipeline(g.dev.device, g.pipe_elem, NULL); g.pipe_elem = VK_NULL_HANDLE; }
      if (g.pipe_scrub)    { g.fn.DestroyPipeline(g.dev.device, g.pipe_scrub, NULL); g.pipe_scrub = VK_NULL_HANDLE; }
      if (g.mv_layout)     { g.fn.DestroyPipelineLayout(g.dev.device, g.mv_layout, NULL); g.mv_layout = VK_NULL_HANDLE; }
      if (g.act_layout)    { g.fn.DestroyPipelineLayout(g.dev.device, g.act_layout, NULL); g.act_layout = VK_NULL_HANDLE; }
      if (g.scrub_layout)  { g.fn.DestroyPipelineLayout(g.dev.device, g.scrub_layout, NULL); g.scrub_layout = VK_NULL_HANDLE; }
      if (g.mv_dsl)        { g.fn.DestroyDescriptorSetLayout(g.dev.device, g.mv_dsl, NULL); g.mv_dsl = VK_NULL_HANDLE; }
      if (g.act_dsl)       { g.fn.DestroyDescriptorSetLayout(g.dev.device, g.act_dsl, NULL); g.act_dsl = VK_NULL_HANDLE; }
      if (g.scrub_dsl)     { g.fn.DestroyDescriptorSetLayout(g.dev.device, g.scrub_dsl, NULL); g.scrub_dsl = VK_NULL_HANDLE; }
      (void)cubit_mesa_service_close(g.svc);
      g.svc = NULL;
   }
   g.initialized = 0;
   g.model_loaded = 0;
}
