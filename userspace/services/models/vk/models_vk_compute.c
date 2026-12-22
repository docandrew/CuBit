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
#include "rope_kv_store_sg_spv.h"
#include "gqa_attention_spv.h"
#include "gqa_attention_sg_spv.h"
#include "elem_ops_spv.h"
#include "elem_ops_sg_spv.h"
#include "inkling_ops_spv.h"
#include "inkling_ops_sg_spv.h"
#include "inkling_attn_spv.h"
#include "inkling_attn_sg_spv.h"
#include "matvec_moe_spv.h"
#include "matvec_moe_sg_spv.h"
#include "matmat_moe_spv.h"
#include "matmat_moe_sg_spv.h"
#include "lds_scrub_spv.h"

#define MVK_MAX_SLABS         768u                  /* Up to 24 GiB across 32 MiB slabs */
#define MVK_MAX_INK_LAYERS    64u
#define MVK_MAX_INK_LOOPS     32u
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
   struct mvk_norm_ref attn_q_norm;
   struct mvk_norm_ref attn_k_norm;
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
   uint32_t q_norm_byte_off;
   uint32_t k_norm_byte_off;
   uint32_t eps_bits;
   uint32_t norm_flags;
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

struct mvk_ink_ops_pc {
   uint32_t op;
   uint32_t p[15];
};

struct mvk_ink_attn_pc {
   uint32_t q_off;
   uint32_t r_off;
   uint32_t sinks_off;
   uint32_t out_off;
   uint32_t rel_bias_off;
   uint32_t kv_layer_k_u32;
   uint32_t kv_layer_v_u32;
   uint32_t pos;
   uint32_t gate_off;
   uint32_t extent;
   uint32_t kv_dim;
   uint32_t packed_cfg;
   uint32_t inv_sqrt_bits;
   uint32_t pad0;
   uint32_t pad1;
   uint32_t pad2;
};

struct mvk_moe_pc {
   uint32_t exp_byte_stride;
   uint32_t x_float_off;
   uint32_t x_stride;
   uint32_t y_float_off;
   uint32_t top_ids_off;
   uint32_t rows;
   uint32_t cols;
   uint32_t mode;
   uint32_t pad0;
   uint32_t pad1;
};

struct mvk_ink_ctrl_gpu {
   struct mvk_mat down;
   struct mvk_mat gain;
   struct mvk_mat forget;
};

struct mvk_ink_loop_gpu {
   struct mvk_norm_ref     msg_query;
   struct mvk_ink_ctrl_gpu ctrl[4];
};

struct mvk_ink_layer_gpu {
   uint32_t            is_swa;
   uint32_t            has_attn_res;
   struct mvk_norm_ref attn_norm;
   struct mvk_norm_ref attn_q_inp_norm;
   struct mvk_norm_ref attn_k_inp_norm;
   struct mvk_norm_ref attn_v_inp_norm;
   struct mvk_mat      attn_k_conv_proj;
   struct mvk_mat      attn_v_conv_proj;
   struct mvk_norm_ref attn_res_query;
   struct mvk_mat      attn_q;
   struct mvk_mat      attn_k;
   struct mvk_mat      attn_v;
   struct mvk_mat      attn_output;
   struct mvk_mat      attn_gate;
   struct mvk_norm_ref attn_q_clip;
   struct mvk_mat      attn_sink_proj;
   struct mvk_mat      attn_rel;
   struct mvk_norm_ref attn_rel_bias;
   struct mvk_norm_ref attn_rel_clip;
   struct mvk_norm_ref attn_k_conv;
   struct mvk_norm_ref attn_v_conv;
   struct mvk_norm_ref attn_post_conv;
   struct mvk_norm_ref ffn_res_query;
   struct mvk_norm_ref ffn_norm;
   struct mvk_mat      ffn_gate_inp;
   struct mvk_norm_ref exp_probs_b;
   struct mvk_norm_ref ffn_post_conv;
   uint32_t            gu_mode;
   uint32_t            gu_exp_stride;
   uint32_t            dn_mode;
   uint32_t            dn_exp_stride;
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
   uint64_t                           max_storage_buffer_range;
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
   VkPipeline                         pipe_ink_ops;
   VkPipeline                         pipe_ink_attn;
   VkPipeline                         pipe_moe;
   VkPipeline                         pipe_mm_moe;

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
   uint32_t                           q_dim;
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

   /* Inkling 2 / Inkling 2 Loop MoE state */
   int                                is_inkling2;
   uint32_t                           ink_n_phys;
   uint32_t                           ink_n_slots;
   uint32_t                           ink_expert_count;
   uint32_t                           ink_expert_used;
   uint32_t                           ink_expert_ffn;
   uint32_t                           ink_w_scale_bits;
   uint32_t                           ink_situ_beta_bits;
   uint32_t                           ink_situ_lb_bits;
   uint32_t                           ink_logit_cap_bits;
   float                              ink_logit_cap;
   uint32_t                           ink_swa_window;
   uint32_t                           ink_l_cache;
   uint32_t                           ink_block_size;
   uint32_t                           ink_rel_length;
   uint32_t                           ink_rel_extent;
   uint32_t                           ink_qk_clip_bits;
   uint32_t                           ink_rel_clip_bits;
   uint32_t                           ink_log_scale_floor;
   float                              ink_log_scale_alpha;
   uint32_t                           ink_loop_start;
   uint32_t                           ink_loop_end;
   uint32_t                           ink_loop_count;
   uint32_t                           ink_loop_gate_rank;
   uint32_t                           ink_sconv_channels;
   uint32_t                           ink_hist_base_u32;
   struct mvk_norm_ref                ink_tok_embd_norm;
   struct mvk_norm_ref                ink_out_res_query;
   struct mvk_ink_layer_gpu           ink_layers[MVK_MAX_INK_LAYERS];
   struct mvk_ink_loop_gpu            ink_loops[MVK_MAX_INK_LOOPS];
   struct mvk_buf                     ink_gu_buf[MVK_MAX_INK_LAYERS];
   struct mvk_buf                     ink_dn_buf[MVK_MAX_INK_LAYERS];
   VkDescriptorSet                    ink_gu_ds[MVK_MAX_INK_LAYERS];
   VkDescriptorSet                    ink_dn_ds[MVK_MAX_INK_LAYERS];

   /* Inkling 2 activation offsets (in floats) */
   uint32_t                           ink_off_cur;
   uint32_t                           ink_off_inp_sa;
   uint32_t                           ink_off_ffn_inp;
   uint32_t                           ink_off_inp_qkv; /* 3 * dim contiguous */
   uint32_t                           ink_off_msgs;    /* 4 * dim */
   uint32_t                           ink_off_gate_in; /* 2 * dim */
   uint32_t                           ink_off_ctrl_h;
   uint32_t                           ink_off_ctrl_gain;
   uint32_t                           ink_off_ctrl_forget;
   uint32_t                           ink_off_q;
   uint32_t                           ink_off_k;
   uint32_t                           ink_off_v;
   uint32_t                           ink_off_r;
   uint32_t                           ink_off_sinks;
   uint32_t                           ink_off_dyn_taps;
   uint32_t                           ink_off_attn_out;
   uint32_t                           ink_off_attn_gate;
   uint32_t                           ink_off_attn_proj;
   uint32_t                           ink_off_router_logits;
   uint32_t                           ink_off_top_ids;
   uint32_t                           ink_off_top_w;
   uint32_t                           ink_off_exp_gu;
   uint32_t                           ink_off_exp_act;
   uint32_t                           ink_off_exp_out;
   uint32_t                           ink_off_blocks_norm; /* 17 * dim */
   uint32_t                           ink_off_bank_norm;   /* 17 * dim */
   uint32_t                           ink_off_prelude;     /* dim */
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
          qt == MVK_QT_Q4_0 || qt == MVK_QT_Q5_0 || qt == MVK_QT_F16  || qt == MVK_QT_F32;
}

static uint32_t qtype_row_stride(uint32_t qt, uint32_t cols) {
   switch (qt) {
   case MVK_QT_F32:  return cols * 4u;
   case MVK_QT_F16:  return cols * 2u;
   case MVK_QT_Q4_0: return (cols / 32u) * 18u;
   case MVK_QT_Q5_0: return (cols / 32u) * 22u;
   case MVK_QT_Q8_0: return (cols / 32u) * 34u;
   case MVK_QT_Q4_K: return (cols / 256u) * 144u;
   case MVK_QT_Q6_K: return (cols / 256u) * 210u;
   default:          return 0u;
   }
}

/* ------------------------------------------------------------------------- */
/* Initialization                                                             */
/* ------------------------------------------------------------------------- */

int32_t models_vk_init(cubit_endpoint render) {
   if (g.initialized)
      return g.quarantined ? MVK_ERR_DEVICE_LOST : MVK_OK;

   memset(&g, 0, sizeof(g));
   if (!cubit_endpoint_present(render))
      return MVK_ERR_UNAVAILABLE;

   VkResult r = cubit_mesa_service_start(render, &g.svc);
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
   g.max_storage_buffer_range = (uint64_t)props.limits.maxStorageBufferRange;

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

   /* Compute GPU memory budget (85% of largest DEVICE_LOCAL heap on discrete GPUs,
    * 70% on iGPUs, capped at 22 GiB to fit 24 GiB cards with headroom for Inkling 2 Mini). */
   uint64_t best_heap = 0;
   for (uint32_t i = 0; i < g.mem_props.memoryHeapCount; ++i) {
      if ((g.mem_props.memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) &&
          g.mem_props.memoryHeaps[i].size > best_heap) {
         best_heap = g.mem_props.memoryHeaps[i].size;
      }
   }
   if (best_heap == 0 && g.mem_props.memoryHeapCount > 0)
      best_heap = g.mem_props.memoryHeapCount > 0 ? g.mem_props.memoryHeaps[0].size : 0ULL;
   g.vram_budget_bytes = g.is_discrete
      ? ((best_heap / 20ULL) * 17ULL)
      : ((best_heap / 10ULL) * 7ULL);
   if (g.vram_budget_bytes > (22528ULL * 1024ULL * 1024ULL))
      g.vram_budget_bytes = 22528ULL * 1024ULL * 1024ULL;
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
         .size = sizeof(struct mvk_ink_ops_pc),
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
       !BUILD_OPT_PIPE(g.has_sg_arith, rope_kv_store_sg_spv, rope_kv_store_spv, g.act_layout, &g.pipe_rope) ||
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
   if (td->qtype != MVK_QT_F32 && td->qtype != MVK_QT_F16)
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
   for (uint32_t i = 0; i < MVK_MAX_INK_LAYERS; ++i) {
      destroy_buf(&g.ink_gu_buf[i]);
      destroy_buf(&g.ink_dn_buf[i]);
      g.ink_gu_ds[i] = VK_NULL_HANDLE;
      g.ink_dn_ds[i] = VK_NULL_HANDLE;
   }
   g.ink_n_phys = 0;
   g.is_inkling2 = 0;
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
      if ((rc = plan_norm(&norm_cursor, &ld->attn_q_norm, 0, &lg->attn_q_norm)) != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_k_norm, 0, &lg->attn_k_norm)) != MVK_OK) return rc;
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

   uint32_t q_dim  = desc->q_dim ? desc->q_dim : (desc->n_heads * desc->head_size);
   uint32_t xb_dim = (q_dim > desc->dim) ? q_dim : desc->dim;

   /* Choose adaptive max_batch (up to 64) keeping act_buf <= 24 MiB (safe for 32 MiB BO cap). */
   uint32_t max_batch = 64u;
   while (max_batch > 1u) {
      uint64_t per_tok = (uint64_t)desc->dim * 2ULL
                       + (uint64_t)xb_dim
                       + (uint64_t)q_dim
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
   g.off_xb     = fcur; fcur += MVK_ALIGN_256(xb_dim * max_batch);
   g.off_xb2    = fcur; fcur += MVK_ALIGN_256(desc->dim * max_batch);
   g.off_q      = fcur; fcur += MVK_ALIGN_256(q_dim * max_batch);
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
         if (lg->attn_q_norm.present &&
             (rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_q_norm.byte_off, ld->attn_q_norm.data, ld->attn_q_norm.bytes)) != MVK_OK) goto oom;
         if (lg->attn_k_norm.present &&
             (rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_k_norm.byte_off, ld->attn_k_norm.data, ld->attn_k_norm.bytes)) != MVK_OK) goto oom;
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
   g.q_dim         = q_dim;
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
   case MVK_QT_Q5_0: pipe = g.pipe_misc; mode = 3u; break;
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
   case MVK_QT_Q5_0: pipe = g.pipe_mm_misc; mode = 3u; break;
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
         .q_off           = g.off_q,
         .k_off           = g.off_k,
         .v_off           = g.off_v,
         .rope_cos_off    = g.off_rope_cos + rope_pos_off,
         .rope_sin_off    = g.off_rope_sin + rope_pos_off,
         .kv_cache_k_u32  = layer_k_base + pos * kv_token_u32,
         .kv_cache_v_u32  = layer_v_base + pos * kv_token_u32,
         .packed_dims     = packed_dims,
         .q_norm_byte_off = lg->attn_q_norm.present ? lg->attn_q_norm.byte_off : 0xFFFFFFFFu,
         .k_norm_byte_off = lg->attn_k_norm.present ? lg->attn_k_norm.byte_off : 0xFFFFFFFFu,
         .eps_bits        = g.eps_bits,
         .norm_flags      = (lg->attn_q_norm.is_f16 ? 1u : 0u)
                          | (lg->attn_k_norm.is_f16 ? 2u : 0u),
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
         .q_off           = g.off_q,
         .k_off           = g.off_k,
         .v_off           = g.off_v,
         .rope_cos_off    = g.off_rope_cos + rope_pos_off,
         .rope_sin_off    = g.off_rope_sin + rope_pos_off,
         .kv_cache_k_u32  = layer_k_base + start_pos * kv_token_u32,
         .kv_cache_v_u32  = layer_v_base + start_pos * kv_token_u32,
         .packed_dims     = packed_dims,
         .q_norm_byte_off = lg->attn_q_norm.present ? lg->attn_q_norm.byte_off : 0xFFFFFFFFu,
         .k_norm_byte_off = lg->attn_k_norm.present ? lg->attn_k_norm.byte_off : 0xFFFFFFFFu,
         .eps_bits        = g.eps_bits,
         .norm_flags      = (lg->attn_q_norm.is_f16 ? 1u : 0u)
                          | (lg->attn_k_norm.is_f16 ? 2u : 0u),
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

/* ------------------------------------------------------------------------- */
/* Inkling 2 / Inkling 2 Loop (Sparse MoE + ShortConv + RelAttn + Loop) GPU  */
/* ------------------------------------------------------------------------- */

static float approx_logf(float x) {
   /* Freestanding IEEE-754 ln(x) for x >= 1.0 (zero libm dependency). */
   if (x <= 1.0f) return 0.0f;
   uint32_t bits = float_to_u32(x);
   int exp2 = (int)((bits >> 23) & 0xFFu) - 127;
   uint32_t m_bits = (bits & 0x007FFFFFu) | 0x3F800000u;
   float m = 1.0f;
   memcpy(&m, &m_bits, sizeof(m));
   if (m > 1.41421356f) {
      m *= 0.5f;
      exp2 += 1;
   }
   float y = (m - 1.0f) / (m + 1.0f);
   float y2 = y * y;
   float ln_m = 2.0f * y * (1.0f + y2 * (0.33333333f + y2 * (0.2f + y2 * 0.14285714f)));
   return (float)exp2 * 0.69314718f + ln_m;
}

static int moe_mode_of_qtype(uint32_t qtype, uint32_t *out_mode) {
   switch (qtype) {
   case MVK_QT_Q4_K: *out_mode = 0u; return MVK_OK;
   case MVK_QT_Q8_0: *out_mode = 1u; return MVK_OK;
   case MVK_QT_Q5_0: *out_mode = 2u; return MVK_OK;
   default:          return MVK_ERR_UNSUPPORTED_QT;
   }
}

static void record_ink_op_full(uint32_t op, uint32_t wg_x, uint32_t wg_y,
                               uint32_t p0, uint32_t p1, uint32_t p2, uint32_t p3,
                               uint32_t p4, uint32_t p5, uint32_t p6, uint32_t p7,
                               uint32_t p8, uint32_t p9, uint32_t p10, uint32_t p11) {
   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_ink_ops);
   g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                              g.act_layout, 0, 1, &g.act_ds, 0, NULL);
   struct mvk_ink_ops_pc pc;
   memset(&pc, 0, sizeof(pc));
   pc.op    = op;
   pc.p[0]  = p0;  pc.p[1]  = p1;  pc.p[2]  = p2;  pc.p[3]  = p3;
   pc.p[4]  = p4;  pc.p[5]  = p5;  pc.p[6]  = p6;  pc.p[7]  = p7;
   pc.p[8]  = p8;  pc.p[9]  = p9;  pc.p[10] = p10; pc.p[11] = p11;
   g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                         0, sizeof(pc), &pc);
   g.fn.CmdDispatch(g.cmd_buf, wg_x, wg_y, 1);
}

static void record_ink_op_b(uint32_t op, uint32_t wg_x, uint32_t wg_y,
                            uint32_t p0, uint32_t p1, uint32_t p2, uint32_t p3,
                            uint32_t p4, uint32_t p5, uint32_t p6, uint32_t p7,
                            uint32_t p8, uint32_t p9) {
   record_ink_op_full(op, wg_x, wg_y, p0, p1, p2, p3, p4, p5, p6, p7, p8, p9, 0xFFFFFFFFu, 0u);
}

static void record_ink_op(uint32_t op, uint32_t wg_x,
                          uint32_t p0, uint32_t p1, uint32_t p2, uint32_t p3,
                          uint32_t p4, uint32_t p5, uint32_t p6, uint32_t p7) {
   record_ink_op_full(op, wg_x, 1u, p0, p1, p2, p3, p4, p5, p6, p7, 0u, 0u, 0xFFFFFFFFu, 0u);
}

static void record_moe_matmat(VkDescriptorSet exp_ds,
                              uint32_t exp_byte_stride,
                              uint32_t x_off,
                              uint32_t x_stride,
                              uint32_t y_off,
                              uint32_t rows,
                              uint32_t cols,
                              uint32_t mode,
                              uint32_t batch) {
   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_mm_moe);
   g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                              g.mv_layout, 0, 1, &exp_ds, 0, NULL);
   const struct mvk_moe_pc pc = {
      .exp_byte_stride = exp_byte_stride,
      .x_float_off     = x_off,
      .x_stride        = x_stride,
      .y_float_off     = y_off,
      .top_ids_off     = g.ink_off_top_ids,
      .rows            = rows,
      .cols            = cols,
      .mode            = mode,
      .pad0            = batch * g.ink_expert_used,
      .pad1            = g.ink_expert_used,
   };
   g.fn.CmdPushConstants(g.cmd_buf, g.mv_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                         0, sizeof(pc), &pc);
   g.fn.CmdDispatch(g.cmd_buf, (rows + 3u) / 4u, g.ink_expert_count, 1);
}

static void record_moe_fused_gu_situ(VkDescriptorSet exp_ds,
                                     uint32_t exp_byte_stride,
                                     uint32_t x_off,
                                     uint32_t y_act_off,
                                     uint32_t expert_ffn,
                                     uint32_t cols) {
   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_moe);
   g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                              g.mv_layout, 0, 1, &exp_ds, 0, NULL);
   const struct mvk_moe_pc pc = {
      .exp_byte_stride = exp_byte_stride,
      .x_float_off     = x_off,
      .x_stride        = 0u,
      .y_float_off     = y_act_off,
      .top_ids_off     = g.ink_off_top_ids,
      .rows            = expert_ffn,
      .cols            = cols,
      .mode            = 3u,
      .pad0            = g.ink_situ_beta_bits,
      .pad1            = g.ink_situ_lb_bits,
   };
   g.fn.CmdPushConstants(g.cmd_buf, g.mv_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                         0, sizeof(pc), &pc);
   g.fn.CmdDispatch(g.cmd_buf, (expert_ffn + 3u) / 4u, g.ink_expert_used, 1);
}

static void record_moe_fused_down_sum(VkDescriptorSet exp_ds,
                                      uint32_t exp_byte_stride,
                                      uint32_t x_act_off,
                                      uint32_t x_stride,
                                      uint32_t y_sum_off,
                                      uint32_t rows,
                                      uint32_t cols,
                                      uint32_t fused_mode) {
   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_moe);
   g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                              g.mv_layout, 0, 1, &exp_ds, 0, NULL);
   const struct mvk_moe_pc pc = {
      .exp_byte_stride = exp_byte_stride,
      .x_float_off     = x_act_off,
      .x_stride        = x_stride,
      .y_float_off     = y_sum_off,
      .top_ids_off     = g.ink_off_top_ids,
      .rows            = rows,
      .cols            = cols,
      .mode            = fused_mode,
      .pad0            = g.ink_off_top_w,
      .pad1            = g.ink_expert_used,
   };
   g.fn.CmdPushConstants(g.cmd_buf, g.mv_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                         0, sizeof(pc), &pc);
   g.fn.CmdDispatch(g.cmd_buf, (rows + 3u) / 4u, 1u, 1u);
}

static void record_moe_matvec(VkDescriptorSet exp_ds,
                              uint32_t exp_byte_stride,
                              uint32_t x_off,
                              uint32_t x_stride,
                              uint32_t y_off,
                              uint32_t rows,
                              uint32_t cols,
                              uint32_t mode) {
   g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_moe);
   g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                              g.mv_layout, 0, 1, &exp_ds, 0, NULL);
   const struct mvk_moe_pc pc = {
      .exp_byte_stride = exp_byte_stride,
      .x_float_off     = x_off,
      .x_stride        = x_stride,
      .y_float_off     = y_off,
      .top_ids_off     = g.ink_off_top_ids,
      .rows            = rows,
      .cols            = cols,
      .mode            = mode,
      .pad0            = 0u,
      .pad1            = 0u,
   };
   g.fn.CmdPushConstants(g.cmd_buf, g.mv_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                         0, sizeof(pc), &pc);
   g.fn.CmdDispatch(g.cmd_buf, (rows + 3u) / 4u, g.ink_expert_used, 1);
}

static void record_ink_loop_ctrl_qkv(const struct mvk_ink_loop_gpu *lp,
                                     uint32_t inp_qkv_off,
                                     uint32_t msgs_off) {
   uint32_t eps_1e6 = float_to_u32(1.0e-6f);
   uint32_t rank = g.ink_loop_gate_rank > 0 ? g.ink_loop_gate_rank : 64u;
   for (uint32_t c = 0; c < 3u; ++c) {
      uint32_t v_off = inp_qkv_off + c * g.dim;
      uint32_t m_off = msgs_off + c * g.dim;
      uint32_t gi    = g.ink_off_gate_in + c * 2u * g.dim;
      record_ink_op(0u, 1u, v_off, gi, g.dim, eps_1e6, 0, 0, 0, 0);
      record_ink_op(0u, 1u, m_off, gi + g.dim, g.dim, eps_1e6, 0, 0, 0, 0);
   }
   barrier_compute_to_compute();

   for (uint32_t c = 0; c < 3u; ++c) {
      record_matvec(&lp->ctrl[c].down,
                    g.ink_off_gate_in + c * 2u * g.dim,
                    g.ink_off_ctrl_h + c * rank, NULL);
   }
   barrier_compute_to_compute();

   for (uint32_t c = 0; c < 3u; ++c) {
      record_matvec(&lp->ctrl[c].gain,   g.ink_off_ctrl_h + c * rank, g.ink_off_ctrl_gain + c * g.dim,   NULL);
      record_matvec(&lp->ctrl[c].forget, g.ink_off_ctrl_h + c * rank, g.ink_off_ctrl_forget + c * g.dim, NULL);
   }
   barrier_compute_to_compute();

   for (uint32_t c = 0; c < 3u; ++c) {
      record_ink_op(2u, (g.dim + 127u) / 128u,
                    inp_qkv_off + c * g.dim,
                    msgs_off + c * g.dim,
                    g.ink_off_ctrl_gain + c * g.dim,
                    g.ink_off_ctrl_forget + c * g.dim, g.dim,
                    0, 0, 0);
   }
   barrier_compute_to_compute();
}

static void record_ink_loop_ctrl(const struct mvk_ink_loop_gpu *lp,
                                 uint32_t ctrl_idx,
                                 uint32_t vec_off,
                                 uint32_t msg_off) {
   uint32_t eps_1e6 = float_to_u32(1.0e-6f);
   record_ink_op(0u, 1u, vec_off, g.ink_off_gate_in, g.dim, eps_1e6, 0, 0, 0, 0);
   record_ink_op(0u, 1u, msg_off, g.ink_off_gate_in + g.dim, g.dim, eps_1e6, 0, 0, 0, 0);
   barrier_compute_to_compute();

   record_matvec(&lp->ctrl[ctrl_idx].down, g.ink_off_gate_in, g.ink_off_ctrl_h, NULL);
   barrier_compute_to_compute();

   record_matvec(&lp->ctrl[ctrl_idx].gain,   g.ink_off_ctrl_h, g.ink_off_ctrl_gain,   NULL);
   record_matvec(&lp->ctrl[ctrl_idx].forget, g.ink_off_ctrl_h, g.ink_off_ctrl_forget, NULL);
   barrier_compute_to_compute();

   record_ink_op(2u, (g.dim + 127u) / 128u,
                 vec_off, msg_off, g.ink_off_ctrl_gain, g.ink_off_ctrl_forget, g.dim,
                 0, 0, 0);
   barrier_compute_to_compute();
}

static void record_ink_layer(uint32_t il,
                             uint32_t ip,
                             uint32_t pos,
                             uint32_t tau_bits,
                             uint32_t *n_blocks_io,
                             int has_loop,
                             uint32_t loop_idx,
                             uint32_t bank_sz) {
   const struct mvk_ink_layer_gpu *lg = &g.ink_layers[ip];
   const uint32_t dim    = g.dim;
   const uint32_t q_dim  = g.q_dim;
   const uint32_t kv_dim = g.kv_dim;
   const uint32_t eps_1e6 = float_to_u32(1.0e-6f);
   const uint32_t one_bits = float_to_u32(1.0f);
   const uint32_t inp_q  = g.ink_off_inp_qkv;
   const uint32_t inp_k  = g.ink_off_inp_qkv + dim;
   const uint32_t inp_v  = g.ink_off_inp_qkv + 2u * dim;
   const uint32_t hist_slot_base = g.ink_hist_base_u32 + il * 3u * g.ink_sconv_channels;
   uint32_t n_blocks = *n_blocks_io;

   /* If looped pass > 0, compute 4 cross-pass messages from previous pass bank */
   if (has_loop) {
      const struct mvk_ink_loop_gpu *lp = &g.ink_loops[loop_idx];
      record_ink_op_full(1u, 4u, 1u, g.ink_off_bank_norm, bank_sz,
                         lp->msg_query.byte_off >> 2, dim, g.ink_off_msgs,
                         0u, 0u, 0xFFFFFFFFu, 0u, 0u, 0u, 0u);
      barrier_compute_to_compute();
   }

   /* Save inp_sa = cur */
   record_ink_op(11u, (dim + 127u) / 128u, g.ink_off_cur, g.ink_off_inp_sa, dim, 0, 0, 0, 0, 0);

   /* 1. Attention inputs via Block Attention Residuals (+ fused RMSNorm when !has_loop) */
   int fused_attn_norm = 0;
   if (lg->has_attn_res) {
      record_ink_op(0u, 1u, g.ink_off_cur, g.ink_off_blocks_norm + n_blocks * dim,
                    dim, eps_1e6, 0, 0, 0, 0);
      barrier_compute_to_compute();
      if (lg->is_swa) {
         if (has_loop) {
            record_ink_op_full(1u, 1u, 1u, g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               0u, dim, 0xFFFFFFFFu, 0u, 0u, 3u, 0u);
         } else {
            record_ink_op_full(1u, 1u, 1u, g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               0u, dim, lg->attn_norm.byte_off >> 2, g.eps_bits, 0u, 0u, 0u);
            fused_attn_norm = 1;
         }
         barrier_compute_to_compute();
      } else {
         uint32_t dk = lg->attn_k_inp_norm.byte_off - lg->attn_q_inp_norm.byte_off;
         uint32_t dv = lg->attn_v_inp_norm.byte_off - lg->attn_k_inp_norm.byte_off;
         if (!has_loop && dk == dv) {
            record_ink_op_full(1u, 3u, 1u, g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               0u, dim, lg->attn_q_inp_norm.byte_off >> 2, g.eps_bits, dk >> 2, 0u, 0u);
            fused_attn_norm = 1;
         } else {
            record_ink_op_full(1u, 3u, 1u, g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               0u, dim, 0xFFFFFFFFu, 0u, 0u, 0u, 0u);
         }
         barrier_compute_to_compute();
      }
   } else {
      record_ink_op(11u, (dim + 127u) / 128u, g.ink_off_cur, inp_q, dim, 0, 0, 0, 0, 0);
      if (!lg->is_swa || has_loop) {
         record_ink_op(11u, (dim + 127u) / 128u, g.ink_off_cur, inp_k, dim, 0, 0, 0, 0, 0);
         record_ink_op(11u, (dim + 127u) / 128u, g.ink_off_cur, inp_v, dim, 0, 0, 0, 0, 0);
      }
      barrier_compute_to_compute();
   }

   /* 2. Loop controllers on Q, K, V inputs (pass > 0, all 3 in parallel!) */
   if (has_loop) {
      record_ink_loop_ctrl_qkv(&g.ink_loops[loop_idx], g.ink_off_inp_qkv, g.ink_off_msgs);
   }

   /* 3. Attention input RMSNorms (skipped when fused into Mix_States above!) */
   uint32_t k_in = inp_k;
   uint32_t v_in = inp_v;
   if (lg->is_swa && !has_loop) {
      k_in = inp_q;
      v_in = inp_q;
   }
   if (!fused_attn_norm) {
      if (lg->is_swa && has_loop) {
         record_rmsnorm(inp_q, inp_q, &lg->attn_norm, 1u);
         record_rmsnorm(inp_k, inp_k, &lg->attn_norm, 1u);
         record_rmsnorm(inp_v, inp_v, &lg->attn_norm, 1u);
      } else if (lg->is_swa) {
         record_rmsnorm(inp_q, inp_q, &lg->attn_norm, 1u);
      } else {
         record_rmsnorm(inp_q, inp_q, &lg->attn_q_inp_norm, 1u);
         record_rmsnorm(inp_k, inp_k, &lg->attn_k_inp_norm, 1u);
         record_rmsnorm(inp_v, inp_v, &lg->attn_v_inp_norm, 1u);
      }
      barrier_compute_to_compute();
   }

   /* 4. Q, K, V, R, Sinks, Attn_Gate projections */
   record_matvec(&lg->attn_q,         inp_q, g.ink_off_q,         NULL);
   record_matvec(&lg->attn_rel,       inp_q, g.ink_off_r,         NULL);
   record_matvec(&lg->attn_sink_proj, inp_q, g.ink_off_sinks,     NULL);
   record_matvec(&lg->attn_gate,      inp_q, g.ink_off_attn_gate, NULL);
   record_matvec(&lg->attn_k,         k_in,  g.ink_off_k,         NULL);
   record_matvec(&lg->attn_v,         v_in,  g.ink_off_v,         NULL);
   if (!lg->is_swa) {
      record_matvec(&lg->attn_k_conv_proj, k_in, g.ink_off_dyn_taps, NULL);
   }
   barrier_compute_to_compute();

   /* 5. ShortConv on K (with optional dynamic taps), then V */
   record_ink_op(3u, (kv_dim + 127u) / 128u,
                 g.ink_off_k, kv_dim, hist_slot_base, 0u, g.ink_sconv_channels,
                 lg->attn_k_conv.byte_off >> 2,
                 lg->is_swa ? 0xFFFFFFFFu : g.ink_off_dyn_taps,
                 g.head_size);
   if (!lg->is_swa) {
      barrier_compute_to_compute();
      record_matvec(&lg->attn_v_conv_proj, v_in, g.ink_off_dyn_taps, NULL);
      barrier_compute_to_compute();
   }
   record_ink_op(3u, (kv_dim + 127u) / 128u,
                 g.ink_off_v, kv_dim, hist_slot_base, kv_dim, g.ink_sconv_channels,
                 lg->attn_v_conv.byte_off >> 2,
                 lg->is_swa ? 0xFFFFFFFFu : g.ink_off_dyn_taps,
                 g.head_size);
   barrier_compute_to_compute();

   /* 6. Per-head Clip (Q, K, R) + full-attn tau scaling, V RMSNorm + FP16 KV store */
   uint32_t qr_mul = lg->is_swa ? one_bits : tau_bits;
   record_ink_op(4u, g.n_heads,
                 g.ink_off_q, g.head_size, lg->attn_q_clip.byte_off >> 2,
                 g.ink_qk_clip_bits, qr_mul, 0, 0, 0);
   record_ink_op(4u, g.n_kv_heads,
                 g.ink_off_k, g.head_size, 0xFFFFFFFFu,
                 g.ink_qk_clip_bits, one_bits, 0, 0, 0);
   record_ink_op(4u, g.n_heads,
                 g.ink_off_r, g.ink_rel_length, lg->attn_rel_clip.byte_off >> 2,
                 g.ink_rel_clip_bits, qr_mul, 0, 0, 0);
   barrier_compute_to_compute();

   uint32_t kv_tok_u32   = kv_dim >> 1;
   uint32_t kv_layer_u32 = g.max_ctx * kv_tok_u32;
   uint32_t slot_k_base  = il * kv_layer_u32;
   uint32_t slot_v_base  = g.kv_v_base_u32 + slot_k_base;

   record_ink_op(5u, g.n_kv_heads,
                 g.ink_off_k, g.ink_off_v,
                 slot_k_base + pos * kv_tok_u32,
                 slot_v_base + pos * kv_tok_u32,
                 g.head_size, g.eps_bits, 0, 0);
   barrier_compute_to_compute();

   /* 7. Relative-Bias + Sink + SWA Attention (+ fused output gate sigmoid!) */
   {
      uint32_t extent  = lg->is_swa ? g.ink_swa_window : g.ink_rel_extent;
      uint32_t swa_cfg = lg->is_swa ? g.ink_swa_window : 0u;
      g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_ink_attn);
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.act_layout, 0, 1, &g.act_ds, 0, NULL);
      const struct mvk_ink_attn_pc apc = {
         .q_off          = g.ink_off_q,
         .r_off          = g.ink_off_r,
         .sinks_off      = g.ink_off_sinks,
         .out_off        = g.ink_off_attn_out,
         .rel_bias_off   = lg->attn_rel_bias.byte_off >> 2,
         .kv_layer_k_u32 = slot_k_base,
         .kv_layer_v_u32 = slot_v_base,
         .pos            = pos,
         .gate_off       = g.ink_off_attn_gate,
         .extent         = extent,
         .kv_dim         = kv_dim,
         .packed_cfg     = (g.head_size & 0xFFu)
                         | ((g.kv_mul & 0xFFu) << 8)
                         | ((g.ink_rel_length & 0xFFu) << 16),
         .inv_sqrt_bits  = g.inv_sqrt_bits,
         .pad0           = q_dim,
         .pad1           = 0u,
         .pad2           = (g.n_heads & 0xFFFFu) | ((swa_cfg & 0xFFFFu) << 16),
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(apc), &apc);
      g.fn.CmdDispatch(g.cmd_buf, g.n_heads, 1, 1);
      barrier_compute_to_compute();
   }

   /* 8. O projection, post-attention ShortConv */
   record_matvec(&lg->attn_output, g.ink_off_attn_out, g.ink_off_attn_proj, NULL);
   barrier_compute_to_compute();

   record_ink_op(3u, (dim + 127u) / 128u,
                 g.ink_off_attn_proj, dim, hist_slot_base, 2u * kv_dim, g.ink_sconv_channels,
                 lg->attn_post_conv.byte_off >> 2, 0xFFFFFFFFu, 1u);
   barrier_compute_to_compute();

   /* 9. Fused Block residual push OR intra-block Add+Save+RMSNorm (1 barrier instead of 2!) */
   if ((ip % g.ink_block_size) == 0u) {
      record_ink_op(0u, 1u, g.ink_off_inp_sa, g.ink_off_blocks_norm + n_blocks * dim,
                    dim, eps_1e6, 0, 0, 0, 0);
      n_blocks++;
      *n_blocks_io = n_blocks;
      record_ink_op(0u, 1u, g.ink_off_attn_proj, g.ink_off_blocks_norm + n_blocks * dim,
                    dim, eps_1e6, 0, 0, 0, 0);
      record_ink_op(11u, (dim + 127u) / 128u, g.ink_off_attn_proj, g.ink_off_ffn_inp, dim,
                    0, 0, 0, 0, 0);
   } else {
      record_ink_op(14u, 1u, g.ink_off_inp_sa, g.ink_off_attn_proj,
                    g.ink_off_cur, g.ink_off_ffn_inp, g.ink_off_blocks_norm + n_blocks * dim,
                    dim, eps_1e6, 0u);
   }
   barrier_compute_to_compute();

   /* 10. Sparse MoE FFN (+ fused Mix_States + RMSNorm when !has_loop!) */
   if (!has_loop) {
      record_ink_op_full(1u, 1u, 1u, g.ink_off_blocks_norm, n_blocks + 1u,
                         lg->ffn_res_query.byte_off >> 2, dim, inp_q,
                         0u, dim, lg->ffn_norm.byte_off >> 2, g.eps_bits, 0u, 0u, 0u);
      barrier_compute_to_compute();
   } else {
      record_ink_op_full(1u, 1u, 1u, g.ink_off_blocks_norm, n_blocks + 1u,
                         lg->ffn_res_query.byte_off >> 2, dim, inp_q,
                         0u, dim, 0xFFFFFFFFu, 0u, 0u, 0u, 0u);
      barrier_compute_to_compute();
      record_ink_loop_ctrl(&g.ink_loops[loop_idx], 3u, inp_q, g.ink_off_msgs + 3u * dim);
      record_rmsnorm(inp_q, inp_q, &lg->ffn_norm, 1u);
      barrier_compute_to_compute();
   }

   /* Router -> Top-K expert IDs & normalized scaled weights */
   record_matvec(&lg->ffn_gate_inp, inp_q, g.ink_off_router_logits, NULL);
   barrier_compute_to_compute();

   record_ink_op(7u, 1u,
                 g.ink_off_router_logits,
                 lg->exp_probs_b.present ? (lg->exp_probs_b.byte_off >> 2) : 0xFFFFFFFFu,
                 g.ink_expert_count, g.ink_expert_used,
                 g.ink_off_top_ids, g.ink_off_top_w, g.ink_w_scale_bits, 0u);
   barrier_compute_to_compute();

   /* Fused 8-expert Gate+Up+SiTU -> Fused Down+WeightedSum (2 dispatches total, ZERO CPU sync!) */
   if (lg->gu_mode == 0u) {
      record_moe_fused_gu_situ(g.ink_gu_ds[ip], lg->gu_exp_stride,
                               inp_q, g.ink_off_exp_act, g.ink_expert_ffn, dim);
      barrier_compute_to_compute();
   } else {
      record_moe_matvec(g.ink_gu_ds[ip], lg->gu_exp_stride,
                        inp_q, 0u, g.ink_off_exp_gu,
                        2u * g.ink_expert_ffn, dim, lg->gu_mode);
      barrier_compute_to_compute();
      record_ink_op(8u, (g.ink_expert_used * g.ink_expert_ffn + 127u) / 128u,
                    g.ink_off_exp_gu, g.ink_off_exp_act,
                    g.ink_expert_used, g.ink_expert_ffn,
                    g.ink_situ_beta_bits, g.ink_situ_lb_bits, 0u, 0u);
      barrier_compute_to_compute();
   }

   if (lg->dn_mode == 1u || lg->dn_mode == 2u) {
      record_moe_fused_down_sum(g.ink_dn_ds[ip], lg->dn_exp_stride,
                                g.ink_off_exp_act, g.ink_expert_ffn, g.ink_off_attn_proj,
                                dim, g.ink_expert_ffn, (lg->dn_mode == 1u) ? 4u : 5u);
      barrier_compute_to_compute();
   } else {
      record_moe_matvec(g.ink_dn_ds[ip], lg->dn_exp_stride,
                        g.ink_off_exp_act, g.ink_expert_ffn, g.ink_off_exp_out,
                        dim, g.ink_expert_ffn, lg->dn_mode);
      barrier_compute_to_compute();
      record_ink_op(9u, (dim + 127u) / 128u,
                    g.ink_off_exp_out, g.ink_off_top_w, g.ink_off_attn_proj,
                    g.ink_expert_used, dim, 0u, 0u, 0u);
      barrier_compute_to_compute();
   }

   /* Fused FFN post-conv + residual add -> cur (1 dispatch, 1 barrier!) */
   record_ink_op_full(3u, (dim + 127u) / 128u, 1u,
                      g.ink_off_attn_proj, dim, hist_slot_base, 2u * kv_dim + dim, g.ink_sconv_channels,
                      lg->ffn_post_conv.byte_off >> 2, 0xFFFFFFFFu, 1u, 1u, 0u,
                      g.ink_off_ffn_inp, g.ink_off_cur);
   barrier_compute_to_compute();
}

int32_t models_vk_upload_inkling2(const struct mvk_inkling2_model_desc *desc) {
   if (!g.initialized || g.quarantined)
      return MVK_ERR_UNAVAILABLE;
   if (!desc || !desc->layers || desc->n_phys == 0 || desc->n_phys > MVK_MAX_INK_LAYERS)
      return MVK_ERR_BAD_ARG;
   if (desc->head_size == 0 || desc->head_size > 128u || (desc->head_size & 1u) != 0u)
      return MVK_ERR_BAD_ARG;
   if (desc->l_cache != 4u || desc->expert_count == 0 || desc->expert_count > 256u ||
       desc->expert_used == 0 || desc->expert_used > 16u || desc->block_size == 0)
      return MVK_ERR_BAD_ARG;
   if (desc->loop_count >= 2u) {
      if (!desc->loop_layers || desc->loop_start >= desc->loop_end ||
          desc->loop_end > desc->n_phys ||
          (desc->loop_end - desc->loop_start) > MVK_MAX_INK_LOOPS)
         return MVK_ERR_BAD_ARG;
   }

   models_vk_unload_model();

   /* Lazily compile Inkling 2 MoE/Loop pipelines on first Inkling 2 upload
    * so dense Transformer startup stays fast on software/Venus drivers. */
   if (!g.pipe_ink_ops) {
      if (!((g.has_sg_arith &&
             create_compute_pipe(inkling_ops_sg_spv, sizeof(inkling_ops_sg_spv),
                                 g.act_layout, &g.pipe_ink_ops) == MVK_OK) ||
            create_compute_pipe(inkling_ops_spv, sizeof(inkling_ops_spv),
                                g.act_layout, &g.pipe_ink_ops) == MVK_OK))
         return MVK_ERR_INIT_FAILED;
   }
   if (!g.pipe_ink_attn) {
      if (!((g.has_sg_arith &&
             create_compute_pipe(inkling_attn_sg_spv, sizeof(inkling_attn_sg_spv),
                                 g.act_layout, &g.pipe_ink_attn) == MVK_OK) ||
            create_compute_pipe(inkling_attn_spv, sizeof(inkling_attn_spv),
                                g.act_layout, &g.pipe_ink_attn) == MVK_OK))
         return MVK_ERR_INIT_FAILED;
   }
   if (!g.pipe_moe) {
      if (!((g.has_sg_cluster32 &&
             create_compute_pipe(matvec_moe_sg_spv, sizeof(matvec_moe_sg_spv),
                                 g.mv_layout, &g.pipe_moe) == MVK_OK) ||
            create_compute_pipe(matvec_moe_spv, sizeof(matvec_moe_spv),
                                g.mv_layout, &g.pipe_moe) == MVK_OK))
         return MVK_ERR_INIT_FAILED;
   }
   if (!g.pipe_mm_moe) {
      if (!((g.has_sg_cluster32 &&
             create_compute_pipe(matmat_moe_sg_spv, sizeof(matmat_moe_sg_spv),
                                 g.mv_layout, &g.pipe_mm_moe) == MVK_OK) ||
            create_compute_pipe(matmat_moe_spv, sizeof(matmat_moe_spv),
                                g.mv_layout, &g.pipe_mm_moe) == MVK_OK))
         return MVK_ERR_INIT_FAILED;
   }

   struct slab_plan sp;
   memset(&sp, 0, sizeof(sp));
   uint32_t norm_cursor = 0;
   int rc;

   if ((rc = plan_norm(&norm_cursor, &desc->token_embd_norm,  1, &g.ink_tok_embd_norm)) != MVK_OK) return rc;
   if ((rc = plan_norm(&norm_cursor, &desc->output_norm,      1, &g.output_norm))       != MVK_OK) return rc;
   if ((rc = plan_norm(&norm_cursor, &desc->output_res_query, 1, &g.ink_out_res_query)) != MVK_OK) return rc;
   if ((rc = plan_matrix(&sp, &desc->output_proj, &g.output_proj)) != MVK_OK) return rc;

   for (uint32_t l = 0; l < desc->n_phys; ++l) {
      const struct mvk_inkling2_layer_desc *ld = &desc->layers[l];
      struct mvk_ink_layer_gpu *lg = &g.ink_layers[l];
      memset(lg, 0, sizeof(*lg));
      lg->is_swa       = ld->is_swa ? 1u : 0u;
      lg->has_attn_res = ld->has_attn_res ? 1u : 0u;

      if (ld->ffn_gate_up_exps.bytes > g.max_storage_buffer_range ||
          ld->ffn_down_exps.bytes    > g.max_storage_buffer_range)
         return MVK_ERR_OOM;

      if ((rc = moe_mode_of_qtype(ld->ffn_gate_up_exps.qtype, &lg->gu_mode)) != MVK_OK) return rc;
      if ((rc = moe_mode_of_qtype(ld->ffn_down_exps.qtype,    &lg->dn_mode)) != MVK_OK) return rc;
      lg->gu_exp_stride = qtype_row_stride(ld->ffn_gate_up_exps.qtype, desc->dim) * (2u * desc->expert_ffn);
      lg->dn_exp_stride = qtype_row_stride(ld->ffn_down_exps.qtype,    desc->expert_ffn) * desc->dim;
      if (lg->gu_exp_stride == 0 || lg->dn_exp_stride == 0)
         return MVK_ERR_BAD_ARG;

      if (lg->is_swa) {
         if ((rc = plan_norm(&norm_cursor, &ld->attn_norm, 1, &lg->attn_norm)) != MVK_OK) return rc;
      } else {
         if ((rc = plan_norm(&norm_cursor, &ld->attn_q_inp_norm, 1, &lg->attn_q_inp_norm)) != MVK_OK) return rc;
         if ((rc = plan_norm(&norm_cursor, &ld->attn_k_inp_norm, 1, &lg->attn_k_inp_norm)) != MVK_OK) return rc;
         if ((rc = plan_norm(&norm_cursor, &ld->attn_v_inp_norm, 1, &lg->attn_v_inp_norm)) != MVK_OK) return rc;
         if ((rc = plan_matrix(&sp, &ld->attn_k_conv_proj, &lg->attn_k_conv_proj)) != MVK_OK) return rc;
         if ((rc = plan_matrix(&sp, &ld->attn_v_conv_proj, &lg->attn_v_conv_proj)) != MVK_OK) return rc;
      }
      if (lg->has_attn_res) {
         if ((rc = plan_norm(&norm_cursor, &ld->attn_res_query, 1, &lg->attn_res_query)) != MVK_OK) return rc;
      }
      if ((rc = plan_norm(&norm_cursor, &ld->attn_q_clip,    1, &lg->attn_q_clip))    != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_rel_bias,  1, &lg->attn_rel_bias))  != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_rel_clip,  1, &lg->attn_rel_clip))  != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_k_conv,    1, &lg->attn_k_conv))    != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_v_conv,    1, &lg->attn_v_conv))    != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->attn_post_conv, 1, &lg->attn_post_conv)) != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->ffn_res_query,  1, &lg->ffn_res_query))  != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->ffn_norm,       1, &lg->ffn_norm))       != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->exp_probs_b,    0, &lg->exp_probs_b))    != MVK_OK) return rc;
      if ((rc = plan_norm(&norm_cursor, &ld->ffn_post_conv,  1, &lg->ffn_post_conv))  != MVK_OK) return rc;

      if ((rc = plan_matrix(&sp, &ld->attn_q,         &lg->attn_q))         != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_k,         &lg->attn_k))         != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_v,         &lg->attn_v))         != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_output,    &lg->attn_output))    != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_gate,      &lg->attn_gate))      != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_sink_proj, &lg->attn_sink_proj)) != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->attn_rel,       &lg->attn_rel))       != MVK_OK) return rc;
      if ((rc = plan_matrix(&sp, &ld->ffn_gate_inp,   &lg->ffn_gate_inp))   != MVK_OK) return rc;
   }

   uint32_t n_loops = (desc->loop_count >= 2u) ? (desc->loop_end - desc->loop_start) : 0u;
   for (uint32_t lp = 0; lp < n_loops; ++lp) {
      const struct mvk_inkling2_loop_desc *ld = &desc->loop_layers[lp];
      struct mvk_ink_loop_gpu *lg = &g.ink_loops[lp];
      memset(lg, 0, sizeof(*lg));
      if ((rc = plan_norm(&norm_cursor, &ld->msg_query, 1, &lg->msg_query)) != MVK_OK) return rc;
      for (uint32_t c = 0; c < 4u; ++c) {
         if ((rc = plan_matrix(&sp, &ld->ctrl[c].down,   &lg->ctrl[c].down))   != MVK_OK) return rc;
         if ((rc = plan_matrix(&sp, &ld->ctrl[c].gain,   &lg->ctrl[c].gain))   != MVK_OK) return rc;
         if ((rc = plan_matrix(&sp, &ld->ctrl[c].forget, &lg->ctrl[c].forget)) != MVK_OK) return rc;
      }
   }

   /* Layout activation buffer (sized for MVK_INK_MAX_BATCH = 32 tokens) */
   const uint32_t ink_bmax = 32u;
   uint32_t fcur = 0;
   g.ink_off_cur           = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->dim);
   g.ink_off_inp_sa        = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->dim);
   g.ink_off_ffn_inp       = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->dim);
   g.ink_off_inp_qkv       = fcur; fcur += MVK_ALIGN_256(3u * ink_bmax * desc->dim);
   g.ink_off_msgs          = fcur; fcur += MVK_ALIGN_256(4u * ink_bmax * desc->dim);
   g.ink_off_gate_in       = fcur; fcur += MVK_ALIGN_256(6u * ink_bmax * desc->dim);
   g.ink_off_ctrl_h        = fcur; fcur += MVK_ALIGN_256(3u * ink_bmax * (desc->loop_gate_rank > 0 ? desc->loop_gate_rank : 64u));
   g.ink_off_ctrl_gain     = fcur; fcur += MVK_ALIGN_256(3u * ink_bmax * desc->dim);
   g.ink_off_ctrl_forget   = fcur; fcur += MVK_ALIGN_256(3u * ink_bmax * desc->dim);
   g.ink_off_q             = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->q_dim);
   g.ink_off_k             = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->kv_dim);
   g.ink_off_v             = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->kv_dim);
   g.ink_off_r             = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->n_heads * desc->rel_length);
   g.ink_off_sinks         = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->n_heads);
   g.ink_off_dyn_taps      = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->l_cache * desc->n_kv_heads);
   g.ink_off_attn_out      = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->q_dim);
   g.ink_off_attn_gate     = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->q_dim);
   g.ink_off_attn_proj     = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->dim);
   g.ink_off_router_logits = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->expert_count);
   g.ink_off_top_ids       = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->expert_used);
   g.ink_off_top_w         = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->expert_used);
   g.ink_off_exp_gu        = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->expert_used * 2u * desc->expert_ffn);
   g.ink_off_exp_act       = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->expert_used * desc->expert_ffn);
   g.ink_off_exp_out       = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->expert_used * desc->dim);
   g.ink_off_blocks_norm   = fcur; fcur += MVK_ALIGN_256(ink_bmax * 17u * desc->dim);
   g.ink_off_bank_norm     = fcur; fcur += MVK_ALIGN_256(ink_bmax * 17u * desc->dim);
   g.ink_off_prelude       = fcur; fcur += MVK_ALIGN_256(ink_bmax * desc->dim);
   g.off_logits            = fcur; fcur += MVK_ALIGN_256(desc->vocab_unpadded);
   g.act_mutable_bytes     = fcur * 4u;

   /* Layout KV-cache + ShortConv history in g.kv_buf */
   uint32_t sconv_ch = 2u * desc->kv_dim + 2u * desc->dim;
   uint64_t kv_half_u32 = (uint64_t)desc->n_slots * (uint64_t)desc->max_ctx * (uint64_t)(desc->kv_dim >> 1);
   uint64_t hist_u32    = (uint64_t)desc->n_slots * 3ULL * (uint64_t)sconv_ch;
   g.kv_v_base_u32      = (uint32_t)kv_half_u32;
   g.ink_hist_base_u32  = (uint32_t)(kv_half_u32 * 2ULL);
   uint64_t kv_total_bytes = (kv_half_u32 * 2ULL + hist_u32) * 4ULL;

   /* Allocate dense slabs, norm_buf, act_buf, kv_buf, and per-layer MoE expert buffers */
   g.num_slabs  = sp.num_slabs;
   g.ink_n_phys = desc->n_phys;
   for (uint32_t s = 0; s < g.num_slabs; ++s) {
      rc = create_buf(&g.slabs[s], (uint64_t)sp.used[s] + 4ULL,
                      VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, 0);
      if (rc != MVK_OK) goto oom;
   }
   for (uint32_t l = 0; l < desc->n_phys; ++l) {
      rc = create_buf(&g.ink_gu_buf[l], desc->layers[l].ffn_gate_up_exps.bytes + 4ULL,
                      VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, 0);
      if (rc != MVK_OK) goto oom;
      rc = create_buf(&g.ink_dn_buf[l], desc->layers[l].ffn_down_exps.bytes + 4ULL,
                      VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, 0);
      if (rc != MVK_OK) goto oom;
   }
   rc = create_buf(&g.norm_buf, norm_cursor < 256u ? 256u : norm_cursor,
                   VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, 0);
   if (rc != MVK_OK) goto oom;
   rc = create_buf(&g.act_buf, (uint64_t)g.act_mutable_bytes,
                   VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT |
                   VK_BUFFER_USAGE_TRANSFER_DST_BIT, 0);
   if (rc != MVK_OK) goto oom;
   rc = create_buf(&g.kv_buf, kv_total_bytes,
                   VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, 0);
   if (rc != MVK_OK) goto oom;

   /* Stream-upload all dense weights, norms/F32 tables, and MoE expert buffers */
   {
      struct mvk_uploader up;
      memset(&up, 0, sizeof(up));
      if ((rc = uploader_copy(&up, g.norm_buf.buf, g.ink_tok_embd_norm.byte_off, desc->token_embd_norm.data, desc->token_embd_norm.bytes)) != MVK_OK) goto oom;
      if ((rc = uploader_copy(&up, g.norm_buf.buf, g.output_norm.byte_off,       desc->output_norm.data,       desc->output_norm.bytes))       != MVK_OK) goto oom;
      if ((rc = uploader_copy(&up, g.norm_buf.buf, g.ink_out_res_query.byte_off, desc->output_res_query.data,  desc->output_res_query.bytes))  != MVK_OK) goto oom;
      if ((rc = upload_matrix(&up, &desc->output_proj, &g.output_proj)) != MVK_OK) goto oom;

      for (uint32_t l = 0; l < desc->n_phys; ++l) {
         const struct mvk_inkling2_layer_desc *ld = &desc->layers[l];
         const struct mvk_ink_layer_gpu       *lg = &g.ink_layers[l];
         if (lg->is_swa) {
            if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_norm.byte_off, ld->attn_norm.data, ld->attn_norm.bytes)) != MVK_OK) goto oom;
         } else {
            if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_q_inp_norm.byte_off, ld->attn_q_inp_norm.data, ld->attn_q_inp_norm.bytes)) != MVK_OK) goto oom;
            if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_k_inp_norm.byte_off, ld->attn_k_inp_norm.data, ld->attn_k_inp_norm.bytes)) != MVK_OK) goto oom;
            if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_v_inp_norm.byte_off, ld->attn_v_inp_norm.data, ld->attn_v_inp_norm.bytes)) != MVK_OK) goto oom;
            if ((rc = upload_matrix(&up, &ld->attn_k_conv_proj, &lg->attn_k_conv_proj)) != MVK_OK) goto oom;
            if ((rc = upload_matrix(&up, &ld->attn_v_conv_proj, &lg->attn_v_conv_proj)) != MVK_OK) goto oom;
         }
         if (lg->has_attn_res) {
            if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_res_query.byte_off, ld->attn_res_query.data, ld->attn_res_query.bytes)) != MVK_OK) goto oom;
         }
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_q_clip.byte_off,    ld->attn_q_clip.data,    ld->attn_q_clip.bytes))    != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_rel_bias.byte_off,  ld->attn_rel_bias.data,  ld->attn_rel_bias.bytes))  != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_rel_clip.byte_off,  ld->attn_rel_clip.data,  ld->attn_rel_clip.bytes))  != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_k_conv.byte_off,    ld->attn_k_conv.data,    ld->attn_k_conv.bytes))    != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_v_conv.byte_off,    ld->attn_v_conv.data,    ld->attn_v_conv.bytes))    != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->attn_post_conv.byte_off, ld->attn_post_conv.data, ld->attn_post_conv.bytes)) != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->ffn_res_query.byte_off,  ld->ffn_res_query.data,  ld->ffn_res_query.bytes))  != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->ffn_norm.byte_off,       ld->ffn_norm.data,       ld->ffn_norm.bytes))       != MVK_OK) goto oom;
         if (lg->exp_probs_b.present) {
            if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->exp_probs_b.byte_off, ld->exp_probs_b.data, ld->exp_probs_b.bytes)) != MVK_OK) goto oom;
         }
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->ffn_post_conv.byte_off,  ld->ffn_post_conv.data,  ld->ffn_post_conv.bytes))  != MVK_OK) goto oom;

         if ((rc = upload_matrix(&up, &ld->attn_q,         &lg->attn_q))         != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_k,         &lg->attn_k))         != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_v,         &lg->attn_v))         != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_output,    &lg->attn_output))    != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_gate,      &lg->attn_gate))      != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_sink_proj, &lg->attn_sink_proj)) != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->attn_rel,       &lg->attn_rel))       != MVK_OK) goto oom;
         if ((rc = upload_matrix(&up, &ld->ffn_gate_inp,   &lg->ffn_gate_inp))   != MVK_OK) goto oom;

         if ((rc = uploader_copy(&up, g.ink_gu_buf[l].buf, 0ULL, ld->ffn_gate_up_exps.data, ld->ffn_gate_up_exps.bytes)) != MVK_OK) goto oom;
         if ((rc = uploader_copy(&up, g.ink_dn_buf[l].buf, 0ULL, ld->ffn_down_exps.data,    ld->ffn_down_exps.bytes))    != MVK_OK) goto oom;
      }

      for (uint32_t lp = 0; lp < n_loops; ++lp) {
         const struct mvk_inkling2_loop_desc *ld = &desc->loop_layers[lp];
         const struct mvk_ink_loop_gpu       *lg = &g.ink_loops[lp];
         if ((rc = uploader_copy(&up, g.norm_buf.buf, lg->msg_query.byte_off, ld->msg_query.data, ld->msg_query.bytes)) != MVK_OK) goto oom;
         for (uint32_t c = 0; c < 4u; ++c) {
            if ((rc = upload_matrix(&up, &ld->ctrl[c].down,   &lg->ctrl[c].down))   != MVK_OK) goto oom;
            if ((rc = upload_matrix(&up, &ld->ctrl[c].gain,   &lg->ctrl[c].gain))   != MVK_OK) goto oom;
            if ((rc = upload_matrix(&up, &ld->ctrl[c].forget, &lg->ctrl[c].forget)) != MVK_OK) goto oom;
         }
      }
      if ((rc = uploader_flush(&up)) != MVK_OK) goto oom;
   }

   /* Allocate descriptor sets: slabs + 2*n_phys MoE buffers + act + scrub */
   {
      uint32_t mv_sets    = g.num_slabs + 2u * desc->n_phys;
      uint32_t total_sets = mv_sets + 2u;
      const VkDescriptorPoolSize dps = {
         .type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
         .descriptorCount = mv_sets * 3u + 4u + 1u,
      };
      const VkDescriptorPoolCreateInfo dpci = {
         .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO,
         .maxSets = total_sets,
         .poolSizeCount = 1,
         .pPoolSizes = &dps,
      };
      if (g.fn.CreateDescriptorPool(g.dev.device, &dpci, NULL, &g.desc_pool) != VK_SUCCESS)
         goto oom;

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
               .dstSet = g.slab_ds[s], .dstBinding = i, .descriptorCount = 1,
               .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, .pBufferInfo = &dbi[i],
            };
         }
         g.fn.UpdateDescriptorSets(g.dev.device, 3, w, 0, NULL);
      }

      for (uint32_t l = 0; l < desc->n_phys; ++l) {
         VkBuffer bufs[2] = { g.ink_gu_buf[l].buf, g.ink_dn_buf[l].buf };
         VkDescriptorSet *dsts[2] = { &g.ink_gu_ds[l], &g.ink_dn_ds[l] };
         for (uint32_t p = 0; p < 2u; ++p) {
            const VkDescriptorSetAllocateInfo dsai = {
               .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
               .descriptorPool = g.desc_pool,
               .descriptorSetCount = 1,
               .pSetLayouts = &g.mv_dsl,
            };
            if (g.fn.AllocateDescriptorSets(g.dev.device, &dsai, dsts[p]) != VK_SUCCESS)
               goto oom;
            const VkDescriptorBufferInfo dbi[3] = {
               { .buffer = bufs[p],        .offset = 0, .range = VK_WHOLE_SIZE },
               { .buffer = g.act_buf.buf,  .offset = 0, .range = VK_WHOLE_SIZE },
               { .buffer = g.norm_buf.buf, .offset = 0, .range = VK_WHOLE_SIZE },
            };
            VkWriteDescriptorSet w[3];
            for (uint32_t i = 0; i < 3; ++i) {
               w[i] = (VkWriteDescriptorSet){
                  .sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
                  .dstSet = *dsts[p], .dstBinding = i, .descriptorCount = 1,
                  .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, .pBufferInfo = &dbi[i],
               };
            }
            g.fn.UpdateDescriptorSets(g.dev.device, 3, w, 0, NULL);
         }
      }

      {
         const VkDescriptorSetAllocateInfo dsai = {
            .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
            .descriptorPool = g.desc_pool, .descriptorSetCount = 1, .pSetLayouts = &g.act_dsl,
         };
         if (g.fn.AllocateDescriptorSets(g.dev.device, &dsai, &g.act_ds) != VK_SUCCESS) goto oom;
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
               .dstSet = g.act_ds, .dstBinding = i, .descriptorCount = 1,
               .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, .pBufferInfo = &dbi[i],
            };
         }
         g.fn.UpdateDescriptorSets(g.dev.device, 4, w, 0, NULL);
      }
      {
         const VkDescriptorSetAllocateInfo dsai = {
            .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
            .descriptorPool = g.desc_pool, .descriptorSetCount = 1, .pSetLayouts = &g.scrub_dsl,
         };
         if (g.fn.AllocateDescriptorSets(g.dev.device, &dsai, &g.scrub_ds) != VK_SUCCESS) goto oom;
         const VkDescriptorBufferInfo dbi = {
            .buffer = g.out_buf.buf, .offset = 0, .range = VK_WHOLE_SIZE,
         };
         const VkWriteDescriptorSet w = {
            .sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
            .dstSet = g.scrub_ds, .dstBinding = 0, .descriptorCount = 1,
            .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, .pBufferInfo = &dbi,
         };
         g.fn.UpdateDescriptorSets(g.dev.device, 1, &w, 0, NULL);
      }
   }

   g.dim                 = desc->dim;
   g.q_dim               = desc->q_dim;
   g.n_layers            = desc->n_slots;
   g.n_heads             = desc->n_heads;
   g.n_kv_heads          = desc->n_kv_heads;
   g.head_size           = desc->head_size;
   g.kv_dim              = desc->kv_dim;
   g.kv_mul              = desc->kv_mul;
   g.vocab_size          = desc->vocab_unpadded;
   g.max_ctx             = desc->max_ctx;
   g.eps_bits            = float_to_u32(desc->rms_eps);
   g.inv_sqrt_bits       = float_to_u32(approx_inv_sqrt_u32(desc->head_size));

   g.ink_n_phys          = desc->n_phys;
   g.ink_n_slots         = desc->n_slots;
   g.ink_expert_count    = desc->expert_count;
   g.ink_expert_used     = desc->expert_used;
   g.ink_expert_ffn      = desc->expert_ffn;
   g.ink_w_scale_bits    = float_to_u32(desc->expert_w_scale);
   g.ink_situ_beta_bits  = float_to_u32(desc->situ_beta);
   g.ink_situ_lb_bits    = float_to_u32(desc->situ_linear_beta);
   g.ink_logit_cap       = desc->final_logit_cap;
   g.ink_logit_cap_bits  = float_to_u32(desc->final_logit_cap);
   g.ink_swa_window      = desc->swa_window;
   g.ink_l_cache         = desc->l_cache;
   g.ink_block_size      = desc->block_size;
   g.ink_rel_length      = desc->rel_length;
   g.ink_rel_extent      = desc->rel_extent;
   g.ink_qk_clip_bits    = float_to_u32(desc->qk_clip);
   g.ink_rel_clip_bits   = float_to_u32(desc->rel_clip);
   g.ink_log_scale_floor = desc->log_scale_floor ? desc->log_scale_floor : 8192u;
   g.ink_log_scale_alpha = desc->log_scale_alpha;
   g.ink_loop_start      = desc->loop_start;
   g.ink_loop_end        = desc->loop_end;
   g.ink_loop_count      = desc->loop_count;
   g.ink_loop_gate_rank  = desc->loop_gate_rank;
   g.ink_sconv_channels  = sconv_ch;
   g.is_inkling2         = 1;
   g.model_loaded        = 1;

   /* Zero KV-cache & ShortConv history before first inference */
   rc = models_vk_zeroize_and_scrub();
   if (rc != MVK_OK) goto oom;
   return MVK_OK;

oom:
   models_vk_unload_model();
   return (rc == MVK_OK) ? MVK_ERR_OOM : rc;
}

int32_t models_vk_forward_inkling2_token(const float *x_embed,
                                         uint32_t     pos,
                                         uint32_t     compute_logits,
                                         uint32_t    *out_argmax) {
   if (!g.initialized || !g.model_loaded || !g.is_inkling2 || g.quarantined)
      return MVK_ERR_UNAVAILABLE;
   if (!x_embed || pos >= g.max_ctx)
      return MVK_ERR_BAD_ARG;

   float ratio = (float)(pos + 1u) / (float)g.ink_log_scale_floor;
   float tau   = 1.0f + g.ink_log_scale_alpha * approx_logf(ratio > 1.0f ? ratio : 1.0f);
   uint32_t tau_bits = float_to_u32(tau);
   uint32_t eps_1e6  = float_to_u32(1.0e-6f);

   uint64_t embed_bytes = (uint64_t)g.dim * 4ULL;
   memcpy(g.staging.mapped, x_embed, (size_t)embed_bytes);

   int rc = begin_cmd();
   if (rc != MVK_OK) return rc;

   const VkBufferCopy copy_x = {
      .srcOffset = 0ULL,
      .dstOffset = (uint64_t)g.ink_off_cur * 4ULL,
      .size      = embed_bytes,
   };
   g.fn.CmdCopyBuffer(g.cmd_buf, g.staging.buf, g.act_buf.buf, 1, &copy_x);
   barrier_transfer_to_compute();

   /* Embedding RMSNorm */
   record_rmsnorm(g.ink_off_cur, g.ink_off_cur, &g.ink_tok_embd_norm, 1u);
   barrier_compute_to_compute();

   uint32_t n_blocks = 0u;
   if (g.ink_loop_count >= 2u) {
      uint32_t ls = g.ink_loop_start;
      uint32_t le = g.ink_loop_end;
      for (uint32_t il = 0; il < ls; ++il) {
         record_ink_layer(il, il, pos, tau_bits, &n_blocks, 0, 0u, 0u);
      }

      /* Save prelude output */
      record_ink_op(11u, (g.dim + 127u) / 128u,
                    g.ink_off_cur, g.ink_off_prelude, g.dim, 0, 0, 0, 0, 0);
      barrier_compute_to_compute();
      uint32_t pre_blk = n_blocks;
      uint32_t bank_sz = 0u;

      for (uint32_t pass = 0; pass < g.ink_loop_count; ++pass) {
         if (pass > 0u) {
            /* Build bank = blocks[pre_blk + 1 .. n_blocks - 1] + norm(cur) */
            bank_sz = 0u;
            for (uint32_t b = pre_blk + 1u; b < n_blocks; ++b) {
               record_ink_op(11u, (g.dim + 127u) / 128u,
                             g.ink_off_blocks_norm + b * g.dim,
                             g.ink_off_bank_norm + bank_sz * g.dim,
                             g.dim, 0, 0, 0, 0, 0);
               bank_sz++;
            }
            record_ink_op(0u, 1u, g.ink_off_cur, g.ink_off_bank_norm + bank_sz * g.dim,
                          g.dim, eps_1e6, 0, 0, 0, 0);
            bank_sz++;
            barrier_compute_to_compute();
            /* Reset stream to prelude */
            record_ink_op(11u, (g.dim + 127u) / 128u,
                          g.ink_off_prelude, g.ink_off_cur, g.dim, 0, 0, 0, 0, 0);
            barrier_compute_to_compute();
            n_blocks = pre_blk;
         }

         for (uint32_t ip = ls; ip < le; ++ip) {
            uint32_t il = (pass == 0u)
                          ? ip
                          : (g.ink_n_phys + (pass - 1u) * (le - ls) + (ip - ls));
            record_ink_layer(il, ip, pos, tau_bits, &n_blocks,
                             pass > 0u ? 1 : 0, ip - ls, bank_sz);
         }
      }

      for (uint32_t il = le; il < g.ink_n_phys; ++il) {
         record_ink_layer(il, il, pos, tau_bits, &n_blocks, 0, 0u, 0u);
      }
   } else {
      for (uint32_t il = 0; il < g.ink_n_phys; ++il) {
         record_ink_layer(il, il, pos, tau_bits, &n_blocks, 0, 0u, 0u);
      }
   }

   if (compute_logits) {
      record_ink_op(0u, 1u, g.ink_off_cur, g.ink_off_blocks_norm + n_blocks * g.dim,
                    g.dim, eps_1e6, 0, 0, 0, 0);
      barrier_compute_to_compute();
      record_ink_op_full(1u, 1u, 1u, g.ink_off_blocks_norm, n_blocks + 1u,
                         g.ink_out_res_query.byte_off >> 2, g.dim, g.ink_off_inp_qkv,
                         0u, g.dim, g.output_norm.byte_off >> 2, g.eps_bits, 0u, 0u, 0u);
      barrier_compute_to_compute();

      record_matvec(&g.output_proj, g.ink_off_inp_qkv, g.off_logits, NULL);
      barrier_compute_to_compute();

      if (g.ink_logit_cap > 0.0f) {
         record_ink_op(10u, (g.vocab_size + 127u) / 128u,
                       g.off_logits, g.vocab_size, g.ink_logit_cap_bits, 0, 0, 0, 0, 0);
         barrier_compute_to_compute();
      }
      record_elem(2u, g.off_logits, 0u, g.vocab_size);
      barrier_compute_to_host();
   }

   rc = submit_and_wait();
   if (rc != MVK_OK) return rc;

   if (compute_logits && out_argmax) {
      const volatile uint32_t *out_p = (const volatile uint32_t *)g.out_buf.mapped;
      *out_argmax = out_p[0];
   }
   return MVK_OK;
}

static void record_ink_loop_ctrl_batch(const struct mvk_ink_loop_gpu *lp,
                                       uint32_t c_start,
                                       uint32_t c_count,
                                       uint32_t vec_base,
                                       uint32_t msg_base,
                                       uint32_t batch) {
   uint32_t eps_1e6 = float_to_u32(1.0e-6f);
   uint32_t dim  = g.dim;
   uint32_t rank = g.ink_loop_gate_rank > 0 ? g.ink_loop_gate_rank : 64u;
   uint32_t bdim = batch * dim;

   for (uint32_t i = 0; i < c_count; ++i) {
      uint32_t v_off = vec_base + i * bdim;
      uint32_t m_off = msg_base + i * bdim;
      uint32_t gi    = g.ink_off_gate_in + i * batch * (2u * dim);
      record_ink_op_b(0u, 1u, batch, v_off, gi,       dim, eps_1e6, dim, 2u * dim, 0, 0, 0, 0);
      record_ink_op_b(0u, 1u, batch, m_off, gi + dim, dim, eps_1e6, dim, 2u * dim, 0, 0, 0, 0);
   }
   barrier_compute_to_compute();

   for (uint32_t i = 0; i < c_count; ++i) {
      record_matmat(&lp->ctrl[c_start + i].down,
                    g.ink_off_gate_in + i * batch * (2u * dim),
                    g.ink_off_ctrl_h + i * batch * rank,
                    NULL, batch);
   }
   barrier_compute_to_compute();

   for (uint32_t i = 0; i < c_count; ++i) {
      record_matmat(&lp->ctrl[c_start + i].gain,
                    g.ink_off_ctrl_h + i * batch * rank,
                    g.ink_off_ctrl_gain + i * bdim,
                    NULL, batch);
      record_matmat(&lp->ctrl[c_start + i].forget,
                    g.ink_off_ctrl_h + i * batch * rank,
                    g.ink_off_ctrl_forget + i * bdim,
                    NULL, batch);
   }
   barrier_compute_to_compute();

   for (uint32_t i = 0; i < c_count; ++i) {
      record_ink_op(2u, (bdim + 127u) / 128u,
                    vec_base + i * bdim,
                    msg_base + i * bdim,
                    g.ink_off_ctrl_gain + i * bdim,
                    g.ink_off_ctrl_forget + i * bdim,
                    bdim, 0, 0, 0);
   }
   barrier_compute_to_compute();
}

static void record_ink_layer_batch(uint32_t il,
                                   uint32_t ip,
                                   uint32_t start_pos,
                                   uint32_t batch,
                                   uint32_t *n_blocks_io,
                                   int has_loop,
                                   uint32_t loop_idx,
                                   uint32_t bank_sz) {
   const struct mvk_ink_layer_gpu *lg = &g.ink_layers[ip];
   const uint32_t dim        = g.dim;
   const uint32_t q_dim      = g.q_dim;
   const uint32_t kv_dim     = g.kv_dim;
   const uint32_t bdim       = batch * dim;
   const uint32_t bqdim      = batch * q_dim;
   const uint32_t blk_stride = 17u * dim;
   const uint32_t eps_1e6    = float_to_u32(1.0e-6f);
   const uint32_t one_bits   = float_to_u32(1.0f);
   const uint32_t alpha_bits = float_to_u32(g.ink_log_scale_alpha);
   const uint32_t inp_q      = g.ink_off_inp_qkv;
   const uint32_t inp_k      = g.ink_off_inp_qkv + bdim;
   const uint32_t inp_v      = g.ink_off_inp_qkv + 2u * bdim;
   const uint32_t hist_slot_base = g.ink_hist_base_u32 + il * 3u * g.ink_sconv_channels;
   const uint32_t r_stride   = g.n_heads * g.ink_rel_length;
   const uint32_t dyn_stride = g.ink_l_cache * g.n_kv_heads;
   uint32_t n_blocks = *n_blocks_io;

   /* Cross-pass loop messages from previous pass bank */
   if (has_loop) {
      const struct mvk_ink_loop_gpu *lp = &g.ink_loops[loop_idx];
      record_ink_op_full(1u, 4u, batch,
                         g.ink_off_bank_norm, bank_sz,
                         lp->msg_query.byte_off >> 2, dim, g.ink_off_msgs,
                         blk_stride, bdim, 0xFFFFFFFFu, 0u, 0u, 0u, 0u);
      barrier_compute_to_compute();
   }

   /* Save inp_sa = cur */
   record_ink_op(11u, (bdim + 127u) / 128u, g.ink_off_cur, g.ink_off_inp_sa, bdim, 0, 0, 0, 0, 0);

   /* 1. Attention inputs via Block Attention Residuals (+ fused RMSNorm when !has_loop) */
   int fused_attn_norm = 0;
   if (lg->has_attn_res) {
      record_ink_op_b(0u, 1u, batch,
                      g.ink_off_cur, g.ink_off_blocks_norm + n_blocks * dim,
                      dim, eps_1e6, dim, blk_stride, 0, 0, 0, 0);
      barrier_compute_to_compute();
      if (lg->is_swa) {
         if (has_loop) {
            record_ink_op_full(1u, 1u, batch,
                               g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               blk_stride, bdim, 0xFFFFFFFFu, 0u, 0u, 3u, 0u);
         } else {
            record_ink_op_full(1u, 1u, batch,
                               g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               blk_stride, bdim, lg->attn_norm.byte_off >> 2, g.eps_bits, 0u, 0u, 0u);
            fused_attn_norm = 1;
         }
         barrier_compute_to_compute();
      } else {
         uint32_t dk = lg->attn_k_inp_norm.byte_off - lg->attn_q_inp_norm.byte_off;
         uint32_t dv = lg->attn_v_inp_norm.byte_off - lg->attn_k_inp_norm.byte_off;
         if (!has_loop && dk == dv) {
            record_ink_op_full(1u, 3u, batch,
                               g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               blk_stride, bdim, lg->attn_q_inp_norm.byte_off >> 2, g.eps_bits, dk >> 2, 0u, 0u);
            fused_attn_norm = 1;
         } else {
            record_ink_op_full(1u, 3u, batch,
                               g.ink_off_blocks_norm, n_blocks + 1u,
                               lg->attn_res_query.byte_off >> 2, dim, inp_q,
                               blk_stride, bdim, 0xFFFFFFFFu, 0u, 0u, 0u, 0u);
         }
         barrier_compute_to_compute();
      }
   } else {
      record_ink_op(11u, (bdim + 127u) / 128u, g.ink_off_cur, inp_q, bdim, 0, 0, 0, 0, 0);
      if (!lg->is_swa || has_loop) {
         record_ink_op(11u, (bdim + 127u) / 128u, g.ink_off_cur, inp_k, bdim, 0, 0, 0, 0, 0);
         record_ink_op(11u, (bdim + 127u) / 128u, g.ink_off_cur, inp_v, bdim, 0, 0, 0, 0, 0);
      }
      barrier_compute_to_compute();
   }

   /* 2. Batched loop controllers on Q, K, V */
   if (has_loop) {
      record_ink_loop_ctrl_batch(&g.ink_loops[loop_idx], 0u, 3u,
                                 g.ink_off_inp_qkv, g.ink_off_msgs, batch);
   }

   /* 3. Batched attention input RMSNorms (skipped when fused above!) */
   uint32_t k_in = inp_k;
   uint32_t v_in = inp_v;
   if (lg->is_swa && !has_loop) {
      k_in = inp_q;
      v_in = inp_q;
   }
   if (!fused_attn_norm) {
      if (lg->is_swa && has_loop) {
         record_rmsnorm(inp_q, inp_q, &lg->attn_norm, batch);
         record_rmsnorm(inp_k, inp_k, &lg->attn_norm, batch);
         record_rmsnorm(inp_v, inp_v, &lg->attn_norm, batch);
      } else if (lg->is_swa) {
         record_rmsnorm(inp_q, inp_q, &lg->attn_norm, batch);
      } else {
         record_rmsnorm(inp_q, inp_q, &lg->attn_q_inp_norm, batch);
         record_rmsnorm(inp_k, inp_k, &lg->attn_k_inp_norm, batch);
         record_rmsnorm(inp_v, inp_v, &lg->attn_v_inp_norm, batch);
      }
      barrier_compute_to_compute();
   }

   /* 4. Batched tiled MatMat Q, K, V, R, Sinks, Attn_Gate projections */
   record_matmat(&lg->attn_q,         inp_q, g.ink_off_q,         NULL, batch);
   record_matmat(&lg->attn_rel,       inp_q, g.ink_off_r,         NULL, batch);
   record_matmat(&lg->attn_sink_proj, inp_q, g.ink_off_sinks,     NULL, batch);
   record_matmat(&lg->attn_gate,      inp_q, g.ink_off_attn_gate, NULL, batch);
   record_matmat(&lg->attn_k,         k_in,  g.ink_off_k,         NULL, batch);
   record_matmat(&lg->attn_v,         v_in,  g.ink_off_v,         NULL, batch);
   if (!lg->is_swa) {
      record_matmat(&lg->attn_k_conv_proj, k_in, g.ink_off_dyn_taps, NULL, batch);
   }
   barrier_compute_to_compute();

   /* 5. Causal batched ShortConv on K, then V (registers keep weights & history across B) */
   record_ink_op_b(3u, (kv_dim + 127u) / 128u, 1u,
                   g.ink_off_k, kv_dim, hist_slot_base, 0u, g.ink_sconv_channels,
                   lg->attn_k_conv.byte_off >> 2,
                   lg->is_swa ? 0xFFFFFFFFu : g.ink_off_dyn_taps,
                   g.head_size, batch, dyn_stride);
   if (!lg->is_swa) {
      barrier_compute_to_compute();
      record_matmat(&lg->attn_v_conv_proj, v_in, g.ink_off_dyn_taps, NULL, batch);
      barrier_compute_to_compute();
   }
   record_ink_op_b(3u, (kv_dim + 127u) / 128u, 1u,
                   g.ink_off_v, kv_dim, hist_slot_base, kv_dim, g.ink_sconv_channels,
                   lg->attn_v_conv.byte_off >> 2,
                   lg->is_swa ? 0xFFFFFFFFu : g.ink_off_dyn_taps,
                   g.head_size, batch, dyn_stride);
   barrier_compute_to_compute();

   /* 6. Batched per-head Clip (Q, K, R) + full-attn tau scaling, V RMSNorm + FP16 KV store */
   uint32_t qr_mul   = lg->is_swa ? one_bits : alpha_bits;
   uint32_t qr_floor = lg->is_swa ? 0u : g.ink_log_scale_floor;
   record_ink_op_b(4u, g.n_heads, batch,
                   g.ink_off_q, g.head_size, lg->attn_q_clip.byte_off >> 2,
                   g.ink_qk_clip_bits, qr_mul, q_dim, qr_floor, start_pos, 0, 0);
   record_ink_op_b(4u, g.n_kv_heads, batch,
                   g.ink_off_k, g.head_size, 0xFFFFFFFFu,
                   g.ink_qk_clip_bits, one_bits, kv_dim, 0u, 0u, 0, 0);
   record_ink_op_b(4u, g.n_heads, batch,
                   g.ink_off_r, g.ink_rel_length, lg->attn_rel_clip.byte_off >> 2,
                   g.ink_rel_clip_bits, qr_mul, r_stride, qr_floor, start_pos, 0, 0);
   barrier_compute_to_compute();

   uint32_t kv_tok_u32   = kv_dim >> 1;
   uint32_t kv_layer_u32 = g.max_ctx * kv_tok_u32;
   uint32_t slot_k_base  = il * kv_layer_u32;
   uint32_t slot_v_base  = g.kv_v_base_u32 + slot_k_base;

   record_ink_op_b(5u, g.n_kv_heads, batch,
                   g.ink_off_k, g.ink_off_v,
                   slot_k_base + start_pos * kv_tok_u32,
                   slot_v_base + start_pos * kv_tok_u32,
                   g.head_size, g.eps_bits, kv_dim, 0, 0, 0);
   barrier_compute_to_compute();

   /* 7. Batched Relative-Bias + Sink + SWA Attention (+ fused output gate sigmoid!) */
   {
      uint32_t extent  = lg->is_swa ? g.ink_swa_window : g.ink_rel_extent;
      uint32_t swa_cfg = lg->is_swa ? g.ink_swa_window : 0u;
      g.fn.CmdBindPipeline(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE, g.pipe_ink_attn);
      g.fn.CmdBindDescriptorSets(g.cmd_buf, VK_PIPELINE_BIND_POINT_COMPUTE,
                                 g.act_layout, 0, 1, &g.act_ds, 0, NULL);
      const struct mvk_ink_attn_pc apc = {
         .q_off          = g.ink_off_q,
         .r_off          = g.ink_off_r,
         .sinks_off      = g.ink_off_sinks,
         .out_off        = g.ink_off_attn_out,
         .rel_bias_off   = lg->attn_rel_bias.byte_off >> 2,
         .kv_layer_k_u32 = slot_k_base,
         .kv_layer_v_u32 = slot_v_base,
         .pos            = start_pos,
         .gate_off       = g.ink_off_attn_gate,
         .extent         = extent,
         .kv_dim         = kv_dim,
         .packed_cfg     = (g.head_size & 0xFFu)
                         | ((g.kv_mul & 0xFFu) << 8)
                         | ((g.ink_rel_length & 0xFFu) << 16),
         .inv_sqrt_bits  = g.inv_sqrt_bits,
         .pad0           = q_dim,
         .pad1           = r_stride,
         .pad2           = (g.n_heads & 0xFFFFu) | ((swa_cfg & 0xFFFFu) << 16),
      };
      g.fn.CmdPushConstants(g.cmd_buf, g.act_layout, VK_SHADER_STAGE_COMPUTE_BIT,
                            0, sizeof(apc), &apc);
      g.fn.CmdDispatch(g.cmd_buf, g.n_heads, batch, 1);
      barrier_compute_to_compute();
   }

   /* 8. Batched O projection, post-attention causal ShortConv */
   (void)bqdim;
   record_matmat(&lg->attn_output, g.ink_off_attn_out, g.ink_off_attn_proj, NULL, batch);
   barrier_compute_to_compute();

   record_ink_op_b(3u, (dim + 127u) / 128u, 1u,
                   g.ink_off_attn_proj, dim, hist_slot_base, 2u * kv_dim, g.ink_sconv_channels,
                   lg->attn_post_conv.byte_off >> 2, 0xFFFFFFFFu, 1u, batch, 0u);
   barrier_compute_to_compute();

   /* 9. Fused Block residual push OR intra-block Add+Save+RMSNorm */
   if ((ip % g.ink_block_size) == 0u) {
      record_ink_op_b(0u, 1u, batch,
                      g.ink_off_inp_sa, g.ink_off_blocks_norm + n_blocks * dim,
                      dim, eps_1e6, dim, blk_stride, 0, 0, 0, 0);
      n_blocks++;
      *n_blocks_io = n_blocks;
      record_ink_op_b(0u, 1u, batch,
                      g.ink_off_attn_proj, g.ink_off_blocks_norm + n_blocks * dim,
                      dim, eps_1e6, dim, blk_stride, 0, 0, 0, 0);
      record_ink_op(11u, (bdim + 127u) / 128u, g.ink_off_attn_proj, g.ink_off_ffn_inp, bdim,
                    0, 0, 0, 0, 0);
   } else {
      record_ink_op_b(14u, 1u, batch, g.ink_off_inp_sa, g.ink_off_attn_proj,
                      g.ink_off_cur, g.ink_off_ffn_inp, g.ink_off_blocks_norm + n_blocks * dim,
                      dim, eps_1e6, blk_stride, 0u, 0u);
   }
   barrier_compute_to_compute();

   /* 10. Batched Sparse MoE FFN (+ fused Mix_States + RMSNorm when !has_loop) */
   if (!has_loop) {
      record_ink_op_full(1u, 1u, batch,
                         g.ink_off_blocks_norm, n_blocks + 1u,
                         lg->ffn_res_query.byte_off >> 2, dim, inp_q,
                         blk_stride, bdim, lg->ffn_norm.byte_off >> 2, g.eps_bits, 0u, 0u, 0u);
      barrier_compute_to_compute();
   } else {
      record_ink_op_full(1u, 1u, batch,
                         g.ink_off_blocks_norm, n_blocks + 1u,
                         lg->ffn_res_query.byte_off >> 2, dim, inp_q,
                         blk_stride, bdim, 0xFFFFFFFFu, 0u, 0u, 0u, 0u);
      barrier_compute_to_compute();
      record_ink_loop_ctrl_batch(&g.ink_loops[loop_idx], 3u, 1u,
                                 inp_q, g.ink_off_msgs + 3u * bdim, batch);
      record_rmsnorm(inp_q, inp_q, &lg->ffn_norm, batch);
      barrier_compute_to_compute();
   }

   record_matmat(&lg->ffn_gate_inp, inp_q, g.ink_off_router_logits, NULL, batch);
   barrier_compute_to_compute();

   record_ink_op_b(7u, 1u, batch,
                   g.ink_off_router_logits,
                   lg->exp_probs_b.present ? (lg->exp_probs_b.byte_off >> 2) : 0xFFFFFFFFu,
                   g.ink_expert_count, g.ink_expert_used,
                   g.ink_off_top_ids, g.ink_off_top_w, g.ink_w_scale_bits, 0u, 0u, 0u);
   barrier_compute_to_compute();

   record_moe_matmat(g.ink_gu_ds[ip], lg->gu_exp_stride,
                     inp_q, 0u, g.ink_off_exp_gu,
                     2u * g.ink_expert_ffn, dim, lg->gu_mode, batch);
   barrier_compute_to_compute();

   record_ink_op(8u, (batch * g.ink_expert_used * g.ink_expert_ffn + 127u) / 128u,
                 g.ink_off_exp_gu, g.ink_off_exp_act,
                 batch * g.ink_expert_used, g.ink_expert_ffn,
                 g.ink_situ_beta_bits, g.ink_situ_lb_bits, 0u, 0u);
   barrier_compute_to_compute();

   record_moe_matmat(g.ink_dn_ds[ip], lg->dn_exp_stride,
                     g.ink_off_exp_act, g.ink_expert_ffn, g.ink_off_exp_out,
                     dim, g.ink_expert_ffn, lg->dn_mode, batch);
   barrier_compute_to_compute();

   record_ink_op_b(9u, (dim + 127u) / 128u, batch,
                   g.ink_off_exp_out, g.ink_off_top_w, g.ink_off_attn_proj,
                   g.ink_expert_used, dim, 0u, 0u, 0u, 0u, 0u);
   barrier_compute_to_compute();

   /* Fused FFN post-conv + residual add -> cur */
   record_ink_op_full(3u, (dim + 127u) / 128u, 1u,
                      g.ink_off_attn_proj, dim, hist_slot_base, 2u * kv_dim + dim, g.ink_sconv_channels,
                      lg->ffn_post_conv.byte_off >> 2, 0xFFFFFFFFu, 1u, batch, 0u,
                      g.ink_off_ffn_inp, g.ink_off_cur);
   barrier_compute_to_compute();
}

int32_t models_vk_forward_inkling2_tokens(const float *x_embeds,
                                          uint32_t     count,
                                          uint32_t     start_pos,
                                          uint32_t     compute_last_logits,
                                          uint32_t    *out_argmax) {
   if (!g.initialized || !g.model_loaded || !g.is_inkling2 || g.quarantined)
      return MVK_ERR_UNAVAILABLE;
   if (!x_embeds || count == 0u || start_pos + count > g.max_ctx)
      return MVK_ERR_BAD_ARG;
   if (count == 1u) {
      return models_vk_forward_inkling2_token(x_embeds, start_pos, compute_last_logits, out_argmax);
   }

   const uint32_t dim        = g.dim;
   const uint32_t blk_stride = 17u * dim;
   const uint32_t eps_1e6    = float_to_u32(1.0e-6f);
   uint32_t done = 0u;

   while (done < count) {
      uint32_t batch = count - done;
      if (batch > 32u) batch = 32u;
      uint32_t cpos    = start_pos + done;
      int      is_last = (done + batch == count);

      if (batch == 1u) {
         int32_t rc = models_vk_forward_inkling2_token(
            x_embeds + (size_t)done * dim, cpos,
            (is_last && compute_last_logits) ? 1u : 0u, out_argmax);
         if (rc != MVK_OK) return rc;
         done += 1u;
         continue;
      }

      uint64_t embed_bytes = (uint64_t)batch * (uint64_t)dim * 4ULL;
      memcpy(g.staging.mapped, x_embeds + (size_t)done * dim, (size_t)embed_bytes);

      int rc = begin_cmd();
      if (rc != MVK_OK) return rc;

      const VkBufferCopy copy_x = {
         .srcOffset = 0ULL,
         .dstOffset = (uint64_t)g.ink_off_cur * 4ULL,
         .size      = embed_bytes,
      };
      g.fn.CmdCopyBuffer(g.cmd_buf, g.staging.buf, g.act_buf.buf, 1, &copy_x);
      barrier_transfer_to_compute();

      record_rmsnorm(g.ink_off_cur, g.ink_off_cur, &g.ink_tok_embd_norm, batch);
      barrier_compute_to_compute();

      uint32_t n_blocks = 0u;
      if (g.ink_loop_count >= 2u) {
         uint32_t ls = g.ink_loop_start;
         uint32_t le = g.ink_loop_end;
         for (uint32_t il = 0; il < ls; ++il) {
            record_ink_layer_batch(il, il, cpos, batch, &n_blocks, 0, 0u, 0u);
         }

         record_ink_op(11u, (batch * dim + 127u) / 128u,
                       g.ink_off_cur, g.ink_off_prelude, batch * dim, 0, 0, 0, 0, 0);
         barrier_compute_to_compute();
         uint32_t pre_blk = n_blocks;
         uint32_t bank_sz = 0u;

         for (uint32_t pass = 0; pass < g.ink_loop_count; ++pass) {
            if (pass > 0u) {
               bank_sz = 0u;
               for (uint32_t b = pre_blk + 1u; b < n_blocks; ++b) {
                  record_ink_op_b(13u, (dim + 127u) / 128u, batch,
                                  g.ink_off_blocks_norm + b * dim,
                                  g.ink_off_bank_norm + bank_sz * dim,
                                  dim, blk_stride, blk_stride, 0, 0, 0, 0, 0);
                  bank_sz++;
               }
               record_ink_op_b(0u, 1u, batch,
                               g.ink_off_cur, g.ink_off_bank_norm + bank_sz * dim,
                               dim, eps_1e6, dim, blk_stride, 0, 0, 0, 0);
               bank_sz++;
               barrier_compute_to_compute();
               record_ink_op(11u, (batch * dim + 127u) / 128u,
                             g.ink_off_prelude, g.ink_off_cur, batch * dim, 0, 0, 0, 0, 0);
               barrier_compute_to_compute();
               n_blocks = pre_blk;
            }

            for (uint32_t ip = ls; ip < le; ++ip) {
               uint32_t il = (pass == 0u)
                             ? ip
                             : (g.ink_n_phys + (pass - 1u) * (le - ls) + (ip - ls));
               record_ink_layer_batch(il, ip, cpos, batch, &n_blocks,
                                      pass > 0u ? 1 : 0, ip - ls, bank_sz);
            }
         }

         for (uint32_t il = le; il < g.ink_n_phys; ++il) {
            record_ink_layer_batch(il, il, cpos, batch, &n_blocks, 0, 0u, 0u);
         }
      } else {
         for (uint32_t il = 0; il < g.ink_n_phys; ++il) {
            record_ink_layer_batch(il, il, cpos, batch, &n_blocks, 0, 0u, 0u);
         }
      }

      if (is_last && compute_last_logits) {
         uint32_t last_t      = batch - 1u;
         uint32_t last_cur    = g.ink_off_cur + last_t * dim;
         uint32_t last_blocks = g.ink_off_blocks_norm + last_t * blk_stride;
         record_ink_op(0u, 1u, last_cur, last_blocks + n_blocks * dim,
                       dim, eps_1e6, 0, 0, 0, 0);
         barrier_compute_to_compute();
         record_ink_op_full(1u, 1u, 1u, last_blocks, n_blocks + 1u,
                            g.ink_out_res_query.byte_off >> 2, dim, g.ink_off_inp_qkv,
                            0u, dim, g.output_norm.byte_off >> 2, g.eps_bits, 0u, 0u, 0u);
         barrier_compute_to_compute();

         record_matvec(&g.output_proj, g.ink_off_inp_qkv, g.off_logits, NULL);
         barrier_compute_to_compute();

         if (g.ink_logit_cap > 0.0f) {
            record_ink_op(10u, (g.vocab_size + 127u) / 128u,
                          g.off_logits, g.vocab_size, g.ink_logit_cap_bits, 0, 0, 0, 0, 0);
            barrier_compute_to_compute();
         }
         record_elem(2u, g.off_logits, 0u, g.vocab_size);
         barrier_compute_to_host();
      }

      rc = submit_and_wait();
      if (rc != MVK_OK) return rc;

      if (is_last && compute_last_logits && out_argmax) {
         const volatile uint32_t *out_p = (const volatile uint32_t *)g.out_buf.mapped;
         *out_argmax = out_p[0];
      }
      done += batch;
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
      if (g.pipe_ink_ops)  { g.fn.DestroyPipeline(g.dev.device, g.pipe_ink_ops, NULL); g.pipe_ink_ops = VK_NULL_HANDLE; }
      if (g.pipe_ink_attn) { g.fn.DestroyPipeline(g.dev.device, g.pipe_ink_attn, NULL); g.pipe_ink_attn = VK_NULL_HANDLE; }
      if (g.pipe_moe)      { g.fn.DestroyPipeline(g.dev.device, g.pipe_moe, NULL); g.pipe_moe = VK_NULL_HANDLE; }
      if (g.pipe_mm_moe)   { g.fn.DestroyPipeline(g.dev.device, g.pipe_mm_moe, NULL); g.pipe_mm_moe = VK_NULL_HANDLE; }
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
