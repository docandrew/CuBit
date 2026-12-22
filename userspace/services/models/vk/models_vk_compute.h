/*
 * CuBit Models Service — Self-Contained Vulkan 1.1 Compute Engine
 * Copyright (C) 2026 Jon Andrew
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * Works uniformly across CuBit's native Mesa 26.2.3 drivers:
 *   - Mesa Venus over VirtIO-GPU (NVIDIA RTX 3090 / Lavapipe in QEMU)
 *   - AMD RADV (radeon-gpu.drv)
 *   - Intel ANV (intel-gpu.drv)
 */
#ifndef MODELS_VK_COMPUTE_H
#define MODELS_VK_COMPUTE_H

#include <stdint.h>
#include "anv/cubit_handles.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Status codes */
#define MVK_OK                    0
#define MVK_ERR_UNAVAILABLE      -1
#define MVK_ERR_INIT_FAILED      -2
#define MVK_ERR_OOM              -3
#define MVK_ERR_UNSUPPORTED_QT   -4
#define MVK_ERR_BAD_ARG          -5
#define MVK_ERR_DEVICE_LOST      -6
#define MVK_ERR_TIMEOUT          -7

/* Quantization type IDs matching Models.GGUF.GGML_Quant_Type */
#define MVK_QT_F32    0u
#define MVK_QT_F16    1u
#define MVK_QT_Q4_0   2u
#define MVK_QT_Q5_0   6u
#define MVK_QT_Q8_0   8u
#define MVK_QT_Q4_K  12u
#define MVK_QT_Q6_K  14u

/* Vendor / backend IDs returned by models_vk_backend_kind */
#define MVK_BACKEND_NONE   0u
#define MVK_BACKEND_ANV    1u
#define MVK_BACKEND_RADV   2u
#define MVK_BACKEND_VENUS  3u

struct mvk_tensor_desc {
   const void *data;
   uint64_t    bytes;
   uint32_t    qtype;
   uint32_t    rows;
   uint32_t    cols;
};

struct mvk_layer_desc {
   struct mvk_tensor_desc attn_norm;
   struct mvk_tensor_desc attn_q;
   struct mvk_tensor_desc attn_k;
   struct mvk_tensor_desc attn_v;
   struct mvk_tensor_desc attn_q_bias; /* data == NULL if absent */
   struct mvk_tensor_desc attn_k_bias;
   struct mvk_tensor_desc attn_v_bias;
   struct mvk_tensor_desc attn_q_norm; /* data == NULL if absent (Qwen3/Gemma3 per-head Q-norm) */
   struct mvk_tensor_desc attn_k_norm; /* data == NULL if absent (Qwen3/Gemma3 per-head K-norm) */
   struct mvk_tensor_desc attn_output;
   struct mvk_tensor_desc ffn_norm;
   struct mvk_tensor_desc ffn_gate;
   struct mvk_tensor_desc ffn_up;
   struct mvk_tensor_desc ffn_down;
};

struct mvk_model_desc {
   uint32_t dim;
   uint32_t q_dim; /* n_heads * head_size (0 => n_heads * head_size) */
   uint32_t n_layers;
   uint32_t n_heads;
   uint32_t n_kv_heads;
   uint32_t head_size;
   uint32_t kv_dim;
   uint32_t kv_mul;
   uint32_t hidden_dim;
   uint32_t vocab_size;
   uint32_t max_ctx;
   float    rms_eps;
   uint32_t use_neox_rope;
   const float *rope_cos; /* max_ctx * (head_size / 2) floats */
   const float *rope_sin; /* max_ctx * (head_size / 2) floats */
   struct mvk_tensor_desc output_norm;
   struct mvk_tensor_desc output_proj;
   const struct mvk_layer_desc *layers; /* n_layers entries */
};

/* Inkling 2 / Inkling 2 Loop (Sparse MoE + ShortConv + Relative Attn + Loop) */
struct mvk_inkling2_ctrl_desc {
   struct mvk_tensor_desc down;
   struct mvk_tensor_desc gain;
   struct mvk_tensor_desc forget;
};

struct mvk_inkling2_loop_desc {
   struct mvk_tensor_desc        msg_query;
   struct mvk_inkling2_ctrl_desc ctrl[4]; /* Q, K, V, FFN */
};

struct mvk_inkling2_layer_desc {
   uint32_t               is_swa;
   uint32_t               has_attn_res;
   struct mvk_tensor_desc attn_norm;        /* SWA only */
   struct mvk_tensor_desc attn_q_inp_norm;  /* Full attn only */
   struct mvk_tensor_desc attn_k_inp_norm;  /* Full attn only */
   struct mvk_tensor_desc attn_v_inp_norm;  /* Full attn only */
   struct mvk_tensor_desc attn_k_conv_proj; /* Full attn only */
   struct mvk_tensor_desc attn_v_conv_proj; /* Full attn only */
   struct mvk_tensor_desc attn_res_query;   /* ip > 0 */
   struct mvk_tensor_desc attn_q;
   struct mvk_tensor_desc attn_k;
   struct mvk_tensor_desc attn_v;
   struct mvk_tensor_desc attn_output;
   struct mvk_tensor_desc attn_gate;
   struct mvk_tensor_desc attn_q_clip;
   struct mvk_tensor_desc attn_sink_proj;
   struct mvk_tensor_desc attn_rel;
   struct mvk_tensor_desc attn_rel_bias;
   struct mvk_tensor_desc attn_rel_clip;
   struct mvk_tensor_desc attn_k_conv;
   struct mvk_tensor_desc attn_v_conv;
   struct mvk_tensor_desc attn_post_conv;
   struct mvk_tensor_desc ffn_res_query;
   struct mvk_tensor_desc ffn_norm;
   struct mvk_tensor_desc ffn_gate_inp;
   struct mvk_tensor_desc exp_probs_b;      /* data == NULL if absent */
   struct mvk_tensor_desc ffn_gate_up_exps; /* [dim, 2*expert_ffn, expert_count] */
   struct mvk_tensor_desc ffn_down_exps;    /* [expert_ffn, dim, expert_count] */
   struct mvk_tensor_desc ffn_post_conv;
};

struct mvk_inkling2_model_desc {
   uint32_t dim;
   uint32_t n_phys;
   uint32_t n_slots;
   uint32_t n_heads;
   uint32_t n_kv_heads;
   uint32_t head_size;
   uint32_t q_dim;
   uint32_t kv_dim;
   uint32_t kv_mul;
   uint32_t vocab_unpadded;
   uint32_t max_ctx;
   uint32_t expert_count;
   uint32_t expert_used;
   uint32_t expert_ffn;
   float    expert_w_scale;
   float    situ_beta;
   float    situ_linear_beta;
   float    final_logit_cap;
   float    rms_eps;
   uint32_t swa_window;
   uint32_t l_cache;
   uint32_t block_size;
   uint32_t rel_length;
   uint32_t rel_extent;
   float    qk_clip;
   float    rel_clip;
   uint32_t log_scale_floor;
   float    log_scale_alpha;
   uint32_t loop_start;
   uint32_t loop_end;
   uint32_t loop_count;
   uint32_t loop_gate_rank;
   struct mvk_tensor_desc token_embd_norm;
   struct mvk_tensor_desc output_norm;
   struct mvk_tensor_desc output_res_query;
   struct mvk_tensor_desc output_proj;      /* rows = vocab_unpadded, cols = dim */
   const struct mvk_inkling2_layer_desc *layers;      /* n_phys entries */
   const struct mvk_inkling2_loop_desc  *loop_layers; /* loop_end - loop_start entries (or NULL) */
};

/*
 * Initialize Vulkan compute engine from CuBit's admitted "render" endpoint.
 * render is the CuBit endpoint capability handle (CuBit.Handles.C_ABI.C_Endpoint).
 */
int32_t models_vk_init(cubit_endpoint render);

/* Query active device name (NUL-terminated) and backend kind. */
uint32_t models_vk_backend_kind(void);
void     models_vk_device_name(char *out_buf, uint32_t max_len);
uint64_t models_vk_vram_budget_mib(void);

/* Check device health (returns MVK_OK or MVK_ERR_DEVICE_LOST). */
int32_t models_vk_health(void);

/* Upload a compiled GGUF model's weights into <= 32 MiB DEVICE_LOCAL slabs. */
int32_t models_vk_upload_model(const struct mvk_model_desc *desc);

/* Upload a compiled Inkling 2 / Inkling 2 Loop MoE model to Vulkan GPU. */
int32_t models_vk_upload_inkling2(const struct mvk_inkling2_model_desc *desc);

/* Execute a single token forward pass on GPU for an uploaded Inkling 2 model. */
int32_t models_vk_forward_inkling2_token(const float *x_embed,
                                         uint32_t     pos,
                                         uint32_t     compute_logits,
                                         uint32_t    *out_argmax);

/* Batched multi-token prompt prefill for an uploaded Inkling 2 / Loop-MoE model.
 * Uses tiled MatMat for dense projections and expert-centric batched MoE MatMat
 * (streams each active expert's weights once across all matched tokens in a batch). */
int32_t models_vk_forward_inkling2_tokens(const float *x_embeds,
                                          uint32_t     count,
                                          uint32_t     start_pos,
                                          uint32_t     compute_last_logits,
                                          uint32_t    *out_argmax);

/* Free uploaded model buffers (keeps Vulkan device/pipelines alive). */
void models_vk_unload_model(void);

/*
 * Execute a single token forward pass on GPU.
 *   x_embed:        CPU-dequantized Token_Embd[token] (dim floats)
 *   pos:            sequence position (0 .. max_ctx - 1)
 *   compute_logits: 0 for prefill non-final tokens, 1 to run LM head + argmax
 *   out_argmax:     receives argmax token ID when compute_logits != 0
 */
int32_t models_vk_forward_token(const float *x_embed,
                                uint32_t     pos,
                                uint32_t     compute_logits,
                                uint32_t    *out_argmax);

/*
 * Batched multi-token prompt prefill using tiled shared-memory MatMat GEMM
 * shaders (loads each weight matrix ONCE per 32 tokens instead of per token).
 *   x_embeds:            count * dim contiguous floats
 *   count:               number of tokens (1 .. max_ctx - start_pos)
 *   start_pos:           starting sequence position
 *   compute_last_logits: 1 to run LM head + argmax on the final token
 */
int32_t models_vk_forward_tokens(const float *x_embeds,
                                 uint32_t     count,
                                 uint32_t     start_pos,
                                 uint32_t     compute_last_logits,
                                 uint32_t    *out_argmax);

/*
 * Copy the last computed logits vector (vocab_size floats) back to CPU.
 * Used for constrained enum scoring (Score_Token_Choices).
 */
int32_t models_vk_read_logits(float *out_logits, uint32_t vocab_size);

/*
 * Exclusive GPU Shielding scrub & zeroization:
 *   1. Dispatches lds_scrub.comp (256 workgroups x 32 KiB shared SRAM sweep)
 *   2. vkCmdFillBuffer(..., 0) across mutable activations, full KV-cache, staging
 *   3. Submits, waits for fence + vkQueueWaitIdle
 *   4. Host-zeroizes mapped staging memory
 */
int32_t models_vk_zeroize_and_scrub(void);

/* Spawn a worker thread with musl libc TLS initialized (required for Mesa calls). */
int32_t models_vk_start_worker(void (*entry)(uint64_t), uint64_t arg);

/* Tear down Vulkan compute engine cleanly. */
void models_vk_shutdown(void);

#ifdef __cplusplus
}
#endif

#endif /* MODELS_VK_COMPUTE_H */
