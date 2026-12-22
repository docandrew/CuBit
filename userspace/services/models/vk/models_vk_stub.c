/*
 * CuBit Models Service — Stub Vulkan Compute Backend (AArch64 / CPU-only builds)
 * Copyright (C) 2026 Jon Andrew
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#include "models_vk_compute.h"
#include <string.h>

int32_t models_vk_init(uint64_t render_handle) {
   (void)render_handle;
   return MVK_ERR_UNAVAILABLE;
}

uint32_t models_vk_backend_kind(void) {
   return MVK_BACKEND_NONE;
}

void models_vk_device_name(char *out_buf, uint32_t max_len) {
   if (out_buf && max_len > 0)
      out_buf[0] = '\0';
}

uint64_t models_vk_vram_budget_mib(void) {
   return 0;
}

int32_t models_vk_health(void) {
   return MVK_ERR_UNAVAILABLE;
}

int32_t models_vk_upload_model(const struct mvk_model_desc *desc) {
   (void)desc;
   return MVK_ERR_UNAVAILABLE;
}

void models_vk_unload_model(void) {}

int32_t models_vk_forward_token(const float *x_embed,
                                uint32_t     pos,
                                uint32_t     compute_logits,
                                uint32_t    *out_argmax) {
   (void)x_embed;
   (void)pos;
   (void)compute_logits;
   (void)out_argmax;
   return MVK_ERR_UNAVAILABLE;
}

int32_t models_vk_forward_tokens(const float *x_embeds,
                                 uint32_t     count,
                                 uint32_t     start_pos,
                                 uint32_t     compute_last_logits,
                                 uint32_t    *out_argmax) {
   (void)x_embeds;
   (void)count;
   (void)start_pos;
   (void)compute_last_logits;
   (void)out_argmax;
   return MVK_ERR_UNAVAILABLE;
}

int32_t models_vk_read_logits(float *out_logits, uint32_t vocab_size) {
   (void)out_logits;
   (void)vocab_size;
   return MVK_ERR_UNAVAILABLE;
}

int32_t models_vk_zeroize_and_scrub(void) {
   return MVK_OK;
}

int32_t models_vk_start_worker(void (*entry)(uint64_t), uint64_t arg) {
   (void)entry;
   (void)arg;
   return MVK_ERR_UNAVAILABLE;
}

void models_vk_shutdown(void) {}
