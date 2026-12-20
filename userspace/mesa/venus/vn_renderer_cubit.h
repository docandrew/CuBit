/*
 * CuBit native Venus renderer backend header.
 */
#ifndef VN_RENDERER_CUBIT_H
#define VN_RENDERER_CUBIT_H

#include "cubit_handles.h"
#include <vulkan/vulkan.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Install the authorized CuBit render endpoint before vn_CreateInstance(). */
void vn_cubit_install_provider(cubit_endpoint endpoint);

/* Check whether the active CuBit Venus render session is still live. */
VkResult vn_cubit_check_status(void);

#ifdef __cplusplus
}
#endif

#endif /* VN_RENDERER_CUBIT_H */
