/*
 * CuBit native RADV winsys header (Granite Ridge / Raphael GFX10.3).
 * Bridges upstream Mesa 26.2.3 RADV (ACO) directly onto CuBit's capability-
 * based render IPC (0x0A20..0x0A32) and CuBit.GPU_Queues — zero Linux DRM.
 */
#ifndef RADV_CUBIT_WINSYS_H
#define RADV_CUBIT_WINSYS_H

#include <stdbool.h>
#include <stdint.h>
#include <vulkan/vulkan.h>
#include "cubit_handles.h"

struct radv_instance;
struct radv_physical_device;
struct radeon_winsys;
struct radeon_info;
struct vk_device;
struct vk_physical_device;
struct vk_sync_type;

struct radv_cubit_provider {
   cubit_endpoint endpoint;
   uint16_t vendor_id;
   uint16_t device_id;
   uint8_t revision;
};

/* Install an authenticated CuBit Radeon endpoint into a RADV VkInstance. */
VkResult radv_cubit_install_discovery(struct radv_instance *instance,
                                      const struct radv_cubit_provider *provider);

/* Enumerate the installed CuBit Radeon physical device(s). */
VkResult radv_cubit_enumerate_physical_devices(struct radv_instance *instance);

/* Populate radeon_info for Granite Ridge (1002:13C0) / Raphael (1002:164E)
 * from CuBit 0x0A20 device query + upstream ac_fill_* helpers. */
VkResult radv_cubit_query_info(const struct radv_cubit_provider *provider,
                               struct radeon_info *info,
                               const struct vk_sync_type ***sync_types_out);

/* Create a native CuBit radeon_winsys bound to pdev's render session. */
VkResult radv_cubit_winsys_create(struct radv_physical_device *pdev,
                                  struct radeon_winsys **out_ws);

/* Query active session health (0x0A2F). */
VkResult radv_cubit_check_status(struct vk_device *device);

#endif /* RADV_CUBIT_WINSYS_H */
