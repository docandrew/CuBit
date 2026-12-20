#include "service-device.h"
#include "device-bootstrap.h"
#include "launch-session.h"
#include "anv_entrypoints.h"
#ifdef CUBIT_MESA_HAS_RADV
#include "radv_entrypoints.h"
#include "radv_instance.h"
#include "radv_cubit_winsys.h"
#endif
#ifdef CUBIT_MESA_HAS_VENUS
#include "vn_entrypoints.h"
#include "vn_renderer_cubit.h"
#endif

struct cubit_mesa_service {
   struct cubit_mesa_launch_session launch;
   struct anv_memory_budget budget;
   struct cubit_mesa_device owned;
   VkInstance instance;
   VkPhysicalDevice physical;
   PFN_vkGetInstanceProcAddr get_proc;
   bool is_radv;
   bool is_venus;
   bool ready, closing, lost;
};
/* One owner/GPU per process prevents accidentally splitting per-GPU accounting.
 * General multi-GPU bootstrap requires an authenticated per-device inventory. */
static struct cubit_mesa_service service;

VkResult cubit_mesa_service_start(cubit_endpoint endpoint, struct cubit_mesa_service **out)
{
   if (!out || *out || !cubit_mesa_launch_start(&service.launch, endpoint))
      return VK_ERROR_INITIALIZATION_FAILED;
   *out = &service; /* Caller observes retained ownership on every later failure. */
   enum cubit_gpu_memory_contract policy;
   if (!cubit_gpu_query_memory(cubit_gpu_native_query_call,
                              &service.launch.endpoint, &policy) ||
       policy != CUBIT_GPU_MEMORY_OWNED_WB_COHERENT)
      return VK_ERROR_INITIALIZATION_FAILED;

   /* Inspect vendor ID from 0x0A20/0 to select Intel ANV vs AMD RADV. */
   struct cubit_gpu_query_message id_req = {0}, id_rep = {0};
   id_req.label = 0x0A20u;
   id_req.length = 4u;
   id_req.words[0] = 1u;
   id_req.words[1] = 0u;
   uint16_t vendor_id = 0x8086u;
   uint16_t device_id = 0u;
   uint8_t revision = 0u;
   if (cubit_gpu_native_query_call(&service.launch.endpoint, &id_req, &id_rep) &&
       id_rep.words[0] == 0u) {
      vendor_id = (uint16_t)(id_rep.words[2] & 0xFFFFu);
      device_id = (uint16_t)((id_rep.words[2] >> 16) & 0xFFFFu);
      revision = (uint8_t)((id_rep.words[2] >> 32) & 0xFFu);
   }

   const VkApplicationInfo app = {
      .sType=VK_STRUCTURE_TYPE_APPLICATION_INFO, .apiVersion=VK_API_VERSION_1_1,
   };
   const VkInstanceCreateInfo info = {
      .sType=VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO, .pApplicationInfo=&app,
   };
   VkInstance handle = VK_NULL_HANDLE;
   VkResult result = VK_ERROR_INITIALIZATION_FAILED;

#ifdef CUBIT_MESA_HAS_RADV
   if (vendor_id == 0x1002u) {
      service.is_radv = true;
      service.is_venus = false;
      service.get_proc = radv_GetInstanceProcAddr;
      result = radv_CreateInstance(&info, NULL, &handle);
      if (result != VK_SUCCESS)
         return result;
      if (!handle)
         return VK_ERROR_INITIALIZATION_FAILED;
      service.instance = handle;
      VK_FROM_HANDLE(radv_instance, radv_inst, service.instance);
      const struct radv_cubit_provider radv_prov = {
         .endpoint = service.launch.endpoint.endpoint,
         .vendor_id = vendor_id,
         .device_id = device_id,
         .revision = revision,
      };
      result = radv_cubit_install_discovery(radv_inst, &radv_prov);
      if (result != VK_SUCCESS)
         return result;
      PFN_vkEnumeratePhysicalDevices enumerate = (PFN_vkEnumeratePhysicalDevices)
         radv_GetInstanceProcAddr(service.instance, "vkEnumeratePhysicalDevices");
      if (!enumerate)
         return VK_ERROR_INITIALIZATION_FAILED;
      uint32_t count = 0;
      result = enumerate(service.instance, &count, NULL);
      if (result != VK_SUCCESS || count != 1)
         return result == VK_SUCCESS ? VK_ERROR_INITIALIZATION_FAILED : result;
      result = enumerate(service.instance, &count, &service.physical);
      if (result != VK_SUCCESS || count != 1 || !service.physical)
         return result == VK_SUCCESS ? VK_ERROR_INITIALIZATION_FAILED : result;
      result = cubit_mesa_device_create(service.instance, service.physical,
         radv_GetInstanceProcAddr, 0, VK_QUEUE_GRAPHICS_BIT, &service.owned);
      service.ready = result == VK_SUCCESS;
      return result;
   }
#endif

#ifdef CUBIT_MESA_HAS_VENUS
   if (vendor_id == 0x1AF4u) {
      service.is_radv = false;
      service.is_venus = true;
      service.get_proc = vn_GetInstanceProcAddr;
      vn_cubit_install_provider(service.launch.endpoint.endpoint);
      result = vn_CreateInstance(&info, NULL, &handle);
      if (result != VK_SUCCESS)
         return result;
      if (!handle)
         return VK_ERROR_INITIALIZATION_FAILED;
      service.instance = handle;
      PFN_vkEnumeratePhysicalDevices enumerate = (PFN_vkEnumeratePhysicalDevices)
         vn_GetInstanceProcAddr(service.instance, "vkEnumeratePhysicalDevices");
      if (!enumerate)
         return VK_ERROR_INITIALIZATION_FAILED;
      uint32_t count = 0;
      result = enumerate(service.instance, &count, NULL);
      if (result != VK_SUCCESS || count == 0)
         return result == VK_SUCCESS ? VK_ERROR_INITIALIZATION_FAILED : result;
      count = 1;
      result = enumerate(service.instance, &count, &service.physical);
      if ((result != VK_SUCCESS && result != VK_INCOMPLETE) || count != 1 || !service.physical)
         return result == VK_SUCCESS ? VK_ERROR_INITIALIZATION_FAILED : result;
      result = cubit_mesa_device_create(service.instance, service.physical,
         vn_GetInstanceProcAddr, 0, VK_QUEUE_COMPUTE_BIT, &service.owned);
      service.ready = result == VK_SUCCESS;
      return result;
   }
#endif

   service.is_radv = false;
   service.is_venus = false;
   service.get_proc = anv_GetInstanceProcAddr;
   result = anv_CreateInstance(&info, NULL, &handle);
   if (result != VK_SUCCESS)
      return result;
   if (!handle)
      return VK_ERROR_INITIALIZATION_FAILED;
   service.instance = handle;
   ANV_FROM_HANDLE(anv_instance, instance, service.instance);
   const struct anv_cubit_provider provider =
      cubit_mesa_launch_provider(&service.launch, &service.budget);
   result = anv_cubit_install_discovery(instance, &provider, 1);
   if (result != VK_SUCCESS)
      return result;
   PFN_vkEnumeratePhysicalDevices enumerate = (PFN_vkEnumeratePhysicalDevices)
      anv_GetInstanceProcAddr(service.instance, "vkEnumeratePhysicalDevices");
   if (!enumerate)
      return VK_ERROR_INITIALIZATION_FAILED;
   uint32_t count = 0;
   result = enumerate(service.instance, &count, NULL);
   if (result != VK_SUCCESS || count != 1)
      return result == VK_SUCCESS ? VK_ERROR_INITIALIZATION_FAILED : result;
   result = enumerate(service.instance, &count, &service.physical);
   if (result != VK_SUCCESS || count != 1 || !service.physical)
      return result == VK_SUCCESS ? VK_ERROR_INITIALIZATION_FAILED : result;
   result = cubit_mesa_device_create(service.instance, service.physical,
      anv_GetInstanceProcAddr, 0, VK_QUEUE_GRAPHICS_BIT, &service.owned);
   service.ready = result == VK_SUCCESS;
   return result;
}

VkBool32 cubit_mesa_service_device(struct cubit_mesa_service *owner,
                                  struct cubit_mesa_service_device *out)
{
   if (!out)
      return VK_FALSE;
   *out = (struct cubit_mesa_service_device){0};
   if (owner != &service || !service.ready || service.closing || service.lost)
      return VK_FALSE;
   *out = (struct cubit_mesa_service_device){
      service.instance, service.physical, service.owned.device,
      service.owned.queue, service.owned.family, service.get_proc,
   };
   return VK_TRUE;
}

VkResult cubit_mesa_service_status(struct cubit_mesa_service *owner)
{
   if (owner != &service || !service.ready || service.closing)
      return VK_ERROR_INITIALIZATION_FAILED;
   if (service.lost)
      return VK_ERROR_DEVICE_LOST;
#ifdef CUBIT_MESA_HAS_RADV
   if (service.is_radv) {
      if (radv_cubit_check_status((struct vk_device *)service.owned.device) == VK_SUCCESS)
         return VK_SUCCESS;
      service.lost = true;
      return VK_ERROR_DEVICE_LOST;
   }
#endif
#ifdef CUBIT_MESA_HAS_VENUS
   if (service.is_venus) {
      if (vn_cubit_check_status() == VK_SUCCESS)
         return VK_SUCCESS;
      service.lost = true;
      return VK_ERROR_DEVICE_LOST;
   }
#endif
   ANV_FROM_HANDLE(anv_device, device, service.owned.device);
   if (anv_cubit_check_status(&device->vk) == VK_SUCCESS)
      return VK_SUCCESS;
   service.lost = true;
   return VK_ERROR_DEVICE_LOST;
}

enum cubit_mesa_service_retirement
cubit_mesa_service_close(struct cubit_mesa_service *owner)
{
   if (owner != &service || !service.launch.started)
      return CUBIT_MESA_SERVICE_UNSAFE;
   if (!service.closing) {
      service.closing = true;
      service.ready = false;
      cubit_mesa_device_destroy_retired(&service.owned);
      if (service.instance) {
#ifdef CUBIT_MESA_HAS_VENUS
         if (service.is_venus)
            vn_DestroyInstance(service.instance, NULL);
         else
#endif
#ifdef CUBIT_MESA_HAS_RADV
         if (service.is_radv)
            radv_DestroyInstance(service.instance, NULL);
         else
#endif
            anv_DestroyInstance(service.instance, NULL);
         service.instance = VK_NULL_HANDLE;
      }
      service.physical = VK_NULL_HANDLE;
   }
   switch (cubit_mesa_launch_finish(&service.launch)) {
   case CUBIT_MESA_RETIRED: return CUBIT_MESA_SERVICE_RETIRED;
   case CUBIT_MESA_RETIRE_PENDING: return CUBIT_MESA_SERVICE_PENDING;
   default: return CUBIT_MESA_SERVICE_UNSAFE;
   }
}
