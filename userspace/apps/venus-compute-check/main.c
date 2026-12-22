/*
 * CuBit Mesa Venus Vulkan Compute Smoke Test (venus-compute-check.app).
 *
 * Exercises the full native stack:
 *   procmgr -> devmgr render broker -> virtio-gpu.drv (VirtIO-GPU 3D/blob/hostmem)
 *   -> Mesa Venus (vn_renderer_cubit.c) -> host virglrenderer -> host Vulkan ICD
 * Runs a real SPIR-V compute shader over 1024 float elements and verifies every
 * output value on readback.
 */
#include <math.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <vulkan/vulkan.h>

#include "service-device.h"
#include "vec_add_spv.h"

extern void venus_log(const char *msg, int len);

static void
vlog(const char *fmt, ...)
{
   char buf[512];
   va_list ap;
   va_start(ap, fmt);
   int n = vsnprintf(buf, sizeof(buf), fmt, ap);
   va_end(ap);
   if (n > 0) {
      if (n >= (int)sizeof(buf))
         n = (int)sizeof(buf) - 1;
      venus_log(buf, n);
   }
}

#define printf vlog

#define ELEM_COUNT 1024u
#define BUF_BYTES  (ELEM_COUNT * sizeof(float))

#define LOAD_INST(name) PFN_vk##name pfn_##name = (PFN_vk##name)dev.instance_proc(dev.instance, "vk" #name)
#define LOAD_DEV(name)  PFN_vk##name pfn_##name = (PFN_vk##name)pfn_GetDeviceProcAddr(dev.device, "vk" #name)

static int
find_memory_type(const VkPhysicalDeviceMemoryProperties *mp,
                 uint32_t type_bits,
                 VkMemoryPropertyFlags req)
{
   for (uint32_t i = 0; i < mp->memoryTypeCount; i++) {
      if ((type_bits & (1u << i)) &&
          (mp->memoryTypes[i].propertyFlags & req) == req)
         return (int)i;
   }
   return -1;
}

int
venus_compute_run(cubit_endpoint render)
{
   setvbuf(stdout, NULL, _IONBF, 0);
   setvbuf(stderr, NULL, _IONBF, 0);

   printf("venus-compute: starting\n");

   if (!cubit_endpoint_present(render)) {
      printf("venus-compute: FAIL render endpoint absent\n");
      return 1;
   }

   struct cubit_mesa_service *svc = NULL;
   VkResult res = cubit_mesa_service_start(render, &svc);
   if (res != VK_SUCCESS || !svc) {
      printf("venus-compute: FAIL cubit_mesa_service_start=%d\n", (int)res);
      if (svc)
         (void)cubit_mesa_service_close(svc);
      return 1;
   }

   struct cubit_mesa_service_device dev;
   if (!cubit_mesa_service_device(svc, &dev)) {
      printf("venus-compute: FAIL cubit_mesa_service_device\n");
      (void)cubit_mesa_service_close(svc);
      return 1;
   }

   LOAD_INST(GetPhysicalDeviceProperties);
   LOAD_INST(GetPhysicalDeviceMemoryProperties);
   LOAD_INST(GetDeviceProcAddr);
   if (!pfn_GetPhysicalDeviceProperties || !pfn_GetPhysicalDeviceMemoryProperties ||
       !pfn_GetDeviceProcAddr) {
      printf("venus-compute: FAIL missing instance entrypoints\n");
      (void)cubit_mesa_service_close(svc);
      return 1;
   }

   VkPhysicalDeviceProperties props;
   memset(&props, 0, sizeof(props));
   pfn_GetPhysicalDeviceProperties(dev.physical, &props);
   printf("venus-compute: device=\"%s\" vendor=0x%04x device=0x%04x api=%u.%u.%u queue_family=%u\n",
          props.deviceName, props.vendorID, props.deviceID,
          VK_VERSION_MAJOR(props.apiVersion),
          VK_VERSION_MINOR(props.apiVersion),
          VK_VERSION_PATCH(props.apiVersion),
          dev.family);

   VkPhysicalDeviceMemoryProperties mem_props;
   memset(&mem_props, 0, sizeof(mem_props));
   pfn_GetPhysicalDeviceMemoryProperties(dev.physical, &mem_props);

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
   LOAD_DEV(BeginCommandBuffer);
   LOAD_DEV(EndCommandBuffer);
   LOAD_DEV(CmdBindPipeline);
   LOAD_DEV(CmdBindDescriptorSets);
   LOAD_DEV(CmdDispatch);
   LOAD_DEV(CmdPipelineBarrier);
   LOAD_DEV(CreateFence);
   LOAD_DEV(DestroyFence);
   LOAD_DEV(QueueSubmit);
   LOAD_DEV(WaitForFences);

   VkBuffer bufs[3] = {VK_NULL_HANDLE, VK_NULL_HANDLE, VK_NULL_HANDLE};
   VkDeviceMemory mems[3] = {VK_NULL_HANDLE, VK_NULL_HANDLE, VK_NULL_HANDLE};
   float *ptrs[3] = {NULL, NULL, NULL};

   for (int i = 0; i < 3; i++) {
      const VkBufferCreateInfo bci = {
         .sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO,
         .size = BUF_BYTES,
         .usage = VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
         .sharingMode = VK_SHARING_MODE_EXCLUSIVE,
      };
      res = pfn_CreateBuffer(dev.device, &bci, NULL, &bufs[i]);
      if (res != VK_SUCCESS) {
         printf("venus-compute: FAIL CreateBuffer[%d]=%d\n", i, (int)res);
         return 1;
      }
      VkMemoryRequirements req;
      pfn_GetBufferMemoryRequirements(dev.device, bufs[i], &req);
      int mt = find_memory_type(&mem_props, req.memoryTypeBits,
                                VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                                VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
      if (mt < 0)
         mt = find_memory_type(&mem_props, req.memoryTypeBits,
                               VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT);
      if (mt < 0) {
         printf("venus-compute: FAIL no host-visible memory type\n");
         return 1;
      }
      const VkMemoryAllocateInfo mai = {
         .sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
         .allocationSize = req.size < 4096 ? 4096 : req.size,
         .memoryTypeIndex = (uint32_t)mt,
      };
      res = pfn_AllocateMemory(dev.device, &mai, NULL, &mems[i]);
      if (res != VK_SUCCESS) {
         printf("venus-compute: FAIL AllocateMemory[%d]=%d\n", i, (int)res);
         return 1;
      }
      res = pfn_BindBufferMemory(dev.device, bufs[i], mems[i], 0);
      if (res != VK_SUCCESS) {
         printf("venus-compute: FAIL BindBufferMemory[%d]=%d\n", i, (int)res);
         return 1;
      }
      void *mapped = NULL;
      res = pfn_MapMemory(dev.device, mems[i], 0, BUF_BYTES, 0, &mapped);
      if (res != VK_SUCCESS || !mapped) {
         printf("venus-compute: FAIL MapMemory[%d]=%d\n", i, (int)res);
         return 1;
      }
      ptrs[i] = (float *)mapped;
   }

   for (uint32_t i = 0; i < ELEM_COUNT; i++) {
      ptrs[0][i] = (float)i * 0.5f + 1.0f;
      ptrs[1][i] = (float)(ELEM_COUNT - 1u - i) * 0.25f;
      ptrs[2][i] = -999.0f;
   }

   const VkShaderModuleCreateInfo smci = {
      .sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
      .codeSize = sizeof(vec_add_spv),
      .pCode = vec_add_spv,
   };
   VkShaderModule shader = VK_NULL_HANDLE;
   res = pfn_CreateShaderModule(dev.device, &smci, NULL, &shader);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL CreateShaderModule=%d\n", (int)res);
      return 1;
   }

   VkDescriptorSetLayoutBinding bindings[3];
   for (uint32_t i = 0; i < 3; i++) {
      bindings[i] = (VkDescriptorSetLayoutBinding){
         .binding = i,
         .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
         .descriptorCount = 1,
         .stageFlags = VK_SHADER_STAGE_COMPUTE_BIT,
      };
   }
   const VkDescriptorSetLayoutCreateInfo dslci = {
      .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
      .bindingCount = 3,
      .pBindings = bindings,
   };
   VkDescriptorSetLayout dsl = VK_NULL_HANDLE;
   res = pfn_CreateDescriptorSetLayout(dev.device, &dslci, NULL, &dsl);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL CreateDescriptorSetLayout=%d\n", (int)res);
      return 1;
   }

   const VkPipelineLayoutCreateInfo plci = {
      .sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
      .setLayoutCount = 1,
      .pSetLayouts = &dsl,
   };
   VkPipelineLayout pipe_layout = VK_NULL_HANDLE;
   res = pfn_CreatePipelineLayout(dev.device, &plci, NULL, &pipe_layout);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL CreatePipelineLayout=%d\n", (int)res);
      return 1;
   }

   const VkComputePipelineCreateInfo cpci = {
      .sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO,
      .stage = {
         .sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
         .stage = VK_SHADER_STAGE_COMPUTE_BIT,
         .module = shader,
         .pName = "main",
      },
      .layout = pipe_layout,
   };
   VkPipeline pipeline = VK_NULL_HANDLE;
   res = pfn_CreateComputePipelines(dev.device, VK_NULL_HANDLE, 1, &cpci, NULL, &pipeline);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL CreateComputePipelines=%d\n", (int)res);
      return 1;
   }

   const VkDescriptorPoolSize pool_size = {
      .type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
      .descriptorCount = 3,
   };
   const VkDescriptorPoolCreateInfo dpci = {
      .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO,
      .maxSets = 1,
      .poolSizeCount = 1,
      .pPoolSizes = &pool_size,
   };
   VkDescriptorPool dpool = VK_NULL_HANDLE;
   res = pfn_CreateDescriptorPool(dev.device, &dpci, NULL, &dpool);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL CreateDescriptorPool=%d\n", (int)res);
      return 1;
   }

   const VkDescriptorSetAllocateInfo dsai = {
      .sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
      .descriptorPool = dpool,
      .descriptorSetCount = 1,
      .pSetLayouts = &dsl,
   };
   VkDescriptorSet dset = VK_NULL_HANDLE;
   res = pfn_AllocateDescriptorSets(dev.device, &dsai, &dset);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL AllocateDescriptorSets=%d\n", (int)res);
      return 1;
   }

   VkDescriptorBufferInfo dbis[3];
   VkWriteDescriptorSet writes[3];
   for (uint32_t i = 0; i < 3; i++) {
      dbis[i] = (VkDescriptorBufferInfo){
         .buffer = bufs[i], .offset = 0, .range = BUF_BYTES,
      };
      writes[i] = (VkWriteDescriptorSet){
         .sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
         .dstSet = dset,
         .dstBinding = i,
         .descriptorCount = 1,
         .descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,
         .pBufferInfo = &dbis[i],
      };
   }
   pfn_UpdateDescriptorSets(dev.device, 3, writes, 0, NULL);

   const VkCommandPoolCreateInfo cmdpci = {
      .sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO,
      .queueFamilyIndex = dev.family,
   };
   VkCommandPool cmd_pool = VK_NULL_HANDLE;
   res = pfn_CreateCommandPool(dev.device, &cmdpci, NULL, &cmd_pool);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL CreateCommandPool=%d\n", (int)res);
      return 1;
   }

   const VkCommandBufferAllocateInfo cbai = {
      .sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO,
      .commandPool = cmd_pool,
      .level = VK_COMMAND_BUFFER_LEVEL_PRIMARY,
      .commandBufferCount = 1,
   };
   VkCommandBuffer cmd = VK_NULL_HANDLE;
   res = pfn_AllocateCommandBuffers(dev.device, &cbai, &cmd);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL AllocateCommandBuffers=%d\n", (int)res);
      return 1;
   }

   const VkCommandBufferBeginInfo cbbi = {
      .sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO,
      .flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT,
   };
   pfn_BeginCommandBuffer(cmd, &cbbi);
   pfn_CmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, pipeline);
   pfn_CmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, pipe_layout, 0, 1, &dset, 0, NULL);
   pfn_CmdDispatch(cmd, ELEM_COUNT / 64u, 1, 1);

   const VkMemoryBarrier mem_barrier = {
      .sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER,
      .srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT,
      .dstAccessMask = VK_ACCESS_HOST_READ_BIT,
   };
   pfn_CmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                          VK_PIPELINE_STAGE_HOST_BIT, 0,
                          1, &mem_barrier, 0, NULL, 0, NULL);
   res = pfn_EndCommandBuffer(cmd);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL EndCommandBuffer=%d\n", (int)res);
      return 1;
   }

   const VkFenceCreateInfo fci = { .sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO };
   VkFence fence = VK_NULL_HANDLE;
   res = pfn_CreateFence(dev.device, &fci, NULL, &fence);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL CreateFence=%d\n", (int)res);
      return 1;
   }

   const VkSubmitInfo si = {
      .sType = VK_STRUCTURE_TYPE_SUBMIT_INFO,
      .commandBufferCount = 1,
      .pCommandBuffers = &cmd,
   };
   printf("venus-compute: submitting compute dispatch (1024 floats)\n");
   res = pfn_QueueSubmit(dev.queue, 1, &si, fence);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL QueueSubmit=%d\n", (int)res);
      return 1;
   }

   res = pfn_WaitForFences(dev.device, 1, &fence, VK_TRUE, 5000000000ull);
   if (res != VK_SUCCESS) {
      printf("venus-compute: FAIL WaitForFences=%d\n", (int)res);
      return 1;
   }

   uint32_t mismatches = 0;
   for (uint32_t i = 0; i < ELEM_COUNT; i++) {
      const float expected = ptrs[0][i] * 2.0f + ptrs[1][i];
      const float got = ptrs[2][i];
      const float diff = got > expected ? (got - expected) : (expected - got);
      if (diff > 1e-4f || isnan(got)) {
         if (mismatches < 5)
            printf("venus-compute: MISMATCH idx=%u got=%f expected=%f\n", i, (double)got, (double)expected);
         mismatches++;
      }
   }

   pfn_DestroyFence(dev.device, fence, NULL);
   pfn_DestroyCommandPool(dev.device, cmd_pool, NULL);
   pfn_DestroyDescriptorPool(dev.device, dpool, NULL);
   pfn_DestroyPipeline(dev.device, pipeline, NULL);
   pfn_DestroyPipelineLayout(dev.device, pipe_layout, NULL);
   pfn_DestroyDescriptorSetLayout(dev.device, dsl, NULL);
   pfn_DestroyShaderModule(dev.device, shader, NULL);
   for (int i = 0; i < 3; i++) {
      pfn_UnmapMemory(dev.device, mems[i]);
      pfn_DestroyBuffer(dev.device, bufs[i], NULL);
      pfn_FreeMemory(dev.device, mems[i], NULL);
   }
   (void)cubit_mesa_service_close(svc);

   if (mismatches != 0) {
      printf("venus-compute: FAIL mismatches=%u\n", mismatches);
      return 1;
   }

   printf("venus-compute: PASS (1024/1024 verified, c[0]=%.2f c[1023]=%.2f)\n",
          (double)(1.0f * 2.0f + 1023.0f * 0.25f),
          (double)((1023.0f * 0.5f + 1.0f) * 2.0f + 0.0f));
   return 0;
}
