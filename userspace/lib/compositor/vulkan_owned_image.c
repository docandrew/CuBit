#include "vulkan_owned_image.h"
#include <stdbool.h>

/* Matches Mesa src/vulkan/util/vk_internal_exts.h (VK_STRUCTURE_TYPE_WSI_IMAGE_CREATE_INFO_MESA). */
struct cubit_wsi_image_create_info {
    VkStructureType sType;
    const void *pNext;
    bool scanout;
    bool blit_src;
};
#define CUBIT_VK_STYPE_WSI_IMAGE_CREATE_INFO_MESA ((VkStructureType)1000001002)

static uint32_t discard(struct cubit_vulkan_owned_image *s)
{
    if(s->image)s->destroy(s->device,s->image,NULL);
    if(s->memory)s->free_memory(s->device,s->memory,NULL);
    s->image=VK_NULL_HANDLE;s->memory=VK_NULL_HANDLE;s->stage=3;
    return 1;
}
uint32_t cubit_vulkan_owned_image_prepare(void *context,uint64_t *bytes,uint32_t *types)
{
    if(!bytes||!types)return 1;
    *bytes=0;*types=0;
    struct cubit_vulkan_owned_image *s=context;
    if(!s||s->stage||s->image||s->memory)return 2;
    if(!s->physical||!s->device||!s->instance||!s->instance_proc||!s->proc||
       !s->width||s->width>65535||!s->height||s->height>65535)return 1;
    const VkImageUsageFlags sampled=VK_IMAGE_USAGE_SAMPLED_BIT|VK_IMAGE_USAGE_TRANSFER_DST_BIT;
    const VkImageUsageFlags target=VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT|VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
    if((s->format!=VK_FORMAT_R8_UNORM&&s->format!=VK_FORMAT_B8G8R8A8_UNORM)||
       (s->usage!=sampled&&s->usage!=target)||
       (s->format==VK_FORMAT_R8_UNORM&&s->usage!=sampled))return 1;
    PFN_vkGetPhysicalDeviceImageFormatProperties format_properties=(PFN_vkGetPhysicalDeviceImageFormatProperties)
        s->instance_proc(s->instance,"vkGetPhysicalDeviceImageFormatProperties");
    PFN_vkCreateImage create=(PFN_vkCreateImage)s->proc(s->device,"vkCreateImage");
    PFN_vkGetImageMemoryRequirements2 requirements=(PFN_vkGetImageMemoryRequirements2)
        s->proc(s->device,"vkGetImageMemoryRequirements2");
    s->destroy=(PFN_vkDestroyImage)s->proc(s->device,"vkDestroyImage");
    s->free_memory=(PFN_vkFreeMemory)s->proc(s->device,"vkFreeMemory");
    s->allocate=(PFN_vkAllocateMemory)s->proc(s->device,"vkAllocateMemory");
    s->bind=(PFN_vkBindImageMemory)s->proc(s->device,"vkBindImageMemory");
    if(!format_properties||!create||!requirements||!s->destroy||!s->free_memory||!s->allocate||!s->bind)return 1;
    const int is_scanout = (s->scanout_slot >= 1 && s->scanout_slot <= 3);
    if(is_scanout && (s->usage != target || s->format != VK_FORMAT_B8G8R8A8_UNORM ||
       s->scanout_pitch < s->width * 4 || (s->scanout_secret_lo == 0 && s->scanout_secret_hi == 0)))return 1;
    /* Use 2D optimal tiling (ADDR_SW_64KB_R_X on GFX10.3 RADV). For zero-copy
     * VRAM scanout slots, tag with WSI_IMAGE_CREATE_INFO_MESA(.scanout=true)
     * so RADV enables unaligned Display DCC (INDEP_64B+128B, MAX_64B) compatible
     * with both DCN 3.1.5 HUBP and GFX10.3 compute DCC image stores. For large
     * sampled RGBA textures (>512x512, e.g. 4K wallpaper), add COLOR_ATTACHMENT
     * so RADV enables hardware DCC compression on upload and sampling. */
    const VkImageTiling tiling = VK_IMAGE_TILING_OPTIMAL;
    VkImageUsageFlags create_usage = s->usage;
    s->storage_ready = 0;
    s->scanout_dcc = 0;
    VkImageFormatProperties limits={0};
    /* On Display-DCC scanout targets, keep STORAGE_BIT off so rendering goes
     * through the dedicated Graphics CB hardware DCC compressor (full 8x8 block
     * compression with zero layout transitions and zero TCC image-store RMW). */
    if(!is_scanout && s->usage == target && s->format == VK_FORMAT_B8G8R8A8_UNORM &&
       format_properties(s->physical,s->format,VK_IMAGE_TYPE_2D,tiling,
                         s->usage | VK_IMAGE_USAGE_STORAGE_BIT,0,&limits)==VK_SUCCESS &&
       s->width<=limits.maxExtent.width && s->height<=limits.maxExtent.height &&
       limits.maxExtent.depth>=1 && limits.maxMipLevels && limits.maxArrayLayers &&
       (limits.sampleCounts&VK_SAMPLE_COUNT_1_BIT)){
        create_usage = s->usage | VK_IMAGE_USAGE_STORAGE_BIT;
        s->storage_ready = 1;
    } else if(s->usage == sampled && s->format == VK_FORMAT_B8G8R8A8_UNORM &&
       (uint64_t)s->width * s->height > UINT64_C(512)*512 &&
       format_properties(s->physical,s->format,VK_IMAGE_TYPE_2D,tiling,
                         s->usage | VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT,0,&limits)==VK_SUCCESS &&
       s->width<=limits.maxExtent.width && s->height<=limits.maxExtent.height &&
       limits.maxExtent.depth>=1 && limits.maxMipLevels && limits.maxArrayLayers &&
       (limits.sampleCounts&VK_SAMPLE_COUNT_1_BIT)){
        create_usage = s->usage | VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT;
    } else if(format_properties(s->physical,s->format,VK_IMAGE_TYPE_2D,tiling,s->usage,0,&limits)!=VK_SUCCESS||
       s->width>limits.maxExtent.width||s->height>limits.maxExtent.height||limits.maxExtent.depth<1||
       !limits.maxMipLevels||!limits.maxArrayLayers||!(limits.sampleCounts&VK_SAMPLE_COUNT_1_BIT))return 1;
    const struct cubit_wsi_image_create_info wsi_info={
        .sType=CUBIT_VK_STYPE_WSI_IMAGE_CREATE_INFO_MESA,
        .pNext=NULL,
        .scanout=true,
        .blit_src=false};
    const VkImageCreateInfo info={.sType=VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO,
        .pNext=is_scanout ? (const void *)&wsi_info : NULL,
        .imageType=VK_IMAGE_TYPE_2D,
        .format=s->format,.extent={s->width,s->height,1},.mipLevels=1,.arrayLayers=1,
        .samples=VK_SAMPLE_COUNT_1_BIT,.tiling=tiling,.usage=create_usage,
        .sharingMode=VK_SHARING_MODE_EXCLUSIVE,.initialLayout=VK_IMAGE_LAYOUT_UNDEFINED};
    VkImage image=VK_NULL_HANDLE;
    VkResult result=create(s->device,&info,NULL,&image);
    if(result!=VK_SUCCESS){s->stage=3;return 1;}
    s->image=image;
    if(!image){s->stage=4;return 2;}
    const VkImageMemoryRequirementsInfo2 query={.sType=VK_STRUCTURE_TYPE_IMAGE_MEMORY_REQUIREMENTS_INFO_2,.image=image};
    VkMemoryDedicatedRequirements dedicated={.sType=VK_STRUCTURE_TYPE_MEMORY_DEDICATED_REQUIREMENTS};
    VkMemoryRequirements2 out={.sType=VK_STRUCTURE_TYPE_MEMORY_REQUIREMENTS_2,.pNext=&dedicated};
    requirements(s->device,&query,&out);
    s->requirements=out.memoryRequirements;
    if(!s->requirements.size||!s->requirements.alignment||!s->requirements.memoryTypeBits){s->stage=4;return 2;}
    if(is_scanout){
        const uint64_t align_w = ((uint64_t)s->width + 127u) & ~UINT64_C(127);
        const uint64_t align_h = ((uint64_t)s->height + 127u) & ~UINT64_C(127);
        const uint64_t surf_sz = align_w * align_h * 4u;
        const uint64_t meta_w  = ((uint64_t)s->width + 511u) & ~UINT64_C(511);
        const uint64_t meta_h  = ((uint64_t)s->height + 511u) & ~UINT64_C(511);
        const uint64_t meta_sz = (meta_w / 512u) * (meta_h / 512u) * 4096u;
        if(s->requirements.size == surf_sz + meta_sz &&
           surf_sz <= UINT64_C(32)*1024*1024 && meta_sz <= UINT64_C(256)*1024){
            s->scanout_dcc = 1;
        } else if(s->requirements.size > UINT64_C(32)*1024*1024){
            return discard(s);
        }
    }
    s->stage=1;*bytes=s->requirements.size;*types=s->requirements.memoryTypeBits;return 0;
}
uint32_t cubit_vulkan_owned_image_bind(void *context,uint64_t charged,uint32_t type)
{
    struct cubit_vulkan_owned_image *s=context;
    if(!s||s->stage!=1)return 2;
    if(charged!=s->requirements.size||type>=32||!(s->requirements.memoryTypeBits&(UINT32_C(1)<<type)))
        return discard(s);
    /* Dedicated backing handles mandatory-dedicated images too. Atlas policy
     * belongs above this boundary; this is not a per-glyph allocation policy. */
    const VkMemoryDedicatedAllocateInfo dedicated={.sType=VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO,.image=s->image};
    VkImportMemoryHostPointerInfoEXT scanout_import={0};
    const void *next=&dedicated;
    if(s->scanout_slot>=1 && s->scanout_slot<=3){
        s->scanout_desc=(struct cubit_scanout_import_desc){
            .magic=CUBIT_SCANOUT_IMPORT_MAGIC,
            .slot=(uint64_t)(s->scanout_slot-1),
            .secret_lo=s->scanout_secret_lo,
            .secret_hi=s->scanout_secret_hi ^ (s->scanout_dcc ? UINT64_C(3) : UINT64_C(1)),
            .pitch=s->scanout_pitch};
        scanout_import=(VkImportMemoryHostPointerInfoEXT){
            .sType=VK_STRUCTURE_TYPE_IMPORT_MEMORY_HOST_POINTER_INFO_EXT,
            .pNext=&dedicated,
            .handleType=VK_EXTERNAL_MEMORY_HANDLE_TYPE_HOST_ALLOCATION_BIT_EXT,
            .pHostPointer=&s->scanout_desc};
        next=&scanout_import;
    }
    const VkMemoryAllocateInfo info={.sType=VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,.pNext=next,
        .allocationSize=charged,.memoryTypeIndex=type};
    VkDeviceMemory memory=VK_NULL_HANDLE;
    VkResult result=s->allocate(s->device,&info,NULL,&memory);
    if(result!=VK_SUCCESS)return discard(s);
    s->memory=memory;
    if(!memory){s->stage=4;return 2;}
    result=s->bind(s->device,s->image,memory,0);
    if(result!=VK_SUCCESS){s->stage=4;return 2;}
    s->stage=2;return 0;
}
uint32_t cubit_vulkan_owned_image_release(void *context)
{
    struct cubit_vulkan_owned_image *s=context;
    if(!s||(s->stage!=1&&s->stage!=2)||!s->destroy||!s->free_memory)return 2;
    (void)discard(s);return 0;
}
