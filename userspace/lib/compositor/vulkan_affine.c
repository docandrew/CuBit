#include "vulkan_submission.h"
#include "vulkan_pipeline_diagnostic.h"
#include "vulkan_affine.h"
#include "vulkan-affine-shaders.h"
#include <stddef.h>
#include <string.h>
struct push_data { uint32_t u0[2], v0[2], ud[2], vd[2]; int32_t steps[4]; float tint[4]; uint32_t mask, padding[3], region[4]; };
struct blit_push_data { uint32_t dst_x, dst_y, dst_w, dst_h; int32_t u0, v0; uint32_t ud, vd, reg_x, reg_y, reg_w, reg_h; };
_Static_assert(sizeof(struct blit_push_data)==48,"compute blit push ABI");
static struct { VkDevice device; VkDescriptorPool pool; VkImageView views[3]; } compute_target_cache;
_Static_assert(sizeof(struct push_data)==96,"push ABI");
_Static_assert(offsetof(struct push_data,mask)==64,"push mask ABI");
_Static_assert(offsetof(struct push_data,padding)==68,"preview logical extent ABI");
_Static_assert(offsetof(struct push_data,region)==80,"push region ABI");
_Static_assert(sizeof(struct cubit_vulkan_preview)==16,"preview placement ABI");
_Static_assert(sizeof(struct cubit_mesa_affine)==56,"Ada affine ABI");
_Static_assert(sizeof(struct cubit_vulkan_coefficients)==64,"Ada coefficient ABI");
void cubit_vulkan_affine_destroy(struct cubit_vulkan_affine_engine *e)
{
    if(!e)return;
    if(compute_target_cache.device==e->device && compute_target_cache.pool==e->target_pool)
        memset(&compute_target_cache,0,sizeof compute_target_cache);
    if(cubit_vulkan_submission_register_fill)
        cubit_vulkan_submission_register_fill(e->device,VK_NULL_HANDLE,VK_NULL_HANDLE,VK_NULL_HANDLE,NULL,NULL,NULL,NULL,NULL);
    if(e->compute_pipeline)e->destroy_pipeline(e->device,e->compute_pipeline,NULL);
    if(e->compute_layout)e->destroy_layout(e->device,e->compute_layout,NULL);
    if(e->target_pool&&e->destroy_pool)e->destroy_pool(e->device,e->target_pool,NULL);
    if(e->target_descriptors)e->destroy_descriptors(e->device,e->target_descriptors,NULL);
    if(e->fill_pipeline)e->destroy_pipeline(e->device,e->fill_pipeline,NULL);
    if(e->fill_layout)e->destroy_layout(e->device,e->fill_layout,NULL);
    for(unsigned i=0;i<3;i++) {
        if(e->copy11_pipeline[i]) e->destroy_pipeline(e->device,e->copy11_pipeline[i],NULL);
        if(e->fast_pipeline[i]) e->destroy_pipeline(e->device,e->fast_pipeline[i],NULL);
        if(e->pipeline[i]) e->destroy_pipeline(e->device,e->pipeline[i],NULL);
    }
    if(e->sampler)e->destroy_sampler(e->device,e->sampler,NULL);
    if(e->layout)e->destroy_layout(e->device,e->layout,NULL);
    if(e->descriptors)e->destroy_descriptors(e->device,e->descriptors,NULL);
    memset(e,0,sizeof *e);
}
VkResult cubit_vulkan_affine_create(struct cubit_vulkan_affine_engine *e,
    VkDevice device,PFN_vkGetDeviceProcAddr proc,VkRenderPass pass)
{
    if(!e){pipeline_failure(100,0,VK_ERROR_INITIALIZATION_FAILED);return VK_ERROR_INITIALIZATION_FAILED;}
    *e=(struct cubit_vulkan_affine_engine){.device=device};
    if(!device || !proc || !pass){pipeline_failure(100,0,VK_ERROR_INITIALIZATION_FAILED);return VK_ERROR_INITIALIZATION_FAILED;}
#define LOAD(index,field,name) e->field=(PFN_vk##name)proc(device,"vk" #name); if(!e->field){pipeline_failure(110,index,VK_ERROR_INITIALIZATION_FAILED);return VK_ERROR_INITIALIZATION_FAILED;}
    LOAD(1,destroy_descriptors,DestroyDescriptorSetLayout); LOAD(2,destroy_layout,DestroyPipelineLayout);
    LOAD(3,destroy_pipeline,DestroyPipeline); LOAD(4,destroy_sampler,DestroySampler);
    LOAD(5,bind_pipeline,CmdBindPipeline); LOAD(6,bind_descriptors,CmdBindDescriptorSets);
    LOAD(7,viewport,CmdSetViewport); LOAD(8,scissor,CmdSetScissor); LOAD(9,constants,CmdPushConstants); LOAD(10,draw,CmdDraw);
#undef LOAD
#define LOAD(index,name) PFN_vk##name name=(PFN_vk##name)proc(device,"vk" #name); if(!name){pipeline_failure(110,index,VK_ERROR_INITIALIZATION_FAILED);return VK_ERROR_INITIALIZATION_FAILED;}
    LOAD(11,CreateDescriptorSetLayout); LOAD(12,CreatePipelineLayout); LOAD(13,CreateSampler);
    LOAD(14,CreateShaderModule); LOAD(15,DestroyShaderModule); LOAD(16,CreateGraphicsPipelines);
#undef LOAD
    VkResult result; VkShaderModule vertex=VK_NULL_HANDLE,fragment=VK_NULL_HANDLE,fast_fragment=VK_NULL_HANDLE,copy11_fragment=VK_NULL_HANDLE,fill_fragment=VK_NULL_HANDLE;
#define TRY(stage,index,expr) do { result=(expr); if(result!=VK_SUCCESS){pipeline_failure(stage,index,result);goto done;} } while(0)
    const VkDescriptorSetLayoutBinding binding={.binding=0,.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,
        .descriptorCount=1,.stageFlags=VK_SHADER_STAGE_FRAGMENT_BIT|VK_SHADER_STAGE_COMPUTE_BIT};
    const VkDescriptorSetLayoutCreateInfo descriptor_info={.sType=VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
        .bindingCount=1,.pBindings=&binding};
    TRY(101,0,CreateDescriptorSetLayout(device,&descriptor_info,NULL,&e->descriptors));
    const VkPushConstantRange range={VK_SHADER_STAGE_VERTEX_BIT|VK_SHADER_STAGE_FRAGMENT_BIT,0,sizeof(struct push_data)};
    const VkPipelineLayoutCreateInfo layout_info={.sType=VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
        .setLayoutCount=1,.pSetLayouts=&e->descriptors,.pushConstantRangeCount=1,.pPushConstantRanges=&range};
    TRY(102,0,CreatePipelineLayout(device,&layout_info,NULL,&e->layout));
    const VkSamplerCreateInfo sampler_info={.sType=VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO,
        .magFilter=VK_FILTER_NEAREST,.minFilter=VK_FILTER_NEAREST,.mipmapMode=VK_SAMPLER_MIPMAP_MODE_NEAREST,
        .addressModeU=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE,.addressModeV=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE,
        .addressModeW=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE,.minLod=0,.maxLod=0};
    TRY(103,0,CreateSampler(device,&sampler_info,NULL,&e->sampler));
    const VkShaderModuleCreateInfo vi={.sType=VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
        .codeSize=sizeof(vulkan_affine_vertex),.pCode=vulkan_affine_vertex};
    const VkShaderModuleCreateInfo fi={.sType=VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
        .codeSize=sizeof(vulkan_affine_fragment),.pCode=vulkan_affine_fragment};
    const VkShaderModuleCreateInfo ffi={.sType=VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
        .codeSize=sizeof(vulkan_affine_fast_fragment),.pCode=vulkan_affine_fast_fragment};
    const VkShaderModuleCreateInfo c11i={.sType=VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
        .codeSize=sizeof(vulkan_affine_copy11_fragment),.pCode=vulkan_affine_copy11_fragment};
    const VkShaderModuleCreateInfo sfi={.sType=VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
        .codeSize=sizeof(vulkan_affine_fill_fragment),.pCode=vulkan_affine_fill_fragment};
    TRY(104,0,CreateShaderModule(device,&vi,NULL,&vertex)); TRY(105,0,CreateShaderModule(device,&fi,NULL,&fragment));
    TRY(105,1,CreateShaderModule(device,&ffi,NULL,&fast_fragment));
    TRY(105,3,CreateShaderModule(device,&c11i,NULL,&copy11_fragment));
    TRY(105,2,CreateShaderModule(device,&sfi,NULL,&fill_fragment));
    const VkPipelineShaderStageCreateInfo stages[2]={
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_VERTEX_BIT,.module=vertex,.pName="main"},
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_FRAGMENT_BIT,.module=fragment,.pName="main"}};
    const VkPipelineShaderStageCreateInfo fast_stages[2]={
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_VERTEX_BIT,.module=vertex,.pName="main"},
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_FRAGMENT_BIT,.module=fast_fragment,.pName="main"}};
    const VkPipelineShaderStageCreateInfo copy11_stages[2]={
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_VERTEX_BIT,.module=vertex,.pName="main"},
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_FRAGMENT_BIT,.module=copy11_fragment,.pName="main"}};
    const VkPipelineVertexInputStateCreateInfo input={.sType=VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO};
    const VkPipelineInputAssemblyStateCreateInfo assembly={.sType=VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO,
        .topology=VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST};
    const VkPipelineViewportStateCreateInfo view={.sType=VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO,.viewportCount=1,.scissorCount=1};
    const VkPipelineRasterizationStateCreateInfo raster={.sType=VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO,
        .polygonMode=VK_POLYGON_MODE_FILL,.cullMode=VK_CULL_MODE_NONE,.frontFace=VK_FRONT_FACE_COUNTER_CLOCKWISE,.lineWidth=1};
    const VkPipelineMultisampleStateCreateInfo samples={.sType=VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO,.rasterizationSamples=VK_SAMPLE_COUNT_1_BIT};
    const VkDynamicState dynamic_states[]={VK_DYNAMIC_STATE_VIEWPORT,VK_DYNAMIC_STATE_SCISSOR};
    const VkPipelineDynamicStateCreateInfo dynamic={.sType=VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO,.dynamicStateCount=2,.pDynamicStates=dynamic_states};
    for(unsigned over=0;over<3;over++) {
        const VkPipelineColorBlendAttachmentState attachment={.blendEnable=over!=0,
            .srcColorBlendFactor=over==2?VK_BLEND_FACTOR_SRC_ALPHA:VK_BLEND_FACTOR_ONE,.dstColorBlendFactor=VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA,.colorBlendOp=VK_BLEND_OP_ADD,
            .srcAlphaBlendFactor=VK_BLEND_FACTOR_ONE,.dstAlphaBlendFactor=VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA,.alphaBlendOp=VK_BLEND_OP_ADD,
            .colorWriteMask=VK_COLOR_COMPONENT_R_BIT|VK_COLOR_COMPONENT_G_BIT|VK_COLOR_COMPONENT_B_BIT|VK_COLOR_COMPONENT_A_BIT};
        const VkPipelineColorBlendStateCreateInfo blend={.sType=VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO,.attachmentCount=1,.pAttachments=&attachment};
        const VkGraphicsPipelineCreateInfo graphics={.sType=VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO,.stageCount=2,.pStages=stages,
            .pVertexInputState=&input,.pInputAssemblyState=&assembly,.pViewportState=&view,.pRasterizationState=&raster,.pMultisampleState=&samples,
            .pColorBlendState=&blend,.pDynamicState=&dynamic,.layout=e->layout,.renderPass=pass,.subpass=0};
        TRY(106,over,CreateGraphicsPipelines(device,VK_NULL_HANDLE,1,&graphics,NULL,&e->pipeline[over]));
        const VkGraphicsPipelineCreateInfo fast_graphics={.sType=VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO,.stageCount=2,.pStages=fast_stages,
            .pVertexInputState=&input,.pInputAssemblyState=&assembly,.pViewportState=&view,.pRasterizationState=&raster,.pMultisampleState=&samples,
            .pColorBlendState=&blend,.pDynamicState=&dynamic,.layout=e->layout,.renderPass=pass,.subpass=0};
        TRY(106,over+3,CreateGraphicsPipelines(device,VK_NULL_HANDLE,1,&fast_graphics,NULL,&e->fast_pipeline[over]));
        const VkGraphicsPipelineCreateInfo copy11_graphics={.sType=VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO,.stageCount=2,.pStages=copy11_stages,
            .pVertexInputState=&input,.pInputAssemblyState=&assembly,.pViewportState=&view,.pRasterizationState=&raster,.pMultisampleState=&samples,
            .pColorBlendState=&blend,.pDynamicState=&dynamic,.layout=e->layout,.renderPass=pass,.subpass=0};
        TRY(106,over+7,CreateGraphicsPipelines(device,VK_NULL_HANDLE,1,&copy11_graphics,NULL,&e->copy11_pipeline[over]));
    }
    const VkPushConstantRange fill_range={VK_SHADER_STAGE_FRAGMENT_BIT,0,16};
    const VkPipelineLayoutCreateInfo fill_layout_info={.sType=VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
        .pushConstantRangeCount=1,.pPushConstantRanges=&fill_range};
    TRY(102,1,CreatePipelineLayout(device,&fill_layout_info,NULL,&e->fill_layout));
    const VkPipelineShaderStageCreateInfo fill_stages[2]={
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_VERTEX_BIT,.module=vertex,.pName="main"},
        {.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,.stage=VK_SHADER_STAGE_FRAGMENT_BIT,.module=fill_fragment,.pName="main"}};
    const VkPipelineColorBlendAttachmentState fill_att={
        .blendEnable=VK_FALSE,
        .colorWriteMask=VK_COLOR_COMPONENT_R_BIT|VK_COLOR_COMPONENT_G_BIT|VK_COLOR_COMPONENT_B_BIT|VK_COLOR_COMPONENT_A_BIT};
    const VkPipelineColorBlendStateCreateInfo fill_blend={.sType=VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO,
        .attachmentCount=1,.pAttachments=&fill_att};
    const VkGraphicsPipelineCreateInfo fill_graphics={.sType=VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO,.stageCount=2,.pStages=fill_stages,
        .pVertexInputState=&input,.pInputAssemblyState=&assembly,.pViewportState=&view,.pRasterizationState=&raster,.pMultisampleState=&samples,
        .pColorBlendState=&fill_blend,.pDynamicState=&dynamic,.layout=e->fill_layout,.renderPass=pass,.subpass=0};
    TRY(106,6,CreateGraphicsPipelines(device,VK_NULL_HANDLE,1,&fill_graphics,NULL,&e->fill_pipeline));
    if(cubit_vulkan_submission_register_fill)
        cubit_vulkan_submission_register_fill(device,pass,e->fill_layout,e->fill_pipeline,
            e->bind_pipeline,e->viewport,e->scissor,e->constants,e->draw);
    /* Optional compute 2D blit pipeline (gracefully skipped on minimal mocks). */
    e->destroy_pool=(PFN_vkDestroyDescriptorPool)proc(device,"vkDestroyDescriptorPool");
    e->update_descriptors=(PFN_vkUpdateDescriptorSets)proc(device,"vkUpdateDescriptorSets");
    e->dispatch=(PFN_vkCmdDispatch)proc(device,"vkCmdDispatch");
    PFN_vkCreateDescriptorPool CreateDescriptorPool=(PFN_vkCreateDescriptorPool)proc(device,"vkCreateDescriptorPool");
    PFN_vkAllocateDescriptorSets AllocateDescriptorSets=(PFN_vkAllocateDescriptorSets)proc(device,"vkAllocateDescriptorSets");
    PFN_vkCreateComputePipelines CreateComputePipelines=(PFN_vkCreateComputePipelines)proc(device,"vkCreateComputePipelines");
    if(e->destroy_pool && e->update_descriptors && e->dispatch &&
       CreateDescriptorPool && AllocateDescriptorSets && CreateComputePipelines){
        VkShaderModule blit_cs=VK_NULL_HANDLE;
        const VkDescriptorSetLayoutBinding dst_bind={.binding=0,.descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,
            .descriptorCount=1,.stageFlags=VK_SHADER_STAGE_COMPUTE_BIT};
        const VkDescriptorSetLayoutCreateInfo dst_li={.sType=VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO,
            .bindingCount=1,.pBindings=&dst_bind};
        const VkDescriptorPoolSize pool_sz={.type=VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,.descriptorCount=3};
        const VkDescriptorPoolCreateInfo pool_ci={.sType=VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO,
            .maxSets=3,.poolSizeCount=1,.pPoolSizes=&pool_sz};
        if(CreateDescriptorSetLayout(device,&dst_li,NULL,&e->target_descriptors)==VK_SUCCESS &&
           CreateDescriptorPool(device,&pool_ci,NULL,&e->target_pool)==VK_SUCCESS){
            const VkDescriptorSetLayout set_layouts[3]={e->target_descriptors,e->target_descriptors,e->target_descriptors};
            const VkDescriptorSetAllocateInfo alloc_i={.sType=VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO,
                .descriptorPool=e->target_pool,.descriptorSetCount=3,.pSetLayouts=set_layouts};
            const VkDescriptorSetLayout pipe_sets[2]={e->descriptors,e->target_descriptors};
            const VkPushConstantRange cs_range={VK_SHADER_STAGE_COMPUTE_BIT,0,sizeof(struct blit_push_data)};
            const VkPipelineLayoutCreateInfo cs_li={.sType=VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO,
                .setLayoutCount=2,.pSetLayouts=pipe_sets,.pushConstantRangeCount=1,.pPushConstantRanges=&cs_range};
            const VkShaderModuleCreateInfo cs_mi={.sType=VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO,
                .codeSize=sizeof(vulkan_affine_blit_compute),.pCode=vulkan_affine_blit_compute};
            if(AllocateDescriptorSets(device,&alloc_i,e->target_sets)==VK_SUCCESS &&
               CreatePipelineLayout(device,&cs_li,NULL,&e->compute_layout)==VK_SUCCESS &&
               CreateShaderModule(device,&cs_mi,NULL,&blit_cs)==VK_SUCCESS){
                const VkComputePipelineCreateInfo cs_pi={
                    .sType=VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO,
                    .stage={.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO,
                            .stage=VK_SHADER_STAGE_COMPUTE_BIT,.module=blit_cs,.pName="main"},
                    .layout=e->compute_layout};
                if(CreateComputePipelines(device,VK_NULL_HANDLE,1,&cs_pi,NULL,&e->compute_pipeline)!=VK_SUCCESS)
                    e->compute_pipeline=VK_NULL_HANDLE;
            }
        }
        if(blit_cs)DestroyShaderModule(device,blit_cs,NULL);
        if(!e->compute_pipeline){
            if(e->compute_layout){e->destroy_layout(device,e->compute_layout,NULL);e->compute_layout=VK_NULL_HANDLE;}
            if(e->target_pool){e->destroy_pool(device,e->target_pool,NULL);e->target_pool=VK_NULL_HANDLE;}
            if(e->target_descriptors){e->destroy_descriptors(device,e->target_descriptors,NULL);e->target_descriptors=VK_NULL_HANDLE;}
            memset(e->target_sets,0,sizeof e->target_sets);
        }
    }
    result=VK_SUCCESS;
done:
    if(vertex)DestroyShaderModule(device,vertex,NULL);
    if(fragment)DestroyShaderModule(device,fragment,NULL);
    if(fast_fragment)DestroyShaderModule(device,fast_fragment,NULL);
    if(copy11_fragment)DestroyShaderModule(device,copy11_fragment,NULL);
    if(fill_fragment)DestroyShaderModule(device,fill_fragment,NULL);
    if(result!=VK_SUCCESS)cubit_vulkan_affine_destroy(e);
    return result;
#undef TRY
}
static uint32_t record_affine(void *borrowed,const struct cubit_mesa_affine *d,
    const struct cubit_vulkan_coefficients *c,uint32_t width,uint32_t height,uint32_t mask,uint32_t argb,
    const struct cubit_vulkan_source_region *region,const struct cubit_vulkan_preview *preview)
{
    const struct cubit_vulkan_affine_draw *b=borrowed;
    if(!b||!b->engine||!b->command||!b->source||!d||!c)return 1;
    const struct cubit_vulkan_affine_engine *e=b->engine;
    if(!e->layout||!e->pipeline[0]||!e->pipeline[1]||!e->pipeline[2]||!e->bind_pipeline||!e->bind_descriptors||
       !e->viewport||!e->scissor||!e->constants||!e->draw)return 1;
    if(!b->width||b->width>65535||!b->height||b->height>65535||
       (preview?(mask!=4||d->over!=0):(mask>1||d->over>2||(mask&&d->over!=1)))||
       d->clip_x>=b->width||d->clip_y>=b->height||!d->clip_w||!d->clip_h||
       d->clip_w>b->width-d->clip_x||d->clip_h>b->height-d->clip_y||
       width!=b->width||height!=b->height||c->ud<1||c->vd<1||
       c->ud>INT64_C(34359738368)||c->vd>INT64_C(34359738368)||
       c->u0 < -INT64_C(68719476736)||c->u0 > INT64_C(68719476736)||
       c->v0 < -INT64_C(68719476736)||c->v0 > INT64_C(68719476736)||
       c->ux < -16||c->ux > 16||c->uy < -16||c->uy > 16||
       c->vx < -16||c->vx > 16||c->vy < -16||c->vy > 16)return 1;
    if(region&&(!region->image_width||region->image_width>65535||
       !region->image_height||region->image_height>65535||
       !region->width||!region->height||region->x>=region->image_width||region->y>=region->image_height||
       region->width>region->image_width-region->x||region->height>region->image_height-region->y))return 1;
    if(preview&&(!d->logical_w||d->logical_w>65535||!d->logical_h||d->logical_h>65535||
       !preview->width||preview->width>UINT32_C(4294836225)||
       !preview->height||preview->height>UINT32_C(4294836225)||
       (int64_t)preview->left!=((int64_t)d->logical_w-preview->width)/2||
       (int64_t)preview->top!=((int64_t)d->logical_h-preview->height)/2))return 1;
    struct push_data push={.mask=mask};
    if(preview){push.padding[0]=d->logical_w;push.padding[1]=d->logical_h;
        push.region[0]=(uint32_t)preview->left;push.region[1]=(uint32_t)preview->top;
        push.region[2]=preview->width;push.region[3]=preview->height;}
    if(region){push.region[0]=region->x;push.region[1]=region->y;
        push.region[2]=region->width;push.region[3]=region->height;}
    const uint64_t values[4]={(uint64_t)c->u0,(uint64_t)c->v0,(uint64_t)c->ud,(uint64_t)c->vd};
    uint32_t *pairs[4]={push.u0,push.v0,push.ud,push.vd};
    for(unsigned i=0;i<4;i++){pairs[i][0]=(uint32_t)values[i];pairs[i][1]=(uint32_t)(values[i]>>32);}
    push.steps[0]=(int32_t)c->ux;push.steps[1]=(int32_t)c->uy;
    push.steps[2]=(int32_t)c->vx;push.steps[3]=(int32_t)c->vy;
    const float alpha=(float)(argb>>24)/255.0f;
    push.tint[0]=((argb>>16)&255)/255.0f*alpha;
    push.tint[1]=((argb>>8)&255)/255.0f*alpha;
    push.tint[2]=(argb&255)/255.0f*alpha; push.tint[3]=alpha;
    const VkViewport viewport={(float)d->clip_x,(float)d->clip_y,(float)d->clip_w,(float)d->clip_h,0,1};
    const VkRect2D clip={{(int32_t)d->clip_x,(int32_t)d->clip_y},{d->clip_w,d->clip_h}};
#ifndef CUBIT_VULKAN_DISABLE_FAST_BLIT
    const int use_fast = (e->fast_pipeline[d->over] != VK_NULL_HANDLE)
        && !mask && !preview
        && c->ud > 0 && c->ud <= 32767
        && c->vd > 0 && c->vd <= 32767
        && c->u0 >= -1000000 && c->u0 <= 1000000
        && c->v0 >= -1000000 && c->v0 <= 1000000;
    if(use_fast && !d->over && e->compute_pipeline && e->dispatch && e->update_descriptors &&
       c->ux == 1 && c->uy == 0 && c->vx == 0 && c->vy == 1 &&
       (uint64_t)d->clip_w * d->clip_h >= 65536u && cubit_vulkan_cmd_try_begin_compute){
        VkImageView tv = cubit_vulkan_cmd_try_begin_compute(b->command);
        if(tv != VK_NULL_HANDLE){
            if(compute_target_cache.device != e->device || compute_target_cache.pool != e->target_pool){
                compute_target_cache.device = e->device;
                compute_target_cache.pool = e->target_pool;
                compute_target_cache.views[0] = VK_NULL_HANDLE;
                compute_target_cache.views[1] = VK_NULL_HANDLE;
                compute_target_cache.views[2] = VK_NULL_HANDLE;
            }
            unsigned slot = 3u;
            for(unsigned i=0;i<3u;i++){
                if(compute_target_cache.views[i] == tv){ slot = i; break; }
            }
            if(slot == 3u){
                for(unsigned i=0;i<3u;i++){
                    if(compute_target_cache.views[i] == VK_NULL_HANDLE){ slot = i; break; }
                }
                if(slot == 3u) slot = 0u;
                compute_target_cache.views[slot] = tv;
                const VkDescriptorImageInfo img_i={.imageView=tv,.imageLayout=VK_IMAGE_LAYOUT_GENERAL};
                const VkWriteDescriptorSet w={.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET,
                    .dstSet=e->target_sets[slot],.dstBinding=0,.descriptorCount=1,
                    .descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,.pImageInfo=&img_i};
                e->update_descriptors(e->device,1,&w,0,NULL);
            }
            const struct blit_push_data bp={
                .dst_x=d->clip_x,.dst_y=d->clip_y,.dst_w=d->clip_w,.dst_h=d->clip_h,
                .u0=(int32_t)c->u0,.v0=(int32_t)c->v0,.ud=(uint32_t)c->ud,.vd=(uint32_t)c->vd,
                .reg_x=region?region->x:0u,.reg_y=region?region->y:0u,
                .reg_w=region?region->width:0u,.reg_h=region?region->height:0u};
            const VkDescriptorSet sets[2]={b->source, e->target_sets[slot]};
            e->bind_pipeline(b->command,VK_PIPELINE_BIND_POINT_COMPUTE,e->compute_pipeline);
            e->bind_descriptors(b->command,VK_PIPELINE_BIND_POINT_COMPUTE,e->compute_layout,0,2,sets,0,NULL);
            e->constants(b->command,e->compute_layout,VK_SHADER_STAGE_COMPUTE_BIT,0,sizeof bp,&bp);
            e->dispatch(b->command,(d->clip_w + 31u) / 32u,(d->clip_h + 7u) / 8u,1u);
            if(cubit_vulkan_job_note_draw)cubit_vulkan_job_note_draw(CUBIT_VULKAN_DRAW_AFFINE,(uint64_t)d->clip_w*d->clip_h);
            return 0;
        }
    }
#else
    const int use_fast = 0;
#endif
    if(cubit_vulkan_cmd_ensure_render_pass)cubit_vulkan_cmd_ensure_render_pass(b->command);
    const int use_copy11 = use_fast && !region && e->copy11_pipeline[d->over] != VK_NULL_HANDLE
        && c->ux == 1 && c->uy == 0 && c->vx == 0 && c->vy == 1
        && (d->numerator == d->denominator || d->numerator == 2u * d->denominator);
    const VkPipeline pipe = use_copy11 ? e->copy11_pipeline[d->over]
                          : (use_fast ? e->fast_pipeline[d->over] : e->pipeline[d->over]);
    if(!cubit_vulkan_cmd_bind_pipeline_cached || cubit_vulkan_cmd_bind_pipeline_cached(b->command,pipe))
        e->bind_pipeline(b->command,VK_PIPELINE_BIND_POINT_GRAPHICS,pipe);
    if(!cubit_vulkan_cmd_bind_descriptor_cached || cubit_vulkan_cmd_bind_descriptor_cached(b->command,b->source))
        e->bind_descriptors(b->command,VK_PIPELINE_BIND_POINT_GRAPHICS,e->layout,0,1,&b->source,0,NULL);
    e->viewport(b->command,0,1,&viewport); e->scissor(b->command,0,1,&clip);
    e->constants(b->command,e->layout,VK_SHADER_STAGE_VERTEX_BIT|VK_SHADER_STAGE_FRAGMENT_BIT,0,sizeof push,&push);
    e->draw(b->command,3,1,0,0);
    if(cubit_vulkan_job_note_draw)cubit_vulkan_job_note_draw(CUBIT_VULKAN_DRAW_AFFINE,(uint64_t)d->clip_w*d->clip_h);
    return 0;
}

uint32_t cubit_vulkan_record_affine(void *borrowed,const struct cubit_mesa_affine *d,
    const struct cubit_vulkan_coefficients *c,uint32_t width,uint32_t height,uint32_t mask,uint32_t argb)
{
    return record_affine(borrowed,d,c,width,height,mask,argb,NULL,NULL);
}
uint32_t cubit_vulkan_record_affine_region(void *borrowed,const struct cubit_mesa_affine *d,
    const struct cubit_vulkan_coefficients *c,uint32_t width,uint32_t height,uint32_t mask,uint32_t argb,
    const struct cubit_vulkan_source_region *region)
{
    if(!region)return 1;
    return record_affine(borrowed,d,c,width,height,mask,argb,region,NULL);
}
uint32_t cubit_vulkan_record_preview(void *borrowed,const struct cubit_mesa_affine *d,
    const struct cubit_vulkan_coefficients *c,uint32_t width,uint32_t height,
    const struct cubit_vulkan_preview *preview)
{
    if(!preview)return 1;
    return record_affine(borrowed,d,c,width,height,4,0,NULL,preview);
}
