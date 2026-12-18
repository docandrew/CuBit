#version 450
#ifdef CUBIT_VULKAN_SOLID_FILL
layout(push_constant) uniform Fill { vec4 rgba; } fill;
layout(location=0) out vec4 color;
void main() { color = fill.rgba; }
#elif defined(CUBIT_VULKAN_COPY_11)
// Dedicated 4-instruction, 4-VGPR, zero-discard, zero-branch unrotated nearest
// sampler blit (100% bit-exact for exact 1:1 and 2x integer DPI).
layout(set=0,binding=0) uniform sampler2D source_image;
layout(push_constant) uniform Draw {
    uvec2 u0;
    uvec2 v0;
    uvec2 ud;
    uvec2 vd;
    ivec4 steps;
    vec4 tint;
    uint mask;
    layout(offset=68) uint preview_width;
    layout(offset=72) uint preview_height;
    layout(offset=80) uvec4 region;
} draw;
layout(location=0) out vec4 color;
void main() {
    vec2 inv = vec2(1.0 / float(draw.ud.x), 1.0 / float(draw.vd.x));
    vec2 uv = (gl_FragCoord.xy + vec2(int(draw.u0.x), int(draw.v0.x))) * inv;
    color = texture(source_image, uv);
}
#else
layout(set=0,binding=0) uniform sampler2D source_image;
layout(push_constant) uniform Draw {
    uvec2 u0;
    uvec2 v0;
    uvec2 ud;
    uvec2 vd;
    ivec4 steps;
    vec4 tint;
    uint mask;
    layout(offset=68) uint preview_width;
    layout(offset=72) uint preview_height;
    layout(offset=80) uvec4 region;
} draw;
layout(location=0) out vec4 color;
#ifdef CUBIT_VULKAN_FAST_BLIT
// Dedicated fast path for plain textured quads (mask == 0, non-preview,
// bounded 32-bit exact rational coordinates). Compiles without the 4 KiB
// glyph_gamma LUT, backdrop/preview paths, or 64-bit software division loops.
uint texel32(int base, ivec2 step_xy, uint denom_half, uint size, ivec2 centre) {
    int num = 2 * base + step_xy.x * centre.x + step_xy.y * centre.y;
    if (num < 0) return 0u;
    uint denom = 2u * denom_half;
    uint unum = uint(num);
    if (unum >= denom) return size - 1u;
    uint prod = unum * size;
    // Scalar-hoisted reciprocal + exact integer certification avoids RDNA2's
    // software udiv lowering while remaining 100% bit-exact for all fast-path
    // inputs (denom <= 65534, size <= 65535 -> prod < 2^32, abs error < 0.03).
    uint q = min(uint(float(prod) * (1.0 / float(denom))), size - 1u);
    if (q * denom > prod) {
        q -= 1u;
    } else if (q + 1u < size && (q + 1u) * denom <= prod) {
        q += 1u;
    }
    return q;
}
void main() {
    uvec2 size = uvec2(textureSize(source_image, 0));
    uvec2 origin = uvec2(0u);
    if (draw.region.z != 0u) {
        origin = draw.region.xy;
        if (any(greaterThanEqual(origin, size)) || any(greaterThan(draw.region.zw, size - origin))) discard;
        size = draw.region.zw;
    }
    if (draw.ud.x == size.x && draw.vd.x == size.y && draw.steps == ivec4(1, 0, 0, 1)) {
        // Ultra-lean unrotated 1:1 blit: uniform SALU guard + minimal VALU ops.
        ivec2 frag = ivec2(gl_FragCoord.xy);
        if (draw.u0.x == 0u && draw.v0.x == 0u && draw.region.z == 0u) {
            color = texelFetch(source_image, min(frag, ivec2(size) - ivec2(1)), 0);
        } else {
            ivec2 p = clamp(frag + ivec2(int(draw.u0.x), int(draw.v0.x)), ivec2(0), ivec2(size) - ivec2(1));
            color = texelFetch(source_image, p + ivec2(origin), 0);
        }
        return;
    }
    ivec2 centre = 2 * ivec2(gl_FragCoord.xy) + ivec2(1);
    ivec2 pixel;
    if (draw.ud.x == size.x && draw.vd.x == size.y) {
        // Exact 1:1 blit at any rotation (90, 180, 270 deg): zero divisions.
        int nx = 2 * int(draw.u0.x) + draw.steps.x * centre.x + draw.steps.y * centre.y;
        int ny = 2 * int(draw.v0.x) + draw.steps.z * centre.x + draw.steps.w * centre.y;
        pixel = clamp(ivec2(nx >> 1, ny >> 1), ivec2(0), ivec2(size) - ivec2(1));
    } else if (draw.ud.x == (size.x << 1) && draw.vd.x == (size.y << 1)) {
        // Exact 2x HiDPI integer blit at any rotation: single shift, zero divisions.
        int nx = 2 * int(draw.u0.x) + draw.steps.x * centre.x + draw.steps.y * centre.y;
        int ny = 2 * int(draw.v0.x) + draw.steps.z * centre.x + draw.steps.w * centre.y;
        pixel = clamp(ivec2(nx >> 2, ny >> 2), ivec2(0), ivec2(size) - ivec2(1));
    } else {
        // Exact 32-bit fractional DPI scaling at any rotation.
        pixel = ivec2(texel32(int(draw.u0.x), draw.steps.xy, draw.ud.x, size.x, centre),
                      texel32(int(draw.v0.x), draw.steps.zw, draw.vd.x, size.y, centre));
    }
    color = texelFetch(source_image, pixel + ivec2(origin), 0);
}
#else
// Exact 64-bit integer arithmetic using Vulkan 1.0 core 32-bit operations.
// No shaderInt64 feature and no floating interpolation of texture coordinates.
uvec2 twice(uvec2 x) { return uvec2(x.x<<1,(x.y<<1)|(x.x>>31)); }
uvec2 add(uvec2 a,uvec2 b) { uint low=a.x+b.x; return uvec2(low,a.y+b.y+uint(low<a.x)); }
uvec2 signed_word(int x) { return uvec2(uint(x),x<0?0xffffffffu:0u); }
bool le(uvec2 a,uvec2 b) { return a.y<b.y||(a.y==b.y&&a.x<=b.x); }
uvec2 product(uvec2 a,uint b) {
    uint high,low; umulExtended(a.x,b,high,low);
    return uvec2(low,high+a.y*b);
}
float approximate(uvec2 a) { return float(a.y)*4294967296.0+float(a.x); }
uint texel(uvec2 base,ivec2 steps,uvec2 denominator,uint size,ivec2 centre) {
    uvec2 numerator=add(add(twice(base),signed_word(steps.x*centre.x)),signed_word(steps.y*centre.y));
    denominator=twice(denominator);
    if((numerator.y&0x80000000u)!=0u)return 0u;
    if(le(denominator,numerator))return size-1u;
    numerator=product(numerator,size);
#ifdef CUBIT_VULKAN_TEST_FORCE_DIVIDE
    uint q=size-1u;
#else
    uint q=min(uint(approximate(numerator)/approximate(denominator)),size-1u);
#endif
    // Certify the estimated quotient using exact comparisons. Near a floating
    // boundary one correction suffices; the bounded integer fallback keeps
    // correctness independent of that approximation's quality.
    if(!le(product(denominator,q),numerator)&&q>0u)--q;
    else if(q+1u<size&&le(product(denominator,q+1u),numerator))++q;
    if(le(product(denominator,q),numerator)&&!le(product(denominator,q+1u),numerator))return q;
    q=0u;
    for(int bit=23;bit>=0;--bit) {
        uint candidate=q|(1u<<bit);
        if(candidate<size&&le(product(denominator,candidate),numerator))q=candidate;
    }
    return q;
}
// Endpoint-aligned 8-bit bilinear wallpaper sampling. Certified quotient keeps
// exact CPU rounding without requiring shaderInt64 or changing nearest draws.
uvec2 negate_pair(uvec2 value) { return add(~value,uvec2(1u,0u)); }
uint backdrop_quotient(uvec2 numerator,uvec2 denominator,uint limit) {
#ifdef CUBIT_VULKAN_TEST_FORCE_DIVIDE
    uint q=limit;
#else
    uint q=min(uint(approximate(numerator)/approximate(denominator)),limit);
#endif
    if(q>0u&&!le(product(denominator,q),numerator))--q;
    else if(q<limit&&le(product(denominator,q+1u),numerator))++q;
    if(le(product(denominator,q),numerator)&&
       (q==limit||!le(product(denominator,q+1u),numerator)))return q;
    q=0u;
    for(int bit=23;bit>=0;--bit) {
        uint candidate=q|(1u<<bit);
        if(candidate<=limit&&le(product(denominator,candidate),numerator))q=candidate;
    }
    return q;
}
bool backdrop_axis(int pixel,uvec2 origin,uvec2 extent,uint size,out uvec3 sample_axis) {
    uvec2 local=add(signed_word(pixel),negate_pair(origin));
    if((local.y&0x80000000u)!=0u||le(extent,local))return false;
    uint coordinate=0u;
    if(extent.x!=1u||extent.y!=0u) {
        uvec2 divisor=add(extent,uvec2(0xffffffffu,0xffffffffu));
        coordinate=backdrop_quotient(product(local,(size-1u)*256u),divisor,(size-1u)*256u);
    }
    uint first=coordinate/256u;
    sample_axis=uvec3(first,min(first+1u,size-1u),coordinate%256u);
    return true;
}
uvec3 backdrop_pixel(ivec2 pixel) {
    return uvec3(round(texelFetch(source_image,pixel,0).rgb*255.0));
}
uvec3 backdrop_blend(uvec3 a,uvec3 b,uint fraction) {
    return (a*(256u-fraction)+b*fraction+128u)/256u;
}
vec4 backdrop_color(uvec2 size) {
    uvec3 x,y;
    if(!backdrop_axis(int(gl_FragCoord.x),draw.u0,draw.ud,size.x,x)||
       !backdrop_axis(int(gl_FragCoord.y),draw.v0,draw.vd,size.y,y))discard;
    uvec3 top=backdrop_blend(backdrop_pixel(ivec2(x.x,y.x)),backdrop_pixel(ivec2(x.y,y.x)),x.z);
    uvec3 bottom=backdrop_blend(backdrop_pixel(ivec2(x.x,y.y)),backdrop_pixel(ivec2(x.y,y.y)),x.z);
    return vec4(vec3(backdrop_blend(top,bottom,y.z))/255.0,1.0);
}

bool preview_axis(uint centre,uint logical_size,int origin,uint extent,uint size,out uvec3 axis) {
    uint point=min(centre>128u?centre-128u:0u,(logical_size-1u)*256u);
    uvec2 local=add(uvec2(point,0),negate_pair(product(signed_word(origin),256u)));
    if((local.y&0x80000000u)!=0u||le(product(uvec2(extent,0),256u),local))return false;
    uint coordinate=0u;
    if(extent!=1u) {
        uvec2 end_point=product(uvec2(extent-1u,0),256u);
        if(le(end_point,local))local=end_point;
        coordinate=backdrop_quotient(product(local,size-1u),uvec2(extent-1u,0),(size-1u)*256u);
    }
    uint first=coordinate/256u;
    axis=uvec3(first,min(first+1u,size-1u),coordinate%256u);
    return true;
}
vec4 preview_color(uvec2 size) {
    ivec2 centre=2*ivec2(gl_FragCoord.xy)+ivec2(1);
    uint cx=texel(draw.u0,draw.steps.xy,draw.ud,draw.preview_width*256u,centre);
    uint cy=texel(draw.v0,draw.steps.zw,draw.vd,draw.preview_height*256u,centre);
    uvec3 x,y;
    if(!preview_axis(cx,draw.preview_width,int(draw.region.x),draw.region.z,size.x,x)||
       !preview_axis(cy,draw.preview_height,int(draw.region.y),draw.region.w,size.y,y))discard;
    uvec3 top=backdrop_blend(backdrop_pixel(ivec2(x.x,y.x)),backdrop_pixel(ivec2(x.y,y.x)),x.z);
    uvec3 bottom=backdrop_blend(backdrop_pixel(ivec2(x.x,y.y)),backdrop_pixel(ivec2(x.y,y.y)),x.z);
    return vec4(vec3(backdrop_blend(top,bottom,y.z))/255.0,1.0);
}
// GLYPH-GAMMA BEGIN (generated by glyph_gamma_tables.py; do not edit)
// Glyph_Gamma.Correction, four coverage bytes per word, row by ink bucket.
const uint glyph_gamma_buckets=16u;
const uvec3 glyph_gamma_weights=uvec3(54u,183u,19u);
const uint glyph_gamma[1024]=uint[](
0x01010000u,0x03030202u,0x05050404u,0x07060606u,0x09080807u,0x0b0a0a09u,0x0d0c0c0bu,0x0f0e0e0du,
0x1110100fu,0x13121211u,0x15141413u,0x17161615u,0x19181817u,0x1b1a1a19u,0x1d1c1c1bu,0x1f1e1e1du,
0x21212020u,0x23232222u,0x26252424u,0x28272726u,0x2a292928u,0x2c2c2b2bu,0x2f2e2d2du,0x3130302fu,
0x33333232u,0x36353534u,0x38383736u,0x3b3a3a39u,0x3d3d3c3bu,0x403f3f3eu,0x43424141u,0x45454443u,
0x48474746u,0x4b4a4949u,0x4e4d4c4cu,0x51504f4eu,0x54535251u,0x57565554u,0x5a595857u,0x5d5c5b5au,
0x605f5e5eu,0x63636261u,0x67666564u,0x6a696968u,0x6e6d6c6bu,0x7271706fu,0x75747473u,0x79787776u,
0x7e7d7b7au,0x8281807fu,0x86858483u,0x8b8a8987u,0x908f8d8cu,0x95949291u,0x9b999896u,0xa09f9d9cu,
0xa7a5a3a2u,0xadacaaa8u,0xb5b3b1afu,0xbdbbb9b7u,0xc7c4c2bfu,0xd3cfcccau,0xe2dedad6u,0xfff4ede7u,
0x01010000u,0x03030202u,0x05050404u,0x07070606u,0x09090808u,0x0c0b0a0au,0x0e0d0d0cu,0x100f0f0eu,
0x12111110u,0x14131312u,0x16161514u,0x18181717u,0x1a1a1919u,0x1d1c1c1bu,0x1f1e1e1du,0x21212020u,
0x24232222u,0x26252524u,0x28282726u,0x2b2a2929u,0x2d2c2c2bu,0x302f2e2eu,0x32313130u,0x35343333u,
0x37363635u,0x3a393838u,0x3c3c3b3au,0x3f3e3e3du,0x42414040u,0x45444343u,0x47474645u,0x4a4a4948u,
0x4d4c4c4bu,0x504f4f4eu,0x53525251u,0x56565554u,0x59595857u,0x5d5c5b5au,0x605f5e5eu,0x63636261u,
0x67666564u,0x6a696968u,0x6e6d6c6bu,0x7271706fu,0x76757473u,0x79787777u,0x7e7d7c7au,0x8281807fu,
0x86858483u,0x8b8a8887u,0x8f8e8d8cu,0x94939291u,0x99989796u,0x9f9d9c9bu,0xa5a3a2a0u,0xaba9a8a6u,
0xb1afaeacu,0xb8b6b5b3u,0xc0bebcbau,0xc8c6c4c2u,0xd2cfcdcau,0xdddad7d4u,0xebe7e3e0u,0xfff9f4efu,
0x02010100u,0x04030302u,0x06050504u,0x08080706u,0x0a0a0909u,0x0c0c0b0bu,0x0f0e0e0du,0x1110100fu,
0x13131212u,0x16151414u,0x18171716u,0x1a1a1918u,0x1d1c1b1bu,0x1f1e1e1du,0x21212020u,0x24232322u,
0x26262525u,0x29282827u,0x2c2b2a2au,0x2e2d2d2cu,0x31302f2fu,0x33333231u,0x36353534u,0x39383737u,
0x3c3b3a39u,0x3e3e3d3cu,0x4140403fu,0x44434342u,0x47464645u,0x4a494948u,0x4d4c4c4bu,0x504f4f4eu,
0x53525251u,0x56565554u,0x5a595857u,0x5d5c5b5au,0x605f5f5eu,0x64636261u,0x67666665u,0x6b6a6968u,
0x6f6e6d6cu,0x7271706fu,0x76757473u,0x7a797877u,0x7e7d7c7bu,0x8281807fu,0x87868483u,0x8b8a8988u,
0x908e8d8cu,0x94939291u,0x99989796u,0x9e9d9c9au,0xa4a2a1a0u,0xa9a8a6a5u,0xafaeacabu,0xb5b4b2b1u,
0xbcbab8b7u,0xc3c1bfbdu,0xcac8c6c4u,0xd2d0ceccu,0xdbd9d7d4u,0xe5e3e0deu,0xf1eeebe8u,0xfffbf8f4u,
0x02010100u,0x04030302u,0x06060505u,0x09080807u,0x0b0b0a09u,0x0e0d0c0cu,0x100f0f0eu,0x13121111u,
0x15141413u,0x18171616u,0x1a191918u,0x1d1c1b1bu,0x1f1f1e1du,0x22212120u,0x25242323u,0x27272625u,
0x2a292928u,0x2d2c2b2bu,0x2f2f2e2du,0x32313130u,0x35343433u,0x38373636u,0x3b3a3939u,0x3e3d3c3cu,
0x41403f3eu,0x44434241u,0x47464545u,0x4a494848u,0x4d4c4b4bu,0x504f4f4eu,0x54535251u,0x57565554u,
0x5a595858u,0x5e5d5c5bu,0x61605f5eu,0x65646362u,0x68676665u,0x6c6b6a69u,0x706f6e6du,0x73727170u,
0x77767574u,0x7b7a7978u,0x7f7e7d7cu,0x83828180u,0x88878584u,0x8c8b8a89u,0x908f8e8du,0x95949391u,
0x9a989796u,0x9e9d9c9bu,0xa3a2a1a0u,0xa9a7a6a5u,0xaeadabaau,0xb4b2b1afu,0xb9b8b6b5u,0xbfbebcbbu,
0xc6c4c2c1u,0xcccbc9c7u,0xd3d2d0ceu,0xdbd9d7d5u,0xe3e1dfddu,0xebe9e7e5u,0xf5f2f0eeu,0xfffcfaf7u,
0x02010100u,0x04040303u,0x07060605u,0x0a090808u,0x0c0c0b0au,0x0f0e0e0du,0x12111010u,0x14141312u,
0x17161615u,0x1a191918u,0x1d1c1b1bu,0x201f1e1du,0x22222120u,0x25252423u,0x28272726u,0x2b2a2a29u,
0x2e2d2d2cu,0x31302f2fu,0x34333232u,0x37363635u,0x3a393938u,0x3d3c3c3bu,0x40403f3eu,0x44434241u,
0x47464544u,0x4a494848u,0x4d4d4c4bu,0x51504f4eu,0x54535252u,0x57575655u,0x5b5a5958u,0x5e5e5d5cu,
0x6261605fu,0x66656463u,0x69686767u,0x6d6c6b6au,0x71706f6eu,0x75747372u,0x79787776u,0x7d7c7b7au,
0x81807f7eu,0x85848382u,0x89888786u,0x8d8c8b8au,0x92908f8eu,0x96959493u,0x9b999897u,0x9f9e9d9cu,
0xa4a3a2a0u,0xa9a8a6a5u,0xaeacabaau,0xb3b2b0afu,0xb8b7b5b4u,0xbdbcbbb9u,0xc3c2c0bfu,0xc9c7c6c4u,
0xcfcdcccau,0xd5d3d2d0u,0xdbd9d8d6u,0xe2e0deddu,0xe8e7e5e3u,0xf0eeeceau,0xf7f5f3f1u,0xfffdfbf9u,
0x02010100u,0x05040403u,0x08070606u,0x0b0a0909u,0x0e0d0c0cu,0x11100f0fu,0x14131211u,0x17161514u,
0x1a191817u,0x1d1c1b1bu,0x201f1e1eu,0x23222121u,0x26252524u,0x29282827u,0x2c2c2b2au,0x302f2e2du,
0x33323130u,0x36353534u,0x39393837u,0x3d3c3b3au,0x403f3e3eu,0x43434241u,0x47464544u,0x4a494948u,
0x4e4d4c4bu,0x5150504fu,0x55545352u,0x58575756u,0x5c5b5a59u,0x605f5e5du,0x63626161u,0x67666564u,
0x6b6a6968u,0x6f6e6d6cu,0x72727170u,0x76757473u,0x7a797877u,0x7e7d7c7bu,0x8281807fu,0x86858483u,
0x8b8a8887u,0x8f8e8d8cu,0x93929190u,0x97969594u,0x9c9b9a98u,0xa09f9e9du,0xa5a4a2a1u,0xa9a8a7a6u,
0xaeadacaau,0xb3b1b0afu,0xb7b6b5b4u,0xbcbbbab9u,0xc1c0bfbdu,0xc6c5c4c2u,0xcbcac9c8u,0xd1cfcecdu,
0xd6d5d3d2u,0xdbdad9d7u,0xe1e0deddu,0xe7e5e4e2u,0xedebeae8u,0xf3f1f0eeu,0xf9f7f6f4u,0xfffdfcfau,
0x02020100u,0x06050403u,0x09080707u,0x0c0b0b0au,0x100f0e0du,0x13121110u,0x16151514u,0x1a191817u,
0x1d1c1b1au,0x201f1f1eu,0x24232221u,0x27262525u,0x2b2a2928u,0x2e2d2c2cu,0x3231302fu,0x35343332u,
0x39383736u,0x3c3b3a3au,0x403f3e3du,0x43424241u,0x47464544u,0x4b4a4948u,0x4e4d4c4cu,0x5251504fu,
0x56555453u,0x59595857u,0x5d5c5b5au,0x61605f5eu,0x65646362u,0x69686766u,0x6d6c6b6au,0x706f6e6du,
0x74737271u,0x78777675u,0x7c7b7a79u,0x807f7e7du,0x84838281u,0x88878685u,0x8c8b8a89u,0x918f8e8du,
0x95949392u,0x99989796u,0x9d9c9b9au,0xa1a09f9eu,0xa6a5a3a2u,0xaaa9a8a7u,0xaeadacabu,0xb3b2b1afu,
0xb7b6b5b4u,0xbcbbb9b8u,0xc0bfbebdu,0xc5c4c2c1u,0xc9c8c7c6u,0xcecdcccau,0xd3d1d0cfu,0xd7d6d5d4u,
0xdcdbdad9u,0xe1e0dfddu,0xe6e5e3e2u,0xebeae8e7u,0xf0eeedecu,0xf5f4f2f1u,0xfaf9f7f6u,0xfffefcfbu,
0x03020100u,0x07060504u,0x0a090807u,0x0e0d0c0bu,0x1211100fu,0x16151413u,0x19181716u,0x1d1c1b1au,
0x21201f1eu,0x25242322u,0x28282726u,0x2c2b2a29u,0x302f2e2du,0x34333231u,0x38373635u,0x3c3b3a39u,
0x3f3e3e3du,0x43424140u,0x47464544u,0x4b4a4948u,0x4f4e4d4cu,0x53525150u,0x57565554u,0x5b5a5958u,
0x5f5e5d5cu,0x63626160u,0x66656463u,0x6a696867u,0x6e6d6c6bu,0x7271706fu,0x76757473u,0x7a797877u,
0x7e7d7c7bu,0x8281807fu,0x86858483u,0x8a898887u,0x8e8d8c8bu,0x9291908fu,0x96959493u,0x9a999897u,
0x9f9e9d9cu,0xa3a2a1a0u,0xa7a6a5a4u,0xabaaa9a8u,0xafaeadacu,0xb3b2b1b0u,0xb7b6b5b4u,0xbbbab9b8u,
0xbfbebdbcu,0xc4c3c2c1u,0xc8c7c6c5u,0xcccbcac9u,0xd0cfcecdu,0xd4d3d2d1u,0xd9d8d6d5u,0xdddcdbdau,
0xe1e0dfdeu,0xe5e4e3e2u,0xeae8e7e6u,0xeeedecebu,0xf2f1f0efu,0xf6f5f4f3u,0xfbfaf9f7u,0xfffefdfcu,
0x03020100u,0x08070504u,0x0c0b0a09u,0x100f0e0du,0x15141211u,0x19181716u,0x1d1c1b1au,0x21201f1eu,
0x26252422u,0x2a292827u,0x2e2d2c2bu,0x3231302fu,0x37363433u,0x3b3a3938u,0x3f3e3d3cu,0x43424140u,
0x47464544u,0x4b4a4948u,0x504f4e4cu,0x54535251u,0x58575655u,0x5c5b5a59u,0x605f5e5du,0x64636261u,
0x68676665u,0x6c6b6a69u,0x706f6e6du,0x74737271u,0x78777675u,0x7c7b7a79u,0x807f7e7du,0x84838281u,
0x88878685u,0x8c8b8a89u,0x908f8e8du,0x94939291u,0x98979695u,0x9c9b9a99u,0xa09f9e9du,0xa4a3a2a1u,
0xa8a7a6a5u,0xacabaaa9u,0xb0afaeadu,0xb3b3b2b1u,0xb7b6b5b4u,0xbbbab9b8u,0xbfbebdbcu,0xc3c2c1c0u,
0xc7c6c5c4u,0xcbcac9c8u,0xcecdcccbu,0xd2d1d0cfu,0xd6d5d4d3u,0xdad9d8d7u,0xdddddcdbu,0xe1e0dfdeu,
0xe5e4e3e2u,0xe9e8e7e6u,0xececebeau,0xf0efeeedu,0xf4f3f2f1u,0xf8f7f6f5u,0xfbfaf9f9u,0xfffefdfcu,
0x04030100u,0x09080605u,0x0e0d0c0au,0x1312110fu,0x18171614u,0x1d1c1b19u,0x2221201eu,0x27262423u,
0x2c2a2928u,0x302f2e2du,0x35343331u,0x3a383736u,0x3e3d3c3bu,0x4342413fu,0x47464544u,0x4c4b4a48u,
0x504f4e4du,0x55535251u,0x59585756u,0x5d5c5b5au,0x61605f5eu,0x66656463u,0x6a696867u,0x6e6d6c6bu,
0x7271706fu,0x76757473u,0x7a797877u,0x7e7d7c7bu,0x8281807fu,0x86858483u,0x8a898887u,0x8e8d8c8bu,
0x9291908fu,0x96959493u,0x9a999897u,0x9e9d9c9bu,0xa1a0a09fu,0xa5a4a3a2u,0xa9a8a7a6u,0xadacabaau,
0xb0afaeaeu,0xb4b3b2b1u,0xb8b7b6b5u,0xbbbab9b8u,0xbfbebdbcu,0xc2c1c1c0u,0xc6c5c4c3u,0xc9c8c8c7u,
0xcdcccbcau,0xd0cfcfceu,0xd4d3d2d1u,0xd7d6d6d5u,0xdbdad9d8u,0xdedddcdcu,0xe1e1e0dfu,0xe5e4e3e2u,
0xe8e7e6e6u,0xebebeae9u,0xefeeedecu,0xf2f1f0f0u,0xf5f4f4f3u,0xf9f8f7f6u,0xfcfbfaf9u,0xfffefdfdu,
0x05030200u,0x0b090806u,0x11100e0du,0x17161413u,0x1d1b1a19u,0x2221201eu,0x28272524u,0x2d2c2b29u,
0x3331302fu,0x38373534u,0x3d3c3b39u,0x4241403eu,0x47464543u,0x4c4b4948u,0x514f4e4du,0x55545352u,
0x5a595856u,0x5e5d5c5bu,0x6362615fu,0x67666564u,0x6c6a6968u,0x706f6e6du,0x74737271u,0x78777675u,
0x7c7b7a79u,0x807f7e7du,0x84838281u,0x88878685u,0x8c8b8a89u,0x908f8e8du,0x94939291u,0x98979695u,
0x9b9a9999u,0x9f9e9d9cu,0xa3a2a1a0u,0xa6a5a4a4u,0xaaa9a8a7u,0xadacacabu,0xb1b0afaeu,0xb4b3b3b2u,
0xb8b7b6b5u,0xbbbab9b9u,0xbebebdbcu,0xc2c1c0bfu,0xc5c4c3c3u,0xc8c8c7c6u,0xcccbcac9u,0xcfcecdccu,
0xd2d1d0d0u,0xd5d4d4d3u,0xd8d8d7d6u,0xdbdbdad9u,0xdfdedddcu,0xe2e1e0dfu,0xe5e4e3e2u,0xe8e7e6e5u,
0xebeae9e8u,0xeeedecebu,0xf1f0efeeu,0xf4f3f2f1u,0xf6f6f5f4u,0xf9f9f8f7u,0xfcfbfbfau,0xfffefefdu,
0x06040200u,0x0e0c0a08u,0x15131210u,0x1c1a1917u,0x2321201eu,0x29282624u,0x2f2e2c2bu,0x35343231u,
0x3b3a3837u,0x413f3e3du,0x46454442u,0x4c4a4948u,0x514f4e4du,0x56545352u,0x5b595857u,0x5f5e5d5cu,
0x64636260u,0x69676665u,0x6d6c6b6au,0x71706f6eu,0x76757472u,0x7a797877u,0x7e7d7c7bu,0x8281807fu,
0x86858483u,0x8a898887u,0x8e8d8c8bu,0x9291908fu,0x95949392u,0x99989796u,0x9d9c9b9au,0xa09f9e9du,
0xa4a3a2a1u,0xa7a6a5a5u,0xabaaa9a8u,0xaeadacabu,0xb1b0b0afu,0xb5b4b3b2u,0xb8b7b6b5u,0xbbbab9b9u,
0xbebdbdbcu,0xc1c1c0bfu,0xc4c4c3c2u,0xc8c7c6c5u,0xcbcac9c8u,0xcecdcccbu,0xd1d0cfceu,0xd3d3d2d1u,
0xd6d6d5d4u,0xd9d9d8d7u,0xdcdbdbdau,0xdfdededdu,0xe2e1e0e0u,0xe5e4e3e2u,0xe7e7e6e5u,0xeae9e9e8u,
0xedecebebu,0xefefeeedu,0xf2f1f1f0u,0xf5f4f3f3u,0xf7f7f6f5u,0xfaf9f9f8u,0xfcfcfbfbu,0xfffefefdu,
0x08050300u,0x120f0d0bu,0x1b181614u,0x23211f1du,0x2a292725u,0x32302e2cu,0x38373533u,0x3f3d3c3au,
0x45434240u,0x4b494846u,0x504f4d4cu,0x56545352u,0x5b5a5857u,0x605f5d5cu,0x65646261u,0x6a686766u,
0x6e6d6c6bu,0x7371706fu,0x77767574u,0x7b7a7978u,0x7f7e7d7cu,0x83828180u,0x87868584u,0x8b8a8988u,
0x8f8e8d8cu,0x93929190u,0x96969594u,0x9a999897u,0x9e9d9c9bu,0xa1a09f9eu,0xa4a4a3a2u,0xa8a7a6a5u,
0xabaaa9a9u,0xaeaeadacu,0xb2b1b0afu,0xb5b4b3b2u,0xb8b7b6b5u,0xbbbab9b9u,0xbebdbcbcu,0xc1c0bfbfu,
0xc4c3c2c2u,0xc7c6c5c5u,0xcac9c8c7u,0xcccccbcau,0xcfcececdu,0xd2d1d1d0u,0xd5d4d3d3u,0xd7d7d6d5u,
0xdad9d9d8u,0xdddcdbdbu,0xdfdfdeddu,0xe2e1e1e0u,0xe4e4e3e3u,0xe7e6e6e5u,0xe9e9e8e8u,0xecebebeau,
0xeeeeededu,0xf1f0f0efu,0xf3f3f2f1u,0xf6f5f4f4u,0xf8f7f7f6u,0xfafaf9f9u,0xfdfcfcfbu,0xfffefefdu,
0x0b080400u,0x1715120eu,0x221f1d1au,0x2b292724u,0x34322f2du,0x3b393736u,0x42413f3du,0x49474644u,
0x4f4e4c4au,0x55545251u,0x5b595856u,0x605f5d5cu,0x65646361u,0x6a696866u,0x6f6e6c6bu,0x73727170u,
0x78777675u,0x7c7b7a79u,0x807f7e7du,0x84838281u,0x88878685u,0x8c8b8a89u,0x908f8e8du,0x94939291u,
0x97969695u,0x9b9a9998u,0x9e9d9d9cu,0xa2a1a09fu,0xa5a4a3a2u,0xa8a7a7a6u,0xababaaa9u,0xafaeadacu,
0xb2b1b0afu,0xb5b4b3b2u,0xb8b7b6b5u,0xbbbab9b8u,0xbdbdbcbbu,0xc0c0bfbeu,0xc3c2c2c1u,0xc6c5c4c4u,
0xc9c8c7c6u,0xcbcbcac9u,0xcecdcdccu,0xd0d0cfcfu,0xd3d2d2d1u,0xd6d5d4d4u,0xd8d7d7d6u,0xdbdad9d9u,
0xdddcdcdbu,0xe0dfdedeu,0xe2e1e1e0u,0xe4e4e3e3u,0xe7e6e5e5u,0xe9e8e8e7u,0xebebeaeau,0xeeedececu,
0xf0efefeeu,0xf2f1f1f0u,0xf4f4f3f3u,0xf6f6f5f5u,0xf9f8f8f7u,0xfbfafaf9u,0xfdfcfcfbu,0xfffefefdu,
0x100c0600u,0x1f1c1815u,0x2b292623u,0x3533302eu,0x3e3c3a38u,0x46444240u,0x4d4b4948u,0x5352504fu,
0x5a585755u,0x5f5e5d5bu,0x65646261u,0x6a696866u,0x6f6e6d6bu,0x74737170u,0x78777675u,0x7d7c7b79u,
0x81807f7eu,0x85848382u,0x89888786u,0x8d8c8b8au,0x91908f8eu,0x94939292u,0x98979695u,0x9b9a9a99u,
0x9f9e9d9cu,0xa2a1a09fu,0xa5a4a4a3u,0xa8a8a7a6u,0xababaaa9u,0xaeaeadacu,0xb1b1b0afu,0xb4b4b3b2u,
0xb7b6b6b5u,0xbab9b9b8u,0xbdbcbbbbu,0xc0bfbebdu,0xc2c2c1c0u,0xc5c4c4c3u,0xc7c7c6c6u,0xcac9c9c8u,
0xcdcccbcbu,0xcfcececdu,0xd2d1d0d0u,0xd4d3d3d2u,0xd6d6d5d5u,0xd9d8d8d7u,0xdbdadad9u,0xdddddcdcu,
0xe0dfdedeu,0xe2e1e1e0u,0xe4e4e3e2u,0xe6e6e5e5u,0xe8e8e7e7u,0xebeaeae9u,0xedececebu,0xefeeeeedu,
0xf1f0f0efu,0xf3f3f2f1u,0xf5f5f4f4u,0xf7f7f6f6u,0xf9f9f8f8u,0xfbfbfafau,0xfdfdfcfcu,0xfffffefeu,
0x19130b00u,0x2a26221eu,0x3633302du,0x403e3b39u,0x49474542u,0x504f4d4bu,0x57565452u,0x5e5c5b59u,
0x6462615fu,0x69686665u,0x6e6d6c6bu,0x73727170u,0x78777675u,0x7d7b7a79u,0x81807f7eu,0x85848382u,
0x89888786u,0x8d8c8b8au,0x91908f8eu,0x94939292u,0x98979695u,0x9b9a9999u,0x9f9e9d9cu,0xa2a1a09fu,
0xa5a4a3a3u,0xa8a7a7a6u,0xabaaaaa9u,0xaeadadacu,0xb1b0afafu,0xb4b3b2b2u,0xb7b6b5b4u,0xb9b9b8b7u,
0xbcbbbbbau,0xbfbebdbdu,0xc1c1c0bfu,0xc4c3c3c2u,0xc6c6c5c4u,0xc9c8c8c7u,0xcbcbcac9u,0xcecdccccu,
0xd0cfcfceu,0xd2d2d1d1u,0xd5d4d3d3u,0xd7d6d6d5u,0xd9d9d8d7u,0xdbdbdadau,0xdddddcdcu,0xe0dfdfdeu,
0xe2e1e1e0u,0xe4e3e3e2u,0xe6e5e5e4u,0xe8e7e7e6u,0xeaeae9e8u,0xececebebu,0xeeeeededu,0xf0efefeeu,
0xf2f1f1f0u,0xf4f3f3f2u,0xf6f5f5f4u,0xf8f7f7f6u,0xf9f9f9f8u,0xfbfbfafau,0xfdfdfcfcu,0xfffffefeu);
// GLYPH-GAMMA END
// Glyph coverage through Glyph_Gamma's row for this ink, the straight RGB of
// the premultiplied tint: the same integer bucket and table as the CPU paths.
float glyph_coverage(float coverage) {
    uint level=uint(round(clamp(coverage,0.0,1.0)*255.0));
    vec3 ink=draw.tint.a>0.0?draw.tint.rgb/draw.tint.a:vec3(0.0);
    uvec3 c=uvec3(round(clamp(ink,0.0,1.0)*255.0));
    uint luma=(c.r*glyph_gamma_weights.x+c.g*glyph_gamma_weights.y+c.b*glyph_gamma_weights.z)/
              (glyph_gamma_weights.x+glyph_gamma_weights.y+glyph_gamma_weights.z);
    uint index=(luma/(256u/glyph_gamma_buckets))*256u+level;
    return float((glyph_gamma[index>>2]>>((index&3u)*8u))&255u)/255.0;
}
void main() {
    uvec2 size=uvec2(textureSize(source_image,0));
    if(draw.mask==2u) { color=backdrop_color(size); return; }
    if(draw.mask==4u) { color=preview_color(size); return; }
    uvec2 origin=uvec2(0);
    if(draw.region.z!=0u) {
        origin=draw.region.xy;
        if(any(greaterThanEqual(origin,size))||any(greaterThan(draw.region.zw,size-origin)))discard;
        size=draw.region.zw;
    }
    ivec2 centre=2*ivec2(gl_FragCoord.xy)+ivec2(1);
    ivec2 pixel=ivec2(texel(draw.u0,draw.steps.xy,draw.ud,size.x,centre),
                      texel(draw.v0,draw.steps.zw,draw.vd,size.y,centre));
    vec4 sample_color=texelFetch(source_image,pixel+ivec2(origin),0);
    color=draw.mask!=0u?glyph_coverage(sample_color.r)*draw.tint:sample_color;
}
#endif
#endif
