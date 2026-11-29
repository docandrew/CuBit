#ifndef CUBIT_DESKTOP_H
#define CUBIT_DESKTOP_H
#include "cubit.h"

/* Exact Class G validators matching CuBit.Desktop_Protocol (USB HID v1.5
 * 64-bit Key_Payload and Modifier_Payload wire records). */
static inline int cubit_desktop_key_word_valid(uint64_t word)
{
    uint16_t usage;
    uint16_t page;
    if ((word >> 32) != 0)
        return 0;
    usage = (uint16_t)(word & 0xffffu);
    page  = (uint16_t)((word >> 16) & 0xffffu);
    switch (page) {
    case 0x0007u: /* USB HID Keyboard/Keypad */
        if (usage >= 0x0004u && usage <= 0x0031u) return 1;
        if (usage >= 0x0033u && usage <= 0x0065u) return 1;
        if (usage >= 0x0067u && usage <= 0x0073u) return 1;
        if (usage >= 0x0087u && usage <= 0x008bu) return 1;
        if (usage >= 0x00e0u && usage <= 0x00e7u) return 1;
        return 0;
    case 0x0001u: /* USB HID Generic Desktop */
        return usage == 0x0081u || usage == 0x0082u || usage == 0x0083u ||
               usage == 0x009bu || usage == 0x00b5u;
    case 0x000cu: /* USB HID Consumer */
        switch (usage) {
        case 0x006fu: case 0x0070u:
        case 0x0079u: case 0x007au: case 0x007cu:
        case 0x00b2u: case 0x00b3u: case 0x00b4u: case 0x00b5u:
        case 0x00b6u: case 0x00b7u: case 0x00b8u: case 0x00cdu: case 0x00cfu:
        case 0x00e2u: case 0x00e9u: case 0x00eau:
        case 0x0183u: case 0x018au: case 0x0192u: case 0x0194u: case 0x019eu:
        case 0x0221u: case 0x0223u: case 0x0224u: case 0x0225u:
        case 0x0226u: case 0x0227u: case 0x022au:
            return 1;
        default:
            return 0;
        }
    case 0xff00u: /* CuBit-defined Vendor Page (named constants 0x0001..0x000A) */
        return usage >= 0x0001u && usage <= 0x000au;
    default:
        return 0;
    }
}

static inline int cubit_desktop_app_mod_valid(uint64_t word, int allow_repeat)
{
    uint64_t low = word & 0xffffffffu;
    uint64_t high = word >> 32;
    /* Bits 0..5 = Shift, Ctrl, Alt, Caps, Num, Scroll; bit 6 = Super (forbidden toward apps). */
    if ((low & ~0x3full) != 0)
        return 0;
    if (allow_repeat)
        return high <= 1ull;
    return high == 0ull;
}

/* Checked input envelope, matching the SPARK codec. Status-only errors must
 * never be interpreted as input event numbers. Packed payloads remain the
 * port ABI; check their bounds before a C frontend narrows them. */
static inline int cubit_desktop_input_reply_valid(
    uint32_t expected, uint32_t label, uint8_t length, uint8_t protocol,
    uint16_t reserved, const uint64_t words[4])
{
    uint64_t kind = words[0], first = words[2], second = words[3];
    if ((expected != 0x0821 && expected != 0x0822) || label != expected ||
        length != 4 || protocol > 1 || reserved || kind > 10)
        return 0;
    switch (kind) {
    case 0: return first == 0 && second == 0 && protocol == 0;
    /* Key events: 64-bit HID Key_Payload + Modifier_Payload (Repeat on press only). */
    case 1: return cubit_desktop_key_word_valid(first) && cubit_desktop_app_mod_valid(second, 1);
    case 2: return cubit_desktop_key_word_valid(first) && cubit_desktop_app_mod_valid(second, 0);
    case 10: return first == 0 && second == 0;
    case 6: return first <= 255 && (second == 0 || second == (1ull << 32));
    case 8: return first <= 65535 && second <= 65535;
    default:
        if ((first & 0xffffffffu) > 65535 || (first >> 32) > 65535)
            return 0;
        if (kind == 9) return (second >> 32) <= 63ull;
        if (kind == 7) return 1; /* Signed 32-bit wheel + 32-bit buttons. */
        return second <= 0xffffffffu;
    }
}

/* Native fixed-BGRA8888 attachment; mirrors CuBit.Desktop_Protocol.
 * desktop is this process's endpoint to Desktop (a handle, CAP-002).
 * grant_slot is a global grant slot (CuBit.Grant_References), not an
 * address and not a capability. The server acquires the generation-bearing
 * grant. Successful replacement releases the previous server acquisition.
 */
static inline int cubit_desktop_attach_buffer(cubit_endpoint desktop,
                                             uint64_t surface, uint64_t grant_slot,
                                             uint32_t width, uint32_t height,
                                             uint32_t pitch)
{
    cubit_async_message_t message = {0};
    long generation;
    /* Global namespace, matching CuBit.Grant_References.Maximum_Slot:
     * 256 process owners with 4096 local slots each. Kernel ownership and
     * generation checks remain authoritative; do not mask to a local slot. */
    if (!cubit_endpoint_present(desktop) ||
        !surface || grant_slot > 256u * 4096u - 1u || !width || !height ||
        width > 65535 || height > 65535 || pitch < width * 4 ||
        pitch > (16u * 1024u * 1024u) / height)
        return -1;
    generation = syscall1(SYSCALL_GET_OWNED_SHARED_MEMORY_GRANT_GENERATION, grant_slot);
    if (generation <= 0 || (uint64_t)generation > 0xffffffffu)
        return -1;
    message.tag.label = 0x0814;
    message.tag.length = 4;
    message.words[0] = surface;
    message.words[1] = grant_slot;
    message.words[2] = (uint64_t)generation;
    message.words[3] = (uint64_t)width | ((uint64_t)height << 16) |
                       ((uint64_t)pitch << 32);
    if (syscall4(SYSCALL_CALL, desktop.opaque, &message, 0,
                 CUBIT_WAIT_FOREVER) == -1 || message.tag.label != 0x0814 ||
        message.tag.length != 1 || message.words[0] != 0)
        return -1;
    return 0;
}
#endif
