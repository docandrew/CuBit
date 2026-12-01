/* Hosted check of the production C attachment helper. Only syscalls are
 * replaced; actual message types, constants and helper are used. */
#include <stdint.h>
#include <assert.h>
#include <stdio.h>
#include "../../userspace/c/cubit.h"
static unsigned queries, calls;
static uint64_t expected_slot;
static long generation = 65537;
static long query_generation(long op, uint64_t slot)
{
    assert(op == SYSCALL_GET_OWNED_SHARED_MEMORY_GRANT_GENERATION);
    assert(slot == expected_slot);
    ++queries;
    return generation;
}
static const cubit_endpoint desktop = { (UINT64_C(7) << 32) | 21 };
static long call_desktop(long op, uint64_t handle, cubit_async_message_t *m,
                         uint64_t list, uint64_t deadline)
{
    assert(op == SYSCALL_CALL);
    assert(handle == desktop.opaque);
    assert(list == 0);
    assert(deadline == CUBIT_WAIT_FOREVER);
    assert(m->tag.label == 0x814 && m->tag.length == 4);
    assert(m->words[0] == 3 && m->words[1] == expected_slot);
    assert(m->words[2] == (uint64_t)generation);
    ++calls;
    m->tag.length = 1;
    m->words[0] = 0;
    return 0;
}
#undef syscall1
#undef syscall4
#define syscall1 query_generation
#define syscall4 call_desktop
#include "../../userspace/c/cubit_desktop.h"
int main(void)
{
    const uint64_t valid[] = {0, 4095, 4096, 143360, 1048575};
    for (unsigned i = 0; i < 5; ++i) {
        expected_slot = valid[i];
        assert(cubit_desktop_attach_buffer(desktop, 3, expected_slot, 640, 400, 2560) == 0);
    }
    assert(queries == 5 && calls == 5);
    assert(cubit_desktop_attach_buffer(desktop, 3, 1048576, 640, 400, 2560) == -1);
    assert(cubit_desktop_attach_buffer(desktop, 3, UINT64_MAX, 640, 400, 2560) == -1);
    assert(queries == 5 && calls == 5);
    expected_slot = 143360;
    const long invalid[] = {-1, 0, 4294967296L};
    for (unsigned i = 0; i < 3; ++i) {
        generation = invalid[i];
        assert(cubit_desktop_attach_buffer(desktop, 3, expected_slot, 640, 400, 2560) == -1);
    }
    assert(queries == 8 && calls == 5);
    generation = 65537;
    assert(cubit_desktop_attach_buffer(CUBIT_NO_ENDPOINT, 3, 4096, 640, 400, 2560) == -1);
    assert(queries == 8 && calls == 5);
    puts("PASS desktop global grant boundaries, generation and endpoint rejection");
}
