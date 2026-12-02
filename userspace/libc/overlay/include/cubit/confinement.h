/*
 * CuBit libc: what this process holds (WEB-006), for a program that confines
 * itself: it compares this with what it expects and refuses to run with
 * anything more (Ladybird's helpers: the port's compat/sandbox/SandboxCuBit.cpp).
 *
 * Two sources, both what CuBit enforces:
 *  - every entry of the startup table its launcher installed (endpoints,
 *    network, publications, the kernel's "self" and "self-process", any
 *    kind), by binding name, kind, need and state;
 *  - every filesystem scope the filesystem service holds for it, its
 *    manifest's own and those its launcher delegated, with their rights,
 *    asked afresh on every call.
 * Not covered: capabilities that arrive later over IPC (introductions,
 * channels); and an endpoint is known by its binding name and kind, not by
 * the service role behind it.
 *
 * The numbers below are CuBit's wire codes (CuBit.Startup_Tables,
 * CuBit.File_Access); a kind this header does not name yet can still
 * appear, so a checker must refuse any entry it does not expect.
 * The Ada side is CuBit.Libc_Confinement (_Views: the layout, proved).
 */
#ifndef _CUBIT_CONFINEMENT_H
#define _CUBIT_CONFINEMENT_H
#include <stddef.h>
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif

enum {
	CUBIT_CONFINEMENT_MAX_CAPABILITIES = 40,   /* Startup_Tables.Maximum_Entries */
	CUBIT_CONFINEMENT_MAX_PLACES = 16,         /* File_Access.Maximum_Entries */
	CUBIT_CONFINEMENT_CAPABILITY_NAME_BYTES = 64,
	CUBIT_CONFINEMENT_PLACE_NAME_BYTES = 256,
};

/* Startup_Tables.Capability_Kind. */
enum cubit_capability_kind {
	CUBIT_CAPABILITY_ENDPOINT = 1,
	CUBIT_CAPABILITY_NOTIFICATION = 2,
	CUBIT_CAPABILITY_FRAMEBUFFER = 3,
	CUBIT_CAPABILITY_RENDER = 4,
	CUBIT_CAPABILITY_NETWORK = 5,
	CUBIT_CAPABILITY_DEVICE_MEMORY = 6,
	CUBIT_CAPABILITY_IO_PORTS = 7,
	CUBIT_CAPABILITY_INTERRUPT = 8,
	CUBIT_CAPABILITY_DMA = 9,
	CUBIT_CAPABILITY_SCHEDULING = 10,
	CUBIT_CAPABILITY_PROCESS = 11,
	CUBIT_CAPABILITY_RESOURCE = 12,
	CUBIT_CAPABILITY_FIRMWARE_SNAPSHOT = 13,
	CUBIT_CAPABILITY_ACPI_HARDWARE = 14,
	CUBIT_CAPABILITY_PUBLICATION = 15,
	CUBIT_CAPABILITY_PLATFORM_POWER = 16,
	CUBIT_CAPABILITY_TRACE = 17,
	CUBIT_CAPABILITY_TEST_CONSOLE = 18,
	CUBIT_CAPABILITY_VM_CREATE = 19,
	CUBIT_CAPABILITY_ENDPOINT_RECV = 20,
	CUBIT_CAPABILITY_MEMORY = 21,
};

/* Startup_Tables.Need and Entry_State. */
enum cubit_capability_need { CUBIT_CAPABILITY_REQUIRED = 1, CUBIT_CAPABILITY_OPTIONAL = 2 };
enum cubit_capability_state { CUBIT_CAPABILITY_GRANTED = 2, CUBIT_CAPABILITY_ABSENT = 3 };

/* File_Access's rights bits. */
enum cubit_place_rights {
	CUBIT_PLACE_READ = 1,
	CUBIT_PLACE_WRITE = 2,
	CUBIT_PLACE_EXECUTE = 4,
	CUBIT_PLACE_CREATE = 8,
};

/* The binding name is NUL-terminated within name. */
struct cubit_confinement_capability {
	uint8_t kind;
	uint8_t need;
	uint8_t state;
	uint8_t reserved;
	char name[CUBIT_CONFINEMENT_CAPABILITY_NAME_BYTES + 1];
};

/* A filesystem scope: a CuBit place name ("@system/ladybird"), NUL-terminated
 * within name, covering everything under it; an empty name is the whole
 * namespace (a bootstrap wildcard). */
struct cubit_confinement_place {
	uint8_t rights;
	char name[CUBIT_CONFINEMENT_PLACE_NAME_BYTES + 1];
};

struct cubit_confinement {
	uint32_t capability_count;
	uint32_t place_count;
	struct cubit_confinement_capability capabilities[CUBIT_CONFINEMENT_MAX_CAPABILITIES];
	struct cubit_confinement_place places[CUBIT_CONFINEMENT_MAX_PLACES];
};

/* The layout CuBit.Libc_Confinement_Views gives it: byte fields, no padding. */
#ifdef __cplusplus
#define CUBIT_CONFINEMENT_ASSERT static_assert
#else
#define CUBIT_CONFINEMENT_ASSERT _Static_assert
#endif
CUBIT_CONFINEMENT_ASSERT(sizeof(struct cubit_confinement_capability)
	== 4 + CUBIT_CONFINEMENT_CAPABILITY_NAME_BYTES + 1, "capability layout");
CUBIT_CONFINEMENT_ASSERT(sizeof(struct cubit_confinement_place)
	== 1 + CUBIT_CONFINEMENT_PLACE_NAME_BYTES + 1, "place layout");
CUBIT_CONFINEMENT_ASSERT(offsetof(struct cubit_confinement, places)
	== 2 * sizeof(uint32_t) + CUBIT_CONFINEMENT_MAX_CAPABILITIES * sizeof(struct cubit_confinement_capability),
	"confinement layout");
CUBIT_CONFINEMENT_ASSERT(sizeof(struct cubit_confinement)
	== offsetof(struct cubit_confinement, places)
	   + CUBIT_CONFINEMENT_MAX_PLACES * sizeof(struct cubit_confinement_place), "confinement size");
#undef CUBIT_CONFINEMENT_ASSERT

enum cubit_confinement_outcome {
	CUBIT_CONFINEMENT_READ = 0,
	CUBIT_CONFINEMENT_NO_STARTUP_TABLE = -1,
	/* No "filesystem" endpoint, or the service refused the question. */
	CUBIT_CONFINEMENT_NO_FILESYSTEM_PROFILE = -2,
	/* A profile entry this view cannot carry. */
	CUBIT_CONFINEMENT_MALFORMED_PROFILE = -3,
};

/* Fills *into; returns an outcome above. On anything but
 * CUBIT_CONFINEMENT_READ both counts are 0, which means "unknown", never
 * "holds nothing": a confining caller must refuse to run. */
int cubit_confinement_read(struct cubit_confinement *into);

#ifdef __cplusplus
}
#endif
#endif
