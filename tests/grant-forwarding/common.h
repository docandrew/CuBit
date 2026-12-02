/* tests/grant-forwarding: what the three programs share (verdicts to the
 * kernel console, whole messages with an explicit deadline, the pages'
 * bytes and the commands).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef GRANT_FORWARDING_COMMON_H
#define GRANT_FORWARDING_COMMON_H
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <cubit/channels.h>
#include <cubit/debug.h>

/* Every step gets this long; the headless run's own timeout is the bound. */
#define STEP_MS 20000
#define PAGE_BYTES 4096

/* More forwards of one grant, each released, than the kernel lets live at
 * once (Memory_Grants.Loans.Maximum_Children). */
#define LIVE_CHILDREN_LIMIT 16
#define RELEASED_FORWARDS (LIVE_CHILDREN_LIMIT + 8)

static int failures;

static inline void say(const char *who, const char *name, int ok)
{
	char line[256];
	int n = snprintf(line, sizeof line, "%s: %s %s\n", who, name, ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1) n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok) failures++;
}

static inline int send_all(cubit_channel *c, const void *bytes, size_t length)
{
	const unsigned char *p = bytes;
	size_t done = 0;
	uint64_t deadline = cubit_channel_now() + STEP_MS;
	while (done < length) {
		long n = cubit_channel_send(c, p + done, length - done);
		if (n < 0) return 0;
		if (n == 0 && cubit_channel_wait(c, CUBIT_CHANNEL_WRITABLE, deadline) < 0) return 0;
		done += (size_t)n;
	}
	return 1;
}

static inline int receive_all(cubit_channel *c, void *bytes, size_t length)
{
	unsigned char *p = bytes;
	size_t done = 0;
	uint64_t deadline = cubit_channel_now() + STEP_MS;
	while (done < length) {
		long n = cubit_channel_receive(c, p + done, length - done);
		if (n < 0) return 0;
		if (n == 0 && cubit_channel_wait(c, CUBIT_CHANNEL_READABLE, deadline) < 0) return 0;
		done += (size_t)n;
	}
	return 1;
}

static inline unsigned char pattern_byte(uint32_t seed, uint32_t i) { return (unsigned char)((i * 7u + seed) % 251u); }

static inline uint32_t sum_bytes(const unsigned char *p, size_t n)
{
	uint32_t s = 0;
	for (size_t i = 0; i < n; i++) s = s * 31u + p[i];
	return s;
}

/* The origin's three pages, to the relay: forwardable and writable,
 * forwardable and read-only, and not forwardable. */
struct origin_grants { uint64_t forwardable_writable, forwardable_read_only, not_forwardable; };

/* The relay's commands to the reader (one byte, then a grant word). */
enum {
	OP_MAP = 'M',     /* -> struct map_answer; the reader keeps the mapping */
	OP_UNMAP = 'U',   /* -> 'u' once the reader gave the mapping back */
	OP_PASS_ON = 'P', /* -> 1 if the reader could pass the mapped grant on, else 0 */
	OP_DONE = 'D',    /* the reader reports and exits */
};

struct map_answer {
	uint32_t write_refused; /* mapping it writable was refused */
	uint32_t mapped;        /* mapping it read-only worked */
	uint32_t sum;           /* of the page's bytes, read-only */
};
#endif
