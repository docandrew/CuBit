/* tests/c-channels: helpers both programs share (verdicts to the kernel
 * console, whole messages over a channel with an explicit deadline).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef C_CHANNELS_COMMON_H
#define C_CHANNELS_COMMON_H
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <cubit/channels.h>
#include <cubit/debug.h>

/* The wait events keep their values: a macro of the same name (the share
 * argument once was CUBIT_CHANNEL_WRITABLE 1) made writers wait for data. */
_Static_assert(CUBIT_CHANNEL_READABLE == 1 && CUBIT_CHANNEL_WRITABLE == 2 && CUBIT_CHANNEL_MET == 4,
	       "<cubit/channels.h> wait events");

/* Every step gets this long; the headless run's own timeout is the bound. */
#define STEP_MS 20000

static int failures;

static inline void say(const char *who, const char *name, int ok)
{
	char line[256];
	int n = snprintf(line, sizeof line, "%s: %s %s\n", who, name, ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1) n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok) failures++;
}

/* All of length bytes, or a negative status. */
static inline long send_all(cubit_channel *c, const void *bytes, size_t length)
{
	const unsigned char *p = bytes;
	size_t done = 0;
	uint64_t deadline = cubit_channel_now() + STEP_MS;
	while (done < length) {
		long n = cubit_channel_send(c, p + done, length - done);
		if (n < 0) return n;
		if (n == 0) {
			int w = cubit_channel_wait(c, CUBIT_CHANNEL_WRITABLE, deadline);
			if (w < 0) return w;
		}
		done += (size_t)n;
	}
	return (long)done;
}

static inline long receive_all(cubit_channel *c, void *bytes, size_t length)
{
	unsigned char *p = bytes;
	size_t done = 0;
	uint64_t deadline = cubit_channel_now() + STEP_MS;
	while (done < length) {
		long n = cubit_channel_receive(c, p + done, length - done);
		if (n < 0) return n;
		if (n == 0) {
			int w = cubit_channel_wait(c, CUBIT_CHANNEL_READABLE, deadline);
			if (w < 0) return w;
		}
		done += (size_t)n;
	}
	return (long)done;
}

static inline uint32_t pattern_byte(uint32_t i) { return (i * 7u + 3u) % 251u; }

static inline uint32_t sum_bytes(const unsigned char *p, size_t n)
{
	uint32_t s = 0;
	for (size_t i = 0; i < n; i++) s = s * 31u + p[i];
	return s;
}

/* Commands (one byte) the parent sends its children's launch channels. */
enum {
	OP_PING = 'P',      /* -> "pong" */
	OP_BULK = 'B',      /* u32 length, bytes -> u32 sum */
	OP_SHARE = 'S',     /* u64 grant (one page) -> u32 sum of the page */
	OP_TICKET = 'T',    /* a ticket -> "hello-ticket" on it, then "ack!" back */
	OP_UP = 'U',        /* -> a ticket the child exported; "hello-up" on it */
	OP_SIBLING = 'I',   /* a ticket to a sibling -> "sibling!" over it */
	OP_EARLY = 'W',     /* a ticket to an end closed before the meeting -> 'w' */
	/* A ticket to a sibling; over that channel, the first child opens a
	 * new channel, exports it to its sibling (their launcher brokers the
	 * meeting) and streams STREAM_BYTES into it at once, as a pipe's pump
	 * does -> 'j' (or 'x'). */
	OP_SIBLING_STREAM = 'J',
	/* A ticket to a sibling, met while their launcher (the broker) is
	 * blocked in a long call -> u32 milliseconds the meeting took, then
	 * 'k' (or 'x'). */
	OP_SIBLING_BLOCKED = 'K',
	/* A ticket to a sibling; over that channel, the first child exports
	 * channels it closes at once (RequestServer's status socket shape):
	 * one with bytes, closed before its meeting, then CLOSE_ROUNDS closed
	 * the moment they are met -> 'c' (or 'x'). */
	OP_SIBLING_CLOSED = 'C',
	/* Child introduces a pair via launcher, imports first BEFORE sending
	 * second to its sibling (ServiceWorkerResponseBodySource pattern),
	 * plus same-process introduce+import of both ends -> 'd' (or 'x'). */
	OP_SIBLING_INTRODUCE = 'D',
};

/* Ends closed the moment they meet: each a chance to close before the
 * peer has mapped this end's half. */
#define CLOSE_ROUNDS 16

/* How long the launcher stays blocked while its children meet, and the
 * most their meeting may take meanwhile. */
#define BLOCKED_MS 3000u
#define BLOCKED_MEETING_MS 1000u

/* More than one ring, so the writer waits for its reader. */
#define STREAM_BYTES (1u << 20)
#endif
