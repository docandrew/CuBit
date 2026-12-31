/*
 * CuBit libc: message channels between processes, and launching a program
 * with one (WEB-006; docs/data-plane.md, docs/capability-handles.md 4).
 * Copyright (C) 2026 Jon Andrew
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * A channel is two halves, one per end. Each half is a page of state and a
 * byte ring, owned and written only by its end and granted read-only to the
 * other (the producer owns: IPC-001). Every index read from the peer is
 * checked by the proved ring rules (CuBit.Channel_Rings), so a hostile peer
 * can only garble its own stream. Bytes move with no system call; an end
 * that sleeps is woken through a futex word of its peer's half (IPC-010),
 * and only when it said it sleeps. Ends in one process use private memory.
 *
 * Channels between processes meet at a broker: the launcher of one of them
 * (or of both). A program that takes part declares, in its manifest,
 *   (service "launcher" "launcher")       its way to its launcher, and
 *   (Request.Offerable_Self "self-offer") so its launcher can introduce it
 *                                         to its siblings (optional);
 * its launcher's libc answers the meeting at once (CuBit.Launcher_Endpoints).
 * No descriptor, socket or environment is involved, and nothing is
 * inherited: a child gets exactly the channel its launcher opened for it.
 *
 * Results: 0 or a byte count, else a negative cubit_channel_status.
 * Deadlines are absolute milliseconds of cubit_channel_now() or the named
 * CUBIT_CHANNEL_NOW and CUBIT_CHANNEL_FOREVER; there is no default.
 * Ends are not thread safe for one direction from two threads at once; one
 * reader and one writer may use an end concurrently, and any thread may
 * interrupt it.
 */
#ifndef _CUBIT_CHANNELS_H
#define _CUBIT_CHANNELS_H
#include <stddef.h>
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif

typedef struct cubit_channel cubit_channel;

enum cubit_channel_status {
	CUBIT_CHANNEL_ENDED = -1,        /* the peer closed its end or ended */
	CUBIT_CHANNEL_NO_MEMORY = -2,
	CUBIT_CHANNEL_REFUSED = -3,      /* the kernel or the broker refused */
	CUBIT_CHANNEL_TIMED_OUT = -4,
	CUBIT_CHANNEL_NO_LAUNCHER = -5,  /* no (service "launcher" "launcher") */
	CUBIT_CHANNEL_NOT_HERE = -6,     /* a ticket this process cannot meet */
	CUBIT_CHANNEL_INVALID = -7,      /* a malformed call */
	CUBIT_CHANNEL_INTERRUPTED = -8,  /* cubit_channel_interrupt */
};

#define CUBIT_CHANNEL_NOW 0ULL
#define CUBIT_CHANNEL_FOREVER UINT64_MAX
/* The clock deadlines are on (the kernel's monotonic milliseconds). */
uint64_t cubit_channel_now(void);

/* A new channel: *local is ready to use; *remote is its other end, not yet
 * anywhere. Give *remote to cubit_channel_attach (this process keeps it)
 * or to cubit_channel_export (another process takes it). */
int cubit_channel_open(cubit_channel **local, cubit_channel **remote);
/* Same as cubit_channel_open, but binds *local's wake notification to the
 * process poll notification so poll(2) wakes directly on peer activity. */
int cubit_channel_open_poll(cubit_channel **local, cubit_channel **remote);

/* Both ends of a new channel in this process, ready to use. */
int cubit_channel_pair(cubit_channel **first, cubit_channel **second);

/* The other end of cubit_channel_open, kept in this process. */
int cubit_channel_attach(cubit_channel *remote);

/* A ticket names one end of a channel waiting to be met at a broker. It is
 * bytes: send it in a message; whoever imports it holds that end. */
typedef struct cubit_channel_ticket { uint64_t words[3]; } cubit_channel_ticket;

/* remote (from cubit_channel_open, never attached) leaves this process: the
 * ticket is sent over via, and its importer meets this process's end there.
 * The broker is this process when via leads to one of its children, else
 * its launcher. remote is consumed. */
int cubit_channel_export(cubit_channel *remote, const cubit_channel *via,
			 cubit_channel_ticket *ticket);

/* Two ends to meet each other elsewhere: both tickets are this process's,
 * to send to two of its children (IPC::TransportHandle::create_pair). */
int cubit_channel_introduce(cubit_channel_ticket *first, cubit_channel_ticket *second);

/* The end a ticket names, here; waits for the meeting until deadline. */
int cubit_channel_import(const cubit_channel_ticket *ticket, cubit_channel **end,
			 uint64_t deadline);
/* Same as cubit_channel_import, bound to the process poll notification. */
int cubit_channel_import_poll(const cubit_channel_ticket *ticket, cubit_channel **end,
			      uint64_t deadline);
/* Arm or clear wait-notification event bits (CUBIT_CHANNEL_READABLE/WRITABLE)
 * for direct integration with poll(2). */
void cubit_channel_arm_wait(cubit_channel *end, unsigned events);

/* Direct channel-backed file descriptors (CuBit.Libc_Descriptors):
 * - cubit_fd_channel_import returns a lazy demand-driven read fd backed
 *   directly by a cubit_channel (meets & sends 1-byte 'G' on first poll/read).
 * - cubit_fd_bind_channel promotes a local pipe/socketpair's ring to write
 *   directly into local (draining any buffered bytes first); returns 0 on
 *   promotion, -1 if already bound, -2 if fd is not a local pipe/socketpair.
 * - cubit_fd_channel_ensure_started triggers demand start on a channel fd. */
int cubit_fd_channel_import(const cubit_channel_ticket *ticket, int flags);
int cubit_fd_bind_channel(int reader_fd, cubit_channel *local);
void cubit_fd_channel_ensure_started(int fd);

/* Bytes: as many as fit now (0: the ring is full), or what has arrived
 * (0: nothing yet). Never blocks. */
long cubit_channel_send(cubit_channel *end, const void *bytes, size_t length);
long cubit_channel_receive(cubit_channel *end, void *bytes, size_t maximum);
/* Bytes waiting to be received, and bytes that would fit. */
long cubit_channel_readable(cubit_channel *end);
long cubit_channel_writable(cubit_channel *end);

enum cubit_channel_events {
	CUBIT_CHANNEL_READABLE = 1,
	CUBIT_CHANNEL_WRITABLE = 2,
	/* The end has met its peer: memory can be shared on it (bytes can be
	 * sent before, into this end's own half). */
	CUBIT_CHANNEL_MET = 4,
};
/* Wait until one of events holds (returned as a set), the peer ends
 * (CUBIT_CHANNEL_ENDED, once nothing is left to receive), an interrupt
 * (CUBIT_CHANNEL_INTERRUPTED) or the deadline (CUBIT_CHANNEL_TIMED_OUT). */
int cubit_channel_wait(cubit_channel *end, unsigned events, uint64_t deadline);
/* Make the end's current or next wait return CUBIT_CHANNEL_INTERRUPTED. */
void cubit_channel_interrupt(cubit_channel *end);

/* The peer's process identity (this process's own for a pair). */
uint64_t cubit_channel_peer(const cubit_channel *end);

/* End the channel from this side: the peer sees CUBIT_CHANNEL_ENDED after
 * what was sent. The end is freed. */
void cubit_channel_close(cubit_channel *end);

/* The writable argument of the calls below. Its own names: the wait
 * events above are CUBIT_CHANNEL_READABLE and CUBIT_CHANNEL_WRITABLE. */
enum cubit_channel_access {
	CUBIT_CHANNEL_SHARE_READ_ONLY = 0,
	CUBIT_CHANNEL_SHARE_WRITABLE = 1,
};

/* Shared memory to the end's peer (one grant per recipient): pages pages
 * at address, which this process owns, read-only or writable for the
 * peer. *grant is the word the peer maps with cubit_channel_map. */
int cubit_channel_share(cubit_channel *end, void *address, size_t pages, int writable,
			uint64_t *grant);
/* The same, and the peer may pass it on once (cubit_channel_derive): what
 * it passes on cannot be passed on again, nor cover more pages or allow
 * writing when this share does not. */
int cubit_channel_share_forwardable(cubit_channel *end, void *address, size_t pages,
				    int writable, uint64_t *grant);
/* Pass on a forwardable grant this process received and has mapped: a
 * child of it, the first pages pages, to end's peer, which maps *child
 * with cubit_channel_map. Read-only unless writable, and writable only if
 * the received grant is. The child lives until cubit_channel_unshare(child)
 * and the peer's cubit_channel_unmap (or its exit), whichever is later;
 * a received grant has at most 16 children alive at once. */
int cubit_channel_derive(cubit_channel *end, uint64_t received, size_t pages, int writable,
			 uint64_t *child);
/* Map a grant the peer of end shared; writable as it was shared. */
int cubit_channel_map(cubit_channel *end, uint64_t grant, size_t pages, int writable,
		      void **address);
/* Give a mapping back, and take a share back from the peer. */
int cubit_channel_unmap(uint64_t grant);
int cubit_channel_unshare(uint64_t grant);

/* ---- Launching a program with a channel (CuBit.Launching) ---------------- */

/* A launched child: one life (identity) and procmgr's handle on it. */
typedef struct cubit_child { uint64_t identity; uint64_t handle; uint64_t rights; } cubit_child;

/* Start program (a manifest name this program may launch) with argv
 * strings (argv[0] first, NULL-terminated; only what its manifest maps),
 * the places delegated to it (a CuBit.Launch_Grants region, or none) and
 * its typed parameter value (the canonical CCL text of its declared
 * record; NULL for none). *channel is this program's end of the child's
 * launch channel, which the child takes with cubit_channel_launcher. An
 * errno value on refusal, else 0. */
int cubit_launch(const char *program, char *const argv[],
		 const unsigned char *places, size_t places_length,
		 const char *parameters, size_t parameters_length,
		 cubit_child *child, cubit_channel **channel);

/* Parent's pid_t for this identity, or 0 once collected. Use the returned
 * value with waitpid/kill. It may differ from getpid() in the child if an
 * older, uncollected child still owns the same short PID. */
int cubit_child_pid(const cubit_child *child);

/* In the launched program: its end of its launch channel. */
int cubit_channel_launcher(cubit_channel **end, uint64_t deadline);

enum cubit_child_state {
	CUBIT_CHILD_RUNNING = 1,
	CUBIT_CHILD_EXITED = 2,   /* exited with *code */
	CUBIT_CHILD_STOPPED = 3,  /* killed, faulted, or its main thread ended */
};
/* The child's state, waiting for its end until deadline (NOW: look). */
int cubit_child_wait(const cubit_child *child, uint64_t deadline, long *code);
/* Ask it to stop (a Stop control message), or end it now. 0 or an errno. */
int cubit_child_request_stop(const cubit_child *child);
int cubit_child_kill(const cubit_child *child);

#ifdef __cplusplus
}
#endif
#endif
