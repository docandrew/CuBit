/* <cubit/net.h>: what a CuBit network socket can tell its program beyond
 * POSIX (NET-002). Visibility: netstack never drops a datagram without a
 * count, and this is where a program reads the counts for one socket.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef CUBIT_NET_H
#define CUBIT_NET_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

struct cubit_socket_counters {
	/* Datagrams this socket put into its send ring and took from its
	 * receive ring (zero for a stream socket). */
	uint64_t datagrams_sent;
	uint64_t datagrams_received;
	/* Wakeups of netstack this socket asked for (KICKs): a batch costs at
	 * most one. */
	uint64_t kicks;
	/* netstack's counts for the socket's channel: datagrams it dropped
	 * because the receive ring was full, and datagrams from the send ring
	 * it could not send (longer than one unfragmented datagram, or whose
	 * next hop never answered). They wrap at 2**32. */
	uint32_t received_dropped;
	uint32_t send_dropped;
};

/* The counts for socket fd: 0, or -1 with errno (EBADF, ENOTSOCK). */
int cubit_socket_counters(int fd, struct cubit_socket_counters *counters);

#ifdef __cplusplus
}
#endif

#endif
