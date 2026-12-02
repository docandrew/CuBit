/* tests/c-udp (NET-002): connected UDP sockets from C over netstack's
 * datagram channels, against the host's echo peer (echo.py): round trips
 * in both socket families, batches (sendmmsg/recvmmsg) that cost at most
 * one wakeup of netstack each, readiness under a flood, and every datagram
 * netstack could not keep counted, never dropped silently.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <netdb.h>
#include <errno.h>
#include <netinet/in.h>
#include <poll.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/socket.h>
#include <unistd.h>
#include <cubit/debug.h>
#include <cubit/net.h>

#define PEER_PORT 18491
#define OUT_OF_SCOPE_PORT 18492
#define BATCH 64
#define FLOOD_COUNT 1000
#define FLOOD_BYTES 100
#define POLL_MS 5000
/* What one datagram may carry (an unfragmented IPv4 datagram's payload). */
#define DATAGRAM_MAXIMUM 1472

static int failures;

static void say(const char *name, int ok)
{
	char line[256];
	int n = snprintf(line, sizeof line, "udp-check: %s %s\n", name, ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1) n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok) failures++;
}

static struct sockaddr_in peer4(unsigned short port)
{
	struct sockaddr_in a;
	memset(&a, 0, sizeof a);
	a.sin_family = AF_INET;
	a.sin_port = htons(port);
	inet_pton(AF_INET, "10.0.2.2", &a.sin_addr);
	return a;
}

static int readable(int fd, int ms)
{
	struct pollfd p = { .fd = fd, .events = POLLIN };
	return poll(&p, 1, ms) == 1 && (p.revents & POLLIN);
}

/* A datagram out and its echo back, the same bytes. */
static int round_trip(int fd, const char *text)
{
	char back[64];
	size_t length = strlen(text);
	if (send(fd, text, length, 0) != (ssize_t)length) return 0;
	if (!readable(fd, POLL_MS)) return 0;
	ssize_t got = recv(fd, back, sizeof back, 0);
	return got == (ssize_t)length && memcmp(back, text, length) == 0;
}

static void ipv4(void)
{
	int fd = socket(AF_INET, SOCK_DGRAM, 0);
	say("an AF_INET datagram socket", fd >= 0);
	struct sockaddr_in a = peer4(PEER_PORT);
	say("connect to the scope's peer", connect(fd, (struct sockaddr *)&a, sizeof a) == 0);
	say("a datagram round trip", round_trip(fd, "hello over udp"));

	struct sockaddr_in back;
	socklen_t length = sizeof back;
	say("getpeername names the peer",
	    getpeername(fd, (struct sockaddr *)&back, &length) == 0 && length == sizeof back &&
	    back.sin_family == AF_INET && back.sin_port == htons(PEER_PORT) &&
	    back.sin_addr.s_addr == a.sin_addr.s_addr);
	length = sizeof back;
	say("getsockname names an ephemeral port",
	    getsockname(fd, (struct sockaddr *)&back, &length) == 0 &&
	    ntohs(back.sin_port) >= 49152);
	int type = 0;
	socklen_t type_length = sizeof type;
	say("SO_TYPE is SOCK_DGRAM",
	    getsockopt(fd, SOL_SOCKET, SO_TYPE, &type, &type_length) == 0 && type == SOCK_DGRAM);

	/* Too long for one unfragmented datagram: refused whole, never cut. */
	static char large[DATAGRAM_MAXIMUM + 1];
	errno = 0;
	say("a datagram over the maximum is EMSGSIZE",
	    send(fd, large, sizeof large, 0) == -1 && errno == EMSGSIZE);
	say("one at the maximum goes", send(fd, large, DATAGRAM_MAXIMUM, 0) == DATAGRAM_MAXIMUM);
	char small[16];
	say("its echo arrives", readable(fd, POLL_MS));
	struct iovec v = { .iov_base = small, .iov_len = sizeof small };
	struct msghdr m = { .msg_iov = &v, .msg_iovlen = 1 };
	ssize_t got = recvmsg(fd, &m, MSG_TRUNC);
	say("a truncated receive says how long it was (MSG_TRUNC)",
	    got == DATAGRAM_MAXIMUM && (m.msg_flags & MSG_TRUNC));
	errno = 0;
	say("nothing more waits (EAGAIN)",
	    recv(fd, small, sizeof small, MSG_DONTWAIT) == -1 && errno == EAGAIN);
	close(fd);

	/* Outside every scope it holds: refused before anything is sent. */
	fd = socket(AF_INET, SOCK_DGRAM, 0);
	a = peer4(OUT_OF_SCOPE_PORT);
	errno = 0;
	say("a peer outside the scope is EACCES",
	    connect(fd, (struct sockaddr *)&a, sizeof a) == -1 && errno == EACCES);
	close(fd);

	/* An address in no scope (once a name placeholder: there are none
	 * now): refused before anything is sent. */
	struct sockaddr_in elsewhere = peer4(PEER_PORT);
	inet_pton(AF_INET, "100.100.0.7", &elsewhere.sin_addr);
	fd = socket(AF_INET, SOCK_DGRAM, 0);
	errno = 0;
	say("a datagram connect to an address in no scope is EACCES",
	    connect(fd, (struct sockaddr *)&elsewhere, sizeof elsewhere) == -1 && errno == EACCES);
	close(fd);

	/* sendto on an unconnected socket connects it (one peer, the scope's). */
	fd = socket(AF_INET, SOCK_DGRAM, 0);
	a = peer4(PEER_PORT);
	say("sendto connects an unconnected socket",
	    sendto(fd, "via sendto", 10, 0, (struct sockaddr *)&a, sizeof a) == 10);
	char text[16];
	struct sockaddr_in from;
	socklen_t from_length = sizeof from;
	got = readable(fd, POLL_MS) ? recvfrom(fd, text, sizeof text, 0, (struct sockaddr *)&from, &from_length) : -1;
	say("recvfrom names the peer",
	    got == 10 && memcmp(text, "via sendto", 10) == 0 && from.sin_port == htons(PEER_PORT));
	close(fd);
}

static void ipv6_mapped(void)
{
	int fd = socket(AF_INET6, SOCK_DGRAM, 0);
	say("an AF_INET6 datagram socket", fd >= 0);
	struct sockaddr_in6 a;
	memset(&a, 0, sizeof a);
	a.sin6_family = AF_INET6;
	a.sin6_port = htons(PEER_PORT);
	inet_pton(AF_INET6, "::ffff:10.0.2.2", &a.sin6_addr);
	say("connect to the peer as ::ffff:10.0.2.2", connect(fd, (struct sockaddr *)&a, sizeof a) == 0);
	say("a round trip over the AF_INET6 socket", round_trip(fd, "hello as ipv6"));
	struct sockaddr_in6 back;
	socklen_t length = sizeof back;
	say("getpeername answers in the socket's family",
	    getpeername(fd, (struct sockaddr *)&back, &length) == 0 && length == sizeof back &&
	    back.sin6_family == AF_INET6 && memcmp(&back.sin6_addr, &a.sin6_addr, 16) == 0);
	close(fd);
}

static void batches(void)
{
	int fd = socket(AF_INET, SOCK_DGRAM, 0);
	struct sockaddr_in a = peer4(PEER_PORT);
	connect(fd, (struct sockaddr *)&a, sizeof a);
	struct cubit_socket_counters before, after;
	cubit_socket_counters(fd, &before);

	static char out[BATCH][32], in[BATCH][32];
	struct mmsghdr messages[BATCH];
	struct iovec vectors[BATCH][2];
	memset(messages, 0, sizeof messages);
	for (int i = 0; i < BATCH; i++) {
		/* Two vectors each: gathered into one datagram. */
		int n = snprintf(out[i], sizeof out[i], "batch %02d", i);
		vectors[i][0] = (struct iovec){ .iov_base = out[i], .iov_len = 6 };
		vectors[i][1] = (struct iovec){ .iov_base = out[i] + 6, .iov_len = (size_t)n - 6 };
		messages[i].msg_hdr.msg_iov = vectors[i];
		messages[i].msg_hdr.msg_iovlen = 2;
	}
	int sent = sendmmsg(fd, messages, BATCH, 0);
	cubit_socket_counters(fd, &after);
	say("sendmmsg sends the whole batch", sent == BATCH && messages[BATCH - 1].msg_len == 8);
	{
		char line[128];
		snprintf(line, sizeof line, "batch: %lu sent, %lu kicks", (unsigned long)(after.datagrams_sent - before.datagrams_sent),
		         (unsigned long)(after.kicks - before.kicks));
		say(line, 1);
	}
	say("a batch wakes netstack at most once",
	    after.datagrams_sent - before.datagrams_sent == BATCH && after.kicks - before.kicks <= 1);

	int received = 0;
	memset(messages, 0, sizeof messages);
	for (int i = 0; i < BATCH; i++) {
		vectors[i][0] = (struct iovec){ .iov_base = in[i], .iov_len = sizeof in[i] };
		messages[i].msg_hdr.msg_iov = vectors[i];
		messages[i].msg_hdr.msg_iovlen = 1;
	}
	while (received < BATCH && readable(fd, POLL_MS)) {
		int n = recvmmsg(fd, messages + received, BATCH - received, MSG_DONTWAIT, NULL);
		if (n <= 0) break;
		received += n;
	}
	int in_order = received == BATCH;
	for (int i = 0; in_order && i < BATCH; i++)
		in_order = messages[i].msg_len == 8 && memcmp(in[i], out[i], 8) == 0;
	say("recvmmsg takes the echoes back, whole and in order", in_order);
	close(fd);
}

/* The peer floods while nobody reads: what the receive ring cannot hold is
 * counted by netstack, and what was kept arrives; together, every one. */
static void flood(void)
{
	int fd = socket(AF_INET, SOCK_DGRAM, 0);
	struct sockaddr_in a = peer4(PEER_PORT);
	connect(fd, (struct sockaddr *)&a, sizeof a);
	struct cubit_socket_counters before, after;
	cubit_socket_counters(fd, &before);
	char command[32];
	int n = snprintf(command, sizeof command, "FLOOD %d %d", FLOOD_COUNT, FLOOD_BYTES);
	send(fd, command, (size_t)n, 0);
	/* Let the flood land unread: the host paces it (echo.py). */
	sleep(3);
	int kept = 0, done = 0;
	char buffer[2048];
	for (;;) {
		if (!readable(fd, POLL_MS)) break;
		ssize_t got = recv(fd, buffer, sizeof buffer, 0);
		if (got >= 10 && memcmp(buffer, "FLOOD-DONE", 10) == 0) { done = 1; continue; }
		if (got == FLOOD_BYTES) kept++;
		if (done) {
			struct pollfd p = { .fd = fd, .events = POLLIN };
			if (poll(&p, 1, 0) == 0) break;
		}
	}
	cubit_socket_counters(fd, &after);
	unsigned dropped = after.received_dropped - before.received_dropped;
	char line[128];
	snprintf(line, sizeof line, "flood: %d kept, %u counted dropped of %d", kept, dropped, FLOOD_COUNT);
	say(line, 1);
	say("some of the flood was dropped (the ring overflowed)", dropped > 0);
	/* The FLOOD-DONE marker came last, into a full ring: it is either kept
	 * or one of the counted drops. */
	say("kept and counted dropped account for every datagram",
	    (unsigned)kept + dropped == FLOOD_COUNT + (done ? 0u : 1u));
	say("readiness ends with the ring empty", !readable(fd, 0));
	send(fd, "BYE", 3, 0);
	close(fd);
}

/* getaddrinfo through netstack's resolver (RESOLVE): real addresses, and
 * a name's binding never authorizes a local address. QEMU's DNS (10.0.2.3)
 * forwards to the host's resolver: ".invalid" is NXDOMAIN (RFC 6761), and
 * a ".localhost" name is answered locally by systemd-resolved. */
static void names(void)
{
	struct addrinfo hints = { .ai_family = AF_INET, .ai_socktype = SOCK_STREAM };
	struct addrinfo *found = NULL;
	say("getaddrinfo of a .invalid name is EAI_NONAME",
	    getaddrinfo("no-such-name.invalid", "443", &hints, &found) == EAI_NONAME);
	int r = getaddrinfo("cubit-test.localhost", "443", &hints, &found);
	if (r == EAI_NONAME) {
		say("getaddrinfo of a .localhost name (the host's resolver does not answer it: skipped)", 1);
		return;
	}
	struct sockaddr_in *a = found ? (struct sockaddr_in *)found->ai_addr : NULL;
	say("getaddrinfo gives a real address (127.0.0.1), resolved by netstack",
	    r == 0 && a && a->sin_family == AF_INET && ntohl(a->sin_addr.s_addr) == 0x7F000001);
	if (r == 0) {
		int fd = socket(AF_INET, SOCK_STREAM, 0);
		errno = 0;
		say("a name never authorizes a local address (no rebinding)",
		    connect(fd, found->ai_addr, found->ai_addrlen) == -1);
		close(fd);
		freeaddrinfo(found);
	}
}

int main(void)
{
	ipv4();
	names();
	ipv6_mapped();
	batches();
	flood();
	if (failures == 0) {
		static const char pass[] = "TEST: PASS c-udp\n";
		cubit_debug_write(pass, sizeof pass - 1);
	}
	return failures == 0 ? 0 : 1;
}
