/* tests/c-channels: two C processes exchange messages, shared memory and
 * channels over <cubit/channels.h>. This program launches channels-child
 * twice (cubit_launch) and drives them over their launch channels:
 *   ping; a 1 MiB message (rings wrap, flow control); a shared page;
 *   a channel it opens and exports to a child (it is the broker);
 *   a channel a child opens and exports to it (the child's meeting thread);
 *   a channel between the two children, which it introduces;
 *   a stream one child opens to the other over that, which it brokers;
 *   ends one child closes before, or the moment, they meet the other;
 *   two children meeting while it is blocked in a long call (write() on a
 *   full socket pair nobody reads for BLOCKED_MS);
 *   a replacement for the second child, launched after it ended, meeting
 *   the first (a Hub's new WebContent meeting a running RequestServer);
 *   kill(2) of a child it launched, and of a process it did not;
 *   the ends of the launch channels, and both children's exits.
 * Verdicts go to the kernel console; the last line is C-CHANNELS: PASS or
 * C-CHANNELS: FAIL.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <time.h>
#include <unistd.h>
#include "common.h"

static const char *who = "c-channels";

/* The reader of the socket pair the main thread blocks on: nothing for
 * BLOCKED_MS, then everything, then the end. */
static void *drain_late(void *argument)
{
	int fd = *(int *)argument;
	struct timespec pause = {BLOCKED_MS / 1000u, (long)(BLOCKED_MS % 1000u) * 1000000L};
	char sink[4096];
	nanosleep(&pause, 0);
	while (read(fd, sink, sizeof sink) > 0) {
	}
	close(fd);
	return 0;
}

/* Block in write() on a socket pair until drain_late reads it: true when
 * every byte went and the call lasted BLOCKED_MS or more. */
static int block_in_write(void)
{
	enum { BLOCK_BYTES = 4u << 20 };
	int ends[2];
	pthread_t reader;
	unsigned char *bytes = calloc(1, BLOCK_BYTES);
	if (!bytes || socketpair(AF_LOCAL, SOCK_STREAM, 0, ends) != 0) return 0;
	if (pthread_create(&reader, 0, drain_late, &ends[1]) != 0) return 0;
	uint64_t began = cubit_channel_now();
	size_t done = 0;
	while (done < BLOCK_BYTES) {
		ssize_t n = write(ends[0], bytes + done, BLOCK_BYTES - done);
		if (n <= 0) break;
		done += (size_t)n;
	}
	uint64_t lasted = cubit_channel_now() - began;
	close(ends[0]);
	pthread_join(reader, 0);
	free(bytes);
	return done == BLOCK_BYTES && lasted >= BLOCKED_MS;
}

/* Concurrent wait regression test: reader thread blocks in
 * cubit_channel_wait(READABLE) while another thread calls
 * cubit_channel_wait(MET) (which used to clobber Off_Wait_Mask to 0) and
 * concurrently tests simultaneous READABLE + WRITABLE waits on a full ring. */
struct concurrent_wait_ctx {
	cubit_channel *end;
	int rounds;
	int ok;
};

static void *concurrent_wait_reader(void *argument)
{
	struct concurrent_wait_ctx *ctx = (struct concurrent_wait_ctx *)argument;
	ctx->ok = 1;
	for (int i = 0; i < ctx->rounds; i++) {
		int w = cubit_channel_wait(ctx->end, CUBIT_CHANNEL_READABLE,
					   cubit_channel_now() + 5000);
		if (w <= 0 || !(w & CUBIT_CHANNEL_READABLE)) {
			ctx->ok = 0;
			return 0;
		}
		unsigned char b = 0;
		if (cubit_channel_receive(ctx->end, &b, 1) != 1 || b != (unsigned char)(i + 1)) {
			ctx->ok = 0;
			return 0;
		}
	}
	return 0;
}

static void *concurrent_wait_writer(void *argument)
{
	struct concurrent_wait_ctx *ctx = (struct concurrent_wait_ctx *)argument;
	int w = cubit_channel_wait(ctx->end, CUBIT_CHANNEL_WRITABLE,
				   cubit_channel_now() + 5000);
	ctx->ok = (w > 0 && (w & CUBIT_CHANNEL_WRITABLE));
	return 0;
}

static int test_concurrent_waits(void)
{
	cubit_channel *a = 0, *b = 0;
	if (cubit_channel_pair(&a, &b) != 0)
		return 0;

	/* Part 1: 5 rounds of reader sleeping on READABLE, writer calling
	 * cubit_channel_wait(MET) on the same end, then peer sending 1 byte.
	 * Without per-event refcounting this stalls 5 * 200ms = 1000ms+. */
	struct concurrent_wait_ctx rctx = {a, 5, 0};
	pthread_t reader;
	if (pthread_create(&reader, 0, concurrent_wait_reader, &rctx) != 0) {
		cubit_channel_close(a);
		cubit_channel_close(b);
		return 0;
	}
	uint64_t t0 = cubit_channel_now();
	struct timespec pause = {0, 5 * 1000 * 1000L}; /* 5 ms */
	int met_ok = 1;
	for (int i = 0; i < 5; i++) {
		nanosleep(&pause, 0);
		int m = cubit_channel_wait(a, CUBIT_CHANNEL_MET, cubit_channel_now() + 1000);
		if (m <= 0 || !(m & CUBIT_CHANNEL_MET))
			met_ok = 0;
		unsigned char v = (unsigned char)(i + 1);
		if (cubit_channel_send(b, &v, 1) != 1)
			met_ok = 0;
	}
	pthread_join(reader, 0);
	uint64_t met_elapsed = cubit_channel_now() - t0;

	/* Part 2: fill a->b ring completely, sleep reader on a(READABLE) and
	 * writer on a(WRITABLE) simultaneously, then drain b and send 1 byte
	 * from b->a after 10ms; both waiters must wake promptly (< 180ms). */
	unsigned char chunk[4096];
	memset(chunk, 0x5a, sizeof chunk);
	while (cubit_channel_send(a, chunk, sizeof chunk) > 0) {
	}
	struct concurrent_wait_ctx rctx2 = {a, 1, 0};
	struct concurrent_wait_ctx wctx2 = {a, 1, 0};
	pthread_t reader2, writer2;
	int dual_ok = 0;
	uint64_t dual_elapsed = 9999;
	if (pthread_create(&reader2, 0, concurrent_wait_reader, &rctx2) == 0) {
		if (pthread_create(&writer2, 0, concurrent_wait_writer, &wctx2) == 0) {
			uint64_t t1 = cubit_channel_now();
			struct timespec pause10 = {0, 10 * 1000 * 1000L};
			nanosleep(&pause10, 0);
			/* Drain b to wake a's WRITABLE waiter, then send 1 byte to wake READABLE. */
			(void)cubit_channel_receive(b, chunk, sizeof chunk);
			unsigned char one = 1;
			(void)cubit_channel_send(b, &one, 1);
			pthread_join(writer2, 0);
			pthread_join(reader2, 0);
			dual_elapsed = cubit_channel_now() - t1;
			dual_ok = rctx2.ok && wctx2.ok && dual_elapsed < 180;
		} else {
			cubit_channel_interrupt(a);
			pthread_join(reader2, 0);
		}
	}

	cubit_channel_close(a);
	cubit_channel_close(b);
	{
		char line[160];
		int n = snprintf(line, sizeof line,
				 "%s: concurrent wait met=%llums dual=%llums\n", who,
				 (unsigned long long)met_elapsed,
				 (unsigned long long)dual_elapsed);
		cubit_debug_write(line, (size_t)n);
	}
	return rctx.ok && met_ok && met_elapsed < 180 && dual_ok;
}

static int command(cubit_channel *c, unsigned char op)
{
	return send_all(c, &op, 1) == 1;
}

int main(void)
{
	cubit_child first_child, second_child;
	cubit_channel *first = 0, *second = 0;
	char *first_argv[] = {"channels-child.app", "first", 0};
	char *second_argv[] = {"channels-child.app", "second", 0};
	int launched = cubit_launch("channels-child.app", first_argv, 0, 0, 0, 0, &first_child, &first) == 0 &&
		       cubit_launch("channels-child.app", second_argv, 0, 0, 0, 0, &second_child, &second) == 0;
	say(who, "launches two children, each with a launch channel", launched);
	say(who, "each child has a pid", launched && cubit_child_pid(&first_child) > 0 &&
	    cubit_child_pid(&second_child) > 0 && cubit_child_pid(&first_child) != cubit_child_pid(&second_child));
	if (!launched) goto done;

	/* Messages. */
	char pong[4] = {0};
	say(who, "a message reaches the child and its answer comes back",
	    command(first, OP_PING) && receive_all(first, pong, 4) == 4 && memcmp(pong, "pong", 4) == 0);
	say(who, "concurrent READABLE + MET/WRITABLE waits on one end never lose wakeups",
	    test_concurrent_waits());

	uint32_t length = 1u << 20;
	unsigned char *bulk = malloc(length);
	for (uint32_t i = 0; bulk && i < length; i++) bulk[i] = (unsigned char)pattern_byte(i);
	uint32_t sum = 0;
	say(who, "1 MiB through a 256 KiB ring arrives whole and in order",
	    bulk && command(first, OP_BULK) && send_all(first, &length, sizeof length) == sizeof length &&
	    send_all(first, bulk, length) == (long)length &&
	    receive_all(first, &sum, sizeof sum) == sizeof sum && sum == sum_bytes(bulk, length));
	free(bulk);

	/* Shared memory: a grant to the channel's peer. */
	unsigned char *page = mmap(0, 4096, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	uint64_t grant = 0;
	int shared = page != MAP_FAILED;
	for (uint32_t i = 0; shared && i < 4096; i++) page[i] = (unsigned char)pattern_byte(i + 11);
	shared = shared && cubit_channel_share(first, page, 1, 0, &grant) == 0;
	say(who, "a page is shared with the child read-only", shared);
	sum = 0;
	say(who, "the child reads the shared page's bytes",
	    shared && command(first, OP_SHARE) && send_all(first, &grant, sizeof grant) == sizeof grant &&
	    receive_all(first, &sum, sizeof sum) == sizeof sum && sum == sum_bytes(page, 4096));
	if (shared) cubit_channel_unshare(grant);

	/* A channel this program opens and hands down (it is the broker). */
	cubit_channel *local = 0, *remote = 0;
	cubit_channel_ticket ticket;
	char greeting[12] = {0}, done_byte = 0;
	int exported = cubit_channel_open(&local, &remote) == 0 &&
		       cubit_channel_export(remote, first, &ticket) == 0;
	say(who, "a channel it opens exports to its child", exported);
	if (exported) {
		say(who, "the child's import meets it and carries the child's bytes",
		    command(first, OP_TICKET) && send_all(first, &ticket, sizeof ticket) == sizeof ticket &&
		    receive_all(local, greeting, 12) == 12 && memcmp(greeting, "hello-ticket", 12) == 0 &&
		    send_all(local, "ack!", 4) == 4 &&
		    receive_all(first, &done_byte, 1) == 1 && done_byte == 't');
		cubit_channel_close(local);
	}

	/* An end closed before its peer met it: its bytes and its end still arrive. */
	cubit_channel *early = 0, *early_remote = 0;
	char early_done = 0;
	int early_ok = cubit_channel_open(&early, &early_remote) == 0 &&
		       cubit_channel_export(early_remote, first, &ticket) == 0 &&
		       send_all(early, "early", 5) == 5;
	if (early) cubit_channel_close(early);
	say(who, "an end closed before the meeting is met by the child, which gets its bytes",
	    early_ok && command(first, OP_EARLY) && send_all(first, &ticket, sizeof ticket) == sizeof ticket &&
	    receive_all(first, &early_done, 1) == 1 && early_done == 'w');

	/* A channel the child opens and hands up. */
	cubit_channel *up = 0;
	char hello[8] = {0};
	int imported = command(first, OP_UP) && receive_all(first, &ticket, sizeof ticket) == sizeof ticket &&
		       cubit_channel_import(&ticket, &up, cubit_channel_now() + STEP_MS) == 0;
	say(who, "a channel its child exported imports here", imported);
	say(who, "bytes the child wrote before the meeting arrive",
	    imported && receive_all(up, hello, 8) == 8 && memcmp(hello, "hello-up", 8) == 0);
	if (up) cubit_channel_close(up);

	/* Two children introduced to each other. */
	cubit_channel_ticket to_first, to_second;
	char first_said = 0, second_said = 0;
	int introduced = cubit_channel_introduce(&to_first, &to_second) == 0;
	say(who, "it introduces its two children", introduced);
	say(who, "the siblings meet and exchange bytes directly",
	    introduced && command(first, OP_SIBLING) && send_all(first, &to_first, sizeof to_first) > 0 &&
	    command(second, OP_SIBLING) && send_all(second, &to_second, sizeof to_second) > 0 &&
	    receive_all(second, &second_said, 1) == 1 && second_said == 'i' &&
	    receive_all(first, &first_said, 1) == 1 && first_said == 'i');

	/* A stream between the siblings, opened after both run: one exports it
	 * to the other over their introduced channel, and this program (their
	 * launcher) brokers the meeting (RequestServer's response body to
	 * WebContent). */
	char first_streamed = 0, second_streamed = 0;
	introduced = cubit_channel_introduce(&to_first, &to_second) == 0;
	say(who, "a sibling's stream to its sibling, opened over their channel, is met and carried",
	    introduced && command(first, OP_SIBLING_STREAM) && send_all(first, &to_first, sizeof to_first) > 0 &&
	    command(second, OP_SIBLING_STREAM) && send_all(second, &to_second, sizeof to_second) > 0 &&
	    receive_all(second, &second_streamed, 1) == 1 && second_streamed == 'j' &&
	    receive_all(first, &first_streamed, 1) == 1 && first_streamed == 'j');

	/* Ends a sibling closes at once (RequestServer's status socket): before
	 * their meeting, and the moment they are met. */
	char first_closed = 0, second_closed = 0;
	introduced = cubit_channel_introduce(&to_first, &to_second) == 0;
	say(who, "ends a sibling closes before or right as they meet reach its sibling",
	    introduced && command(first, OP_SIBLING_CLOSED) && send_all(first, &to_first, sizeof to_first) > 0 &&
	    command(second, OP_SIBLING_CLOSED) && send_all(second, &to_second, sizeof to_second) > 0 &&
	    receive_all(second, &second_closed, 1) == 1 && second_closed == 'c' &&
	    receive_all(first, &first_closed, 1) == 1 && first_closed == 'c');

	/* Child-initiated introduce + immediate import of first before sending
	 * second to its sibling (ServiceWorkerResponseBodySource pattern). */
	char first_intro = 0, second_intro = 0;
	introduced = cubit_channel_introduce(&to_first, &to_second) == 0;
	say(who, "child-initiated introduce + immediate import completes without blocking",
	    introduced && command(first, OP_SIBLING_INTRODUCE) && send_all(first, &to_first, sizeof to_first) > 0 &&
	    command(second, OP_SIBLING_INTRODUCE) && send_all(second, &to_second, sizeof to_second) > 0 &&
	    receive_all(second, &second_intro, 1) == 1 && second_intro == 'd' &&
	    receive_all(first, &first_intro, 1) == 1 && first_intro == 'd');

	/* Two children meet while this program, their broker, is blocked in a
	 * long call: the meeting must not wait for it (no process stalls
	 * others). */
	uint32_t first_took = UINT32_MAX, second_took = UINT32_MAX;
	char first_blocked = 0, second_blocked = 0;
	introduced = cubit_channel_introduce(&to_first, &to_second) == 0 &&
		     command(first, OP_SIBLING_BLOCKED) && send_all(first, &to_first, sizeof to_first) > 0 &&
		     command(second, OP_SIBLING_BLOCKED) && send_all(second, &to_second, sizeof to_second) > 0;
	say(who, "it stays blocked in write() on a full socket pair while its children meet",
	    introduced && block_in_write());
	int blocked_ok = introduced &&
		receive_all(first, &first_took, sizeof first_took) == sizeof first_took &&
		receive_all(first, &first_blocked, 1) == 1 && first_blocked == 'k' &&
		receive_all(second, &second_took, sizeof second_took) == sizeof second_took &&
		receive_all(second, &second_blocked, 1) == 1 && second_blocked == 'k';
	{
		char line[128];
		int n = snprintf(line, sizeof line, "%s: meetings while blocked took %u and %u ms\n", who,
				 first_took, second_took);
		cubit_debug_write(line, (size_t)n);
	}
	say(who, "its children meet while it is blocked, each within BLOCKED_MEETING_MS",
	    blocked_ok && first_took < BLOCKED_MEETING_MS && second_took < BLOCKED_MEETING_MS);

	/* A replacement child meets a sibling that has run all along. */
	cubit_channel_close(second);
	second = 0;
	long gone_code = -1;
	int gone = cubit_child_wait(&second_child, CUBIT_CHANNEL_FOREVER, &gone_code);
	say(who, "the second child ends when its launch channel closes",
	    gone == CUBIT_CHILD_EXITED && gone_code == 0);
	char *replacement_argv[] = {"channels-child.app", "replacement", 0};
	int replaced = cubit_launch("channels-child.app", replacement_argv, 0, 0, 0, 0, &second_child, &second) == 0;
	say(who, "it launches a replacement child", replaced);
	char replacement_said = 0;
	first_said = 0;
	introduced = replaced && cubit_channel_introduce(&to_first, &to_second) == 0;
	say(who, "the replacement meets the first child and they exchange bytes",
	    introduced && command(first, OP_SIBLING) && send_all(first, &to_first, sizeof to_first) > 0 &&
	    command(second, OP_SIBLING) && send_all(second, &to_second, sizeof to_second) > 0 &&
	    receive_all(second, &replacement_said, 1) == 1 && replacement_said == 'i' &&
	    receive_all(first, &first_said, 1) == 1 && first_said == 'i');

	/* kill(2): a child it launched is reached through its launch handle;
	 * any other process is not there for it, and the caller survives. */
	cubit_child victim;
	cubit_channel *victim_channel = 0;
	char *victim_argv[] = {"channels-child.app", "victim", 0};
	int victim_launched = cubit_launch("channels-child.app", victim_argv, 0, 0, 0, 0, &victim, &victim_channel) == 0;
	pid_t victim_pid = victim_launched ? cubit_child_pid(&victim) : 0;
	say(who, "it launches a child to kill", victim_launched && victim_pid > 0);
	say(who, "kill(child, 0) says it runs", victim_launched && kill(victim_pid, 0) == 0);
	errno = 0;
	say(who, "kill(child, SIGUSR1) is refused with EINVAL (no signal handlers)",
	    victim_launched && kill(victim_pid, SIGUSR1) == -1 && errno == EINVAL);
	say(who, "kill(child, SIGTERM) asks it to stop", victim_launched && kill(victim_pid, SIGTERM) == 0);
	/* A child that took the stop may have ended already; else SIGKILL must. */
	long early_code = -1;
	int still = victim_launched &&
		    cubit_child_wait(&victim, CUBIT_CHANNEL_NOW, &early_code) == CUBIT_CHILD_RUNNING;
	{
		char line[96];
		int n = snprintf(line, sizeof line, "%s: after SIGTERM the child %s\n", who,
				 still ? "still runs" : "has ended");
		cubit_debug_write(line, (size_t)n);
	}
	say(who, "kill(child, SIGKILL) ends it", victim_launched && (!still || kill(victim_pid, SIGKILL) == 0));
	long victim_code = -1;
	int victim_state = victim_launched ? cubit_child_wait(&victim, cubit_channel_now() + STEP_MS, &victim_code) : 0;
	say(who, "the killed child has ended", victim_state == CUBIT_CHILD_EXITED || victim_state == CUBIT_CHILD_STOPPED);
	errno = 0;
	say(who, "kill(ended child, 0) gives ESRCH", victim_launched && kill(victim_pid, 0) == -1 && errno == ESRCH);
	if (victim_channel) cubit_channel_close(victim_channel);
	/* A pid that is no child of this program: the launcher's own launcher's
	 * would do, but any pid not launched here answers alike. */
	pid_t unrelated = victim_pid + 1;
	while (unrelated == getpid() || unrelated == cubit_child_pid(&first_child) ||
	       unrelated == cubit_child_pid(&second_child))
		unrelated++;
	errno = 0;
	int unrelated_probe = kill(unrelated, 0) == -1 && errno == ESRCH;
	errno = 0;
	int unrelated_kill = kill(unrelated, SIGKILL) == -1 && errno == ESRCH;
	say(who, "kill(unrelated pid, 0) and kill(unrelated pid, SIGKILL) give ESRCH, and it survives",
	    unrelated_probe && unrelated_kill);

	/* Ending. */
	cubit_channel_close(first);
	cubit_channel_close(second);
	long first_code = -1, second_code = -1;
	int first_state = cubit_child_wait(&first_child, CUBIT_CHANNEL_FOREVER, &first_code);
	int second_state = cubit_child_wait(&second_child, CUBIT_CHANNEL_FOREVER, &second_code);
	say(who, "both children see the end and exit with 0",
	    first_state == CUBIT_CHILD_EXITED && first_code == 0 &&
	    second_state == CUBIT_CHILD_EXITED && second_code == 0);

done:
	cubit_debug_write(failures == 0 ? "C-CHANNELS: PASS\n" : "C-CHANNELS: FAIL\n", 17);
	return failures == 0 ? 0 : 1;
}
