/* tests/c-channels: the launched program. It takes its launch channel
 * (cubit_channel_launcher), answers its launcher's commands, and exits
 * when the launcher closes the channel. argv[1]: "first" or "second" (the
 * second only takes part in the sibling meeting).
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdlib.h>
#include <sys/mman.h>
#include "common.h"

static const char *who = "channels-child";

/* OP_SIBLING_STREAM: meet the sibling over the ticket on up; the first
 * child exports a new channel over that and streams STREAM_BYTES into it
 * at once (before its sibling has met it), the second imports it and
 * checks every byte and the end. */
static void sibling_stream(cubit_channel *up, int first)
{
	cubit_channel_ticket t, s;
	cubit_channel *c = 0, *stream = 0, *remote = 0;
	unsigned char *bytes = malloc(STREAM_BYTES);
	unsigned char end;
	int ok = bytes != 0;
	receive_all(up, &t, sizeof t);
	ok = ok && cubit_channel_import(&t, &c, cubit_channel_now() + STEP_MS) == 0;
	if (first) {
		for (uint32_t i = 0; ok && i < STREAM_BYTES; i++) bytes[i] = (unsigned char)pattern_byte(i + 5);
		int exported = ok && cubit_channel_open(&stream, &remote) == 0 &&
			       cubit_channel_export(remote, c, &s) == 0;
		say(who, "a channel it opens exports to its sibling", exported);
		ok = exported && send_all(c, &s, sizeof s) == sizeof s &&
		     send_all(stream, bytes, STREAM_BYTES) == (long)STREAM_BYTES;
		say(who, "its stream to its sibling is met and takes every byte", ok);
		if (stream) cubit_channel_close(stream);
		/* The sibling closes their channel once it has checked the stream. */
		ok = ok && receive_all(c, &end, 1) == CUBIT_CHANNEL_ENDED;
	} else {
		uint64_t asked = cubit_channel_now();
		int met = ok && receive_all(c, &s, sizeof s) == sizeof s &&
			  cubit_channel_import(&s, &stream, cubit_channel_now() + STEP_MS) == 0;
		char line[96];
		int n = snprintf(line, sizeof line, "%s: the stream's meeting took %llu ms\n", who,
				 (unsigned long long)(cubit_channel_now() - asked));
		cubit_debug_write(line, (size_t)n);
		say(who, "a stream its sibling exported over their channel imports", met);
		ok = met && receive_all(stream, bytes, STREAM_BYTES) == (long)STREAM_BYTES &&
		     receive_all(stream, &end, 1) == CUBIT_CHANNEL_ENDED;
		for (uint32_t i = 0; ok && i < STREAM_BYTES; i++) ok = bytes[i] == (unsigned char)pattern_byte(i + 5);
		say(who, "every byte of its sibling's stream arrives in order, then its end", ok);
		if (stream) cubit_channel_close(stream);
	}
	if (c) cubit_channel_close(c);
	free(bytes);
	send_all(up, ok ? "j" : "x", 1);
}

/* OP_SIBLING_CLOSED: the first child exports ends it closes at once; the
 * second imports each, gets what was written, then the end. */
static void sibling_closed(cubit_channel *up, int first)
{
	cubit_channel_ticket t, s;
	cubit_channel *c = 0, *end = 0, *remote = 0;
	char got[5] = {0};
	unsigned char extra;
	int ok;
	receive_all(up, &t, sizeof t);
	ok = cubit_channel_import(&t, &c, cubit_channel_now() + STEP_MS) == 0;
	if (first) {
		/* Written, then closed before the meeting. */
		ok = ok && cubit_channel_open(&end, &remote) == 0 && cubit_channel_export(remote, c, &s) == 0 &&
		     send_all(c, &s, sizeof s) == sizeof s && send_all(end, "close", 5) == 5;
		if (end) cubit_channel_close(end);
		say(who, "an end it exports to its sibling and closes before the meeting is sent", ok);
		/* Closed the moment they are met. */
		int met_closed = ok;
		for (int round = 0; met_closed && round < CLOSE_ROUNDS; round++) {
			end = remote = 0;
			met_closed = cubit_channel_open(&end, &remote) == 0 && cubit_channel_export(remote, c, &s) == 0 &&
				     send_all(c, &s, sizeof s) == sizeof s &&
				     cubit_channel_wait(end, CUBIT_CHANNEL_MET, cubit_channel_now() + STEP_MS) == CUBIT_CHANNEL_MET;
			if (end) cubit_channel_close(end);
		}
		say(who, "ends it exports to its sibling and closes the moment they meet are met", met_closed);
		ok = ok && met_closed && receive_all(c, &extra, 1) == CUBIT_CHANNEL_ENDED;
	} else {
		ok = ok && receive_all(c, &s, sizeof s) == sizeof s &&
		     cubit_channel_import(&s, &end, cubit_channel_now() + STEP_MS) == 0 &&
		     receive_all(end, got, 5) == 5 && memcmp(got, "close", 5) == 0 &&
		     receive_all(end, &extra, 1) == CUBIT_CHANNEL_ENDED;
		if (end) cubit_channel_close(end);
		say(who, "its sibling's end closed before the meeting is met: its bytes, then its end", ok);
		int met_closed = ok;
		for (int round = 0; met_closed && round < CLOSE_ROUNDS; round++) {
			end = 0;
			met_closed = receive_all(c, &s, sizeof s) == sizeof s &&
				     cubit_channel_import(&s, &end, cubit_channel_now() + STEP_MS) == 0 &&
				     receive_all(end, &extra, 1) == CUBIT_CHANNEL_ENDED;
			if (end) cubit_channel_close(end);
		}
		say(who, "its sibling's ends closed the moment they meet are met, then end", met_closed);
		ok = met_closed;
	}
	if (c) cubit_channel_close(c);
	send_all(up, ok ? "c" : "x", 1);
}

/* OP_SIBLING_INTRODUCE: child calls cubit_channel_introduce and imports first
 * BEFORE sending second to its sibling (non-blocking async meet), plus
 * same-process introduce + import of both ends without duplicate Map_Memory. */
static void sibling_introduce(cubit_channel *up, int first)
{
	cubit_channel_ticket t, a, b, s1, s2;
	cubit_channel *c = 0, *ch = 0, *sa = 0, *sb = 0;
	char got[12] = {0};
	unsigned char end;
	int ok;
	receive_all(up, &t, sizeof t);
	ok = cubit_channel_import(&t, &c, cubit_channel_now() + STEP_MS) == 0;
	if (first) {
		ok = ok && cubit_channel_introduce(&a, &b) == 0 &&
		     cubit_channel_import(&a, &ch, cubit_channel_now() + STEP_MS) == 0 &&
		     send_all(c, &b, sizeof b) == sizeof b &&
		     send_all(ch, "intro-async!", 12) == 12 &&
		     receive_all(ch, got, 4) == 4 && memcmp(got, "ack!", 4) == 0;
		say(who, "child introduce + import before sending peer ticket succeeds", ok);
		if (ch) cubit_channel_close(ch);
		int same_ok = ok && cubit_channel_introduce(&s1, &s2) == 0 &&
			      cubit_channel_import(&s1, &sa, cubit_channel_now() + STEP_MS) == 0 &&
			      cubit_channel_import(&s2, &sb, cubit_channel_now() + STEP_MS) == 0 &&
			      send_all(sa, "inproc", 6) == 6 &&
			      receive_all(sb, got, 6) == 6 && memcmp(got, "inproc", 6) == 0;
		say(who, "same-process introduce + import of both ends connects in-process", same_ok);
		if (sa) cubit_channel_close(sa);
		if (sb) cubit_channel_close(sb);
		ok = same_ok && receive_all(c, &end, 1) == CUBIT_CHANNEL_ENDED;
	} else {
		ok = ok && receive_all(c, &b, sizeof b) == sizeof b &&
		     cubit_channel_import(&b, &ch, cubit_channel_now() + STEP_MS) == 0 &&
		     receive_all(ch, got, 12) == 12 && memcmp(got, "intro-async!", 12) == 0 &&
		     send_all(ch, "ack!", 4) == 4;
		say(who, "sibling receives async-introduced channel bytes and replies", ok);
		if (ch) cubit_channel_close(ch);
	}
	if (c) cubit_channel_close(c);
	send_all(up, ok ? "d" : "x", 1);
}

static void serve(cubit_channel *up, int first)
{
	for (;;) {
		unsigned char op;
		long n = receive_all(up, &op, 1);
		if (n == CUBIT_CHANNEL_ENDED) {
			say(who, "the launcher's close ends the launch channel", 1);
			return;
		}
		if (n < 0) {
			say(who, "a command arrives", 0);
			return;
		}
		if (op == OP_PING) {
			send_all(up, "pong", 4);
		} else if (op == OP_BULK) {
			uint32_t length;
			receive_all(up, &length, sizeof length);
			unsigned char *bytes = malloc(length);
			int ok = bytes && receive_all(up, bytes, length) == (long)length;
			uint32_t sum = ok ? sum_bytes(bytes, length) : 0;
			free(bytes);
			send_all(up, &sum, sizeof sum);
		} else if (op == OP_SHARE) {
			uint64_t grant;
			void *page = 0;
			uint32_t sum = 0;
			receive_all(up, &grant, sizeof grant);
			int mapped = cubit_channel_map(up, grant, 1, 0, &page) == 0;
			say(who, "a page its launcher shared maps read-only", mapped);
			if (mapped) {
				sum = sum_bytes(page, 4096);
				cubit_channel_unmap(grant);
			}
			send_all(up, &sum, sizeof sum);
		} else if (op == OP_TICKET) {
			cubit_channel_ticket t;
			cubit_channel *c = 0;
			char ack[4] = {0};
			receive_all(up, &t, sizeof t);
			int imported = cubit_channel_import(&t, &c, cubit_channel_now() + STEP_MS) == 0;
			say(who, "a ticket its launcher exported imports", imported);
			if (imported) {
				send_all(c, "hello-ticket", 12);
				say(who, "the ticket's channel carries the launcher's answer",
				    receive_all(c, ack, 4) == 4 && memcmp(ack, "ack!", 4) == 0);
				cubit_channel_close(c);
			}
			send_all(up, "t", 1);
		} else if (op == OP_UP) {
			cubit_channel *local = 0, *remote = 0;
			cubit_channel_ticket t;
			int made = cubit_channel_open(&local, &remote) == 0 &&
				   cubit_channel_export(remote, up, &t) == 0;
			say(who, "a channel it opens exports up to its launcher", made);
			if (!made) memset(&t, 0, sizeof t);
			send_all(up, &t, sizeof t);
			if (made) {
				/* Written before the launcher has met it: it waits in the ring. */
				send_all(local, "hello-up", 8);
				unsigned char end;
				say(who, "the exported channel ends when its launcher closes it",
				    receive_all(local, &end, 1) == CUBIT_CHANNEL_ENDED);
				cubit_channel_close(local);
			}
		} else if (op == OP_EARLY) {
			cubit_channel_ticket t;
			cubit_channel *c = 0;
			char got[5] = {0};
			unsigned char extra;
			receive_all(up, &t, sizeof t);
			int ok = cubit_channel_import(&t, &c, cubit_channel_now() + STEP_MS) == 0 &&
				 receive_all(c, got, 5) == 5 && memcmp(got, "early", 5) == 0 &&
				 receive_all(c, &extra, 1) == CUBIT_CHANNEL_ENDED;
			say(who, "an end closed before the meeting still delivers its bytes, then its end", ok);
			if (c) cubit_channel_close(c);
			send_all(up, ok ? "w" : "x", 1);
		} else if (op == OP_SIBLING) {
			cubit_channel_ticket t;
			cubit_channel *c = 0;
			char got[8] = {0};
			receive_all(up, &t, sizeof t);
			int met = cubit_channel_import(&t, &c, cubit_channel_now() + STEP_MS) == 0;
			say(who, "a ticket its launcher introduced meets its sibling", met);
			if (met && first) {
				send_all(c, "sibling!", 8);
				receive_all(c, got, 1);          /* the sibling's close: ENDED */
			} else if (met) {
				met = receive_all(c, got, 8) == 8 && memcmp(got, "sibling!", 8) == 0;
				say(who, "bytes from its sibling arrive over the introduced channel", met);
			}
			if (c) cubit_channel_close(c);
			send_all(up, met ? "i" : "x", 1);
		} else if (op == OP_SIBLING_BLOCKED) {
			cubit_channel_ticket t;
			cubit_channel *c = 0;
			char got[8] = {0};
			receive_all(up, &t, sizeof t);
			uint64_t asked = cubit_channel_now();
			int met = cubit_channel_import(&t, &c, cubit_channel_now() + STEP_MS) == 0;
			uint32_t took = (uint32_t)(cubit_channel_now() - asked);
			say(who, "it meets its sibling while their launcher is blocked", met);
			if (met && first) {
				met = send_all(c, "blocked!", 8) == 8;
			} else if (met) {
				met = receive_all(c, got, 8) == 8 && memcmp(got, "blocked!", 8) == 0;
				say(who, "bytes from its sibling arrive while their launcher is blocked", met);
			}
			if (c) cubit_channel_close(c);
			/* The launcher reads these once it is no longer blocked. */
			send_all(up, &took, sizeof took);
			send_all(up, met ? "k" : "x", 1);
		} else if (op == OP_SIBLING_CLOSED) {
			sibling_closed(up, first);
		} else if (op == OP_SIBLING_INTRODUCE) {
			sibling_introduce(up, first);
		} else if (op == OP_SIBLING_STREAM) {
			sibling_stream(up, first);
		} else {
			say(who, "a known command", 0);
			return;
		}
	}
}

int main(int argc, char **argv)
{
	cubit_channel *up = 0;
	int first = argc > 1 && strcmp(argv[1], "first") == 0;
	int replacement = argc > 1 && strcmp(argv[1], "replacement") == 0;
	int victim = argc > 1 && strcmp(argv[1], "victim") == 0;
	who = first ? "channels-child first"
		    : replacement ? "channels-child replacement"
		    : victim ? "channels-child victim" : "channels-child second";
	int taken = cubit_channel_launcher(&up, cubit_channel_now() + STEP_MS) == 0;
	say(who, "takes its launch channel", taken);
	if (taken && victim) {
		/* Runs until its launcher's kill(2) ends it. */
		for (;;)
			cubit_channel_wait(up, CUBIT_CHANNEL_READABLE, CUBIT_CHANNEL_FOREVER);
	}
	if (taken) {
		serve(up, first);
		cubit_channel_close(up);
	}
	return failures == 0 ? 0 : 1;
}
