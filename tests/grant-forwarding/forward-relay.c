/* tests/grant-forwarding: the relay, between the origin (its launcher) and
 * the reader (its child). It maps the origin's pages and passes them on
 * to the reader (<cubit/channels.h> cubit_channel_derive):
 * - a forwardable page reads the same in the reader, which may map it
 *   read-only only;
 * - a page not made forwardable, write added to a read-only page, and a
 *   child passed on again are refused;
 * - more forwards of one page than may live at once all work when each is
 *   released (cubit_channel_unshare, then the reader's unmap);
 * - the 17th child alive at once is refused, and the next after releasing
 *   them is not.
 * Memory is shared on a channel once it has met: the relay waits for
 * CUBIT_CHANNEL_MET first. The last line says GRANT-FORWARDING: PASS or FAIL.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "common.h"

static const char who[] = "grant-forwarding relay";

static cubit_channel *reader;

static int command(unsigned char op, uint64_t grant)
{
	return send_all(reader, &op, 1) && send_all(reader, &grant, sizeof grant);
}

/* The reader maps child: read-only, with the expected sum. */
static int reader_maps(uint64_t child, uint32_t expected)
{
	struct map_answer answer = {0, 0, 0};
	return command(OP_MAP, child) && receive_all(reader, &answer, sizeof answer) &&
	       answer.write_refused && answer.mapped && answer.sum == expected;
}

static int reader_unmaps(uint64_t child)
{
	char done = 0;
	return command(OP_UNMAP, child) && receive_all(reader, &done, 1) && done == 'u';
}

int main(void)
{
	cubit_channel *up = 0;
	struct origin_grants grants = {0, 0, 0};
	int taken = cubit_channel_launcher(&up, cubit_channel_now() + STEP_MS) == 0 &&
		    receive_all(up, &grants, sizeof grants);
	say(who, "gets the origin's three pages", taken);
	void *writable = 0, *read_only = 0, *closed = 0;
	int mapped = taken &&
		     cubit_channel_map(up, grants.forwardable_writable, 1, CUBIT_CHANNEL_SHARE_WRITABLE, &writable) == 0 &&
		     cubit_channel_map(up, grants.forwardable_read_only, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &read_only) == 0 &&
		     cubit_channel_map(up, grants.not_forwardable, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &closed) == 0;
	say(who, "maps them", mapped);
	cubit_child reader_child;
	char *reader_argv[] = {"forward-reader.app", 0};
	int launched = mapped && cubit_launch("forward-reader.app", reader_argv, 0, 0, 0, 0, &reader_child, &reader) == 0;
	say(who, "launches the reader", launched);
	/* Memory is shared on a channel once it has met (the reader took it). */
	launched = launched && cubit_channel_wait(reader, CUBIT_CHANNEL_MET, cubit_channel_now() + STEP_MS) == CUBIT_CHANNEL_MET;
	say(who, "waits until the reader's channel has met (CUBIT_CHANNEL_MET)", launched);
	if (launched) {
		uint32_t expected = sum_bytes(writable, PAGE_BYTES);
		uint64_t child = 0;
		int derived = cubit_channel_derive(reader, grants.forwardable_writable, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &child) == 0;
		say(who, "passes a forwardable page on, read-only", derived);
		say(who, "the reader reads the same bytes, and may not map it writable",
		    derived && reader_maps(child, expected));
		unsigned char passed = 1;
		say(who, "the reader cannot pass the child on again",
		    derived && command(OP_PASS_ON, child) && receive_all(reader, &passed, 1) && passed == 0);
		if (derived) {
			cubit_channel_unshare(child);
			say(who, "the reader gives the child back", reader_unmaps(child));
		}

		uint64_t refused = 0;
		say(who, "a page not made forwardable is not passed on",
		    cubit_channel_derive(reader, grants.not_forwardable, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &refused) != 0);
		say(who, "write is not added to a read-only page",
		    cubit_channel_derive(reader, grants.forwardable_read_only, 1, CUBIT_CHANNEL_SHARE_WRITABLE, &refused) != 0);
		say(who, "a read-only page is passed on read-only",
		    cubit_channel_derive(reader, grants.forwardable_read_only, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &refused) == 0 &&
		    reader_maps(refused, sum_bytes(read_only, PAGE_BYTES)) &&
		    cubit_channel_unshare(refused) == 0 && reader_unmaps(refused));

		int cycles = 0;
		for (int i = 0; i < RELEASED_FORWARDS; i++) {
			uint64_t next = 0;
			if (cubit_channel_derive(reader, grants.forwardable_writable, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &next) != 0 ||
			    !reader_maps(next, expected))
				break;
			/* Released while the reader maps it: it lives until the unmap. */
			cubit_channel_unshare(next);
			if (!reader_unmaps(next))
				break;
			cycles++;
		}
		char line[96];
		snprintf(line, sizeof line, "%d forwards of one page, each released, all work (more than %d)",
			 RELEASED_FORWARDS, LIVE_CHILDREN_LIMIT);
		say(who, line, cycles == RELEASED_FORWARDS);

		uint64_t live[LIVE_CHILDREN_LIMIT + 1];
		int alive = 0;
		while (alive < LIVE_CHILDREN_LIMIT + 1 &&
		       cubit_channel_derive(reader, grants.forwardable_writable, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &live[alive]) == 0)
			alive++;
		say(who, "the 17th child alive at once is refused", alive == LIVE_CHILDREN_LIMIT);
		for (int i = 0; i < alive; i++)
			cubit_channel_unshare(live[i]);
		uint64_t after = 0;
		say(who, "once they are released, the next is not",
		    cubit_channel_derive(reader, grants.forwardable_writable, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &after) == 0 &&
		    reader_maps(after, expected) && cubit_channel_unshare(after) == 0 && reader_unmaps(after));
		unsigned char done = OP_DONE;
		send_all(reader, &done, 1);
		cubit_channel_close(reader);
	}
	char finished = 'd';
	if (up) {
		send_all(up, &finished, 1);
	}
	const char *verdict = failures == 0 ? "GRANT-FORWARDING: PASS\n" : "GRANT-FORWARDING: FAIL\n";
	cubit_debug_write(verdict, strlen(verdict));
	if (up) cubit_channel_close(up);
	return failures == 0 ? 0 : 1;
}
