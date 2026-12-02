/* tests/grant-forwarding: the origin. It launches the relay, shares three
 * pages with it (forwardable and writable, forwardable and read-only, not
 * forwardable) and waits for the relay to finish with them.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <sys/mman.h>
#include "common.h"

static const char who[] = "grant-forwarding origin";

static unsigned char *page_of(uint32_t seed)
{
	unsigned char *page = mmap(0, PAGE_BYTES, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	if (page == MAP_FAILED) return 0;
	for (uint32_t i = 0; i < PAGE_BYTES; i++) page[i] = pattern_byte(seed, i);
	return page;
}

int main(void)
{
	cubit_child relay_child;
	cubit_channel *relay = 0;
	char *relay_argv[] = {"forward-relay.app", 0};
	int launched = cubit_launch("forward-relay.app", relay_argv, 0, 0, 0, 0, &relay_child, &relay) == 0;
	say(who, "launches the relay", launched);
	unsigned char *first = page_of(3), *second = page_of(5), *third = page_of(9);
	struct origin_grants grants = {0, 0, 0};
	int shared = launched && first && second && third &&
		     cubit_channel_share_forwardable(relay, first, 1, CUBIT_CHANNEL_SHARE_WRITABLE, &grants.forwardable_writable) == 0 &&
		     cubit_channel_share_forwardable(relay, second, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &grants.forwardable_read_only) == 0 &&
		     cubit_channel_share(relay, third, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &grants.not_forwardable) == 0;
	say(who, "shares three pages with the relay", shared);
	char done = 0;
	say(who, "the relay finishes with them",
	    shared && send_all(relay, &grants, sizeof grants) && receive_all(relay, &done, 1) && done == 'd');
	if (relay) cubit_channel_close(relay);
	return failures == 0 ? 0 : 1;
}
