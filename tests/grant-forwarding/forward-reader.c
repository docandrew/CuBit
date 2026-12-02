/* tests/grant-forwarding: the reader, the relay's child. It maps what the
 * relay passes on, as the relay asks (common.h), and tries to pass it on.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include "common.h"

static const char who[] = "grant-forwarding reader";

int main(void)
{
	cubit_channel *up = 0;
	int taken = cubit_channel_launcher(&up, cubit_channel_now() + STEP_MS) == 0;
	say(who, "takes its launch channel", taken);
	while (taken) {
		unsigned char op = 0;
		uint64_t grant = 0;
		if (!receive_all(up, &op, 1) || op == OP_DONE || !receive_all(up, &grant, sizeof grant))
			break;
		if (op == OP_MAP) {
			struct map_answer answer = {0, 0, 0};
			void *page = 0;
			answer.write_refused = cubit_channel_map(up, grant, 1, CUBIT_CHANNEL_SHARE_WRITABLE, &page) != 0;
			if (!answer.write_refused) cubit_channel_unmap(grant);
			page = 0;
			answer.mapped = cubit_channel_map(up, grant, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &page) == 0;
			if (answer.mapped) answer.sum = sum_bytes(page, PAGE_BYTES);
			if (!send_all(up, &answer, sizeof answer)) break;
		} else if (op == OP_UNMAP) {
			char done = 'u';
			cubit_channel_unmap(grant);
			if (!send_all(up, &done, 1)) break;
		} else if (op == OP_PASS_ON) {
			uint64_t again = 0;
			unsigned char passed = cubit_channel_derive(up, grant, 1, CUBIT_CHANNEL_SHARE_READ_ONLY, &again) == 0;
			if (passed) cubit_channel_unshare(again);
			if (!send_all(up, &passed, 1)) break;
		}
	}
	if (up) cubit_channel_close(up);
	return failures == 0 ? 0 : 1;
}
