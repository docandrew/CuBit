/* tests/wake-handoff: the child its launcher starts (which starts the
 * launcher's libc mailbox dispatcher). It takes its launch channel and
 * waits for the launcher to close it.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <cubit/channels.h>

int main(void)
{
	cubit_channel *up = 0;
	if (cubit_channel_launcher(&up, cubit_channel_now() + 20000) != 0)
		return 1;
	while (cubit_channel_wait(up, CUBIT_CHANNEL_READABLE, CUBIT_CHANNEL_FOREVER) != CUBIT_CHANNEL_ENDED) {
		char drain[64];
		while (cubit_channel_receive(up, drain, sizeof drain) > 0)
			;
	}
	cubit_channel_close(up);
	return 0;
}
