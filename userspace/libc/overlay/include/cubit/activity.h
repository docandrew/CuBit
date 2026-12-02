/* CuBit: this process's activity wait (CuBit.Libc_Activity).
 * Copyright (C) 2026 Jon Andrew
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The wait a program's main loop sleeps in until there is work (a channel
 * peer's wake, another thread's cubit_wake_activity, a message, an event)
 * or its deadline: Endpoint_Activity on the calling thread's bound
 * notification, the same wait the Ada toolkit's window loop uses. */
#ifndef _CUBIT_ACTIVITY_H
#define _CUBIT_ACTIVITY_H
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif

enum cubit_activity_result {
	CUBIT_ACTIVITY_WORK = 1,         /* work, or a wake */
	CUBIT_ACTIVITY_DEADLINE = 2,     /* the deadline passed */
	CUBIT_ACTIVITY_UNAVAILABLE = -1, /* the wait failed */
};
/* Until work or deadline (absolute milliseconds of cubit_channel_now();
 * CUBIT_CHANNEL_FOREVER: none). */
int cubit_wait_activity(uint64_t deadline);
/* End this process's activity wait: another thread's, or the next one. */
void cubit_wake_activity(void);

#ifdef __cplusplus
}
#endif
#endif
