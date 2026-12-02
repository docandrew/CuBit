/* tests/wake-handoff: a wake of this process's activity wait reaches the
 * thread waiting in it, while the libc's mailbox dispatcher runs (IPC-012's
 * acceptance test).
 *
 * The program launches a child (cubit_launch), which starts the libc's
 * mailbox dispatcher: a second thread receiving on the process's mailbox,
 * as every program that launches one has (the browser window, for its
 * Hub). Its main thread waits in cubit_wait_activity; another thread wakes
 * it (cubit_wake_activity: the same pending wake a channel peer's doorbell
 * or a toolkit's Wake_UI raises) WAKES times, WAKE_PAUSE_MS apart, and
 * notes when. Each wake must end the main thread's wait within
 * WAKE_BOUND_US: a receive on another thread must not take it.
 * The last line says WAKE-HANDOFF: PASS or FAIL.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <cubit/activity.h>
#include <cubit/channels.h>
#include <cubit/debug.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

#define WAKES 100
#define WAKE_PAUSE_MS 20
#define WAKE_BOUND_US 5000
/* The main thread's own deadline per wait: far longer than the bound, so
 * a wake that is taken elsewhere shows as a late one. */
#define WAIT_DEADLINE_MS 1000
#define STEP_MS 20000

static _Atomic uint64_t rung_at_us;  /* when the ringer woke us; 0: none pending */
static _Atomic int ringer_done;

static uint64_t now_us(void)
{
	struct timespec t;
	clock_gettime(CLOCK_MONOTONIC, &t);
	return (uint64_t)t.tv_sec * 1000000u + (uint64_t)t.tv_nsec / 1000u;
}

static void say(const char *text)
{
	cubit_debug_write(text, strlen(text));
}

static void *ringer(void *unused)
{
	(void)unused;
	struct timespec pause = { 0, WAKE_PAUSE_MS * 1000000L };
	for (int i = 0; i < WAKES; i++) {
		nanosleep(&pause, 0);
		atomic_store(&rung_at_us, now_us());
		cubit_wake_activity();
	}
	nanosleep(&pause, 0);
	atomic_store(&ringer_done, 1);
	cubit_wake_activity();
	return 0;
}

int main(void)
{
	char line[200];
	cubit_child child;
	cubit_channel *channel = 0;
	char *argv[] = { "wake-handoff-child.app", 0 };
	int launched = cubit_launch("wake-handoff-child.app", argv, 0, 0, 0, 0, &child, &channel) == 0 &&
		       cubit_channel_wait(channel, CUBIT_CHANNEL_MET, cubit_channel_now() + STEP_MS) == CUBIT_CHANNEL_MET;
	say(launched ? "wake-handoff: a child runs (the mailbox dispatcher too) PASS\n"
		     : "wake-handoff: a child runs (the mailbox dispatcher too) FAIL\n");
	pthread_t thread;
	int ringing = launched && pthread_create(&thread, 0, ringer, 0) == 0;
	int on_time = 0, late = 0;
	uint64_t worst = 0;
	while (ringing && !atomic_load(&ringer_done)) {
		int woke = cubit_wait_activity(cubit_channel_now() + WAIT_DEADLINE_MS);
		uint64_t at = now_us();
		uint64_t rung = atomic_exchange(&rung_at_us, 0);
		if (woke == CUBIT_ACTIVITY_UNAVAILABLE)
			break;
		if (rung == 0)
			continue;  /* woken for something else, or the deadline: look again */
		uint64_t took = at > rung ? at - rung : 0;
		if (took > worst)
			worst = took;
		if (took <= WAKE_BOUND_US)
			on_time++;
		else
			late++;
	}
	if (ringing)
		pthread_join(thread, 0);
	snprintf(line, sizeof line, "wake-handoff: %d of %d wakes reached the waiting thread within %d us (late %d, worst %llu us) %s\n",
		 on_time, WAKES, WAKE_BOUND_US, late, (unsigned long long)worst,
		 on_time == WAKES ? "PASS" : "FAIL");
	say(line);
	if (channel)
		cubit_channel_close(channel);
	say(launched && on_time == WAKES ? "WAKE-HANDOFF: PASS\n" : "WAKE-HANDOFF: FAIL\n");
	return on_time == WAKES ? 0 : 1;
}
