/* Native checks for the CuBit libc (userspace/libc): stdio, malloc,
 * pthreads, thread-local storage, time and formatting. */
#define _GNU_SOURCE
#include <pthread.h>
#include <sched.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <errno.h>
#include <sys/mman.h>
#include <sys/sendfile.h>
#include <sys/syscall.h>
/* The manifest's generated startup header: its startup check runs before
 * main (CAP-003); the run's "hello" line shows it passed. */
#include "startup.h"
#include <sys/stat.h>
#include <sys/select.h>
#include <limits.h>
#include <dirent.h>
#include <fcntl.h>
#include <poll.h>
#include <sys/socket.h>
#include <stdarg.h>
#include <cubit/debug.h>

static int failures;

/* Test verdicts go to the debug console (read by the headless runner);
 * the program's stdout is its CuBit stream, exercised separately. */
static void say(const char *fmt, ...)
{
	char buf[256];
	va_list ap;
	va_start(ap, fmt);
	int n = vsnprintf(buf, sizeof buf, fmt, ap);
	va_end(ap);
	if (n > (int)sizeof buf - 1) n = sizeof buf - 1;
	cubit_debug_write(buf, (size_t)n);
}

static void check(int ok, const char *name)
{
	say("libc-check: %s %s\n", name, ok ? "PASS" : "FAIL");
	if (!ok) failures++;
}

/* Address space reserved without memory, then committed and decommitted in
 * place, and trimmed at both ends: how Ladybird's LibGC reserves its heap
 * region (Core::System::reserve_address_space, commit_memory,
 * decommit_memory, release_address_space), on a small scale. */
static void reservation_checks(void)
{
	const size_t mib = 1 << 20, span = 64 * mib, aligned = 32 * mib;
	char *base = mmap(0, span, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
	check(base != MAP_FAILED, "mmap NORESERVE reserves address space");
	if (base == MAP_FAILED) return;
	char *region = (char *)(((unsigned long)base + aligned - 1) & ~(unsigned long)(aligned - 1));
	char *chunk = region + 4 * mib;
	check(mmap(chunk, 2 * mib, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == chunk,
	      "MAP_FIXED commits inside a reservation");
	check(chunk[0] == 0 && chunk[2 * mib - 1] == 0, "committed pages are zero");
	memset(chunk, 0x6c, 2 * mib);
	check(mmap(chunk, 2 * mib, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED | MAP_NORESERVE, -1, 0) == chunk,
	      "MAP_FIXED PROT_NONE decommits");
	check(mmap(chunk, 2 * mib, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == chunk
	      && chunk[0] == 0 && chunk[mib] == 0, "a recommitted range is fresh zero pages");
	chunk[0] = 1;
	chunk[mib] = 2;
	check(mmap(chunk + mib, mib, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == chunk + mib
	      && chunk[0] == 1 && chunk[mib] == 0, "MAP_FIXED over committed pages replaces only its range");
	size_t head = (size_t)(region - base), tail = span - head - aligned;
	check((head == 0 || munmap(base, head) == 0) && (tail == 0 || munmap(region + aligned, tail) == 0),
	      "munmap trims the head and tail of a reservation");
	check(chunk[0] == 1, "the kept middle survives the trim");
	check(munmap(chunk, mib) == 0, "munmap of committed pages inside a reservation");
	check(munmap(base + 1, 4096) == -1 && errno == EINVAL, "munmap of an unaligned range is refused");
	/* The kernel places every region: MAP_FIXED never maps at an address
	 * this process has not reserved (Linux would map over .bss). */
	static char outside[2 * 4096];
	char *unowned = (char *)(((unsigned long)outside + 4095) & ~4095ul);
	check(mmap(unowned, 4096, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == MAP_FAILED,
	      "MAP_FIXED outside a reservation is refused");
	check(munmap(base, span) == 0, "the whole reservation is released");
	/* Opened in place with mprotect instead (SpiderMonkey's and V8's
	 * pattern): pages committed before keep their bytes, the rest are zero. */
	char *opened = mmap(0, mib, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
	check(opened != MAP_FAILED
	      && mmap(opened + 4096, 4096, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == opened + 4096,
	      "a second reservation, one page committed");
	if (opened == MAP_FAILED) return;
	opened[4096] = 9;
	check(mprotect(opened, mib, PROT_READ | PROT_WRITE) == 0 && opened[4096] == 9 && opened[0] == 0 && opened[mib - 1] == 0,
	      "mprotect opens a reservation in place");
	check(munmap(opened, mib) == 0, "the second reservation is released");
	/* Multi-step (> 16 MiB kernel Step_Bytes) mprotect on an uncommitted or
	 * partially committed MAP_NORESERVE reservation: the kernel's First_Step
	 * pre-check must return Not_Backed (not No_Region) so libc invokes
	 * Open_Reserved and commits the reservation in place (AK::Region /
	 * SpiderMonkey / V8 pattern for large allocations). */
	const size_t multi = 20 * mib;
	char *wide = mmap(0, multi, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
	check(wide != MAP_FAILED, "mmap NORESERVE reserves a >16 MiB span");
	if (wide != MAP_FAILED) {
		int ok = mprotect(wide, multi, PROT_READ | PROT_WRITE) == 0;
		check(ok && wide[0] == 0 && wide[16 * mib] == 0 && wide[multi - 1] == 0,
		      "mprotect opens a >16 MiB uncommitted reservation in place");
		if (ok) {
			wide[0] = 0x11;
			wide[16 * mib] = 0x22;
			wide[multi - 1] = 0x33;
			check(mprotect(wide, multi, PROT_READ) == 0
			      && wide[0] == 0x11 && wide[16 * mib] == 0x22 && wide[multi - 1] == 0x33,
			      "mprotect PROT_READ preserves a >16 MiB committed span");
		}
		check(munmap(wide, multi) == 0, "the >16 MiB reservation is released");
	}
	char *partial = mmap(0, multi, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
	if (partial != MAP_FAILED) {
		int seeded = mmap(partial + 4096, 4096, PROT_READ | PROT_WRITE,
		                  MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == partial + 4096
		          && mmap(partial + 17 * mib, 4096, PROT_READ | PROT_WRITE,
		                  MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == partial + 17 * mib;
		if (seeded) {
			partial[4096] = 0x44;
			partial[17 * mib] = 0x55;
		}
		check(seeded
		      && mprotect(partial, multi, PROT_READ | PROT_WRITE) == 0
		      && partial[4096] == 0x44 && partial[17 * mib] == 0x55
		      && partial[0] == 0 && partial[16 * mib] == 0 && partial[multi - 1] == 0,
		      "mprotect opens a >16 MiB partially committed reservation in place");
		check(munmap(partial, multi) == 0, "the >16 MiB partial reservation is released");
	} else {
		check(0, "mprotect opens a >16 MiB partially committed reservation in place");
		check(0, "the >16 MiB partial reservation is released");
	}
}

/* Ladybird's real sizes (MEM-007): LibGC reserves 64 GiB to trim it to a
 * 32 GiB-aligned 32 GiB heap, and LibJS reserves a 4 TiB + 32 GiB
 * ArrayBuffer cage. Both are far over the former 2 GiB region limit,
 * which libc once mirrored and refused itself with ENOMEM before the
 * kernel was asked (BUG-009). Neither commits anything; the pages at the
 * far end of each are committed, written and given back. */
static void large_reservation_checks(void)
{
	const size_t gib = (size_t)1 << 30, tib = (size_t)1 << 40, page = 4096;
	const size_t twice = 64 * gib, heap_bytes = 32 * gib, cage_bytes = 4 * tib + 32 * gib;
	char *twice_base = mmap(0, twice, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
	check(twice_base != MAP_FAILED, "mmap NORESERVE reserves 64 GiB (more than 2 GiB reaches the kernel)");
	if (twice_base != MAP_FAILED) {
		char *heap = (char *)(((unsigned long)twice_base + heap_bytes - 1) & ~(unsigned long)(heap_bytes - 1));
		size_t head = (size_t)(heap - twice_base), tail = twice - head - heap_bytes;
		check((head == 0 || munmap(twice_base, head) == 0) && (tail == 0 || munmap(heap + heap_bytes, tail) == 0),
		      "the 64 GiB reservation trims to a 32 GiB-aligned 32 GiB");
		char *last = heap + heap_bytes - page;
		int committed = mmap(last, page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == last;
		check(committed && last[0] == 0, "a page at the far end of the 32 GiB heap commits");
		if (committed) last[page - 1] = 7;
		check(munmap(heap, heap_bytes) == 0, "the 32 GiB heap is released");
	}
	char *cage = mmap(0, cage_bytes, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
	check(cage != MAP_FAILED, "mmap NORESERVE reserves a 4 TiB + 32 GiB cage");
	if (cage != MAP_FAILED) {
		char *far = cage + cage_bytes - page;
		int committed = mmap(far, page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == far;
		check(committed && far[0] == 0, "a page at the far end of the cage commits");
		check(munmap(cage, cage_bytes) == 0, "the cage is released");
	}
}

static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t cond = PTHREAD_COND_INITIALIZER;
static long counter;
static int go;
static __thread long per_thread = 7;

static void *worker(void *arg)
{
	long id = (long)arg;
	per_thread = id * 10;
	pthread_mutex_lock(&lock);
	while (!go) pthread_cond_wait(&cond, &lock);
	pthread_mutex_unlock(&lock);
	for (int i = 0; i < 20000; i++) {
		pthread_mutex_lock(&lock);
		counter++;
		pthread_mutex_unlock(&lock);
	}
	return (void *)(per_thread == id * 10 ? id : -1);
}

/* musl marks an owner-tracked mutex not recoverable with 0x3fffffff in its
 * lock word's owner bits, so no thread may have that id: a recursive mutex
 * the main thread holds must be busy to another thread (EBUSY), not
 * ENOTRECOVERABLE. Ladybird's AK::Mutex is recursive. */
static pthread_mutex_t held;

static void *try_held(void *arg)
{
	(void)arg;
	return (void *)(long)pthread_mutex_trylock(&held);
}

static void owner_mutex_checks(void)
{
	pthread_mutexattr_t attributes;
	pthread_t other;
	void *result = 0;
	pthread_mutexattr_init(&attributes);
	pthread_mutexattr_settype(&attributes, PTHREAD_MUTEX_RECURSIVE);
	pthread_mutex_init(&held, &attributes);
	pthread_mutex_lock(&held);
	int ran = pthread_create(&other, 0, try_held, 0) == 0 && pthread_join(other, &result) == 0;
	pthread_mutex_unlock(&held);
	pthread_mutex_destroy(&held);
	pthread_mutexattr_destroy(&attributes);
	check(ran && (long)result == EBUSY, "a recursive mutex the main thread holds is busy to another thread");
}

static int cmp(const void *a, const void *b)
{
	return *(const int *)a - *(const int *)b;
}

static void *late_writer(void *arg)
{
	usleep(50000);
	write(*(int *)arg, "w", 1);
	return 0;
}

int main(void)
{
	/* sched_yield returns to the caller (it no longer waits on a futex). */
	check(sched_yield() == 0 && sched_yield() == 0, "sched_yield returns");
	/* ABI-002: an unimplemented system call is ENOSYS, and the libc's
	 * record for it (CuBit.Libc_Log) names its number; run.sh expects
	 * "cubit-libc: unimplemented system call 999" (logstore's mirror). */
	check(syscall(999) == -1 && errno == ENOSYS, "an unimplemented system call is ENOSYS");
	check(mmap(0, 4096, PROT_READ | PROT_EXEC,
	      MAP_PRIVATE | MAP_ANONYMOUS, -1, 0) == MAP_FAILED && errno == ENOTSUP,
	      "executable mmap is unsupported, not false success");
	check(mmap(0, 4096, PROT_READ | PROT_WRITE | PROT_EXEC,
	      MAP_PRIVATE | MAP_ANONYMOUS, -1, 0) == MAP_FAILED && errno == ENOTSUP,
	      "writable executable mmap is denied");
	void *protection_probe = mmap(0, 4096, PROT_READ | PROT_WRITE,
	      MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	check(protection_probe != MAP_FAILED &&
	      mprotect(protection_probe, 4096, PROT_READ | PROT_EXEC) == -1 && errno == ENOSYS,
	      "mprotect RX cannot falsely succeed");
	check(protection_probe != MAP_FAILED &&
	      mprotect(protection_probe, 4096, PROT_NONE) == 0,
	      "mprotect guard installed");
	check(mprotect(protection_probe, 4096, PROT_READ | PROT_WRITE) == 0,
	      "restore owned page access");
	if (protection_probe == MAP_FAILED) return 1;
	volatile unsigned char *probe = protection_probe;
	probe[0] = 0x37;
	/* Bypass musl's public wrapper, which rounds addresses/lengths before
	 * invoking the shim. These malformed values must reach kernel admission. */
	check(syscall(SYS_mprotect, (char *)protection_probe + 1, 1, PROT_NONE) == -1
	      && errno == EINVAL, "unaligned protection rejected");
	check(mprotect(protection_probe, 8192, PROT_NONE) == -1
	      && errno == EINVAL, "protection beyond allocation rejected");
	check(syscall(SYS_mprotect, protection_probe, (size_t)-1, PROT_NONE) == -1
	      && errno == EINVAL, "wrapping protection size rejected");
	check(mprotect(protection_probe, 0, PROT_NONE) == -1
	      && errno == EINVAL, "empty owned protection rejected");
	check(probe[0] == 0x37, "rejected protections preserve readable data");
	probe[0] = 0x73;
	check(probe[0] == 0x73, "rejected protections preserve write access");
	check(mprotect(protection_probe, 4096, PROT_READ) == 0 && probe[0] == 0x73,
	      "read-only transition preserves data");
	check(mprotect(protection_probe, 4096, PROT_READ | PROT_WRITE) == 0,
	      "read-only mapping can return to writable");
	probe[0] = 0x19;
	check(munmap(protection_probe, 4096) == 0, "release protection probe");
	void *guard = mmap(0, 8192, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	check(guard != MAP_FAILED && mprotect((char *)guard + 4096, 4096,
	      PROT_READ | PROT_WRITE) == 0, "enable usable stack suffix");
	if (guard != MAP_FAILED) {
		((volatile char *)guard)[4096] = 42;
		check(munmap(guard, 8192) == 0, "release mixed guard and data pages");
	}
	reservation_checks();
	large_reservation_checks();
	owner_mutex_checks();
	for (int round = 0; round < 128; round++) {
		unsigned char *p = mmap(0, 1 << 20, PROT_READ | PROT_WRITE,
		                       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
		check(p != MAP_FAILED, "repeated owned mmap");
		if (p == MAP_FAILED) return 1;
		check(p[0] == 0 && p[(1 << 20) - 1] == 0, "owned mmap zero fill");
		memset(p, 0x5a, 1 << 20);
		/* As on Linux, part of a mapping can be unmapped; the rest
		 * keeps its contents. */
		check(munmap(p, 4096) == 0, "partial munmap returns its pages");
		check(p[4096] == 0x5a && p[(1 << 20) - 1] == 0x5a,
		      "partial munmap keeps the rest");
		check(munmap(p, 1 << 20) == 0, "whole munmap releases allocation");
		check(munmap(p, 1 << 20) == -1 && errno == EINVAL,
		      "duplicate munmap rejected");
	}
	say("libc-check: hello from musl on CuBit\n");
	/* stdout is the program's stdout stream, not the console. */
	check(printf("libc-check: to the stdout stream\n") > 0 && fflush(stdout) == 0,
	      "stdout writes to the CuBit stream");
	check(isatty(1) == 0, "stdout is a stream, not a terminal");
	check(read(0, (char[1]){0}, 1) < 0, "no implicit stdin");

	void *raw = mmap(0, 1 << 20, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);

	check(raw != MAP_FAILED, "anonymous mmap");
	char *big = malloc(8 << 20);
	if (!big) {
		say("libc-check: malloc 8 MiB failed (errno %d)\nLIBC: FAIL\n", errno);
		return 1;
	}
	memset(big, 0xab, 8 << 20);
	char *small[1000];
	for (int i = 0; i < 1000; i++) small[i] = malloc(i + 1);
	for (int i = 0; i < 1000; i++) free(small[i]);
	check(big && big[(8 << 20) - 1] == (char)0xab, "malloc large and small");
	free(big);

	pthread_t t[8];
	for (long i = 0; i < 8; i++) {
		int error = pthread_create(&t[i], 0, worker, (void *)(i + 1));
		if (error) {
			say("libc-check: pthread_create failed %d\nLIBC: FAIL\n", error);
			return 1;
		}
	}
	struct timespec pause = { 0, 5 * 1000000 };
	nanosleep(&pause, 0);
	pthread_mutex_lock(&lock);
	go = 1;
	pthread_cond_broadcast(&cond);
	pthread_mutex_unlock(&lock);
	long ok = 1;
	for (long i = 0; i < 8; i++) {
		void *r;
		pthread_join(t[i], &r);
		ok &= (long)r == i + 1;
	}
	check(counter == 160000, "pthread mutex across 8 threads");
	check(ok, "__thread variables per thread and join values");
	check(per_thread == 7, "main thread's __thread initial value");

	struct timespec a, b;
	clock_gettime(CLOCK_MONOTONIC, &a);
	usleep(30000);
	clock_gettime(CLOCK_MONOTONIC, &b);
	long ms = (b.tv_sec - a.tv_sec) * 1000 + (b.tv_nsec - a.tv_nsec) / 1000000;
	check(ms >= 30 && ms < 2000, "usleep and clock_gettime");

	/* CLOCK_MONOTONIC reads the clock publication without a system call
	 * where the kernel publishes it (docs/fast-clock.md). */
	{
		enum { clock_reads = 100000 };
		struct timespec first, prev, now;
		int monotonic = 1;
		clock_gettime(CLOCK_MONOTONIC, &first);
		prev = first;
		for (int i = 0; i < clock_reads; i++) {
			clock_gettime(CLOCK_MONOTONIC, &now);
			if (now.tv_sec < prev.tv_sec ||
			    (now.tv_sec == prev.tv_sec && now.tv_nsec < prev.tv_nsec))
				monotonic = 0;
			prev = now;
		}
		long long elapsed = (long long)(prev.tv_sec - first.tv_sec) * 1000000000LL +
			(prev.tv_nsec - first.tv_nsec);
		say("libc-check: clock_gettime ns/read=%lld\n", elapsed / clock_reads);
		check(monotonic, "clock_gettime monotonic over 100000 reads");
	}

	char buf[64];
	snprintf(buf, sizeof buf, "%.3f %e %d %s", 3.14159, 12345.678, -42, "x");
	check(strcmp(buf, "3.142 1.234568e+04 -42 x") == 0, "printf floats");
	check(strtod("2.5e3", 0) == 2500.0, "strtod");

	int v[] = { 5, 3, 9, 1, 7 };
	qsort(v, 5, sizeof v[0], cmp);
	check(v[0] == 1 && v[4] == 9, "qsort");

	/* The main thread's stack, as the start code recorded it. */
	pthread_attr_t sa;
	void *stack_base = 0;
	size_t stack_size = 0;
	int local = 0;
	check(pthread_getattr_np(pthread_self(), &sa) == 0 &&
	      pthread_attr_getstack(&sa, &stack_base, &stack_size) == 0 &&
	      (char *)&local > (char *)stack_base &&
	      (char *)&local < (char *)stack_base + stack_size &&
	      stack_size == (1 << 20), "main thread stack bounds");

	char name[16] = { 0 };
	check(pthread_setname_np(pthread_self(), "libc-main") == 0 &&
	      pthread_getname_np(pthread_self(), name, sizeof name) == 0 &&
	      strcmp(name, "libc-main") == 0, "thread names");

	/* Pipes: in-process objects; poll blocks until another thread writes. */
	int pp[2];
	char byte = 0;
	check(pipe2(pp, O_CLOEXEC | O_NONBLOCK) == 0 &&
	      read(pp[0], &byte, 1) < 0 && errno == EAGAIN, "pipe2, empty non-blocking read");
	pthread_t writer;
	struct pollfd pw = { pp[0], POLLIN, 0 };
	pthread_create(&writer, 0, late_writer, &pp[1]);
	int polled = poll(&pw, 1, -1);
	pthread_join(writer, 0);
	check(polled == 1 && (pw.revents & POLLIN) && read(pp[0], &byte, 1) == 1 &&
	      byte == 'w', "poll wakes when another thread writes a pipe");
	close(pp[1]);
	pw.revents = 0;
	check(poll(&pw, 1, 0) == 1 && (pw.revents & POLLHUP) &&
	      read(pp[0], &byte, 1) == 0 && close(pp[0]) == 0, "pipe end of file");

	int sv[2];
	char two[2] = { 0 };
	check(socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, sv) == 0 &&
	      send(sv[0], "ab", 2, 0) == 2 && read(sv[1], two, 2) == 2 &&
	      two[0] == 'a' && write(sv[1], "z", 1) == 1 &&
	      recv(sv[0], two, 1, 0) == 1 && two[0] == 'z' &&
	      close(sv[0]) == 0 && read(sv[1], two, 1) == 0 && close(sv[1]) == 0,
	      "socketpair both ways and end of file");

	int dp[2], copy;
	check(pipe(dp) == 0 && (copy = fcntl(dp[1], F_DUPFD_CLOEXEC, 0)) >= 0 && copy != dp[1] &&
	      close(dp[1]) == 0 && write(copy, "d", 1) == 1 &&
	      read(dp[0], &byte, 1) == 1 && byte == 'd' && close(copy) == 0 &&
	      read(dp[0], &byte, 1) == 0 && close(dp[0]) == 0,
	      "dup shares the pipe; end of file after the last writer");

	/* Files through filesystem.svc, inside the manifest's scope. */
	struct stat st;
	check(stat("/tls/roots.der", &st) == 0 && S_ISREG(st.st_mode) &&
	      st.st_size > 64, "stat a file in scope");
	int fd = open("/tls/roots.der", O_RDONLY | O_CLOEXEC);
	unsigned char head[4] = { 0 }, again[4] = { 0 };
	check(fd >= 3 && read(fd, head, 4) == 4 && head[0] == 0x30,
	      "open and read (DER begins with a SEQUENCE)");
	check(lseek(fd, 0, SEEK_SET) == 0 && read(fd, again, 4) == 4 &&
	      memcmp(head, again, 4) == 0 &&
	      pread(fd, again, 2, 1) == 2 && again[0] == head[1] &&
	      lseek(fd, 0, SEEK_END) == st.st_size &&
	      read(fd, again, 4) == 0, "lseek, pread and end of file");
	struct stat fst;
	check(fstat(fd, &fst) == 0 && fst.st_size == st.st_size, "fstat");
	unsigned char *mapped = mmap(0, (size_t)st.st_size, PROT_READ,
		MAP_PRIVATE, fd, 0);
	check(mapped != MAP_FAILED && memcmp(mapped, head, 4) == 0, "mmap a file");
	check(munmap(mapped, (size_t)st.st_size) == 0, "release private file copy");
	check(close(fd) == 0 && read(fd, head, 1) < 0 && errno == EBADF,
	      "close");
	FILE *f = fopen("/tls/roots.der", "rb");
	check(f && fgetc(f) == 0x30 && fclose(f) == 0, "stdio fopen");
	DIR *dir = opendir("/tls");
	int found = 0;
	struct dirent *ent;
	while (dir && (ent = readdir(dir)))
		if (!strcmp(ent->d_name, "roots.der") && ent->d_type == DT_REG)
			found = 1;
	check(dir && found && closedir(dir) == 0, "opendir and readdir");
	check(open("/motd.txt", O_RDONLY) < 0 && errno == EACCES,
	      "a file outside the scope is denied");
	check(open("/tls/roots.der", O_WRONLY) < 0 && errno == EACCES,
	      "writing needs a write scope");

	/* File times (docs/self-hosting.md: make needs real mtimes): a write
	 * sets mtime and ctime to the wall clock; the volume's inode number,
	 * type and link count come through fstat and stat. */
	if (mkdir("/libc-check", 0755) < 0 && errno != EEXIST)
		check(0, "make the writable directory");
	int wfd = open("/libc-check/times", O_CREAT | O_TRUNC | O_RDWR | O_CLOEXEC, 0644);
	struct timespec before, after;
	struct stat wst, nst;
	clock_gettime(CLOCK_REALTIME, &before);
	check(wfd >= 3 && write(wfd, "stamp", 5) == 5, "create and write a file");
	clock_gettime(CLOCK_REALTIME, &after);
	check(fstat(wfd, &wst) == 0 && S_ISREG(wst.st_mode) && wst.st_size == 5 &&
	      wst.st_nlink == 1 && wst.st_ino > 2, "fstat: type, size, links, inode");
	/* fsync succeeds on persistent disks and (matching Linux tmpfs/ramdisk)
	 * on a volatile RAM root once dirty pages have been harvested. */
	check(fsync(wfd) == 0, "fsync on a disk that persists");
	/* Whole seconds on ext2: the write's second, within the call. */
	check(wst.st_mtim.tv_sec >= before.tv_sec && wst.st_mtim.tv_sec <= after.tv_sec &&
	      wst.st_ctim.tv_sec == wst.st_mtim.tv_sec,
	      "a write sets mtime and ctime to the wall clock");
	say("libc-check: mtime %ld realtime %ld..%ld\n", (long)wst.st_mtim.tv_sec,
	    (long)before.tv_sec, (long)after.tv_sec);
	check(close(wfd) == 0 && stat("/libc-check/times", &nst) == 0 &&
	      nst.st_ino == wst.st_ino && nst.st_mtim.tv_sec == wst.st_mtim.tv_sec &&
	      nst.st_size == 5, "stat by name agrees with fstat");
	check(stat("/libc-check", &nst) == 0 && S_ISDIR(nst.st_mode) &&
	      nst.st_mtim.tv_sec >= before.tv_sec, "the directory's mtime follows its entries");
	char link[8];
	check(readlink("/libc-check/times", link, sizeof link) < 0 && errno == EINVAL &&
	      readlink("/libc-check/absent", link, sizeof link) < 0 && errno == ENOENT,
	      "readlink: no symbolic links (EINVAL), missing names ENOENT");
	char *real = realpath("/libc-check/times", 0);
	check(real && !strcmp(real, "/libc-check/times"), "realpath");
	free(real);
	check(access("/libc-check/times", R_OK | W_OK) == 0 &&
	      access("/libc-check", W_OK) == 0 &&
	      access("/tls/roots.der", R_OK) == 0 &&
	      access("/tls/roots.der", W_OK) < 0 && errno == EACCES,
	      "access: W_OK follows the write scope");
	int tfd = open("/libc-check/times", O_RDWR | O_CLOEXEC);
	char grown[9] = { 1 };
	check(tfd >= 3 && ftruncate(tfd, 2) == 0 && fstat(tfd, &nst) == 0 && nst.st_size == 2 &&
	      ftruncate(tfd, 9) == 0 && pread(tfd, grown, 9, 0) == 9 &&
	      !memcmp(grown, "st\0\0\0\0\0\0\0", 9) && close(tfd) == 0 &&
	      truncate("/libc-check/times", 0) == 0 && stat("/libc-check/times", &nst) == 0 &&
	      nst.st_size == 0, "ftruncate and truncate shrink and zero-fill");
	int sp[2];
	fd_set rset, wset;
	struct timeval zero = { 0, 0 }, wait10 = { 0, 10000 };
	check(pipe(sp) == 0, "pipe for select");
	FD_ZERO(&rset); FD_SET(sp[0], &rset);
	FD_ZERO(&wset); FD_SET(sp[1], &wset);
	check(select(sp[1] + 1, &rset, &wset, 0, &zero) == 1 &&
	      !FD_ISSET(sp[0], &rset) && FD_ISSET(sp[1], &wset),
	      "select: empty pipe writable, not readable");
	FD_ZERO(&rset); FD_SET(sp[0], &rset);
	check(write(sp[1], "s", 1) == 1 && select(sp[0] + 1, &rset, 0, 0, &wait10) == 1 &&
	      FD_ISSET(sp[0], &rset) && close(sp[0]) == 0 && close(sp[1]) == 0,
	      "select: readable after a write");
	check(unlink("/libc-check/times") == 0, "remove the file");

	/* Regular file duplication (POSIX dup / F_DUPFD_CLOEXEC, used by Rust
	 * File::try_clone in Ladybird RequestServer disk cache): shares offset
	 * and underlying handle; closing the original keeps the clone live. */
	{
		int orig = open("/libc-check/dup-file", O_CREAT | O_TRUNC | O_RDWR, 0644);
		int cloned = orig >= 0 ? fcntl(orig, F_DUPFD_CLOEXEC, 0) : -1;
		int duped = orig >= 0 ? dup(orig) : -1;
		char buf[12] = { 0 };
		struct stat dst;
		int ok = orig >= 3 && cloned >= 0 && cloned != orig && duped >= 0 && duped != orig && duped != cloned
			&& (fcntl(orig, F_GETFD) & FD_CLOEXEC) == 0
			&& (fcntl(cloned, F_GETFD) & FD_CLOEXEC) == FD_CLOEXEC
			&& (fcntl(duped, F_GETFD) & FD_CLOEXEC) == 0
			&& write(orig, "hello world", 11) == 11
			&& lseek(cloned, 0, SEEK_CUR) == 11
			&& lseek(duped, 6, SEEK_SET) == 6
			&& read(orig, buf, 5) == 5 && !memcmp(buf, "world", 5)
			&& close(orig) == 0
			&& close(duped) == 0
			&& pread(cloned, buf, 11, 0) == 11 && !memcmp(buf, "hello world", 11)
			&& fstat(cloned, &dst) == 0 && dst.st_size == 11
			&& close(cloned) == 0
			&& unlink("/libc-check/dup-file") == 0;
		check(ok, "regular file dup and F_DUPFD_CLOEXEC share description across close");
	}

	/* sendfile(2) (used by Ladybird RequestServer HTTP disk cache for
	 * < 4 KiB cached responses): explicit offset leaves file cursor alone;
	 * null offset advances file cursor. */
	{
		int sfd = open("/libc-check/sendfile-src", O_CREAT | O_TRUNC | O_RDWR, 0644);
		int p[2] = { -1, -1 };
		off_t off = 6;
		char out1[16] = { 0 };
		char out2[16] = { 0 };
		int ok = sfd >= 3 && write(sfd, "0123456789ABCDEF", 16) == 16
			&& lseek(sfd, 2, SEEK_SET) == 2
			&& pipe2(p, O_NONBLOCK | O_CLOEXEC) == 0
			&& sendfile(p[1], sfd, &off, 5) == 5
			&& off == 11
			&& lseek(sfd, 0, SEEK_CUR) == 2
			&& read(p[0], out1, 5) == 5 && !memcmp(out1, "6789A", 5)
			&& sendfile(p[1], sfd, 0, 4) == 4
			&& lseek(sfd, 0, SEEK_CUR) == 6
			&& read(p[0], out2, 4) == 4 && !memcmp(out2, "2345", 4)
			&& close(p[0]) == 0 && close(p[1]) == 0
			&& close(sfd) == 0
			&& unlink("/libc-check/sendfile-src") == 0;
		check(ok, "sendfile transfers file bytes to pipe with explicit and null offsets");
	}

	/* Working directory and directory-relative names (self-hosting
	 * item 2): relative names start from the working directory, ".."
	 * leaves it, and the *at calls start from an open directory. */
	char here[64];
	check(getcwd(here, sizeof here) && !strcmp(here, "/"), "getcwd starts at /");
	check(chdir("/libc-check") == 0 && getcwd(here, sizeof here) &&
	      !strcmp(here, "/libc-check"), "chdir and getcwd");
	int rfd = open("relative", O_CREAT | O_TRUNC | O_WRONLY | O_CLOEXEC, 0644);
	check(rfd >= 3 && write(rfd, "r", 1) == 1 && close(rfd) == 0 &&
	      stat("/libc-check/relative", &nst) == 0 && nst.st_size == 1,
	      "a relative name starts from the working directory");
	check(stat("../tls/roots.der", &nst) == 0 && S_ISREG(nst.st_mode) &&
	      stat("./../libc-check/./relative", &nst) == 0,
	      "dot and dot-dot components");
	check(chdir("relative") < 0 && errno == ENOTDIR &&
	      chdir("absent") < 0 && errno == ENOENT &&
	      getcwd(here, sizeof here) && !strcmp(here, "/libc-check"),
	      "chdir refuses files and missing names and stays put");
	int dfd = open("/libc-check", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
	check(dfd >= 3 && mkdirat(dfd, "sub", 0755) == 0 &&
	      (rfd = openat(dfd, "sub/inner", O_CREAT | O_WRONLY | O_CLOEXEC, 0644)) >= 3 &&
	      close(rfd) == 0 && fstatat(dfd, "sub/inner", &nst, 0) == 0 &&
	      faccessat(dfd, "sub/inner", W_OK, 0) == 0 &&
	      renameat(dfd, "sub/inner", dfd, "sub/moved") == 0 &&
	      unlinkat(dfd, "sub/moved", 0) == 0 && unlinkat(dfd, "sub", AT_REMOVEDIR) == 0,
	      "mkdirat, openat, fstatat, faccessat, renameat and unlinkat");
	check(chdir("/") < 0 && errno == EACCES && getcwd(here, sizeof here) &&
	      !strcmp(here, "/libc-check"),
	      "chdir to a directory it may not read is refused");
	check(chdir("/tls") == 0 && fchdir(dfd) == 0 && getcwd(here, sizeof here) &&
	      !strcmp(here, "/libc-check") && close(dfd) == 0, "fchdir");
	check(openat(1, "x", O_RDONLY) < 0 && errno == ENOTDIR &&
	      openat(999, "x", O_RDONLY) < 0 && errno == EBADF,
	      "openat with a non-directory or closed descriptor");
	check(unlink("relative") == 0 && stat("/../../tls/roots.der", &nst) == 0 &&
	      stat("../../../tls/roots.der", &nst) == 0, "dot-dot stops at the root");

	/* Network socket duplication (Tokio/mio + curl F_DUPFD_CLOEXEC):
	 * closing one descriptor keeps the duplicated socket usable. */
	int ns = socket(AF_INET, SOCK_DGRAM | SOCK_CLOEXEC, 0);
	int ns2 = ns >= 0 ? fcntl(ns, F_DUPFD_CLOEXEC, 3) : -1;
	int nerr = -1;
	socklen_t nerr_len = sizeof nerr;
	check(ns >= 3 && ns2 >= 3 && ns2 != ns &&
	      close(ns) == 0 &&
	      getsockopt(ns2, SOL_SOCKET, SO_ERROR, &nerr, &nerr_len) == 0 &&
	      nerr == 0 && close(ns2) == 0,
	      "network socket F_DUPFD_CLOEXEC keeps socket alive across close");

	say("%s\n", failures ? "LIBC: FAIL" : "LIBC: PASS");
	return failures != 0;
}
