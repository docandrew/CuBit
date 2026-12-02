/* tests/file-locks: POSIX record locks in one process (the libc's fcntl
 * F_GETLK, F_SETLK, F_SETLKW), as SQLite takes them on its database: a
 * process's own locks never conflict, so every request succeeds and
 * F_GETLK finds nothing in the way (F_UNLCK); a malformed request is
 * EINVAL. Each check is one PASS or FAIL line; the last says
 * FILE-LOCKS: PASS or FAIL.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <cubit/debug.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <string.h>
#include <unistd.h>

static int failures;

static void say(const char *what, int ok)
{
	char line[256];
	int n = snprintf(line, sizeof line, "file-locks: %s %s\n", what, ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1)
		n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok)
		failures++;
}

static int lock(int fd, int command, short type, off_t start, off_t length)
{
	struct flock request = { .l_type = type, .l_whence = SEEK_SET, .l_start = start, .l_len = length };
	return fcntl(fd, command, &request);
}

int main(void)
{
	int fd = open("@nvme:0/file-locks/database", O_RDWR | O_CREAT, 0644);
	say("the file opens", fd >= 0);
	if (fd >= 0) {
		/* SQLite's pending, shared and reserved bytes, then an exclusive lock. */
		say("a read lock is taken (F_SETLK)", lock(fd, F_SETLK, F_RDLCK, 1073741824, 1) == 0);
		say("a write lock is taken (F_SETLK)", lock(fd, F_SETLK, F_WRLCK, 1073741825, 1) == 0);
		say("a write lock is waited for and taken (F_SETLKW)", lock(fd, F_SETLKW, F_WRLCK, 0, 0) == 0);
		struct flock query = { .l_type = F_WRLCK, .l_whence = SEEK_SET, .l_start = 0, .l_len = 0 };
		say("nothing of another process is in the way (F_GETLK: F_UNLCK)",
			fcntl(fd, F_GETLK, &query) == 0 && query.l_type == F_UNLCK);
		say("the locks are released (F_UNLCK)", lock(fd, F_SETLK, F_UNLCK, 0, 0) == 0);
		errno = 0;
		say("a lock of no known type is refused (EINVAL)", lock(fd, F_SETLK, 7, 0, 0) == -1 && errno == EINVAL);
		close(fd);
	}
	const char *verdict = failures == 0 ? "FILE-LOCKS: PASS\n" : "FILE-LOCKS: FAIL\n";
	cubit_debug_write(verdict, strlen(verdict));
	return failures == 0 ? 0 : 1;
}
