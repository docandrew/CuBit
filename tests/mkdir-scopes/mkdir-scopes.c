/* tests/mkdir-scopes: mkdir's answers on CuBit, by where the path is
 * relative to the caller's own scopes (filesystem.svc's mkdir rule):
 * - one of its scope places, or a directory above one, that exists: EEXIST
 *   (the caller knows: its grant lives beneath it); one that does not
 *   exist: EACCES;
 * - inside a scope it may create in: POSIX (created, then EEXIST);
 * - inside a scope it may only read: EEXIST if it exists, else EACCES;
 * - anywhere else: EACCES, whether or not it exists (never ENOENT: no
 *   oracle for what exists outside its scopes).
 * Each check is one PASS or FAIL line; the last says MKDIR-SCOPES: PASS
 * or FAIL.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <cubit/debug.h>
#include <errno.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static int failures;

static void check(const char *path, int expected_errno, const char *what)
{
	errno = 0;
	int result = mkdir(path, 0755);
	int got = result == 0 ? 0 : errno;
	char line[320];
	int ok = got == expected_errno;
	int n = snprintf(line, sizeof line, "mkdir-scopes: %s (%s: %s) %s\n", what, path,
		got == 0 ? "created" : strerror(got), ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1)
		n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok)
		failures++;
}

/* access(path, mode): 0 or the errno it gave (fontconfig asks W_OK of its
 * cache directory, and makes it writable with chmod when refused). */
static void check_access(const char *path, int mode, int expected_errno, const char *what)
{
	errno = 0;
	int got = access(path, mode) == 0 ? 0 : errno;
	char line[320];
	int ok = got == expected_errno;
	int n = snprintf(line, sizeof line, "mkdir-scopes: %s (%s: %s) %s\n", what, path,
		got == 0 ? "allowed" : strerror(got), ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1)
		n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok)
		failures++;
}

int main(void)
{
	/* A file operation first, as any real program makes before its
	 * directories: the libc's request queue is open from here on. */
	struct stat inside;
	stat("@nvme:0/mkdir-scopes/inside", &inside);
	check("@nvme:0", EEXIST, "the volume above its scopes exists");
	check("@nvme:0/mkdir-scopes", EEXIST, "the directory above its scopes exists");
	check("@nvme:0/mkdir-scopes/inside", EEXIST, "its scope place exists");
	check("@nvme:0/mkdir-scopes/inside/new", 0, "inside a scope it may create in, created");
	check("@nvme:0/mkdir-scopes/inside/new", EEXIST, "and then it exists");
	check("@nvme:0/mkdir-scopes/readonly/sub", EEXIST, "inside a scope it may only read, an existing one exists");
	check("@nvme:0/mkdir-scopes/readonly/new", EACCES, "inside a scope it may only read, a new one is refused");
	check("@nvme:0/mkdir-scopes/sibling", EACCES, "an existing place outside its scopes is refused");
	check("@nvme:0/mkdir-scopes/absent", EACCES, "an absent place outside its scopes is refused, not unknown");
	check("@nvme:0/nowhere/deeper", EACCES, "an absent path elsewhere is refused, not unknown");
	check("@nvme:0/not-a-scope", EACCES, "an absent path beside its scopes is refused");
	check("@system/@nvme:0", EACCES, "a volume's name under the system volume is outside its scopes and absent: refused");
	check("@nvme:0/mkdir-scopes/missing", EACCES, "a directory above a scope that does not exist is refused, not said to exist");
	/* A scope place not made yet, then a directory in it, each step as
	 * Ladybird's Core::Directory::create makes a profile's directories:
	 * every ancestor first. */
	check("@nvme:0/mkdir-scopes/fresh", 0, "its scope place not made yet, created");
	check("@nvme:0/mkdir-scopes/fresh/data", 0, "and a directory in it, created");
	check_access("@nvme:0/mkdir-scopes/inside/new", W_OK, 0, "a directory it made in a writable scope may be written");
	check_access("@nvme:0/mkdir-scopes/fresh/data", W_OK, 0, "and one in a scope it made itself");
	check_access("@nvme:0/mkdir-scopes/readonly/sub", W_OK, EACCES, "a directory in a read-only scope may not be written");
	const char *verdict = failures == 0 ? "MKDIR-SCOPES: PASS\n" : "MKDIR-SCOPES: FAIL\n";
	cubit_debug_write(verdict, strlen(verdict));
	return failures == 0 ? 0 : 1;
}
