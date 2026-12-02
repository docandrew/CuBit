/* Typed parameters for a C program (tests/c-parameters): the value its
 * launcher passed, checked against the signature this program is built
 * with (startup.h, ccl-manifest --c-output), and its raw argv alongside.
 * Verdicts go to the kernel console. */
#include <stdio.h>
#include <string.h>
#include <cubit/debug.h>
#include "startup.h"

static int failures;

static void say(const char *name, int ok)
{
	char line[256];
	int n = snprintf(line, sizeof line, "param-check: %s %s\n", name, ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1) n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok) failures++;
}

int main(int argc, char **argv)
{
	char value[1024];
	long length = cubit_parameters(value, sizeof value);
	say("the launcher's parameter value is found", length > 0);
	if (length > 0) {
		value[length < (long)sizeof value ? length : (long)sizeof value - 1] = 0;
		cubit_debug_write("param-check: value ", 19);
		cubit_debug_write(value, strlen(value));
		cubit_debug_write("\n", 1);
	}
	say("the value carries data_file", length > 0 && strstr(value, "data_file => \"@nvme:0/data/x.dat\"") != NULL);
	say("the value carries count", length > 0 && strstr(value, "count => 3") != NULL);
	char tiny[4];
	say("a value longer than the buffer is refused", cubit_parameters(tiny, sizeof tiny) == CUBIT_PARAMETERS_TOO_LONG);
	say("argv is the launcher's, beside the value", argc == 2 && strcmp(argv[1], "extra") == 0);
	return failures == 0 ? 0 : 1;
}
