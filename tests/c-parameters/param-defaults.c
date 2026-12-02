/* Typed parameters with declared defaults (tests/c-parameters): launched
 * without a value, this program gets Param_Defaults' declared defaults,
 * every field named. Verdicts go to the kernel console.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>
#include <string.h>
#include <cubit/debug.h>
#include "startup.h"

static int failures;

static void say(const char *name, int ok)
{
	char line[256];
	int n = snprintf(line, sizeof line, "param-defaults: %s %s\n", name, ok ? "PASS" : "FAIL");
	if (n > (int)sizeof line - 1) n = sizeof line - 1;
	cubit_debug_write(line, (size_t)n);
	if (!ok) failures++;
}

int main(void)
{
	char value[1024];
	long length = cubit_parameters(value, sizeof value);
	if (length > 0)
		value[length < (long)sizeof value ? length : (long)sizeof value - 1] = 0;
	say("a value is found though the launch gave none", length > 0);
	say("it carries mode's default", length > 0 && strstr(value, "mode => Check_Mode.Thorough") != NULL);
	say("it carries verbose's default", length > 0 && strstr(value, "verbose => true") != NULL);
	say("it carries start_url's String default",
	    length > 0 && strstr(value, "start_url => \"about:blank\"") != NULL);
	say("it carries title's String default, escapes kept",
	    length > 0 && strstr(value, "title => \"say \\\"hi\\\"\"") != NULL);
	say("it carries rounds' number default", length > 0 && strstr(value, "rounds => 3") != NULL);
	return failures == 0 ? 0 : 1;
}
