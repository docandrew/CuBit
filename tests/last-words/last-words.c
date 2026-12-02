/* tests/last-words: says why it gives up, on its standard error, and exits
 * with 1. The headless test checks that logstore reports that line with
 * the program's ending (procmgr's registrar notice carries the outcome),
 * so a failed program's reason is seen without asking for its logs.
 * SPDX-License-Identifier: GPL-3.0-or-later */
#include <stdio.h>

int main(void)
{
	fprintf(stderr, "last-words: the reason it gave up\n");
	fflush(stderr);
	return 1;
}
