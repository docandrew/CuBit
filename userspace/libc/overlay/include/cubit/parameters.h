/*
 * CuBit libc: a program's typed parameters (docs/ccl-launch-parameters.md).
 *
 * The launcher passes a value of the record the program's manifest declares
 * (parameters =>); procmgr checks it against the program's signature. This
 * gives its canonical CCL source, after checking it was checked against
 * identity, the 32-byte signature identity the program was built with
 * (ccl-manifest --c-output emits cubit_parameters_identity). There is no
 * environment: this is how a program is configured at launch.
 */
#ifndef _CUBIT_PARAMETERS_H
#define _CUBIT_PARAMETERS_H
#include <stddef.h>
#ifdef __cplusplus
extern "C" {
#endif
enum {
	CUBIT_PARAMETERS_NO_LAUNCH_BLOCK = -1,
	CUBIT_PARAMETERS_NONE = -2,
	CUBIT_PARAMETERS_MALFORMED = -3,
	CUBIT_PARAMETERS_OTHER_SIGNATURE = -4,
	CUBIT_PARAMETERS_TOO_LONG = -5,
};
/* Copies the value (not terminated) into value, at most maximum bytes, and
 * returns its length, or one of the negative outcomes above. */
long cubit_launch_parameters(const unsigned char identity[32], char *value, size_t maximum);
#ifdef __cplusplus
}
#endif
#endif
