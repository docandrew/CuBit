/* <cubit/confinement.h>'s layout, printed as tests/confinement/main.adb
 * prints CuBit.Libc_Confinement_Views' (run.sh compares the two). */
#include <cubit/confinement.h>
#include <stdio.h>

int main(void)
{
	printf("layout capability %zu\n", sizeof(struct cubit_confinement_capability));
	printf("layout place %zu\n", sizeof(struct cubit_confinement_place));
	printf("layout places-offset %zu\n", offsetof(struct cubit_confinement, places));
	printf("layout view %zu\n", sizeof(struct cubit_confinement));
	printf("layout capacities %d %d\n", CUBIT_CONFINEMENT_MAX_CAPABILITIES, CUBIT_CONFINEMENT_MAX_PLACES);
	printf("layout kinds %d %d %d %d\n", CUBIT_CAPABILITY_ENDPOINT, CUBIT_CAPABILITY_NETWORK,
	       CUBIT_CAPABILITY_PUBLICATION, CUBIT_CAPABILITY_VM_CREATE);
	return 0;
}
