// Included before each Fulminate source file when building libcn_austen.o.
// With heap ownership checking, Austen refuses a target that refers to stdio or
// exit. It reports a failed check as a crash, so nothing needs to be printed.
#include <stdio.h>
#include <stdlib.h>

#define printf(...) ((void)0)
#define fprintf(...) ((void)0)
#define exit(status) ((void)(status), abort())
