#include <stdlib.h> // for NULL
#include <R_ext/Rdynload.h>

/* FIXME:
   Check these declarations against the C/Fortran source code.
*/

/* .C calls */
extern void negloglik(void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *);
extern void negloglik_joint(void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *);

static const R_CMethodDef CEntries[] = {
    {"negloglik", (DL_FUNC) &negloglik, 14},
    {"negloglik_joint", (DL_FUNC) &negloglik_joint, 17},
    {NULL, NULL, 0}
};

void R_init_serocalculator(DllInfo *dll)
{
    R_registerRoutines(dll, CEntries, NULL, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
    /* .C() callers must pass the registered symbol, not its name as a string */
    R_forceSymbols(dll, TRUE);
}
