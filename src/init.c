/* Registration of the C routines of psfplus. */

#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

extern SEXP psf_kmeans_hw(SEXP, SEXP, SEXP, SEXP, SEXP);

static const R_CallMethodDef CallEntries[] = {
    {"psf_kmeans_hw", (DL_FUNC) &psf_kmeans_hw, 5},
    {NULL, NULL, 0}
};

void R_init_psfplus(DllInfo *dll)
{
    R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
}
