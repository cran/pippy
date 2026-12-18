#include <R.h>
#include <Rinternals.h>
#include <stdlib.h> // for NULL
#include <R_ext/Rdynload.h>

/* .Call calls */
extern SEXP hash_(SEXP);
extern SEXP init_r_syms();
extern SEXP release_r_syms();
extern SEXP ptr_init();
extern SEXP hash_file(SEXP path);

static const R_CallMethodDef CallEntries[] = {
    {"hash_",      (DL_FUNC) &hash_,      1},
    {"hash_file",      (DL_FUNC) &hash_file,      1},
    {"init_r_syms",      (DL_FUNC) &init_r_syms,      0},
    {"release_r_syms",      (DL_FUNC) &release_r_syms,      0},
    {"ptr_init",      (DL_FUNC) &ptr_init,      0},
    {NULL, NULL, 0}
};

void R_init_pippy(DllInfo *dll)
{
    R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}

