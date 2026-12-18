/* --------------------------------------------------------------------------
 Forked from rlang at:

 Version: 1.3.0.9000;
 Commit: c6c65ba174bf4d06a91bf63e4e535d351c0d51fa;
 URL: https://github.com/r-lib/rlang/commit/c6c65ba174bf4d06a91bf63e4e535d351c0d51fa

-------------------------------------------------------------------------- */

/* --------------------------------------------------------------------------
# MIT License

Copyright (c) 2026 rlang authors
Copyright (c) 2026 hashit authors

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
-------------------------------------------------------------------------- */

#define XXH_INLINE_ALL
#include "xxhash.h"

#include <inttypes.h>
#include <stdio.h>

#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>


/* ----------------------------------------------------------------------
 * Declarations
 * ---------------------------------------------------------------------- */
struct exec_data {
    SEXP x;
    XXH3_state_t* p_xx_state;
};

struct global_r_syms {
    SEXP function;
    SEXP srcref;
    SEXP srcfile;
    SEXP wholeSrcref;
};

struct global_r_syms r_syms;

/* ----------------------------------------------------------------------
 * Prototypes
 * ---------------------------------------------------------------------- */
static SEXP hash_impl(void* p_data);
static void hash_cleanup(void* p_data);
static void hash_object(XXH3_state_t* p_state, SEXP x);
static SEXP hash_value(XXH3_state_t* p_xx_state);
static void hash_feed(XXH3_state_t* p_state, const void* data, size_t len);
static void hash_feed_int(XXH3_state_t* p_state, int x);
static void hash_feed_ssize(XXH3_state_t* p_state, R_xlen_t x);
static void hash_feed_ptr(XXH3_state_t* p_state, const void* ptr);
static void hash_feed_vector_data(XXH3_state_t* p_state, SEXP x, int type, R_xlen_t n);
static bool is_srcref_tag(SEXP tag);
static SEXP hash_attribs_cb(SEXP tag, SEXP value, void* data);
static double hash_normalise_dbl(double x);
static SEXP hash_file_impl(void* p_data);
FILE* r_fopen(SEXP path, const char* mode)
;
/* ----------------------------------------------------------------------
 * R INTERFACE - OBJECT HASH
 * ---------------------------------------------------------------------- */

SEXP hash_(SEXP x)
{
    // Allocate the hash state
    XXH3_state_t* p_xx_state = XXH3_createState();
    if (p_xx_state == NULL)
        Rf_error("Unable to allocate state for internal hash algorithm.");

    XXH_errorcode err = XXH3_128bits_reset(p_xx_state);
    if (err == XXH_ERROR) {
        XXH3_freeState(p_xx_state);
        Rf_error("Can't initialize hash state.");
    }


    // Bundle up the input object and the hash state
    // Note: This is done as we want to use R_ExecWithCleanup to handle cleaning
    //       up on errors, user interrupt etc etc
    struct exec_data data = {
        .x = x,
        .p_xx_state = p_xx_state,
    };

    // TODO - This is what rlang did but I need to investigate whether there are
    //        benefits to using R_UnwindProtect() instead.
    return R_ExecWithCleanup(hash_impl, &data, hash_cleanup, &data);
}

/* ----------------------------------------------------------------------
 * R INTERFACE - FILE HASH
 * ---------------------------------------------------------------------- */

SEXP hash_file(SEXP path) {

    if (!Rf_isScalarString(path))
        Rf_error("`path` must be a string.");

    SEXP const* p_path = STRING_PTR_RO(path);

    SEXP elt = p_path[0];
    if (elt == NA_STRING)
        Rf_error("`path` must be a non-missing string.");

    XXH3_state_t* p_xx_state = XXH3_createState();
    if (p_xx_state == NULL)
        Rf_error("Unable to allocate state for internal hash algorithm.");

    XXH_errorcode err = XXH3_128bits_reset(p_xx_state);
    if (err == XXH_ERROR) {
        XXH3_freeState(p_xx_state);
        Rf_error("Can't initialize hash state.");
    }

    // Bundle up the input object and the hash state
    // Note: This is done as we want to use R_ExecWithCleanup to handle cleaning
    //       up on errors, user interrupt etc etc
    struct exec_data data = {
        .x = elt,
        .p_xx_state = p_xx_state,
    };

    // TODO - This is what rlang did but I need to investigate whether there are
    //        benefits to using R_UnwindProtect() instead.
    return R_ExecWithCleanup(hash_file_impl, &data, hash_cleanup, &data);
}

/* ----------------------------------------------------------------------
 * R INTERFACE - INITIALISE SYMBOLS
 * ---------------------------------------------------------------------- */
SEXP init_r_syms()
{
    r_syms.function = Rf_install("function");
    R_PreserveObject(r_syms.function);
    MARK_NOT_MUTABLE(r_syms.function);

    r_syms.srcref = Rf_install("srcref");
    R_PreserveObject(r_syms.srcref);
    MARK_NOT_MUTABLE(r_syms.srcref);

    r_syms.srcfile = Rf_install("srcfile");
    R_PreserveObject(r_syms.srcfile);
    MARK_NOT_MUTABLE(r_syms.srcfile);

    r_syms.wholeSrcref = Rf_install("wholeSrcref");
    R_PreserveObject(r_syms.wholeSrcref);
    MARK_NOT_MUTABLE(r_syms.wholeSrcref);

    return R_NilValue;
}

/* ----------------------------------------------------------------------
 * R INTERFACE - RELEASE SYMBOLS
 * ---------------------------------------------------------------------- */
SEXP release_r_syms()
{
    R_ReleaseObject(r_syms.function);
    R_ReleaseObject(r_syms.srcref);
    R_ReleaseObject(r_syms.srcfile);
    R_ReleaseObject(r_syms.wholeSrcref);
    return R_NilValue;
}

/* ----------------------------------------------------------------------
 * R INTERFACE - FOR TESTS ONLY
 * ---------------------------------------------------------------------- */
SEXP ptr_init(void) {
    static int a = 1;
    return R_MakeExternalPtr(&a, R_NilValue, R_NilValue);
}


/* ----------------------------------------------------------------------
 * Internals
 * ---------------------------------------------------------------------- */

static SEXP hash_impl(void* p_data) {
    struct exec_data* p_exec_data = (struct exec_data*) p_data;
    SEXP x = p_exec_data->x;
    XXH3_state_t* p_xx_state = p_exec_data->p_xx_state;
    hash_object(p_xx_state, x);
    return hash_value(p_xx_state);
}

static SEXP hash_file_impl(void* p_data) {
    struct exec_data* p_exec_data = (struct exec_data*) p_data;
    SEXP elt = p_exec_data->x;
    XXH3_state_t* p_xx_state = p_exec_data->p_xx_state;
    static size_t const CHUNK_SIZE = 64 * 1024;
    void* buf = (void*) R_alloc(CHUNK_SIZE, sizeof(char));
    FILE* fp = r_fopen(elt, "rb");
    if (fp == NULL)
        Rf_error("Can't open file: %s.", Rf_translateChar(elt));

    size_t n_read;
    while ((n_read = fread(buf, 1, CHUNK_SIZE, fp)) > 0) {
        XXH_errorcode err = XXH3_128bits_update(p_xx_state, buf, n_read);
        if (err == XXH_ERROR) {
            fclose(fp);
            Rf_error("Can't update hash state.");
        }
    }
    fclose(fp);

    return hash_value(p_xx_state);
}

static void hash_cleanup(void* p_data) {
    struct exec_data* p_exec_data = (struct exec_data*) p_data;
    XXH3_state_t* p_xx_state = p_exec_data->p_xx_state;
    XXH3_freeState(p_xx_state);
}

// Feed the type tag, then user-visible data, then attributes
static void hash_object(XXH3_state_t* p_state, SEXP x)
{

    // Feed in the type of x
    int type = TYPEOF(x);
    hash_feed_int(p_state, type);

    // Vector-like S4 objects only differ from regular objects by the S4 bit. We
    // hash it here to disambiguate. This can be extended to a bitfield if needed.
    hash_feed_int(p_state, Rf_isS4(x));

    // Now handle the data depending on the type
    switch (type)
    {
        // NULL has no data
        case NILSXP:
            break;

        case LGLSXP:
        case INTSXP:
        case REALSXP:
        case CPLXSXP:
        case RAWSXP:
        case STRSXP:
        case VECSXP:
        case EXPRSXP:
        {
            R_xlen_t n = Rf_xlength(x);
            hash_feed_ssize(p_state, n);
            hash_feed_vector_data(p_state, x, type, n);
            break;
        }

        case LISTSXP:
        case LANGSXP:
        case DOTSXP:
        {
            R_xlen_t n = Rf_xlength(x);

            // The parser stores srcref info as a 4th element on `function` calls.
            // disregard srcrefs, stop after the 3rd node (formals, body, env).
            if (type == LANGSXP && CAR(x) == r_syms.function && n > 3)
            {
                n = 3;
            }

            hash_feed_ssize(p_state, n);
            SEXP node = x;
            for (R_xlen_t i = 0; i < n; i++, node = CDR(node))
            {
                hash_object(p_state, TAG(node));
                hash_object(p_state, CAR(node));
            }
            break;
        }

        case CLOSXP:
            hash_object(p_state, R_ClosureFormals(x));
            // `R_ClosureExpr()` unwraps bytecode, so compiled and uncompiled closures hash identically.
            hash_object(p_state, R_ClosureExpr(x));
            hash_feed_ptr(p_state, (const void*) R_ClosureEnv(x));
            break;

        // S4 objects that extend a basic type (e.g. `contains = "numeric"`)
        // have the SEXPTYPE of the underlying vector, so they are hashed by
        // the corresponding case above. Only pure S4 objects land here;
        // their slots are stored as attributes, which are walked below.
        case OBJSXP:
            break;

        case SYMSXP:
        {
            const char* name = CHAR(PRINTNAME(x));
            size_t len = strlen(name);
            hash_feed_int(p_state, (int) len); // This should be safe (symbol name shouldn't exceed int)
            hash_feed(p_state, name, len);
            break;
        }

        case ENVSXP:
        case BUILTINSXP:
        case SPECIALSXP:
            hash_feed_ptr(p_state, (const void*) x);
            break;

        case EXTPTRSXP:
            hash_feed(p_state, R_ExternalPtrAddr(x), sizeof(void* ));
            break;

        default:
            Rf_error("Type `%s` can't be hashed.", CHAR(Rf_type2str(type)));
    }

    R_mapAttrib(x, &hash_attribs_cb, p_state);
}

// Finalize the hash state into a 128-bit digest and format it as a
// 32-character lowercase hex string (two 64-bit halves, zero-padded)
static SEXP hash_value(XXH3_state_t* p_xx_state) {
    XXH128_hash_t hash = XXH3_128bits_digest(p_xx_state);
    XXH64_hash_t high = hash.high64;
    XXH64_hash_t low = hash.low64;
    char out[32 + 1];
    int nbytes = snprintf(out, sizeof(out), "%016" PRIx64 "%016" PRIx64, high, low);
    if (nbytes < 0)
        Rf_error("Unable to write hash string.");
    SEXP value = PROTECT(Rf_mkCharCE(out, CE_UTF8));
    SEXP result = Rf_ScalarString(value);
    UNPROTECT(1);
    return result;

}

// Update the hash state with incoming bytes. Everything feeds through here.
static void hash_feed(XXH3_state_t* p_state, const void* data, size_t len)
{
    XXH_errorcode err = XXH3_128bits_update(p_state, data, len);
    if (err == XXH_ERROR)
        Rf_error("Can't update hash state.");
}

static void hash_feed_int(XXH3_state_t* p_state, int x) {
    hash_feed(p_state, &x, sizeof(int));
}

// Always feed as 8 bytes so hashes are stable across 32/64-bit platforms
static void hash_feed_ssize(XXH3_state_t* p_state, R_xlen_t x) {
    int64_t len = (int64_t) x;
    hash_feed(p_state, &len, sizeof(int64_t));
}

static void hash_feed_ptr(XXH3_state_t* p_state, const void* ptr) {
    hash_feed(p_state, &ptr, sizeof(ptr));
}

static void hash_feed_vector_data(XXH3_state_t* p_state, SEXP x, int type, R_xlen_t n)
{

    switch (type)
    {
        case LGLSXP:
            hash_feed(p_state, LOGICAL_RO(x), (size_t) n * sizeof(int));
            break;

        case INTSXP:
            hash_feed(p_state, INTEGER_RO(x), (size_t) n * sizeof(int));
            break;

        case REALSXP:
        {
            const double* v_x = REAL_RO(x);
            for (R_xlen_t i = 0; i < n; i++)
            {
                double val = hash_normalise_dbl(v_x[i]);
                hash_feed(p_state, &val, sizeof(double));
            }
            break;
        }

        case CPLXSXP:
        {
            const Rcomplex*  p_x = COMPLEX_RO(x);
            for (R_xlen_t i = 0; i < n; i++)
            {
                double re = hash_normalise_dbl(p_x[i].r);
                double im = hash_normalise_dbl(p_x[i].i);
                hash_feed(p_state, &re, sizeof(double));
                hash_feed(p_state, &im, sizeof(double));
            }
            break;
        }

        case RAWSXP:
            hash_feed(p_state, RAW_RO(x), (size_t) n);
            break;

        case STRSXP:
        {
            const SEXP* p_x = STRING_PTR_RO(x);
            for (R_xlen_t i = 0; i < n; i++)
            {
                SEXP elt = p_x[i];
                if (elt == NA_STRING)
                {
                    hash_feed_int(p_state, 1);
                }
                else
                {
                    hash_feed_int(p_state, 0);
                    int enc = (int) Rf_getCharCE(elt);
                    int len = LENGTH(elt);
                    hash_feed_int(p_state, enc);
                    hash_feed_int(p_state, len);
                    hash_feed(p_state, CHAR(elt), (size_t) len);
                }
            }
            break;
        }

        case VECSXP:
        {
            const SEXP* v_x = VECTOR_PTR_RO(x);
            for (R_xlen_t i = 0; i < n; i++)
            {
                hash_object(p_state, v_x[i]);
            }
            break;
        }

        case EXPRSXP:
            for (R_xlen_t i = 0; i < n; ++i)
            {
                hash_object(p_state, VECTOR_ELT(x, i));
            }
            break;

        default:
            Rf_error("Hmmm - this should not have happened!"); // TODO - improve this
    }
}


static bool is_srcref_tag(SEXP tag)
{
    return tag == r_syms.srcref || tag == r_syms.srcfile || tag == r_syms.wholeSrcref;;
}

static SEXP hash_attribs_cb(SEXP tag, SEXP value, void* data) {
    XXH3_state_t* p_state = (XXH3_state_t*) data;
    if (is_srcref_tag(tag)) {
        return NULL;
    }
    hash_object(p_state, tag);
    hash_object(p_state, value);
    return NULL;
}

// Match `identical()` semantics: all NA variants -> NA_REAL,
// all NaN variants -> R_NaN, -0.0 -> +0.0
static double hash_normalise_dbl(double x)
{
    if (R_IsNA(x))
        return NA_REAL;

    if (R_IsNaN(x))
        return R_NaN;

    if (x == 0.0)
        return 0.0;

    return x;
}

/* ----------------------------------------------------------------------
 * For file hash
 * ---------------------------------------------------------------------- */

#ifdef _WIN32
#include <windows.h>
#endif

// This is needed to support wide character paths on windows.
// `path` is a CHARSXP containing the file path.
FILE* r_fopen(SEXP path, const char* mode) {
    FILE* out;
    const void* vmax = vmaxget();

#ifdef _WIN32
    const char* path_c = Rf_translateCharUTF8(path);

    // First convert the mode to the wide equivalent.
    // Only usage is 2 characters ("rb") so max 8 bytes + 2 byte null.
    wchar_t mode_w[10];
    MultiByteToWideChar(CP_UTF8, 0, mode, -1, mode_w, 9);

    // Then convert the path
    size_t len = MultiByteToWideChar(CP_UTF8, 0, path_c, -1, NULL, 0);
    if (len <= 0)
        Rf_error("Can't convert file to Unicode: %s.", path_c);

    wchar_t* buf = (wchar_t*) R_alloc(len, sizeof(wchar_t));
    if (buf == NULL)
        Rf_error("Can't allocate buffer of size %zu", len);

    MultiByteToWideChar(CP_UTF8, 0, path_c, -1, buf, len);
    out = _wfopen(buf, mode_w);
#else
    out = fopen(Rf_translateChar(path), mode);
#endif

    vmaxset(vmax);
    return out;
}




