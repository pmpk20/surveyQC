#include <stdint.h>
#if defined(__SSE2__)
#include <emmintrin.h>
#endif
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>

/* Exact all-pairs agreement; retain only each row's maximum and match count. */
SEXP C_qc_patterning(SEXP data, SEXP threshold, SEXP minimum) {
    if (TYPEOF(data) != INTSXP || !Rf_isMatrix(data))
        Rf_error("Patterning data must be an integer matrix.");
    const int n = INTEGER(Rf_getAttrib(data, R_DimSymbol))[0];
    const int p = INTEGER(Rf_getAttrib(data, R_DimSymbol))[1];
    const int *x = INTEGER(data);
    int compact = 1;
    for (R_xlen_t k = 0; k < XLENGTH(data); ++k)
        if (x[k] != NA_INTEGER && (x[k] <= 0 || x[k] >= 255)) { compact = 0; break; }
    unsigned char *bytes = NULL;
    int *wide = NULL;
    if (compact) bytes = (unsigned char *) R_alloc((size_t)n * p, sizeof(unsigned char));
    else wide = (int *) R_alloc((size_t)n * p, sizeof(int));
    for (int k = 0; k < p; ++k) for (int i = 0; i < n; ++i) {
        int value = x[i + (R_xlen_t)n * k];
        if (compact) bytes[(R_xlen_t)i * p + k] = value == NA_INTEGER ? 0 : (unsigned char)value;
        else wide[(R_xlen_t)i * p + k] = value;
    }
    const double limit = Rf_asReal(threshold), min_shared = Rf_asReal(minimum);
    SEXP maximum = PROTECT(Rf_allocVector(REALSXP, n));
    SEXP count = PROTECT(Rf_allocVector(INTSXP, n));
    for (int i = 0; i < n; ++i) { REAL(maximum)[i] = NA_REAL; INTEGER(count)[i] = 0; }
    for (int i = 0; i < n; ++i) {
        if ((i & 63) == 0) R_CheckUserInterrupt();
        for (int j = i + 1; j < n; ++j) {
            int shared = 0, same = 0;
            if (compact) {
                const unsigned char *a = bytes + (R_xlen_t)i * p, *b = bytes + (R_xlen_t)j * p;
                int k = 0;
#if defined(__SSE2__)
                /* Exact 16-item reductions, no floating arithmetic or sampling.
                   SSE2 is baseline on x86-64; other architectures use the loop. */
                const __m128i zero = _mm_setzero_si128(), one = _mm_set1_epi8(1);
                __m128i shared_sum = zero, same_sum = zero;
                for (; k + 15 < p; k += 16) {
                    __m128i va = _mm_loadu_si128((const __m128i *)(a + k));
                    __m128i vb = _mm_loadu_si128((const __m128i *)(b + k));
                    __m128i missing = _mm_or_si128(_mm_cmpeq_epi8(va, zero), _mm_cmpeq_epi8(vb, zero));
                    __m128i valid = _mm_andnot_si128(missing, one);
                    shared_sum = _mm_add_epi64(shared_sum, _mm_sad_epu8(valid, zero));
                    same_sum = _mm_add_epi64(same_sum, _mm_sad_epu8(_mm_and_si128(valid, _mm_cmpeq_epi8(va, vb)), zero));
                }
                uint64_t shared_lanes[2], same_lanes[2];
                _mm_storeu_si128((__m128i *)shared_lanes, shared_sum);
                _mm_storeu_si128((__m128i *)same_lanes, same_sum);
                shared = (int)(shared_lanes[0] + shared_lanes[1]);
                same = (int)(same_lanes[0] + same_lanes[1]);
#endif
                for (; k < p; ++k) {
                    int answered = (a[k] != 0) & (b[k] != 0);
                    shared += answered; same += answered & (a[k] == b[k]);
                }
            } else {
                const int *a = wide + (R_xlen_t)i * p, *b = wide + (R_xlen_t)j * p;
                for (int k = 0; k < p; ++k) {
                    int answered = (a[k] != NA_INTEGER) & (b[k] != NA_INTEGER);
                    shared += answered; same += answered & (a[k] == b[k]);
                }
            }
            if (shared == 0 || shared < min_shared) continue;
            double ratio = (double)same / shared;
            if (ISNAN(REAL(maximum)[i]) || ratio > REAL(maximum)[i]) REAL(maximum)[i] = ratio;
            if (ISNAN(REAL(maximum)[j]) || ratio > REAL(maximum)[j]) REAL(maximum)[j] = ratio;
            if (ratio >= limit) { ++INTEGER(count)[i]; ++INTEGER(count)[j]; }
        }
    }
    SEXP result = PROTECT(Rf_allocVector(VECSXP, 2));
    SET_VECTOR_ELT(result, 0, maximum); SET_VECTOR_ELT(result, 1, count);
    UNPROTECT(3);
    return result;
}

/* Sparse posting-list cosine: accumulate only document pairs sharing a term.
   Column order is identical to the original dense cross-product. */
SEXP C_qc_text_similarity(SEXP weights) {
    if (TYPEOF(weights) != REALSXP || !Rf_isMatrix(weights))
        Rf_error("Text weights must be a numeric matrix.");
    int n = INTEGER(Rf_getAttrib(weights, R_DimSymbol))[0];
    int terms = INTEGER(Rf_getAttrib(weights, R_DimSymbol))[1];
    const double *w = REAL(weights);
    SEXP dots = PROTECT(Rf_allocMatrix(REALSXP, n, n));
    double *d = REAL(dots);
    for (R_xlen_t k = 0; k < XLENGTH(dots); ++k) d[k] = 0;
    int *rows = (int *) R_alloc(n, sizeof(int));
    for (int term = 0; term < terms; ++term) {
        if ((term & 31) == 0) R_CheckUserInterrupt();
        int used = 0;
        const double *column = w + (R_xlen_t)n * term;
        for (int i = 0; i < n; ++i) if (column[i] != 0) rows[used++] = i;
        for (int a = 0; a < used; ++a) for (int b = a + 1; b < used; ++b) {
            int i = rows[a], j = rows[b];
            d[i + (R_xlen_t)n * j] += column[i] * column[j];
        }
    }
    SEXP result = PROTECT(Rf_allocVector(REALSXP, n));
    for (int i = 0; i < n; ++i) REAL(result)[i] = 0;
    for (int j = 0; j < n; ++j) for (int i = 0; i < j; ++i) {
        double value = d[i + (R_xlen_t)n * j];
        if (value > REAL(result)[i]) REAL(result)[i] = value;
        if (value > REAL(result)[j]) REAL(result)[j] = value;
    }
    UNPROTECT(2);
    return result;
}

static const R_CallMethodDef CallEntries[] = {
    {"C_qc_patterning", (DL_FUNC) &C_qc_patterning, 3},
    {"C_qc_text_similarity", (DL_FUNC) &C_qc_text_similarity, 1},
    {NULL, NULL, 0}
};

void attribute_visible R_init_surveyQC(DllInfo *dll) {
    R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}
