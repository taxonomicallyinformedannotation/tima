/**
 * @file mgf_peaks.c
 * @brief MGF peak-line parser with fast ASCII decimal conversion and
 *        stable pointer-swapping bottom-up merge sort.
 */
#include "tima.h"

#include <ctype.h>
#include <stdlib.h>
#include <string.h>

static const double POW10_TABLE[16] = {
    1.0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7,
    1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15
};

static int is_mgf_sep(char c) {
    return c == ' ' || c == '\t';
}

/* Fast parser for plain ASCII decimals with <= 15 total digits (no exponent).
 * Returns 1 and writes *out on success; returns 0 to fall back to R_strtod. */
static int try_parse_fast_decimal(const char *start, const char *end, double *out) {
    const char *p = start;
    int neg = 0;
    if (*p == '-') {
        neg = 1;
        ++p;
    } else if (*p == '+') {
        ++p;
    }
    if (p >= end) {
        return 0;
    }
    unsigned long long mant = 0ULL;
    int digits = 0;
    int frac_digits = 0;
    int seen_dot = 0;
    while (p < end) {
        unsigned char c = (unsigned char) *p;
        if (c >= '0' && c <= '9') {
            if (digits >= 15) {
                return 0;
            }
            mant = mant * 10ULL + (unsigned long long) (c - '0');
            ++digits;
            if (seen_dot) {
                ++frac_digits;
            }
            ++p;
        } else if (c == '.' && !seen_dot) {
            seen_dot = 1;
            ++p;
        } else {
            return 0;
        }
    }
    if (digits == 0) {
        return 0;
    }
    double val = (double) mant;
    if (frac_digits > 0) {
        val /= POW10_TABLE[frac_digits];
    }
    *out = neg ? -val : val;
    return 1;
}

/* Parse an MGF numeric token matching R's as.double() semantics. */
static double parse_mgf_double(const char *start, const char *end, int *warn_na) {
    size_t len = (size_t) (end - start);
    if (len == 2 && start[0] == 'N' && start[1] == 'A') {
        return NA_REAL;
    }
    double fast_val = 0.0;
    if (try_parse_fast_decimal(start, end, &fast_val)) {
        return fast_val;
    }

    char stack_buf[128];
    char *buf = stack_buf;
    if (len >= sizeof(stack_buf)) {
        buf = (char *) malloc(len + 1);
        if (buf == NULL) {
            /* # nocov start: unreachable OOM guard */
            Rf_error("out of memory parsing MGF numeric token");
            /* # nocov end */
        }
    }
    memcpy(buf, start, len);
    buf[len] = '\0';

    char *endp = NULL;
    double val = R_strtod(buf, &endp);
    if (endp == buf || *endp != '\0') {
        *warn_na = 1;
        val = NA_REAL;
    }

    if (buf != stack_buf) {
        free(buf);
    }
    return val;
}

/* Stable ascending sort of (mz, intensity) pairs (NA values placed last).
 * Swaps src/dst index buffers between bottom-up merge-sort passes instead of
 * copying the entire index array on every pass. */
static void sort_spectrum_peaks(
    double *mz, double *inten, int n,
    int *idx, int *tmp, double *mz_copy, double *int_copy) {
    for (int i = 0; i < n; ++i) {
        idx[i] = i;
        mz_copy[i] = mz[i];
        int_copy[i] = inten[i];
    }

    int *src = idx;
    int *dst = tmp;
    for (int width = 1; width < n; width *= 2) {
        for (int left = 0; left < n; left += 2 * width) {
            int mid = left + width;
            int right = left + 2 * width;
            if (mid > n) {
                mid = n;
            }
            if (right > n) {
                right = n;
            }
            int i = left;
            int j = mid;
            int k = left;
            while (i < mid && j < right) {
                double a = mz_copy[src[i]];
                double b = mz_copy[src[j]];
                int a_na = ISNAN(a);
                int b_na = ISNAN(b);
                int take_left;
                if (a_na && b_na) {
                    take_left = 1;
                } else if (a_na) {
                    take_left = 0;
                } else if (b_na) {
                    take_left = 1;
                } else {
                    take_left = (a <= b);
                }
                if (take_left) {
                    dst[k++] = src[i++];
                } else {
                    dst[k++] = src[j++];
                }
            }
            while (i < mid) {
                dst[k++] = src[i++];
            }
            while (j < right) {
                dst[k++] = src[j++];
            }
        }
        int *swap = src;
        src = dst;
        dst = swap;
    }

    for (int i = 0; i < n; ++i) {
        mz[i] = mz_copy[src[i]];
        inten[i] = int_copy[src[i]];
    }
}

/**
 * Parse peak lines ("mz intensity [extra...]") into per-spectrum double
 * vectors sorted ascending by m/z, returning (valid_blocks, mz_list, int_list).
 */
SEXP C_parse_mgf_peaks(SEXP pk_lines_sexp, SEXP pk_blocks_sexp, SEXP n_blocks_sexp) {
    if (TYPEOF(pk_lines_sexp) != STRSXP) {
        Rf_error("pk_lines must be a character vector");
    }
    if (TYPEOF(pk_blocks_sexp) != INTSXP) {
        Rf_error("pk_blocks must be an integer vector");
    }
    const R_xlen_t n_lines = Rf_xlength(pk_lines_sexp);
    if (Rf_xlength(pk_blocks_sexp) != n_lines) {
        Rf_error("pk_lines and pk_blocks must have equal length");
    }
    const int n_blocks = Rf_asInteger(n_blocks_sexp);
    if (n_blocks <= 0 || n_lines == 0) {
        return R_NilValue;
    }

    const int *blk_ptr = INTEGER(pk_blocks_sexp);
    double *mz_buf = (double *) R_alloc((size_t) n_lines, sizeof(double));
    double *int_buf = (double *) R_alloc((size_t) n_lines, sizeof(double));
    int *valid_blk_buf = (int *) R_alloc((size_t) n_lines, sizeof(int));
    int *counts = (int *) R_alloc((size_t) (n_blocks + 1), sizeof(int));
    int *block_to_sp = (int *) R_alloc((size_t) (n_blocks + 1), sizeof(int));
    memset(counts, 0, (size_t) (n_blocks + 1) * sizeof(int));
    memset(block_to_sp, 0, (size_t) (n_blocks + 1) * sizeof(int));

    int *first_blocks = (int *) R_alloc((size_t) n_blocks, sizeof(int));
    int n_sp = 0;
    R_xlen_t n_valid = 0;
    int warn_na = 0;

    for (R_xlen_t i = 0; i < n_lines; ++i) {
        if ((i & 65535) == 0) {
            R_CheckUserInterrupt();
        }
        SEXP s_elem = STRING_ELT(pk_lines_sexp, i);
        if (s_elem == NA_STRING) {
            continue;
        }
        const char *line = CHAR(s_elem);
        const char *p = line;
        while (*p != '\0' && is_mgf_sep(*p)) {
            ++p;
        }
        const char *mz_start = p;
        while (*p != '\0' && !is_mgf_sep(*p)) {
            ++p;
        }
        if (p == mz_start || *p == '\0') {
            continue;
        }
        const char *mz_end = p;
        while (*p != '\0' && is_mgf_sep(*p)) {
            ++p;
        }
        if (*p == '\0') {
            continue;
        }
        const char *int_start = p;
        while (*p != '\0' && !is_mgf_sep(*p)) {
            ++p;
        }
        const char *int_end = p;

        int b = blk_ptr[i];
        if (b < 1 || b > n_blocks) {
            Rf_error("pk_blocks entry out of valid block range");
        }
        if (counts[b] == 0) {
            first_blocks[n_sp] = b;
            block_to_sp[b] = n_sp;
            ++n_sp;
        }
        ++counts[b];

        mz_buf[n_valid] = parse_mgf_double(mz_start, mz_end, &warn_na);
        int_buf[n_valid] = parse_mgf_double(int_start, int_end, &warn_na);
        valid_blk_buf[n_valid] = b;
        ++n_valid;
    }

    if (warn_na) {
        Rf_warning("NAs introduced by coercion");
    }

    if (n_valid == 0 || n_sp == 0) {
        return R_NilValue;
    }

    SEXP valid_blocks = PROTECT(Rf_allocVector(INTSXP, n_sp));
    SEXP mz_list = PROTECT(Rf_allocVector(VECSXP, n_sp));
    SEXP int_list = PROTECT(Rf_allocVector(VECSXP, n_sp));
    int *vb_ptr = INTEGER(valid_blocks);

    double **mz_ptrs = (double **) R_alloc((size_t) n_sp, sizeof(double *));
    double **int_ptrs = (double **) R_alloc((size_t) n_sp, sizeof(double *));
    int *sp_counts = (int *) R_alloc((size_t) n_sp, sizeof(int));
    int *cursors = (int *) R_alloc((size_t) n_sp, sizeof(int));
    unsigned char *unsorted =
        (unsigned char *) R_alloc((size_t) n_sp, sizeof(unsigned char));
    memset(cursors, 0, (size_t) n_sp * sizeof(int));
    memset(unsorted, 0, (size_t) n_sp * sizeof(unsigned char));

    for (int s = 0; s < n_sp; ++s) {
        int b = first_blocks[s];
        int cnt = counts[b];
        vb_ptr[s] = b;
        sp_counts[s] = cnt;

        SEXP mz_vec = Rf_allocVector(REALSXP, cnt);
        SET_VECTOR_ELT(mz_list, s, mz_vec);
        mz_ptrs[s] = REAL(mz_vec);

        SEXP int_vec = Rf_allocVector(REALSXP, cnt);
        SET_VECTOR_ELT(int_list, s, int_vec);
        int_ptrs[s] = REAL(int_vec);
    }

    for (R_xlen_t i = 0; i < n_valid; ++i) {
        int s = block_to_sp[valid_blk_buf[i]];
        int k = cursors[s];
        double mz_val = mz_buf[i];
        mz_ptrs[s][k] = mz_val;
        int_ptrs[s][k] = int_buf[i];
        if (k > 0) {
            double prev = mz_ptrs[s][k - 1];
            if (!ISNAN(mz_val) && (ISNAN(prev) || mz_val < prev)) {
                unsorted[s] = 1;
            }
        }
        cursors[s] = k + 1;
    }

    int max_sort_n = 0;
    for (int s = 0; s < n_sp; ++s) {
        if (unsorted[s] && sp_counts[s] > max_sort_n) {
            max_sort_n = sp_counts[s];
        }
    }
    if (max_sort_n > 0) {
        int *sort_idx = (int *) R_alloc((size_t) max_sort_n, sizeof(int));
        int *sort_tmp = (int *) R_alloc((size_t) max_sort_n, sizeof(int));
        double *sort_mz = (double *) R_alloc((size_t) max_sort_n, sizeof(double));
        double *sort_int = (double *) R_alloc((size_t) max_sort_n, sizeof(double));
        for (int s = 0; s < n_sp; ++s) {
            if ((s & 1023) == 0) {
                R_CheckUserInterrupt();
            }
            if (unsorted[s]) {
                sort_spectrum_peaks(
                    mz_ptrs[s], int_ptrs[s], sp_counts[s],
                    sort_idx, sort_tmp, sort_mz, sort_int);
            }
        }
    }

    SEXP out = PROTECT(Rf_allocVector(VECSXP, 3));
    SET_VECTOR_ELT(out, 0, valid_blocks);
    SET_VECTOR_ELT(out, 1, mz_list);
    SET_VECTOR_ELT(out, 2, int_list);
    UNPROTECT(4);
    return out;
}
