#include "tima.h"

#include <limits.h>
#include <string.h>

/**
 * Solve minimum-cost / maximum-weight rectangular bipartite assignment
 * with optional unmatched dummy columns (zero dummy cost), returning
 * 1-based matched column indices plus reduced costs for tie sensitivity.
 */
SEXP C_hungarian_max_weight(SEXP weight_mat_sexp) {
    if (!Rf_isMatrix(weight_mat_sexp) || !Rf_isReal(weight_mat_sexp)) {
        Rf_error("weight_mat must be a double matrix");
    }

    const int k = Rf_nrows(weight_mat_sexp);
    const int m = Rf_ncols(weight_mat_sexp);
    if (k < 0 || m < 0 || m > INT_MAX - k) {
        Rf_error("weight_mat dimensions overflow");
    }
    if (k == 0 || m == 0) {
        SEXP match_col = PROTECT(Rf_allocVector(INTSXP, k));
        int *mc_ptr = INTEGER(match_col);
        for (int r = 0; r < k; ++r) {
            mc_ptr[r] = NA_INTEGER;
        }
        SEXP rc_mat = PROTECT(Rf_allocMatrix(REALSXP, k, m));
        SEXP rc_dummy = PROTECT(Rf_allocVector(REALSXP, 0));
        SEXP out = PROTECT(Rf_allocVector(VECSXP, 3));
        SET_VECTOR_ELT(out, 0, match_col);
        SET_VECTOR_ELT(out, 1, rc_mat);
        SET_VECTOR_ELT(out, 2, rc_dummy);
        UNPROTECT(4);
        return out;
    }

    const int n_cols = m + k;
    const double big_cost = 1e15;
    const double *w_ptr = REAL(weight_mat_sexp);

    double *cost_rm = (double *) R_alloc((size_t) k * (size_t) n_cols, sizeof(double));
    double *u = (double *) R_alloc((size_t) (k + 1), sizeof(double));
    double *v = (double *) R_alloc((size_t) (n_cols + 1), sizeof(double));
    double *minv = (double *) R_alloc((size_t) (n_cols + 1), sizeof(double));
    int *p = (int *) R_alloc((size_t) (n_cols + 1), sizeof(int));
    int *way = (int *) R_alloc((size_t) (n_cols + 1), sizeof(int));
    unsigned char *used =
        (unsigned char *) R_alloc((size_t) (n_cols + 1), sizeof(unsigned char));

    memset(u, 0, (size_t) (k + 1) * sizeof(double));
    memset(v, 0, (size_t) (n_cols + 1) * sizeof(double));
    memset(p, 0, (size_t) (n_cols + 1) * sizeof(int));
    memset(way, 0, (size_t) (n_cols + 1) * sizeof(int));

    for (int r = 0; r < k; ++r) {
        double *row = cost_rm + (size_t) r * (size_t) n_cols;
        for (int c = 0; c < m; ++c) {
            double w = w_ptr[r + (size_t) c * (size_t) k];
            row[c] = R_FINITE(w) ? -w : big_cost;
        }
        for (int c = m; c < n_cols; ++c) {
            row[c] = (c == m + r) ? 0.0 : big_cost;
        }
    }

    for (int i = 1; i <= k; ++i) {
        p[0] = i;
        int j0 = 0;
        for (int j = 0; j <= n_cols; ++j) {
            minv[j] = R_PosInf;
            used[j] = 0;
        }
        for (;;) {
            used[j0] = 1;
            const int i0 = p[j0];
            const double *row_cost = cost_rm + (size_t) (i0 - 1) * (size_t) n_cols;
            const double u_i0 = u[i0];
            double delta = R_PosInf;
            int j1 = 0;
            for (int j = 1; j <= n_cols; ++j) {
                if (!used[j]) {
                    double cur = row_cost[j - 1] - u_i0 - v[j];
                    if (cur < minv[j]) {
                        minv[j] = cur;
                        way[j] = j0;
                    }
                    if (minv[j] < delta) {
                        delta = minv[j];
                        j1 = j;
                    }
                }
            }
            if (j1 == 0) {
                for (int j = 1; j <= n_cols; ++j) {
                    if (!used[j]) {
                        delta = minv[j];
                        j1 = j;
                        break;
                    }
                }
            }
            for (int j = 0; j <= n_cols; ++j) {
                if (used[j]) {
                    u[p[j]] += delta;
                    v[j] -= delta;
                } else {
                    minv[j] -= delta;
                }
            }
            j0 = j1;
            if (p[j0] == 0) {
                break;
            }
        }
        for (;;) {
            int j1 = way[j0];
            p[j0] = p[j1];
            j0 = j1;
            if (j0 == 0) {
                break;
            }
        }
    }

    SEXP match_col = PROTECT(Rf_allocVector(INTSXP, k));
    int *mc_ptr = INTEGER(match_col);
    for (int r = 0; r < k; ++r) {
        mc_ptr[r] = NA_INTEGER;
    }
    for (int j = 1; j <= m; ++j) {
        int r1 = p[j];
        if (r1 > 0) {
            int r0 = r1 - 1;
            double w = w_ptr[r0 + (size_t) (j - 1) * (size_t) k];
            if (R_FINITE(w)) {
                mc_ptr[r0] = j;
            }
        }
    }

    SEXP rc_mat = PROTECT(Rf_allocMatrix(REALSXP, k, m));
    double *rc_ptr = REAL(rc_mat);
    for (int c = 0; c < m; ++c) {
        for (int r = 0; r < k; ++r) {
            rc_ptr[r + (size_t) c * (size_t) k] =
                cost_rm[(size_t) r * (size_t) n_cols + c] - (u[r + 1] + v[c + 1]);
        }
    }

    SEXP rc_dummy = PROTECT(Rf_allocVector(REALSXP, k));
    double *rcd_ptr = REAL(rc_dummy);
    for (int r = 0; r < k; ++r) {
        rcd_ptr[r] = -u[r + 1] - v[m + r + 1];
    }

    SEXP out = PROTECT(Rf_allocVector(VECSXP, 3));
    SET_VECTOR_ELT(out, 0, match_col);
    SET_VECTOR_ELT(out, 1, rc_mat);
    SET_VECTOR_ELT(out, 2, rc_dummy);
    UNPROTECT(4);
    return out;
}
