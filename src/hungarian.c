/**
 * @file hungarian.c
 * @brief Dense and sparse maximum-weight rectangular bipartite assignment
 *        solvers with exact optimal tie sensitivity.
 *
 * - C_hungarian_max_weight(): dense O(min(k,m)^2 * max(k,m)) shortest-
 *   augmenting-path solver using implicit zero-weight unmatched potentials
 *   (no explicit dummy columns) and automatic transposition when k > m.
 * - C_sparse_bipartite_max_weight(): sparse CSR Jonker-Volgenant warm-start
 *   plus binary-heap Dijkstra augmentation and Tarjan SCC tight-residual
 *   analysis returning all edges participating in at least one optimum.
 */
#include "tima.h"

#include <limits.h>
#include <math.h>
#include <string.h>

/**
 * Solve minimum-cost / maximum-weight rectangular bipartite assignment
 * with implicit zero-weight unmatched potentials (transposing when k > m to
 * avoid materializing dummy columns), returning 1-based matched column
 * indices plus reduced costs for tie sensitivity.
 */
SEXP C_hungarian_max_weight(SEXP weight_mat_sexp) {
    if (!Rf_isMatrix(weight_mat_sexp) || !Rf_isReal(weight_mat_sexp)) {
        Rf_error("weight_mat must be a double matrix");
    }

    const int k = Rf_nrows(weight_mat_sexp);
    const int m = Rf_ncols(weight_mat_sexp);
    if (k < 0 || m < 0) {
        /* # nocov start: unreachable negative dimension guard */
        Rf_error("weight_mat dimensions overflow");
        /* # nocov end */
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

    const int transposed = (k > m);
    const int nL = transposed ? m : k;
    const int nR = transposed ? k : m;

    const double *w_ptr = REAL(weight_mat_sexp);
    double max_w = 0.0;
    const size_t n_entries = (size_t) k * (size_t) m;
    for (size_t idx = 0; idx < n_entries; ++idx) {
        if (R_FINITE(w_ptr[idx])) {
            double aw = fabs(w_ptr[idx]);
            if (aw > max_w) {
                max_w = aw;
            }
        }
    }
    double big_cost = 1e4 * max_w + 1e4;
    if (!R_FINITE(big_cost)) {
        big_cost = 1e300;
    }

    double *cost_rm = (double *) R_alloc(n_entries, sizeof(double));
    double *u = (double *) R_alloc((size_t) nL, sizeof(double));
    double *v = (double *) R_alloc((size_t) nR, sizeof(double));
    double *dist_l = (double *) R_alloc((size_t) nL, sizeof(double));
    double *minv = (double *) R_alloc((size_t) nR, sizeof(double));
    int *match_l = (int *) R_alloc((size_t) nL, sizeof(int));
    int *match_r = (int *) R_alloc((size_t) nR, sizeof(int));
    int *prev_l = (int *) R_alloc((size_t) nR, sizeof(int));
    unsigned char *settled_r =
        (unsigned char *) R_alloc((size_t) nR, sizeof(unsigned char));
    unsigned char *visited_l =
        (unsigned char *) R_alloc((size_t) nL, sizeof(unsigned char));

    if (!transposed) {
        for (int r = 0; r < k; ++r) {
            double *row = cost_rm + (size_t) r * (size_t) m;
            for (int c = 0; c < m; ++c) {
                double w = w_ptr[r + (size_t) c * (size_t) k];
                row[c] = R_FINITE(w) ? -w : big_cost;
            }
        }
    } else {
        for (int c = 0; c < m; ++c) {
            double *row = cost_rm + (size_t) c * (size_t) k;
            const double *src_col = w_ptr + (size_t) c * (size_t) k;
            for (int r = 0; r < k; ++r) {
                double w = src_col[r];
                row[r] = R_FINITE(w) ? -w : big_cost;
            }
        }
    }

    memset(u, 0, (size_t) nL * sizeof(double));
    memset(v, 0, (size_t) nR * sizeof(double));
    for (int i = 0; i < nL; ++i) {
        match_l[i] = -1;
    }
    for (int j = 0; j < nR; ++j) {
        match_r[j] = -1;
    }

    /* Shortest-augmenting-path loop with implicit dummy exit at dual -u[i]. */
    for (int root = 0; root < nL; ++root) {
        if ((root & 63) == 0) {
            R_CheckUserInterrupt();
        }
        memset(settled_r, 0, (size_t) nR * sizeof(unsigned char));
        memset(visited_l, 0, (size_t) nL * sizeof(unsigned char));

        visited_l[root] = 1;
        dist_l[root] = 0.0;
        double best_dummy_delta = -u[root];
        int best_dummy_l = root;

        const double *root_cost = cost_rm + (size_t) root * (size_t) nR;
        const double u_root = u[root];
        for (int j = 0; j < nR; ++j) {
            minv[j] = root_cost[j] - u_root - v[j];
            prev_l[j] = root;
        }

        double delta = best_dummy_delta;
        int target_r = -1;
        for (;;) {
            int j1 = -1;
            double min_d = best_dummy_delta;
            for (int j = 0; j < nR; ++j) {
                if (!settled_r[j] && minv[j] < min_d) {
                    min_d = minv[j];
                    j1 = j;
                }
            }
            if (j1 == -1) {
                delta = best_dummy_delta;
                target_r = -1;
                break;
            }
            settled_r[j1] = 1;
            delta = min_d;

            const int i2 = match_r[j1];
            if (i2 == -1) {
                target_r = j1;
                break;
            }
            visited_l[i2] = 1;
            dist_l[i2] = delta;
            const double ui2 = u[i2];
            if (delta - ui2 < best_dummy_delta) {
                best_dummy_delta = delta - ui2;
                best_dummy_l = i2;
            }
            const double *row_cost = cost_rm + (size_t) i2 * (size_t) nR;
            for (int j = 0; j < nR; ++j) {
                if (!settled_r[j]) {
                    double cur = row_cost[j] - ui2 - v[j];
                    double cand = delta + ((cur > 0.0) ? cur : 0.0);
                    if (cand < minv[j]) {
                        minv[j] = cand;
                        prev_l[j] = i2;
                    }
                }
            }
        }

        for (int i = 0; i < nL; ++i) {
            if (visited_l[i]) {
                double nu = u[i] + (delta - dist_l[i]);
                u[i] = (nu < 0.0) ? nu : 0.0;
            }
        }
        for (int j = 0; j < nR; ++j) {
            if (settled_r[j]) {
                double nv = v[j] - (delta - minv[j]);
                v[j] = (nv < 0.0) ? nv : 0.0;
            }
        }

        int cur_r = target_r;
        if (cur_r == -1 && best_dummy_l != root) {
            cur_r = match_l[best_dummy_l];
            match_l[best_dummy_l] = -1;
        }
        while (cur_r != -1) {
            const int p_l = prev_l[cur_r];
            const int next_r = match_l[p_l];
            match_l[p_l] = cur_r;
            match_r[cur_r] = p_l;
            cur_r = next_r;
        }
    }

    SEXP match_col = PROTECT(Rf_allocVector(INTSXP, k));
    int *mc_ptr = INTEGER(match_col);
    for (int r = 0; r < k; ++r) {
        mc_ptr[r] = NA_INTEGER;
    }
    if (!transposed) {
        for (int r = 0; r < k; ++r) {
            int c = match_l[r];
            if (c >= 0) {
                double w = w_ptr[r + (size_t) c * (size_t) k];
                if (R_FINITE(w)) {
                    mc_ptr[r] = c + 1;
                }
            }
        }
    } else {
        for (int r = 0; r < k; ++r) {
            int c = match_r[r];
            if (c >= 0) {
                double w = w_ptr[r + (size_t) c * (size_t) k];
                if (R_FINITE(w)) {
                    mc_ptr[r] = c + 1;
                }
            }
        }
    }

    const double *u_orig = transposed ? v : u;
    const double *v_orig = transposed ? u : v;

    SEXP rc_mat = PROTECT(Rf_allocMatrix(REALSXP, k, m));
    double *rc_ptr = REAL(rc_mat);
    for (int c = 0; c < m; ++c) {
        for (int r = 0; r < k; ++r) {
            double c_rc = transposed
                ? cost_rm[(size_t) c * (size_t) k + (size_t) r]
                : cost_rm[(size_t) r * (size_t) m + (size_t) c];
            rc_ptr[r + (size_t) c * (size_t) k] = c_rc - (u_orig[r] + v_orig[c]);
        }
    }

    SEXP rc_dummy = PROTECT(Rf_allocVector(REALSXP, k));
    double *rcd_ptr = REAL(rc_dummy);
    for (int r = 0; r < k; ++r) {
        rcd_ptr[r] = -u_orig[r];
    }

    SEXP out = PROTECT(Rf_allocVector(VECSXP, 3));
    SET_VECTOR_ELT(out, 0, match_col);
    SET_VECTOR_ELT(out, 1, rc_mat);
    SET_VECTOR_ELT(out, 2, rc_dummy);
    UNPROTECT(4);
    return out;
}

typedef struct {
    int node;
    int edge_idx;
} sbm_dfs_frame;

static int sbm_build_csr(
    int k, int m, int e_raw,
    const int *r_ptr, const int *c_ptr, const double *w_ptr,
    int transpose, int nL,
    int **out_row_ptr, int **out_adj_col, double **out_adj_w, int **out_adj_orig
) {
    int *row_ptr = (int *) R_alloc((size_t) (nL + 1), sizeof(int));
    memset(row_ptr, 0, (size_t) (nL + 1) * sizeof(int));

    int E = 0;
    for (int idx = 0; idx < e_raw; ++idx) {
        if ((idx & 65535) == 0) {
            R_CheckUserInterrupt();
        }
        const int r = r_ptr[idx];
        const int c = c_ptr[idx];
        if (r == NA_INTEGER || c == NA_INTEGER || r < 1 || r > k || c < 1 || c > m) {
            Rf_error("edge endpoint out of bounds");
        }
        const double w = w_ptr[idx];
        if (R_FINITE(w) && w > 0.0) {
            const int l_node = transpose ? (c - 1) : (r - 1);
            row_ptr[l_node + 1]++;
            E++;
        }
    }
    if (E == 0) {
        return 0;
    }

    for (int i = 0; i < nL; ++i) {
        row_ptr[i + 1] += row_ptr[i];
    }

    int *adj_col = (int *) R_alloc((size_t) E, sizeof(int));
    double *adj_w = (double *) R_alloc((size_t) E, sizeof(double));
    int *adj_orig = (int *) R_alloc((size_t) E, sizeof(int));
    int *cur_pos = (int *) R_alloc((size_t) nL, sizeof(int));
    memcpy(cur_pos, row_ptr, (size_t) nL * sizeof(int));

    for (int idx = 0; idx < e_raw; ++idx) {
        const double w = w_ptr[idx];
        if (R_FINITE(w) && w > 0.0) {
            const int r = r_ptr[idx] - 1;
            const int c = c_ptr[idx] - 1;
            const int l_node = transpose ? c : r;
            const int r_node = transpose ? r : c;
            const int dst = cur_pos[l_node]++;
            adj_col[dst] = r_node;
            adj_w[dst] = w;
            adj_orig[dst] = idx + 1;
        }
    }

    /* Sort CSR row neighbors by column index ascending for cache locality
     * while preserving parallel edges so optimal tie sensitivity stays exact. */
    for (int i = 0; i < nL; ++i) {
        const int lo = row_ptr[i];
        const int hi = row_ptr[i + 1];
        if (hi - lo <= 1) {
            continue;
        }
        int sorted = 1;
        for (int p = lo + 1; p < hi; ++p) {
            if (adj_col[p] < adj_col[p - 1]) {
                sorted = 0;
                break;
            }
        }
        if (sorted) {
            continue;
        }
        for (int p = lo + 1; p < hi; ++p) {
            const int c_val = adj_col[p];
            const double w_val = adj_w[p];
            const int o_val = adj_orig[p];
            int q = p - 1;
            while (q >= lo && (adj_col[q] > c_val ||
                   (adj_col[q] == c_val && adj_w[q] < w_val))) {
                adj_col[q + 1] = adj_col[q];
                adj_w[q + 1] = adj_w[q];
                adj_orig[q + 1] = adj_orig[q];
                q--;
            }
            adj_col[q + 1] = c_val;
            adj_w[q + 1] = w_val;
            adj_orig[q + 1] = o_val;
        }
    }

    *out_row_ptr = row_ptr;
    *out_adj_col = adj_col;
    *out_adj_w = adj_w;
    *out_adj_orig = adj_orig;
    return E;
}

static void sbm_jv_warmstart(
    int nL, int nR,
    const int *row_ptr, const int *adj_col, const double *adj_w,
    double *u, double *v, int *match_l, int *match_edge_l, int *match_r
) {
    for (int j = 0; j < nR; ++j) {
        v[j] = 0.0;
        match_r[j] = -1;
    }
    for (int i = 0; i < nL; ++i) {
        double max_w = 0.0;
        for (int e = row_ptr[i]; e < row_ptr[i + 1]; ++e) {
            if (adj_w[e] > max_w) {
                max_w = adj_w[e];
            }
        }
        u[i] = max_w;
        match_l[i] = -1;
        match_edge_l[i] = -1;
    }

    /* Pass 1: O(E) greedy warm-start on zero-slack edges */
    for (int i = 0; i < nL; ++i) {
        if (u[i] <= 0.0) {
            continue;
        }
        for (int e = row_ptr[i]; e < row_ptr[i + 1]; ++e) {
            const int j = adj_col[e];
            if (adj_w[e] == u[i] && match_r[j] == -1) {
                match_l[i] = j;
                match_edge_l[i] = e;
                match_r[j] = i;
                break;
            }
        }
    }

    /* Pass 2: Bounded 2-pass Jonker-Volgenant augmenting row reduction */
    int *free_queue = (int *) R_alloc((size_t) nL, sizeof(int));
    int n_free = 0;
    for (int i = 0; i < nL; ++i) {
        if (match_l[i] == -1 && u[i] > 0.0) {
            free_queue[n_free++] = i;
        }
    }
    for (int pass = 0; pass < 2 && n_free > 0; ++pass) {
        int next_n_free = 0;
        int steals = 0;
        const int max_steals = nL;
        for (int q = 0; q < n_free; ++q) {
            /* Queued rows are unmatched with positive dual: only row i changes below */
            const int i = free_queue[q];
            const double ui = u[i];
            double s1 = ui;
            double s2 = ui;
            int j1 = -1;
            int e1 = -1;
            for (int e = row_ptr[i]; e < row_ptr[i + 1]; ++e) {
                const int j = adj_col[e];
                const double raw = ui + v[j] - adj_w[e];
                const double sl = (raw > 0.0) ? raw : 0.0;
                if (sl < s1) {
                    s2 = s1;
                    s1 = sl;
                    j1 = j;
                    e1 = e;
                } else if (sl < s2) {
                    s2 = sl;
                }
            }
            if (j1 == -1 || s1 >= ui) {
                u[i] = 0.0;
                continue;
            }
            if (s1 > 0.0) {
                /* s1 < ui here, so the reduced dual stays strictly positive */
                u[i] = ui - s1;
            }
            if (match_r[j1] == -1) {
                match_l[i] = j1;
                match_edge_l[i] = e1;
                match_r[j1] = i;
            } else if (s2 > s1 && steals < max_steals) {
                const double gap = fmin(s2 - s1, u[i]);
                if (gap > 0.0) {
                    const int prev_i = match_r[j1];
                    u[i] -= gap;
                    v[j1] += gap;
                    match_l[prev_i] = -1;
                    match_edge_l[prev_i] = -1;
                    match_l[i] = j1;
                    match_edge_l[i] = e1;
                    match_r[j1] = i;
                    steals++;
                    if (u[prev_i] > 0.0) {
                        free_queue[next_n_free++] = prev_i;
                    }
                }
            }
        }
        n_free = next_n_free;
    }
}

static void sbm_dijkstra_augment(
    int nL, int nR,
    const int *row_ptr, const int *adj_col, const double *adj_w,
    double *u, double *v, int *match_l, int *match_edge_l, int *match_r
) {
    double *dist_l = (double *) R_alloc((size_t) nL, sizeof(double));
    double *dist_r = (double *) R_alloc((size_t) nR, sizeof(double));
    int *prev_l = (int *) R_alloc((size_t) nR, sizeof(int));
    int *prev_edge = (int *) R_alloc((size_t) nR, sizeof(int));
    unsigned char *settled_r = (unsigned char *) R_alloc((size_t) nR, sizeof(unsigned char));
    int *heap = (int *) R_alloc((size_t) nR, sizeof(int));
    int *heap_pos = (int *) R_alloc((size_t) nR, sizeof(int));
    int *touched_l = (int *) R_alloc((size_t) nL, sizeof(int));
    int *touched_r = (int *) R_alloc((size_t) nR, sizeof(int));

    for (int j = 0; j < nR; ++j) {
        dist_r[j] = R_PosInf;
        settled_r[j] = 0;
        heap_pos[j] = -1;
    }

    for (int root = 0; root < nL; ++root) {
        if ((root & 255) == 0) {
            R_CheckUserInterrupt();
        }
        if (match_l[root] != -1 || u[root] <= 0.0) {
            continue;
        }
        int n_tl = 0;
        int n_tr = 0;
        int heap_sz = 0;

        dist_l[root] = 0.0;
        touched_l[n_tl++] = root;
        double best_dummy_delta = u[root];
        int best_dummy_l = root;

        const double ur = u[root];
        for (int e = row_ptr[root]; e < row_ptr[root + 1]; ++e) {
            const int j = adj_col[e];
            const double raw = ur + v[j] - adj_w[e];
            const double cand = (raw > 0.0) ? raw : 0.0;
            if (cand < dist_r[j] && cand < best_dummy_delta) {
                if (heap_pos[j] == -1) {
                    touched_r[n_tr++] = j;
                    int pos = heap_sz++;
                    heap[pos] = j;
                    heap_pos[j] = pos;
                }
                dist_r[j] = cand;
                prev_l[j] = root;
                prev_edge[j] = e;
                int pos = heap_pos[j];
                while (pos > 0) {
                    const int parent = (pos - 1) >> 1;
                    const int pj = heap[parent];
                    if (dist_r[pj] <= cand) {
                        break;
                    }
                    heap[pos] = pj;
                    heap_pos[pj] = pos;
                    pos = parent;
                }
                heap[pos] = j;
                heap_pos[j] = pos;
            }
        }

        double delta = best_dummy_delta;
        int target_r = -1;

        while (heap_sz > 0) {
            const int j = heap[0];
            const double d = dist_r[j];
            if (d >= best_dummy_delta) {
                delta = best_dummy_delta;
                target_r = -1;
                break;
            }
            heap_sz--;
            if (heap_sz > 0) {
                const int last_j = heap[heap_sz];
                const double last_d = dist_r[last_j];
                int pos = 0;
                for (;;) {
                    int child = (pos << 1) + 1;
                    if (child >= heap_sz) {
                        break;
                    }
                    if (child + 1 < heap_sz && dist_r[heap[child + 1]] < dist_r[heap[child]]) {
                        child++;
                    }
                    if (last_d <= dist_r[heap[child]]) {
                        break;
                    }
                    const int cj = heap[child];
                    heap[pos] = cj;
                    heap_pos[cj] = pos;
                    pos = child;
                }
                heap[pos] = last_j;
                heap_pos[last_j] = pos;
            }
            heap_pos[j] = -1;
            settled_r[j] = 1;

            const int i2 = match_r[j];
            if (i2 == -1) {
                delta = d;
                target_r = j;
                break;
            }

            dist_l[i2] = d;
            touched_l[n_tl++] = i2;
            const double ui2 = u[i2];
            if (d + ui2 < best_dummy_delta) {
                best_dummy_delta = d + ui2;
                best_dummy_l = i2;
            }

            for (int e = row_ptr[i2]; e < row_ptr[i2 + 1]; ++e) {
                const int j2 = adj_col[e];
                if (settled_r[j2]) {
                    continue;
                }
                const double raw = ui2 + v[j2] - adj_w[e];
                const double sl = (raw > 0.0) ? raw : 0.0;
                const double cand = d + sl;
                if (cand < dist_r[j2] && cand < best_dummy_delta) {
                    if (heap_pos[j2] == -1) {
                        touched_r[n_tr++] = j2;
                        int pos = heap_sz++;
                        heap[pos] = j2;
                        heap_pos[j2] = pos;
                    }
                    dist_r[j2] = cand;
                    prev_l[j2] = i2;
                    prev_edge[j2] = e;
                    int pos = heap_pos[j2];
                    while (pos > 0) {
                        const int parent = (pos - 1) >> 1;
                        const int pj = heap[parent];
                        if (dist_r[pj] <= cand) {
                            break;
                        }
                        heap[pos] = pj;
                        heap_pos[pj] = pos;
                        pos = parent;
                    }
                    heap[pos] = j2;
                    heap_pos[j2] = pos;
                }
            }
        }
        if (target_r == -1) {
            delta = best_dummy_delta;
        }

        for (int ti = 0; ti < n_tl; ++ti) {
            const int i = touched_l[ti];
            if (dist_l[i] < delta) {
                double nu = u[i] - (delta - dist_l[i]);
                u[i] = (nu > 0.0) ? nu : 0.0;
            }
        }
        for (int tr = 0; tr < n_tr; ++tr) {
            const int j = touched_r[tr];
            if (settled_r[j] && dist_r[j] < delta) {
                v[j] += (delta - dist_r[j]);
            }
            dist_r[j] = R_PosInf;
            settled_r[j] = 0;
            heap_pos[j] = -1;
        }

        int cur_r = target_r;
        if (cur_r == -1 && best_dummy_l != root) {
            cur_r = match_l[best_dummy_l];
            match_l[best_dummy_l] = -1;
            match_edge_l[best_dummy_l] = -1;
        }
        while (cur_r != -1) {
            const int p_l = prev_l[cur_r];
            const int p_e = prev_edge[cur_r];
            const int next_r = match_l[p_l];
            match_l[p_l] = cur_r;
            match_edge_l[p_l] = p_e;
            match_r[cur_r] = p_l;
            cur_r = next_r;
        }
    }
}

static int *sbm_tarjan_scc(
    int nL, int nR,
    const int *row_ptr, const int *adj_col, const double *adj_w,
    const double *u, const double *v,
    const int *match_l, const int *match_edge_l, const int *match_r,
    double tol
) {
    const int S_node = nL + nR;
    const int n_nodes = S_node + 1;
    int *scc_ptr = (int *) R_alloc((size_t) (n_nodes + 1), sizeof(int));
    memset(scc_ptr, 0, (size_t) (n_nodes + 1) * sizeof(int));

    for (int i = 0; i < nL; ++i) {
        if (match_l[i] == -1) {
            scc_ptr[S_node + 1]++;
        } else if (u[i] <= tol) {
            scc_ptr[i + 1]++;
        }
        for (int e = row_ptr[i]; e < row_ptr[i + 1]; ++e) {
            const int j = adj_col[e];
            if (match_edge_l[i] == e) {
                scc_ptr[nL + j + 1]++;
            } else if ((u[i] + v[j] - adj_w[e]) <= tol) {
                scc_ptr[i + 1]++;
            }
        }
    }
    for (int j = 0; j < nR; ++j) {
        if (match_r[j] == -1) {
            scc_ptr[nL + j + 1]++;
        } else if (v[j] <= tol) {
            scc_ptr[S_node + 1]++;
        }
    }

    for (int v_idx = 0; v_idx < n_nodes; ++v_idx) {
        scc_ptr[v_idx + 1] += scc_ptr[v_idx];
    }
    const int E_dir = scc_ptr[n_nodes];
    int *scc_to = (E_dir > 0) ? (int *) R_alloc((size_t) E_dir, sizeof(int)) : NULL;
    int *scc_cur = (int *) R_alloc((size_t) n_nodes, sizeof(int));
    memcpy(scc_cur, scc_ptr, (size_t) n_nodes * sizeof(int));

    for (int i = 0; i < nL; ++i) {
        if (match_l[i] == -1) {
            scc_to[scc_cur[S_node]++] = i;
        } else if (u[i] <= tol) {
            scc_to[scc_cur[i]++] = S_node;
        }
        for (int e = row_ptr[i]; e < row_ptr[i + 1]; ++e) {
            const int j = adj_col[e];
            if (match_edge_l[i] == e) {
                scc_to[scc_cur[nL + j]++] = i;
            } else if ((u[i] + v[j] - adj_w[e]) <= tol) {
                scc_to[scc_cur[i]++] = nL + j;
            }
        }
    }
    for (int j = 0; j < nR; ++j) {
        if (match_r[j] == -1) {
            scc_to[scc_cur[nL + j]++] = S_node;
        } else if (v[j] <= tol) {
            scc_to[scc_cur[S_node]++] = nL + j;
        }
    }

    int *dfn = (int *) R_alloc((size_t) n_nodes, sizeof(int));
    int *low = (int *) R_alloc((size_t) n_nodes, sizeof(int));
    int *scc_id = (int *) R_alloc((size_t) n_nodes, sizeof(int));
    int *tarjan_stk = (int *) R_alloc((size_t) n_nodes, sizeof(int));
    unsigned char *in_stk = (unsigned char *) R_alloc((size_t) n_nodes, sizeof(unsigned char));
    sbm_dfs_frame *dfs_stk = (sbm_dfs_frame *) R_alloc((size_t) n_nodes, sizeof(sbm_dfs_frame));

    for (int v_idx = 0; v_idx < n_nodes; ++v_idx) {
        dfn[v_idx] = 0;
        low[v_idx] = 0;
        scc_id[v_idx] = -1;
        in_stk[v_idx] = 0;
    }

    int timer = 0;
    int scc_cnt = 0;
    int t_top = 0;

    for (int start = 0; start < n_nodes; ++start) {
        if (dfn[start] != 0) {
            continue;
        }
        int dfs_top = 0;
        dfn[start] = low[start] = ++timer;
        tarjan_stk[t_top++] = start;
        in_stk[start] = 1;
        dfs_stk[dfs_top].node = start;
        dfs_stk[dfs_top].edge_idx = scc_ptr[start];
        dfs_top++;

        while (dfs_top > 0) {
            sbm_dfs_frame *fr = &dfs_stk[dfs_top - 1];
            const int x = fr->node;
            const int end_e = scc_ptr[x + 1];
            if (fr->edge_idx < end_e) {
                const int y = scc_to[fr->edge_idx++];
                if (dfn[y] == 0) {
                    dfn[y] = low[y] = ++timer;
                    tarjan_stk[t_top++] = y;
                    in_stk[y] = 1;
                    dfs_stk[dfs_top].node = y;
                    dfs_stk[dfs_top].edge_idx = scc_ptr[y];
                    dfs_top++;
                } else if (in_stk[y] && dfn[y] < low[x]) {
                    low[x] = dfn[y];
                }
            } else {
                if (low[x] == dfn[x]) {
                    const int cid = scc_cnt++;
                    for (;;) {
                        const int w_node = tarjan_stk[--t_top];
                        in_stk[w_node] = 0;
                        scc_id[w_node] = cid;
                        if (w_node == x) {
                            break;
                        }
                    }
                }
                dfs_top--;
                if (dfs_top > 0) {
                    const int parent = dfs_stk[dfs_top - 1].node;
                    if (low[x] < low[parent]) {
                        low[parent] = low[x];
                    }
                }
            }
        }
    }
    return scc_id;
}

/**
 * Solve maximum-weight rectangular bipartite assignment on a sparse edge list
 * and return 1-based indices of all edges participating in at least one
 * maximum-weight matching (optimal tie sensitivity via Tarjan SCC on tight
 * residual edges).
 */
SEXP C_sparse_bipartite_max_weight(
    SEXP k_sexp,
    SEXP m_sexp,
    SEXP row_idx_sexp,
    SEXP col_idx_sexp,
    SEXP weights_sexp,
    SEXP tol_sexp
) {
    if (!Rf_isInteger(k_sexp) || LENGTH(k_sexp) != 1 ||
        !Rf_isInteger(m_sexp) || LENGTH(m_sexp) != 1) {
        Rf_error("k and m must be scalar integers");
    }
    const int k = INTEGER(k_sexp)[0];
    const int m = INTEGER(m_sexp)[0];
    if (k == NA_INTEGER || m == NA_INTEGER || k < 0 || m < 0) {
        Rf_error("k and m must be non-negative integers");
    }
    if (!Rf_isInteger(row_idx_sexp) || !Rf_isInteger(col_idx_sexp) ||
        !Rf_isReal(weights_sexp)) {
        Rf_error("row_idx and col_idx must be integer vectors and weights must be numeric");
    }
    if (!Rf_isReal(tol_sexp) || LENGTH(tol_sexp) != 1) {
        Rf_error("tol must be a scalar numeric");
    }
    const double tol = REAL(tol_sexp)[0];
    if (!R_FINITE(tol) || tol < 0.0) {
        Rf_error("tol must be finite and non-negative");
    }

    const R_xlen_t e_raw_len = XLENGTH(row_idx_sexp);
    if (XLENGTH(col_idx_sexp) != e_raw_len || XLENGTH(weights_sexp) != e_raw_len) {
        Rf_error("row_idx, col_idx, and weights must have equal length");
    }
    if (e_raw_len > (R_xlen_t) INT_MAX) {
        /* # nocov start: unreachable >INT_MAX edge count guard */
        Rf_error("edge count exceeds INT_MAX");
        /* # nocov end */
    }
    const int e_raw = (int) e_raw_len;
    if (k == 0 || m == 0 || e_raw == 0) {
        return Rf_allocVector(INTSXP, 0);
    }

    const int transpose = (k > m);
    const int nL = transpose ? m : k;
    const int nR = transpose ? k : m;
    if (nL > INT_MAX - nR - 1) {
        Rf_error("bipartite vertex count overflow");
    }

    int *row_ptr = NULL;
    int *adj_col = NULL;
    double *adj_w = NULL;
    int *adj_orig = NULL;
    const int E = sbm_build_csr(
        k, m, e_raw,
        INTEGER(row_idx_sexp), INTEGER(col_idx_sexp), REAL(weights_sexp),
        transpose, nL,
        &row_ptr, &adj_col, &adj_w, &adj_orig
    );
    if (E == 0) {
        return Rf_allocVector(INTSXP, 0);
    }

    double *u = (double *) R_alloc((size_t) nL, sizeof(double));
    double *v = (double *) R_alloc((size_t) nR, sizeof(double));
    int *match_l = (int *) R_alloc((size_t) nL, sizeof(int));
    int *match_edge_l = (int *) R_alloc((size_t) nL, sizeof(int));
    int *match_r = (int *) R_alloc((size_t) nR, sizeof(int));

    sbm_jv_warmstart(nL, nR, row_ptr, adj_col, adj_w, u, v, match_l, match_edge_l, match_r);
    sbm_dijkstra_augment(nL, nR, row_ptr, adj_col, adj_w, u, v, match_l, match_edge_l, match_r);
    int *scc_id = sbm_tarjan_scc(
        nL, nR, row_ptr, adj_col, adj_w, u, v, match_l, match_edge_l, match_r, tol
    );

    int n_opt = 0;
    for (int i = 0; i < nL; ++i) {
        const int si = scc_id[i];
        for (int e = row_ptr[i]; e < row_ptr[i + 1]; ++e) {
            const int j = adj_col[e];
            if (match_edge_l[i] == e ||
                ((u[i] + v[j] - adj_w[e]) <= tol && si == scc_id[nL + j])) {
                n_opt++;
            }
        }
    }

    SEXP out = PROTECT(Rf_allocVector(INTSXP, n_opt));
    int *out_ptr = INTEGER(out);
    int out_k = 0;
    for (int i = 0; i < nL; ++i) {
        const int si = scc_id[i];
        for (int e = row_ptr[i]; e < row_ptr[i + 1]; ++e) {
            const int j = adj_col[e];
            if (match_edge_l[i] == e ||
                ((u[i] + v[j] - adj_w[e]) <= tol && si == scc_id[nL + j])) {
                out_ptr[out_k++] = adj_orig[e];
            }
        }
    }
    UNPROTECT(1);
    return out;
}
