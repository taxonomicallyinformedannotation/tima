#include "tima.h"

#include <limits.h>
#include <math.h>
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
        /* # nocov start: unreachable INT_MAX dimension overflow guard */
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

    const int n_cols = m + k;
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
                    if (j1 == 0 || minv[j] < delta) {
                        delta = minv[j];
                        j1 = j;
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
                const double sl = fmax(ui + v[j] - adj_w[e], 0.0);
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
            const double cand = fmax(ur + v[j] - adj_w[e], 0.0);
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
                const double sl = fmax(ui2 + v[j2] - adj_w[e], 0.0);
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
