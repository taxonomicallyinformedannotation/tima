/**
 * @file gnps.c
 * @brief GNPS modified cosine similarity - chain-DP matching, thread-local
 *        reusable scratch buffers, optional OpenMP batch scoring.
 *
 * Same algorithm as the original file (chain-DP matching described below),
 * with the memory management and hot-loop arithmetic reworked so this can
 * be called many times in a row - or from multiple OpenMP threads at once
 * - without the per-call malloc/free churn and redundant recomputation
 * that made the original slow on platforms with a weaker allocator.
 *
 * PREREQUISITES - spectra must be sanitized before calling any of this:
 *   - unique m/z values (no two peaks in the same spectrum within
 *     tolerance of each other)
 *   - non-negative intensities, no NaN/NA/Inf
 *   - sorted ascending by m/z
 * Use Spectra::reduceSpectra() / combinePeaks() / scalePeaks() upstream.
 * The matching algorithm assumes at most one direct and one shifted match
 * per peak, which only holds when peaks are well-separated within each
 * spectrum. An unsanitized spectrum won't error out, it'll just give you a
 * wrong score silently.
 *
 * -------------------------------------------------------------------------
 * WHY THIS IS FASTER THAN THE ORIGINAL
 * -------------------------------------------------------------------------
 *
 * 1. No more per-call heap traffic. score_matched() used to malloc/calloc
 *    its workspace fresh on every invocation and free it at the end - fine
 *    on Linux where glibc's allocator eats that for breakfast, much less
 *    fine on macOS where the system allocator is noticeably slower for
 *    this alloc/free-a-lot-of-small-things pattern. Here the workspace
 *    lives in a scratch struct that grows (via realloc, ~1.5x amortized)
 *    the first few times it's needed and then just gets reused. Once
 *    everything's grown to the largest spectrum size you'll see, calls do
 *    zero allocation.
 *
 * 2. The conflict bitset (x_dirty) used to be allocated on every
 *    call even though, per the comments below, conflicts only happen on
 *    maybe 1% of pairs - so 99% of that allocation was pure waste, since
 *    the bitset is never even read on the no-conflict path. Now we do a
 *    cheap allocation-free scan first to check whether a conflict exists
 *    at all, and only touch the bitset scratch if it does.
 *
 * 3. The per-element tolerance (tol + ppm*mz*1e-6 + eps) and the shifted
 *    m/z value used to get recomputed every time the sliding window
 *    revisited a peak - which, depending on how much the windows overlap
 *    across different y[j], could mean the same multiplication happening
 *    several times. Now it's computed once per peak into a small array and
 *    reused for the rest of the match. Same for the score itself: sqrt(x)
 *    and sqrt(y) used to get recomputed per candidate match; now each is
 *    computed once (scaled by 1/sqrt(sum) up front) and scoring a pair is
 *    just one multiply.
 *
 * Numerically this should agree with the original to within floating-point
 * rounding (same formula, same order of operations for the match decisions
 * - the only reassociation is in the score itself: sqrt(xi)*inv_sx*sqrt(yj)
 * *inv_sy computed as (sqrt(xi)*inv_sx) * (sqrt(yj)*inv_sy) instead of one
 * long left-to-right chain). Expect agreement to ~1e-14 relative, not
 * necessarily bit-identical.
 *
 * -------------------------------------------------------------------------
 * THREADING
 * -------------------------------------------------------------------------
 *
 * All scratch state below is thread-local (_Thread_local / __thread), so
 * each OpenMP or pthread worker gets its own copy automatically - no locks,
 * no false sharing between threads, and each thread's buffers grow and
 * settle independently the same way they would in a single-threaded run.
 * Forked worker processes (future::multicore, mclapply) were already fine
 * before this change, since fork() duplicates the whole address space.
 *
 * The one thing to watch: R's C API (error(), allocVector(), etc.) is not
 * thread-safe and must only ever be called from R's main thread. None of
 * the functions meant to run inside a parallel region here (score_matched,
 * gnps_chain_dp_core_api, gnps_chain_dp_batch_core_api, and the allocation
 * helpers they use) call R's error() inside an active parallel region -
 * GNPS_SAFE_R_ERROR() restricts R's error() to the main thread outside
 * parallel regions, and worker failures return NULL/0 and propagate -1.
 * The SEXP-facing wrappers (C_gnps_chain_dp and friends) remain
 * main-thread-only, as they always were.
 *
 * gnps_chain_dp_batch_core_api() below is the actual hook for parallelism:
 * given one query spectrum and a batch of library spectra, it runs the
 * per-pair comparisons under `#pragma omp parallel for`. Compiling with
 * OpenMP disabled is harmless - the pragma is just ignored and it runs
 * serially, same as before. To turn OpenMP on for real, the package's
 * Makevars needs something like:
 *   PKG_CFLAGS += $(SHLIB_OPENMP_CFLAGS)
 *   PKG_LIBS   += $(SHLIB_OPENMP_CFLAGS)
 * (per CRAN's portable-OpenMP recommendation in Writing R Extensions).
 *
 * -------------------------------------------------------------------------
 * ALGORITHM - closest-match join with chain-DP conflict resolution
 * -------------------------------------------------------------------------
 *
 * Peak matching follows MsCoreUtils join_gnps(): each y-peak takes its
 * closest x-peak within tolerance. Sanitization guarantees that two peaks
 * of one spectrum are more than `tol` apart, which prevents two x-peaks
 * from matching each other but not from both lying within `tol` of the
 * same y-peak when they are between tol and 2*tol apart; in that case the
 * farther pair is dropped, as in MsCoreUtils, and the score can be lower
 * than that of the optimal one-to-one assignment. Example: x = (100,
 * 100.015), y = (100.008, 100.025), tol = 0.01 gives 1 match (score 0.5)
 * where the optimal assignment gives 2 (score 1).
 *
 *   Step 1 - direct match   [O(n+m)] - closest one-to-one, y-centric
 *            sliding window on sorted x, tolerance = tol + ppm*mz*1e-6
 *   Step 2 - shifted match  [O(n+m)] - same thing on x+pdiff vs y,
 *            skipped entirely if the precursor difference is within
 *            measurement noise (no real neutral loss to look for)
 *   Step 3 - scoring        [O(n+m) exact]
 *            no conflicts (~99% of DDA pairs): greedy max(direct,shifted)
 *            per x-peak is the optimum over the matched pairs, since no
 *            y-peak is claimed twice.
 *            conflicts: since direct and shifted passes are each 1-to-1
 *            matchings, their union has max degree <= 2 and decomposes
 *            into isolated pairs, alternating paths, and alternating even
 *            cycles. Each non-trivial component is solved in O(k) by
 *            dynamic programming on the path (or 2-case cycle DP), giving
 *            O(n+m) total worst-case time instead of O(N^3) Hungarian.
 *
 * score(i,j) = sqrt(x_int[i])/sqrt(sum_x) * sqrt(y_int[j])/sqrt(sum_y)
 *
 * References:
 *   Wang M, Carver JJ, Phelan VV, et al. (2016). Sharing and community
 *   curation of mass spectrometry data with GNPS. Nat Biotechnol 34:828.
 *   Dührkop K et al. (2019). SIRIUS 4. Nat Methods 16:299. (chain-DP idea
 *   taken from SIRIUS's FastCosine implementation.)
 *
 * Exported:
 *   gnps_chain_dp(x, y, xPrecursorMz, yPrecursorMz, tolerance, ppm)
 *     single-pair fused join+score, the hot path above.
 *   gnps_chain_dp_batch(x, xPrecursorMz, y_list, yPrecursorMz, tol, ppm)
 *     one query against a batch of library spectra, OpenMP-parallel.
 *   gnps(x, y) / join_gnps(x, y, ...)
 *     backward-compatible pre-aligned scoring / peak-matching-only paths.
 *
 * @author TIMA Development Team
 * @license AGPL-3.0-or-later
 * @see https://github.com/taxonomicallyinformedannotation/tima
 */

#ifndef GNPS_HAS_R_API
#if defined(__has_include)
#  if __has_include(<R.h>) && __has_include(<Rinternals.h>)
#    define GNPS_HAS_R_API 1
#  endif
#endif
#endif
#ifndef GNPS_HAS_R_API
#  define GNPS_HAS_R_API 0
#endif

#if GNPS_HAS_R_API
#include <R.h>
#include <Rinternals.h>
#endif
#ifdef _OPENMP
#include <omp.h>
#endif
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <float.h>
#include <limits.h>
#include <stdio.h>

#include "gnps_portable.h"

/* Thread-local storage qualifier. Falls back to a plain static if the
 * compiler has neither C11 _Thread_local nor the GNU __thread extension -
 * at that point you're single-threaded anyway (no OpenMP support without
 * one of these), so a plain global is equivalent. */
#if defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L && !defined(__STDC_NO_THREADS__)
#  define GNPS_TLS _Thread_local
#elif defined(__GNUC__) || defined(__clang__)
#  define GNPS_TLS __thread
#else
#  define GNPS_TLS
#endif

/* Whether it's currently safe to call R's error(). R's C API - including
 * error(), which unwinds via longjmp - is only safe to call from R's main
 * thread. Safe whenever we're compiled against the R API and not
 * currently inside an OpenMP parallel region; without OpenMP compiled in
 * there's no "inside a parallel region" to worry about, so always safe
 * then; without the R API at all, there's no error() to call regardless.
 *
 * This is what keeps allocation-failure handling both CRAN-compliant (no
 * abort()/stderr in the compiled object - see "Writing R Extensions") and
 * safe under OpenMP (no error() from a worker thread). */

/**
 * @brief Guard for calling R's `error()` only when safe.
 *
 * R's C API (including its longjmp-based `error()`) is only safe from R's
 * main thread outside any OpenMP parallel region. Evaluates to non-zero
 * only when compiled with the R API and not currently inside an OpenMP
 * parallel region; allocation helpers return NULL/0 when false so callers
 * propagate `-1` cleanly.
 */
#if GNPS_HAS_R_API && defined(_OPENMP)
#  define GNPS_SAFE_R_ERROR() (!omp_in_parallel())
#elif GNPS_HAS_R_API
#  define GNPS_SAFE_R_ERROR() 1
#else
#  define GNPS_SAFE_R_ERROR() 0
#endif

static void *xmalloc(size_t n) {
    size_t alloc_n = (n == 0) ? 1 : n;
    return malloc(alloc_n);
}

static void *xcalloc(size_t n, size_t s) {
    size_t alloc_n = (n == 0 || s == 0) ? 1 : n;
    size_t alloc_s = (n == 0 || s == 0) ? 1 : s;
    return calloc(alloc_n, alloc_s);
}

static int scratch_ensure(void **ptr, size_t *cap_bytes, size_t need_bytes) {
    if (need_bytes <= *cap_bytes) return 1;
    size_t new_cap = *cap_bytes ? *cap_bytes : (size_t) 256;
    while (new_cap < need_bytes) {
        size_t inc = new_cap / 2 + 256;
        if (new_cap > SIZE_MAX - inc) {
            /* # nocov start: unreachable SIZE_MAX overflow guard */
            new_cap = need_bytes;
            break;
            /* # nocov end */
        }
        new_cap += inc;
    }
    void *newp = realloc(*ptr, new_cap);
    if (!newp) return 0;
    *ptr = newp;
    *cap_bytes = new_cap;
    return 1;
}

#define BS_SET(b, i)                                                           \
  ((b)[(unsigned)(i) >> 3] |= (unsigned char)(1u << ((unsigned)(i) & 7u)))
#define BS_TEST(b, i)                                                          \
  ((b)[(unsigned)(i) >> 3] & (unsigned char)(1u << ((unsigned)(i) & 7u)))

/** @brief (mass, original index) pair, used to sort peaks by m/z while
 *         keeping track of where they came from - needed by the
 *         backward-compat join path. */
typedef struct {
    double mass;
    int idx;
} MI;

/** @brief Ascending comparator for MI, for use with qsort(). Ties are broken
 *         by original index so the order does not depend on the libc qsort. */
static int mi_cmp(const void *a, const void *b) {
    const MI *ma = (const MI *) a, *mb = (const MI *) b;
    if (ma->mass < mb->mass) return -1;
    if (ma->mass > mb->mass) return 1;
    return (ma->idx > mb->idx) - (ma->idx < mb->idx);
}

/** @brief (key, position) pair used for the unique-value / ranking sorts
 *         in the backward-compat scoring paths. */
typedef struct {
    double key;
    int pos;
} KP;

/** @brief Ascending comparator for KP, for use with qsort(). Ties are broken
 *         by position so the order does not depend on the libc qsort. */
static int kp_cmp(const void *a, const void *b) {
    const KP *ka = (const KP *) a, *kb = (const KP *) b;
    if (ka->key < kb->key) return -1;
    if (ka->key > kb->key) return 1;
    return (ka->pos > kb->pos) - (ka->pos < kb->pos);
}

#if GNPS_HAS_R_API
/**
 * @brief Build the standard 4-element result vector returned to R.
 * @param score       Main GNPS score.
 * @param matches     Number of matched peak pairs.
 * @param score_fwd   Score normalized by all-query + matched-library.
 * @param score_rev   Score normalized by matched-query + all-library.
 * @return A protected-then-unprotected REALSXP of length 4:
 *         c(score, matches, score_forward, score_reverse).
 */
static SEXP make_result(double score, int matches,
                        double score_fwd, double score_rev) {
    SEXP r = PROTECT(allocVector(REALSXP, 4));
    REAL(r)[0] = score;
    REAL(r)[1] = (double) matches;
    REAL(r)[2] = score_fwd;
    REAL(r)[3] = score_rev;
    UNPROTECT(1);
    return r;
}
#endif

/* Per-thread scratch for the hot path.
 *
 * Everything score_matched() needs across calls, sized to the largest
 * spectra seen so far and reused from then on. The conflict-cluster
 * fields (x_vis onward) only ever get touched on the rare path where a
 * shifted match collides with a direct match. */

/**
 * @brief Per-thread reusable scratch state for score_matched().
 *
 * Every field grows (via scratch_ensure()) to the largest size requested
 * so far and is then reused across calls without being freed in between.
 * The conflict-component fields (x_vis onward) only ever get touched when
 * a shifted match collides with a direct match.
 */
typedef struct {
    int    *idx_buf;       /* dm_arr[nx] + sm_arr[nx] + bd_arr[ny] + bs_arr[ny] */
    size_t  idx_buf_cap;

    double *x_tol;         /* tol + ppm*x_mz[i]*1e-6 + eps, per peak */
    size_t  x_tol_cap;
    double *x_shift_val;   /* x_mz[i] + pdiff, only computed if do_shift */
    size_t  x_shift_val_cap;
    double *x_shift_tol;   /* tolerance on the shifted value */
    size_t  x_shift_tol_cap;

    double *scaled_x;      /* sqrt(x_int[i]) * inv_sx */
    size_t  scaled_x_cap;
    double *scaled_y;      /* sqrt(y_int[j]) * inv_sy */
    size_t  scaled_y_cap;

    unsigned char *x_vis;
    size_t         x_vis_cap;

    int    *edge_x;
    size_t  edge_x_cap;
    int    *edge_y;
    size_t  edge_y_cap;
    double *edge_w;
    size_t  edge_w_cap;
    double *dp_buf;
    size_t  dp_buf_cap;
    unsigned char *dp_take;
    size_t         dp_take_cap;
} GnpsScratch;

/** @brief The scratch instance itself - one per thread, see GNPS_TLS. */
static GNPS_TLS GnpsScratch g_scratch = {0};

/* # nocov start: DLL unload teardown hook (cannot unload instrumented .so mid-test; teardown exercised in subprocess test) */
/** @brief Free all reusable thread-local scratch buffers on unload. */
void gnps_release_scratch(void) {
    free(g_scratch.idx_buf);
    free(g_scratch.x_tol);
    free(g_scratch.x_shift_val);
    free(g_scratch.x_shift_tol);
    free(g_scratch.scaled_x);
    free(g_scratch.scaled_y);
    free(g_scratch.x_vis);
    free(g_scratch.edge_x);
    free(g_scratch.edge_y);
    free(g_scratch.edge_w);
    free(g_scratch.dp_buf);
    free(g_scratch.dp_take);
    memset(&g_scratch, 0, sizeof(g_scratch));
}
/* # nocov end */

/**
 * @brief Check whether a double should be treated as "missing".
 *
 * Under the R API, this means R's NA_real_ or a plain NaN; without it,
 * just NaN (there's no separate NA representation in portable C).
 */
static inline int gnps_is_missing(double v) {
#if GNPS_HAS_R_API
    return ISNA(v) || isnan(v);
#else
    return isnan(v);
#endif
}

/**
 * @brief Solve maximum-weight assignment on an N x N score matrix via
 *        1-indexed shortest-augmenting-path Hungarian algorithm.
 *
 * @pre N >= 1
 * @param smat   Row-major N x N matrix of non-negative scores.
 * @param N      Matrix dimension (>= 1).
 * @param hbuf   Caller-provided workspace of at least
 *               3 * (N + 1) * sizeof(double) + 3 * (N + 1) * sizeof(int) bytes.
 * @param[out] out_p Receives pointer to the 1-indexed matching vector `p`
 *                   inside `hbuf` (`p[j]` is the 1-based row matched to col j).
 */
static void solve_hungarian_max_square(const double *smat, int N,
                                       char *hbuf, int **out_p) {
    size_t N1 = (size_t) (N + 1);
    double *u = (double *) hbuf;
    double *v = u + N1;
    double *minv = v + N1;
    int *p = (int *) (minv + N1);
    int *way = p + N1;
    int *used = way + N1;

    memset(u, 0, N1 * sizeof(double));
    memset(v, 0, N1 * sizeof(double));
    memset(p, 0, N1 * sizeof(int));
    memset(way, 0, N1 * sizeof(int));

    for (int i = 1; i <= N; i++) {
        p[0] = i;
        int j0 = 0;
        for (int j = 0; j <= N; j++) {
            minv[j] = DBL_MAX;
            used[j] = 0;
        }
        do {
            used[j0] = 1;
            int i0 = p[j0], j1 = 0;
            double delta = DBL_MAX;
            for (int j = 1; j <= N; j++) {
                if (used[j]) continue;
                double cur = -smat[(size_t) (i0 - 1) * (size_t) N + (size_t) (j - 1)]
                             - u[i0] - v[j];
                if (cur < minv[j]) {
                    minv[j] = cur;
                    way[j] = j0;
                }
                if (minv[j] < delta) {
                    delta = minv[j];
                    j1 = j;
                }
            }
            for (int j = 0; j <= N; j++) {
                if (used[j]) {
                    u[p[j]] += delta;
                    v[j] -= delta;
                } else { minv[j] -= delta; }
            }
            j0 = j1;
        } while (p[j0] != 0);
        do {
            int j1 = way[j0];
            p[j0] = p[j1];
            j0 = j1;
        } while (j0);
    }

    *out_p = p;
}

/* Path / cycle chain-DP helpers for score_matched() conflict components. */

static double solve_path_dp_score(
    const double *w, int len,
    double *dp, unsigned char *take) {
    dp[0] = 0.0;
    if (w[0] > 0.0) {
        dp[1] = w[0];
        take[0] = 1u;
    } else {
        dp[1] = 0.0;
        take[0] = 0u;
    }
    for (int t = 1; t < len; t++) {
        double skip = dp[t];
        double pick = dp[t - 1] + w[t];
        if (w[t] > 0.0 && pick > skip) {
            dp[t + 1] = pick;
            take[t] = 1u;
        } else {
            dp[t + 1] = skip;
            take[t] = 0u;
        }
    }
    return dp[len];
}

static void accumulate_path_dp(
    const int *ex, const int *ey, const double *ew,
    int offset, int len, const unsigned char *take,
    const double *x_int, const double *y_int,
    double *total, int *matched,
    double *matched_xsum, double *matched_ysum) {
    int t = len - 1;
    while (t >= 0) {
        if (take[t]) {
            int idx = offset + t;
            *total += ew[idx];
            (*matched)++;
            *matched_xsum += x_int[ex[idx]];
            *matched_ysum += y_int[ey[idx]];
            t -= 2;
        } else {
            t -= 1;
        }
    }
}

/* score_matched - exact O(n+m) chain-DP over disjoint paths and even cycles
 * formed by direct + shifted matchings. */

/**
 * @brief Match and score two sanitized spectra (the chain-DP hot path).
 *
 * Implements Steps 1-3 of the algorithm described in the file header:
 * direct matching, shifted matching, then fast-path max or exact O(n+m)
 * chain-DP scoring depending on whether any conflict cluster arises. Produces
 * the same result as a naive re-implementation would for any sanitized input;
 * see the file header for what's different here (scratch reuse, precomputed
 * tolerances, precomputed scaled intensities) and why.
 *
 * @param x_mz, x_int   Query spectrum m/z and intensity arrays, length nx.
 * @param nx            Number of peaks in the query spectrum.
 * @param y_mz, y_int   Library spectrum m/z and intensity arrays, length ny.
 * @param ny            Number of peaks in the library spectrum.
 * @param inv_sx, inv_sy 1/sqrt(sum of unique intensities) for x and y.
 * @param pdiff         Precursor mass difference (y_pre - x_pre).
 * @param do_shift      Whether to run the shifted-matching pass at all.
 * @param tol           Absolute matching tolerance, in Da.
 * @param ppm_val       Relative matching tolerance, in ppm.
 * @param pre_x_tol     Optional precomputed per-peak query tolerances (length nx), or NULL.
 * @param pre_scaled_x  Optional precomputed scaled query intensities (length nx), or NULL.
 * @param pre_scaled_y  Optional precomputed scaled library intensities (length ny), or NULL.
 * @param[out] out_matched      Number of matched peak pairs.
 * @param[out] out_matched_xsum Sum of matched query intensities.
 * @param[out] out_matched_ysum Sum of matched library intensities.
 * @return The raw (un-normalized) GNPS similarity score.
 */
static double score_matched(
    const double *x_mz, const double *x_int, int nx,
    const double *y_mz, const double *y_int, int ny,
    double inv_sx, double inv_sy,
    double pdiff, int do_shift,
    double tol, double ppm_val,
    const double *pre_x_tol, const double *pre_scaled_x,
    const double *pre_scaled_y,
    int *out_matched,
    double *out_matched_xsum, double *out_matched_ysum) {

    GnpsScratch *sc = &g_scratch;
    const double eps_tol = sqrt(DBL_EPSILON);

    size_t int_need = ((size_t) nx * 2u + (size_t) ny * 2u) * sizeof(int);
    if (!scratch_ensure((void **) &sc->idx_buf, &sc->idx_buf_cap, int_need))
        /* # nocov start: unreachable OOM guard */
        return -1.0;
        /* # nocov end */
    int *dm_arr = sc->idx_buf;
    int *sm_arr = dm_arr + nx;
    int *bd_arr = sm_arr + nx;
    int *bs_arr = bd_arr + ny;
    memset(dm_arr, 0xFF, (size_t) nx * 2u * sizeof(int));
    memset(bd_arr, 0xFF, (size_t) ny * 2u * sizeof(int));

    /* per-peak tolerance, computed once instead of on every window check */
    const double *x_tol = pre_x_tol;
    if (!x_tol) {
        if (!scratch_ensure((void **) &sc->x_tol, &sc->x_tol_cap, (size_t) nx * sizeof(double)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        double *x_tol_mut = sc->x_tol;
        for (int i = 0; i < nx; i++)
            x_tol_mut[i] = tol + ppm_val * x_mz[i] * 1e-6 + eps_tol;
        x_tol = x_tol_mut;
    }

    /* Step 1: direct matching, y-centric closest-match, sliding window */
    {
        int ilo = 0;
        for (int j = 0; j < ny; j++) {
            double ym = y_mz[j];
            while (ilo < nx && x_mz[ilo] + x_tol[ilo] < ym) ilo++;
            int best_i = -1;
            double best_d = DBL_MAX;
            for (int i = ilo; i < nx; i++) {
                double xm = x_mz[i], ai = x_tol[i];
                if (xm - ai > ym) break;
                double dij = fabs(xm - ym);
                if (dij <= ai && dij < best_d) {
                    best_d = dij;
                    best_i = i;
                }
            }
            if (best_i >= 0 && dm_arr[best_i] < 0) {
                dm_arr[best_i] = j;
                bd_arr[j] = best_i;
            } else if (best_i >= 0) {
                int prev_j = dm_arr[best_i];
                double prev_d = fabs(x_mz[best_i] - y_mz[prev_j]);
                if (best_d < prev_d) {
                    bd_arr[prev_j] = -1;
                    dm_arr[best_i] = j;
                    bd_arr[j] = best_i;
                }
            }
        }
    }

    /* Step 2: shifted matching, same idea on x+pdiff vs y */
    if (do_shift) {
        if (!scratch_ensure((void **) &sc->x_shift_val, &sc->x_shift_val_cap,
                            (size_t) nx * sizeof(double)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        if (!scratch_ensure((void **) &sc->x_shift_tol, &sc->x_shift_tol_cap,
                            (size_t) nx * sizeof(double)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        double *shift_val = sc->x_shift_val;
        double *shift_tol = sc->x_shift_tol;
        for (int i = 0; i < nx; i++) {
            shift_val[i] = x_mz[i] + pdiff;
            shift_tol[i] = tol + ppm_val * fabs(shift_val[i]) * 1e-6 + eps_tol;
        }

        int ilo = 0;
        for (int j = 0; j < ny; j++) {
            double ym = y_mz[j];
            while (ilo < nx && shift_val[ilo] + shift_tol[ilo] < ym) ilo++;
            int best_i = -1;
            double best_d = DBL_MAX;
            for (int i = ilo; i < nx; i++) {
                double shifted = shift_val[i], ai = shift_tol[i];
                if (shifted - ai > ym) break;
                double dij = fabs(shifted - ym);
                if (dij <= ai && dij < best_d) {
                    best_d = dij;
                    best_i = i;
                }
            }
            if (best_i >= 0 && sm_arr[best_i] < 0) {
                sm_arr[best_i] = j;
                bs_arr[j] = best_i;
            } else if (best_i >= 0) {
                int prev_j = sm_arr[best_i];
                double prev_d = fabs(shift_val[best_i] - y_mz[prev_j]);
                if (best_d < prev_d) {
                    bs_arr[prev_j] = -1;
                    sm_arr[best_i] = j;
                    bs_arr[j] = best_i;
                }
            }
        }
    }

    /* scaled intensities: sqrt(x)*inv_sx and sqrt(y)*inv_sy computed once
     * each instead of per candidate pair - scoring a pair is now just one
     * multiply, no sqrt in the loop at all */
    const double *scaled_x = pre_scaled_x;
    if (!scaled_x) {
        if (!scratch_ensure((void **) &sc->scaled_x, &sc->scaled_x_cap, (size_t) nx * sizeof(double)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        double *scaled_x_mut = sc->scaled_x;
        for (int i = 0; i < nx; i++) {
            scaled_x_mut[i] = (isfinite(x_int[i]) && x_int[i] > 0.0)
                ? sqrt(x_int[i]) * inv_sx
                : 0.0;
        }
        scaled_x = scaled_x_mut;
    }
    const double *scaled_y = pre_scaled_y;
    if (!scaled_y) {
        if (!scratch_ensure((void **) &sc->scaled_y, &sc->scaled_y_cap, (size_t) ny * sizeof(double)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        double *scaled_y_mut = sc->scaled_y;
        for (int j = 0; j < ny; j++) {
            scaled_y_mut[j] = (isfinite(y_int[j]) && y_int[j] > 0.0)
                ? sqrt(y_int[j]) * inv_sy
                : 0.0;
        }
        scaled_y = scaled_y_mut;
    }

    double total = 0.0;
    int matched = 0;
    double matched_xsum = 0.0, matched_ysum = 0.0;

    /* cheap, allocation-free check for whether a conflict exists at all -
     * the bitsets below only get built if one actually does (~1% of the
     * time going by real spectral-library data) */
    int has_conflict = 0;
    for (int i = 0; i < nx; i++) {
        int sj = sm_arr[i];
        if (sj < 0) continue;
        int k = bd_arr[sj];
        if (k >= 0 && k != i) { has_conflict = 1; break; }
    }

    if (!has_conflict) {
        for (int i = 0; i < nx; i++) {
            int dm = dm_arr[i], sm = sm_arr[i];
            if (dm < 0 && sm < 0) continue;
            double ds = (dm >= 0) ? scaled_x[i] * scaled_y[dm] : 0.0;
            double ss = (sm >= 0) ? scaled_x[i] * scaled_y[sm] : 0.0;
            int use_direct = (dm >= 0) && (sm < 0 || ds >= ss);
            double best_s = use_direct ? ds : ss;
            int best_j = use_direct ? dm : sm;
            if (best_s > 0.0) {
                total += best_s;
                matched_xsum += x_int[i];
                matched_ysum += y_int[best_j];
                matched++;
            }
        }
    } else {
        /* Decompose the union of direct (1-to-1) and shifted (1-to-1) matchings
         * into isolated peaks, alternating paths, and alternating even cycles,
         * solving each non-trivial component in O(L) with chain-DP. */
        size_t max_edges = (size_t) nx * 2u;
        size_t x_bs = (size_t) (((unsigned) nx + 7u) >> 3);
        if (!scratch_ensure((void **) &sc->x_vis, &sc->x_vis_cap, x_bs))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        if (!scratch_ensure((void **) &sc->edge_x, &sc->edge_x_cap, max_edges * sizeof(int)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        if (!scratch_ensure((void **) &sc->edge_y, &sc->edge_y_cap, max_edges * sizeof(int)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        if (!scratch_ensure((void **) &sc->edge_w, &sc->edge_w_cap, max_edges * sizeof(double)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        if (!scratch_ensure((void **) &sc->dp_buf, &sc->dp_buf_cap, (max_edges + 1u) * sizeof(double)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */
        if (!scratch_ensure((void **) &sc->dp_take, &sc->dp_take_cap, max_edges * sizeof(unsigned char)))
            /* # nocov start: unreachable OOM guard */
            return -1.0;
            /* # nocov end */

        unsigned char *x_vis = sc->x_vis;
        memset(x_vis, 0, x_bs);
        int *ex = sc->edge_x;
        int *ey = sc->edge_y;
        double *ew = sc->edge_w;
        double *dp_buf = sc->dp_buf;
        unsigned char *dp_take = sc->dp_take;

        /* Drop any duplicate parallel edge (x[i], y) appearing in both passes. */
        for (int i = 0; i < nx; i++) {
            if (dm_arr[i] >= 0 && sm_arr[i] == dm_arr[i]) {
                bs_arr[sm_arr[i]] = -1;
                sm_arr[i] = -1;
            }
        }

        for (int i = 0; i < nx; i++) {
            if (BS_TEST(x_vis, (unsigned)i)) continue;
            int dm = dm_arr[i], sm = sm_arr[i];
            if (dm < 0 && sm < 0) continue;

            /* Fast O(1) path for isolated components (neither y peak shared). */
            if ((dm < 0 || bs_arr[dm] < 0) && (sm < 0 || bd_arr[sm] < 0)) {
                BS_SET(x_vis, (unsigned)i);
                double ds = (dm >= 0) ? scaled_x[i] * scaled_y[dm] : 0.0;
                double ss = (sm >= 0) ? scaled_x[i] * scaled_y[sm] : 0.0;
                int use_direct = (dm >= 0) && (sm < 0 || ds >= ss);
                double best_s = use_direct ? ds : ss;
                int best_j = use_direct ? dm : sm;
                if (best_s > 0.0) {
                    total += best_s;
                    matched_xsum += x_int[i];
                    matched_ysum += y_int[best_j];
                    matched++;
                }
                continue;
            }

            /* Walk backward along (x <-bd- y <-S- x) to find path start or detect cycle. */
            int is_cycle = 0;
            int x_left = i;
            for (;;) {
                int sy = sm_arr[x_left];
                if (sy < 0) break;
                int x_prev = bd_arr[sy];
                if (x_prev < 0) break;
                if (x_prev == i) {
                    is_cycle = 1;
                    break;
                }
                x_left = x_prev;
            }

            /* Walk forward along alternating D and S edges, collecting the component. */
            int L = 0;
            if (!is_cycle && sm_arr[x_left] >= 0) {
                int sy0 = sm_arr[x_left];
                ex[L] = x_left;
                ey[L] = sy0;
                ew[L] = scaled_x[x_left] * scaled_y[sy0];
                L++;
            }
            int cur_x = x_left;
            for (;;) {
                BS_SET(x_vis, (unsigned)cur_x);
                int dy = dm_arr[cur_x];
                if (dy < 0) break;
                ex[L] = cur_x;
                ey[L] = dy;
                ew[L] = scaled_x[cur_x] * scaled_y[dy];
                L++;
                int next_x = bs_arr[dy];
                if (next_x < 0) break;
                ex[L] = next_x;
                ey[L] = dy;
                ew[L] = scaled_x[next_x] * scaled_y[dy];
                L++;
                if (is_cycle && next_x == x_left) break;
                cur_x = next_x;
            }

            if (!is_cycle) {
                solve_path_dp_score(ew, L, dp_buf, dp_take);
                accumulate_path_dp(ex, ey, ew, 0, L, dp_take,
                                   x_int, y_int, &total, &matched,
                                   &matched_xsum, &matched_ysum);
            } else {
                /* Even cycle of length L >= 4: compare skipping ew[0] vs picking ew[0]. */
                double val_a = solve_path_dp_score(ew + 1, L - 1, dp_buf, dp_take);
                double val_b = -1.0;
                if (ew[0] > 0.0) {
                    val_b = ew[0] + ((L > 3)
                        ? solve_path_dp_score(ew + 2, L - 3, dp_buf, dp_take)
                        : 0.0);
                }
                if (ew[0] > 0.0 && val_b > val_a) {
                    total += ew[0];
                    matched++;
                    matched_xsum += x_int[ex[0]];
                    matched_ysum += y_int[ey[0]];
                    if (L > 3) {
                        accumulate_path_dp(ex, ey, ew, 2, L - 3, dp_take,
                                           x_int, y_int, &total, &matched,
                                           &matched_xsum, &matched_ysum);
                    }
                } else {
                    solve_path_dp_score(ew + 1, L - 1, dp_buf, dp_take);
                    accumulate_path_dp(ex, ey, ew, 1, L - 1, dp_take,
                                       x_int, y_int, &total, &matched,
                                       &matched_xsum, &matched_ysum);
                }
            }
        }
    }

    if (total > 1.0) total = 1.0;
    *out_matched = matched;
    *out_matched_xsum = matched_xsum;
    *out_matched_ysum = matched_ysum;
    return total;
}

static int gnps_chain_dp_pair_prepared(
    const double *x_mz, const double *x_int, int nx,
    const double *y_mz, const double *y_int, int ny,
    double x_pre, double y_pre,
    double tol, double ppm_val,
    double xsum, double inv_sx,
    const double *pre_x_tol, const double *pre_scaled_x,
    double pre_ysum, double pre_inv_sy,
    const double *pre_scaled_y,
    GnpsCoreResult *out) {
    if (!y_mz || !y_int || ny < 0) return -1;

    out->score = 0.0;
    out->matches = 0;
    out->score_forward = 0.0;
    out->score_reverse = 0.0;

    if (nx == 0 || ny == 0 || !isfinite(xsum) || xsum <= 0.0 ||
        !isfinite(inv_sx) || inv_sx <= 0.0) return 0;

    double ysum;
    double inv_sy;
    if (pre_ysum >= 0.0) {
        ysum = pre_ysum;
        if (!isfinite(ysum) || ysum <= 0.0 ||
            !isfinite(pre_inv_sy) || pre_inv_sy <= 0.0) return 0;
        inv_sy = pre_inv_sy;
    } else {
        ysum = 0.0;
        for (int i = 0; i < ny; i++) {
            if (!isfinite(y_int[i]) || y_int[i] < 0.0) return 0;
            ysum += y_int[i];
        }
        if (!isfinite(ysum) || ysum <= 0.0) return 0;
        inv_sy = 1.0 / sqrt(ysum);
    }

    int do_shift = (isfinite(x_pre) && isfinite(y_pre));
    double pdiff = 0.0;
    if (do_shift) {
        pdiff = y_pre - x_pre;
        double mp = (x_pre > y_pre) ? x_pre : y_pre;
        if (fabs(pdiff) <= tol + ppm_val * fabs(mp) * 1e-6) do_shift = 0;
    }

    int matched = 0;
    double matched_xsum = 0.0, matched_ysum = 0.0;
    double score = score_matched(x_mz, x_int, nx, y_mz, y_int, ny,
                                 inv_sx, inv_sy, pdiff, do_shift,
                                 tol, ppm_val, pre_x_tol, pre_scaled_x,
                                 pre_scaled_y,
                                 &matched, &matched_xsum, &matched_ysum);
    if (score < 0.0) return -1;
    if (!isfinite(score)) return 0;
    if (score > 1.0) score = 1.0;

    double score_fwd = 0.0;
    double score_rev = 0.0;
    if (matched_ysum > 0.0) {
        score_fwd = score * sqrt(ysum) / sqrt(matched_ysum);
        if (score_fwd > 1.0) score_fwd = 1.0;
    }
    if (matched_xsum > 0.0) {
        score_rev = score * sqrt(xsum) / sqrt(matched_xsum);
        if (score_rev > 1.0) score_rev = 1.0;
    }

    out->score = score;
    out->matches = matched;
    out->score_forward = score_fwd;
    out->score_reverse = score_rev;
    return 0;
}

/**
 * @brief Score one query spectrum against one library spectrum.
 *
 * The portable (non-R-API-dependent) single-pair entry point - safe to
 * call from a worker thread, since it never touches R's C API. Computes
 * the unique-intensity sums and precursor shift, then delegates the
 * actual matching/scoring to score_matched().
 *
 * @param x_mz, x_int  Query spectrum m/z and intensity arrays, length nx.
 * @param nx           Number of peaks in the query spectrum.
 * @param y_mz, y_int  Library spectrum m/z and intensity arrays, length ny.
 * @param ny           Number of peaks in the library spectrum.
 * @param x_pre, y_pre Precursor m/z of the query and library spectrum.
 *                     NaN on either side disables shifted matching.
 * @param tol          Absolute matching tolerance, in Da.
 * @param ppm_val      Relative matching tolerance, in ppm.
 * @param[out] out     Result: score, matches, score_forward, score_reverse.
 * @return 0 on success, -1 on invalid arguments (null pointer, negative
 *         length, or allocation failure). When GNPS_SAFE_R_ERROR() is true
 *         on the main R thread, allocation failures raise via R's error().
 */
int gnps_chain_dp_core_api(
    const double *x_mz, const double *x_int, int nx,
    const double *y_mz, const double *y_int, int ny,
    double x_pre, double y_pre,
    double tol, double ppm_val,
    GnpsCoreResult *out) {
    if (!x_mz || !x_int || !y_mz || !y_int || !out || nx < 0 || ny < 0) return -1;
    if (!isfinite(tol) || !isfinite(ppm_val) || tol < 0.0 || ppm_val < 0.0) return -1;

    out->score = 0.0;
    out->matches = 0;
    out->score_forward = 0.0;
    out->score_reverse = 0.0;

    if (nx == 0 || ny == 0) return 0;

    double xsum = 0.0;
    for (int i = 0; i < nx; i++) {
        if (!isfinite(x_int[i]) || x_int[i] < 0.0) return 0;
        xsum += x_int[i];
    }
    if (!isfinite(xsum) || xsum <= 0.0) return 0;

    double inv_sx = 1.0 / sqrt(xsum);
    return gnps_chain_dp_pair_prepared(
        x_mz, x_int, nx, y_mz, y_int, ny,
        x_pre, y_pre, tol, ppm_val,
        xsum, inv_sx, NULL, NULL, -1.0, 0.0, NULL, out);
}

/* gnps_chain_dp_batch_core_api - one query spectrum against a batch of
 * library spectra, run in parallel across OpenMP threads if enabled.
 *
 * This is the "actually call it in a loop from R thousands of times"
 * problem solved at the C level instead: one .Call() per batch/chunk
 * rather than one per pair, which also cuts the R<->C marshaling overhead
 * that a per-pair loop in R pays every single time. Each thread gets its
 * own score_matched() scratch automatically (thread-local), so no locking
 * is needed here. */

/**
 * @brief Score one query spectrum against a batch of library spectra,
 *        optionally in parallel across OpenMP threads.
 *
 * This is the "actually call it in a loop from R thousands of times"
 * problem solved at the C level instead: one call per batch/chunk rather
 * than one per pair, which also cuts the R<->C marshaling overhead that a
 * per-pair loop in R pays every single time. Each thread gets its own
 * score_matched() scratch automatically (thread-local, see GNPS_TLS), so
 * no locking is needed here - just `#pragma omp parallel for`.
 *
 * @param x_mz, x_int  Query spectrum m/z and intensity arrays, length nx.
 * @param nx           Number of peaks in the query spectrum.
 * @param x_pre        Precursor m/z of the query spectrum.
 * @param y_mz_arr     Array of `n_lib` pointers to library m/z arrays.
 * @param y_int_arr    Array of `n_lib` pointers to library intensity
 *                     arrays (parallel to y_mz_arr).
 * @param ny_arr       Array of `n_lib` peak counts, one per library entry.
 * @param y_pre_arr    Array of `n_lib` library precursor m/z values.
 * @param n_lib        Number of library spectra to score against.
 * @param tol          Absolute matching tolerance, in Da.
 * @param ppm_val      Relative matching tolerance, in ppm.
 * @param[out] out     Array of `n_lib` results, one per library entry.
 * @return 0 if every pair scored successfully, -1 if any one failed
 *         (invalid arguments) or if the top-level arguments themselves
 *         are invalid.
 * @note Requires `-fopenmp` (or the package's `SHLIB_OPENMP_CFLAGS`
 *       equivalent) at compile time to actually run in parallel; without
 *       it the pragma is ignored and this runs serially.
 */
int gnps_chain_dp_batch_core_api(
    const double *x_mz, const double *x_int, int nx, double x_pre,
    const double **y_mz_arr, const double **y_int_arr, const int *ny_arr,
    const double *y_pre_arr, int n_lib,
    double tol, double ppm_val,
    GnpsCoreResult *out) {
    if (!x_mz || !x_int || !y_mz_arr || !y_int_arr || !ny_arr || !y_pre_arr ||
        !out || nx < 0 || n_lib < 0) return -1;
    if (!isfinite(tol) || !isfinite(ppm_val) || tol < 0.0 || ppm_val < 0.0) return -1;

    if (n_lib == 0) return 0;
    if (n_lib == 1) {
        return gnps_chain_dp_core_api(
            x_mz, x_int, nx,
            y_mz_arr[0], y_int_arr[0], ny_arr[0],
            x_pre, y_pre_arr[0], tol, ppm_val,
            &out[0]);
    }

    double xsum = 0.0;
    int bad_x = 0;
    for (int i = 0; i < nx; i++) {
        if (!isfinite(x_int[i]) || x_int[i] < 0.0) {
            bad_x = 1;
            break;
        }
        xsum += x_int[i];
    }
    if (nx == 0 || bad_x || !isfinite(xsum) || xsum <= 0.0) {
        int failures = 0;
        for (int k = 0; k < n_lib; k++) {
            if (!y_mz_arr[k] || !y_int_arr[k] || ny_arr[k] < 0) {
                /* # nocov start: portable-C null/negative-length guard */
                failures++;
                continue;
                /* # nocov end */
            }
            out[k].score = 0.0;
            out[k].matches = 0;
            out[k].score_forward = 0.0;
            out[k].score_reverse = 0.0;
        }
        return failures ? -1 : 0;
    }

    double inv_sx = 1.0 / sqrt(xsum);
    const double eps_tol = sqrt(DBL_EPSILON);
    double stack_x_tol[512];
    double stack_scaled_x[512];
    double *heap_buf = NULL;
    double *pre_x_tol = stack_x_tol;
    double *pre_scaled_x = stack_scaled_x;
    if (nx > 512) {
        heap_buf = (double *) xmalloc((size_t) nx * 2u * sizeof(double));
        if (!heap_buf) return -1;
        pre_x_tol = heap_buf;
        pre_scaled_x = heap_buf + nx;
    }
    for (int i = 0; i < nx; i++) {
        pre_x_tol[i] = tol + ppm_val * x_mz[i] * 1e-6 + eps_tol;
        pre_scaled_x[i] = sqrt(x_int[i]) * inv_sx;
    }

    int failures = 0;
    #ifdef _OPENMP
    #pragma omp parallel for schedule(dynamic) reduction(+:failures) if(n_lib > 1)
    #endif
    for (int k = 0; k < n_lib; k++) {
        int rc = gnps_chain_dp_pair_prepared(
            x_mz, x_int, nx,
            y_mz_arr[k], y_int_arr[k], ny_arr[k],
            x_pre, y_pre_arr[k], tol, ppm_val,
            xsum, inv_sx, pre_x_tol, pre_scaled_x,
            -1.0, 0.0, NULL,
            &out[k]);
        if (rc != 0) failures++;
    }
    free(heap_buf);
    return failures ? -1 : 0;
}

/**
 * @brief Free memory previously returned across the C API boundary
 *        (e.g. GnpsJoinResult::x_idx / y_idx).
 * @param ptr Pointer to free; safe to pass NULL.
 */
void gnps_free_ptr(void *ptr) {
    free(ptr);
}

/* gnps_aligned_core_api / gnps_join_core_api - backward-compat paths, not
 * called in a tight per-pair loop the way gnps_chain_dp is, so left as
 * plain one-shot malloc/free like the original. Worth revisiting the same
 * way if profiling ever shows these matter too. */

/**
 * @brief Score two already peak-aligned spectra (backward-compatible
 *        path - the caller has already done the join).
 *
 * Unlike gnps_chain_dp_core_api(), this takes two spectra of the *same*
 * length `n` where row `i` in each represents a candidate matched pair
 * (missing/NA on one side for an unmatched peak). Builds a full score
 * matrix over unique m/z groups and solves it exactly with the Hungarian
 * algorithm - O(n^3) in the number of unique groups, but that's small
 * here because the input is already filtered down to matched peaks.
 *
 * @param x_mz, x_int  Query-side aligned m/z and intensity, length n.
 * @param y_mz, y_int  Library-side aligned m/z and intensity, length n.
 * @param n            Number of aligned rows.
 * @param[out] out     Result: score, matches, score_forward ==
 *                     score_reverse == score (pre-aligned inputs have no
 *                     separate forward/reverse normalization).
 * @return 0 on success, -1 on invalid arguments.
 */
int gnps_aligned_core_api(
    const double *x_mz, const double *x_int,
    const double *y_mz, const double *y_int,
    int n,
    GnpsCoreResult *out) {
    if (!x_mz || !x_int || !y_mz || !y_int || !out || n < 0) return -1;

    out->score = 0.0;
    out->matches = 0;
    out->score_forward = 0.0;
    out->score_reverse = 0.0;
    if (n == 0) return 0;

    KP *buf = (KP *) xmalloc((size_t) n * sizeof(KP));
    double *keep_xmz = NULL;
    double *keep_ymz = NULL;
    double *keep_xin = NULL;
    double *keep_yin = NULL;
    int *x_fac = NULL;
    int *y_fac = NULL;
    KP *kpb = NULL;
    double *sm = NULL;
    char *hbuf = NULL;
    int rc = -1;
    if (!buf) return -1;

    int m = 0;
    for (int i = 0; i < n; i++) {
        if (!gnps_is_missing(x_mz[i])) {
            buf[m].key = x_mz[i];
            buf[m].pos = i;
            m++;
        }
    }
    if (m > 1) qsort(buf, (size_t) m, sizeof(KP), kp_cmp);
    double xs_sum = 0.0;
    for (int i = 0; i < m; i++) {
        if (i == 0 || buf[i].key != buf[i - 1].key) {
            double v = x_int[buf[i].pos];
            if (!isfinite(v) || v < 0.0) {
                rc = 0;
                goto cleanup;
            }
            xs_sum += v;
        }
    }

    m = 0;
    for (int i = 0; i < n; i++) {
        if (!gnps_is_missing(y_mz[i])) {
            buf[m].key = y_mz[i];
            buf[m].pos = i;
            m++;
        }
    }
    if (m > 1) qsort(buf, (size_t) m, sizeof(KP), kp_cmp);
    double ys_sum = 0.0;
    for (int i = 0; i < m; i++) {
        if (i == 0 || buf[i].key != buf[i - 1].key) {
            double v = y_int[buf[i].pos];
            if (!isfinite(v) || v < 0.0) {
                rc = 0;
                goto cleanup;
            }
            ys_sum += v;
        }
    }
    free(buf);
    buf = NULL;

    if (!isfinite(xs_sum) || xs_sum <= 0.0 ||
        !isfinite(ys_sum) || ys_sum <= 0.0) {
        rc = 0;
        goto cleanup;
    }

    int l = 0;
    for (int i = 0; i < n; i++) {
        if (!gnps_is_missing(x_mz[i]) && !gnps_is_missing(y_mz[i])) l++;
    }
    if (l == 0) {
        rc = 0;
        goto cleanup;
    }

    keep_xmz = (double *) xmalloc((size_t) l * sizeof(double));
    keep_ymz = (double *) xmalloc((size_t) l * sizeof(double));
    keep_xin = (double *) xmalloc((size_t) l * sizeof(double));
    keep_yin = (double *) xmalloc((size_t) l * sizeof(double));
    x_fac = (int *) xmalloc((size_t) l * sizeof(int));
    y_fac = (int *) xmalloc((size_t) l * sizeof(int));
    kpb = (KP *) xmalloc((size_t) l * sizeof(KP));
    if (!keep_xmz || !keep_ymz || !keep_xin || !keep_yin ||
        !x_fac || !y_fac || !kpb) {
        /* # nocov start: unreachable OOM guard */
        goto cleanup;
        /* # nocov end */
    }
    {
        int k = 0;
        for (int i = 0; i < n; i++) {
            if (!gnps_is_missing(x_mz[i]) && !gnps_is_missing(y_mz[i])) {
                keep_xmz[k] = x_mz[i];
                keep_ymz[k] = y_mz[i];
                keep_xin[k] = x_int[i];
                keep_yin[k] = y_int[i];
                k++;
            }
        }
        for (int i = 0; i < l; i++) {
            kpb[i].key = keep_xmz[i];
            kpb[i].pos = i;
        }
        if (l > 1) qsort(kpb, (size_t) l, sizeof(KP), kp_cmp);
        int rank = 0;
        for (int i = 0; i < l; i++) {
            if (i == 0 || kpb[i].key != kpb[i - 1].key) rank++;
            x_fac[kpb[i].pos] = rank;
        }
        for (int i = 0; i < l; i++) {
            kpb[i].key = keep_ymz[i];
            kpb[i].pos = i;
        }
        if (l > 1) qsort(kpb, (size_t) l, sizeof(KP), kp_cmp);
        rank = 0;
        for (int i = 0; i < l; i++) {
            if (i == 0 || kpb[i].key != kpb[i - 1].key) rank++;
            y_fac[kpb[i].pos] = rank;
        }
    }

    int n_xg = 0, n_yg = 0;
    for (int i = 0; i < l; i++) {
        if (x_fac[i] > n_xg) n_xg = x_fac[i];
        if (y_fac[i] > n_yg) n_yg = y_fac[i];
    }

    int N = (n_xg > n_yg) ? n_xg : n_yg;
    double inv_sxs = 1.0 / sqrt(xs_sum), inv_sys = 1.0 / sqrt(ys_sum);
    sm = (double *) xcalloc((size_t) N * (size_t) N, sizeof(double));
    if (!sm) goto cleanup;
    for (int i = 0; i < l; i++) {
        if (!isfinite(keep_xin[i]) || keep_xin[i] < 0.0 ||
            !isfinite(keep_yin[i]) || keep_yin[i] < 0.0) {
            rc = 0;
            goto cleanup;
        }
        size_t r = (size_t) (x_fac[i] - 1), c = (size_t) (y_fac[i] - 1);
        sm[r * (size_t) N + c] = sqrt(keep_xin[i]) * inv_sxs
                                 * sqrt(keep_yin[i]) * inv_sys;
    }

    size_t N1 = (size_t) (N + 1);
    size_t buf_sz = N1 * 3 * sizeof(double) + N1 * 3 * sizeof(int);
    hbuf = (char *) xmalloc(buf_sz);
    if (!hbuf) goto cleanup;

    int *p = NULL;
    solve_hungarian_max_square(sm, N, hbuf, &p);

    double total = 0.0;
    int matched = 0;
    for (int j = 1; j <= N; j++) {
        double sc = sm[(size_t) (p[j] - 1) * (size_t) N + (size_t) (j - 1)];
        if (sc > 0.0) {
            total += sc;
            matched++;
        }
    }

    if (total > 1.0) total = 1.0;
    out->score = total;
    out->matches = matched;
    out->score_forward = total;
    out->score_reverse = total;
    rc = 0;

cleanup:
    free(hbuf);
    free(sm);
    free(kpb);
    free(x_fac);
    free(y_fac);
    free(keep_xmz);
    free(keep_ymz);
    free(keep_xin);
    free(keep_yin);
    free(buf);
    return rc;
}

/**
 * @brief Peak matching only, no scoring (backward-compatible path).
 *
 * Replicates the outer-join semantics of the original MsCoreUtils-style
 * join: direct pass matches x against y, shifted pass matches x+pdiff
 * against y (skipped if the precursor difference is within tolerance),
 * and the result merges direct matches, shifted matches, and unmatched
 * entries from either side (NA on the missing side).
 *
 * @param x    Query m/z values, length nx.
 * @param nx   Number of query values.
 * @param y    Library m/z values, length ny.
 * @param ny   Number of library values.
 * @param x_pre, y_pre Precursor m/z of the query and library spectrum.
 * @param tol      Absolute matching tolerance, in Da.
 * @param ppm_val  Relative matching tolerance, in ppm.
 * @param[out] out Result: parallel `x_idx`/`y_idx` arrays (caller-owned,
 *                 free with gnps_free_ptr()) and `n_rows`, the number of
 *                 rows in the outer join. -1 in either index marks "no
 *                 match on this side" for that row.
 * @return 0 on success, -1 on invalid arguments.
 */
int gnps_join_core_api(
    const double *x, int nx,
    const double *y, int ny,
    double x_pre, double y_pre,
    double tol, double ppm_val,
    GnpsJoinResult *out) {
    if (!x || !y || !out || nx < 0 || ny < 0) return -1;
    if (!isfinite(tol) || !isfinite(ppm_val) || tol < 0.0 || ppm_val < 0.0) return -1;

    out->x_idx = NULL;
    out->y_idx = NULL;
    out->n_rows = 0;

    if (nx == 0 && ny == 0) return 0;

    const double pdiff = y_pre - x_pre;
    const double max_pre = (x_pre > y_pre) ? x_pre : y_pre;
    const double pdiff_tol = tol + ppm_val * fabs(max_pre) * 1e-6;
    const int do_pdiff = (isfinite(x_pre) && isfinite(y_pre) &&
                          fabs(pdiff) > pdiff_tol);
    const double eps_tol = sqrt(DBL_EPSILON);

    MI *xs_arr = (MI *) xmalloc((size_t) nx * sizeof(MI));
    MI *ys_arr = (MI *) xmalloc((size_t) ny * sizeof(MI));
    int *dm_x = NULL;
    int *dm_y = NULL;
    int *sm_x = NULL;
    unsigned char *y_used = NULL;
    int *ox = NULL;
    int *oy = NULL;
    int rc = -1;
    if (!xs_arr || !ys_arr) goto cleanup;

    int vx = 0, vy = 0;
    for (int i = 0; i < nx; i++) {
        if (!gnps_is_missing(x[i])) {
            xs_arr[vx].mass = x[i];
            xs_arr[vx].idx = i;
            vx++;
        }
    }
    for (int i = 0; i < ny; i++) {
        if (!gnps_is_missing(y[i])) {
            ys_arr[vy].mass = y[i];
            ys_arr[vy].idx = i;
            vy++;
        }
    }
    if (vx > 1) qsort(xs_arr, (size_t) vx, sizeof(MI), mi_cmp);
    if (vy > 1) qsort(ys_arr, (size_t) vy, sizeof(MI), mi_cmp);

    dm_x = (int *) xmalloc((size_t) vx * sizeof(int));
    dm_y = (int *) xmalloc((size_t) vy * sizeof(int));
    sm_x = (int *) xmalloc((size_t) vx * sizeof(int));
    const size_t bsz = (ny > 0) ? (((size_t) ny + 7u) >> 3) : 1u;
    y_used = (unsigned char *) xcalloc(bsz, 1);
    if (!dm_x || !dm_y || !sm_x || !y_used) goto cleanup;

    if (vx > 0) {
        memset(dm_x, 0xFF, (size_t) vx * sizeof(int));
        memset(sm_x, 0xFF, (size_t) vx * sizeof(int));
    }
    if (vy > 0) memset(dm_y, 0xFF, (size_t) vy * sizeof(int));

    {
        int ilo = 0;
        for (int j = 0; j < vy; j++) {
            double ym = ys_arr[j].mass;
            while (ilo < vx) {
                double xm = xs_arr[ilo].mass;
                if (xm + tol + ppm_val * xm * 1e-6 + eps_tol >= ym) break;
                ilo++;
            }
            int best_i = -1;
            double best_d = DBL_MAX;
            for (int i = ilo; i < vx; i++) {
                double xm = xs_arr[i].mass;
                if (xm - tol - ppm_val * xm * 1e-6 - eps_tol > ym) break;
                double ai = tol + ppm_val * xm * 1e-6 + eps_tol;
                double dij = fabs(xm - ym);
                if (dij <= ai && dij < best_d) {
                    best_d = dij;
                    best_i = i;
                }
            }
            if (best_i >= 0 && dm_x[best_i] < 0) {
                dm_x[best_i] = j;
                dm_y[j] = best_i;
            } else if (best_i >= 0) {
                int prev_j = dm_x[best_i];
                double prev_d = fabs(xs_arr[best_i].mass - ys_arr[prev_j].mass);
                if (best_d < prev_d) {
                    dm_y[prev_j] = -1;
                    dm_x[best_i] = j;
                    dm_y[j] = best_i;
                }
            }
        }
    }

    if (do_pdiff) {
        int ilo = 0;
        for (int j = 0; j < vy; j++) {
            double ym = ys_arr[j].mass;
            while (ilo < vx) {
                double shifted = xs_arr[ilo].mass + pdiff;
                double ai = tol + ppm_val * fabs(shifted) * 1e-6 + eps_tol;
                if (shifted + ai >= ym) break;
                ilo++;
            }
            int best_i = -1;
            double best_d = DBL_MAX;
            for (int i = ilo; i < vx; i++) {
                double shifted = xs_arr[i].mass + pdiff;
                double ai = tol + ppm_val * fabs(shifted) * 1e-6 + eps_tol;
                if (shifted - ai > ym) break;
                double dij = fabs(shifted - ym);
                if (dij <= ai && dij < best_d) {
                    best_d = dij;
                    best_i = i;
                }
            }
            if (best_i >= 0 && sm_x[best_i] < 0) {
                sm_x[best_i] = j;
            } else if (best_i >= 0) {
                int prev_j = sm_x[best_i];
                double prev_d = fabs(xs_arr[best_i].mass + pdiff - ys_arr[prev_j].mass);
                if (best_d < prev_d) sm_x[best_i] = j;
            }
        }
    }

    int cnt = 0;
    for (int i = 0; i < nx; i++) if (gnps_is_missing(x[i])) cnt++;
    for (int i = 0; i < vx; i++) {
        if (dm_x[i] >= 0) {
            BS_SET(y_used, (unsigned)ys_arr[dm_x[i]].idx);
            cnt++;
        } else {
            cnt++;
        }
    }
    for (int i = 0; i < vx; i++) {
        if (sm_x[i] >= 0) cnt++;
    }
    for (int i = 0; i < ny; i++) {
        if (!gnps_is_missing(y[i]) && !BS_TEST(y_used, (unsigned)i)) cnt++;
    }

    ox = (int *) xmalloc((size_t) cnt * sizeof(int));
    oy = (int *) xmalloc((size_t) cnt * sizeof(int));
    if (!ox || !oy) goto cleanup;

    int pos = 0;
    for (int i = 0; i < nx; i++) {
        if (gnps_is_missing(x[i])) {
            ox[pos] = i;
            oy[pos] = -1;
            pos++;
        }
    }
    for (int i = 0; i < vx; i++) {
        ox[pos] = xs_arr[i].idx;
        oy[pos] = (dm_x[i] >= 0) ? ys_arr[dm_x[i]].idx : -1;
        pos++;
    }
    for (int i = 0; i < vx; i++) {
        if (sm_x[i] >= 0) {
            ox[pos] = xs_arr[i].idx;
            oy[pos] = ys_arr[sm_x[i]].idx;
            pos++;
        }
    }
    for (int i = 0; i < ny; i++) {
        if (!gnps_is_missing(y[i]) && !BS_TEST(y_used, (unsigned)i)) {
            ox[pos] = -1;
            oy[pos] = i;
            pos++;
        }
    }

    out->x_idx = ox;
    out->y_idx = oy;
    out->n_rows = cnt;
    ox = NULL;
    oy = NULL;
    rc = 0;

cleanup:
    free(ox);
    free(oy);
    free(y_used);
    free(sm_x);
    free(dm_y);
    free(dm_x);
    free(ys_arr);
    free(xs_arr);
    return rc;
}

#if GNPS_HAS_R_API

static int check_spectrum_matrix_sexp(SEXP m, const char *name) {
    if (!isReal(m)) {
        error("%s must be a numeric (double) 2-column matrix", name);
    }
    SEXP dim = getAttrib(m, R_DimSymbol);
    if (!isInteger(dim) || LENGTH(dim) != 2) {
        error("%s must be a 2D matrix", name);
    }
    int nrow = INTEGER(dim)[0];
    int ncol = INTEGER(dim)[1];
    if (nrow < 0 || ncol < 2 || XLENGTH(m) < (R_xlen_t) nrow * 2) {
        error("%s must have at least 2 columns (mz, intensity)", name);
    }
    return nrow;
}

static int check_spectrum_matrix_sexp_indexed(SEXP m, const char *list_name, int idx1) {
    if (isReal(m)) {
        SEXP dim = getAttrib(m, R_DimSymbol);
        if (isInteger(dim) && LENGTH(dim) == 2) {
            int nrow = INTEGER(dim)[0];
            int ncol = INTEGER(dim)[1];
            if (nrow >= 0 && ncol >= 2 && XLENGTH(m) >= (R_xlen_t) nrow * 2) {
                return nrow;
            }
        }
    }
    char elem_name[48];
    snprintf(elem_name, sizeof(elem_name), "%s[[%d]]", list_name, idx1);
    return check_spectrum_matrix_sexp(m, elem_name);
}

static void check_mz_sorted_finite(const double *mz, int n,
                                   const char *name, int idx1) {
    if (n <= 0) return;
    int bad = !isfinite(mz[0]);
    if (!bad) {
        for (int r = 1; r < n; r++) {
            if (!isfinite(mz[r]) || mz[r] < mz[r - 1]) {
                bad = 1;
                break;
            }
        }
    }
    if (bad) {
        if (idx1 > 0) {
            error("%s[[%d]] m/z values must be finite and sorted in ascending order",
                  name, idx1);
        }
        error("%s m/z values must be finite and sorted in ascending order", name);
    }
}

/**
 * @brief R entry point: score one query spectrum against one library
 *        spectrum (the hot path).
 * @param x, y              nx2 numeric matrices, columns [mz, intensity],
 *                          sorted by mz (sanitized spectra).
 * @param xPrecursorMz      Scalar, query precursor m/z.
 * @param yPrecursorMz      Scalar, library precursor m/z.
 * @param tolerance         Scalar, absolute tolerance in Da.
 * @param ppm               Scalar, relative tolerance in ppm.
 * @return Numeric vector of length 4:
 *         c(score, matches, score_forward, score_reverse).
 */
SEXP C_gnps_chain_dp(SEXP x, SEXP y,
                     SEXP xPrecursorMz, SEXP yPrecursorMz,
                     SEXP tolerance, SEXP ppm) {
    int nx = check_spectrum_matrix_sexp(x, "x");
    int ny = check_spectrum_matrix_sexp(y, "y");
    const double *x_mz = REAL(x), *x_int = x_mz + nx;
    const double *y_mz = REAL(y), *y_int = y_mz + ny;
    check_mz_sorted_finite(x_mz, nx, "x", 0);
    check_mz_sorted_finite(y_mz, ny, "y", 0);
    double x_pre = asReal(xPrecursorMz), y_pre = asReal(yPrecursorMz);
    double tol = asReal(tolerance), ppm_val = asReal(ppm);

    GnpsCoreResult out;
    int rc = gnps_chain_dp_core_api(
        x_mz, x_int, nx,
        y_mz, y_int, ny,
        x_pre, y_pre, tol, ppm_val,
        &out
    );

    if (rc != 0) error("gnps_chain_dp_core_api failed");
    return make_result(out.score, out.matches, out.score_forward, out.score_reverse);
}

/**
 * @brief R entry point: score one query spectrum against a batch of
 *        library spectra, potentially in parallel via OpenMP.
 *
 * All R API access (unpacking `y_list`, reading precursor m/z, etc.)
 * happens here on the main thread before any parallel work starts; the
 * batch loop itself only ever touches raw C arrays. See
 * gnps_chain_dp_batch_core_api() for the actual parallel loop.
 *
 * @param x             nx2 numeric matrix, query spectrum [mz, intensity].
 * @param xPrecursorMz  Scalar, query precursor m/z.
 * @param y_list        List of n-by-2 numeric matrices, one per library
 *                      spectrum (same layout as `y` in C_gnps_chain_dp).
 * @param yPrecursorMz  Numeric vector, one precursor m/z per y_list entry.
 * @param tolerance     Scalar, absolute tolerance in Da.
 * @param ppm           Scalar, relative tolerance in ppm.
 * @return An `n_lib` x 4 numeric matrix: columns score, matches,
 *         score_forward, score_reverse, one row per y_list entry.
 */
SEXP C_gnps_chain_dp_batch(SEXP x, SEXP xPrecursorMz,
                           SEXP y_list, SEXP yPrecursorMz,
                           SEXP tolerance, SEXP ppm) {
    int nx = check_spectrum_matrix_sexp(x, "x");
    if (!isNewList(y_list)) error("y_list must be a list of matrices");
    if (!isReal(yPrecursorMz)) error("yPrecursorMz must be a numeric vector");

    const double *x_mz = REAL(x), *x_int = x_mz + nx;
    check_mz_sorted_finite(x_mz, nx, "x", 0);
    double x_pre = asReal(xPrecursorMz);
    double tol = asReal(tolerance), ppm_val = asReal(ppm);

    if (!isfinite(tol) || !isfinite(ppm_val) || tol < 0.0 || ppm_val < 0.0)
        error("gnps_chain_dp_batch_core_api failed");

    int n_lib = LENGTH(y_list);
    if (LENGTH(yPrecursorMz) != n_lib)
        error("yPrecursorMz must have one entry per y_list element");
    if (n_lib == 0) {
        return allocMatrix(REALSXP, 0, 4);
    }
    const double *y_pre_arr = REAL(yPrecursorMz);

    /* All R API access happens here, on the main thread, before any
     * parallel work starts - R_alloc ensures cleanup on longjmp if any
     * y_list element fails validation. */
    const double **y_mz_arr  = (const double **) R_alloc((size_t) n_lib, sizeof(double *));
    const double **y_int_arr = (const double **) R_alloc((size_t) n_lib, sizeof(double *));
    int *ny_arr = (int *) R_alloc((size_t) n_lib, sizeof(int));

    for (int k = 0; k < n_lib; k++) {
        if ((k & 4095) == 0) R_CheckUserInterrupt();
        SEXP yk = VECTOR_ELT(y_list, k);
        int nyk = check_spectrum_matrix_sexp_indexed(yk, "y_list", k + 1);
        ny_arr[k] = nyk;
        y_mz_arr[k] = REAL(yk);
        check_mz_sorted_finite(y_mz_arr[k], nyk, "y_list", k + 1);
        y_int_arr[k] = y_mz_arr[k] + nyk;
    }

    GnpsCoreResult *results =
        (GnpsCoreResult *) R_alloc((size_t) n_lib, sizeof(GnpsCoreResult));

    int rc = gnps_chain_dp_batch_core_api(
        x_mz, x_int, nx, x_pre,
        y_mz_arr, y_int_arr, ny_arr, y_pre_arr, n_lib,
        tol, ppm_val, results);

    if (rc != 0) error("gnps_chain_dp_batch_core_api failed");

    SEXP out = PROTECT(allocMatrix(REALSXP, n_lib, 4));
    double *o = REAL(out);
    for (int k = 0; k < n_lib; k++) {
        size_t sk = (size_t) k;
        size_t sn = (size_t) n_lib;
        o[sk] = results[k].score;
        o[sk + sn] = (double) results[k].matches;
        o[sk + 2 * sn] = results[k].score_forward;
        o[sk + 3 * sn] = results[k].score_reverse;
    }
    UNPROTECT(1);
    return out;
}

/**
 * @brief R entry point: score one query spectrum against an indexed subset
 *        of `y_list` without slicing `y_list` in R.
 */
SEXP C_gnps_chain_dp_batch_indexed(SEXP x, SEXP xPrecursorMz,
                                   SEXP y_list, SEXP yPrecursorMz,
                                   SEXP y_idx,
                                   SEXP tolerance, SEXP ppm) {
    int nx = check_spectrum_matrix_sexp(x, "x");
    if (!isNewList(y_list)) error("y_list must be a list of matrices");
    if (!isReal(yPrecursorMz)) error("yPrecursorMz must be a numeric vector");
    if (!isInteger(y_idx)) error("y_idx must be an integer vector");

    const double *x_mz = REAL(x), *x_int = x_mz + nx;
    check_mz_sorted_finite(x_mz, nx, "x", 0);
    double x_pre = asReal(xPrecursorMz);
    double tol = asReal(tolerance), ppm_val = asReal(ppm);

    if (!isfinite(tol) || !isfinite(ppm_val) || tol < 0.0 || ppm_val < 0.0)
        error("gnps_chain_dp_batch_core_api failed");

    int n_total = LENGTH(y_list);
    if (LENGTH(yPrecursorMz) != n_total)
        error("yPrecursorMz must have one entry per y_list element");

    int n_sub = LENGTH(y_idx);
    if (n_sub == 0) {
        return allocMatrix(REALSXP, 0, 4);
    }
    const double *y_pre_full = REAL(yPrecursorMz);
    const int *idx_arr = INTEGER(y_idx);

    const double **y_mz_arr  = (const double **) R_alloc((size_t) n_sub, sizeof(double *));
    const double **y_int_arr = (const double **) R_alloc((size_t) n_sub, sizeof(double *));
    int *ny_arr = (int *) R_alloc((size_t) n_sub, sizeof(int));
    double *y_pre_sub = (double *) R_alloc((size_t) n_sub, sizeof(double));
    unsigned char *checked = (unsigned char *) R_alloc((size_t) n_total, sizeof(unsigned char));
    memset(checked, 0, (size_t) n_total);

    for (int k = 0; k < n_sub; k++) {
        if ((k & 4095) == 0) R_CheckUserInterrupt();
        int pos1 = idx_arr[k];
        if (pos1 == NA_INTEGER || pos1 < 1 || pos1 > n_total) {
            error("y_idx[%d] out of range [1, %d]", k + 1, n_total);
        }
        int pos0 = pos1 - 1;
        SEXP yk = VECTOR_ELT(y_list, pos0);
        int nyk = check_spectrum_matrix_sexp_indexed(yk, "y_list", pos1);
        ny_arr[k] = nyk;
        y_mz_arr[k] = REAL(yk);
        if (!checked[pos0]) {
            check_mz_sorted_finite(y_mz_arr[k], nyk, "y_list", pos1);
            checked[pos0] = 1u;
        }
        y_int_arr[k] = y_mz_arr[k] + nyk;
        y_pre_sub[k] = y_pre_full[pos0];
    }

    GnpsCoreResult *results =
        (GnpsCoreResult *) R_alloc((size_t) n_sub, sizeof(GnpsCoreResult));

    int rc = gnps_chain_dp_batch_core_api(
        x_mz, x_int, nx, x_pre,
        y_mz_arr, y_int_arr, ny_arr, y_pre_sub, n_sub,
        tol, ppm_val, results);

    if (rc != 0) error("gnps_chain_dp_batch_core_api failed");

    SEXP out = PROTECT(allocMatrix(REALSXP, n_sub, 4));
    double *o = REAL(out);
    for (int k = 0; k < n_sub; k++) {
        size_t sk = (size_t) k;
        size_t sn = (size_t) n_sub;
        o[sk] = results[k].score;
        o[sk + sn] = (double) results[k].matches;
        o[sk + 2 * sn] = results[k].score_forward;
        o[sk + 3 * sn] = results[k].score_reverse;
    }
    UNPROTECT(1);
    return out;
}

typedef struct {
    int f;
    int t;
    int m;
    double s;
} GnpsEdgeRec;

typedef struct {
    GnpsEdgeRec *data;
    size_t len;
    size_t cap;
} GnpsEdgeBuf;

#ifdef _OPENMP
static int edge_rec_cmp(const void *a, const void *b) {
    const GnpsEdgeRec *ea = (const GnpsEdgeRec *) a;
    const GnpsEdgeRec *eb = (const GnpsEdgeRec *) b;
    if (ea->f != eb->f) return (ea->f < eb->f) ? -1 : 1;
    return (ea->t < eb->t) ? -1 : (ea->t > eb->t);
}
#endif

static SEXP build_all_pairs_list(SEXP rf, SEXP rt, SEXP rs, SEXP rm,
                                 const double bins[10]) {
    SEXP res = PROTECT(allocVector(VECSXP, 5));
    SET_VECTOR_ELT(res, 0, rf);
    SET_VECTOR_ELT(res, 1, rt);
    SET_VECTOR_ELT(res, 2, rs);
    SET_VECTOR_ELT(res, 3, rm);
    SEXP rbins = PROTECT(allocVector(REALSXP, 10));
    double *bp = REAL(rbins);
    for (int b = 0; b < 10; b++) bp[b] = bins[b];
    SET_VECTOR_ELT(res, 4, rbins);

    SEXP nms = PROTECT(allocVector(STRSXP, 5));
    SET_STRING_ELT(nms, 0, mkChar("feature_id"));
    SET_STRING_ELT(nms, 1, mkChar("target_id"));
    SET_STRING_ELT(nms, 2, mkChar("score"));
    SET_STRING_ELT(nms, 3, mkChar("matched_peaks"));
    SET_STRING_ELT(nms, 4, mkChar("bin_counts"));
    setAttrib(res, R_NamesSymbol, nms);
    UNPROTECT(3);
    return res;
}

static void free_edge_bufs(GnpsEdgeBuf *bufs, int n_bufs) {
    if (!bufs) return;
    for (int i = 0; i < n_bufs; i++) free(bufs[i].data);
    free(bufs);
}

typedef struct {
    GnpsEdgeBuf *t_bufs;
    int max_threads;
    GnpsEdgeRec *merged;
    size_t total_edges;
    int nonempty_bufs;
    double bins[10];
    SEXP result;
} AllPairsCopyCtx;

static SEXP all_pairs_copy_body(void *data) {
    AllPairsCopyCtx *ctx = (AllPairsCopyCtx *) data;
    R_xlen_t r_len = (R_xlen_t) ctx->total_edges;
    SEXP rf = PROTECT(allocVector(INTSXP, r_len));
    SEXP rt = PROTECT(allocVector(INTSXP, r_len));
    SEXP rs = PROTECT(allocVector(REALSXP, r_len));
    SEXP rm = PROTECT(allocVector(INTSXP, r_len));
    int *fp = INTEGER(rf);
    int *tp = INTEGER(rt);
    double *sp = REAL(rs);
    int *mp = INTEGER(rm);

    if (ctx->total_edges > 0) {
        #ifdef _OPENMP
        if (ctx->nonempty_bufs > 1 && ctx->total_edges > 1) {
            ctx->merged = (GnpsEdgeRec *) malloc(ctx->total_edges * sizeof(GnpsEdgeRec));
            if (!ctx->merged) {
                UNPROTECT(4);
                error("gnps_chain_dp_all_pairs failed: merge buffer allocation failed");
            }
            size_t pos = 0;
            for (int t = 0; t < ctx->max_threads; t++) {
                if (ctx->t_bufs[t].len > 0) {
                    memcpy(ctx->merged + pos, ctx->t_bufs[t].data,
                           ctx->t_bufs[t].len * sizeof(GnpsEdgeRec));
                    pos += ctx->t_bufs[t].len;
                }
            }
            qsort(ctx->merged, ctx->total_edges, sizeof(GnpsEdgeRec), edge_rec_cmp);
            for (size_t k = 0; k < ctx->total_edges; k++) {
                fp[k] = ctx->merged[k].f;
                tp[k] = ctx->merged[k].t;
                sp[k] = ctx->merged[k].s;
                mp[k] = ctx->merged[k].m;
            }
        } else {
        #endif
            size_t pos = 0;
            for (int t = 0; t < ctx->max_threads; t++) {
                for (size_t k = 0; k < ctx->t_bufs[t].len; k++) {
                    fp[pos] = ctx->t_bufs[t].data[k].f;
                    tp[pos] = ctx->t_bufs[t].data[k].t;
                    sp[pos] = ctx->t_bufs[t].data[k].s;
                    mp[pos] = ctx->t_bufs[t].data[k].m;
                    pos++;
                }
            }
        #ifdef _OPENMP
        }
        #endif
    }

    ctx->result = build_all_pairs_list(rf, rt, rs, rm, ctx->bins);
    UNPROTECT(4);
    return ctx->result;
}

static void all_pairs_copy_cleanup(void *data) {
    AllPairsCopyCtx *ctx = (AllPairsCopyCtx *) data;
    free(ctx->merged);
    ctx->merged = NULL;
    free_edge_bufs(ctx->t_bufs, ctx->max_threads);
    ctx->t_bufs = NULL;
}

/**
 * @brief R entry point: compute all-pairs upper-triangle GNPS/cosine edges and
 *        10-bin score histogram in C (with OpenMP across queries when enabled).
 *        An optional logical scalar attribute `symmetric` on `x_list` enables
 *        on-the-fly symmetric averaging inside C without changing the 6-arg ABI.
 */
SEXP C_gnps_chain_dp_all_pairs(SEXP x_list, SEXP xPrecursorMz,
                               SEXP tolerance, SEXP ppm,
                               SEXP threshold, SEXP matched_peaks) {
    if (!isNewList(x_list)) error("x_list must be a list of matrices");
    int n = LENGTH(x_list);

    SEXP sym_attr = getAttrib(x_list, install("symmetric"));
    int symmetric = (sym_attr != R_NilValue && isLogical(sym_attr) &&
                     LENGTH(sym_attr) == 1 && LOGICAL(sym_attr)[0] == 1);

    double tol = asReal(tolerance);
    double ppm_val = asReal(ppm);
    if (!isfinite(tol) || !isfinite(ppm_val) || tol < 0.0 || ppm_val < 0.0)
        error("gnps_chain_dp_all_pairs failed: invalid tolerance or ppm");

    int use_precursors = (xPrecursorMz != R_NilValue);
    if (use_precursors && (!isReal(xPrecursorMz) || LENGTH(xPrecursorMz) != n))
        error("xPrecursorMz must be NULL or a numeric vector matching x_list");

    int has_thresh = (threshold != R_NilValue);
    double thresh_val = 0.0;
    if (has_thresh) {
        if ((!isReal(threshold) && !isInteger(threshold)) || LENGTH(threshold) != 1)
            error("threshold must be NULL or a numeric value between 0 and 1");
        thresh_val = asReal(threshold);
        if (!isfinite(thresh_val) || thresh_val < 0.0 || thresh_val > 1.0)
            error("threshold must be NULL or a numeric value between 0 and 1");
    }

    int has_mp = (matched_peaks != R_NilValue);
    int mp_min = 0;
    if (has_mp) {
        if ((!isReal(matched_peaks) && !isInteger(matched_peaks)) || LENGTH(matched_peaks) != 1)
            error("matched_peaks must be NULL or a non-negative integer");
        double mp_d = asReal(matched_peaks);
        if (!isfinite(mp_d) || mp_d < 0.0 || mp_d > (double) INT_MAX)
            error("matched_peaks must be NULL or a non-negative integer");
        mp_min = (int) mp_d;
    }

    double total_bins[10] = {0};
    if (n < 2) {
        if (n == 1) {
            SEXP x0 = VECTOR_ELT(x_list, 0);
            int n0 = check_spectrum_matrix_sexp_indexed(x0, "x_list", 1);
            check_mz_sorted_finite(REAL(x0), n0, "x_list", 1);
        }
        SEXP rf = PROTECT(allocVector(INTSXP, 0));
        SEXP rt = PROTECT(allocVector(INTSXP, 0));
        SEXP rs = PROTECT(allocVector(REALSXP, 0));
        SEXP rm = PROTECT(allocVector(INTSXP, 0));
        SEXP out = build_all_pairs_list(rf, rt, rs, rm, total_bins);
        UNPROTECT(4);
        return out;
    }

    const double *x_pre_ptr = use_precursors ? REAL(xPrecursorMz) : NULL;

    /* Unpack and validate all n spectra upfront on the main thread. R_alloc
     * frees these automatically if element validation raises an R error. */
    const double **mz_arr  = (const double **) R_alloc((size_t) n, sizeof(double *));
    const double **int_arr = (const double **) R_alloc((size_t) n, sizeof(double *));
    int *len_arr    = (int *)    R_alloc((size_t) n, sizeof(int));
    double *sum_arr = (double *) R_alloc((size_t) n, sizeof(double));
    double *inv_arr = (double *) R_alloc((size_t) n, sizeof(double));
    size_t *off_arr = (size_t *) R_alloc((size_t) n, sizeof(size_t));
    double *pre_arr = (double *) R_alloc((size_t) n, sizeof(double));

    size_t total_peaks = 0;
    for (int i = 0; i < n; i++) {
        if ((i & 1023) == 0) R_CheckUserInterrupt();
        SEXP xi = VECTOR_ELT(x_list, i);
        int ni = check_spectrum_matrix_sexp_indexed(xi, "x_list", i + 1);
        len_arr[i] = ni;
        mz_arr[i] = REAL(xi);
        check_mz_sorted_finite(mz_arr[i], ni, "x_list", i + 1);
        int_arr[i] = mz_arr[i] + ni;
        off_arr[i] = total_peaks;
        total_peaks += (size_t) ni;
    }

    double *all_tol = NULL;
    double *all_scaled = NULL;
    int max_threads = 1;
    #ifdef _OPENMP
    max_threads = omp_get_max_threads();
    if (max_threads < 1) max_threads = 1;
    #endif
    GnpsEdgeBuf *t_bufs = NULL;
    double *t_bins = NULL;
    int *t_err = NULL;
    int *t_oom = NULL;
    const char *err_msg = NULL;

    if (total_peaks > 0) {
        all_tol = (double *) malloc(total_peaks * sizeof(double));
        all_scaled = (double *) malloc(total_peaks * sizeof(double));
        if (!all_tol || !all_scaled) {
            /* # nocov start: unreachable OOM guard */
            err_msg = "gnps_chain_dp_all_pairs failed: memory allocation failed";
            goto cleanup;
            /* # nocov end */
        }
    }

    const double eps_tol = sqrt(DBL_EPSILON);
    for (int i = 0; i < n; i++) {
        if ((i & 1023) == 0) R_CheckUserInterrupt();
        int ni = len_arr[i];
        const double *xm = mz_arr[i];
        const double *xi = int_arr[i];
        double s = 0.0;
        int bad_s = 0;
        for (int k = 0; k < ni; k++) {
            if (!isfinite(xi[k]) || xi[k] < 0.0) {
                bad_s = 1;
                break;
            }
            s += xi[k];
        }
        if (bad_s || !isfinite(s) || s <= 0.0) s = 0.0;
        sum_arr[i] = s;
        inv_arr[i] = (s > 0.0) ? (1.0 / sqrt(s)) : 0.0;
        pre_arr[i] = use_precursors ? x_pre_ptr[i] : NA_REAL;
        if (ni > 0 && s > 0.0) {
            size_t off = off_arr[i];
            double inv_s = inv_arr[i];
            double *td = all_tol + off;
            double *sd = all_scaled + off;
            for (int k = 0; k < ni; k++) {
                td[k] = tol + ppm_val * xm[k] * 1e-6 + eps_tol;
                sd[k] = sqrt(xi[k]) * inv_s;
            }
        }
    }

    t_bufs = (GnpsEdgeBuf *) calloc((size_t) max_threads, sizeof(GnpsEdgeBuf));
    t_bins = (double *) calloc((size_t) max_threads * 10u, sizeof(double));
    t_err = (int *) calloc((size_t) max_threads, sizeof(int));
    t_oom = (int *) calloc((size_t) max_threads, sizeof(int));
    if (!t_bufs || !t_bins || !t_err || !t_oom) {
        /* # nocov start: unreachable OOM guard */
        err_msg = "gnps_chain_dp_all_pairs failed: thread workspace allocation failed";
        goto cleanup;
        /* # nocov end */
    }

    #ifdef _OPENMP
    #pragma omp parallel if(n > 32)
    #endif
    {
        int tid = 0;
        #ifdef _OPENMP
        tid = omp_get_thread_num();
        #endif
        GnpsEdgeBuf *buf = &t_bufs[tid];
        double *lbins = t_bins + (size_t) tid * 10u;

        #ifdef _OPENMP
        #pragma omp for schedule(dynamic, 4)
        #endif
        for (int i = 0; i < n - 1; i++) {
            if (t_err[tid] || t_oom[tid]) continue;
            int ni = len_arr[i];
            double sx = sum_arr[i];
            double inv_sx = inv_arr[i];
            double x_pre = pre_arr[i];
            const double *xm = mz_arr[i];
            const double *xi = int_arr[i];
            const double *xt = (ni > 0 && sx > 0.0) ? (all_tol + off_arr[i]) : NULL;
            const double *xs = (ni > 0 && sx > 0.0) ? (all_scaled + off_arr[i]) : NULL;

            for (int j = i + 1; j < n; j++) {
                int nj = len_arr[j];
                double sy = sum_arr[j];
                const double *ys = (nj > 0 && sy > 0.0) ? (all_scaled + off_arr[j]) : NULL;
                GnpsCoreResult res;
                int rc = gnps_chain_dp_pair_prepared(
                    xm, xi, ni,
                    mz_arr[j], int_arr[j], nj,
                    x_pre, pre_arr[j],
                    tol, ppm_val,
                    sx, inv_sx, xt, xs,
                    sy, inv_arr[j], ys,
                    &res);
                if (rc != 0) {
                    /* # nocov start: unreachable OOM propagation guard */
                    t_err[tid] = 1;
                    break;
                    /* # nocov end */
                }
                double edge_s = res.score;
                int edge_m = res.matches;
                if (symmetric) {
                    const double *yt = (nj > 0 && sy > 0.0) ? (all_tol + off_arr[j]) : NULL;
                    GnpsCoreResult res_rev;
                    int rc_rev = gnps_chain_dp_pair_prepared(
                        mz_arr[j], int_arr[j], nj,
                        xm, xi, ni,
                        pre_arr[j], x_pre,
                        tol, ppm_val,
                        sy, inv_arr[j], yt, ys,
                        sx, inv_sx, xs,
                        &res_rev);
                    if (rc_rev != 0) {
                        /* # nocov start: unreachable OOM propagation guard */
                        t_err[tid] = 1;
                        break;
                        /* # nocov end */
                    }
                    edge_s = 0.5 * (res.score + res_rev.score);
                    edge_m = (res.matches < res_rev.matches) ? res.matches : res_rev.matches;
                }
                if (isfinite(edge_s)) {
                    int b = (int) (edge_s * 10.0);
                    if (b < 0) b = 0;
                    if (b > 9) b = 9;
                    lbins[b] += 1.0;
                }
                if ((!has_thresh || (isfinite(edge_s) && edge_s >= thresh_val)) &&
                    (!has_mp || edge_m >= mp_min)) {
                    if (buf->len == buf->cap) {
                        size_t new_cap = buf->cap ? (buf->cap * 2u) : 256u;
                        GnpsEdgeRec *np = (GnpsEdgeRec *) realloc(
                            buf->data, new_cap * sizeof(GnpsEdgeRec));
                        if (!np) {
                            /* # nocov start: unreachable OOM guard */
                            t_oom[tid] = 1;
                            break;
                            /* # nocov end */
                        }
                        buf->data = np;
                        buf->cap = new_cap;
                    }
                    buf->data[buf->len].f = i + 1;
                    buf->data[buf->len].t = j + 1;
                    buf->data[buf->len].m = edge_m;
                    buf->data[buf->len].s = edge_s;
                    buf->len++;
                }
            }
        }
    }

    int any_err = 0, any_oom = 0;
    size_t total_edges = 0;
    int nonempty_bufs = 0;
    for (int t = 0; t < max_threads; t++) {
        if (t_err[t]) any_err = 1;
        if (t_oom[t]) any_oom = 1;
        if (t_bufs[t].len > 0) {
            total_edges += t_bufs[t].len;
            nonempty_bufs++;
        }
        for (int b = 0; b < 10; b++) {
            total_bins[b] += t_bins[(size_t) t * 10u + (size_t) b];
        }
    }

    if (any_err || any_oom) {
        /* # nocov start: unreachable OOM/overflow cleanup path */
        err_msg = any_oom
            ? "gnps_chain_dp_all_pairs failed: edge buffer allocation failed"
            : "gnps_chain_dp_all_pairs failed";
        goto cleanup;
        /* # nocov end */
    }

    if (total_edges > (size_t) R_XLEN_T_MAX) {
        /* # nocov start: unreachable R_XLEN_T_MAX overflow guard */
        err_msg = "gnps_chain_dp_all_pairs failed: too many edges";
        goto cleanup;
        /* # nocov end */
    }

    free(all_tol);
    all_tol = NULL;
    free(all_scaled);
    all_scaled = NULL;
    free(t_bins);
    t_bins = NULL;
    free(t_err);
    t_err = NULL;
    free(t_oom);
    t_oom = NULL;

    AllPairsCopyCtx ctx;
    ctx.t_bufs = t_bufs;
    ctx.max_threads = max_threads;
    ctx.merged = NULL;
    ctx.total_edges = total_edges;
    ctx.nonempty_bufs = nonempty_bufs;
    memcpy(ctx.bins, total_bins, sizeof(total_bins));
    ctx.result = R_NilValue;
    /* Ownership transferred to ctx for R_ExecWithCleanup */
    t_bufs = NULL;
    return R_ExecWithCleanup(all_pairs_copy_body, &ctx, all_pairs_copy_cleanup, &ctx);

/* # nocov start: unreachable OOM/overflow cleanup path */
cleanup:
    free(all_tol);
    free(all_scaled);
    free_edge_bufs(t_bufs, max_threads);
    free(t_bins);
    free(t_err);
    free(t_oom);
    error("%s", err_msg);
/* # nocov end */
}

/**
 * @brief R entry point: score two already peak-aligned spectra
 *        (backward-compatible path).
 * @param x, y  nx2 numeric matrices from an outer join - row `i` in each
 *              represents a candidate matched pair (NA on one side if
 *              unmatched).
 * @return Numeric vector of length 4: c(score, matches, score, score) -
 *         forward and reverse normalization are identical for pre-aligned
 *         input.
 */
SEXP C_gnps(SEXP x, SEXP y) {
    int n = check_spectrum_matrix_sexp(x, "x");
    int ny = check_spectrum_matrix_sexp(y, "y");
    if (n != ny) error("number of rows");
    const double *xmz = REAL(x), *xin = xmz + n;
    const double *ymz = REAL(y), *yin = ymz + n;

    GnpsCoreResult out;
    int rc = gnps_aligned_core_api(xmz, xin, ymz, yin, n, &out);
    if (rc != 0) error("gnps_aligned_core_api failed");
    return make_result(out.score, out.matches, out.score_forward, out.score_reverse);
}

/**
 * @brief R entry point: peak matching only, no scoring (backward-
 *        compatible path).
 * @param x, y             Numeric vectors of m/z values.
 * @param xPrecursorMz     Scalar, query precursor m/z.
 * @param yPrecursorMz     Scalar, library precursor m/z.
 * @param tolerance        Scalar, absolute tolerance in Da.
 * @param ppm              Scalar, relative tolerance in ppm.
 * @return A list with elements `x` and `y`: parallel 1-based integer
 *         index vectors forming the outer join (NA on the missing side).
 */
static SEXP join_gnps_copy_body(void *data) {
    GnpsJoinResult *joined = (GnpsJoinResult *) data;
    SEXP rx = PROTECT(allocVector(INTSXP, joined->n_rows));
    SEXP ry = PROTECT(allocVector(INTSXP, joined->n_rows));
    int *ox = INTEGER(rx), *oy = INTEGER(ry);
    for (int i = 0; i < joined->n_rows; i++) {
        ox[i] = (joined->x_idx[i] >= 0) ? (joined->x_idx[i] + 1) : NA_INTEGER;
        oy[i] = (joined->y_idx[i] >= 0) ? (joined->y_idx[i] + 1) : NA_INTEGER;
    }

    SEXP result = PROTECT(allocVector(VECSXP, 2));
    SET_VECTOR_ELT(result, 0, rx);
    SET_VECTOR_ELT(result, 1, ry);
    SEXP names = PROTECT(allocVector(STRSXP, 2));
    SET_STRING_ELT(names, 0, mkChar("x"));
    SET_STRING_ELT(names, 1, mkChar("y"));
    setAttrib(result, R_NamesSymbol, names);
    UNPROTECT(4);
    return result;
}

static void join_gnps_copy_cleanup(void *data) {
    GnpsJoinResult *joined = (GnpsJoinResult *) data;
    gnps_free_ptr(joined->x_idx);
    gnps_free_ptr(joined->y_idx);
    joined->x_idx = NULL;
    joined->y_idx = NULL;
}

SEXP C_join_gnps(SEXP x, SEXP y,
                 SEXP xPrecursorMz, SEXP yPrecursorMz,
                 SEXP tolerance, SEXP ppm) {
    if (!isReal(x) || !isReal(y)) error("x and y must be numeric vectors");
    const double *xp = REAL(x), *yp = REAL(y);
    const double x_pre = asReal(xPrecursorMz), y_pre = asReal(yPrecursorMz);
    const double tol = asReal(tolerance), ppm_val = asReal(ppm);
    const R_xlen_t xlen = xlength(x), ylen = xlength(y);
    if (xlen > INT_MAX || ylen > INT_MAX) error("spectrum too long");
    const int nx = (int) xlen, ny = (int) ylen;

    GnpsJoinResult joined;
    int rc = gnps_join_core_api(xp, nx, yp, ny, x_pre, y_pre, tol, ppm_val, &joined);
    if (rc != 0) error("gnps_join_core_api failed");

    return R_ExecWithCleanup(join_gnps_copy_body, &joined, join_gnps_copy_cleanup, &joined);
}
#endif
