/**
 * @file gnps_portable.h
 * @brief Standalone C ABI for GNPS modified cosine similarity and join kernels.
 *
 * Exposes R-independent functions that can be compiled into a standalone shared
 * library (e.g., via `cc -shared -fPIC -O2 src/gnps.c`) and called from C, C++,
 * or Python `ctypes` without linking against R.
 */

#ifndef GNPS_PORTABLE_H
#define GNPS_PORTABLE_H

#ifdef __cplusplus
extern "C" {
#endif

/** @brief Similarity score and match statistics for one spectrum pair. */
typedef struct {
  double score;
  int matches;
  double score_forward;
  double score_reverse;
} GnpsCoreResult;

/** @brief Outer-join peak index arrays returned by gnps_join_core_api(). */
typedef struct {
  int *x_idx;
  int *y_idx;
  int n_rows;
} GnpsJoinResult;

/**
 * Portable GNPS chain-DP API for a single query/library pair.
 * Input spectra must be finite, non-negative in intensity, sorted ascending
 * by m/z, and well-separated within tolerance.
 * Returns 0 on success, non-zero on invalid inputs or allocation failure.
 */
int gnps_chain_dp_core_api(
    const double *x_mz, const double *x_int, int nx,
    const double *y_mz, const double *y_int, int ny,
    double x_pre, double y_pre,
    double tol, double ppm_val,
    GnpsCoreResult *out);

/**
 * Portable GNPS chain-DP batch API for one query against `n_lib` library
 * spectra. Thread-safe via thread-local scratch buffers; uses OpenMP when
 * compiled with `_OPENMP` and `n_lib >= 256`.
 * Returns 0 on success, non-zero if any pair or top-level argument is invalid.
 */
int gnps_chain_dp_batch_core_api(
    const double *x_mz, const double *x_int, int nx, double x_pre,
    const double **y_mz_arr, const double **y_int_arr, const int *ny_arr,
    const double *y_pre_arr, int n_lib,
    double tol, double ppm_val,
    GnpsCoreResult *out);

/**
 * Portable pre-aligned GNPS scoring API.
 * `x_mz`/`y_mz` may contain NaN to indicate missing side for a row.
 * Returns 0 on success, non-zero on invalid inputs.
 */
int gnps_aligned_core_api(
    const double *x_mz, const double *x_int,
    const double *y_mz, const double *y_int,
    int n,
    GnpsCoreResult *out);

/**
 * Portable join API matching MsCoreUtils::join_gnps semantics.
 * Indices in result are 0-based, unmatched side uses -1.
 * Output arrays are heap-allocated by this library and must be released
 * with gnps_free_ptr().
 * Returns 0 on success, non-zero on invalid inputs/allocation failures.
 */
int gnps_join_core_api(
    const double *x, int nx,
    const double *y, int ny,
    double x_pre, double y_pre,
    double tol, double ppm_val,
    GnpsJoinResult *out);

/** Releases buffers returned by gnps_join_core_api(). */
void gnps_free_ptr(void *ptr);

#ifdef __cplusplus
}
#endif

#endif
