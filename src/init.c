#include "tima.h"

/* Registration table */
static const R_CallMethodDef callMethods[] = {
    {"C_join_gnps", (DL_FUNC) (void (*)(void)) & C_join_gnps, 6},
    {"C_gnps", (DL_FUNC) (void (*)(void)) & C_gnps, 2},
    {"C_gnps_chain_dp", (DL_FUNC) (void (*)(void)) & C_gnps_chain_dp, 6},
    {"C_gnps_chain_dp_batch", (DL_FUNC) (void (*)(void)) & C_gnps_chain_dp_batch, 6},
    {"C_gnps_chain_dp_batch_indexed", (DL_FUNC) (void (*)(void)) & C_gnps_chain_dp_batch_indexed, 7},
    {"C_gnps_chain_dp_all_pairs", (DL_FUNC) (void (*)(void)) & C_gnps_chain_dp_all_pairs, 6},
    {"C_hungarian_max_weight", (DL_FUNC) (void (*)(void)) & C_hungarian_max_weight, 1},
    {"C_sparse_bipartite_max_weight", (DL_FUNC) (void (*)(void)) & C_sparse_bipartite_max_weight, 6},
    {"C_parse_mgf_peaks", (DL_FUNC) (void (*)(void)) & C_parse_mgf_peaks, 3},
    {NULL, NULL, 0}
};

/* Package initialization */
void R_init_tima(DllInfo *dll) {
    R_registerRoutines(dll, NULL, callMethods, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}

/* # nocov start: DLL unload teardown hook (cannot unload instrumented .so mid-test; teardown exercised in subprocess test) */
/* Package teardown: release thread-local GNPS scratch buffers */
void R_unload_tima(DllInfo *dll) {
    (void) dll;
    gnps_release_scratch();
}
/* # nocov end */
