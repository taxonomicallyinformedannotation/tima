# Shared fixture helpers for write_mztab tests ----

# ── Helpers ───────────────────────────────────────────────────────────────────

.make_mztab_test_dir <- function(.local_envir = parent.frame()) {
  normalizePath(
    withr::local_tempdir(.local_envir = .local_envir),
    winslash = "/",
    mustWork = TRUE
  )
}

# Build a minimal TIMA results data frame and write it to a temp TSV.
.make_tima_results <- function(
  tmpdir,
  n_features = 3L,
  n_candidates = 2L
) {
  rows <- vector("list", n_features * n_candidates)
  k <- 0L
  for (f in seq_len(n_features)) {
    for (c in seq_len(n_candidates)) {
      k <- k + 1L
      ik <- paste0(
        "ABCDEFGHIJKLMN",
        sprintf("%02d", (f - 1L) * n_candidates + c)
      )
      rows[[k]] <- data.frame(
        feature_id = as.character(f),
        feature_mz = as.character(200.0 + f * 1.1 + c * 0.01),
        feature_rt = as.character(1.5 + f * 0.3),
        candidate_structure_name = paste0("Compound_F", f, "C", c),
        candidate_structure_inchikey_connectivity_layer = ik,
        candidate_structure_smiles_no_stereo = paste0("CC", c, "C(=O)O"),
        candidate_structure_molecular_formula = paste0(
          "C",
          4 + c,
          "H",
          6 + c,
          "O2"
        ),
        candidate_structure_exact_mass = as.character(88.0 + c * 14.0),
        candidate_adduct = ifelse(c == 1L, "[M+H]+", "[M+Na]+"),
        candidate_library = ifelse(c == 1L, "spectral", "TIMA MS1"),
        score_final = as.character(round(0.8 - c * 0.15, 4)),
        score_biological = as.character(round(0.6 - c * 0.1, 4)),
        score_chemical = as.character(round(0.5 - c * 0.05, 4)),
        rank_final = as.character(c),
        stringsAsFactors = FALSE
      )
    }
  }
  df <- do.call(rbind, rows)
  path <- file.path(tmpdir, "annotations.tsv")
  write.table(df, path, sep = "\t", row.names = FALSE, quote = FALSE)
  path
}
