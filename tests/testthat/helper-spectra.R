# Shared helper for spectral annotation tests ----

# Helper to create minimal mgf with adjustable precursor masses & polarity
write_minimal_mgf <- function(path, precursors, charge = "1+", ids = TRUE) {
  lines <- lapply(seq_along(precursors), function(i) {
    mz <- precursors[[i]]
    format_mgf_block(
      pepmass = mz,
      peaks = c(
        paste0(round(mz * 0.5), " 100"),
        paste0(round(mz * 0.75), " 200"),
        paste0(round(mz), " 300")
      ),
      title = paste0("Spectrum_", i),
      charge = charge,
      mslevel = "2",
      extra_headers = c(
        if (ids) paste0("FEATURE_ID=", i),
        paste0("NAME=Name_", i),
        "INCHIKEY=AAAAAAAAAAAAAA-BBBBBBBBBB-C",
        "SMILES=CCC"
      ),
      trailing_blank = TRUE
    )
  })
  write_test_mgf(lines, path)
}
