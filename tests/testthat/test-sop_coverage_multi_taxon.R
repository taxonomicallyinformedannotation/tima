test_that(".split_pipe_taxa splits both pipe- and dollar-joined taxa strings", {
  expect_identical(
    .split_pipe_taxa("Mus musculus | Enterococcus faecalis"),
    c("Mus musculus", "Enterococcus faecalis")
  )
  expect_identical(
    .split_pipe_taxa(
      "Mus musculus $ Enterococcus faecalis $ Akkermansia muciniphila"
    ),
    c("Mus musculus", "Enterococcus faecalis", "Akkermansia muciniphila")
  )
  expect_identical(
    .split_pipe_taxa("Homo sapiens | ND $ "),
    "Homo sapiens"
  )
})

test_that(".log_weight_bio_sop_coverage reports counts for dollar-joined taxa", {
  ann <- data.frame(
    sample_organism_09_species = paste(
      "Mus musculus",
      "Enterococcus faecalis",
      "Akkermansia muciniphila",
      sep = " $ "
    ),
    sample_organism_08_genus = paste(
      "Mus",
      "Enterococcus",
      "Akkermansia",
      sep = " $ "
    ),
    stringsAsFactors = FALSE
  )
  sop <- data.frame(
    organism_taxonomy_09species = c(
      "Mus musculus",
      "Mus musculus",
      "Enterococcus faecalis"
    ),
    organism_taxonomy_08genus = c(
      "Mus",
      "Mus",
      "Enterococcus"
    ),
    stringsAsFactors = FALSE
  )
  cov <- suppressMessages(.log_weight_bio_sop_coverage(ann, sop))
  expect_equal(nrow(cov), 3L)
  expect_equal(
    cov$species_sop_pairs[cov$species == "Mus musculus"],
    2L
  )
  expect_equal(
    cov$species_sop_pairs[cov$species == "Enterococcus faecalis"],
    1L
  )
  expect_equal(
    cov$species_sop_pairs[cov$species == "Akkermansia muciniphila"],
    0L
  )
  expect_equal(
    cov$genus_sop_pairs[cov$species == "Mus musculus"],
    2L
  )
})
