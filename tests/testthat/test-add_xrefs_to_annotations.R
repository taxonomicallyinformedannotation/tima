# Test Suite: .add_xrefs_to_df ----

library(testthat)

test_that(".add_xrefs_to_df adds xref columns, joins on 14-char InChIKey, deduplicates IDs, and filters empty DBs", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4"),
    candidate_structure_inchikey_connectivity_layer = c(
      "ABCDEFGHIJKLMN-1",
      "OPQRSTUVWXYZAB-1",
      "ZZZZZZZZZZZZZZ-1",
      NA_character_
    ),
    candidate_structure_name = c("Comp1", "Comp2", "Comp3", "Comp4"),
    score_final = c(0.9, 0.8, 0.7, 0.6)
  )

  xrefs <- tidytable::tidytable(
    inchikey = c(
      "ABCDEFGHIJKLMN-UHFFFAOYSA-N",
      "ABCDEFGHIJKLMN-SECONDSTEREO",
      "ABCDEFGHIJKLMN-THIRDSTEREO",
      "OPQRSTUVWXYZAB-UHFFFAOYSA-N",
      "QQQQQQQQQQQQQQ-UHFFFAOYSA-N"
    ),
    prefix = c("chebi", "chebi", "chebi", "wikidata", "unused_db"),
    id = c("100", "100", "200", "Q999", "U1")
  )

  result <- .add_xrefs_to_df(df, xrefs)

  expect_true(all(
    c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer",
      "candidate_structure_name",
      "score_final"
    ) %in%
      names(result)
  ))
  expect_identical(result$candidate_structure_name, df$candidate_structure_name)
  expect_equal(result$score_final, df$score_final)

  expect_true("candidate_structure_id_chebi" %in% names(result))
  expect_true("candidate_structure_id_wikidata" %in% names(result))
  expect_false("candidate_structure_id_unused_db" %in% names(result))

  expect_identical(
    result$candidate_structure_id_chebi,
    c("100 $ 200", "", NA_character_, NA_character_)
  )
  expect_identical(
    result$candidate_structure_id_wikidata,
    c("", "Q999", NA_character_, NA_character_)
  )
})

test_that(".add_xrefs_to_df returns input unchanged when inchikey column is absent", {
  df <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_name = "Comp1"
  )
  xrefs <- tidytable::tidytable(
    inchikey = "ABCDEFGHIJKLMN",
    prefix = "chebi",
    id = "10"
  )
  expect_identical(.add_xrefs_to_df(df, xrefs), df)
})

test_that(".add_xrefs_to_df handles empty df, all-NA inchikeys, mixed counts, all-NA ids, and disjoint keys", {
  xrefs_edge <- tidytable::tidytable(
    inchikey = c(
      "ABCDEFGHIJKLMN-1",
      "ABCDEFGHIJKLMN-2",
      "OPQRSTUVWXYZAB-1"
    ),
    prefix = c("chebi", "chebi", "chebi"),
    id = c("10", "20", "30")
  )
  expect_identical(
    nrow(.add_xrefs_to_df(tidytable::tidytable(), xrefs_edge)),
    0L
  )
  df_na_ik <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = NA_character_
  )
  expect_identical(.add_xrefs_to_df(df_na_ik, xrefs_edge), df_na_ik)

  df_mixed <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "ABCDEFGHIJKLMN",
      "OPQRSTUVWXYZAB"
    )
  )
  res_mixed <- .add_xrefs_to_df(df_mixed, xrefs_edge)
  expect_identical(
    res_mixed$candidate_structure_id_chebi,
    c("10 $ 20", "30")
  )

  xrefs_na_id <- tidytable::tidytable(
    inchikey = "ABCDEFGHIJKLMN",
    prefix = "chebi",
    id = NA_character_
  )
  expect_identical(.add_xrefs_to_df(df_mixed, xrefs_na_id), df_mixed)

  xrefs_disjoint <- tidytable::tidytable(
    inchikey = "ZZZZZZZZZZZZZZ-UHFFFAOYSA-N",
    prefix = "chebi",
    id = "999"
  )
  expect_identical(.add_xrefs_to_df(df_mixed, xrefs_disjoint), df_mixed)
})
