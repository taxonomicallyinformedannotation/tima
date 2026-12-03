# Shared fixture helpers for clean_chemo tests ----

#' Create the test fixture for clean_chemo tests
#' @keywords internal
make_clean_chemo_fixture <- function(
  n_features = 5,
  n_candidates = 10,
  with_ms2 = TRUE,
  with_taxonomy = TRUE,
  seed = 123
) {
  set.seed(seed)

  feature_ids <- sprintf("F%03d", seq_len(n_features))

  # Generate annotations
  annot_table_wei_chemo <- tidytable::tidytable(
    feature_id = rep(feature_ids, each = n_candidates),
    candidate_structure_inchikey_connectivity_layer = paste0(
      "AAAAA",
      sprintf("%09d", seq_len(n_features * n_candidates))
    ),
    candidate_structure_name = paste0(
      "Compound_",
      seq_len(n_features * n_candidates)
    ),
    candidate_structure_smiles_no_stereo = paste0(
      "SMILES_",
      seq_len(n_features * n_candidates)
    ),
    candidate_library = paste0(
      "Library_",
      seq_len(n_features * n_candidates)
    ),
    score_weighted_chemo = runif(n_features * n_candidates, 0, 1),
    score_biological = runif(n_features * n_candidates, 0, 1),
    score_chemical = runif(n_features * n_candidates, 0, 1),
    candidate_adduct = paste0(
      "Adduct_",
      seq_len(n_features * n_candidates)
    ),
    candidate_score_pseudo_initial = runif(n_features * n_candidates, 0, 1),
    candidate_structure_organism_occurrence_closest = paste0(
      "Taxon ",
      seq_len(n_features * n_candidates)
    ),
    candidate_score_similarity = if (with_ms2) {
      c(runif(n_features * (n_candidates - 2), 0, 1), rep(NA, n_features * 2))
    } else {
      rep(NA, n_features * n_candidates)
    },
    candidate_structure_error_mz = rep(NA_real_, n_features * n_candidates),
    candidate_structure_error_rt = rep(NA_real_, n_features * n_candidates),
    candidate_score_sirius_csi = rep(NA_real_, n_features * n_candidates),
    candidate_structure_tax_cla_04dirpar = rep(
      "Par_",
      n_features * n_candidates
    ),
    candidate_structure_tax_cla_03cla = rep(
      "Cla_",
      n_features * n_candidates
    ),
    candidate_structure_tax_cla_02sup = rep(
      "Sup_",
      n_features * n_candidates
    ),
    candidate_structure_tax_cla_01kin = rep(
      "Kin_",
      n_features * n_candidates
    ),
    candidate_structure_tax_npc_03cla = rep(
      "Cla_",
      n_features * n_candidates
    ),
    candidate_structure_tax_npc_02sup = rep(
      "Sup_",
      n_features * n_candidates
    ),
    candidate_structure_tax_npc_01pat = rep(
      "Pat_",
      n_features * n_candidates
    )
  )

  # Add taxonomy columns if requested
  if (with_taxonomy) {
    annot_table_wei_chemo <- annot_table_wei_chemo |>
      tidytable::mutate(
        feature_pred_tax_cla_01kin_val = sample(
          c("Organic compounds", "Lipids", NA, NA),
          n(),
          replace = TRUE
        ),
        feature_pred_tax_cla_01kin_score = runif(n(), 0, 1),
        feature_pred_tax_cla_02sup_val = sample(
          c("Flavonoids", "Alkaloids", NA, NA),
          n(),
          replace = TRUE
        ),
        feature_pred_tax_cla_02sup_score = runif(n(), 0, 1),
        feature_pred_tax_cla_03cla_val = sample(
          c("Class1", "Class2", NA, NA),
          n(),
          replace = TRUE
        ),
        feature_pred_tax_cla_03cla_score = runif(n(), 0, 1),
        feature_pred_tax_cla_04dirpar_val = sample(
          c("Parent1", "Parent2", NA, NA),
          n(),
          replace = TRUE
        ),
        feature_pred_tax_cla_04dirpar_score = runif(n(), 0, 1),
        feature_pred_tax_npc_01pat_val = sample(
          c("Pathway1", "Pathway2", NA, NA),
          n(),
          replace = TRUE
        ),
        feature_pred_tax_npc_01pat_score = runif(n(), 0, 1),
        feature_pred_tax_npc_02sup_val = sample(
          c("NPCSuper1", "NPCSuper2", NA, NA),
          n(),
          replace = TRUE
        ),
        feature_pred_tax_npc_02sup_score = runif(n(), 0, 1),
        feature_pred_tax_npc_03cla_val = sample(
          c("NPCClass1", "NPCClass2", NA, NA),
          n(),
          replace = TRUE
        ),
        feature_pred_tax_npc_03cla_score = runif(n(), 0, 1)
      )
  }

  # Features table
  features_table <- tidytable::tidytable(
    feature_id = feature_ids,
    rt = runif(n_features, 1, 30),
    mz = runif(n_features, 100, 1000),
    feature_spectrum_entropy = runif(n_features, 0, 1),
    feature_spectrum_peaks = sample(10:200, n_features, replace = TRUE)
  )

  # Components table
  components_table <- tidytable::tidytable(
    feature_id = feature_ids,
    component_id = sample(1:3, n_features, replace = TRUE)
  )

  # Structure-organism pairs
  unique_inchikeys <- unique(
    annot_table_wei_chemo$candidate_structure_inchikey_connectivity_layer
  )
  structure_organism_pairs_table <- tidytable::tidytable(
    structure_inchikey_connectivity_layer = rep(unique_inchikeys, each = 2),
    reference_doi = paste0(
      "10.1000/ref",
      seq_along(rep(unique_inchikeys, each = 2))
    ),
    organism_name = paste0(
      "Organism_",
      seq_along(rep(unique_inchikeys, each = 2))
    ),
    organism_taxonomy_ottid = sample(
      c(123, 456),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_01domain = sample(
      c("Eukaryota", "Bacteria"),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_02kingdom = sample(
      c("Plantae", "Fungi"),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_03phylum = sample(
      paste0("Phylum_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_04class = sample(
      paste0("Class_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_05order = sample(
      paste0("Order_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_06family = sample(
      paste0("Family_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_07tribe = sample(
      paste0("Tribe_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_08genus = sample(
      paste0("Genus_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_09species = sample(
      paste0("Species_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    ),
    organism_taxonomy_10varietas = sample(
      paste0("Varietas_", 1:5),
      length(unique_inchikeys) * 2,
      replace = TRUE
    )
  )

  list(
    annot_table_wei_chemo = annot_table_wei_chemo,
    features_table = features_table,
    components_table = components_table,
    structure_organism_pairs_table = structure_organism_pairs_table
  )
}
