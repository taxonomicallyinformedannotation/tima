#' @title Prepare libraries of structure organism pairs BiGG
#'
#' @description This function prepares BiGG (Biochemical, Genetic and
#'     Genomic) structure-organism pairs by querying BiGG models and PubChem
#'     for metabolite information, extracting chemical structures, and
#'     formatting for TIMA annotation workflows.
#'
#'     **Biota organism**: This function creates a special "Biota" organism
#'     for metabolites present in all models (shared core metabolism). These
#'     structures represent universal biochemical pathways found across all
#'     life forms and are always assigned maximum biological score during
#'     annotation, regardless of sample taxonomy. The Biota organism has
#'     organism_taxonomy_01domain = "Biota" and ottid = 0.
#'
#' @include columns_utils.R
#' @include export_params.R
#' @include get_params.R
#' @include round_reals.R
#' @include select_sop_columns.R
#' @include logs_utils.R
#' @include process_smiles.R
#' @include export_output.R
#'
#' @param bigg_doi [character] DOI for BiGG database reference
#' @param bigg_models [list] Named list of BiGG models with organism names as
#'     keys
#'     and named character vectors containing "model_id" and "doi" as values
#' @param bigg_url [character] Base URL for BiGG models API
#' @param output [character] Path for prepared BiGG library
#'     output
#'
#' @return Character string path to prepared BiGG structure-organism pairs
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_libraries_sop_bigg()
#' unlink("data", recursive = TRUE)
#' }
prepare_libraries_sop_bigg <- function(
  bigg_doi = "10.1093/nar/gkv1049",
  bigg_models = list(
    "Escherichia coli" = c(
      "model_id" = "iML1515",
      "doi" = "10.1038/nbt.3956"
    ),
    "Saccharomyces cerevisiae" = c(
      "model_id" = "iMM904",
      "doi" = "10.1186/1752-0509-3-37"
    ),
    "Homo sapiens" = c(
      "model_id" = "Recon3D",
      "doi" = "10.1038/nbt.4072"
    )
  ),
  bigg_url = "https://bigg.ucsd.edu/static/models/",
  output = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_libraries_sop_bigg",
    paths = list(
      output = c("files", "libraries", "sop", "prepared", "bigg")
    )
  )
  .assert_single_char(output, "output")
  export_params(parameters = step_params, step = "prepare_libraries_sop_bigg")
  log_info("Preparing BiGG structure-organism pairs")

  if (file.exists(output) && file.size(output) >= 100000) {
    return(output)
  }

  log_debug("Processing BiGG from online resources")
  bigg_prepared <- tryCatch(
    expr = {
      metabolites <- .fetch_bigg_metabolites(
        bigg_models = bigg_models,
        bigg_url = bigg_url
      )
      df <- .query_bigg_pubchem_batches(unique(metabolites$inchikey))
      map_2 <- df |>
        process_smiles("SMILES") |>
        tidytable::inner_join(
          df |> tidytable::distinct(InChIKey, SMILES)
        ) |>
        tidytable::distinct(InChIKey, structure_inchikey)

      df_2 <- .query_bigg_pubchem_batches(unique(map_2$structure_inchikey))
      metabolites_cleaned <- metabolites |>
        tidytable::distinct(organism_name, inchikey) |>
        tidytable::inner_join(df, by = c("inchikey" = "InChIKey")) |>
        tidytable::inner_join(map_2, by = c("inchikey" = "InChIKey")) |>
        tidytable::select(organism_name, structure_inchikey) |>
        tidytable::distinct() |>
        tidytable::inner_join(
          df_2,
          by = c("structure_inchikey" = "InChIKey")
        ) |>
        tidytable::mutate(length = stri_length(Title)) |>
        tidytable::arrange(length) |>
        tidytable::distinct(
          organism_name,
          structure_inchikey,
          .keep_all = TRUE
        ) |>
        tidytable::select(-length)

      metabolites_processed <- metabolites_cleaned |>
        process_smiles("SMILES")
      org_info <- .build_bigg_organism_tables(
        bigg_models = bigg_models,
        bigg_doi = bigg_doi
      )
      .format_bigg_sop_tables(
        metabolites_processed = metabolites_processed,
        metabolites_cleaned = metabolites_cleaned,
        organism_tables = org_info$organism_tables,
        biota = org_info$biota,
        n_models = length(bigg_models)
      )
    },
    error = function(e) {
      log_error(
        "Something went wrong with BiGG processing: %s",
        conditionMessage(e)
      )
      fake_sop_columns()
    }
  )

  export_output(x = bigg_prepared, file = output)
  output
}

#' @noRd
.fetch_bigg_metabolites <- function(bigg_models, bigg_url) {
  models <- lapply(bigg_models, function(model_id) {
    jsonlite::fromJSON(
      txt = paste0(bigg_url, model_id["model_id"], ".json"),
      flatten = TRUE
    )
  })
  lapply(models, function(model) {
    model$metabolites |>
      tidytable::select("name", "inchikey" = "annotation.inchi_key") |>
      tidytable::mutate(
        tidytable::across(tidyselect::everything(), as.character)
      ) |>
      tidytable::filter(inchikey != "NULL") |>
      tidytable::distinct()
  }) |>
    tidytable::bind_rows(.id = "organism_name") |>
    tidytable::arrange(name) |>
    tidytable::distinct(organism_name, inchikey, .keep_all = TRUE)
}

#' @noRd
.query_bigg_pubchem_batches <- function(inchikeys, batch_size = 130L) {
  batches <- split(
    inchikeys,
    ceiling(seq_along(inchikeys) / batch_size)
  )
  lapply(batches, function(batch) {
    url <- paste0(
      "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/inchikey/",
      paste(batch, collapse = ","),
      "/property/inchikey,connectivitysmiles,smiles,molecularformula,title/json"
    )
    resp <- httr2::request(url) |>
      httr2::req_timeout(60) |>
      httr2::req_retry(max_tries = 5L) |>
      httr2::req_error(is_error = function(x) FALSE) |>
      httr2::req_perform()
    txt <- httr2::resp_body_string(resp)
    if (grepl("NotFound", txt)) {
      return(data.frame(InChIKey = batch, SMILES = NA_character_))
    }
    properties <- jsonlite::fromJSON(txt)$PropertyTable$Properties
    if (is.null(properties)) {
      stop("PubChem did not answer a batch of BiGG metabolites: ", txt)
    }
    properties
  }) |>
    tidytable::bind_rows()
}

#' @noRd
.build_bigg_organism_tables <- function(bigg_models, bigg_doi) {
  taxonomy_templates <- list(
    "Escherichia coli" = list(
      ottid = 474506L,
      domain = "Bacteria",
      kingdom = NA_character_,
      phylum = "Proteobacteria",
      class = "Gammaproteobacteria",
      order = "Enterobacteriales",
      family = "Enterobacteriaceae",
      tribe = NA_character_,
      genus = "Escherichia",
      species = "Escherichia coli",
      varietas = NA_character_
    ),
    "Homo sapiens" = list(
      ottid = 770315L,
      domain = "Eukaryota",
      kingdom = "Metazoa",
      phylum = "Chordata",
      class = "Mammalia",
      order = "Primates",
      family = "Hominidae",
      tribe = NA_character_,
      genus = "Homo",
      species = "Homo sapiens",
      varietas = NA_character_
    ),
    "Saccharomyces cerevisiae" = list(
      ottid = 356221L,
      domain = "Eukaryota",
      kingdom = "Fungi",
      phylum = "Ascomycota",
      class = "Saccharomycetes",
      order = "Saccharomycetales",
      family = "Saccharomycetaceae",
      tribe = NA_character_,
      genus = "Saccharomyces",
      species = "Saccharomyces cerevisiae",
      varietas = NA_character_
    )
  )

  create_organism_table <- function(organism_name, taxonomy_template, doi) {
    tidytable::tidytable(
      organism_name = organism_name,
      organism_taxonomy_ottid = taxonomy_template$ottid,
      organism_taxonomy_01domain = taxonomy_template$domain,
      organism_taxonomy_02kingdom = taxonomy_template$kingdom,
      organism_taxonomy_03phylum = taxonomy_template$phylum,
      organism_taxonomy_04class = taxonomy_template$class,
      organism_taxonomy_05order = taxonomy_template$order,
      organism_taxonomy_06family = taxonomy_template$family,
      organism_taxonomy_07tribe = taxonomy_template$tribe,
      organism_taxonomy_08genus = taxonomy_template$genus,
      organism_taxonomy_09species = taxonomy_template$species,
      organism_taxonomy_10varietas = taxonomy_template$varietas,
      reference_doi = doi
    )
  }

  organism_tables <- Filter(
    Negate(is.null),
    stats::setNames(
      lapply(names(bigg_models), function(org_name) {
        doi <- bigg_models[[org_name]]["doi"]
        taxonomy <- taxonomy_templates[[org_name]]
        if (is.null(taxonomy) || is.null(doi) || is.na(doi)) {
          return(NULL)
        }
        create_organism_table(org_name, taxonomy, doi)
      }),
      names(bigg_models)
    )
  )

  biota <- tidytable::tidytable(
    organism_name = "Biota",
    organism_taxonomy_ottid = 0L,
    organism_taxonomy_01domain = "Biota",
    organism_taxonomy_02kingdom = NA_character_,
    organism_taxonomy_03phylum = NA_character_,
    organism_taxonomy_04class = NA_character_,
    organism_taxonomy_05order = NA_character_,
    organism_taxonomy_06family = NA_character_,
    organism_taxonomy_07tribe = NA_character_,
    organism_taxonomy_08genus = NA_character_,
    organism_taxonomy_09species = NA_character_,
    organism_taxonomy_10varietas = NA_character_,
    reference_doi = bigg_doi
  )

  list(organism_tables = organism_tables, biota = biota)
}

#' @noRd
.format_bigg_sop_tables <- function(
  metabolites_processed,
  metabolites_cleaned,
  organism_tables,
  biota,
  n_models
) {
  metabolites_prefinal <- metabolites_processed |>
    tidytable::inner_join(metabolites_cleaned) |>
    tidytable::select(-SMILES) |>
    tidytable::distinct() |>
    tidytable::rename(
      structure_name = Title,
      structure_smiles_2D = structure_smiles_no_stereo
    ) |>
    tidytable::mutate(
      structure_inchikey_2D = NA_character_,
      structure_taxonomy_npclassifier_01pathway = NA_character_,
      structure_taxonomy_npclassifier_02superclass = NA_character_,
      structure_taxonomy_npclassifier_03class = NA_character_,
      structure_taxonomy_classyfire_chemontid = NA_character_,
      structure_taxonomy_classyfire_01kingdom = NA_character_,
      structure_taxonomy_classyfire_02superclass = NA_character_,
      structure_taxonomy_classyfire_03class = NA_character_,
      structure_taxonomy_classyfire_04directparent = NA_character_
    )

  metabolites_by_organism <- lapply(organism_tables, function(org_table) {
    metabolites_prefinal |>
      tidytable::inner_join(org_table) |>
      select_sop_columns() |>
      round_reals() |>
      tidytable::distinct()
  }) |>
    tidytable::bind_rows()

  metabolites_biota <- metabolites_prefinal |>
    tidytable::group_by(structure_inchikey) |>
    tidytable::add_count() |>
    tidytable::filter(n == n_models) |>
    tidytable::select(-n) |>
    tidytable::mutate(organism_name = "Biota") |>
    tidytable::distinct() |>
    tidytable::inner_join(biota) |>
    select_sop_columns() |>
    round_reals() |>
    tidytable::distinct()

  metabolites_by_organism |>
    tidytable::bind_rows(metabolites_biota) |>
    tidytable::arrange(structure_name)
}
