# Helper constructors and runtime builders for library targets

.lib_spe_download_targets <- function() {
  spe_download_specs <- list(
    list("is", "nor", "nor"),
    list("is", "wik", "isdb"),
    list("exp", "env", "enveda"),
    list("exp", "gnp", "gnps"),
    list("exp", "mb", "massbank"),
    list("exp", "mer", "merlin"),
    list("exp", "mul", "multims2")
  )
  lapply(spe_download_specs, function(s) {
    grp <- s[[1L]]
    abbr <- s[[2L]]
    key <- s[[3L]]
    prefix <- sprintf("lib_spe_%s_%s_pre", grp, abbr)
    c(
      lapply(c("pos", "neg"), function(pol) {
        targets::tar_target_raw(
          name = paste0(prefix, "_", pol),
          command = substitute(
            get_file(
              url = paths$urls$spectra[[pol]][[key]],
              export = paths$data$interim$libraries$spectra[[grp]][[pol]][[key]]
            ),
            list(grp = grp, pol = pol, key = key)
          ),
          format = "file"
        )
      }),
      list(
        targets::tar_target_raw(
          name = paste0(prefix, "_sop"),
          command = substitute(
            get_file(
              url = paths$urls$sop[[key]],
              export = paths$data$interim$libraries$sop[[key]]
            ),
            list(key = key)
          ),
          format = "file"
        )
      )
    )
  })
}

# Raw file of a structure-organism pairs library: the configured file when it is
# not the default one, else the default file once downloaded
.lib_sop_raw <- function(configured, default, download) {
  if (is.null(configured) || identical(configured, default)) {
    force(download)
    return(default)
  }
  if (!file.exists(configured)) {
    stop("Library file not found: ", configured, call. = FALSE)
  }
  configured
}

.lib_sop_cache_targets <- function() {
  cache_specs <- list(
    list(
      "lib_sop_mer_str_pro",
      quote(paths$urls$examples$structures_processed),
      quote(par_pre_lib_sop_mer$files$libraries$sop$merged$structures$processed)
    ),
    list(
      "lib_sop_mer_npc_cache",
      quote(paths$urls$examples$npclassifier_cache),
      quote(par_pre_lib_sop_mer$files$libraries$sop$merged$structures$taxonomies[[
        "n"
      ]])
    ),
    list(
      "lib_sop_mer_cla_cache",
      quote(paths$urls$examples$classyfire_cache),
      quote(par_pre_lib_sop_mer$files$libraries$sop$merged$structures$taxonomies[[
        "c"
      ]])
    )
  )
  lapply(cache_specs, function(s) {
    targets::tar_target_raw(
      name = s[[1L]],
      command = substitute(
        get_file(url = url_expr, export = exp_expr),
        list(url_expr = s[[2L]], exp_expr = s[[3L]])
      )
    )
  })
}

.lib_make_taxonomy <- function(
  ottid = "",
  domain = NA_character_,
  kingdom = NA_character_,
  phylum = NA_character_,
  class = NA_character_,
  order = NA_character_,
  family = NA_character_,
  tribe = NA_character_,
  genus = NA_character_,
  species = NA_character_,
  varietas = NA_character_
) {
  list(
    organism_taxonomy_ottid = ottid,
    organism_taxonomy_01domain = domain,
    organism_taxonomy_02kingdom = kingdom,
    organism_taxonomy_03phylum = phylum,
    organism_taxonomy_04class = class,
    organism_taxonomy_05order = order,
    organism_taxonomy_06family = family,
    organism_taxonomy_07tribe = tribe,
    organism_taxonomy_08genus = genus,
    organism_taxonomy_09species = species,
    organism_taxonomy_10varietas = varietas
  )
}

.lib_prepare_hmdb_family_sources <- function(paths, raw_hmdb_family_files) {
  hmdb_family_tags <- c(
    csfmetabolome = "csf",
    fecalmetabolome = "fecal",
    salivametabolome = "saliva",
    serummetabolome = "serum",
    sweatmetabolome = "sweat",
    urinemetabolome = "urine",
    mcdb = "milk",
    smpdb = "pathway",
    mimedb = "microbiome",
    t3db = "toxin",
    bovinedb = NA_character_,
    ymdb = NA_character_,
    cannabisdatabase = NA_character_
  )
  hmdb_family_organisms <- c(
    csfmetabolome = "Homo sapiens",
    fecalmetabolome = "Homo sapiens",
    salivametabolome = "Homo sapiens",
    serummetabolome = "Homo sapiens",
    sweatmetabolome = "Homo sapiens",
    urinemetabolome = "Homo sapiens",
    mcdb = "Bos taurus",
    smpdb = NA_character_,
    mimedb = NA_character_,
    t3db = NA_character_,
    bovinedb = "Bos taurus",
    ymdb = "Saccharomyces cerevisiae",
    cannabisdatabase = "Cannabis"
  )
  human_list <- .lib_make_taxonomy(
    ottid = "770315",
    domain = "Eukaryota",
    kingdom = "Metazoa",
    phylum = "Chordata",
    class = "Mammalia",
    order = "Primates",
    family = "Hominidae",
    genus = "Homo",
    species = "Homo sapiens"
  )
  cow_list <- .lib_make_taxonomy(
    ottid = "490099",
    domain = "Eukaryota",
    kingdom = "Metazoa",
    phylum = "Chordata",
    class = "Mammalia",
    order = "Artiodactyla",
    family = "Bovidae",
    genus = "Bos",
    species = "Bos taurus"
  )
  empty_list <- .lib_make_taxonomy()
  hmdb_family_taxonomy <- list(
    csfmetabolome = human_list,
    fecalmetabolome = human_list,
    salivametabolome = human_list,
    serummetabolome = human_list,
    sweatmetabolome = human_list,
    urinemetabolome = human_list,
    mcdb = cow_list,
    smpdb = empty_list,
    mimedb = empty_list,
    t3db = empty_list,
    bovinedb = cow_list,
    ymdb = .lib_make_taxonomy(
      ottid = "356221",
      domain = "Eukaryota",
      kingdom = "Fungi",
      phylum = "Ascomycota",
      order = "Saccharomycetales",
      family = "Saccharomycetaceae",
      genus = "Saccharomyces",
      species = "Saccharomyces cerevisiae"
    ),
    cannabisdatabase = .lib_make_taxonomy(
      ottid = "84008",
      domain = "Eukaryota",
      kingdom = "Archaeplastida",
      phylum = "Streptophyta",
      class = "Magnoliopsida",
      order = "Rosales",
      family = "Cannabaceae",
      genus = "Cannabis"
    )
  )

  hmdb_family_names <- names(hmdb_family_tags)
  if (
    is.null(names(raw_hmdb_family_files)) ||
      !all(hmdb_family_names %in% names(raw_hmdb_family_files))
  ) {
    raw_hmdb_family_files <- stats::setNames(
      as.character(raw_hmdb_family_files),
      names(paths$urls$hmdb_family)[seq_along(raw_hmdb_family_files)]
    )
  }
  vapply(
    X = hmdb_family_names,
    FUN = function(lib_name) {
      input_file <- raw_hmdb_family_files[[lib_name]]
      if (is.null(input_file) || is.na(input_file) || !nzchar(input_file)) {
        input_file <- paths$data$source$libraries$sop[[lib_name]]
      }
      getFromNamespace("prepare_libraries_sop_hmdb_like", "tima")(
        input = input_file,
        output = paths$data$interim$libraries$sop[[lib_name]],
        source_name = toupper(lib_name),
        organism_name = hmdb_family_organisms[[lib_name]],
        organism_taxonomy = hmdb_family_taxonomy[[lib_name]],
        tag = hmdb_family_tags[[lib_name]]
      )
    },
    FUN.VALUE = character(1L)
  )
}
