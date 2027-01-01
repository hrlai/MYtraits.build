#' Build the MYtraits taxonomic reference.
#'
#' There is no complete checklist of the Malaysian flora yet. Until there is,
#' MYtraits uses the World Checklist of Vascular Plants (WCVP), restricted to
#' the taxa GBIF has occurrence records of in the given countries. Accepted
#' names keep all their synonyms, so older names in a dataset still update.
#' See `inst/notes/taxonomy/README.md`.
#'
#' The WCVP download (about 90 MB) is cached by taxonAlign.dataprep in
#' `tools::R_user_dir("taxonAlign", "cache")`. The GBIF names are read from
#' `gbif_dir`, fetched on 2026-11-16: GBIF now returns at most 1,000 names per
#' request, and taxonAlign.dataprep stops after the first request (#378).
#'
#' @param wcvp_version WCVP version number. Pin it so an alignment can be
#'   repeated.
#' @param countries Two-letter ISO country codes passed to
#'   `taxonAlign.dataprep::filter_to_country()`.
#' @param output_path Where to write the reference (parquet).
#' @param gbif_dir Folder holding the GBIF names, one file per country.
#'
#' @return The reference table, invisibly.
build_mytraits_reference <- function(
  wcvp_version = 16,
  countries = c("MY", "BN", "SG"),
  output_path = "inst/taxonomy/taxonomic_reference.parquet",
  gbif_dir = "inst/notes/taxonomy/gbif_names"
) {
  wcvp <- taxonAlign.dataprep::load_WCVP(wcvp_version)
  reference <- taxonAlign.dataprep::filter_to_country(
    wcvp,
    countries,
    cache_dir = gbif_dir
  )
  # A cut-off list leaves accepted names out of the reference, so a wrong
  # record of the same name can match without a warning
  files <- list.files(gbif_dir, "\\.rds$", full.names = TRUE)
  short <- files[vapply(files, \(f) nrow(readRDS(f)) <= 1000, logical(1))]
  if (length(short) > 0) {
    stop(
      "GBIF names cut off at 1,000 or fewer in ",
      paste(short, collapse = ", "),
      ". Delete the file and see inst/notes/taxonomy/README.md."
    )
  }
  taxonAlign::check_taxonomic_reference(reference)

  reference <- reference |>
    dplyr::mutate(taxonomic_dataset = "WCVP")

  # inst/taxonomy/ is git-ignored, so a fresh checkout lacks it
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(reference, output_path)
  message(
    "Wrote ",
    nrow(reference),
    " records (WCVP v",
    wcvp_version,
    "; ",
    paste(countries, collapse = ", "),
    ") to ",
    output_path
  )
  invisible(reference)
}

#' Load the MYtraits taxonomic references, prepared for taxonAlign.
#'
#' Returns two prepared references:
#' - `regional`: the MY/BN/SG reference from `build_mytraits_reference()`. Use
#'   it for fuzzy matching, so a misspelt name only matches a regional taxon.
#' - `combined`: the regional reference first, then the whole WCVP (same
#'   version). Use it for exact matching of names missing from the regional
#'   list, and for updating names to their accepted names.
#'
#' Preparing the whole WCVP takes a few minutes. Load once per session.
#'
#' @param path Path to the reference written by `build_mytraits_reference()`.
#' @param wcvp_version WCVP version number. Use the version the reference was
#'   built with.
#'
#' @return A list with `regional` and `combined` (prepared with
#'   `taxonAlign::prepare_taxonomic_resources()`), `reference` (the regional
#'   and whole-WCVP tables bound together, with a `source` column) and
#'   `canonical_names` (every name in `reference`).
load_mytraits_resources <- function(
  path = "inst/taxonomy/taxonomic_reference.parquet",
  wcvp_version = 16
) {
  if (!file.exists(path)) {
    stop(path, " not found. Build it with build_mytraits_reference().")
  }
  regional <- arrow::read_parquet(path) |> dplyr::as_tibble()
  if (!identical(unique(regional$taxonomic_dataset), "WCVP")) {
    stop(
      "Expected `taxonomic_dataset` 'WCVP' in ",
      path,
      ". Rebuild it with build_mytraits_reference()."
    )
  }
  global <- taxonAlign.dataprep::load_WCVP(wcvp_version) |>
    dplyr::mutate(taxonomic_dataset = "WCVP")

  list(
    regional = taxonAlign::prepare_taxonomic_resources(regional),
    combined = taxonAlign::prepare_taxonomic_resources(
      list(regional = regional, global = global)
    ),
    reference = dplyr::bind_rows(
      regional = regional,
      global = global,
      .id = "source"
    ),
    canonical_names = unique(c(regional$canonical_name, global$canonical_name))
  )
}
