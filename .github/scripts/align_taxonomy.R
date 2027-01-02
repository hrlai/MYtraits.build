# Align taxon names after merge. Used by .github/workflows/align-taxonomy.yml.
# See inst/notes/taxonomy/README.md. Run from the project root, after
# `uvr run build.R`:
#   uvr run .github/scripts/align_taxonomy.R -- <mode> review.md
#
# Modes:
# - align: aligns only the datasets with taxa that have no family in
#   export/data/curr/MYtraits.rds. Exact matches are written to their
#   metadata.yml and config/taxon_list.csv. Fuzzy matches and unmatched names
#   are not written; they are listed in review.md for a curator.
# - full_rebuild: runs inst/notes/taxonomy/rebuild_taxon_list.R, which aligns
#   every dataset and rewrites config/taxon_list.csv. Fuzzy matches are
#   written, as in a rebuild by hand; review.md lists them.
#
# Both modes also list exact matches that may be wrong (list_doubtful_names()).
# They are only listed: the script changes no match because of them.

source("R/build_taxonomic_reference.R")
source("R/build_align_taxon_names.R")
source("R/build_update_taxon_list.R")
source("R/list_doubtful_names.R")

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2, args[1] %in% c("align", "full_rebuild"))
mode <- args[1]
out_path <- args[2]
database_path <- "export/data/curr/MYtraits.rds"

# Markdown table of the names a curator should review, at most `max_rows`
# rows (a PR body holds at most 65,536 characters).
review_table <- function(
  x,
  columns = c("dataset_id", "find", "replace", "chars_changed"),
  max_rows = 200
) {
  if (nrow(x) == 0) {
    return("None.")
  }
  cells <- lapply(x[columns], \(v) ifelse(is.na(v), "", v))
  table_row <- function(...) paste0("| ", paste(..., sep = " | "), " |")
  c(
    do.call(table_row, as.list(columns)),
    do.call(table_row, as.list(rep("---", length(columns)))),
    do.call(table_row, unname(cells))[seq_len(min(nrow(x), max_rows))],
    if (nrow(x) > max_rows) {
      c("", sprintf("And %d more; see the workflow log.", nrow(x) - max_rows))
    }
  )
}

# Exact matches to review, from the files as they are after the last build
doubtful_names <- function(dataset_ids, resources) {
  readRDS(database_path)$taxonomic_updates |>
    dplyr::filter(.data$dataset_id %in% dataset_ids) |>
    list_doubtful_names(
      readr::read_csv(
        "config/taxon_list.csv",
        col_types = readr::cols(.default = "c")
      ),
      resources$reference
    )
}

review_markdown <- function(aligned, doubtful, written) {
  fuzzy <- dplyr::filter(aligned, .data$chars_changed > 0)
  genus_changed <- stringr::word(fuzzy$find, 1) !=
    stringr::word(fuzzy$replace, 1)
  unmatched <- dplyr::filter(aligned, is.na(.data$replace))
  # A species name matched only to its genus or family is written, but its
  # epithet may be a spelling variant (Semecarpus calcicolus for calcicola)
  higher_only <- dplyr::filter(
    aligned,
    .data$chars_changed %in% 0,
    .data$taxonomic_resolution %in% c("genus", "family"),
    stringr::str_detect(.data$find, " ")
  )
  print(as.data.frame(dplyr::bind_rows(fuzzy, unmatched, higher_only)))
  print(as.data.frame(doubtful))
  c(
    "### Doubtful matches",
    "",
    "May be right. `why` is explained in `inst/notes/taxonomy/README.md`",
    "(\"Doubtful matches\"). Fix a wrong one in `metadata.yml`, never in",
    "`config/taxon_list.csv`.",
    "",
    review_table(doubtful, c("dataset_id", "name", "match", "why", "details")),
    "",
    "### Species names matched only to genus or family",
    "",
    "Written. Check whether the epithet is a spelling variant of a WCVP name",
    "(*Semecarpus calcicolus* for *S. calcicola*).",
    "",
    review_table(higher_only),
    "",
    "### Fuzzy matches that change the genus",
    "",
    "Often wrong (*Mesua borneensis* to *Musa borneensis*).",
    written,
    "",
    review_table(fuzzy[genus_changed, ]),
    "",
    "### Other fuzzy matches",
    "",
    "Usually a spelling fix; check each.",
    written,
    "",
    review_table(fuzzy[!genus_changed, ]),
    "",
    "### Unmatched names",
    "",
    "No match in the reference. Add an entry by hand, such as",
    "`Genus sp. [<original name>; <dataset_id>]`.",
    "",
    review_table(unmatched)
  )
}

if (mode == "full_rebuild") {
  rebuild <- new.env()
  source("inst/notes/taxonomy/rebuild_taxon_list.R", local = rebuild)
  aligned <- readr::read_csv(
    "inst/taxonomy/alignment_review.csv",
    col_types = readr::cols(.default = "c", chars_changed = "d")
  )
  writeLines(
    review_markdown(
      aligned,
      doubtful_names(rebuild$dataset_ids, rebuild$resources),
      "Written to `metadata.yml`; fix or delete wrong ones on this branch."
    ),
    out_path
  )
  quit(save = "no")
}

database <- readRDS(database_path)
dataset_ids <- unaligned_datasets(database)$dataset_id
if (length(dataset_ids) == 0) {
  message("Every taxon has a family; nothing to align.")
  writeLines("Every taxon has a family; nothing to align.", out_path)
  quit(save = "no")
}
message("Aligning: ", paste(dataset_ids, collapse = ", "))

build_mytraits_reference()
resources <- load_mytraits_resources()

aligned <- lapply(dataset_ids, function(id) {
  build_align_taxon_names(database, id, resources, write = FALSE) |>
    dplyr::mutate(dataset_id = id, .before = 1)
}) |>
  dplyr::bind_rows()

# Write exact matches only; a curator reviews the rest
exact <- dplyr::filter(
  aligned,
  !is.na(.data$replace),
  .data$chars_changed %in% 0,
  .data$find != .data$replace
)
for (id in unique(exact$dataset_id)) {
  exact |>
    dplyr::filter(.data$dataset_id == id) |>
    dplyr::select(-"dataset_id", -"chars_changed") |>
    write_taxonomic_updates(dataset_id = id)
}

# Rebuild so the database holds the aligned names, then add them to the list
source("build.R", local = new.env())
database <- readRDS(database_path)
database$taxonomic_updates <- database$taxonomic_updates |>
  dplyr::filter(.data$dataset_id %in% dataset_ids)
build_update_taxon_list(database, resources)
source("build.R", local = new.env())

remaining <- unaligned_datasets(readRDS(database_path))
writeLines(
  c(
    sprintf(
      "Aligned %s. Exact matches written: %d.",
      paste0("`", dataset_ids, "`", collapse = ", "),
      nrow(exact)
    ),
    "",
    "### Taxa still with no family",
    "",
    if (nrow(remaining) == 0) {
      "None."
    } else {
      c(
        "| dataset_id | taxa |",
        "|---|---|",
        sprintf("| %s | %d |", remaining$dataset_id, remaining$n)
      )
    },
    "",
    review_markdown(
      aligned,
      doubtful_names(dataset_ids, resources),
      "Not written: add the right entry to `metadata.yml` on this branch."
    )
  ),
  out_path
)
