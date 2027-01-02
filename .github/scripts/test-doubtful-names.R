# Checks list_doubtful_names() on a small reference. Run from the project root:
#   uvr run .github/scripts/test-doubtful-names.R
# The records are copied from WCVP v16; the cases are from #335, #378 and #409.

source("R/list_doubtful_names.R")

record <- function(id, name, author, rank, status, accepted = id) {
  dplyr::tibble(
    taxon_ID = id,
    canonical_name = name,
    scientific_name = paste(name, author),
    taxon_rank = rank,
    taxonomic_status = status,
    accepted_name_usage_ID = accepted
  )
}
# fmt: skip
reference <- dplyr::bind_rows(
  record("1", "Connarus monocarpus", "Wight & Arn.", "species", "illegitimate", "2"),
  record("2", "Santaloides minor", "(Gaertn.) G.Schellenb.", "species", "accepted"),
  record("3", "Ilex macrophylla", "Blume", "species", "synonym", "4"),
  record("4", "Ilex latifolia", "Thunb.", "species", "accepted"),
  record("5", "Ilex macrophylla", "Wall. ex Hook.f.", "species", "illegitimate", "6"),
  record("6", "Ilex malayana", "Aliaa-Athirah et al.", "species", "accepted"),
  record("7", "Hibiscus × rosa-sinensis", "L.", "species", "accepted"),
  record("8", "Hibiscus macrophyllus", "Roxb. ex Hornem.", "species", "accepted"),
  record("9", "Hibiscus macrophyllus", "(Blume) Oken", "species", "illegitimate", "10"),
  record("10", "Thespesia populnea", "(L.) Sol. ex Corrêa", "species", "accepted")
)

# One printed name of a dataset, with its row of the taxon list
matched <- function(
  dataset_id,
  original_name,
  taxon_name,
  family,
  status = "synonym",
  rank = "species",
  aligned_name = original_name,
  resolution = NA_character_
) {
  dplyr::tibble(
    dataset_id = dataset_id,
    original_name = original_name,
    aligned_name = aligned_name,
    taxonomic_resolution = resolution,
    taxon_name = taxon_name,
    taxon_rank = rank,
    genus = if (rank == "family") NA else stringr::word(taxon_name, 1),
    family = family,
    aligned_name_taxonomic_status = status
  )
}
# fmt: skip
x <- dplyr::bind_rows(
  # A match through an illegitimate name
  matched("A", "Connarus monocarpus", "Santaloides minor", "Connaraceae", "illegitimate"),
  # A name with a twin, and one whose match is the accepted twin
  matched("A", "Ilex macrophylla", "Ilex latifolia", "Aquifoliaceae"),
  matched("A", "Hibiscus macrophyllus", "Hibiscus macrophyllus", "Malvaceae", "accepted"),
  # One species of a genus sent to another genus and family
  matched("B", "Davalliaceae", "Polypodiaceae sp. [Davalliaceae; B]", "Polypodiaceae",
    "accepted", "family", "Polypodiaceae sp. [Davalliaceae; B]", "family"),
  matched("B", "Davallia hymenophylloides", "Lindsaea pectinata", "Lindsaeaceae"),
  matched("B", "Davallia denticulata", "Davallia denticulata", "Polypodiaceae", "accepted"),
  # A genus that none of its species follows, and one that some follow
  matched("C", "Gomphia", "Ouratea", "Ochnaceae", rank = "genus"),
  matched("C", "Gomphia serrata", "Campylospermum serratum", "Ochnaceae"),
  matched("C", "Shorea", "Shorea", "Dipterocarpaceae", "accepted", "genus"),
  matched("C", "Shorea laevis", "Shorea laevis", "Dipterocarpaceae", "accepted"),
  matched("C", "Shorea acuta", "Rubroshorea acuta", "Dipterocarpaceae"),
  matched("C", "Shorea alba", "Rubroshorea alba", "Dipterocarpaceae"),
  # The same genus, fixed by hand
  matched("D", "Gomphia", "Campylospermum", "Ochnaceae", "accepted", "genus", "Campylospermum"),
  matched("D", "Gomphia serrata", "Campylospermum serratum", "Ochnaceae"),
  # A hybrid name matched to its genus only, and fixed by hand
  matched("E", "Hibiscus rosa-sinensis", "Hibiscus sp. [Hibiscus rosa-sinensis; E]", "Malvaceae",
    "accepted", "genus", "Hibiscus sp. [Hibiscus rosa-sinensis; E]", "genus"),
  matched("D", "Hibiscus rosa-sinensis", "Hibiscus × rosa-sinensis", "Malvaceae",
    "accepted", "species", "Hibiscus × rosa-sinensis", "species"),
  # A family included in another: fixed by hand here, unmatched below
  matched("F", "Aceraceae", "Sapindaceae sp. [Aceraceae; F]", "Sapindaceae",
    "accepted", "family", "Sapindaceae sp. [Aceraceae; F]", "family")
)
taxon_list <- x |>
  dplyr::select(-"dataset_id", -"original_name", -"taxonomic_resolution") |>
  dplyr::distinct(.data$aligned_name, .keep_all = TRUE)
# Names with no match keep the printed name and have no row in the taxon list
unmatched <- dplyr::tibble(
  dataset_id = "G",
  original_name = c("Epacridaceae", "Compositae", "Hibiscus rosa-sinensis"),
  aligned_name = original_name,
  taxonomic_resolution = NA_character_
)
names <- dplyr::bind_rows(
  dplyr::select(x, dplyr::all_of(names(unmatched))),
  unmatched
)

doubtful <- list_doubtful_names(names, taxon_list, reference)
listed <- paste(doubtful$dataset_id, doubtful$name, doubtful$why, sep = "|")
expected <- c(
  "A|Connarus monocarpus|illegitimate",
  "A|Ilex macrophylla|several records",
  "B|Davallia hymenophylloides|family",
  "B|Davallia hymenophylloides|genus",
  "C|Gomphia|species elsewhere",
  "E|Hibiscus rosa-sinensis|hybrid",
  "G|Compositae|old family",
  "G|Epacridaceae|old family",
  "G|Hibiscus rosa-sinensis|hybrid"
)
if (!setequal(listed, expected) || anyDuplicated(listed)) {
  stop(
    "Not listed: ",
    toString(setdiff(expected, listed)),
    "\nListed but not doubtful: ",
    toString(setdiff(listed, expected))
  )
}

details <- function(name) doubtful$details[match(name, doubtful$name)]
stopifnot(
  # The authors of every record, to compare with the source
  details("Ilex macrophylla") ==
    paste(
      "Ilex macrophylla Blume (synonym): Ilex latifolia;",
      "Ilex macrophylla Wall. ex Hook.f. (illegitimate): Ilex malayana"
    ),
  grepl("Campylospermum", details("Gomphia"), fixed = TRUE),
  grepl("`Hibiscus × rosa-sinensis`", details("Hibiscus rosa-sinensis")),
  grepl(
    "`Ericaceae sp. [Epacridaceae; G]`",
    details("Epacridaceae"),
    fixed = TRUE
  ),
  grepl("`Asteraceae`", details("Compositae"), fixed = TRUE),
  # Nothing to review gives an empty table, not an error
  nrow(list_doubtful_names(names[0, ], taxon_list, reference)) == 0,
  nrow(list_doubtful_names(names[3, ], taxon_list, reference)) == 0
)
message("list_doubtful_names(): all checks passed")
