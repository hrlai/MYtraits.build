# Families treated in the Flora of Peninsular Malaysia or the Tree Flora of
# Sabah and Sarawak that WCVP (version 16) lacks, and the family WCVP gives
# their type genus. A family missing here is listed as an unmatched name.
# fmt: skip
old_families <- c(
  Aceraceae = "Sapindaceae",
  Adiantaceae = "Pteridaceae",
  Alangiaceae = "Cornaceae",
  Blechnaceae = "Aspleniaceae",
  Cibotiaceae = "Cyatheaceae",
  Compositae = "Asteraceae",
  Cruciferae = "Brassicaceae",
  Cryptogrammaceae = "Pteridaceae",
  Davalliaceae = "Polypodiaceae",
  Epacridaceae = "Ericaceae",
  Grammitidaceae = "Polypodiaceae",
  Illiciaceae = "Schisandraceae",
  Labiatae = "Lamiaceae",
  Leeaceae = "Vitaceae",
  Leguminosae = "Fabaceae",
  Lomariopsidaceae = "Polypodiaceae",
  Lygodiaceae = "Schizaeaceae",
  Memecylaceae = "Melastomataceae",
  Nephrolepidaceae = "Polypodiaceae",
  Oleandraceae = "Polypodiaceae",
  Parkeriaceae = "Pteridaceae",
  Plagiogyriaceae = "Cyatheaceae",
  Scyphostegiaceae = "Salicaceae",
  Sinopteridaceae = "Pteridaceae",
  Sonneratiaceae = "Lythraceae",
  Sterculiaceae = "Malvaceae",
  Turneraceae = "Passifloraceae",
  Viscaceae = "Santalaceae",
  Wightiaceae = "Paulowniaceae"
)

#' List name matches that are exact but may still be wrong.
#'
#' Names are matched without their authors, so an exact match can be to
#' another plant of the same name. Changes nothing: a curator reviews the list
#' (see `inst/notes/taxonomy/README.md`, "Doubtful matches").
#'
#' @param names The `taxonomic_updates` table of a compiled MYtraits database,
#'   for the datasets to check, after alignment.
#' @param taxon_list The taxon list (`config/taxon_list.csv`).
#' @param reference The `reference` table of `load_mytraits_resources()`.
#'
#' @return A tibble with one row per doubtful name: `dataset_id`, `name` (as
#'   printed), `match` (the accepted name it gets), `why` and `details`. `why`
#'   is one of:
#'   - `illegitimate`: matched through an illegitimate, invalid or misapplied
#'     name.
#'   - `several records`: the name has several records with different accepted
#'     names, and the match is not an accepted name itself.
#'   - `family`: the accepted family is not the family the dataset treats. One
#'     row per genus.
#'   - `genus`: the accepted genus is another one, and no other species of the
#'     printed genus in the dataset goes there.
#'   - `species elsewhere`: a genus whose accepted genus holds none of its own
#'     species in the dataset.
#'   - `old family`: a family WCVP includes in another.
#'   - `hybrid`: WCVP has the name with "×".
list_doubtful_names <- function(names, taxon_list, reference) {
  higher_ranks <- c("family", "genus")
  not_valid <- c("illegitimate", "invalid", "misapplied")

  names <- names |>
    dplyr::distinct(
      .data$dataset_id,
      .data$original_name,
      .data$aligned_name,
      .data$taxonomic_resolution
    ) |>
    dplyr::left_join(
      dplyr::select(
        taxon_list,
        dplyr::all_of(c(
          "aligned_name",
          match = "taxon_name",
          "taxon_rank",
          "genus",
          "family",
          status = "aligned_name_taxonomic_status"
        ))
      ),
      by = "aligned_name"
    ) |>
    dplyr::mutate(
      printed_genus = stringr::word(.data$original_name, 1),
      is_species = .data$taxon_rank %notin%
        c(higher_ranks, NA) &
        .data$taxonomic_resolution %notin% higher_ranks
    )
  species <- dplyr::filter(names, .data$is_species)

  # Every record of each name, with its author, to compare with the source
  records <- reference |>
    dplyr::filter(.data$canonical_name %in% names$aligned_name) |>
    dplyr::distinct(.data$taxon_ID, .keep_all = TRUE) |>
    dplyr::mutate(
      accepted = reference$canonical_name[
        match(.data$accepted_name_usage_ID, reference$taxon_ID)
      ]
    ) |>
    dplyr::summarise(
      n_accepted = dplyr::n_distinct(.data$accepted_name_usage_ID),
      details = paste0(
        .data$scientific_name,
        " (",
        .data$taxonomic_status,
        "): ",
        .data$accepted,
        collapse = "; "
      ),
      .by = "canonical_name"
    )
  by_record <- names |>
    dplyr::inner_join(records, by = c(aligned_name = "canonical_name")) |>
    dplyr::mutate(
      why = dplyr::case_when(
        status %in% not_valid ~ "illegitimate",
        status != "accepted" & n_accepted > 1 ~ "several records"
      )
    ) |>
    dplyr::filter(!is.na(.data$why))

  # A flora dataset names the family it treats; other datasets do not
  treated <- names |>
    dplyr::mutate(
      family = dplyr::coalesce(
        unname(old_families[.data$original_name]),
        dplyr::if_else(.data$taxon_rank %in% "family", .data$family, NA)
      )
    ) |>
    dplyr::filter(!is.na(.data$family)) |>
    dplyr::distinct(.data$dataset_id, .data$family)
  by_family <- names |>
    dplyr::filter(
      .data$dataset_id %in% treated$dataset_id,
      .data$taxon_rank %notin% c("family", NA)
    ) |>
    dplyr::anti_join(treated, by = c("dataset_id", "family")) |>
    dplyr::summarise(
      name = .data$original_name[1],
      match = .data$match[1],
      n = dplyr::n(),
      .by = c("dataset_id", "printed_genus", "family")
    ) |>
    dplyr::mutate(
      why = "family",
      details = sprintf(
        "Goes to %s (names of this genus: %d)",
        .data$family,
        .data$n
      )
    )

  by_genus <- species |>
    dplyr::distinct(.data$dataset_id, .data$aligned_name, .keep_all = TRUE) |>
    dplyr::mutate(
      aligned_genus = stringr::word(.data$aligned_name, 1),
      n = dplyr::n(),
      .by = c("dataset_id", "printed_genus")
    ) |>
    dplyr::mutate(
      n_same = dplyr::n(),
      .by = c("dataset_id", "printed_genus", "genus")
    ) |>
    dplyr::filter(
      .data$genus != .data$aligned_genus,
      .data$n > 1,
      .data$n_same == 1
    ) |>
    dplyr::mutate(
      why = "genus",
      details = sprintf(
        "None of the other %s species in the dataset goes to %s",
        .data$printed_genus,
        .data$genus
      )
    )

  species_genera <- species |>
    dplyr::summarise(
      species_genera = list(sort(unique(.data$genus))),
      .by = c("dataset_id", "printed_genus")
    )
  by_species <- names |>
    dplyr::filter(
      .data$taxon_rank %in% "genus",
      !stringr::str_detect(.data$original_name, " ")
    ) |>
    dplyr::inner_join(
      species_genera,
      by = c("dataset_id", "printed_genus")
    ) |>
    dplyr::filter(!mapply(`%in%`, .data$genus, .data$species_genera)) |>
    dplyr::mutate(
      why = "species elsewhere",
      details = paste(
        "Its species in the dataset go to",
        vapply(.data$species_genera, toString, character(1))
      )
    )

  by_old_family <- names |>
    dplyr::mutate(new = unname(old_families[.data$original_name])) |>
    dplyr::filter(
      !is.na(.data$new),
      stringr::word(.data$aligned_name, 1) != .data$new
    ) |>
    dplyr::mutate(
      why = "old family",
      # Compositae is another name of Asteraceae; Aceraceae is a part of
      # Sapindaceae, so the printed name is kept in brackets
      details = dplyr::if_else(
        stringr::str_ends(.data$original_name, "aceae"),
        sprintf(
          "Use `%s sp. [%s; %s]`",
          .data$new,
          .data$original_name,
          .data$dataset_id
        ),
        sprintf("Use `%s`", .data$new)
      )
    )

  by_hybrid <- names |>
    dplyr::mutate(
      hybrid = stringr::str_replace(.data$original_name, " (?!×)", " × ")
    ) |>
    dplyr::filter(
      .data$hybrid != .data$original_name,
      .data$hybrid != .data$aligned_name,
      .data$hybrid %in% reference$canonical_name,
      # An accepted record of the name as printed is the better match
      !(.data$is_species &
        .data$status %in% "accepted" &
        .data$aligned_name == .data$original_name)
    ) |>
    dplyr::mutate(
      why = "hybrid",
      details = sprintf("WCVP has `%s`", .data$hybrid)
    )

  dplyr::bind_rows(
    by_record,
    by_genus,
    by_species,
    by_old_family,
    by_hybrid
  ) |>
    dplyr::rename(name = "original_name") |>
    dplyr::bind_rows(by_family) |>
    dplyr::select(dplyr::all_of(
      c("dataset_id", "name", "match", "why", "details")
    )) |>
    dplyr::arrange(.data$dataset_id, .data$name, .data$why)
}
