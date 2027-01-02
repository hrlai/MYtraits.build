# QA for a flora dataset's raw/trait_data.csv (and, when present, data.csv and
# metadata.yml). Read-only: prints tables and returns them in a list; writes
# nothing. Run after every family, before dataset_test().
#
# Use: source(".github/skills/extract-traits-from-floras-my/scripts/flora_qa.R")
#      qa <- flora_qa("Coode_2018")
# Run from the repository root.

suppressPackageStartupMessages(library(tidyverse))
# The project .Rprofile attaches traits.build (and so dplyr) before stats, so
# stats::filter and stats::lag would otherwise mask the dplyr verbs.
filter <- dplyr::filter
lag <- dplyr::lag
# flora_unmapped_characters, the listed characters of unmapped notes
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

# Dictionary terms in the unmapped description clauses of `td`
# (raw/trait_data.csv), for the traits the dataset never scores: a trait whose
# clauses the script never sends to flora_cat_rows() shows up here
# (Kochummen_1995_2 first missed anther direction, ovule number and fruit
# opening). Neither the organ nor a "not" is checked, so many hits are noise:
# read `organs` (from the unmapped notes, commonest first).
flora_dictionary_hits <- function(td, dict) {
  un <- td |>
    filter(is.na(trait), str_detect(source_section, "^Desc")) |>
    mutate(organ = str_match(notes, "^UNMAPPED: ([^|]+?) \\|")[, 2])
  map(setdiff(names(dict), td$trait), \(tr) {
    terms <- names(dict[[tr]])[dict[[tr]] != ""]
    terms <- regex(str_flatten(terms, "|"), ignore_case = TRUE)
    un |>
      filter(str_detect(trait_value_raw, terms)) |>
      summarise(
        trait = tr,
        rows = dplyr::n(),
        organs = str_flatten_comma(head(fct_infreq(organ) |> levels(), 5)),
        example = str_trunc(first(trait_value_raw), 60)
      ) |>
      filter(rows > 0)
  }) |>
    list_rbind()
}

flora_qa <- function(
  id,
  traits = yaml::read_yaml("config/traits.yml")$traits$elements,
  unit_conversions = read_csv(
    "config/unit_conversions.csv",
    col_types = cols(.default = "c")
  ),
  dict = flora_load_dict(
    ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
  )
) {
  td <- read_csv(
    file.path("data", id, "raw", "trait_data.csv"),
    col_types = cols(.default = "c"),
    na = ""
  )
  mapped <- td |> filter(!is.na(trait))
  out <- list()

  # 1. traits that are not in config/traits.yml (the user's rule: never invent)
  out$unknown_traits <- mapped |>
    filter(trait %notin% names(traits)) |>
    count(trait)

  # 2. duplicate keys: these fail dataset_test() with "cannot pivot wider"
  key <- c(
    "taxon_name",
    "trait",
    "commonness_qualifier",
    "scoring_certainty",
    "population_region",
    "form",
    "entity_measured",
    "trait_scoring_method",
    "value_type",
    "trait_value_clean",
    # rows citing different works are separate observations, as in
    # flora_merge_duplicate_keys() (Kiew_2010 B. fungosa flower_visitor)
    "source_id"
  )
  # trait_scoring_method as flora_make_data() builds it: a genus row with blank
  # and one with `genus` rank_scored_from are the same key at build time.
  mapped2 <- mapped |>
    mutate(
      trait_scoring_method = flora_scoring_method(rank_scored_from, taxon_rank)
    )
  key <- intersect(key, names(mapped2))
  out$duplicate_keys <- mapped2 |>
    group_by(across(all_of(key))) |>
    filter(dplyr::n() > 1) |>
    ungroup() |>
    count(trait, name = "n_rows")

  # 3. different values for the same key (cannot be merged automatically).
  # Numeric rows count too: two maxima for one key ("1.5--7.5 cm, largest to
  # 10 cm", Jaman_2020) also fail dataset_test() with "cannot pivot wider".
  k2 <- setdiff(intersect(key, names(mapped2)), "trait_value_clean")
  out$conflicting_keys <- mapped2 |>
    group_by(across(all_of(k2))) |>
    filter(n_distinct(trait_value_clean) > 1) |>
    ungroup() |>
    count(trait, name = "n_rows")

  # 4. numeric ranges per trait and unit, min > max, mixed units in one trait
  num <- mapped |>
    filter(
      trait %in% names(traits),
      map_lgl(trait, \(t) identical(traits[[t]]$type, "numeric"))
    ) |>
    mutate(v = suppressWarnings(as.numeric(trait_value_clean)))
  out$numeric_ranges <- num |>
    group_by(trait, unit) |>
    summarise(
      n = dplyr::n(),
      min = min(v, na.rm = TRUE),
      max = max(v, na.rm = TRUE),
      .groups = "drop"
    )
  out$units_per_trait <- num |>
    group_by(trait) |>
    summarise(
      units = paste(sort(unique(unit)), collapse = "/"),
      .groups = "drop"
    ) |>
    filter(str_detect(units, "/"))
  # lost range dashes, to check in the PDF: a size more than ten times the
  # largest of the other species of its genus ("2039 cm" for 20--39 cm,
  # Turpinia grandis, Pereira_1995 p. 459), and a range with equal ends
  size <- num |>
    filter(unit %in% c("mm", "cm", "m"), is.na(rank_scored_from)) |>
    mutate(
      mm = v * c(mm = 1, cm = 10, m = 1000)[unit],
      genus = word(taxon_name)
    )
  out$sizes_far_above_genus <- size |>
    group_by(genus, trait, entity_measured) |>
    filter(map2_lgl(mm, taxon_name, \(x, t) {
      others <- mm[taxon_name != t]
      length(others) > 0 && x > 10 * max(others)
    })) |>
    ungroup() |>
    select(taxon_name, trait, trait_value_raw, v, unit, printed_page)
  out$equal_range_ends <- size |>
    filter(str_detect(
      trait_value_raw,
      "(?<![\\d.])(\\d+(\\.\\d+)?)--\\1(?![\\d.])"
    )) |>
    distinct(taxon_name, trait, trait_value_raw, printed_page)
  # allowed range in traits.yml (these rows are excluded at build). The range
  # is in the trait's unit, so convert each value first, as the build does
  # (`unit_in: unit`); a unit with no conversion is listed with a blank value.
  to_trait_unit <- \(v, from, to) {
    if (is.na(v) || is.na(from) || is.na(to) || from == to) {
      return(v)
    }
    f <- unit_conversions$`function`[
      unit_conversions$unit_from == from & unit_conversions$unit_to == to
    ]
    if (length(f) != 1) {
      return(NA_real_)
    }
    # shortcut: reads only "x*k", "x*1/k" and "x/k" (every length, area and
    # mass conversion); other formulas give NA. Extend if a trait needs one.
    k <- str_match(str_squish(f), "^x(\\*|\\*1/|/)([0-9.]+)$")
    if (is.na(k[1, 1])) {
      return(NA_real_)
    }
    if (k[1, 2] == "*") v * as.numeric(k[1, 3]) else v / as.numeric(k[1, 3])
  }
  num <- num |>
    mutate(
      trait_unit = map_chr(trait, \(t) traits[[t]]$units %||% NA_character_),
      value_in_trait_unit = pmap_dbl(list(v, unit, trait_unit), to_trait_unit)
    )
  out$min_gt_max <- num |>
    filter(commonness_qualifier %in% c(NA, "usually")) |>
    group_by(
      taxon_name,
      trait,
      entity_measured,
      form,
      trait_scoring_method = flora_scoring_method(rank_scored_from, taxon_rank)
    ) |>
    summarise(
      # in the trait's unit, so 2 cm vs 15 mm compares
      lo = suppressWarnings(min(
        value_in_trait_unit[value_type == "minimum"],
        na.rm = TRUE
      )),
      hi = suppressWarnings(max(
        value_in_trait_unit[value_type == "maximum"],
        na.rm = TRUE
      )),
      .groups = "drop"
    ) |>
    filter(is.finite(lo), is.finite(hi), lo > hi)
  out$outside_allowed <- num |>
    mutate(
      lo = map_dbl(trait, \(t) traits[[t]]$allowed_values_min %||% -Inf),
      hi = map_dbl(trait, \(t) traits[[t]]$allowed_values_max %||% Inf)
    ) |>
    filter(
      !is.na(v),
      is.na(value_in_trait_unit) |
        value_in_trait_unit < lo |
        value_in_trait_unit > hi
    ) |>
    select(
      taxon_name,
      trait,
      trait_value_clean,
      unit,
      value_in_trait_unit,
      trait_unit,
      lo,
      hi
    )

  # 5. categorical term -> level table: read it all
  levels_ok <- \(t, v) {
    al <- names(traits[[t]]$allowed_values_levels)
    if (is.null(al) || is.na(v) || v == "") {
      return(NA)
    }
    all(str_split_1(v, " ") %in% al)
  }
  cat_rows <- mapped |>
    filter(
      map_lgl(trait, \(t) identical(traits[[t]]$type, "categorical")),
      trait %notin% c("flowering_time", "fruiting_time")
    )
  out$categorical_map <- cat_rows |>
    count(trait, trait_value, trait_value_clean, sort = FALSE) |>
    mutate(level_in_traits_yml = map2_lgl(trait, trait_value_clean, levels_ok))

  # What the build sees: `value` = trait_value, mapped by the metadata
  # substitutions (whole-value find -> replace, per trait). Terms still outside
  # the allowed levels reach excluded_data.
  subs <- NULL
  mf0 <- file.path("data", id, "metadata.yml")
  if (file.exists(mf0)) {
    ms <- yaml::read_yaml(mf0)$substitutions %||% list()
    subs <- tibble(
      trait = map_chr(ms, \(s) s$trait_name),
      trait_value = map_chr(ms, \(s) as.character(s$find)),
      replace = map_chr(ms, \(s) as.character(s$replace))
    )
  }
  out$values_not_allowed_at_build <- cat_rows |>
    count(trait, trait_value) |>
    left_join(
      subs %||%
        tibble(
          trait = character(),
          trait_value = character(),
          replace = character()
        ),
      by = c("trait", "trait_value")
    ) |>
    mutate(
      value_built = coalesce(replace, trait_value),
      ok = map2_lgl(trait, value_built, levels_ok)
    ) |>
    filter(ok %in% FALSE) |>
    select(trait, trait_value, value_built, n)

  # Same key and value scored from two ranks (family/genus/group and species):
  # not a build error, but redundant. Keep the most specific rank only.
  out$same_value_two_ranks <- mapped |>
    filter(value_type == "mode") |>
    group_by(
      taxon_name,
      trait,
      commonness_qualifier,
      pick(any_of("scoring_certainty")),
      population_region,
      form,
      entity_measured,
      trait_value_clean
    ) |>
    filter(
      n_distinct(flora_scoring_method(rank_scored_from, taxon_rank)) > 1
    ) |>
    ungroup() |>
    count(trait, name = "n_rows")

  # 6. calendars must be 12 characters of y/n
  out$bad_calendars <- mapped |>
    filter(
      trait %in% c("flowering_time", "fruiting_time"),
      !str_detect(trait_value_clean, "^[yn]{12}$")
    )

  # 7. leftovers: digit-digit hyphens or en dashes in text columns, unit-less numbers
  txt <- td |> select(trait_value_raw, trait_value, notes)
  out$hyphen_leftovers <- sum(map_int(txt, \(x) {
    sum(str_detect(x, "[0-9]\\s?[\u2013-]\\s?[0-9]"), na.rm = TRUE)
  }))
  # Ranges only: a printed punctuation dash ("pollinated \u2013 the") is fine.
  out$endash_leftovers <- sum(map_int(txt, \(x) {
    sum(str_detect(x, "[0-9]\\s?\u2013\\s?[0-9]"), na.rm = TRUE)
  }))
  out$numeric_without_unit <- num |>
    filter(is.na(unit) | unit == "") |>
    count(trait)

  # 8. measurement misses: an organ named with a number, but no numeric row on that clause
  # Expected misses are skipped: section text (Ecology altitudes "to 2500 m")
  # and organs with no size trait (acumen; Nooteboom_2010, 132 rows).
  clauses_with_numbers <- td |>
    filter(
      str_detect(trait_value_raw, "\\d+(\\.\\d+)?\\s?(mm|cm|m)\\b"),
      !str_detect(
        coalesce(notes, ""),
        "^UNMAPPED: (section|[a-z ]*\\bacumen) \\|"
      )
    ) |>
    distinct(taxon_name, trait_value_raw, source_section)
  scored <- td |>
    filter(!is.na(trait), value_type %in% c("minimum", "maximum", "mean")) |>
    distinct(taxon_name, trait_value_raw)
  out$measurement_misses <- anti_join(
    clauses_with_numbers,
    scored,
    by = c("taxon_name", "trait_value_raw")
  )

  # 9. unmapped share, and copied-down rows by rank
  out$unmapped_rows <- td |>
    filter(is.na(trait)) |>
    count(source_section = str_remove(source_section, ", p\\..*"))
  out$rank_scored_from <- td |> count(rank_scored_from)
  # description text the dictionary knows, for traits with no row at all
  out$dictionary_hits <- flora_dictionary_hits(td, dict)
  # unmapped notes not of the form "UNMAPPED: <organ> | <listed character>"
  # (flora_unmapped_note()): they break the cross-dataset summaries
  out$unmapped_note_format <- td |>
    filter(is.na(trait)) |>
    mutate(
      parts = str_split(str_remove(notes, "^UNMAPPED:\\s*"), "\\s*\\|\\s*"),
      organ = map_chr(parts, 1),
      character = map_chr(parts, \(p) p[2])
    ) |>
    filter(
      !str_detect(coalesce(notes, ""), "^UNMAPPED: ") |
        is.na(organ) |
        organ == "" |
        character %notin% names(flora_unmapped_characters)
    ) |>
    count(notes)

  # 10. coverage of the core traits per taxon
  core <- intersect(
    c(
      "plant_growth_form",
      "plant_height",
      "leaf_length",
      "leaf_width",
      "leaf_phyllotaxis",
      "flower_colour",
      "fruit_type",
      "fruit_length",
      "seed_length"
    ),
    names(traits)
  )
  out$core_coverage <- expand_grid(
    taxon_name = unique(td$taxon_name),
    trait = core
  ) |>
    left_join(
      mapped |> count(taxon_name, trait),
      by = c("taxon_name", "trait")
    ) |>
    mutate(has = !is.na(n)) |>
    group_by(trait) |>
    summarise(taxa_with_value = sum(has), taxa = dplyr::n(), .groups = "drop")

  # 11. metadata consistency: contexts, traits and sources used in data.csv
  mf <- file.path("data", id, "metadata.yml")
  df <- file.path("data", id, "data.csv")
  if (file.exists(mf) && file.exists(df)) {
    m <- yaml::read_yaml(mf)
    dd <- read_csv(df, col_types = cols(.default = "c"), na = "")
    ctx <- map_chr(m$contexts %||% list(), \(c) c$var_in)
    ctx_used <- intersect(
      c(
        "commonness_qualifier",
        "scoring_certainty",
        "population_region",
        "form",
        "entity_measured"
      ),
      names(dd)
    )
    ctx_used <- ctx_used[map_lgl(ctx_used, \(c) !all(is.na(dd[[c]])))]
    out$contexts_missing_in_metadata <- setdiff(ctx_used, ctx)
    out$traits_missing_in_metadata <- setdiff(
      unique(dd$trait),
      map_chr(m$traits, \(t) t$trait_name)
    )
    # traits.build 3.0: source_id must name `dataset` or a `source` entry.
    known <- c(
      m$source$dataset$key,
      map_chr(m$source$source %||% list(), \(s) s$key %||% NA_character_)
    )
    out$source_ids_missing_in_metadata <- setdiff(unique(dd$source_id), known)
    out$yaml_parse_ok <- TRUE
    out$n_questions <- length(m$questions %||% list())
  }

  for (nm in names(out)) {
    x <- out[[nm]]
    cat("\n##", nm, "\n")
    if (is.data.frame(x)) {
      if (nrow(x)) print(x, n = 30) else cat("(none)\n")
    } else if (length(x) == 0) {
      cat("(none)\n")
    } else {
      print(x)
    }
  }
  invisible(out)
}

# dataset_test() without the progress log. Returns passed / failed counts and
# prints the failure messages. dataset_process() is a separate call: inspect
# its excluded_data, because allowed-value mismatches survive schema tests.
flora_dataset_test <- function(id) {
  rep <- testthat::ListReporter$new()
  traits.build::dataset_test(
    id,
    path_config = "config",
    path_data = "data",
    reporter = rep
  )
  res <- rep$get_results()
  failed <- keep(res, \(r) {
    any(map_lgl(r$results, \(x) {
      inherits(x, c("expectation_failure", "expectation_error"))
    }))
  })
  cat("failed:", length(failed), "\n")
  walk(failed, \(r) {
    walk(r$results, \(x) {
      if (inherits(x, c("expectation_failure", "expectation_error"))) {
        cat("-", r$test, ":", conditionMessage(x), "\n")
      }
    })
  })
  attr(res, "n_failed") <- length(failed)
  invisible(res)
}

# From the shell (repository root); needs no PDF:
# uvr run .github/skills/extract-traits-from-floras-my/scripts/flora_qa.R -- <id>
# Runs flora_qa() and flora_dataset_test(); exits 1 if a test fails.
if (sys.nframe() == 0L) {
  id <- commandArgs(trailingOnly = TRUE)
  if (length(id) != 1L) {
    stop("give one dataset ID")
  }
  flora_qa(id)
  res <- flora_dataset_test(id)
  if (attr(res, "n_failed") > 0L) {
    quit(status = 1L)
  }
}
