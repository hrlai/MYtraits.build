# Rank unmapped flora characters and write the upstream trait request.
#
# Run from the project root after each wave of flora datasets:
#   uvr run inst/notes/upstream_traits/make_report.R
#
# Inputs:
#   data/*/raw/unmapped_terms.csv      written by the flora extraction skill
#   inst/notes/upstream_traits/decisions.csv   hand-edited, one row per
#     organ + character: decision (existing / propose / ignore), tier for
#     proposals (easy / medium / hard), template_trait, proposed_name,
#     proposed_type, status (draft / sent / accepted / rejected), sent_date
#   config/traits.yml in austraits.build (develop branch), to spot proposals
#     that now exist upstream; falls back to the local config/traits.yml.
#
# Outputs (all regenerated, never edit by hand):
#   inst/notes/upstream_traits/unmapped_pooled.csv   every pooled pair with its
#     decision; undecided pairs have a blank decision
#   inst/notes/upstream_traits/requests.md   the page sent to APD colleagues
#   inst/notes/upstream_traits/requests.csv  the same requests, one row per
#     proposed trait, for colleagues who want to filter them in R

library(dplyr)
library(purrr)
library(readr)
library(stringr)

# .Rprofile attaches dplyr before Rscript attaches stats, so stats::filter
# would win.
filter <- dplyr::filter

dir_out <- "inst/notes/upstream_traits"
upstream_url <- paste0(
  "https://raw.githubusercontent.com/traitecoevo/austraits.build/",
  "develop/config/traits.yml"
)
repo_raw_url <- paste0(
  "https://raw.githubusercontent.com/hrlai/MYtraits.build/main/",
  dir_out
)
apd_input_url <- paste0(
  "https://github.com/traitecoevo/APD/blob/develop/data/APD_traits_input.yml"
)
# Free-text bins the parser has not split into characters; not traits.
catch_all <- c("description", "text")

# Pool unmapped terms ---------------------------------------------------------

files <- Sys.glob("data/*/raw/unmapped_terms.csv")
dataset_of <- function(f) basename(dirname(dirname(f)))

unmapped <- files |>
  set_names(dataset_of) |>
  map(\(f) read_csv(f, col_types = cols(.default = "c"))) |>
  list_rbind(names_to = "dataset_id") |>
  mutate(
    organ = str_squish(str_to_lower(organ)),
    character = str_squish(str_to_lower(character)),
    n_taxa = as.integer(n_taxa)
  )

# Families per dataset: the family-rank rows of each trait_data.csv.
families <- files |>
  str_replace("unmapped_terms\\.csv$", "trait_data.csv") |>
  set_names(dataset_of) |>
  keep(file.exists) |>
  map(\(f) {
    read_csv(f, col_types = cols(.default = "c")) |>
      filter(taxon_rank == "family") |>
      distinct(family = taxon_name)
  }) |>
  list_rbind(names_to = "dataset_id")

pooled <- unmapped |>
  filter(character %notin% catch_all) |>
  left_join(families, by = "dataset_id", relationship = "many-to-many") |>
  group_by(organ, character) |>
  summarise(
    n_datasets = n_distinct(dataset_id),
    n_families = n_distinct(family, na.rm = TRUE),
    datasets = paste(sort(unique(dataset_id)), collapse = "; "),
    families = paste(sort(unique(na.omit(family))), collapse = "; "),
    .groups = "drop"
  ) |>
  left_join(
    # n_taxa summed per dataset before the family join duplicated rows;
    # the example comes from the dataset with most taxa.
    unmapped |>
      filter(character %notin% catch_all) |>
      arrange(desc(n_taxa), dataset_id) |>
      group_by(organ, character) |>
      summarise(
        n_taxa = sum(n_taxa),
        example_text = first(example_text),
        example_dataset = first(dataset_id),
        example_page = first(printed_page),
        .groups = "drop"
      ),
    by = c("organ", "character")
  ) |>
  relocate(n_taxa, .after = character) |>
  arrange(desc(n_taxa), organ, character)

# Decisions -------------------------------------------------------------------

decisions <- read_csv(
  file.path(dir_out, "decisions.csv"),
  col_types = cols(.default = "c")
)

# readr reads UTF-8 whatever the locale; yaml::read_yaml() stops at the first
# non-ASCII character under a POSIX locale.
read_traits <- function(path) {
  yaml::yaml.load(read_file(path))$traits$elements
}
local_elements <- read_traits("config/traits.yml")
local_traits <- names(local_elements)
upstream_traits <- tryCatch(
  names(read_traits(upstream_url)),
  error = function(e) {
    warning(
      "Upstream traits.yml not read; using config/traits.yml: ",
      conditionMessage(e)
    )
    NULL
  }
)
upstream_source <- if (is.null(upstream_traits)) {
  "local `config/traits.yml` (upstream could not be read)"
} else {
  "austraits.build `develop` branch"
}
if (is.null(upstream_traits)) {
  upstream_traits <- local_traits
}

# Self-checks: catch typos in the hand-edited file before they reach the page.
stopifnot(
  "duplicate organ + character in decisions.csv" = !anyDuplicated(decisions[c(
    "organ",
    "character"
  )]),
  "decision must be existing, propose or ignore" = all(
    decisions$decision %in% c("existing", "propose", "ignore")
  ),
  "proposals need tier easy, medium or hard" = all(
    decisions$tier[decisions$decision == "propose"] %in%
      c("easy", "medium", "hard")
  ),
  "proposals need a proposed_name" = !anyNA(decisions$proposed_name[
    decisions$decision == "propose"
  ]),
  "status must be draft, sent, accepted or rejected" = all(
    decisions$status %in% c(NA, "draft", "sent", "accepted", "rejected")
  )
)
bad_template <- setdiff(na.omit(decisions$template_trait), local_traits)
if (length(bad_template) > 0) {
  stop(
    "template_trait not in config/traits.yml: ",
    paste(bad_template, collapse = ", ")
  )
}
# A clone keeps its template's type: numeric stays numeric.
type_clash <- decisions |>
  filter(
    decision == "propose",
    !is.na(template_trait),
    !is.na(proposed_type)
  ) |>
  mutate(
    template_kind = map_chr(template_trait, \(t) local_elements[[t]]$type)
  ) |>
  filter(word(proposed_type, 1) != template_kind)
if (nrow(type_clash) > 0) {
  stop(
    "proposed_type is not the type of its template_trait: ",
    paste(unique(type_clash$proposed_name), collapse = ", ")
  )
}

table_all <- pooled |>
  full_join(decisions, by = c("organ", "character")) |>
  mutate(
    n_taxa = coalesce(n_taxa, 0L),
    now_upstream = !is.na(proposed_name) & proposed_name %in% upstream_traits
  ) |>
  arrange(desc(n_taxa), organ, character)

write_csv(table_all, file.path(dir_out, "unmapped_pooled.csv"), na = "")

# Requests: one row per proposed trait ----------------------------------------

# "numeric, mm" or "categorical: glabrous / hairy", read from traits.yml.
template_type <- function(trait) {
  map_chr(trait, \(t) {
    e <- local_elements[[t]]
    if (is.null(e)) {
      return(NA_character_)
    }
    if (e$type == "numeric") {
      return(paste0("numeric, ", e$units))
    }
    levels <- names(e$allowed_values_levels)
    if (length(levels) <= 4) {
      paste0("categorical: ", paste(levels, collapse = " / "))
    } else {
      paste0("categorical, ", length(levels), " levels")
    }
  })
}

# APD descriptions are "<ontology wording>.;<plain wording>"; keep the plain
# one. The plain wording can itself contain ";".
template_definition <- function(trait) {
  map_chr(trait, \(t) {
    e <- local_elements[[t]]
    if (is.null(e)) {
      return(NA_character_)
    }
    str_squish(str_remove(e$description, "^.*?\\.;"))
  })
}

split_list <- function(x) {
  sort(setdiff(unique(unlist(str_split(x, "; "))), c("", NA)))
}

proposals <- table_all |>
  filter(decision == "propose", status %notin% c("accepted", "rejected"))

# Several flora wordings can feed one trait. Rows are sorted by taxa, so
# first() takes the example of the most frequent wording.
requests <- proposals |>
  filter(!now_upstream) |>
  group_by(proposed_name) |>
  summarise(
    tier = first(tier),
    template_trait = first(na.omit(template_trait)),
    proposed_type = first(na.omit(proposed_type)),
    n_taxa = sum(n_taxa),
    n_families = length(split_list(families)),
    n_datasets = length(split_list(datasets)),
    flora_wording = paste0(organ, " | ", character, collapse = "; "),
    example = if_else(
      is.na(first(example_text)),
      "",
      paste0(
        "\"",
        str_trunc(str_squish(first(example_text)), 80),
        "\" (",
        first(example_dataset),
        ", p. ",
        first(example_page),
        ")"
      )
    ),
    datasets = paste(split_list(datasets), collapse = "; "),
    notes = paste(na.omit(notes), collapse = " "),
    status = first(status),
    sent_date = first(na.omit(sent_date)),
    .groups = "drop"
  ) |>
  mutate(
    priority = case_when(
      tier == "easy" & !is.na(template_trait) ~ "1 clone",
      tier == "easy" ~ "2 new, simple",
      .default = "3 later"
    ),
    template_type = template_type(template_trait),
    template_definition = template_definition(template_trait)
  ) |>
  arrange(priority, desc(n_taxa))

requests |>
  select(
    priority,
    proposed_trait = proposed_name,
    template_trait,
    template_type,
    proposed_type,
    n_taxa,
    n_families,
    n_datasets,
    flora_wording,
    example,
    datasets,
    notes,
    status,
    sent_date
  ) |>
  write_csv(file.path(dir_out, "requests.csv"), na = "")

landed <- table_all |>
  filter(decision == "propose", now_upstream) |>
  distinct(proposed_name)

# Report ----------------------------------------------------------------------

md_cell <- function(x) {
  x |>
    as.character() |>
    coalesce("") |>
    str_replace_all("\\|", "\\\\|") |>
    str_squish()
}

md_table <- function(d, align) {
  body <- mutate(d, across(everything(), md_cell))
  c(
    paste0("| ", paste(md_cell(names(d)), collapse = " | "), " |"),
    paste0("|", paste(align, collapse = "|"), "|"),
    paste0("| ", do.call(paste, c(body, sep = " | ")), " |")
  )
}

code <- function(x) if_else(is.na(x) | x == "", "", paste0("`", x, "`"))

# Once a request has been sent, flag what the next email adds.
any_sent <- any(proposals$status %in% "sent")
trait_cell <- function(name, status) {
  paste0(
    code(name),
    if_else(any_sent & status %in% c(NA, "draft"), " **new**", "")
  )
}

clones <- requests |>
  filter(priority == "1 clone") |>
  group_by(template_trait) |>
  mutate(batch_taxa = sum(n_taxa)) |>
  ungroup() |>
  arrange(desc(batch_taxa), template_trait, desc(n_taxa)) |>
  mutate(first_in_batch = !duplicated(template_trait))
simple <- requests |> filter(priority == "2 new, simple")
later <- requests |> filter(priority == "3 later")
asked <- bind_rows(clones, simple)

summary_table <- md_table(
  tibble(
    Priority = c(
      "**1. Clone** an existing trait",
      "**2. New trait**, simple levels",
      "3. Later, for discussion"
    ),
    `What it takes` = c(
      "Copy an APD trait to another organ: same type, units and levels",
      "New definition; levels are obvious",
      "New levels or a new vocabulary; no action now"
    ),
    Traits = c(nrow(clones), nrow(simple), nrow(later)),
    Taxa = c(sum(clones$n_taxa), sum(simple$n_taxa), sum(later$n_taxa))
  ),
  c("---", "---", "---:", "---:")
)

quick_wins <- clones |> slice_max(n_taxa, n = 5, with_ties = FALSE)

clone_table <- clones |>
  transmute(
    `Copy this APD trait` = if_else(
      first_in_batch,
      paste0(code(template_trait), "<br>", template_type),
      ""
    ),
    `New trait` = trait_cell(proposed_name, status),
    Taxa = n_taxa,
    Families = n_families,
    `Example (dataset, printed page)` = example
  ) |>
  md_table(c("---", "---", "---:", "---:", "---"))

simple_table <- simple |>
  transmute(
    `New trait` = trait_cell(proposed_name, status),
    `Suggested type` = proposed_type,
    Taxa = n_taxa,
    Families = n_families,
    `Example (dataset, printed page)` = example,
    Notes = notes
  ) |>
  md_table(c("---", "---", "---:", "---:", "---", "---"))

later_table <- later |>
  transmute(
    Trait = code(proposed_name),
    Needs = if_else(tier == "hard", "new vocabulary", "new levels"),
    Taxa = n_taxa,
    Families = n_families,
    Notes = notes
  ) |>
  md_table(c("---", "---", "---:", "---:", "---"))

evidence_table <- asked |>
  transmute(
    Trait = code(proposed_name),
    `Flora wording (organ | character)` = flora_wording,
    Datasets = datasets,
    `Template definition` = template_definition,
    Notes = notes
  ) |>
  md_table(rep("---", 5))

section <- function(title, d, body, empty = "None.") {
  c(paste("##", title), "", if (nrow(d) > 0) body else empty, "")
}

report <- c(
  "# Trait requests from MYtraits to the AusTraits Plant Dictionary",
  "",
  paste0(
    "<!-- Generated by ",
    dir_out,
    "/make_report.R. ",
    "Do not edit by hand. -->"
  ),
  "",
  paste0(
    "**Updated ",
    format(Sys.Date()),
    ".** MYtraits compiles plant traits ",
    "for Malaysia with `traits.build`. We score them from flora treatments ",
    "(Flora of Peninsular Malaysia, Tree Flora of Sabah and Sarawak). The ",
    "characters below are common in these floras but have no trait in the ",
    "APD. We summarise them into a table for you to decide if they can be ",
    "included in [`APD_traits_input.yml`](",
    apd_input_url,
    "); we will ",
    "then copy a new `config/traits.yml` from austraits.build."
  ),
  "",
  "## Summary",
  "",
  summary_table,
  "",
  if (nrow(quick_wins) > 0) {
    c(
      paste0(
        "**Quick wins** (clones with most taxa): ",
        paste0(
          code(quick_wins$proposed_name),
          " (",
          quick_wins$n_taxa,
          ")",
          collapse = ", "
        ),
        "."
      ),
      ""
    )
  },
  paste0(
    "*Taxa* counts taxon descriptions that state the character; a taxon ",
    "described in two floras counts twice. *Families* counts plant families. ",
    "Counts come from ",
    length(files),
    " flora datasets.",
    if (any_sent) " **new** marks traits added since our last request."
  ),
  "",
  "The same list as a table, [`requests.csv`](requests.csv). In R:",
  "",
  "```r",
  paste0("requests <- readr::read_csv(\"", repo_raw_url, "/requests.csv\")"),
  "```",
  "",
  section(
    "1. Clones of an existing trait (start here)",
    clones,
    c(
      paste(
        "Each new trait copies an APD trait for another organ. Type, units",
        "and levels stay the same; only the organ changes. Rows are grouped",
        "by the trait to copy, largest group first."
      ),
      "",
      clone_table
    )
  ),
  section("2. New traits with simple levels", simple, simple_table),
  section(
    "3. Not requested yet",
    later,
    c(
      paste(
        "These need new levels or a new vocabulary. We list them so you can",
        "see what is coming; no action needed now."
      ),
      "",
      later_table
    )
  ),
  section(
    "Already in the APD",
    landed,
    c(
      paste0("These requests are now on the ", upstream_source, ". Thank you."),
      "",
      paste0("- ", code(landed$proposed_name))
    ),
    empty = paste0("None yet. Checked against the ", upstream_source, ".")
  ),
  section(
    "Evidence",
    asked,
    c(
      "<details>",
      "<summary>Flora wording, datasets and notes for each request</summary>",
      "",
      evidence_table,
      "",
      "</details>"
    )
  )
)

write_lines(report, file.path(dir_out, "requests.md"))

# Maintainer summary ----------------------------------------------------------

existing_open <- table_all |> filter(decision == "existing", n_taxa > 0)
undecided <- table_all |> filter(is.na(decision)) |> slice_head(n = 15)
message(
  nrow(clones),
  " clone, ",
  nrow(simple),
  " new and ",
  nrow(later),
  " later traits; ",
  nrow(landed),
  " now upstream. ",
  nrow(existing_open),
  " existing-trait pairs still unmapped (skill fixes). ",
  sum(is.na(table_all$decision)),
  " pairs undecided; top by taxa:"
)
print(select(undecided, organ, character, n_taxa, n_datasets, example_text))
message("Stub rows to paste into decisions.csv and fill in:")
cat(paste0(undecided$organ, ",", undecided$character, ",,,,,,,,"), sep = "\n")
