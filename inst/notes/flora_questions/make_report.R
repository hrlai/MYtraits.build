# Rank the open questions in the flora datasets and write the page for
# botanists, taxonomists and flora editors.
#
# Run from the project root after each wave of flora datasets, or after
# answers come back:
#   uvr run inst/notes/flora_questions/make_report.R
#
# Inputs:
#   data/*/metadata.yml   flora datasets (basis_of_record preserved_specimen)
#     and their `questions:` blocks
#   data/*/raw/trait_data.csv   rows whose notes cite a question, and the
#     families in each dataset
#   .github/skills/extract-traits-from-floras-my/SKILL.md   rules that cite a
#     question (a provisional rule waits on its answer)
#   inst/notes/flora_questions/themes.csv   hand-edited, one row per theme:
#     theme, audience, ask (one general question)
#   inst/notes/flora_questions/decisions.csv   hand-edited, one row per
#     question: theme, audience, status, sent_date, answer, answered_by,
#     answer_date, notes
#
# Outputs (all regenerated, never edit by hand):
#   inst/notes/flora_questions/questions.md    the page sent to reviewers
#   inst/notes/flora_questions/questions.csv   every question with its theme,
#     tier, counts and status, for filtering in R

library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(tidyr)

# .Rprofile attaches dplyr before Rscript attaches stats, so stats::filter
# would win.
filter <- dplyr::filter

dir_out <- "inst/notes/flora_questions"
skill_path <- ".github/skills/extract-traits-from-floras-my/SKILL.md"
audiences <- c("taxonomist", "flora_editor", "apd", "dataset_curator")
statuses <- c("open", "sent", "answered", "withdrawn")
# A single-dataset question affecting this many rows or more ranks tier 3.
tier3_rows <- 10

# Questions --------------------------------------------------------------------

# readr reads UTF-8 whatever the locale; yaml::read_yaml() stops at the first
# non-ASCII character under a POSIX locale.
meta_files <- Sys.glob("data/*/metadata.yml")
meta_text <- set_names(
  map_chr(meta_files, read_file),
  basename(dirname(meta_files))
)
flora_ids <- names(meta_text)[str_detect(
  meta_text,
  "basis_of_record: preserved_specimen"
)]

questions <- flora_ids |>
  map(\(id) {
    q <- yaml::yaml.load(meta_text[[id]])$questions
    if (!is.list(q)) {
      return(NULL)
    }
    tibble(
      dataset_id = id,
      question = names(q),
      text = map_chr(q, \(x) str_squish(paste(unlist(x), collapse = " ")))
    )
  }) |>
  list_rbind() |>
  mutate(q_num = as.integer(str_extract(question, "[0-9]+$")))

stopifnot(
  "flora question keys must be question<N>" = all(!is.na(questions$q_num))
)

# Citations --------------------------------------------------------------------

# "Beentje_2023 questions 1--2", "Prance_2012 questions 2, 3 and 7",
# "(question 4)". A bare citation belongs to default_id (NA: unknown, dropped).
cite_re <- paste0(
  "(?:\\b([A-Z][A-Za-z]+_[0-9]{4}(?:_[0-9])?) )?",
  "[Qq]uestions? ([0-9]+(?:(?:--|-|–|, and |, | and )[0-9]+)*)"
)

expand_nums <- function(s) {
  str_split_1(s, ", and |, | and ") |>
    map(\(p) {
      r <- as.integer(str_split_1(p, "--|-|–"))
      if (length(r) == 2) seq(r[1], r[2]) else r
    }) |>
    unlist()
}

parse_cites <- function(text, default_id = NA_character_) {
  m <- str_match_all(text, cite_re)
  map2(m, default_id, \(x, d) {
    tibble(dataset_id = coalesce(na_if(x[, 2], ""), d), nums = x[, 3])
  }) |>
    list_rbind(names_to = "row") |>
    filter(!is.na(dataset_id)) |>
    mutate(q_num = map(nums, expand_nums), single = lengths(q_num) == 1) |>
    unnest(q_num) |>
    distinct(row, dataset_id, q_num, .keep_all = TRUE) |>
    select(row, dataset_id, q_num, single)
}

stopifnot(
  "citation parser" = identical(
    parse_cites(
      c(
        "Prance_2012 questions 2, 3 and 7; Ashton_2004 questions 1--2",
        "(question 4)"
      ),
      c("X_2000", "Y_2001")
    ) |>
      mutate(id = paste(dataset_id, q_num, single)) |>
      pull(id),
    c(
      "Prance_2012 2 FALSE",
      "Prance_2012 3 FALSE",
      "Prance_2012 7 FALSE",
      "Ashton_2004 1 FALSE",
      "Ashton_2004 2 FALSE",
      "Y_2001 4 TRUE"
    )
  )
)

# Rules in the skill that cite a question.
skill_lines <- read_lines(skill_path)
skill_cites <- parse_cites(skill_lines) |>
  mutate(line = row) |>
  group_by(dataset_id, q_num) |>
  summarise(
    skill_lines = paste(sort(unique(line)), collapse = ", "),
    .groups = "drop"
  )

# Trait rows whose notes cite a question; a bare citation is the row's own.
trait_files <- file.path("data", flora_ids, "raw", "trait_data.csv")
trait_data <- trait_files |>
  set_names(flora_ids) |>
  keep(file.exists) |>
  map(\(f) {
    read_csv(f, col_types = cols(.default = "c")) |>
      select(taxon_name, taxon_rank, notes)
  }) |>
  list_rbind(names_to = "row_dataset")

cited <- trait_data |>
  filter(str_detect(notes, "[Qq]uestion")) |>
  mutate(row = row_number())
# A row in another flora that cites a question applies its decision there too.
# A row citing several at once ("questions 1--5") cannot say which one it
# depends on, so it counts for none.
row_cites <- parse_cites(cited$notes, cited$row_dataset) |>
  filter(single) |>
  mutate(row_dataset = cited$row_dataset[row]) |>
  group_by(dataset_id, q_num) |>
  summarise(
    rows_cited = n(),
    cited_in = paste(sort(unique(row_dataset)), collapse = ", "),
    .groups = "drop"
  )

dataset_families <- trait_data |>
  filter(taxon_rank == "family") |>
  distinct(dataset_id = row_dataset, family = taxon_name) |>
  group_by(dataset_id) |>
  summarise(families = paste(sort(family), collapse = ", "))

# shortcut: row counts stated in question text ("(59 rows)") are read as
# written; replace with a structured count if questions gain one.
rows_stated <- function(text) {
  map_int(
    str_extract_all(text, "[0-9][0-9,]* (?:[A-Za-z_-]+ ){0,3}rows\\b"),
    \(x) {
      n <- as.integer(str_remove_all(str_extract(x, "^[0-9,]+"), ","))
      if (length(n) == 0) 0L else max(n)
    }
  )
}

questions <- questions |>
  left_join(skill_cites, by = c("dataset_id", "q_num")) |>
  left_join(row_cites, by = c("dataset_id", "q_num")) |>
  left_join(dataset_families, by = "dataset_id") |>
  mutate(
    id = paste0(dataset_id, " q", q_num),
    rows_cited = coalesce(rows_cited, 0L),
    n_rows = pmax(rows_cited, rows_stated(text)),
    in_skill = !is.na(skill_lines)
  )

# Decisions and themes ---------------------------------------------------------

read_hand <- function(f) {
  read_csv(file.path(dir_out, f), col_types = cols(.default = "c"))
}
themes <- read_hand("themes.csv")
decisions <- read_hand("decisions.csv")

# Self-checks: catch typos in the hand-edited files before they reach the page.
stale <- anti_join(decisions, questions, by = c("dataset_id", "question"))
if (nrow(stale) > 0) {
  stop(
    "decisions.csv rows with no question in metadata.yml: ",
    paste(stale$dataset_id, stale$question, collapse = ", ")
  )
}
stopifnot(
  "duplicate question in decisions.csv" = !anyDuplicated(
    decisions[c("dataset_id", "question")]
  ),
  "duplicate theme in themes.csv" = !anyDuplicated(themes$theme),
  "audience must be taxonomist, flora_editor, apd or dataset_curator" = all(
    c(decisions$audience, themes$audience) %in% audiences
  ),
  "status must be open, sent, answered or withdrawn" = all(
    decisions$status %in% statuses
  ),
  "answered questions need an answer" = all(
    !is.na(decisions$answer[decisions$status == "answered"])
  ),
  "sent questions need a sent_date" = all(
    !is.na(decisions$sent_date[decisions$status == "sent"])
  ),
  "every theme needs an ask" = all(!is.na(themes$ask))
)
bad_theme <- setdiff(na.omit(decisions$theme), themes$theme)
if (length(bad_theme) > 0) {
  stop("theme not in themes.csv: ", paste(bad_theme, collapse = ", "))
}
clash <- decisions |>
  inner_join(themes, by = "theme", suffix = c("", "_theme")) |>
  filter(audience != audience_theme)
if (nrow(clash) > 0) {
  stop(
    "audience differs from its theme's: ",
    paste(clash$dataset_id, clash$question, collapse = ", ")
  )
}

all_q <- questions |>
  left_join(decisions, by = c("dataset_id", "question")) |>
  mutate(
    sorted = !is.na(status),
    active = status %in% c("open", "sent"),
    unit = coalesce(theme, id)
  )

# Rank -------------------------------------------------------------------------

# A unit is a theme, or a question that shares its decision with no other.
units <- all_q |>
  filter(active) |>
  group_by(unit) |>
  summarise(
    themed = !is.na(first(theme)),
    audience = first(audience),
    n_questions = n(),
    datasets = list(sort(unique(c(
      dataset_id,
      unlist(str_split(na.omit(cited_in), ", "))
    )))),
    n_datasets = lengths(datasets),
    n_rows = sum(n_rows),
    in_skill = any(in_skill),
    families = map_chr(datasets, \(x) {
      f <- dataset_families$families[dataset_families$dataset_id %in% x]
      paste(sort(unique(unlist(str_split(f, ", ")))), collapse = ", ")
    }),
    datasets = map_chr(datasets, \(x) paste(x, collapse = ", ")),
    sent = all(status == "sent"),
    sent_date = max(sent_date, na.rm = FALSE),
    .groups = "drop"
  ) |>
  left_join(select(themes, theme, ask), by = c("unit" = "theme")) |>
  mutate(
    tier = case_when(
      in_skill ~ 1L,
      n_datasets >= 2 ~ 2L,
      n_rows >= tier3_rows ~ 3L,
      .default = 4L
    )
  ) |>
  arrange(tier, desc(n_rows), desc(n_datasets), unit)

all_q |>
  left_join(select(units, unit, tier), by = "unit") |>
  arrange(tier, unit, dataset_id, q_num) |>
  select(
    id,
    dataset_id,
    question,
    families,
    theme,
    audience,
    tier,
    status,
    n_rows,
    rows_cited,
    cited_in,
    skill_lines,
    sent_date,
    answer,
    answered_by,
    answer_date,
    notes,
    text
  ) |>
  write_csv(file.path(dir_out, "questions.csv"), na = "")

# Report -----------------------------------------------------------------------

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

tier_label <- c(
  "1" = "Tier 1: an extraction rule waits on this",
  "2" = "Tier 2: several floras",
  "3" = paste0("Tier 3: one flora, ", tier3_rows, " or more rows"),
  "4" = "Tier 4: one flora, few rows"
)

question_bullets <- function(u) {
  all_q |>
    filter(active, unit == u) |>
    arrange(dataset_id, q_num) |>
    transmute(paste0(
      "- **",
      id,
      "**",
      if_else(is.na(families), "", paste0(" (", families, ")")),
      ": ",
      text
    )) |>
    pull()
}

unit_block <- function(u) {
  head_ask <- if (u$themed) {
    c(paste0("#### `", u$unit, "`"), "", paste0("**", u$ask, "**"), "")
  } else {
    c(paste0("#### `", u$unit, "`"), "")
  }
  facts <- paste0(
    "Floras: ",
    u$datasets,
    if_else(u$families == "", "", paste0(" (", u$families, ")")),
    ". Rows affected: ",
    if_else(u$n_rows > 0, as.character(u$n_rows), "not counted"),
    ".",
    if_else(u$sent, paste0(" Sent ", u$sent_date, ", awaiting reply."), "")
  )
  bullets <- question_bullets(u$unit)
  body <- if (u$themed) {
    c(
      "<details>",
      paste0("<summary>", length(bullets), " question(s) as written</summary>"),
      "",
      bullets,
      "",
      "</details>"
    )
  } else {
    bullets
  }
  c(head_ask, facts, "", body, "")
}

audience_section <- function(aud, title, intro) {
  d <- filter(units, audience == aud)
  if (nrow(d) == 0) {
    return(c(paste("##", title), "", "None open.", ""))
  }
  blocks <- d |>
    group_split(tier) |>
    map(\(t) {
      c(
        paste("###", tier_label[[as.character(t$tier[1])]]),
        "",
        unlist(map(seq_len(nrow(t)), \(i) unit_block(t[i, ])))
      )
    }) |>
    unlist()
  c(paste("##", title), "", intro, "", blocks)
}

collapsed_list <- function(aud, summary) {
  d <- filter(all_q, active, audience == aud) |> arrange(dataset_id, q_num)
  if (nrow(d) == 0) {
    return("None.")
  }
  c(
    "<details>",
    paste0("<summary>", summary, " (", nrow(d), ")</summary>"),
    "",
    paste0(
      "- **",
      d$id,
      "**",
      if_else(is.na(d$theme), "", paste0(" [`", d$theme, "`]")),
      ": ",
      d$text
    ),
    "",
    "</details>"
  )
}

answered <- all_q |>
  filter(status %in% c("answered", "withdrawn")) |>
  arrange(desc(answer_date), dataset_id, q_num)

summary_table <- units |>
  mutate(
    audience = factor(audience, audiences),
    tier = factor(tier, 1:4)
  ) |>
  count(audience, tier, .drop = FALSE) |>
  pivot_wider(names_from = tier, values_from = n, names_prefix = "Tier ") |>
  mutate(
    Questions = map_int(as.character(audience), \(a) {
      sum(units$n_questions[units$audience == a])
    }),
    audience = recode(
      as.character(audience),
      taxonomist = "Taxonomists",
      flora_editor = "Flora editors",
      apd = "Trait vocabulary (APD)",
      dataset_curator = "MYtraits team"
    )
  ) |>
  select(Audience = audience, Questions, starts_with("Tier ")) |>
  md_table(c("---", rep("---:", 5)))

n_unsorted <- sum(!all_q$sorted)

report <- c(
  "# Open questions from the MYtraits flora extraction",
  "",
  paste0(
    "<!-- Generated by ",
    dir_out,
    "/make_report.R. Do not edit by hand. -->"
  ),
  "",
  paste0(
    "**Updated ",
    format(Sys.Date()),
    ".** MYtraits scores plant traits for ",
    "Malaysia from flora treatments (Flora of Peninsular Malaysia, Tree Flora ",
    "of Sabah and Sarawak). While scoring, we noted where the text could be ",
    "read more than one way. Below are those questions, grouped so that one ",
    "answer settles many, and ranked so the most consequential come first."
  ),
  "",
  paste(
    "**How to reply:** write to whoever sent you this page, by email or any",
    "other channel. Give the ID (for example `compound_fruit_size` or",
    "`Kochummen_2000 q2`) and your view in a sentence. You do not need a",
    "GitHub account or to edit any file. \"Not sure\" is a useful answer",
    "too. What the database holds",
    "is summarised in the companion",
    "[coverage report](../flora_coverage/flora_summary.md)."
  ),
  "",
  "## Summary",
  "",
  paste(
    "Open questions by who can answer them. Tier columns count the items to",
    "answer: a theme counts once however many questions it groups."
  ),
  "",
  summary_table,
  "",
  "- **Tier 1**: an extraction rule is provisional until this is answered;",
  "  the answer changes how every later flora is scored.",
  "- **Tier 2**: the same decision recurs in several floras.",
  paste0(
    "- **Tier 3**: one flora, ",
    tier3_rows,
    " or more rows affected. ",
    "**Tier 4**: the rest."
  ),
  "",
  paste(
    "*Rows affected* counts trait rows whose notes cite the question, or the",
    "row count the question states, whichever is larger. Not every flora",
    "cites its questions in row notes, so treat it as a lower bound."
  ),
  "",
  audience_section(
    "taxonomist",
    "Questions for taxonomists and botanists",
    paste(
      "How to read the botany: what a term means, whether a structure counts",
      "as a given organ, whether hedged wording should be scored."
    )
  ),
  audience_section(
    "flora_editor",
    "Questions for flora editors",
    paste(
      "About the printed source: misprints, unclear headings, page or voucher",
      "citations. These also go with the request for electronic source files."
    )
  ),
  "## Trait vocabulary questions",
  "",
  paste(
    "These need a new trait or level in the AusTraits Plant Dictionary. They",
    "go to its maintainers with the",
    "[upstream trait requests](../upstream_traits/requests.md); listed here",
    "for completeness, no reply needed."
  ),
  "",
  collapsed_list("apd", "Questions waiting on the trait vocabulary"),
  "",
  "## Decisions for the MYtraits team",
  "",
  "Scope and data-format choices we make ourselves; no reply needed.",
  "",
  collapsed_list("dataset_curator", "Questions for the MYtraits team"),
  "",
  "## Answered",
  "",
  if (nrow(answered) > 0) {
    c(
      "<details>",
      paste0(
        "<summary>Answered or withdrawn questions (",
        nrow(answered),
        ")</summary>"
      ),
      "",
      answered |>
        transmute(
          ID = id,
          Status = status,
          Answer = answer,
          By = answered_by,
          Date = answer_date
        ) |>
        md_table(rep("---", 5)),
      "",
      "</details>"
    )
  } else {
    "None yet."
  },
  "",
  if (n_unsorted > 0) {
    paste0(
      "*",
      n_unsorted,
      " newer question(s) are not yet sorted and are not ",
      "shown above.*"
    )
  }
)

write_lines(report, file.path(dir_out, "questions.md"))

# Maintainer summary -----------------------------------------------------------

message(
  nrow(questions),
  " questions in ",
  n_distinct(questions$dataset_id),
  " flora datasets; ",
  sum(all_q$active),
  " open or sent in ",
  nrow(units),
  " asks; ",
  nrow(answered),
  " answered or withdrawn; ",
  n_unsorted,
  " not in decisions.csv."
)
print(count(units, audience, tier))
if (n_unsorted > 0) {
  message("Stub rows to paste into decisions.csv and fill in:")
  unsorted <- filter(all_q, !sorted)
  cat(
    paste0(unsorted$dataset_id, ",", unsorted$question, ",,,open,,,,,"),
    sep = "\n"
  )
}
