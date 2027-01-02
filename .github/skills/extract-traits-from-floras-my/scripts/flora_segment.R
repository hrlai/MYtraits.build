# Segment a FPM / TFSS family treatment into paragraphs tagged with block
# (taxon, group, family, genus), rank, status, section and page. This is the
# step that took most of the time in Coode_2018; the code was then copied to
# Lim_2010 with the heading patterns swapped out. Only the heading
# configuration differs between families, so it is a parameter here.
#
# Use: source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
#      paras <- flora_segment(lines, headers, ...)
# `lines` comes from flora_read_pdf_lines() (born-digital PDFs) or
# flora_read_transcription() (hand-transcribed pages) in flora_source.R.
# Run from the repository root. Tested to reproduce the `paras` tables of
# data/Coode_2018 and data/Lim_2010 exactly.

suppressPackageStartupMessages(library(tidyverse))
# The project .Rprofile attaches traits.build (and so dplyr) before stats, so
# stats::filter and stats::lag would otherwise mask the dplyr verbs.
filter <- dplyr::filter
lag <- dplyr::lag

# What joins each line to the next: nothing after a hard hyphen ("elliptic-" +
# "oblong"; "3–15-" + "seeded", Pinard_2002 p. 125), else a space. "4-" before
# "or 5-merous" and "2-" before "to 3-locular" or a digit keep the space.
flora_line_sep <- function(t) {
  joined <- str_detect(head(t, -1), "[a-z]-$") |
    (str_detect(head(t, -1), "\\d-$") &
      str_detect(tail(t, -1), "^(?!(to|or|and)\\b)[a-z]"))
  if_else(joined, "", " ")
}

# One heading spec per heading type, in priority order (first match wins):
#   list(
#     name   = "species",                      # label, free text
#     re     = "^\\d{1,2}\\. Elaeocarpus [a-z]+",
#     rank   = "species",                      # string, or function(x) -> string
#     block  = \(x, sp) str_extract(x, "Elaeocarpus [a-z]+"),  # block label
#     sets_species = TRUE,                     # block becomes `sp` for later infra taxa
#     status = NULL,                           # string/function(x): sets a persistent status
#     reset_status = FALSE                     # TRUE on genus headings
#   )
# `status_ranks` are the ranks that carry the persistent status ("Excluded
# Species" sections etc.); every other rank is "accepted".
flora_segment <- function(
  lines,
  headers,
  sec_re = "^(Distribution|Conservation status|Ecology|Taxonomy|Notes?|Uses|Vernacular names?|Phenology)\\. ",
  desc_start_re = "^(Small|Medium|Big|Large|Tree|Trees|Shrubs?|Treelet|Twigs?|Leaves|Leaf(?=:)|Flowers?|Petals|Sepals|Fruits?|Bark)\\b",
  form_label_re = NULL,
  skip_ranks = c("key", "section"),
  status_ranks = c(
    "species",
    "subspecies",
    "variety",
    "informal_form",
    "section"
  ),
  cancel_header = NULL,
  ignore_header = NULL,
  post_blocks = NULL
) {
  # Vocabulary for rejoining words split at a line end: every word of the
  # treatment's text lines. A split word never appears whole in its own
  # fragments, so a hit means the word is printed unsplit elsewhere.
  vocab <- lines$t[!lines$drop] |>
    str_to_lower() |>
    str_extract_all("[a-z]+") |>
    unlist() |>
    unique()
  hdr_re <- map_chr(headers, "re")
  lines$hdr <- map_chr(lines$t, \(x) {
    h <- which(str_detect(x, hdr_re))
    if (length(h)) headers[[h[1]]]$name else NA_character_
  })
  lines <- lines |> mutate(hdr = if_else(drop, NA, hdr))
  if (!is.null(cancel_header)) {
    lines <- lines |> mutate(hdr = if_else(cancel_header(lines), NA, hdr))
  }
  spec <- set_names(headers, map_chr(headers, "name"))

  sp_now <- NA_character_
  cur <- NA_character_
  rk <- NA_character_
  status_now <- "accepted"
  block <- rank <- status <- character(nrow(lines))
  for (i in seq_len(nrow(lines))) {
    h <- lines$hdr[i]
    x <- lines$t[i]
    skip <- !is.na(h) && !is.null(ignore_header) && ignore_header(h, x, rk)
    if (!is.na(h) && !skip) {
      s <- spec[[h]]
      cur <- s$block(x, sp_now)
      rk <- if (is.function(s$rank)) s$rank(x) else s$rank
      if (isTRUE(s$sets_species)) {
        sp_now <- cur
      }
      if (isTRUE(s$reset_status)) {
        status_now <- "accepted"
      }
      if (!is.null(s$status)) {
        status_now <- if (is.function(s$status)) s$status(x) else s$status
      }
    }
    block[i] <- cur
    rank[i] <- rk
    status[i] <- if (rk %in% status_ranks) status_now else "accepted"
  }
  lines <- lines |> mutate(block = block, rank = rank, status = status)
  if (!is.null(post_blocks)) {
    lines <- post_blocks(lines)
  }

  # Form labels ("Typical form") head a description. Keep them as block-level
  # context and blank the label line so the description starts a new paragraph.
  form_context <- tibble(block = character(), form_context = character())
  if (!is.null(form_label_re)) {
    form_context <- lines |>
      filter(str_detect(t, form_label_re)) |>
      distinct(block, form_context = t)
    lines <- lines |> mutate(t = if_else(str_detect(t, form_label_re), "", t))
  }

  # Paragraph breaks: a section label; a line that starts a description right
  # after a citation; or a blank line after a sentence end (a page turn inside a
  # sentence does not break).
  paras <- lines |>
    filter(!drop, is.na(hdr), rank %notin% skip_ranks) |>
    group_by(block) |>
    mutate(
      prev_text = vctrs::vec_fill_missing(
        lag(if_else(t == "", NA_character_, t)),
        direction = "down"
      ),
      after_blank = lag(t, default = "") == "",
      desc_line = str_detect(t, desc_start_re) &
        coalesce(str_detect(prev_text, "\\.$|\\)\\.?$|^\\(.*\\)$|\\d$"), TRUE),
      new = row_number() == 1 |
        str_detect(t, sec_re) |
        desc_line |
        # "c." is "circa", not a sentence end (B. conoidea, Prance_2012_2)
        (after_blank &
          coalesce(str_detect(prev_text, "(?<!\\bc)\\.$|\\)$"), TRUE))
    ) |>
    filter(t != "") |>
    mutate(par = cumsum(new)) |>
    group_by(block, rank, status, par) |>
    summarise(
      # Lines ending in a hyphen join without a space (flora_line_sep()).
      # Line offsets and pages are kept so each clause traces to its own page.
      # The hyphen goes when the joined word occurs elsewhere in the treatment
      # ("coria- ceous"); otherwise it stays (a real compound, "elliptic-
      # oblong").
      sep = list(c(flora_line_sep(t), "")),
      t = list(flora_unhyphen_lines(t, vocab)),
      text = paste0(unlist(t), unlist(sep), collapse = ""),
      line_start = list(
        cumsum(c(1, head(nchar(unlist(t)) + nchar(unlist(sep)), -1)))
      ),
      line_pdf_page = list(pdf_page),
      line_printed_page = list(printed_page),
      .groups = "drop"
    ) |>
    select(-sep) |>
    mutate(
      section = str_match(text, sec_re)[, 2],
      label_len = coalesce(nchar(str_extract(text, sec_re)), 0L),
      text = str_remove(text, sec_re),
      pdf_page = map_int(line_pdf_page, 1),
      printed_page = map_int(line_printed_page, 1)
    )

  # Unlabelled paragraphs: before any section label and starting with a habit
  # or organ word -> Description; before that -> Nomenclature (author,
  # etymology, citations, types); after a label -> continuation of that section.
  paras |>
    group_by(block) |>
    mutate(
      seen_label = cumsum(!is.na(section)) > 0,
      in_desc = is.na(section) &
        !seen_label &
        cumsum(is.na(section) & str_detect(text, desc_start_re)) > 0 &
        (str_detect(text, desc_start_re) |
          !str_detect(lag(text, default = ""), "\\.$")),
      section = case_when(
        !is.na(section) ~ section,
        in_desc ~ "Description",
        !seen_label &
          cumsum(is.na(section) & str_detect(text, desc_start_re)) ==
            0 ~ "Nomenclature",
        !seen_label ~ "Unlabelled note",
        TRUE ~ NA_character_
      )
    ) |>
    fill(section) |>
    ungroup() |>
    select(-seen_label, -in_desc) |>
    left_join(form_context, by = "block")
}

# Drop the hyphen at the end of line k when the word it splits, joined with the
# start of line k + 1, is in `vocab` (lower-case words of the treatment).
flora_unhyphen_lines <- function(t, vocab) {
  if (length(t) < 2) {
    return(t)
  }
  nxt <- c(t[-1], NA_character_)
  head_w <- str_extract(t, "[A-Za-z]+(?=-$)")
  tail_w <- str_extract(nxt, "^[a-z]+(?![A-Za-z])")
  join <- !is.na(head_w) &
    !is.na(tail_w) &
    str_to_lower(paste0(head_w, tail_w)) %in% vocab
  if_else(join, str_remove(t, "-$"), t)
}

# Pages (pdf, printed) at a character position within one paragraph row, so a
# clause can be traced to its own page when a paragraph spans a page turn.
# `pos` indexes `text` as segmented (section label removed, before flora_norm()
# or other rewrites); a position before the first line falls on that line.
flora_page_at <- function(par_row, pos) {
  k <- max(c(1L, which(par_row$line_start[[1]] <= pos + par_row$label_len)))
  c(
    pdf = par_row$line_pdf_page[[1]][k],
    printed = par_row$line_printed_page[[1]][k]
  )
}

# Adds `pdf_page` and `printed_page` to the clause table of one paragraph
# (`cl$text`, in text order). `text` is the paragraph as split into clauses,
# `par_row` its row as segmented. Each clause is looked for after the one
# before it, so a short one ("glabrous") is not found on an earlier page.
# flora_norm() and a dataset's prep() change the length a little, so the place
# in `par_row` is estimated by scaling, then moved to the nearest copy of the
# clause: an estimate alone is wrong at the first words of a page. A copy more
# than 300 characters away is another clause.
flora_chunk_pages <- function(cl, text, par_row) {
  scale <- nchar(par_row$text) / max(nchar(text), 1)
  from <- 1L
  pages <- vector("list", nrow(cl))
  for (i in seq_len(nrow(cl))) {
    start <- fixed(str_sub(coalesce(cl$text[i], ""), 1, 25))
    hit <- str_locate(str_sub(text, from), start)[1, 1]
    from <- from + coalesce(hit, 1L) - 1L
    pos <- round(from * scale)
    copies <- str_locate_all(par_row$text, start)[[1]][, 1]
    copies <- copies[which(abs(copies - pos) <= 300)]
    if (length(copies)) {
      pos <- copies[which.min(abs(copies - pos))]
    }
    pages[[i]] <- flora_page_at(par_row, pos)
  }
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))
  cl
}

# Native species described only in a key ("Native species described only in a
# key" in SKILL.md) are scored like the numbered ones. Their annotations are
# kept as unmapped rows of raw/manual_rows.csv; this cuts them into paragraphs
# as flora_segment() returns them, to bind to `paras`. `from` is a regex for
# the first words of the description (NULL: the text opens with it), `until`
# one for the first words after it, such as the distribution (NULL: it runs to
# the end). The name and type before it are Nomenclature, the text after it
# Annotation. An annotation that does not match stops the script. All of it
# gets the page of its row: an annotation over a page turn needs its line_*
# columns set by the caller.
flora_key_paras <- function(manual, taxa, until = NULL, from = NULL) {
  rows <- manual[manual$taxon_name %in% taxa & is.na(manual$trait), ]
  # as in the segmented text
  text <- str_replace_all(
    rows$trait_value_raw,
    c("--" = "\u2013", "(?<=\\d) x (?=\\d)" = " \u00d7 ")
  )
  start <- if (is.null(from)) {
    rep(1L, nrow(rows))
  } else {
    str_locate(text, from)[, 1]
  }
  rest <- str_sub(text, start)
  end <- if (is.null(until)) nchar(rest) + 1L else str_locate(rest, until)[, 1]
  bad <- c(setdiff(taxa, rows$taxon_name), rows$taxon_name[is.na(start + end)])
  if (length(bad) || anyDuplicated(rows$taxon_name)) {
    stop("No single key annotation, or no match: ", toString(bad))
  }
  tibble(
    block = rows$taxon_name,
    rank = rows$taxon_rank,
    Nomenclature = str_sub(text, 1, start - 1L),
    Description = str_sub(rest, 1, end - 1L),
    Annotation = str_sub(rest, end),
    pdf_page = as.integer(rows$pdf_page),
    printed_page = as.integer(rows$printed_page)
  ) |>
    pivot_longer(
      c("Nomenclature", "Description", "Annotation"),
      names_to = "section",
      values_to = "text"
    ) |>
    mutate(
      text = str_squish(text),
      label_len = 0L,
      line_start = list(1),
      line_pdf_page = as.list(pdf_page),
      line_printed_page = as.list(printed_page)
    ) |>
    filter(text != "")
}

# The key line that leads to a species described only in a key ("The key line
# that leads to such a species" in SKILL.md): the rows of raw/manual_rows.csv
# whose section ends in "(lead)", in the columns of the parser's rows. Take them
# out of `manual` before flora_key_paras(), and bind them to the rows scored from
# the descriptions before flora_copy_down(), so that no genus or family value is
# copied over them.
flora_key_leads <- function(manual) {
  manual |>
    filter(str_ends(source_section, fixed("(lead)"))) |>
    transmute(
      block = taxon_name,
      rank = taxon_rank,
      cq = commonness_qualifier,
      pick(any_of("scoring_certainty")),
      entity_measured,
      trait,
      trait_value_raw,
      trait_value,
      trait_value_clean,
      value_type,
      unit,
      source_section,
      pdf_page = as.integer(pdf_page),
      printed_page = as.integer(printed_page),
      notes
    )
}
