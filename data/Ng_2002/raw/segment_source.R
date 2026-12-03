# Segment the Ebenaceae treatment (F.S.P. Ng 2002, Tree Flora of Sabah and
# Sarawak vol. 4: 29--100). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Ebenaceae.pdf, born-digital text.
# PDF pages 8--79 are printed pages 29--100 (printed = pdf + 21). PDF pages 22,
# 25, 32, 47, 53 and 59 are figure plates (low_text); their captions supply
# figure specimens only (raw/Ng_2002_vouchers.csv) and are dropped here. One
# genus, Diospyros, with 75 species. Varieties of six species are described
# inside a "Key to varieties" after the species description: the key couplet
# lines are dropped, the variety headings and their text are kept. Variety
# text has no section labels; a line that starts the distribution ("Endemic
# to Borneo", "In Borneo", "India, ...") is given a Distribution label.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Ebenaceae.pdf"
plate_pages <- c(22, 25, 32, 47, 53, 59)

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^EBENACEAE$",
  last_pdf_page = 79,
  running_head_re = paste0(
    "^(TRee Flora of Sabah and Sarawak Vol\\. 4 \\(2002\\)|",
    "Tree Flora Of Sabah And Sarawak|EBENACEAE \\(NG\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
) |>
  mutate(
    # author address under the family heading (p. 29)
    drop = drop |
      str_detect(
        t,
        "^(Francis S\\.P\\. Ng|Forest Research Institute Malaysia,|Kepong, Malaysia)$"
      )
  )

# Key couplets inside the keys to varieties: a line with a dot leader and the
# lines of the same couplet before it (back to a blank line or a sentence
# end). Variety headings and text are kept.
region <- rep(FALSE, nrow(lines))
in_r <- FALSE
for (i in seq_len(nrow(lines))) {
  if (str_detect(lines$t[i], "^Key to varieties$")) {
    in_r <- TRUE
  }
  if (str_detect(lines$t[i], "^\\d{1,2}\\. Diospyros |^EXCLUDED SPECIES$")) {
    in_r <- FALSE
  }
  region[i] <- in_r
}
leader <- region & str_detect(lines$t, "…|\\.{4,}")
couplet <- leader
for (i in which(leader)) {
  j <- i - 1
  while (
    j > 0 &&
      region[j] &&
      !lines$drop[j] &&
      lines$t[j] != "" &&
      !str_detect(lines$t[j], "[.)]$") &&
      !str_detect(lines$t[j], "^var\\. ")
  ) {
    couplet[j] <- TRUE
    j <- j - 1
  }
}
lines$drop <- lines$drop | couplet

headers <- list(
  list(
    name = "family",
    re = "^EBENACEAE$",
    rank = "family",
    block = \(x, sp) "Ebenaceae"
  ),
  list(
    name = "genus",
    re = "^DIOSPYROS L\\.$",
    rank = "genus",
    block = \(x, sp) "Diospyros"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "excluded",
    re = "^EXCLUDED SPECIES$",
    rank = "section",
    block = \(x, sp) "Excluded species",
    status = "excluded"
  ),
  list(
    name = "species",
    re = "^\\d{1,2}\\. Diospyros [a-z-]+ (\\(|[A-Z])",
    rank = "species",
    block = \(x, sp) str_extract(x, "Diospyros [a-z-]+"),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = "^var\\. [a-z]+( \\(| [A-Z]|$)",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

# Variety distribution and ecology lines have no label
dist_start <- paste0(
  "^(Endemic to Borneo|In Borneo|Distribution as the species|India, |",
  "Sumatra and Borneo|Peninsular Malaysia and Borneo|",
  "Sumatra, Peninsular Malaysia)"
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Other vernacular names|Timber|",
    "Reproductive biology|Taxonomy|Vernacular names?)\\. "
  ),
  desc_start_re = "^(Trees?|Treelets?|Small|Shrubs?|Dioecious)\\b",
  skip_ranks = c("key", "section", "drop"),
  status_ranks = character(),
  # "var. mirandae (Merr.) Bakh. in the Philippines; ..." in a Notes paragraph
  cancel_header = \(l) {
    str_detect(l$t, "^var\\. [a-z]+ .*\\bin the Philippines")
  },
  post_blocks = \(l) {
    l |>
      group_by(block) |>
      mutate(
        prev = lag(t, default = ""),
        t = if_else(
          rank == "variety" &
            str_detect(t, dist_start) &
            str_detect(prev, "[.)]$|^var\\. "),
          paste("Distribution.", t),
          t
        )
      ) |>
      ungroup() |>
      select(-prev)
  }
)

# The family statement ("A family of two genera ...") is not nomenclature.
# Labelled paragraphs keep their section; an unlabelled paragraph after a
# label is a note.
paras <- paras |>
  group_by(block) |>
  mutate(
    # a description continued after a page turn restarts with an organ word
    section = if_else(
      section == "Unlabelled note" & lag(section) %in% "Description",
      "Description",
      section
    )
  ) |>
  ungroup() |>
  mutate(
    section = case_when(
      rank == "family" & str_detect(text, "^A family") ~ "Note",
      label_len == 0 &
        section %notin% c("Description", "Nomenclature", "Unlabelled note") ~
        "Note",
      TRUE ~ section
    )
  )
page_at <- flora_page_at
