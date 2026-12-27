# Segment the Polygalaceae treatment (W.J.J.O. de Wilde & B.E.E. Duyfjes 2007,
# Tree Flora of Sabah and Sarawak vol. 6: 219--295). Run from the repository
# root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Polygalaceae.pdf, born-digital. PDF
# pages 7--83 are printed pages 219--295 (printed = pdf + 212). Fifteen of them
# are figure plates (dropped); their captions supply figure specimens only
# (raw/DeWilde_2007_vouchers.csv).
#
# Xanthophyllum has 51 numbered species and three unnamed ones (sp. A--C). The
# keys are skipped here: X. crassum (p. 226), four varieties (pp. 236, 254--255)
# and four genera (pp. 220--221) are described only in them. Those taxa are in
# raw/manual_rows.csv and raw/taxon_flags.csv.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Polygalaceae.pdf",
  first_line_re = "^POLYGALACEAE$",
  last_pdf_page = 83,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 6 \\(2007\\))?|",
    "POLYGALACEAE \\(DE WILDE & DUYFJES\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = c(25, 28, 31, 33, 37, 41, 44, 57, 61, 65, 67, 71, 72, 76, 81)
) |>
  mutate(
    # author lines (p. 219); page numbers set directly under the text
    drop = drop |
      str_detect(t, "^(W\\.J\\.J\\.O\\. De Wilde|National Herb|Leiden, )") |
      t == as.character(printed_page)
  ) |>
  # the page turn 238--240 after a full stop inside the description of X.
  # bicolor is not a paragraph break
  mutate(
    next_text = vctrs::vec_fill_missing(
      if_else(drop | t == "", NA, t),
      direction = "up"
    ),
    drop = drop |
      (t == "" &
        str_detect(
          coalesce(next_text, ""),
          "^Inflorescences nearly half as long as the leaves"
        ))
  )

headers <- list(
  list(
    name = "family",
    re = "^POLYGALACEAE$",
    rank = "family",
    block = \(x, sp) "Polygalaceae"
  ),
  list(
    name = "genus",
    re = "^XANTHOPHYLLUM Roxb",
    rank = "genus",
    block = \(x, sp) "Xanthophyllum"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "species",
    re = "^\\d+\\. Xanthophyllum ([a-z]+ \\(?[A-Z]|sp\\. [ABC])",
    rank = "species",
    block = \(x, sp) str_extract(x, "Xanthophyllum (sp\\. [ABC]|[a-z]+)"),
    sets_species = TRUE
  ),
  list(
    name = "subspecies",
    re = "^subsp\\. discolor$",
    rank = "subspecies",
    block = \(x, sp) paste(sp, "subsp. discolor")
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?)\\. ",
  desc_start_re = "^(Trees?|Treelets?|Shrubs?|Small|Big|Large|Medium)\\b",
  skip_ranks = "key",
  status_ranks = character()
) |>
  # an unlabelled paragraph after a labelled one is a note
  mutate(
    section = if_else(
      label_len == 0 &
        section %notin% c("Description", "Nomenclature", "Unlabelled note"),
      "Note",
      section
    )
  )
