# Segment the Apocynaceae treatment (D.J. Middleton 2004, Tree Flora of Sabah
# and Sarawak vol. 5: 1--61). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Apocynaceae.pdf, born-digital. PDF
# pages 7--67 are printed pages 1--61 (printed = pdf - 6). PDF pages 22, 24,
# 32, 35, 38, 44, 50, 54, 61, 62 and 66 are figure plates; their captions
# supply figure specimens only (raw/Middleton_2004_vouchers.csv).
#
# 9 genera and 32 species have headings. The keys are skipped here: 23 genera
# (cultivated or climbing) and 3 species are described only in them, and the
# key to varieties of Kopsia pauciflora (p. 40) holds the only text on its two
# varieties. Those taxa are in raw/manual_rows.csv and raw/taxon_flags.csv.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

plate_pages <- c(22, 24, 32, 35, 38, 44, 50, 54, 61, 62, 66)
genera <- c(
  "Alstonia",
  "Cerbera",
  "Dyera",
  "Kibatalia",
  "Kopsia",
  "Ochrosia",
  "Rauvolfia",
  "Tabernaemontana",
  "Voacanga"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Apocynaceae.pdf",
  first_line_re = "^APOCYNACEAE$",
  last_pdf_page = 67,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 5 \\(2004\\))?|",
    "APOCYNACEAE \\(MIDDLETON\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
) |>
  mutate(
    # author lines and addresses (p. 1); preferred names under genus headings
    drop = drop |
      str_detect(
        t,
        paste0(
          "^(David J\\. Middleton|With contribution by|Kade Sidiyasa$|[¹²]|",
          "(pulai|jelutong) \\(preferred name\\)$)"
        )
      )
  ) |>
  # a page turn after a full stop inside two descriptions (pp. 41 and 59) is
  # not a paragraph break
  mutate(
    next_text = vctrs::vec_fill_missing(
      if_else(drop | t == "", NA, t),
      direction = "up"
    ),
    drop = drop |
      (t == "" &
        str_detect(
          coalesce(next_text, ""),
          "^(2 mm from corolla throat|Fruits fleshy, free)"
        ))
  )

headers <- list(
  list(
    name = "family",
    re = "^APOCYNACEAE$",
    rank = "family",
    block = \(x, sp) "Apocynaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d\\. (", str_to_upper(gen_re), ") [A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "species",
    re = paste0("^\\d\\. (", gen_re, ") [a-z]+ (\\(|[A-Z])"),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z]+")),
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|",
    "Taxonomy( and classification)?)\\. "
  ),
  desc_start_re = "^(Trees?|Treelets?|Shrubs?|Small|Big|Large|Medium)\\b",
  skip_ranks = "key",
  status_ranks = character()
) |>
  # an unlabelled paragraph after a labelled one is a note
  mutate(
    section = case_when(
      label_len == 0 &
        section %notin% c("Description", "Nomenclature", "Unlabelled note") ~
        "Note",
      TRUE ~ section
    )
  )
