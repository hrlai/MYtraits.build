# Segment the Oleaceae treatment (R. Kiew 2002, Tree Flora of Sabah and Sarawak
# vol. 4: 129--168). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Oleaceae.pdf, born-digital text. PDF
# pages 8--47 are printed pages 129--168 (printed = pdf + 121). PDF pages 15,
# 23, 28, 31, 33, 39, 42, 44 and 46 are figure plates carrying only a caption;
# they are dropped here and their captions supply figure specimens only
# (raw/Kiew_2002_vouchers.csv).
#
# 4 genera and 30 numbered or sole species. The keys are skipped, except
# Chionanthus longipetalus (p. 132) and C. macrobotrys (p. 134), described in
# full only in the key to species. The climbing genera Jasminum and Myxopyrum
# are described only in the key to genera (p. 130): raw/manual_rows.csv.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

gen_re <- "Chionanthus|Ligustrum|Olea|Schrebera"

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Oleaceae.pdf",
  first_line_re = "^OLEACEAE$",
  last_pdf_page = 47,
  running_head_re = paste0(
    "^(TRee Flora of Sabah and Sarawak Vol\\. 4 \\(2002\\)|",
    "Tree Flora Of Sabah And Sarawak|OLEACEAE \\(KIEW\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = c(15, 23, 28, 31, 33, 39, 42, 44, 46)
) |>
  mutate(
    # the author and address under the family heading; a section title
    drop = drop |
      (pdf_page == 8 & str_detect(t, "^(Ruth Kiew|Singapore.*)$")) |
      t == "Incompletely known species",
    # the two species of the key have no section labels
    t = str_replace(
      t,
      "^(?=Endemic to Borneo\\. In Sabah, only known|Borneo and the Philippines\\. In Borneo)",
      "Distribution. "
    )
  )

headers <- list(
  list(
    name = "family",
    re = "^OLEACEAE$",
    rank = "family",
    block = \(x, sp) "Oleaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d\\. (", str_to_upper(gen_re), ") [A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}"))
  ),
  # the key goes on after each species described in it
  list(
    name = "key",
    re = "^Key to |^Tree 3–17 m\\. Leaf|^23\\. Panicle with",
    rank = "key",
    block = \(x, sp) paste("KEY", x)
  ),
  list(
    name = "key species",
    re = "^C\\. (longipetalus|macrobotrys) \\(Merr\\.\\) Kiew$",
    rank = "species",
    block = \(x, sp) {
      str_replace(str_extract(x, "^C\\. [a-z]+"), "C\\.", "Chionanthus")
    }
  ),
  list(
    name = "incomplete",
    re = "^\\d\\. Chionanthus sp\\. \\d$",
    rank = "species",
    block = \(x, sp) str_extract(x, "Chionanthus sp\\. \\d")
  ),
  list(
    name = "species",
    re = paste0(
      "^\\d{1,2}\\. (",
      gen_re,
      ") [a-z]+ (\\(|[A-Z])|^(Ligustrum glomeratum Blume|",
      "Schrebera kusnotoi Kosterm)"
    ),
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
    "Specimens examined)[.:] "
  ),
  desc_start_re = "^(Trees?|Shrubs?|Small tree|Twigs (round|white))\\b",
  skip_ranks = "key"
)
