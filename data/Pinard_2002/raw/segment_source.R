# Segment the Lecythidaceae treatment (M.A. Pinard 2002, Tree Flora of Sabah
# and Sarawak vol. 4: 101--128). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Lecythidaceae.pdf, born-digital text.
# PDF pages 8--35 are printed pages 101--128 (printed = pdf + 93). PDF pages
# 20, 25, 30 and 33 are figure plates carrying only a caption; they are dropped
# here and their captions supply figure specimens only
# (raw/Pinard_2002_vouchers.csv).
#
# 2 genera, 23 species. Barringtonia acutangula and B. gigantostachya have no
# description of their own: the one infraspecific taxon in the region (subsp.
# acutangula, var. megistophylla) carries it. The keys are skipped.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Lecythidaceae.pdf"
gen_re <- "Barringtonia|Planchonia"

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^LECYTHIDACEAE$",
  last_pdf_page = 35,
  running_head_re = paste0(
    "^(TRee Flora of Sabah and Sarawak Vol\\. 4 \\(2002\\)|",
    "Tree Flora Of Sabah And Sarawak|LECYTHIDACEAE \\(PINARD\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = c(20, 25, 30, 33)
) |>
  mutate(
    # the author and address under the family heading
    drop = drop |
      (pdf_page == 8 &
        str_detect(
          t,
          "^(Michelle A\\. Pinard|Department of Agriculture|Aberdeen, United)"
        ))
  )

headers <- list(
  list(
    name = "family",
    re = "^LECYTHIDACEAE$",
    rank = "family",
    block = \(x, sp) "Lecythidaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d\\. (", str_to_upper(gen_re), ") [A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{5,}"))
  ),
  list(
    name = "key",
    re = "^Key to ",
    rank = "key",
    block = \(x, sp) paste("KEY", x)
  ),
  list(
    name = "species",
    re = paste0("^\\d{1,2}\\. (", gen_re, ") [a-z]+ (\\(|[A-Z])"),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z]+")),
    sets_species = TRUE
  ),
  list(
    name = "subspecies",
    re = "^subsp\\. acutangula$",
    rank = "subspecies",
    block = \(x, sp) paste(sp, str_extract(x, "subsp\\. [a-z]+"))
  ),
  list(
    name = "variety",
    re = "^var\\. megistophylla \\(",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = "^(Trees?|Shrubs?|Small|Large)\\b",
  skip_ranks = "key"
)
