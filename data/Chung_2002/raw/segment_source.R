# Segment the Proteaceae treatment (R. C. K. Chung 2002, Tree Flora of Sabah
# and Sarawak vol. 4: 169--201). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Proteaceae.pdf, born-digital text. PDF
# pages 8--40 are printed pages 169--201 (printed = pdf + 161). Eleven PDF
# pages are figure plates; their captions supply figure specimens only
# (raw/Chung_2002_vouchers.csv).
#
# Two genera, Helicia (13 numbered taxa, the last one "sp. A") and Heliciopsis
# (7). H. robusta and H. serrata are described under their one local variety.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Proteaceae.pdf",
  first_line_re = "^PROTEACEAE$",
  last_pdf_page = 40,
  running_head_re = paste0(
    "(?i)^(tree flora of sabah and sarawak( vol\\. 4 \\(2002\\))?|",
    "proteaceae \\(chung\\))$"
  ),
  side_caption_re = "(?!x)x",
  drop_pages = c(15, 17, 18, 20, 24, 27, 31, 33, 35, 37, 39)
) |>
  mutate(
    printed_page = pdf_page + 161L,
    # author lines under the family heading
    drop = drop |
      str_detect(
        t,
        "^(R\\.C\\.K\\. Chung|Forest Research Institute Malaysia,|Kepong, Malaysia)$"
      )
  )

headers <- list(
  list(
    name = "family",
    re = "^PROTEACEAE$",
    rank = "family",
    block = \(x, sp) "Proteaceae"
  ),
  list(
    name = "genus",
    re = "^\\d\\. (HELICIA|HELICIOPSIS) ",
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{5,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "species",
    re = "^\\d{1,2}\\. (Helicia|Heliciopsis) ([a-z]+ \\(?[A-Z]|sp\\. A$)",
    rank = "species",
    block = \(x, sp) str_extract(x, "Helici(a|opsis) (sp\\. A|[a-z]+)"),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = "^var\\. (robusta|serrata)$",
    rank = "variety",
    block = \(x, sp) paste(sp, x)
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = "^(Trees?|Treelet|Shrub|Small|Medium-sized)\\b",
  skip_ranks = c("key", "drop"),
  status_ranks = character()
)
