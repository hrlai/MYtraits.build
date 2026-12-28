# Segment the Aquifoliaceae treatment (Susyn Andrews 2002, Tree Flora of Sabah
# and Sarawak vol. 4: 1--27). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Aquifoliaceae.pdf, born-digital text.
# PDF pages 8--34 are printed pages 1--27 (printed = pdf - 7). PDF pages 22, 27
# and 33 are figure plates; their captions supply figure specimens only
# (raw/Andrews_2002_vouchers.csv).
#
# One genus, Ilex, with 22 numbered species. Thirteen more species are
# described only in the key to species (pp. 3--9) and two varieties of I.
# spicata only in a key to varieties (pp. 23--24). Keys are skipped here; those
# taxa are in raw/manual_rows.csv and raw/taxon_flags.csv.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Aquifoliaceae.pdf",
  first_line_re = "^AQUIFOLIACEAE$",
  last_pdf_page = 34,
  running_head_re = paste0(
    "(?i)^(tree flora of sabah and sarawak( vol\\. 4 \\(2002\\))?|",
    "aquifoliaceae \\(andrews\\))$"
  ),
  side_caption_re = "(?!x)x",
  drop_pages = c(22, 27, 33)
) |>
  mutate(
    # not in the text layer on PDF pages 8--16
    printed_page = pdf_page - 7L,
    # author lines under the family heading
    drop = drop |
      str_detect(
        t,
        "^(Susyn Andrews|Royal Botanic Gardens, Kew,|England, United Kingdom)$"
      )
  )

headers <- list(
  list(
    name = "family",
    re = "^AQUIFOLIACEAE$",
    rank = "family",
    block = \(x, sp) "Aquifoliaceae"
  ),
  list(
    name = "genus",
    re = "^ILEX L\\.$",
    rank = "genus",
    block = \(x, sp) "Ilex"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "species",
    re = "^\\d{1,2}\\. Ilex [a-z]+ ",
    rank = "species",
    block = \(x, sp) str_extract(x, "Ilex [a-z]+"),
    sets_species = TRUE
  ),
  # the one variety with its own treatment
  list(
    name = "variety",
    re = "^var\\. ranauana S\\.Andrews$",
    rank = "variety",
    block = \(x, sp) paste(sp, "var. ranauana")
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = "^(Trees?|Shrubs?|Small tree|Erect shrub|Stiffly erect)\\b",
  skip_ranks = c("key", "drop"),
  status_ranks = character()
)
