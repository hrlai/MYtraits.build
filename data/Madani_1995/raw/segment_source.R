# Segment the Rhizophoraceae treatment (L. Madani & K. M. Wong 1995, Tree Flora
# of Sabah and Sarawak vol. 1: 321--349). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Rhizophoraceae.pdf, the 2007 electronic
# version (retyped text). PDF pages 7--35 are printed pages 321--349 (printed =
# pdf + 314). Seven PDF pages are figure plates; their captions, read from the
# page images, supply figure specimens only (raw/Madani_1995_vouchers.csv).
#
# Seven genera and 18 named species. Gynotroches axillaris and Kandelia candel,
# alone in their genus, have headings without a number. Carallia sp. 1--5 are
# unnamed.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

genera <- c(
  "Bruguiera",
  "Carallia",
  "Ceriops",
  "Gynotroches",
  "Kandelia",
  "Pellacalyx",
  "Rhizophora"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Rhizophoraceae.pdf",
  first_line_re = "^RHIZOPHORACEAE$",
  last_pdf_page = 35,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 1 \\(1995\\))?|",
    "RHIZOPHORACEAE \\(MADANI & WONG\\))$"
  ),
  side_caption_re = "(?!x)x",
  drop_pages = c(13, 17, 23, 24, 26, 28, 32),
  soft_hyphen = "-"
) |>
  mutate(
    printed_page = pdf_page + 314L,
    # author lines under the family heading
    drop = drop |
      str_detect(
        t,
        paste0(
          "^(L\\. Madani & K\\.M\\. Wong|Forest Research Centre,|",
          "Sabah Forestry Department,|Sandakan, Malaysia)$"
        )
      )
  )

headers <- list(
  list(
    name = "family",
    re = "^RHIZOPHORACEAE$",
    rank = "family",
    block = \(x, sp) "Rhizophoraceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d\\. (", str_to_upper(gen_re), ") [A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{5,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "species",
    re = paste0(
      "^\\d\\. (",
      gen_re,
      ") ([a-z]+ (\\(|[A-Z])|sp\\. \\d$)|",
      "^(Gynotroches axillaris|Kandelia candel) (Blume|\\(L\\.\\))"
    ),
    rank = "species",
    block = \(x, sp) {
      str_extract(x, paste0("(", gen_re, ") (sp\\. \\d|[a-z]+)"))
    },
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = "^(Trees?|Shrub|Small|Medium-sized) ",
  skip_ranks = c("key", "drop"),
  status_ranks = character()
)
