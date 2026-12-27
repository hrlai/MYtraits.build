# Segment the Thymelaeaceae treatment (C.S. Tawan 2004, Tree Flora of Sabah
# and Sarawak vol. 5: 433--484). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Thymelaeaceae.pdf, the 2008 electronic
# version of the 2004 volume (L.G. Saw & B. Aslina), born-digital text. PDF
# pages 7--58 are printed pages 433--484 (printed = pdf + 426). PDF pages 12,
# 15, 18, 36, 45, 46, 51 and 56 are figure plates; their captions supply
# figure specimens only (raw/Tawan_2004_vouchers.csv).
#
# Six genera have headings. Drapetes, Enkleia and Linostoma are described only
# in the key to genera (pp. 435--436), three Wikstroemia species only in the
# key to species (pp. 479--480) and two varieties of Gonystylus affinis only
# in a key to varieties (pp. 452--453). Keys are skipped here; those taxa are
# in raw/manual_rows.csv and raw/taxon_flags.csv.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

genera <- c(
  "Aetoxylon",
  "Amyxa",
  "Aquilaria",
  "Gonystylus",
  "Phaleria",
  "Wikstroemia"
)
gen_re <- paste(genera, collapse = "|")
# the one species of its genus in Sabah and Sarawak: heading unnumbered
sole_species <- c("Aetoxylon sympetalum", "Amyxa pluricornis")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Thymelaeaceae.pdf",
  first_line_re = "^THYMELAEACEAE$",
  last_pdf_page = 58,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 5 \\(2004\\))?|",
    "THYMELAEACEAE \\(TAWAN\\))$"
  ),
  side_caption_re = "(?!x)x",
  drop_pages = c(12, 15, 18, 36, 45, 46, 51, 56),
  soft_hyphen = "-"
) |>
  mutate(
    # author lines under the family heading; section titles
    drop = drop |
      str_detect(
        t,
        paste0(
          "^(C\\.S\\. Tawan|Universiti Malaysia Sarawak, Kota.*|",
          "Incompletely known species)$"
        )
      )
  )

headers <- list(
  list(
    name = "family",
    re = "^THYMELAEACEAE$",
    rank = "family",
    block = \(x, sp) "Thymelaeaceae"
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
    name = "incomplete",
    re = paste0("^(\\d{1,2}\\. )?(", gen_re, ") sp\\. 1\\b"),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") sp\\. 1")),
    sets_species = TRUE
  ),
  list(
    name = "species",
    re = paste0(
      "^\\d{1,2}\\. (",
      gen_re,
      ") [a-zë-]+ ?(\\(|[A-Z])|^(",
      paste(sole_species, collapse = "|"),
      ") \\("
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-zë-]+")),
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = paste0(
    "^(Trees?|Treelets?|Shrubs?|Small|Medium|Medium-sized|Large|Erect)\\b"
  ),
  skip_ranks = c("key", "drop"),
  status_ranks = character()
)
