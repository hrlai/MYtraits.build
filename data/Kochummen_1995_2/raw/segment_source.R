# Segment the Celastraceae treatment (K.M. Kochummen 1995, Tree Flora of
# Sabah and Sarawak vol. 1: 107--154). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Celastraceae.pdf, 2007 electronic text
# (born-digital). PDF pages 7--54 are printed pages 107--154
# (printed = pdf + 100). PDF pages 10, 15, 16, 20, 26, 33, 43, 48, 51 and 52
# are figure plates (images, no caption in the text layer); their captions
# supply figure specimens only (raw/Kochummen_1995_2_vouchers.csv).
#
# 10 genera have headings. Five climbing genera (Celastrus, Maytenus,
# Reissantia, Loeseneriella, Salacia) are annotated only in the key to genera
# (pp. 108--109). Two keys to varieties (Kokoona littoralis p. 127,
# Microtropis grandifolia p. 142) hold the only text on five varieties. All
# keys are skipped here; those taxa are in raw/manual_rows.csv (habit of the
# genera, one unmapped annotation row each) and raw/taxon_flags.csv.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Celastraceae.pdf"
plate_pages <- c(10, 15, 16, 20, 26, 33, 43, 48, 51, 52)
genera <- c(
  "Bhesa",
  "Cassine",
  "Euonymus",
  "Glyptopetalum",
  "Kokoona",
  "Lophopetalum",
  "Microtropis",
  "Perrottetia",
  "Sarawakodendron",
  "Siphonodon"
)
gen_re <- paste(genera, collapse = "|")
# the one species of its genus in Sabah and Sarawak: heading unnumbered
sole_species <- c(
  "Cassine viburnifolia",
  "Perrottetia alpestris",
  "Sarawakodendron filamentosum",
  "Siphonodon celastrineus"
)

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^CELASTRACEAE$",
  last_pdf_page = 54,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 1 \\(1995\\))?|",
    "CELASTRACEAE \\(KOCHUMMEN\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
) |>
  mutate(
    # author address under the family heading (p. 107); a stray "S" (p. 154)
    drop = drop |
      str_detect(
        t,
        paste0(
          "^(K\\.M\\. Kochummen|Forest Research Institute Malaysia,|",
          "Kepong, Malaysia|S)$"
        )
      )
  )

headers <- list(
  list(
    name = "family",
    re = "^CELASTRACEAE$",
    rank = "family",
    block = \(x, sp) "Celastraceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d{1,2}\\. (", str_to_upper(gen_re), ") [A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  # one subspecies in Sabah and Sarawak: its description is the subspecies'
  list(
    name = "subspecies",
    re = "^subsp\\. philippinensis \\(",
    rank = "subspecies",
    block = \(x, sp) paste(sp, str_extract(x, "subsp\\. [a-z]+"))
  ),
  list(
    name = "species",
    re = paste0(
      "^\\d{1,2}\\. (",
      gen_re,
      ") [a-z-]+ ?(\\(|[A-Z])|^(",
      paste(sole_species, collapse = "|"),
      ") (\\(|[A-Z])"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z-]+")),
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
    "^(Trees?|Treelets?|Shrubs?|Small|Medium|Medium-sized|Emergent)\\b"
  ),
  skip_ranks = c("key", "drop"),
  status_ranks = character(),
  # the Ecology paragraph after the key to varieties of Kokoona littoralis
  # (p. 127) belongs to the species
  post_blocks = \(l) {
    back <- which(
      l$block == "KEY Key to varieties Kokoona littoralis" &
        str_detect(l$t, "^Ecology\\. ")
    )
    stopifnot(length(back) == 1)
    end <- max(which(l$block == l$block[back]))
    l$block[back:end] <- "Kokoona littoralis"
    l$rank[back:end] <- "species"
    l
  }
)

# Labelled paragraphs keep their section; an unlabelled paragraph after a
# label is a note.
paras <- paras |>
  mutate(
    section = case_when(
      label_len == 0 &
        section %notin% c("Description", "Nomenclature", "Unlabelled note") ~
        "Note",
      TRUE ~ section
    )
  )
