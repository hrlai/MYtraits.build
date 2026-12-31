# Segment the Apocynaceae subfam. Rauvolfioideae treatment (D.J. Middleton
# 2011, Flora of Peninsular Malaysia, Series II, vol. 2: 14--113). Run from the
# repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/ApocynaceaeSubfamRauvolfioideae.pdf,
# born-digital. PDF pages 7--106 are printed pages 14--113 (printed = pdf + 7);
# the colour plates after them have captions only. The figure pages hold
# captions, which supply figure specimens only
# (raw/Middleton_2011_2_vouchers.csv). PDF page 91 has a figure and text: its
# caption lines are removed.
#
# 16 genera (1--16) and 59 species have headings. Genera with one species print
# its heading without a number; all 16 genera have a description. Kopsia griffithii has
# two varieties with their own descriptions; Kopsia pauciflora is described
# under var. pauciflora, its only variety here. The keys are skipped: no taxon
# is described only in a key.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

figure_pages <- c(11, 27, 34, 40, 46, 49, 55, 65, 71, 75, 78, 82, 88, 99, 101)
genera <- c(
  "Allamanda",
  "Alstonia",
  "Alyxia",
  "Carissa",
  "Catharanthus",
  "Cerbera",
  "Chilocarpus",
  "Dyera",
  "Hunteria",
  "Kopsia",
  "Leuconotis",
  "Melodinus",
  "Ochrosia",
  "Rauvolfia",
  "Tabernaemontana",
  "Willughbeia"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/ApocynaceaeSubfamRauvolfioideae.pdf",
  first_line_re = "^SUBFAM\\. RAUVOLFIOIDEAE",
  last_pdf_page = 106,
  running_head_re = paste0(
    "^(SEED PLANTS VOL\\. 2 \\(2011\\)|APOCYNACEAE \\(MIDDLETON\\)|",
    "D\\.J\\. Middleton)$"
  ),
  caption_re = "^Map \\d+\\. Distribution",
  drop_pages = figure_pages
)
# the caption of Fig. 14, on a page that also holds text
p91 <- which(lines$pdf_page == 91)
caption_14 <- p91[
  seq_len(which(str_detect(lines$t[p91], "^\\(Reproduced with permission")))
]
stopifnot(sum(str_detect(lines$t[caption_14], "[a-z]")) == 3)
lines$drop[caption_14] <- TRUE

headers <- list(
  list(
    name = "family",
    re = "^SUBFAM\\. RAUVOLFIOIDEAE",
    rank = "family",
    block = \(x, sp) "Rauvolfioideae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d+\\. (", str_to_upper(gen_re), ") [(A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}")),
    reset_status = TRUE
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "variety",
    re = "^(4[ab]\\. )?var\\. (griffithii|pubescens|pauciflora) .*Map \\d+$",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  ),
  list(
    name = "species",
    # a numbered heading, or that of the only species of a genus
    re = paste0(
      "^\\d+\\. (",
      gen_re,
      ") [a-z]+ (\\(|[A-Z])|",
      "^(Allamanda cathartica L\\.$|Carissa spinarum L\\.$|",
      "Catharanthus roseus .*Plate 6A$|",
      "(Dyera costulata|Hunteria zeylanica|Ochrosia oppositifolia) .*Map \\d+$)"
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
    "^(Distribution|Conservation status|Ecology|Uses?|Notes?|",
    "Vernacular names?|English names?|Taxonomy)\\. "
  ),
  desc_start_re = paste0(
    "^(Trees?|Treelets?|Shrubs?|Small|Large|Woody|Climbers?|Scandent|Ground|",
    "Emergent|Erect|Stems|Height)\\b"
  )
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
