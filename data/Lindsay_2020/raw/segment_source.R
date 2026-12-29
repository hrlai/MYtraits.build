# Segment the Adiantaceae treatment (S. Lindsay & D.J. Middleton 2020, Flora of
# Peninsular Malaysia Series I vol. 3: 113--155). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Adiantaceae.pdf, born-digital
# (assets/myflora_metadata.csv). PDF pages 1--6 are the volume front matter,
# pages 7--49 the treatment (printed 113--155, offset 106), page 50 the "PLATES"
# divider, pages 51--56 Plates 24--29 (printed 270--275, photographs with
# captions) and page 57 is blank. flora_layer_flags() flags only the front
# matter, the full-page Figures 1--4 (pdf 21, 29, 43, 49; their captions supply
# figure vouchers) and the plates; no bad glyphs and no page-number breaks.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Adiantaceae.pdf",
  first_line_re = "^24\\. ADIANTACEAE$",
  last_pdf_page = 48,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|FERNS & LYCOPHYTES VOL\\. 3 \\(2020\\)|",
    "ADIANTACEAE \\(LINDSAY & MIDDLETON\\))$"
  ),
  drop_pages = c(21, 29, 43)
)
# Second lines of the captions of maps that show two species
lines <- lines |> filter(!str_detect(t, "^and [AH]\\. [a-z]+ \\(\u25b2\\)"))

headers <- list(
  list(
    name = "family",
    re = "^24\\. ADIANTACEAE$",
    rank = "family",
    block = \(x, sp) "Adiantaceae"
  ),
  list(
    name = "genus",
    re = "^\\d\\. [A-Z]{8,} ",
    rank = "genus",
    block = \(x, sp) str_to_title(str_extract(x, "[A-Z]{8,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  # Vaginularia has one species and prints its heading without a number
  list(
    name = "species",
    re = paste0(
      "^(\\d{1,2}\\. (Adiantum|Antrophyum|Haplopteris) [a-z-]+|",
      "Vaginularia trichoidea F\u00e9e +Fig)"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, "[A-Z][a-z]+ [a-z-]+"),
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|Notes|Uses|",
    "English name)\\. "
  ),
  desc_start_re = "^(Terrestrial|Lithophytic|Epiphytic)\\b"
)
