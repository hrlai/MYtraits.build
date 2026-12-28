# Segment the Grammitidaceae treatment (B.S. Parris 2010, Flora of Peninsular
# Malaysia Series I vol. 1: 131--206). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/PolypodiaceaeSubfamGrammitidoideae.pdf,
# born-digital (assets/myflora_metadata.csv). PDF pages 1--6 are the volume
# front matter, pages 7--82 the treatment (printed 131--206, offset 124), page
# 83 the "PLATES" divider and pages 84--90 Plates 12--18 (printed 228--234,
# photographs with captions only); page 91 is blank. flora_layer_flags() flags
# the front matter, the plates, the full-page Figures 1--12 (low text; their
# captions supply figure vouchers) and pdf 82, the short last page. No bad
# glyphs and no page-number breaks inside the treatment.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/PolypodiaceaeSubfamGrammitidoideae.pdf",
  first_line_re = "^40\\. GRAMMITIDACEAE$",
  last_pdf_page = 82,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|FERNS & LYCOPHYTES VOL\\. 1 \\(2010\\)|",
    "GRAMMITIDACEAE \\(PARRIS\\))$"
  )
)

headers <- list(
  list(
    name = "family",
    re = "^40\\. GRAMMITIDACEAE$",
    rank = "family",
    block = \(x, sp) "Grammitidaceae"
  ),
  list(
    name = "genus",
    re = "^\\d{1,2}\\. [A-Z]{8,} ",
    rank = "genus",
    block = \(x, sp) str_to_title(str_extract(x, "[A-Z]{8,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  # Themelium has one species and prints its heading without a number.
  list(
    name = "species",
    re = "^(\\d{1,2}\\. [A-Z][a-z]{7,} [a-z-]+|Themelium tenuisectum) \\(?[A-Z]",
    rank = "species",
    block = \(x, sp) str_extract(x, "[A-Z][a-z]{7,} [a-z-]+"),
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|",
    "Chromosome number)\\. "
  ),
  desc_start_re = paste0(
    "^(Usually small|Rhizomes?|Phyllopodia|Stipes|Laminae)\\b"
  )
)
