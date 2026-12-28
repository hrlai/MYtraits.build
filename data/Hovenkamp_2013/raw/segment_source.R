# Segment the Polypodiaceae treatment (P.H. Hovenkamp 2013, Flora of
# Peninsular Malaysia Series I vol. 2: 97--198). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Polypodiaceae.pdf, born-digital
# (assets/myflora_metadata.csv). PDF pages 1--6 are the volume front matter,
# pages 7--108 the treatment (printed 97--198, offset 90), page 109 the
# "PLATES" divider, pages 110--125 the plates (printed 219--234; photographs
# and captions only) and page 126 is blank. flora_layer_flags() flags the front
# matter, figure-only pages, the plates and pdf 63, whose page number and
# running heads share lines (printed page 153).
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/FPM/Polypodiaceae.pdf"

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^39\\. POLYPODIACEAE$",
  last_pdf_page = 108,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|",
    "(FERNS & LYCOPHYTES VOL\\. 2 \\(2013\\)\\s*)?",
    "(POLYPODIACEAE \\(HOVENKAMP\\))?)$"
  )
)
# The page is the PDF page plus 90 throughout (pdf 63 prints 153 and 154).
lines$printed_page <- as.integer(lines$pdf_page + 90L)

# Species of a genus with one species have a heading with no number.
single_re <- paste0(
  "^(Christiopteris tricuspis|Lemmaphyllum accedens|Lepisorus longifolius|",
  "Thylacopteris papillosa) \\("
)
genera <- paste0(
  "(Aglaomorpha|Belvisia|Drynaria|Goniophlebium|Lecanopteris|Leptochilus|",
  "Microsorum|Platycerium|Pyrrosia|Selliguea)"
)

headers <- list(
  list(
    name = "family",
    re = "^39\\. POLYPODIACEAE$",
    rank = "family",
    block = \(x, sp) "Polypodiaceae"
  ),
  list(
    name = "genus",
    re = "^\\d{1,2}\\. [A-Z]{6,} [A-Z(]",
    rank = "genus",
    block = \(x, sp) str_to_title(str_extract(x, "[A-Z]{6,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  list(
    name = "species",
    re = paste0("^\\d{1,2}\\. ", genera, " [a-z-]+ \\("),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0(genera, " [a-z-]+")),
    sets_species = TRUE
  ),
  list(
    name = "species_author",
    re = paste0("^\\d{1,2}\\. ", genera, " [a-z-]+ ([A-Z]|de Jonch)"),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0(genera, " [a-z-]+")),
    sets_species = TRUE
  ),
  list(
    name = "single_species",
    re = single_re,
    rank = "species",
    block = \(x, sp) str_extract(x, "^[A-Z][a-z]+ [a-z]+"),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = paste0(
      "^(3[ab]\\. ?)?var\\. ",
      "(mucronata|validinervis|macrophyllus|pedunculatus)\\b.*(Fig\\.|Map) "
    ),
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|Notes?|Uses|",
    "Vernacular names?|English names?|Engish name)\\. "
  ),
  desc_start_re = paste0(
    "^(Ferns herbaceous|Epiphytes?|Epiphytic|Terrestrial|Usually|Pendent|",
    "Large|Massive|Small|Medium|Moderate|Rhizomes?|Fronds)\\b"
  )
)
