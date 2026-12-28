# Segment the Davalliaceae treatment (H.P. Nooteboom 2013, Flora of Peninsular
# Malaysia Series I vol. 2: 73--96). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Davalliaceae.pdf, born-digital
# (assets/myflora_metadata.csv). PDF pages 1--6 are the volume front matter,
# pages 7--30 the treatment (printed 73--96, offset 66), page 31 the "PLATES"
# divider, pages 32--35 Plates 1--4 (printed 207--210; photographs with
# captions) and page 36 is blank. flora_layer_flags() flags only the front
# matter, the figure pages (pdf 16, 18, 24, 27), the short last page (pdf 30)
# and the plates; no bad glyphs and no page-number breaks inside the treatment.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/FPM/Davalliaceae.pdf"

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^37\\. DAVALLIACEAE$",
  last_pdf_page = 30,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|FERNS & LYCOPHYTES VOL\\. 2 \\(2013\\)|",
    "DAVALLIACEAE \\(NOOTEBOOM\\)|\\.)$"
  ),
  drop_pages = c(16, 18, 24, 27)
)

# D. denticulata and D. solida have one variety each here: the description sits
# under the variety heading. D. trichomanoides has a species description, a key
# and two varieties with their own treatments.
headers <- list(
  list(
    name = "family",
    re = "^37\\. DAVALLIACEAE$",
    rank = "family",
    block = \(x, sp) "Davalliaceae"
  ),
  list(
    name = "genus",
    re = "^DAVALLIA Sm\\.$",
    rank = "genus",
    block = \(x, sp) "Davallia"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  list(
    name = "species",
    re = "^\\d{1,2}\\. Davallia [a-z]+ ",
    rank = "species",
    block = \(x, sp) str_extract(x, "Davallia [a-z]+"),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = "^(12[ab]\\. )?var\\. (denticulata|solida|trichomanoides|lorrainii)\\b.*(Plate|Fig\\.)",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|Notes?|Uses|",
    "Vernacular names?|English name)\\. "
  ),
  # Genus "Epiphytic, lithophytic, ..."; species "Rhizome ..."; the varieties
  # of D. trichomanoides "Scales ...".
  desc_start_re = "^(Epiphytic|Rhizome|Scales)\\b"
)
