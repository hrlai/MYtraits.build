# Segment the Aspleniaceae treatment (H.J. Beentje 2020, Flora of Peninsular
# Malaysia Series I vol. 3: 171--209). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Aspleniaceae.pdf, born-digital
# (assets/myflora_metadata.csv). PDF pages 1--6 are the volume front matter,
# pages 7--45 the treatment (printed 171--209, offset 164), page 46 the
# "PLATES" divider, pages 47--57 Plates 32--42 (printed 278--288; photographs
# with captions) and page 58 is blank. flora_layer_flags() flags only the front
# matter, the figure pages (pdf 18, 25, 36, 40) and the plates; no bad glyphs
# and no page-number breaks inside the treatment.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/FPM/Aspleniaceae.pdf"

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^28\\. ASPLENIACEAE$",
  last_pdf_page = 45,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|FERNS & LYCOPHYTES VOL\\. 3 \\(2020\\)|",
    "ASPLENIACEAE \\(BEENTJE\\))$"
  ),
  # second lines of the captions of Maps 8, 15 and 18
  side_caption_re = paste0(
    "^(var\\. musifolium\\.|subsp\\. malesicum\\.|",
    "and A\\. scolopendrioides \\(\u25b2\\)\\.)$"
  ),
  drop_pages = c(18, 25, 36, 40)
)

# A. nidus has a species description, a key and two varieties with headings of
# their own; A. phyllitidis has a species description and one subspecies.
headers <- list(
  list(
    name = "family",
    re = "^28\\. ASPLENIACEAE$",
    rank = "family",
    block = \(x, sp) "Aspleniaceae"
  ),
  list(
    name = "genus",
    re = "^ASPLENIUM L\\.$",
    rank = "genus",
    block = \(x, sp) "Asplenium"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  list(
    name = "species",
    re = "^\\d{1,2}\\. Asplenium [a-z]+ ",
    rank = "species",
    block = \(x, sp) str_extract(x, "Asplenium [a-z]+"),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = "^7[ab]\\. var\\. ",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  ),
  list(
    name = "subspecies",
    re = "^subsp\\. malesicum Holttum",
    rank = "subspecies",
    block = \(x, sp) paste(sp, str_extract(x, "subsp\\. [a-z]+"))
  ),
  list(
    name = "excluded",
    re = "^Excluded Taxa$",
    rank = "section",
    block = \(x, sp) "Excluded Taxa",
    status = "excluded"
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation [Ss]tatus|Ecology|Taxonomy|Notes?|Uses|",
    "Vernacular names?|English name)\\. "
  ),
  # Family "Epiphytic, lithophytic ..."; species "Epiphyte ...", "Lithophyte
  # ...", "Terrestrial, ..."; var. musifolium "Fronds 25 ..."; subsp. malesicum
  # "Rhizome scales ...". "Fronds in a tuft or closely" goes on with the
  # description of A. affine after a page turn (p. 175).
  desc_start_re = paste0(
    "^(Epiphytic, litho|Fronds in a tuft or closely|Epiphyte\\b(?! on)|Lithophyte\\b|",
    "Terrestrial, |Fronds 25|Rhizome scales longer)"
  )
)
