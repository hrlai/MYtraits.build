# Segment the Magnoliaceae treatment (H.P. Nooteboom 2012, Flora of Peninsular
# Malaysia Series II vol. 3: 219--247). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Magnoliaceae.pdf, born-digital
# (assets/myflora_metadata.csv). PDF pages 1--6 are the volume front matter,
# pages 7--35 the treatment (printed 219--247, offset 212), pages 36--43 the
# plates (printed 356--361; photographs). flora_layer_flags() flags only the
# front matter, the plates and the full-page Figures 1--4 (pdf 19, 22, 27, 29);
# no bad glyphs.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Magnoliaceae.pdf",
  first_line_re = "^MAGNOLIACEAE$",
  last_pdf_page = 35,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|SEED PLANTS VOL\\. 3 \\(2012\\)|",
    "MAGNOLIACEAE \\(NOOTEBOOM\\))$"
  )
)

headers <- list(
  list(
    name = "family",
    re = "^MAGNOLIACEAE$",
    rank = "family",
    block = \(x, sp) "Magnoliaceae"
  ),
  list(
    name = "genus",
    re = "^MAGNOLIA L\\.$",
    rank = "genus",
    block = \(x, sp) "Magnolia"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  list(
    name = "species",
    re = paste0(
      "^(\\d{1,2}[.] Magnolia [a-z]+ ([(]|Noot[.])|",
      "Magnolia ×alba [(]DC[.][)] Figlar\\s+Plate)"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, "Magnolia ×?[a-z]+"),
    sets_species = TRUE
  ),
  list(
    name = "cultivated",
    re = "^Cultivated Species$",
    rank = "section",
    block = \(x, sp) "Cultivated Species",
    status = "cultivated"
  ),
  list(
    name = "variety",
    # the only variety of M. macklottii is not numbered
    re = "^(3[ab]\\. var\\. [a-z]+|var\\. beccariana \\(A\\.Agostini\\) Noot)",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|Notes?|Uses|",
    "Vernacular names?)\\. "
  ),
  desc_start_re = "^(Small|Medium-sized|Big|Trees?)\\b"
) |>
  # the description of M. liliifera (p. 233) comes after its Taxonomy note
  mutate(
    section = if_else(
      block == "Magnolia liliifera" & str_detect(text, "^Medium-sized tree"),
      "Description",
      section
    )
  )
