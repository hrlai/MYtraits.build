# Segment the Passifloraceae treatment (W.J.J.O. de Wilde & B.E.E. Duyfjes
# 2018, Flora of Peninsular Malaysia Series II vol. 7: 273--292). Run from the
# repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Passifloraceae.pdf, born-digital
# (assets/myflora_metadata.csv). PDF pages 1--6 are the volume front matter,
# pages 7--26 the treatment (printed 273--292, offset 266), pages 27--31 the
# plates (printed 295--309; photographs). flora_layer_flags() flags only the
# front matter, the plates and the full-page Figures 1--4 (pdf 14, 15, 19,
# 23); no bad glyphs.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Passifloraceae.pdf",
  first_line_re = "^PASSIFLORACEAE$",
  last_pdf_page = 26,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|SEED PLANTS VOL\\. 7 \\(2018\\)|",
    "PASSIFLORACEAE \\(DE WILDE & DUYFJES\\))$"
  )
)

genera <- "(Adenia|Paropsia|Passiflora)"
headers <- list(
  list(
    name = "family",
    re = "^PASSIFLORACEAE$",
    rank = "family",
    block = \(x, sp) "Passifloraceae"
  ),
  list(
    name = "genus",
    re = "^\\d\\. (ADENIA|PAROPSIA|PASSIFLORA) ",
    rank = "genus",
    block = \(x, sp) str_to_title(str_extract(x, "[A-Z]{5,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, coalesce(sp, ""))
  }),
  list(
    name = "species",
    re = paste0("^\\d\\. ", genera, " [a-z]+ "),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0(genera, " [a-z]+")),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = "^\\d[ab]\\. var\\. [a-z]+",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|Notes?|Uses|",
    "Vernacular names?|English names?)\\. "
  ),
  desc_start_re = "^(Climb(ing|ers?)|Trees or|Shrub or|Lamina)\\b"
)
