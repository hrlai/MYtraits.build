# Segment the Lecythidaceae treatment (G.T. Prance 2012, Flora of Peninsular
# Malaysia Series II vol. 3: 173--217). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Lecythidaceae.pdf, born-digital text.
# PDF pages 7--51 are printed pages 173--217 (printed = pdf + 166); pages 1--6
# are front matter and pages 52--59 the plates. The full-page figures (pdf 14,
# 15, 23, 27, 32, 38, 40, 46, 49) carry only a caption, dropped here.
#
# 3 genera, 28 species and 2 subspecies. B. rimata is printed as number 21, a
# misprint for 22. The keys are skipped; the two subspecies of B. acutangula
# also have their own treatments after the key to subspecies.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Lecythidaceae.pdf",
  first_line_re = "^LECYTHIDACEAE$",
  last_pdf_page = 51,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|SEED PLANTS VOL\\. 3 \\(2012\\)|",
    "LECYTHIDACEAE \\(PRANCE\\)|In collaboration with the National .*)$"
  ),
  caption_re = "^(Map \\d+\\.|Figure \\d+( \\(continued\\))?\\.)"
)
# flora_segment() reads "c." before a page turn as a sentence end (B. conoidea,
# "Bracts triangular, c. / 5 x 2 mm"): drop the blank lines after it.
kept <- which(!lines$drop & lines$t != "")
for (i in kept[str_detect(lines$t[kept], "\\bc\\.$")]) {
  lines$drop[seq(i, kept[kept > i][1])[-1] |> head(-1)] <- TRUE
}

headers <- list(
  list(
    name = "family",
    re = "^LECYTHIDACEAE$",
    rank = "family",
    block = \(x, sp) "Lecythidaceae"
  ),
  list(
    name = "genus",
    re = "^\\d\\. (BARRINGTONIA|CAREYA|PLANCHONIA) [A-Z]",
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{5,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  list(
    name = "species",
    re = "^(\\d{1,2}\\. (Barringtonia|Planchonia) [a-z]+ |Careya arborea Roxb)",
    rank = "species",
    block = \(x, sp) str_extract(x, "[A-Z][a-z]+ [a-z]+"),
    sets_species = TRUE
  ),
  list(
    name = "subspecies",
    re = "^1[ab]\\. subsp\\. [a-z]+",
    rank = "subspecies",
    block = \(x, sp) paste(sp, str_extract(x, "subsp\\. [a-z]+"))
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation [Ss]tatus|Ecology|Taxonom(?:y|ic note)|",
    "Notes?|Uses|Vernacular names?)\\. "
  ),
  desc_start_re = "^(Trees?|Treelet|Shrubs?|Small|Large)\\b"
)
