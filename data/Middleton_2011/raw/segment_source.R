# Segment the Apocynaceae subfam. Apocynoideae treatment (D.J. Middleton 2011,
# Flora of Peninsular Malaysia, Series II, vol. 2: 114--206). Run from the
# repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/ApocynaceaeSubfamApocynoideae.pdf,
# born-digital. PDF pages 7--99 are printed pages 114--206 (printed = pdf +
# 107); the colour plates after them have captions only. The figure pages hold
# captions, which supply figure specimens only
# (raw/Middleton_2011_vouchers.csv).
#
# 21 genera (17--37) and 55 species have headings. Genera with one species
# print its heading without a number, and four of them ("Genus monotypic.")
# have no genus description. Wrightia pubescens has its description under
# "subsp. lanitii". Anodendron lanceolatum is "incompletely known" (p. 130).
# The keys are skipped: no taxon is described only in a key.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

figure_pages <- c(
  c(9, 11, 16, 18, 28, 30, 35, 38, 41, 45),
  c(50, 53, 60, 63, 70, 72, 78, 80, 88, 97)
)
genera <- c(
  "Aganosma",
  "Amphineurion",
  "Anodendron",
  "Beaumontia",
  "Chonemorpha",
  "Cleghornia",
  "Epigynum",
  "Eucorymbia",
  "Holarrhena",
  "Ichnocarpus",
  "Kibatalia",
  "Micrechites",
  "Parameria",
  "Parsonsia",
  "Pottsia",
  "Spirolobium",
  "Strophanthus",
  "Trachelospermum",
  "Urceola",
  "Vallariopsis",
  "Wrightia"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/ApocynaceaeSubfamApocynoideae.pdf",
  first_line_re = "^SUBFAM\\. APOCYNOIDEAE",
  last_pdf_page = 99,
  running_head_re = paste0(
    "^(SEED PLANTS VOL\\. 2 \\(2011\\)|APOCYNACEAE \\(MIDDLETON\\)|",
    "D\\.J\\. Middleton)$"
  ),
  caption_re = "^Map \\d+\\. Distribution",
  drop_pages = figure_pages
)

headers <- list(
  list(
    name = "family",
    re = "^SUBFAM\\. APOCYNOIDEAE",
    rank = "family",
    block = \(x, sp) "Apocynoideae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d\\d\\. (", str_to_upper(gen_re), ") [(A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}")),
    reset_status = TRUE
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "incomplete",
    re = "^Species incompletely known",
    rank = "section",
    block = \(x, sp) "incompletely known",
    status = "incompletely known"
  ),
  list(
    name = "excluded",
    re = "^Excluded Species",
    rank = "section",
    block = \(x, sp) "excluded",
    status = "excluded"
  ),
  list(
    name = "subspecies",
    re = "^subsp\\. lanitii \\(Blanco\\) Ngan Fig",
    rank = "subspecies",
    block = \(x, sp) paste(sp, "subsp. lanitii")
  ),
  list(
    name = "species",
    # a numbered heading, or one ending in its plate, figure or map number
    re = paste0(
      "^\\d\\. (",
      gen_re,
      ") [a-z]+ (\\(|[A-Z])|^(",
      gen_re,
      ") [a-z]+ .*(Map \\d+$)"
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
    "^(Trees?|Shrubs?|Shrubby|Small|Big|Large|Medium|Slender|Stout|Woody|",
    "Climbers?|Lianas?|Twining|Trailing|Stems|Branch(let)?s|Habit|Glabrous)\\b"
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
