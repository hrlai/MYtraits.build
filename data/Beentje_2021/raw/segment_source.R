# Segment the Compositae treatment (H.J. Beentje 2021, Flora of Peninsular
# Malaysia, Series II, vol. 8: 3--142). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Compositae.pdf, born-digital. PDF pages
# 12--151 are printed pages 3--142 (printed = pdf - 9); the pages before them
# are the front matter of the volume, those after them colour plates with
# captions only. Figure and map captions are removed: they supply figure
# specimens only (raw/Beentje_2021_vouchers.csv).
# The segments hold the family, 48 genera, 71 species, 1 subspecies and 2
# varieties; 119 of them have a description (Struchium only a taxonomic note;
# the species of Ainsliaea, Centratherum and Erechtites hieraciifolius are
# described under their one infraspecific taxon).
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

genera <- c(
  "Acmella",
  "Adenostemma",
  "Ageratina",
  "Ageratum",
  "Ainsliaea",
  "Artemisia",
  "Bidens",
  "Blumea",
  "Centipeda",
  "Centratherum",
  "Chromolaena",
  "Conyza",
  "Crassocephalum",
  "Dichrocephala",
  "Eclipta",
  "Elephantopus",
  "Eleutheranthera",
  "Emilia",
  "Enydra",
  "Epaltes",
  "Erechtites",
  "Erigeron",
  "Galinsoga",
  "Gnaphalium",
  "Grangea",
  "Gynura",
  "Launaea",
  "Microglossa",
  "Mikania",
  "Parthenium",
  "Pectis",
  "Pluchea",
  "Porophyllum",
  "Praxelis",
  "Pseudognaphalium",
  "Silybum",
  "Sonchus",
  "Sphaeranthus",
  "Sphagneticola",
  "Spilanthes",
  "Struchium",
  "Synedrella",
  "Taraxacum",
  "Tithonia",
  "Tridax",
  "Vernonia",
  "Wollastonia",
  "Youngia"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Compositae.pdf",
  first_line_re = "^COMPOSITAE$",
  last_pdf_page = 151,
  running_head_re = paste0(
    "^(SEED PLANTS VOL\\. 8 \\(2021\\)|COMPOSITAE \\(BEENTJE\\)|",
    "1\\. Compositae - 25-11-2020\\.indd.*)$"
  ),
  # no caption block: text can follow a caption without a blank line
  caption_re = "(?!x)x"
)

# Map captions of one line, or two when the name is broken ("Map 3.
# Distribution of Ainsliaea latifolia" / "var. latifolia.").
map_1 <- which(str_detect(lines$t, "^Map \\d+\\. Distribution"))
map_2 <- map_1[!str_detect(lines$t[map_1], "\\.$")] + 1
stopifnot(
  length(map_1) == 34,
  identical(
    lines$t[map_2],
    c("var. latifolia.", "luteo-album.", "calendulacea.")
  )
)
lines$drop[c(map_1, map_2)] <- TRUE

# Figure captions, from "Figure 9." to the bracket that closes the specimens
# ("Drawn by H.J. Beentje.)"), and the letters and scale bars of the figure.
from <- which(str_detect(lines$t, "^Figure \\d+\\."))
for (i in from) {
  to <- i + which(str_detect(lines$t[i + 0:9], "\\)\\.?$"))[1] - 1
  lines$drop[i:to] <- TRUE
}
is_label <- lines$pdf_page %in%
  lines$pdf_page[from] &
  str_detect(
    lines$t,
    paste0(
      "^((\\d+(\\.\\d+)? ?(mm|cm|µm)|5 mc|[A-K]i{0,2}|disc florets|ray florets|",
      "phyllaries)( |$))+$"
    )
  )
lines$drop <- lines$drop | is_label

headers <- list(
  list(
    name = "family",
    re = "^COMPOSITAE$",
    rank = "family",
    block = \(x, sp) "Compositae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d+\\. (", str_to_upper(gen_re), ") "),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}")),
    reset_status = TRUE
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "excluded",
    re = "^Excluded Species$",
    rank = "section",
    block = \(x, sp) paste("EXCLUDED after", sp),
    status = "excluded"
  ),
  list(
    # the only infraspecific taxon of a species here, on a line of its own
    name = "infraspecific",
    re = paste0(
      "^(var\\. latifolia|subsp\\. fruticosum \\(S\\.Vidal\\) Kirkman|",
      "var\\. cacaloides \\(Spreng\\.\\) Griseb\\.)$"
    ),
    rank = \(x) if_else(str_detect(x, "^var"), "variety", "subspecies"),
    block = \(x, sp) paste(sp, str_extract(x, "^(var|subsp)\\. [a-z]+"))
  ),
  list(
    name = "species",
    # a numbered heading, or that of the only species of a genus, which has no
    # number but a figure, plate or map
    re = paste0(
      "^\\d+\\. (",
      gen_re,
      ") [a-z-]+ [(A-Z]|",
      "^(",
      gen_re,
      ") [a-z-]+ [(A-Z].*(Fig[.,]|Map|Plates?) ?\\d+[0-9A-Z\u2013]*$|",
      "^‘Erigeron’ oreophilus Ridl\\.|^Taraxacum sp\\. agg\\."
    ),
    rank = "species",
    block = \(x, sp) {
      str_extract(
        x,
        paste0(
          "‘Erigeron’ oreophilus|Taraxacum sp\\. agg\\.|(",
          gen_re,
          ") [a-z-]+"
        )
      )
    },
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution(?: and ecology)?|Conservation status|Ecology|Uses?|",
    "Notes?|Vernacular names?|English names?|Specialist terms|",
    "Taxonomy)[.:] "
  ),
  desc_start_re = paste0(
    "^(A (?=scandent|slender|robust)|Annuals?|Aromatic|Biennial|Climbers?|Climbing|",
    "Coarse|Creepers?|Creeping|Decumbent|Erect|Glabrous|Herbaceous|Herbs?|",
    "Large|Lianas?|Low|Much branched|Perennial|Plants?|Prostrate|Rather|",
    "Robust|Rosette|Scandent|Scrambl(ing|er)|Short-lived|Shrubs?|Slender|",
    "Small|Spreading|Stout|Subshrubs?|",
    "Suffrutescent|Trees?|Weak|Woody)\\b"
  )
)
