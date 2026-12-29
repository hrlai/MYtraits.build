# Segment the Cucurbitaceae treatment (W.J.J.O. de Wilde & B.E.E. Duyfjes
# 2012, Flora of Peninsular Malaysia, Series II, vol. 3: 57--148). Run from the
# repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Cucurbitaceae.pdf, born-digital. PDF
# pages 7--98 are printed pages 57--148 (printed = pdf + 50); the colour plates
# after them have captions only. The figure and map captions are removed: they
# supply figure specimens only (raw/DeWilde_2012_vouchers.csv).
#
# 19 genera (1--19) and 30 species have headings. A genus with one species
# prints that heading without a number; three of these genera (Alsomitra,
# Bayabusua, Zanonia) have no description of their own ("Monotypic genus.").
# Seven species are described under the only infraspecific taxon found in
# Peninsular Malaysia; Scopellaria marginata has two varieties, each with its
# differences only. The keys are skipped: no native taxon is described only in
# a key.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

# pages with a figure and its caption only
figure_pages <- c(
  c(16, 17, 19, 20, 24, 27, 30, 33, 34, 37, 41, 45, 55, 58, 65, 69, 72, 76),
  c(80, 85, 88, 91, 95, 96)
)
genera <- c(
  "Alsomitra",
  "Bayabusua",
  "Coccinia",
  "Gymnopetalum",
  "Gynostemma",
  "Hodgsonia",
  "Kedrostis",
  "Luffa",
  "Melothria",
  "Momordica",
  "Mukia",
  "Neoachmandra",
  "Neoalsomitra",
  "Pilogyne",
  "Scopellaria",
  "Siraitia",
  "Solena",
  "Trichosanthes",
  "Zanonia"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Cucurbitaceae.pdf",
  first_line_re = "^CUCURBITACEAE$",
  last_pdf_page = 98,
  running_head_re = paste0(
    "^(SEED PLANTS VOL\\. 3 \\(2012\\)|CUCURBITACEAE \\(WILDE & DUYFJES\\)|",
    "FLORA OF PENINSULAR MALAYSIA)$"
  ),
  caption_re = "^Map \\d+\\. Distribution",
  # second lines of the map captions
  side_caption_re = paste0(
    "^((var\\. |subsp\\. )?(abbreviata|marginata|penangense|siamensis|",
    "heterophylla|quinquangulata|javanica|orientalis|pilosa)\\.|",
    "\\( ?\\) and T\\. pilosa.*)$"
  ),
  drop_pages = figure_pages
)
# Figure captions on pages that also hold text: from "Figure 7." to the end of
# "(Reproduced with permission from Fl. Thailand 9 (2008) 447.)"
is_caption <- function(t, dropped) {
  from <- which(str_detect(t, "^Figure \\d+\\.") & !dropped)
  to <- which(str_detect(t, "\\d\\.\\)$"))
  out <- rep(FALSE, length(t))
  for (i in from) {
    out[i:min(to[to >= i])] <- TRUE
  }
  out
}
caption <- is_caption(lines$t, lines$drop)
stopifnot(n_distinct(lines$pdf_page[caption]) == 7)
lines$drop <- lines$drop | caption

headers <- list(
  list(
    name = "family",
    re = "^CUCURBITACEAE$",
    rank = "family",
    block = \(x, sp) "Cucurbitaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d+\\. (", str_to_upper(gen_re), ") [(A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}")),
    reset_status = TRUE
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "infraspecific",
    # with a figure, plate or map number: names cited in the text have none
    re = paste0(
      "^([ab]\\. )?(var|subsp|forma)\\.? ",
      "(abbreviata|subangulata|marginata|penangense|siamensis|heterophylla|",
      "pilosa|javanica|orientalis).*(Map ?\\d+)$"
    ),
    rank = \(x) {
      case_when(
        str_detect(x, "^([ab]\\. )?var") ~ "variety",
        str_detect(x, "^subsp") ~ "subspecies",
        TRUE ~ "forma"
      )
    },
    block = \(x, sp) {
      # printed without spaces: "subsp. orientalisW.J.deWilde&Duyfjes"
      paste(sp, str_extract(x, "(var\\.|subsp\\.|forma) [a-z]+"))
    }
  ),
  list(
    name = "species",
    # a numbered heading, or that of the only species of a genus here
    re = paste0(
      "^\\d+\\. (",
      gen_re,
      ") [a-z]+ (\\(|[A-Z])|",
      "^(",
      gen_re,
      ") [a-z]+ .*(Map ?\\d+|Plate \\d+[A-Z](–[A-Z])?)$|",
      "^(Scopellaria marginata|Siraitia siamensis|Solena heterophylla|",
      "Zanonia indica) (\\(|[A-Z])[^,;]*$"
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
    "^(Annual|Climbers?|Climbing|Dioecious|Herbaceous|Monoecious|Monotypic|",
    "Occasionally|Plant|Slender|Leaves (?=usually angular|entire, ovate))\\b"
  )
)
