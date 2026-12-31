# Segment the Convolvulaceae treatment (G.W. Staples & S. Syahida-Emiza 2015,
# Flora of Peninsular Malaysia, Series II, vol. 5: 55--198). Run from the
# repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Convolvulaceae.pdf, born-digital. PDF
# pages 8--151 are printed pages 55--198 (printed = pdf + 47); the colour plates
# after them have captions only. The figure and map captions are removed: they
# supply figure specimens only (raw/Staples_2015_vouchers.csv).
#
# 16 genera (1--16) and 79 species have headings, three of them unnamed
# (Argyreia sp. A, Erycibe sp. A and sp. B). A genus with one species prints
# that heading without a number; all 16 genera have a description. Argyreia
# reticulata, Erycibe tomentosa and Neuropeltis maingayi have two varieties each,
# with their own descriptions; Erycibe praecipua and Ipomoea carnea have one
# subspecies each. The keys are skipped: no native taxon is described only in a
# key.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

# pages with a figure and its caption only
figure_pages <- c(
  c(12, 19, 21, 25, 31, 33, 39, 44, 51, 60, 64, 66, 68, 72, 81, 87, 91),
  c(103, 120, 137, 143, 148, 150)
)
genera <- c(
  "Aniseia",
  "Argyreia",
  "Bonamia",
  "Cuscuta",
  "Erycibe",
  "Evolvulus",
  "Hewittia",
  "Ipomoea",
  "Jacquemontia",
  "Lepistemon",
  "Merremia",
  "Neuropeltis",
  "Operculina",
  "Stictocardia",
  "Tridynamia",
  "Xenostegia"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Convolvulaceae.pdf",
  first_line_re = "^CONVOLVULACEAE$",
  last_pdf_page = 151,
  # the misspelling is the running head's own
  running_head_re = paste0(
    "^(SEED PLANTS VOL\\. 5 \\(2015\\)|FLORA OF PENINSULAR MALAYSIA|",
    "CONVOLVULACEACE \\(STAPLES & SYAHIDA-EMIZA\\)|G\\.W\\. Staples|",
    "Singapore Botanic Gardens,|Singapore|&|S\\. Syahida-Emiza|",
    "Forest Research Institute Malaysia,|Kepong, Malaysia|\\(Erycibe\\)|",
    "Dodder|Morning Glory)$"
  ),
  # no caption block: text can follow a caption without a blank line
  caption_re = "(?!x)x",
  drop_pages = figure_pages
)

# Map captions of one or two lines. The second line has the map symbols, or
# only the rest of the name.
map_1 <- which(str_detect(lines$t, "^Map \\d+\\. Distribution") & !lines$drop)
map_2 <- map_1[!str_detect(lines$t[map_1], "(?<!var)\\.$")]
rest <- map_int(map_2, \(i) i + which(lines$t[-seq_len(i)] != "")[1])
stopifnot(
  length(map_1) == 49,
  str_detect(
    lines$t[rest],
    "^([A-Z]\\. [a-z]+|var\\.|subsp\\.|and|tomentosa|Erycibe sp\\. B) ?.*\\.$"
  ),
  nchar(lines$t[rest]) < 55
)
lines$drop[c(map_1, rest)] <- TRUE

# Figure captions on pages that also hold text: from "Figure 9." to the end of
# "(Reproduced with permission from Fl. Malesiana 1, 4 (1953) 397.)", and the
# letters and scale bars of the figure above it.
from <- which(str_detect(lines$t, "^Figure \\d+\\.") & !lines$drop)
for (i in from) {
  to <- i + which(str_detect(lines$t[i + 0:9], "\\)\\.?\\)$|\\.\\)$"))[1] - 1
  lines$drop[i:to] <- TRUE
}
is_label <- lines$pdf_page %in%
  lines$pdf_page[from] &
  str_detect(
    lines$t,
    paste0(
      "^((\\d+(\\.\\d+)? ?(mm|cm)|[A-K]( ?\\((i|v)+\\))?)",
      "( |$))+$"
    )
  )
lines$drop <- lines$drop | is_label

headers <- list(
  list(
    name = "family",
    re = "^CONVOLVULACEAE$",
    rank = "family",
    block = \(x, sp) "Convolvulaceae"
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
    # with a figure, plate or map number, except var. reticulata: names cited
    # in the text have none
    re = paste0(
      "^((\\d+[ab]\\. )?(var|subsp)\\. [a-z]+.*(Map|Plate) ?\\d+[A-Z]?$|",
      "\\d+[ab]\\. var\\. |",
      "subsp\\. praecipua Fig)"
    ),
    rank = \(x) if_else(str_detect(x, "var\\. "), "variety", "subspecies"),
    block = \(x, sp) paste(sp, str_extract(x, "(var|subsp)\\. [a-z]+"))
  ),
  list(
    name = "species",
    # a numbered heading, or that of the only species of a genus here
    re = paste0(
      "^\\d+\\. (",
      gen_re,
      ") (sp\\. [AB]\\b|[a-z-]+ (\\(|[A-Z]))|",
      "^(",
      gen_re,
      ") [a-z]+ .*Plates? \\d+[A-D].*$"
    ),
    rank = "species",
    block = \(x, sp) {
      str_extract(x, paste0("(", gen_re, ") (sp\\. [AB]|[a-z-]+)"))
    },
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution(?: and ecology)?|Conservation status|Ecology|Uses?|",
    "Notes?|Vernacular names?|English names?|Taxonomy)[.:] "
  ),
  # the last lines of a key to varieties are not headings
  ignore_header = \(h, x, rk) {
    h == "infraspecific" && rk == "key" && str_detect(x, "var\\. [a-z]+$")
  },
  desc_start_re = paste0(
    "^(A (?=scandent|slender|robust)|Annual|Climbers?|Creepers?|Differing|",
    "Erect|Herbaceous|Herbs?|Large|Lianas?|Massive|Parasitic|Perennial|",
    "Prostrate|Scandent|Shrubs?|Slender|Small to large|Twiners?|",
    "Twining|Woody|Stems(?= (twining or|thin))|",
    # subsp. praecipua and the varieties of Neuropeltis maingayi
    "Leaves(?=: petioles terete, 5–10 mm| underneath))\\b"
  )
)
