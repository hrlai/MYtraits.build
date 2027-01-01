# Segment the Labiatae treatment (G.L.C. Bramley et al. 2022, Flora of
# Peninsular Malaysia, Series II, vol. 9: 3--217). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Labiatae.pdf, born-digital. PDF pages
# 8--222 are printed pages 3--217 (printed = pdf - 5); the colour plates after
# them have captions only. The 44 figure pages hold a drawing and its caption:
# they and the map captions are removed, as they supply figure specimens only
# (raw/Bramley_2022_vouchers.csv).
#
# 33 genera (1--33) have headings. A genus with one species prints that heading
# without a number. Gomphostemma javanicum and Sphenodesme pentandra have
# varieties with their own headings; the only variety or subspecies of a species
# in the region has its name on a line of its own under the species name. The
# keys are skipped.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

# pages with a figure and its caption only
figure_pages <- c(
  c(17, 20, 22, 34, 46, 50, 52, 62, 65, 69, 76, 78, 80, 83, 88, 100, 105, 108),
  c(111, 114, 119, 121, 126, 130, 133, 136, 139, 143, 145, 148, 151, 157, 161),
  c(167, 169, 172, 175, 178, 182, 184, 192, 203, 210, 220)
)
genera <- c(
  "Acrymia",
  "Anisomeles",
  "Basilicum",
  "Callicarpa",
  "Clerodendrum",
  "Clinopodium",
  "Coleus",
  "Congea",
  "Cymaria",
  "Glossocarya",
  "Gmelina",
  "Gomphostemma",
  "Hyptis",
  "Isodon",
  "Leonurus",
  "Leucas",
  "Mesosphaerum",
  "Mosla",
  "Ocimum",
  "Orthosiphon",
  "Paraphlomis",
  "Peronema",
  "Petraeovitex",
  "Platostoma",
  "Pogostemon",
  "Premna",
  "Rotheca",
  "Salvia",
  "Scutellaria",
  "Sphenodesme",
  "Teijsmanniodendron",
  "Vitex",
  "Volkameria"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Labiatae.pdf",
  first_line_re = "^LABIATAE$",
  last_pdf_page = 222,
  running_head_re = paste0(
    "^(SEED PLANTS VOL\\. 9 \\(2022\\)|FLORA OF PENINSULAR MALAYSIA|",
    "LABIATAE \\(BRAMLEY et al\\.\\))$"
  ),
  # text can follow a map caption without a blank line
  caption_re = "(?!x)x",
  drop_pages = figure_pages
) |>
  mutate(
    t = str_replace_all(t, "\u2012", "\u2013"),
    # citations that end in a square bracket: the description after them starts
    # a new paragraph
    t = str_replace(t, "(speciosissimum|\\(2019\\)\\.)\\]$", "\\1].")
  )

# Addresses of the authors at the foot of p. 3
foot <- lines$pdf_page == 8 &
  lines$line >= min(lines$line[str_detect(lines$t, "^1Royal")])
lines$drop <- lines$drop | foot

# Map captions: one line, or two or three with the rest of the names.
map_1 <- which(str_detect(lines$t, "Map \\d+[ab]?\\. Distribution"))
stopifnot(length(map_1) == 74)
for (i in map_1) {
  lines$drop[i] <- TRUE
  j <- i + 1
  while (
    str_detect(
      lines$t[j],
      paste0(
        "^$|^(and )?(var|[A-Z])\\. [a-z]+( \\(.\\)|\\.)|^haematolasium \\(|",
        "^javanicum var\\. lacteum \\(|^simplicioides \\(|",
        "^Glossocarya mollis\\. Glossocarya"
      )
    )
  ) {
    lines$drop[j] <- TRUE
    j <- j + 1
  }
}

headers <- list(
  list(
    name = "family",
    re = "^LABIATAE$",
    rank = "family",
    block = \(x, sp) "Labiatae"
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
    name = "section",
    re = paste0(
      "^(EXCLUDED SPECIES|Excluded Species|Cultivated Species|",
      "Species Incompletely Known|Uncertain Status)$"
    ),
    rank = "section",
    block = \(x, sp) paste(x, sp),
    status = str_to_lower
  ),
  list(
    name = "infraspecific",
    # with a figure, map or plate number: names cited in the text have none
    re = paste0(
      "^(\\d[a-d]\\. )?(var|subsp)\\. [a-z]+.*(Fig\\.? |Map |Plate )\\d+|",
      "^1[ab]\\. var\\. "
    ),
    rank = \(x) if_else(str_detect(x, "var\\. "), "variety", "subspecies"),
    block = \(x, sp) paste(sp, str_extract(x, "(var|subsp)\\. [a-z]+"))
  ),
  list(
    name = "species",
    # a numbered heading, or that of the only species of a genus
    re = paste0(
      "^\\d+\\. (",
      gen_re,
      ") [a-z]+ (\\(|[A-Z])|",
      "^(",
      gen_re,
      ") [a-z]+ .*(Fig[.,] |Map |Plates? )\\d+.*$|",
      "^(Isodon lophanthoides|Orthosiphon aristatus|Scutellaria discolor|",
      "Ocimum (africanum|americanum|basilicum|gratissimum)|",
      "Sphenodesme microstylis|Anisomeles malabarica|Stachys sylvatica) ",
      "(\\(|L\\.|Lour|Colebr|C\\.B\\.)[^,]*$"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, "[A-Z][a-z]+ [a-z]+"),
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|Taxonomic note|",
    "Notes?|Uses?|(?:Vernacular|English) names?|Diagnosis)\\. "
  ),
  desc_start_re = paste0(
    "^(Small|Medium-sized|Large|A large|Long|Slender|Erect|Low|Bushy|Coarse|",
    "Trees?|Treelets?|Shrubs?|Shrublet|Shrubby|Subshrubs?|Undershrubs?|",
    "Herbs?|Herbaceous|Perennial|Annual|Unbranched|Little-branched|",
    "Short-lived|Climb(ing|ers?)|Straggling|Prostrate|Stout(?=,)|Woody|Scandent|Scrambling|Creeping|Decumbent|Lianas?|",
    "Rhizomatous|Robust|Sappy|Soft|Strongly|Weak|Leaves|Inflorescences?)\\b"
  )
) |>
  # A page turn, or a sentence that fills its line, does not end a description
  group_by(block) |>
  mutate(
    section = if_else(
      section == "Unlabelled note" &
        cumany(section == "Description") &
        status == "accepted",
      "Description",
      section
    ),
    # "Diagnosis." of a new variety, then its description
    section = if_else(
      section == "Diagnosis" & str_starts(text, "Unbranched"),
      "Description",
      section
    )
  ) |>
  ungroup()

join_description <- function(d) {
  if (nrow(d) == 1) {
    return(d)
  }
  offset <- c(0, cumsum(nchar(d$text) + 1))[seq_len(nrow(d))]
  out <- d[1, ]
  out$text <- paste(d$text, collapse = " ")
  out$line_start <- list(unlist(map2(d$line_start, offset, `+`)))
  out$line_pdf_page <- list(unlist(d$line_pdf_page))
  out$line_printed_page <- list(unlist(d$line_printed_page))
  out
}
paras <- bind_rows(
  filter(paras, section != "Description"),
  filter(paras, section == "Description") |>
    group_split(block) |>
    map_dfr(join_description)
) |>
  arrange(match(block, unique(paras$block)), par)
