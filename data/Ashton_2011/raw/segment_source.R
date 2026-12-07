# Segment the Myrtaceae s.l. treatment (P.S. Ashton 2011, Tree Flora of Sabah
# and Sarawak vol. 7: 87--330). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Myrtaceae.pdf, born-digital text.
# PDF pages 8--250 are printed pages 87--330 (printed = pdf + 79 to pdf 45,
# pdf + 80 from pdf 46: the volume has no printed page 125, and the text runs
# on from p. 124 to p. 126). Figure pages carry only a caption ("Fig. 1. ...")
# under the image; captions are dropped here, as is Table 1 (pdf 50, species
# pairs) and the colour plates (pdf 252--256) outside the range. The text layer
# prints every multiplication sign as U+0001; flora_read_pdf_lines() reads it
# as "×".
#
# 14 genera, 197 named species and 8 unnamed Syzygium (sp. A--H). The key to
# tribes and genera prints genus descriptions of two exotic genera, Psidium
# (naturalised) and Eucalyptus (planted on trial); keys are skipped and their
# habit is scored by hand (raw/manual_rows.csv). Single-species genera have an
# unnumbered species heading. After Syzygium sp. H, two sections list names
# recorded from Borneo but not confirmed for Sabah and Sarawak, and names
# rejected for loss of types; they are segmented with those statuses.
#
# Infraspecific taxa (21 species with 2--3 subspecies or varieties; Melaleuca
# cajuputi with its one subspecies) are set out in a "Key to subspecies" or
# "Key to varieties" after the species description: the couplet lines are
# dropped, the subspecies or variety headings and the text after them are kept.
# That text is nomenclature, an unlabelled distribution and ecology, and
# sometimes a short description; the build script reads it.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Myrtaceae.pdf"
genera <- c(
  "Baeckea",
  "Decaspermum",
  "Eugenia",
  "Leptospermum",
  "Melaleuca",
  "Osbornia",
  "Rhodamnia",
  "Rhodomyrtus",
  "Seorsus",
  "Syzygium",
  "Tristaniopsis",
  "Uromyrtus",
  "Whiteodendron",
  "Xanthomyrtus"
)
gen_re <- paste(genera, collapse = "|")
# the one species of its genus in Sabah and Sarawak: heading unnumbered
sole_species <- c(
  "Baeckea frutescens",
  "Eugenia reinwardtiana",
  "Melaleuca cajuputi",
  "Osbornia octodonta",
  "Rhodomyrtus tomentosa",
  "Seorsus taxifolius",
  "Uromyrtus sarawakensis",
  "Whiteodendron moultonianum",
  "Xanthomyrtus flavida"
)
infra <- c(
  "cumingiana",
  "bankense",
  "perparvifolium",
  "barringtonioides",
  "quadrisepalum",
  "castaneum",
  "altecastaneum",
  "claviflorum",
  "tavaiense",
  "filiforme",
  "paraiense",
  "garcinifolium",
  "patentinervium",
  "kinabaluense",
  "exiguifolium",
  "polycladum",
  "nigricans",
  "phaeophyllum",
  "kihamense",
  "angustifolium",
  "pycnanthum",
  "racemosum",
  "calcimontanum",
  "urceolatum",
  "palembanicum",
  "kuchingense",
  "kinabaluensis",
  "silamensis",
  "merguensis",
  "tavaiensis",
  "microcarpa",
  "corymbosa",
  "whiteana",
  "monostemon",
  "taxifolia",
  "flavida",
  "moultonii"
)
infra_re <- paste0(
  "^(subsp|var)\\. (",
  paste(infra, collapse = "|"),
  ")( \\(| [A-Z]|$)"
)

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^MYRTACEAE s\\.l\\.$",
  last_pdf_page = 250,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 7 \\(2011\\))?|",
    "MYRTACEAE \\(ASHTON\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x"
)
table_first <- min(lines$line[str_detect(lines$t, "^Table 1\\. Ecologically")])
table_last <- min(lines$line[str_detect(lines$t, "^Leaves\\. The wealth")]) - 1
lines <- lines |>
  mutate(
    # a citation ending "[See Notes below.]" hides the description start
    # (S. leucocladum p. 194)
    t = str_remove(t, " \\[See Notes below\\.\\]$"),
    drop = drop |
      # author block under the family heading (p. 87)
      (pdf_page == 8 &
        !str_detect(t, "^MYRTACEAE s\\.l\\.$") &
        line < min(line[str_detect(t, "^De Jussieu, Gen\\. Pl\\.")])) |
      between(line, table_first, table_last)
  )

# Key couplets inside the keys to subspecies and varieties: a line with a dot
# leader and the lines of the same couplet before it (back to a sentence end,
# an infraspecific heading or the key heading). Headings and their text are
# kept.
region <- rep(FALSE, nrow(lines))
in_r <- FALSE
for (i in seq_len(nrow(lines))) {
  if (str_detect(lines$t[i], "^Key to (subspecies|varieties)")) {
    in_r <- TRUE
  }
  if (
    str_detect(
      lines$t[i],
      paste0("^\\d{1,3}\\. (", gen_re, ") [a-z-]+ |^\\d{1,2}\\. [A-Z]{5,} ")
    )
  ) {
    in_r <- FALSE
  }
  region[i] <- in_r
}
leader <- region & str_detect(lines$t, "…|\\.{4,}")
couplet <- leader
for (i in which(leader)) {
  j <- i - 1
  while (
    j > 0 &&
      region[j] &&
      (lines$drop[j] ||
        (lines$t[j] != "" &&
          !str_detect(lines$t[j], "[.)]$") &&
          !str_detect(lines$t[j], paste0(infra_re, "|^Key to "))))
  ) {
    if (!lines$drop[j]) {
      couplet[j] <- TRUE
    }
    j <- j - 1
  }
}
# a couplet whose first line ends a sentence ("Leaves ... obscure. Flower
# buds ...") is caught by the line before it: a couplet starts after a blank
# line, a heading or the key heading
lines$drop <- lines$drop | couplet

headers <- list(
  list(
    name = "family",
    re = "^MYRTACEAE s\\.l\\.$",
    rank = "family",
    block = \(x, sp) "Myrtaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d{1,2}\\. (", str_to_upper(gen_re), ") [A-Z(]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{5,}")),
    reset_status = TRUE
  ),
  list(
    name = "key",
    re = "^((Systematic|Field) )?[Kk]ey to ",
    rank = "key",
    block = \(x, sp) paste("KEY", x, sp)
  ),
  list(
    name = "unconfirmed",
    re = "^Syzygium species recorded from Borneo but not yet confirmed$",
    rank = "section",
    block = \(x, sp) "Syzygium not confirmed",
    status = "not confirmed in Sabah and Sarawak"
  ),
  list(
    name = "rejected",
    re = "^Names rejected by Merrill & Perry owing to loss of types$",
    rank = "section",
    block = \(x, sp) "Syzygium rejected names",
    status = "rejected name"
  ),
  list(
    name = "unnamed",
    re = "^17[1-8]\\. Syzygium sp\\. [A-H]\\.$",
    rank = "species",
    block = \(x, sp) str_extract(x, "Syzygium sp\\. [A-H]"),
    sets_species = TRUE,
    status = "unnamed species"
  ),
  list(
    name = "species",
    re = paste0(
      "^\\d{1,3}\\. (",
      gen_re,
      ") [a-z-]+ (\\(|[A-Z])|^(",
      paste(sole_species, collapse = "|"),
      ") (\\(|[A-Z])"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z-]+")),
    sets_species = TRUE
  ),
  list(
    name = "infra",
    re = infra_re,
    rank = \(x) if (str_detect(x, "^subsp")) "subspecies" else "variety",
    block = \(x, sp) {
      paste(sp, str_extract(x, "(subsp|var)\\. [a-z]+"))
    }
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution and ecology|Distribution|Distibution|Ecology|Uses?|",
    "Notes?|Vernacular names?)\\. "
  ),
  # the habit names the plant within the first words ("Leaning river bank
  # tree", "Main canopy or occasionally emergent tree", "A small tree")
  desc_start_re = paste0(
    "^((A |An )?[A-Z][A-Za-z ,-]{0,50}?\\b(trees?|shrubs?|treelets?|",
    "shrublets?)\\b|(Trees?|Treelets?|Shrubs?|Leaves|Twigs?|Bark)\\b)"
  ),
  skip_ranks = c("key", "drop"),
  status_ranks = c("species", "subspecies", "variety", "section")
)

# A description continued after a page or figure turn restarts with an organ
# word; an unlabelled paragraph that does not start one is a note (the
# unlabelled distribution and ecology of an infraspecific taxon). Labelled
# paragraphs keep their section. "Distibution" is a misprint.
desc_word <- paste0(
  "^(Bark|Twigs?|Leaves|Leaf|Inflorescences?|Flowers?|Fruits?|Seeds?|",
  "Parts|Indumentum|Living|Exposed|Young|Sapwood|Crown|Bole)\\b"
)
paras <- paras |>
  group_by(block) |>
  mutate(
    section = if_else(
      section == "Unlabelled note" &
        lag(section) %in% "Description" &
        str_detect(text, desc_word),
      "Description",
      section
    )
  ) |>
  ungroup() |>
  mutate(
    section = case_when(
      section == "Distibution" ~ "Distribution",
      label_len == 0 &
        section %notin% c("Description", "Nomenclature") ~
        "Note",
      TRUE ~ section
    )
  )
page_at <- flora_page_at
