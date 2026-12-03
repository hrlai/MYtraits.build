# Segment the Anacardiaceae treatment (K.M. Kochummen 1996, Tree Flora of
# Sabah and Sarawak vol. 2: 1--92). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Anacardiaceae.pdf, 2007 electronic
# text (born-digital). PDF pages 7--98 are printed pages 1--92
# (printed = pdf - 6). PDF pages 12, 14, 17, 21, 25, 27, 31, 37, 47, 57, 68,
# 72, 74, 77, 85, 92 and 95 are figure plates (low_text); their captions supply
# figure specimens only (raw/Kochummen_1996_vouchers.csv) and are dropped here.
# The layer prints a private-use U+F020 after many "x" signs; it is read as a
# space.
#
# 17 genera have headings. Pegia is annotated only in the key to genera
# (p. 4); its annotation is segmented as a genus block but scored by hand
# (habit, raw/manual_rows.csv). Three
# species are described inside a key to species: Mangifera pentandra and
# M. odorata (introduced, cultivated; pp. 34--35) and Rhus borneensis (p. 70).
# Their headings are kept as species blocks; the key couplet lines around them
# are dropped. Their distribution line has no label and is given one here.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Anacardiaceae.pdf"
plate_pages <- c(
  12,
  14,
  17,
  21,
  25,
  27,
  31,
  37,
  47,
  57,
  68,
  72,
  74,
  77,
  85,
  92,
  95
)
genera <- c(
  "Androtium",
  "Bouea",
  "Buchanania",
  "Campnosperma",
  "Dracontomelon",
  "Drimycarpus",
  "Gluta",
  "Koordersiodendron",
  "Mangifera",
  "Melanochyla",
  "Parishia",
  "Pentaspadon",
  "Pleiogynium",
  "Rhus",
  "Semecarpus",
  "Solenocarpus",
  "Swintonia"
)
gen_re <- paste(genera, collapse = "|")
# the one species of its genus in Sabah and Sarawak: heading unnumbered
sole_species <- c(
  "Androtium astylum",
  "Bouea oppositifolia",
  "Koordersiodendron pinnatum",
  "Pentaspadon motleyi",
  "Pleiogynium timorense",
  "Rhus nodosa",
  "Solenocarpus philippinensis"
)
# species described inside a key to species
key_species <- c(
  "Mangifera pentandra" = "^Mangifera pentandra Hook\\. f\\.$",
  "Mangifera odorata" = "^M\\. odorata Griff\\.$",
  "Rhus borneensis" = "^R\\. borneensis Stapf$"
)

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^ANACARDIACEAE$",
  last_pdf_page = 98,
  running_head_re = paste0(
    # one page (p. 90) prints the head without spaces
    "^(TREE ?FLORA ?OF ?SABAH ?AND ?SARAWAK( ?VOL\\. ?2 ?\\(1996\\))?|",
    "ANACARDIACEAE \\(KOCHUMMEN\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
) |>
  mutate(
    t = str_squish(str_replace_all(t, "\\x{F020}", " ")),
    # author address under the family heading (p. 1)
    drop = drop |
      str_detect(
        t,
        "^(K\\.M\\. Kochummen|Forest Research Institute Malaysia,|Kepong, Malaysia)$"
      )
  )

# Key couplets: a line with a dot leader and the lines of the same couplet
# before it (back to a blank line or a sentence end). Inside a key the
# in-key species headings and their text are kept.
region <- rep(FALSE, nrow(lines))
in_r <- FALSE
sp_hdr_re <- paste0(
  "^\\d{1,2}\\. (",
  gen_re,
  ") [a-z-]+ |^\\d{1,2}\\. [A-Z]{4,} |^(",
  paste(sole_species, collapse = "|"),
  ") "
)
for (i in seq_len(nrow(lines))) {
  if (str_detect(lines$t[i], "^Key to ")) {
    in_r <- TRUE
  }
  if (str_detect(lines$t[i], sp_hdr_re)) {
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
      !lines$drop[j] &&
      lines$t[j] != "" &&
      !str_detect(lines$t[j], "[.)]$|^Key to ") &&
      !str_detect(lines$t[j], paste(key_species, collapse = "|"))
  ) {
    couplet[j] <- TRUE
    j <- j - 1
  }
}
lines$drop <- lines$drop | couplet

headers <- list(
  list(
    name = "family",
    re = "^ANACARDIACEAE$",
    rank = "family",
    block = \(x, sp) "Anacardiaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d{1,2}\\. (", str_to_upper(gen_re), ") [A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}"))
  ),
  # annotated only in the key to genera (p. 4): a block of its own, scored by
  # hand
  list(
    name = "pegia",
    re = "^Pegia Colebr\\.$",
    rank = "genus",
    block = \(x, sp) "Pegia"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "key_species",
    re = paste(key_species, collapse = "|"),
    rank = "species",
    block = \(x, sp) {
      names(key_species)[str_detect(x, key_species)][1]
    },
    sets_species = TRUE
  ),
  list(
    name = "species",
    re = paste0(
      "^\\d{1,2}\\. (",
      gen_re,
      ") [a-z-]+ ?(\\(|[A-Z])|^(",
      paste(sole_species, collapse = "|"),
      ") (\\(|[A-Z])"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z-]+")),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = "^var\\. (maingayi|minor)( |$)",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

# In-key species and varieties: an unlabelled distribution line
dist_start <- paste0(
  "^(Endemic to |The species has never been found|Known from the Kuching|",
  "Distribution: as for)"
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy|",
    "Dermatitis|Other vernacular names?)[.:] "
  ),
  desc_start_re = paste0(
    "^(Trees?|Treelets?|Shrubs?|Small|Medium|Medium-sized|Large|Tall|",
    "Emergent|Big|Scandent|Woody|Dioecious)\\b"
  ),
  skip_ranks = c("key", "drop"),
  status_ranks = character(),
  post_blocks = \(l) {
    l |>
      group_by(block) |>
      mutate(
        prev = lag(t, default = ""),
        t = if_else(
          str_detect(t, dist_start) & str_detect(prev, "[.)]$|^var\\. "),
          paste("Distribution.", str_remove(t, "^Distribution: ")),
          t
        )
      ) |>
      ungroup() |>
      select(-prev)
  }
)

# Labelled paragraphs keep their section; an unlabelled paragraph after a
# label is a note. A description continued after a figure page restarts with
# an organ word.
paras <- paras |>
  group_by(block) |>
  mutate(
    section = if_else(
      section == "Unlabelled note" & lag(section) %in% "Description",
      "Description",
      section
    )
  ) |>
  ungroup() |>
  mutate(
    section = case_when(
      label_len == 0 &
        section %notin% c("Description", "Nomenclature", "Unlabelled note") ~
        "Note",
      TRUE ~ section
    )
  )
page_at <- flora_page_at

# A description broken by a page turn or a figure page mid-sentence (family
# p. 1--2, Swintonia acuta p. 88--90) is two paragraphs: join a Description
# paragraph to the next one of the same block when it does not end a
# sentence, keeping the line offsets for flora_page_at().
join_paras <- function(a, b) {
  off <- nchar(a$text) + 1L
  a$text <- paste(a$text, b$text)
  # line_start counts the label; flora_page_at() adds label_len back.
  a$line_start <- list(c(
    a$line_start[[1]],
    b$line_start[[1]] - b$label_len + off + a$label_len
  ))
  a$line_pdf_page <- list(c(a$line_pdf_page[[1]], b$line_pdf_page[[1]]))
  a$line_printed_page <- list(c(
    a$line_printed_page[[1]],
    b$line_printed_page[[1]]
  ))
  a
}
i <- 1L
while (i < nrow(paras)) {
  if (
    paras$section[i] == "Description" &&
      paras$section[i + 1] == "Description" &&
      paras$block[i] == paras$block[i + 1] &&
      !str_detect(paras$text[i], "\\.\\s*$")
  ) {
    paras[i, ] <- join_paras(paras[i, ], paras[i + 1, ])
    paras <- paras[-(i + 1), ]
  } else {
    i <- i + 1L
  }
}
