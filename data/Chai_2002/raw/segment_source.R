# Segment the Sapotaceae treatment (P.P.K. Chai & P.C. Yii 2002, Tree Flora of
# Sabah and Sarawak vol. 4: 203--345). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Sapotaceae.pdf, born-digital text.
# PDF pages 8--150 are printed pages 203--345 (printed = pdf + 195). The 31
# low-text PDF pages inside the treatment are figure plates carrying only a
# caption ("Fig. 1. ..."); they are dropped here and their captions supply
# figure specimens only (raw/Chai_2002_vouchers.csv).
#
# 11 genera, 118 native species. Single-species genera have an unnumbered
# species heading. Two introduced cultivated species are described inside the
# keys (Manilkara zapota in the key to genera, Chrysophyllum cainito in the key
# to Chrysophyllum species): each gets its own block with status "cultivated";
# the rest of the key is skipped. Isonandra lanceolata and Payena obscura have
# a species description and a "Key to varieties" whose varieties are described
# (Isonandra) or only distributed (Payena) inside the key: the couplet lines
# are dropped, the variety headings and their text are kept, and their
# unlabelled distribution and ecology lines get a label. "Incompletely known
# species" (Pouteria sp. 1, described) is segmented with that status.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Sapotaceae.pdf"
plate_pages <- c(
  14,
  17,
  19,
  22,
  24,
  37,
  42,
  45,
  52,
  56,
  58,
  60,
  63,
  67,
  71,
  75,
  84,
  85,
  87,
  109,
  112,
  122,
  124,
  126,
  127,
  129,
  138,
  140,
  144,
  146,
  150
)
genera <- c(
  "Aulandra",
  "Chrysophyllum",
  "Diploknema",
  "Eberhardtia",
  "Isonandra",
  "Madhuca",
  "Mimusops",
  "Palaquium",
  "Payena",
  "Pouteria",
  "Sarcosperma"
)
gen_re <- paste(genera, collapse = "|")
# the one species of its genus in Sabah and Sarawak: heading unnumbered
sole_species <- c(
  "Chrysophyllum roxburghii",
  "Diploknema sebifera",
  "Eberhardtia aurata",
  "Mimusops elengi",
  "Sarcosperma paniculatum"
)
varieties <- c("lanceolata", "gracilis", "havilandii", "obscura")

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^SAPOTACEAE$",
  last_pdf_page = 150,
  running_head_re = paste0(
    "^(TRee Flora of Sabah and Sarawak Vol\\. 4 \\(2002\\)|",
    "Tree Flora Of Sabah And Sarawak|SAPOTACEAE \\(CHAI & YII\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
) |>
  mutate(
    # authors, contributors and their addresses (footnotes) on p. 203
    drop = drop |
      (pdf_page == 8 &
        str_detect(
          t,
          paste0(
            "^(P\\.P\\.K\\. Chai1|With contributions|L\\.C\\.J\\. Julaihi1|",
            "M\\. Mohizah1|J\\.T\\. Pereira4|Sarawak Forestry Department, ",
            "Kuching|Forest Research Institute Malaysia \\(FRIM\\), Kepong, ",
            "Malaysia; 4|Malaysia\\.$)"
          )
        ))
  )

# Key couplets inside the keys to varieties: a line with a dot leader and the
# lines of the same couplet before it (back to a sentence end, a variety
# heading or the key heading). Variety headings and their text are kept.
region <- rep(FALSE, nrow(lines))
in_r <- FALSE
for (i in seq_len(nrow(lines))) {
  if (str_detect(lines$t[i], "^Key to varieties$")) {
    in_r <- TRUE
  }
  if (str_detect(lines$t[i], "^\\d{1,2}\\. [A-Z]{5,} [A-Z]")) {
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
          !str_detect(lines$t[j], "^var\\. |^Key to ")))
  ) {
    if (!lines$drop[j]) {
      couplet[j] <- TRUE
    }
    j <- j - 1
  }
}
lines$drop <- lines$drop | couplet

headers <- list(
  list(
    name = "family",
    re = "^SAPOTACEAE$",
    rank = "family",
    block = \(x, sp) "Sapotaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d{1,2}\\. (", str_to_upper(gen_re), ") [A-Z(]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{5,}")),
    reset_status = TRUE
  ),
  # the cultivated species described inside a key
  list(
    name = "cultivated",
    re = "^(Manilkara zapota \\(L\\.\\) P\\.Royen|C\\. cainito L\\.)$",
    rank = "species",
    block = \(x, sp) {
      if (str_detect(x, "^Manilkara")) {
        "Manilkara zapota"
      } else {
        "Chrysophyllum cainito"
      }
    },
    status = "cultivated"
  ),
  list(
    name = "key",
    re = "^Key to |^11\\. Inflorescences 1–many-flowered fascicles",
    rank = "key",
    block = \(x, sp) paste("KEY", x, sp)
  ),
  list(
    name = "incomplete",
    re = "^Incompletely known species$",
    rank = "section",
    block = \(x, sp) "Incompletely known species",
    status = "incompletely known"
  ),
  list(
    name = "species",
    re = paste0(
      "^\\d{1,2}\\. (",
      gen_re,
      ") [a-z-]+ (\\(|[A-Z])|^(",
      paste(sole_species, collapse = "|"),
      ") (\\(|[A-Z])"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z-]+")),
    sets_species = TRUE,
    # a species heading ends the status of a cultivated species before it
    reset_status = TRUE
  ),
  # the incompletely known species keeps the status of its section
  list(
    name = "unnamed",
    re = "^Pouteria sp\\. 1$",
    rank = "species",
    block = \(x, sp) "Pouteria sp. 1",
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = paste0("^var\\. (", paste(varieties, collapse = "|"), ")( \\(|$)"),
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

# Variety text inside the keys to varieties has no section labels
dist_start <- "^(Endemic to Borneo|Widespread\\. )"
eco_start <- "^In lowland to montane forest"

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = "^(Trees?|Treelets?|Shrubs?|Small|Large|Leaves)\\b",
  skip_ranks = c("key", "drop"),
  status_ranks = c("species", "variety", "section"),
  post_blocks = \(l) {
    l |>
      mutate(
        is_dist = rank == "variety" & !drop & str_detect(t, dist_start),
        is_eco = rank == "variety" & !drop & str_detect(t, eco_start),
        t = case_when(
          is_dist ~ paste("Distribution.", t),
          is_eco ~ paste("Ecology.", t),
          TRUE ~ t
        )
      ) |>
      select(-is_dist, -is_eco)
  }
)

# A description continued after a page turn restarts with an organ word;
# labelled paragraphs keep their section, an unlabelled paragraph after a
# label is a note.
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

# The cultivated species in keys state their origin inside the nomenclature
# paragraph ("Native of C America ..."): split it off as their Distribution.
paras <- paras |> mutate(ord = row_number())
native <- paras |>
  filter(section == "Nomenclature", str_detect(text, "\\bNative (of|to) "))
paras <- bind_rows(
  paras |>
    mutate(
      text = if_else(
        section == "Nomenclature",
        str_squish(str_remove(text, "\\bNative (of|to) .*$")),
        text
      )
    ),
  native |>
    mutate(
      text = str_extract(text, "\\bNative (of|to) .*$"),
      section = "Distribution",
      ord = ord + 0.5
    )
) |>
  arrange(ord) |>
  select(-ord)
page_at <- flora_page_at
