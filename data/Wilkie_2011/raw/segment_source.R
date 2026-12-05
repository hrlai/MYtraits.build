# Segment the Sterculiaceae s.l. treatment (P. Wilkie & Berhaman A. 2011, Tree
# Flora of Sabah and Sarawak vol. 7: 331--407). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Sterculiaceae.pdf, born-digital text.
# PDF pages 8--84 are printed pages 331--407 (printed = pdf + 323). The 16
# low-text PDF pages inside the treatment are figure pages that carry only a
# caption ("Fig. 1. ..."); captions are dropped here. The colour plates (PDF
# 86--89, printed 424--426, captions in an unmapped font) are outside the range.
# The text layer prints every multiplication sign as U+0001; it is repaired in
# raw/source_fixes.csv.
#
# 11 genera, 48 species. The key to genera prints genus descriptions of Byttneria
# (climbers) and Abroma (shrubs), and the key to Melochia species a short
# account of M. corchorifolia (herbs or shrubs); keys are skipped here and
# those taxa get their habit by hand (raw/manual_rows.csv). Single-species
# genera have an unnumbered species heading. Sterculia coccinea and S. cordata
# are each described through their one variety in the region (var. coccinea,
# var. montana); S. rubiginosa has a full species description and a "Key to
# varieties" whose three varieties are described inside the key: the couplet
# lines are dropped, the variety headings and their text are kept, and their
# unlabelled distribution and ecology lines get a label. "Incompletely Known
# Species" (two Sterculia names, no description) is segmented with that status.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Sterculiaceae.pdf"
genera <- c(
  "Commersonia",
  "Firmiana",
  "Heritiera",
  "Kleinhovia",
  "Leptonychia",
  "Melochia",
  "Pterocymbium",
  "Pterospermum",
  "Pterygota",
  "Scaphium",
  "Sterculia"
)
gen_re <- paste(genera, collapse = "|")
# the one species of its genus in Sabah and Sarawak: heading unnumbered
sole_species <- c(
  "Commersonia bartramia",
  "Firmiana malayana",
  "Kleinhovia hospita",
  "Leptonychia caudata",
  "Melochia umbellata",
  "Pterygota horsfieldii"
)
varieties <- c("coccinea", "montana", "setistipula", "rubiginosa", "divaricata")

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^STERCULIACEAE s\\.l\\.$",
  last_pdf_page = 84,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 7 \\(2011\\))?|",
    "STERCULIACEAE \\(WILKIE & BERHAMAN\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x"
) |>
  mutate(
    # author block under the family heading (p. 331)
    drop = drop |
      (pdf_page == 8 &
        !str_detect(t, "^STERCULIACEAE s\\.l\\.$") &
        line < min(line[str_detect(t, "^Vent\\. ex Salisb\\.")]))
  )

# Key couplets inside the key to varieties of Sterculia rubiginosa: a line
# with a dot leader and the lines of the same couplet before it (back to a
# sentence end, a variety heading or the key heading). Variety headings and
# their text are kept.
region <- rep(FALSE, nrow(lines))
in_r <- FALSE
for (i in seq_len(nrow(lines))) {
  if (str_detect(lines$t[i], "^Key to varieties$")) {
    in_r <- TRUE
  }
  if (str_detect(lines$t[i], "^17\\. Sterculia scortechinii ")) {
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
    re = "^STERCULIACEAE s\\.l\\.$",
    rank = "family",
    block = \(x, sp) "Sterculiaceae"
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
    re = "^Key to ",
    rank = "key",
    block = \(x, sp) paste("KEY", x, sp)
  ),
  list(
    name = "incomplete",
    re = "^Incompletely Known Species$",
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
      ") (\\(|[A-Z])|^Sterculia (campaniflora|elmeri) [A-Z]"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z-]+")),
    sets_species = TRUE
  ),
  list(
    name = "variety",
    re = paste0("^var\\. (", paste(varieties, collapse = "|"), ")( \\(|$)"),
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

# Variety text inside the key to varieties has no section labels
dist_start <- "^(Peninsular Malaysia, Borneo and|Myanmar, Sumatra, Peninsular)"
eco_start <- "^In primary and secondary rain forest on dry land"

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = paste0(
    "^(Trees?|Treelets?|Shrubs?|Herbs|Small|Large|Medium|Medium-sized|",
    "Deciduous|Leaves|Stipules)\\b"
  ),
  skip_ranks = c("key", "drop"),
  status_ranks = c("species", "section"),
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
page_at <- flora_page_at
