# Segment the Lamiaceae s.l. treatment (G.L.C. Bramley et al. 2011, Tree Flora
# of Sabah and Sarawak vol. 7: 1--86). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Lamiaceae.pdf, born-digital. PDF pages
# 8--93 are printed pages 1--86 (printed = pdf - 7). The 13 figure pages below
# carry only a caption; captions supply figure specimens
# (raw/Bramley_2011_vouchers.csv). Colour plates (PDF 94--97, printed 415--418)
# are outside the range. The text layer prints the multiplication sign, and a
# few en dashes, as U+0001; the dashes are repaired in raw/source_fixes.csv.
#
# 6 genera and 51 species have headings. The keys are skipped here: 22 genera
# (herbs and climbers) and 9 species are described only in them (see
# raw/manual_rows.csv and raw/taxon_flags.csv). "EXCLUDED SPECIES" and
# "DOUBTFUL SPECIES" after Premna (p. 49) hold names only.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

plate_pages <- c(28, 34, 39, 42, 48, 54, 62, 64, 70, 74, 76, 83, 90)
genera <- c(
  "Callicarpa",
  "Clerodendrum",
  "Gmelina",
  "Premna",
  "Teijsmanniodendron",
  "Vitex"
)
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/TFSS/Lamiaceae.pdf",
  first_line_re = "^LAMIACEAE s\\.l\\.$",
  last_pdf_page = 93,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 7 \\(2011\\))?|",
    "LAMIACEAE \\(BRAMLEY et al\\.\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
) |>
  mutate(
    drop = drop |
      # author block (p. 1)
      (pdf_page == 8 &
        t != "LAMIACEAE s.l." &
        line < min(line[str_detect(t, "^Martinov, ")])) |
      # dotted filler above a figure page (pp. 31, 34 and 40)
      str_detect(t, "^[.…]+$")
  )

headers <- list(
  list(
    name = "family",
    re = "^LAMIACEAE s\\.l\\.$",
    rank = "family",
    block = \(x, sp) "Lamiaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d\\. (", str_to_upper(gen_re), ") [A-Z]"),
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "unscored",
    re = "^(EXCLUDED|DOUBTFUL) SPECIES$",
    rank = "key",
    block = \(x, sp) x
  ),
  # two native species described in full, but only in the key to Vitex species
  # (pp. 78--81); the couplet lines and the subspecies text between them are
  # skipped
  list(
    name = "key_species",
    re = "^V\\. (trifolia|negundo) L\\.$",
    rank = "species",
    block = \(x, sp) str_replace(str_remove(x, " L\\.$"), "V\\.", "Vitex"),
    sets_species = TRUE
  ),
  list(
    name = "key_end",
    re = "^Two subspecies are recognised",
    rank = "key",
    block = \(x, sp) paste("KEY", x)
  ),
  list(
    name = "species",
    re = paste0("^\\d{1,2}\\. (", gen_re, ") [a-z]+ (\\(|[A-Z])"),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z]+")),
    sets_species = TRUE
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy)\\. "
  ),
  desc_start_re = "^(Trees?|Small|Shrubs?|Climber|Climbing|Liana|Upright|Treelet)\\b",
  skip_ranks = "key",
  status_ranks = character(),
  # labels of the unlabelled paragraphs after the description of V. negundo
  post_blocks = \(l) {
    mutate(
      l,
      t = t |>
        str_replace("^(?=From eastern tropical Africa)", "Distribution. ") |>
        str_replace("^(?=Most specimens from Borneo)", "Notes. ")
    )
  }
) |>
  # Callicarpa saccata (p. 28): a page turn after a full stop inside the
  # description is not a paragraph break
  mutate(
    section = if_else(
      section == "Unlabelled note" & lag(section) %in% "Description",
      "Description",
      section
    )
  )
