# Segment the Meliaceae treatment (D.J. Mabberley & C.M. Pannell, with J.M.
# Edmonds & A.M. Sing, 2007, Tree Flora of Sabah and Sarawak vol. 6: 17--218).
# Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Meliaceae.pdf, born-digital text.
# PDF pages 7--208 are printed pages 17--218 (printed = pdf + 10). The 29
# low-text PDF pages inside the treatment are figure plates (three of them,
# pdf 45, 179 and 185, have their caption only in the image); they are dropped.
# Plates 1--6 (photographs, pdf 210--214) are outside the range.
#
# 15 genera. The key to genera prints full genus descriptions of four planted
# genera (Melia, Swietenia, Khaya, Cedrela) and the key to Azadirachta species
# a short description of the planted A. indica; keys are skipped here and those
# taxa get their habit by hand (raw/manual_rows.csv). The "Spot characters for
# genera" list is a key too. Four species have a "Key to subspecies" whose
# subspecies are described inside the key: the couplet lines are dropped, the
# subspecies headings and their text are kept. Their distribution and ecology
# lines have no label; one is added here. "Incompletely known species" at the
# end of Chisocheton, Dysoxylum and Walsura are segmented with that status.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Meliaceae.pdf"
plate_pages <- c(
  35,
  45,
  55,
  85,
  86,
  98,
  104,
  117,
  119,
  121,
  129,
  130,
  134,
  143,
  147,
  149,
  151,
  160,
  169,
  171,
  175,
  179,
  183,
  185,
  191,
  195,
  199,
  203,
  206
)
genera <- c(
  "Aglaia",
  "Aphanamixis",
  "Azadirachta",
  "Chisocheton",
  "Chukrasia",
  "Dysoxylum",
  "Heynea",
  "Lansium",
  "Pseudoclausena",
  "Reinwardtiodendron",
  "Sandoricum",
  "Toona",
  "Vavaea",
  "Walsura",
  "Xylocarpus"
)
genus_re <- paste(genera, collapse = "|")
# species of monotypic (in the region) genera have unnumbered headings
mono_sp <- c(
  "Azadirachta excelsa \\(Jack\\) Jacobs",
  "Chukrasia tabularis A\\.Juss\\.",
  "Heynea trijuga Roxb\\.",
  "Lansium domesticum Corrêa",
  "Pseudoclausena chrysogyne \\(Miq\\.\\) T\\.Clark",
  "Vavaea amicorum Benth\\."
)

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^MELIACEAE$",
  last_pdf_page = 208,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 6 \\(2007\\))?|",
    "MELIACEAE \\(MABBERLEY et al\\.\\))$"
  ),
  caption_re = "^Fig\\. \\d+\\. ",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
) |>
  mutate(
    # author addresses under the family and Aglaia headings (pp. 17, 24) and
    # the footnote on p. 200
    drop = drop |
      (pdf_page == 7 & line < min(line[str_detect(t, "^Miquel, Ann\\.")])) |
      str_detect(t, "^Caroline M\\. Pannell$") |
      # footnotes to the family description (pp. 17, 18)
      str_detect(
        t,
        paste0(
          "^\\*As used in FM|^primary construction with wide pith|",
          "^buds; the opposite being leptocaul\\.$|^\\*\\*As distinct from"
        )
      ) |
      (pdf_page == 190 &
        str_detect(
          t,
          "^1$|^Note that copies of the IDC|^those near it in Herb"
        ))
  )
# keep the family heading line itself
lines$drop[which(lines$t == "MELIACEAE")[1]] <- FALSE

# Key couplets inside the keys to subspecies: a line with a dot leader and the
# lines of the same couplet before it (back to a sentence end, a subspecies
# heading or the key heading). Subspecies headings and text are kept.
region <- rep(FALSE, nrow(lines))
in_r <- FALSE
for (i in seq_len(nrow(lines))) {
  if (str_detect(lines$t[i], "^Key to subspecies$")) {
    in_r <- TRUE
  }
  if (
    str_detect(
      lines$t[i],
      paste0("^\\d{1,2}\\. (", genus_re, ") |^Incompletely known species$")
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
          !str_detect(lines$t[j], "^subsp\\. |^Key to ")))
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
    re = "^MELIACEAE$",
    rank = "family",
    block = \(x, sp) "Meliaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d{1,2}\\. (", str_to_upper(genus_re), ") "),
    rank = "genus",
    block = \(x, sp) str_to_title(word(x, 2)),
    reset_status = TRUE
  ),
  list(
    name = "key",
    re = "^Key to |^Spot characters for genera$",
    rank = "key",
    block = \(x, sp) {
      paste("KEY", x, sp)
    }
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
      genus_re,
      ") [a-z-]+ (\\(|[A-Z])|^(",
      paste(mono_sp, collapse = "|"),
      ")"
    ),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", genus_re, ") [a-z-]+")),
    sets_species = TRUE
  ),
  list(
    name = "unnamed",
    re = paste0(
      "^(Chisocheton sp\\. B|Chisocheton sp\\. nov\\. aff\\. diversifolius Miq\\.|",
      "Dysoxylum sp\\. 3\\.|Walsura sp\\. A)$"
    ),
    rank = "species",
    block = \(x, sp) str_remove(str_remove(x, " Miq\\.$"), "\\.$"),
    sets_species = TRUE
  ),
  list(
    name = "subspecies",
    re = "^subsp\\. [a-z]+( \\(| [A-Z]|$)",
    rank = "subspecies",
    block = \(x, sp) paste(sp, str_extract(x, "subsp\\. [a-z]+"))
  )
)

# Subspecies text inside a key to subspecies has no section labels
dist_start <- paste0(
  "^(Distribution as the species|Only known in|Sumatra, Peninsular|",
  "Thailand, Sumatra|Peninsular Thailand, Sumatra|Peninsular Malaysia \\(Johore\\)|",
  "Borneo and (Sulawesi|the Philippines))"
)
eco_start <- paste0(
  "^(In forest on|In mixed dipterocarp|In lowland forests|Common in riverine|",
  "Wetter forests|Drier lowland|Lowland rain forest\\.)"
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Ecology|Uses?|Notes?|Vernacular names?|Taxonomy|",
    "Phytochemistry)\\. "
  ),
  desc_start_re = paste0(
    "^(Trees?|Treelets?|Small|Shrubs?|Semi-evergreen|Deciduous|Large|",
    "Medium|A treelet|Lateral leaflets|Leaflets?|Leaflet lower|Rheophyte|",
    "Usually|Slender|Pachycaul|Unbranched|Tall|Shrubby|Understorey|Canopy)\\b"
  ),
  skip_ranks = c("key", "section", "drop"),
  status_ranks = c("species", "section"),
  post_blocks = \(l) {
    l |>
      group_by(block) |>
      mutate(
        is_dist = rank == "subspecies" & !drop & str_detect(t, dist_start),
        is_dist = is_dist & cumsum(is_dist) == 1,
        is_eco = rank == "subspecies" &
          !drop &
          str_detect(t, eco_start) &
          cumsum(is_dist) > 0,
        is_eco = is_eco & cumsum(is_eco) == 1,
        t = case_when(
          is_dist & !str_detect(t, "^Distribution") ~ paste("Distribution.", t),
          is_dist ~ str_replace(t, "^Distribution as", "Distribution. As"),
          is_eco ~ paste("Ecology.", t),
          TRUE ~ t
        )
      ) |>
      ungroup() |>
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
