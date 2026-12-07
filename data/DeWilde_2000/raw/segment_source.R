# Segment the Myristicaceae treatment (W.J.J.O. de Wilde 2000, Tree Flora of
# Sabah and Sarawak vol. 3: 335--473). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/TFSS/Myristicaceae.pdf, the 2007 electronic
# edition of vol. 3 (born-digital text; assets/myflora_metadata.csv). PDF pages
# 1--6 are the volume front matter, pages 7--145 the treatment (printed
# 335--473, printed = pdf + 328). flora_layer_flags() flags only the front
# matter and the figure plates (low text, no bad glyphs); the plates inside the
# treatment are image pages whose text is a running head and a stray "vi", so
# they are dropped. No figure caption is in the text layer.
#
# 5 genera, 110 species. Infraspecific taxa come three ways: (1) a species
# with one infraspecific taxon in the region has no description of its own and
# the subspecies heading carries it; (2) a "Key to varieties", "Key to
# subspecies" or "Key to forms" under a species description, whose taxa are
# annotated inside the key (nomenclature, sometimes a short description, then
# unlabelled distribution and ecology lines). The couplet lines are dropped,
# the infraspecific headings and their text kept, and the first distribution
# line labelled (Mabberley_2007 pattern); (3) Forma nana of Knema latericia
# subsp. ridleyi, named in a remark only.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

pdf_file <- "inst/extdata/myflora/pdf/TFSS/Myristicaceae.pdf"
plate_pages <- c(
  13,
  18,
  37,
  42,
  60,
  63,
  67,
  94,
  96,
  103,
  105,
  107,
  117,
  120,
  127,
  144
)
genera <- c("Endocomia", "Gymnacranthera", "Horsfieldia", "Knema", "Myristica")
gen_re <- paste(genera, collapse = "|")

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^MYRISTICACEAE$",
  last_pdf_page = 145,
  running_head_re = paste0(
    "^(TREE FLORA OF SABAH AND SARAWAK( VOL\\. 3 \\(2000\\))?|",
    "MYRISTICACEAE \\(DE WILDE\\))$"
  ),
  caption_re = "(?!x)x",
  side_caption_re = "(?!x)x",
  drop_pages = plate_pages
)

# Key couplets inside the keys to infraspecific taxa: a line with a dot leader
# and the lines of the same couplet before it (back to a sentence end, an
# infraspecific heading or the key heading). Headings and annotations are kept.
infra_head_re <- "^(subsp\\.|var\\.|forma) [a-z-]+( [A-Z(]|$)"
region <- rep(FALSE, nrow(lines))
in_r <- FALSE
for (i in seq_len(nrow(lines))) {
  if (str_detect(lines$t[i], "^Key to (varieties|subspecies|forms)$")) {
    in_r <- TRUE
  }
  if (
    str_detect(
      lines$t[i],
      paste0("^\\d{1,2}\\. ((", gen_re, ") |[A-Z]{5,} )")
    )
  ) {
    in_r <- FALSE
  }
  region[i] <- in_r
}
leader <- region & str_detect(lines$t, "…|\\.{4,}")
# a numbered lead ("2. Leaves rather narrow, ... obtuse.") opens a couplet even
# when its first line ends a sentence (K. oblongata, printed 430)
lead_start <- region & str_detect(lines$t, "^\\d{1,2}\\.\\s+[A-Z]")
couplet <- leader | lead_start
for (i in which(leader)) {
  j <- i - 1
  while (
    j > 0 &&
      region[j] &&
      !lead_start[j + 1] &&
      (lines$drop[j] ||
        (lines$t[j] != "" &&
          (!str_detect(lines$t[j], "[.)]$") || lead_start[j]) &&
          !str_detect(lines$t[j], paste0(infra_head_re, "|^Key to "))))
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
    re = "^MYRISTICACEAE$",
    rank = "family",
    block = \(x, sp) "Myristicaceae"
  ),
  list(
    name = "genus",
    re = paste0("^\\d\\. (", str_to_upper(gen_re), ") [A-Z(]"),
    rank = "genus",
    block = \(x, sp) str_to_title(str_extract(x, "[A-Z]{5,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x, sp)
  }),
  list(
    name = "species",
    re = paste0("^\\d{1,2}\\. (", gen_re, ") [a-z-]+ "),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0("(", gen_re, ") [a-z-]+")),
    sets_species = TRUE
  ),
  list(
    name = "infra",
    re = infra_head_re,
    rank = \(x) {
      case_when(
        str_detect(x, "^subsp\\.") ~ "subspecies",
        str_detect(x, "^var\\.") ~ "variety",
        TRUE ~ "forma"
      )
    },
    block = \(x, sp) {
      paste(sp, str_extract(x, "(subsp\\.|var\\.|forma) [a-z-]+"))
    }
  )
)

# Text of a taxon annotated in a key has no section labels: its first
# distribution line gets one. Ecology sentences that follow in the same
# paragraph are split off in build_trait_data.R.
dist_start <- paste0(
  "^(Endemic to|Widespread|Common in|Distribution as|(S |Peninsular )?Thailand|",
  "Sumatra|Borneo|Sabah|Sarawak|Peninsular Malaysia)\\b"
)
sec_re <- paste0(
  "^(Distribution|Ecology|Taxonomic notes|Notes?|Uses|Vernacular names?)\\. "
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = sec_re,
  desc_start_re = paste0(
    "^(Dioecious|Monoecious|Small|Medium|Large|Slender|Shrubs?|Treelets?|",
    "Trees?|Twigs?|Stem|Stilt roots|Bark|Leaves|Leaf|Inflorescences?|",
    "Flowers?|Male flowers?|Female flowers?|Fruits?|Young fruits)\\b"
  ),
  skip_ranks = c("key", "section"),
  # a synonym citation continued on its own line ("var. major (King) Gamble
  # l.c. 226.", G. farquhariana var. farquhariana) is not a heading
  cancel_header = \(l) str_detect(l$t, "l\\.c\\."),
  post_blocks = \(l) {
    l |>
      group_by(block) |>
      mutate(
        labelled = any(str_detect(t, "^Distribution\\. ") & !drop),
        # previous kept text line: a type citation wrapped onto a line that
        # starts "Sabah, ..." follows a line ending ","
        prev = vctrs::vec_fill_missing(
          lag(if_else(drop | t == "", NA_character_, t)),
          direction = "down"
        ),
        is_dist = rank %in%
          c("subspecies", "variety", "forma") &
          !labelled &
          !drop &
          is.na(hdr) &
          str_detect(t, dist_start) &
          coalesce(str_detect(prev, "[.)]$") | !is.na(lag(hdr)), TRUE),
        is_dist = is_dist & cumsum(is_dist) == 1,
        t = case_when(
          is_dist & str_detect(t, "^Distribution as") ~
            str_replace(t, "^Distribution as", "Distribution. As"),
          is_dist ~ paste("Distribution.", t),
          # remark on the subspecies of K. stenophylla before its heading
          str_detect(t, "^There are two subspecies;") ~ paste("Notes.", t),
          TRUE ~ t
        )
      ) |>
      ungroup() |>
      select(-is_dist, -labelled, -prev)
  }
)

# A description continued after a page turn or plate that restarts with an
# organ word is a Description paragraph, not a note.
paras <- paras |>
  group_by(block) |>
  mutate(
    section = if_else(
      section == "Unlabelled note" & lag(section) %in% "Description",
      "Description",
      section
    )
  ) |>
  ungroup()
