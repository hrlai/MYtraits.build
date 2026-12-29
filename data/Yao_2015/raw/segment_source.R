# Segment the Aristolochiaceae treatment (T.L. Yao 2015, Flora of Peninsular
# Malaysia, Series II, vol. 5: 5--46). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Aristolochiaceae.pdf, born-digital. PDF
# pages 8--49 are printed pages 5--46 (printed = pdf - 3). Figure pages hold
# only letters, scale bars and captions; the plates (PDF pages 52--62) have no
# text beyond names and credits.
#
# 2 genera and 22 species have headings and a description. The keys are
# skipped: no taxon is described only in a key. The "Undetermined Specimen"
# note at the end (p. 46) gets its own block.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")

lines <- flora_read_pdf_lines(
  "inst/extdata/myflora/pdf/FPM/Aristolochiaceae.pdf",
  first_line_re = "^ARISTOLOCHIACEAE$",
  last_pdf_page = 49,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|SEED PLANTS VOL\\. 5 \\(2015\\)|",
    "ARISTOLOCHIACEAE \\(YAO\\))$"
  ),
  side_caption_re = "(?!x)x"
) |>
  mutate(
    # figure letters and scale bars: "A B", "C 1 cm 2 mm"
    drop = drop |
      str_detect(t, "^((\\d+ (mm|cm)|[A-F])( (?=\\d|[A-F])|$))+$") |
      str_detect(t, "^(T\\.L\\. Yao$|Forest Research Institute|Kepong, Malay)")
  )

genus_re <- "(Aristolochia|Thottea)"
headers <- list(
  list(
    name = "family",
    re = "^ARISTOLOCHIACEAE$",
    rank = "family",
    block = \(x, sp) "Aristolochiaceae"
  ),
  list(
    name = "genus",
    re = "^\\d\\. (ARISTOLOCHIA|THOTTEA) ",
    rank = "genus",
    block = \(x, sp) str_to_sentence(str_extract(x, "[A-Z]{4,}"))
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) {
    paste("KEY", x)
  }),
  list(
    name = "species",
    re = paste0("^\\d{1,2}\\. ", genus_re, " [a-z]+ (\\(|[A-Z])"),
    rank = "species",
    block = \(x, sp) str_extract(x, paste0(genus_re, " [a-z]+")),
    sets_species = TRUE
  ),
  list(
    name = "undetermined",
    re = "^Undetermined Specimen$",
    rank = "undetermined",
    block = \(x, sp) "Undetermined specimen"
  )
)

paras <- flora_segment(
  lines,
  headers,
  desc_start_re = "^(Climbing|Slender|Small|Low|Shrubs?)\\b",
  skip_ranks = "key",
  status_ranks = character()
)

# The flower, fruit and seed text of Thottea anthonysamyi starts a new paragraph
# after a figure page (p. 21): join it to the description.
paras <- local({
  i <- which(
    paras$block == "Thottea anthonysamyi" & paras$section == "Description"
  )
  j <- which(paras$section == "Unlabelled note")
  stopifnot(length(i) == 1, length(j) == 1, paras$block[j] == paras$block[i])
  shift <- nchar(paras$text[i]) + 1
  paras$text[i] <- paste(paras$text[i], paras$text[j])
  paras$line_start[[i]] <- c(
    paras$line_start[[i]],
    paras$line_start[[j]] + shift
  )
  for (v in c("line_pdf_page", "line_printed_page")) {
    paras[[v]][[i]] <- c(paras[[v]][[i]], paras[[v]][[j]])
  }
  paras[-j, ]
})
