# Segment the Ebenaceae treatment (R.P.J. de Kok & C. Puglisi 2023, Flora of
# Peninsular Malaysia Series II vol. 10: 7--116). Run from the repository root.
#
# Source: inst/extdata/myflora/pdf/FPM/Ebenaceae.pdf, born-digital
# (assets/myflora_metadata.csv). PDF pages 1--7 are the volume front matter,
# pages 8--117 the treatment (printed 7--116, printed = pdf - 1), page 118 the
# "PLATES" divider and pages 119--130 the Ebenaceae plates (photographs with
# credits only). flora_layer_flags() flags no page-number breaks inside the
# treatment; its low_text pages (pdf 33, 35, 60, 62, 70, 75, 95) hold the
# full-page Figures 1--7, whose captions supply figure specimens only
# (raw/DeKok_2023_vouchers.csv). One genus, Diospyros, with 63 numbered
# species. Two keys to species (flowering and fruiting specimens) and two keys
# to varieties are key material, not traits.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")

pdf_file <- "inst/extdata/myflora/pdf/FPM/Ebenaceae.pdf"

lines <- flora_read_pdf_lines(
  pdf_file,
  first_line_re = "^EBENACEAE$",
  last_pdf_page = 117,
  running_head_re = paste0(
    "^(FLORA OF PENINSULAR MALAYSIA|SEED PLANTS VOL\\. 10 \\(2023\\)|",
    "EBENACEAE \\(DE KOK & PUGLISI\\))$"
  ),
  caption_re = "^(Map \\d+[a-z]?\\.|Figure \\d+\\.)"
) |>
  mutate(
    # author names and addresses under the family heading (p. 7)
    drop = drop |
      (pdf_page == 8 &
        str_detect(
          t,
          paste0(
            "^(R\\.P\\.J\\. de Kok|C\\. Puglisi|&|Singapore|",
            "Singapore Botanic Gardens,?( Singapore)?|",
            "Royal Botanic Gardens, Kew, United Kingdom)$"
          )
        ))
  )

headers <- list(
  list(
    name = "family",
    re = "^EBENACEAE$",
    rank = "family",
    block = \(x, sp) "Ebenaceae"
  ),
  list(
    name = "genus",
    re = "^DIOSPYROS L\\.$",
    rank = "genus",
    block = \(x, sp) "Diospyros"
  ),
  list(name = "key", re = "^Key to ", rank = "key", block = \(x, sp) "KEY"),
  list(
    name = "excluded",
    re = "^(Excluded Names|Dubious taxa)$",
    rank = "section",
    block = \(x, sp) paste("SECTION", x),
    status = \(x) str_to_lower(x)
  ),
  # "26 Diospyros holttumii" (p. 57) is printed without the full stop
  list(
    name = "species",
    re = "^\\d{1,2}\\.? Diospyros [a-z-]+ (\\(|[A-Z])",
    rank = "species",
    block = \(x, sp) str_extract(x, "Diospyros [a-z-]+"),
    sets_species = TRUE
  ),
  # "37a. var. chikusensis ..." and the single local variety "var. ferrea"
  list(
    name = "variety",
    re = "^(\\d{1,2}[a-d]\\. )?var\\. [a-z]+( \\(| [A-Z]| +Map|$)",
    rank = "variety",
    block = \(x, sp) paste(sp, str_extract(x, "var\\. [a-z]+"))
  )
)

paras <- flora_segment(
  lines,
  headers,
  sec_re = paste0(
    "^(Distribution|Conservation status|Ecology|Taxonomy|Notes?|Uses|",
    "Vernacular names?|English name|Reproductive biology)\\. "
  ),
  desc_start_re = "^(Small|Medium-sized|Shrubs?|Trees?)\\b",
  skip_ranks = c("key", "section"),
  status_ranks = character()
) |>
  mutate(section = str_replace(section, "^Notes?$", "Notes"))

# Excluded and dubious names: kept for taxon_flags.csv only
excluded <- lines |>
  filter(
    !drop,
    pdf_page == 117,
    str_detect(t, "^(Diospyros|Maba) [a-z]+ ")
  ) |>
  transmute(
    taxon_name = str_extract(t, "^(Diospyros|Maba) [a-z]+"),
    printed_page = printed_page
  )
page_at <- flora_page_at
