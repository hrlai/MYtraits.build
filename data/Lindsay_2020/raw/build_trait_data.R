# Build raw/trait_data.csv for Lindsay & Middleton (2020), Adiantaceae, Flora of
# Peninsular Malaysia Series I vol. 3: 113--155. Run from the repository root.
#
# Born-digital PDF: rows come from the PDF text layer (segment_source.R). Every
# Description sentence is split into ";" clauses and "," pieces outside
# parentheses. The pieces to score are listed by hand in raw/scored_pieces.txt;
# every other piece is kept verbatim as an unmapped row (consecutive unscored
# pieces of one clause form one row). Same method as Hovenkamp_2013. Fern
# mappings follow scoring_rules.md, "Ferns". Statements for other regions
# ("in Java", "in Borneo") and hedged ones ("probably") are not scored. Writes
# trait_data.csv, unmapped_terms.csv and taxon_flags.csv.
source("data/Lindsay_2020/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

traits <- yaml::read_yaml("config/traits.yml")$traits$elements
raw_dir <- "data/Lindsay_2020/raw"
PM <- "Peninsular Malaysia"
Q <- \(n) paste0("(Lindsay_2020 question ", n, ")")

paras <- paras |> mutate(text_n = flora_norm(text))
taxa <- paras |> filter(rank != "key") |> distinct(block, rank)
stopifnot(identical(
  c(table(taxa$rank)),
  c(family = 1L, genus = 4L, species = 28L)
))

page_of <- function(p, fragment) {
  pos <- str_locate(p$text_n, fixed(str_sub(fragment, 1, 30)))[1, 1]
  pg <- flora_page_at(p, coalesce(pos, 1L))
  list(pdf = pg[["pdf"]], printed = pg[["printed"]])
}

# ---- score sheet ----------------------------------------------------------------

# Codes of raw/scored_pieces.txt. Lower case: categorical; upper case: numbers.
cat_codes <- c(
  gf = "plant_growth_form",
  sub = "plant_growth_substrate",
  calc = "plant_tolerance_calcicole",
  veg = "vegetative_reproduction_ability",
  clo = "clonal_spread_mechanism",
  cr = "rhizome_form",
  rf = "rhizome_form",
  hab = "stem_growth_habit",
  arr = "leaf_arrangement",
  het = "leaf_heterophylly",
  pet = "leaf_petiole_presence",
  psh = "petiole_shape",
  cmp = "leaf_compoundness",
  div = "leaf_lamina_division",
  lob = "leaf_lobation",
  sh = "leaf_shape",
  ba = "leaf_base_shape",
  ap = "leaf_apex_shape",
  ma = "leaf_margin",
  mp = "leaf_margin_posture",
  lp = "leaf_lamina_posture",
  con = "leaf_constitution",
  hr = "leaf_hairs_adult_leaves",
  gla = "leaf_glaucousness",
  pend = "leaf_pendulousness",
  inm = "leaf_intramarginal_vein"
)
# LLW, FLW: "a × b" of a lamina, of a leaflet. FN: pairs of leaflets or
# pinnate pinnae ("on each side"). FC: single leaflets or pinnae.
num_codes <- list(
  LLW = c("leaf_length", "leaf_width"),
  LL = "leaf_length",
  LW = "leaf_width",
  FLW = c("leaflet_length", "leaflet_width"),
  FN = "leaflet_count",
  FC = "leaflet_count",
  PL = "petiole_length",
  PW = "petiole_width"
)
# Short forms for wording that recurs
short_forms <- c(
  "\\bPIN\\b" = "div=simply_pinnate>pinnately_compound ; cmp=pinnate>compound",
  "\\bBIP\\b" = "div=bipinnate ; cmp=bipinnate>compound",
  "\\bTRI\\b" = "div=tripinnate ; cmp=tripinnate>compound",
  "\\bTUFT\\b" = "arr=dense_tuft>fasciculate#tuft",
  "\\bBULBIL(~\\w+)" = paste(
    "veg=bulbil>vegetative\\1#bulbil",
    "clo=bulbil>aboveground_clonal\\1#bulbil",
    sep = " ; "
  )
)
note_text <- c(
  more = "\"Or more\", \"4-pinnate\" and \"5-pinnate\" have no level.",
  fan = paste(
    "\"Flabellate\" (fan-shaped) is scored obtriangular, whose definition names fan-shaped",
    Q(2)
  ),
  delt = paste("\"Deltoid-rhomboid\": both shapes scored", Q(13)),
  sides = paste("Margins described side by side", Q(3)),
  angle = paste(
    "Scored from the angle between the lower margins of the leaflet",
    Q(4)
  ),
  tuft = paste("Tuft of fronds on a short rhizome", Q(5)),
  prolonged = "Size without the prolonged tip of the lamina.",
  bulbil = paste("Bulbil at the tip of a prolonged frond apex", Q(1)),
  more_shape = "Printed \"more-or-less\".",
  calc = paste("Printed as restricted to limestone", Q(8)),
  recurved = paste("\"Recurved\" is scored revolute", Q(6)),
  arch = "\"Arching\" has no level.",
  plant_pend = paste("Said of the whole plant", Q(14)),
  base = paste(
    "The narrow base of the lamina looks like a winged stipe",
    Q(11)
  ),
  stipe_part = "The length includes the stipe-like base (to 16 cm long).",
  scales = "Scales only, which are not hairs.",
  fewsp = "A few species of the genus, on earth banks.",
  dareicarpa = "Said of H. dareicarpa.",
  java = "Wider plants in Java (to 3.6 mm) are scored with no region.",
  dimorph = paste(
    "The family is described as monomorphic, but the two kinds of frond differ in shape here",
    Q(7)
  ),
  minute = paste(
    "The hairs are minute, two-celled and seen only on fresh fronds",
    Q(15)
  ),
  open = paste(
    "The upper end is open because frond tips are missing: a lower bound",
    Q(12)
  ),
  attenuate = "\"Attenuate\" has no apex level."
)

score_lines <- read_lines(file.path(raw_dir, "scored_pieces.txt"))
score_lines <- score_lines[!str_detect(score_lines, "^(# |\\s*$)")]
sheet <- tibble(line = score_lines) |>
  mutate(
    is_head = str_starts(line, "## "),
    block = if_else(is_head, str_remove(line, "^## "), NA_character_)
  ) |>
  fill(block) |>
  filter(!is_head) |>
  separate_wider_delim(line, " | ", names = c("piece", "scores")) |>
  mutate(
    section = str_match(piece, "^\\[(\\w+)\\] ")[, 2],
    piece = str_remove(piece, "^\\[\\w+\\] "),
    more = coalesce(as.integer(str_match(piece, "&(\\d)$")[, 2]), 0L),
    piece = str_remove(piece, "&\\d$"),
    row = row_number()
  )
stopifnot(all(sheet$block %in% taxa$block))

parse_score <- function(x) {
  m <- str_match(
    str_squish(x),
    paste0(
      "^([A-Za-z]+)(?:=([^>@~#]+))?(?:>([^@~#]+))?(?:\\{([^}]+)\\})?",
      "(?:@([^~#]+))?(?:~([^#]+))?(?:#([a-z_]+))?$"
    )
  )
  tibble(
    code = m[, 2],
    terms = str_squish(m[, 3]),
    levels = coalesce(str_squish(m[, 4]), str_squish(m[, 3])),
    num = m[, 5],
    entity = m[, 6],
    cq = m[, 7],
    note = unname(note_text[m[, 8]]),
    note_key = m[, 8]
  )
}
scores <- sheet |>
  mutate(
    scores = str_replace_all(scores, short_forms),
    score = str_split(scores, " ; ")
  ) |>
  unnest(score) |>
  mutate(parse_score(score)) |>
  # "cr=short long" is short- and long-creeping
  mutate(
    levels = if_else(
      code == "cr",
      str_replace_all(levels, "(short|long)", "\\1_creeping"),
      levels
    ),
    terms = if_else(code == "cr", str_replace_all(levels, "_", "-"), terms)
  )
stopifnot(
  !is.na(scores$code),
  scores$code %in% c(names(cat_codes), names(num_codes)),
  is.na(scores$note_key) == is.na(scores$note)
)

# ---- pieces ---------------------------------------------------------------------

desc_paras <- paras |> filter(section == "Description")
pieces <- map_dfr(seq_len(nrow(desc_paras)), \(r) {
  p <- desc_paras[r, ]
  s <- flora_split_sentences(p$text_n)
  map_dfr(seq_along(s), \(i) {
    cl <- flora_split_pieces(s[i], ";")
    map_dfr(seq_along(cl), \(j) {
      tibble(
        clause = paste(r, i, j),
        sentence = paste(r, i),
        text = str_remove(flora_split_pieces(cl[j], ","), "\\.$")
      )
    })
  }) |>
    flora_chunk_pages(p$text_n, p) |>
    mutate(block = p$block, rank = p$rank)
}) |>
  mutate(pid = row_number())

# Find each scored piece, moving forward through the taxon's pieces
desc_sheet <- sheet |> filter(is.na(section))
desc_sheet$pid <- NA_integer_
loose <- integer()
for (b in unique(desc_sheet$block)) {
  pp <- pieces |> filter(block == b)
  at <- 0L
  for (i in which(desc_sheet$block == b)) {
    ahead <- pp$pid > at
    hit <- pp$pid[ahead & str_starts(pp$text, fixed(desc_sheet$piece[i]))]
    if (!length(hit)) {
      hit <- pp$pid[ahead & str_detect(pp$text, fixed(desc_sheet$piece[i]))]
      loose <- c(loose, i)
    }
    if (length(hit)) {
      desc_sheet$pid[i] <- hit[1]
      at <- hit[1]
    }
  }
}
if (anyNA(desc_sheet$pid)) {
  print(desc_sheet |> filter(is.na(pid)) |> select(block, piece), n = 200)
  stop("scored pieces not found in the text")
}

joined <- function(from, more) {
  k <- pieces$pid >= from & pieces$pid <= from + more
  stopifnot(n_distinct(pieces$sentence[k]) == 1)
  paste(pieces$text[k], collapse = ", ")
}
desc_sheet <- desc_sheet |>
  mutate(
    raw = map2_chr(pid, more, joined),
    pdf_page = pieces$pdf_page[pid],
    printed_page = pieces$printed_page[pid],
    source_section = "Description"
  )

sec_sheet <- sheet |>
  filter(!is.na(section)) |>
  mutate(
    raw = piece,
    pg = pmap(list(block, section, piece), \(b, sec, words) {
      p <- paras |>
        filter(
          .data$block == b,
          str_starts(section, sec),
          str_detect(text_n, fixed(words))
        )
      if (nrow(p) != 1) {
        stop(b, ": not found once: ", words)
      }
      page_of(p, words)
    }),
    pdf_page = map_int(pg, \(x) as.integer(x$pdf)),
    printed_page = map_int(pg, \(x) as.integer(x$printed)),
    source_section = section,
    pg = NULL
  )
sheet2 <- bind_rows(desc_sheet, sec_sheet) |>
  left_join(taxa, by = "block")

# ---- rows -----------------------------------------------------------------------

count_re <- "^(up to )?\\d[\\d\u2013()]*"
value_rows <- function(s, raw) {
  if (s$code %in% names(cat_codes)) {
    return(tibble(
      trait = cat_codes[[s$code]],
      trait_value = s$terms,
      trait_value_clean = s$levels,
      value_type = "mode",
      unit = NA_character_,
      cq = s$cq
    ))
  }
  txt <- coalesce(s$num, raw)
  tr <- num_codes[[s$code]]
  if (s$code %in% c("FN", "FC")) {
    # "mm" only makes the count readable to flora_parse_range()
    txt <- paste(coalesce(s$num, str_extract(raw, count_re)), "mm")
  }
  if (length(tr) == 2) {
    d <- flora_parse_dims(txt)
    stopifnot(!is.null(d$len), !is.null(d$wid))
    n <- bind_rows(
      d$len |> mutate(trait = tr[1]),
      d$wid |> mutate(trait = tr[2])
    )
  } else {
    n <- flora_num_rows(flora_parse_range(txt))
    if (is.null(n)) {
      stop("no number in: ", txt)
    }
    n$trait <- tr
  }
  if (!is.na(s$cq)) {
    n$cq <- coalesce(n$cq, s$cq)
  }
  n |>
    transmute(
      trait,
      trait_value = as.character(value),
      trait_value_clean = trait_value,
      value_type,
      unit = coalesce(c(FN = "pairs", FC = "{count}")[s$code], unit),
      cq
    )
}
scored <- scores |>
  select(row, code:note_key) |>
  left_join(
    sheet2 |>
      select(row, block, rank, raw, pdf_page, printed_page, source_section),
    by = "row"
  )
mapped <- map_dfr(seq_len(nrow(scored)), \(i) {
  s <- scored[i, ]
  v <- tryCatch(
    value_rows(s, s$raw),
    error = \(e) {
      stop(s$block, " | ", s$raw, " | ", s$code, ": ", conditionMessage(e))
    }
  )
  v |>
    mutate(
      block = s$block,
      rank = s$rank,
      entity_measured = s$entity,
      form = NA_character_,
      notes = s$note,
      source_id = NA_character_,
      trait_value_raw = s$raw,
      pdf_page = s$pdf_page,
      printed_page = s$printed_page,
      source_section = s$source_section
    )
})
# The bracketed sizes of A. tenerum are of wild plants from Jamaica, taken from
# Proctor (1985): see Notes (p. 129)
add_note <- \(notes, new) str_c(coalesce(str_c(notes, " "), ""), new)
status_note <- c(
  `Adiantum capillus-veneris` = paste(
    "Native or naturalised status in Peninsular Malaysia uncertain",
    Q(9)
  ),
  `Adiantum latifolium` = "Naturalised in Peninsular Malaysia.",
  `Adiantum tenerum` = "Naturalised in Peninsular Malaysia.",
  `Adiantum trapeziforme` = paste(
    "Garden escape at one locality in Peninsular Malaysia",
    Q(9)
  ),
  `Adiantum siamense` = paste(
    "The description is for the species throughout its range",
    Q(10)
  )
)
mapped <- mapped |>
  mutate(
    proctor = block == "Adiantum tenerum" & cq %in% "extreme_range",
    source_id = if_else(proctor, "Proctor_1985", source_id),
    notes = case_when(
      proctor ~ add_note(
        notes,
        paste("Wild plants from Jamaica, cited from Proctor (1985)", Q(10))
      ),
      block %in% names(status_note) ~ add_note(notes, status_note[block]),
      .default = notes
    ),
    region = if_else(
      rank == "species" & !proctor & block != "Adiantum siamense",
      PM,
      NA_character_
    )
  ) |>
  select(-proctor)
levels_ok <- mapped |>
  filter(value_type == "mode") |>
  separate_longer_delim(trait_value_clean, " ") |>
  rowwise() |>
  filter(
    trait_value_clean %notin% names(traits[[trait]]$allowed_values_levels)
  ) |>
  distinct(trait, trait_value_clean)
if (nrow(levels_ok)) {
  print(levels_ok, n = 50)
  stop("levels not in traits.yml")
}

# ---- unmapped wording -------------------------------------------------------------

organ_words <- c(
  rhizome = "rhizomes?(?! scales)",
  scales = "(rhizome )?scales?",
  stipe = "stipes?",
  petiolules = "leaflet stalks?|^stalks?",
  rachis = "rachis",
  venation = "veins?|venation|veinlets?|areoles?|midvein",
  paraphyses = "paraphys[ei]s",
  indusia = "indusi(a|um)",
  sori = "sori|sorus|soral",
  spores = "spores?|sporangia",
  hairs = "hairs?",
  gametophytes = "gametophytes?",
  leaflets = "leaflets?|pinnae?",
  lamina = "laminae?|midrib|costa|margins?",
  frond = "fronds?|ferns?"
)
organ_in <- function(x) {
  lx <- str_to_lower(x)
  at <- map_int(organ_words, \(w) {
    coalesce(str_locate(lx, paste0("\\b(", w, ")(?![a-z])"))[1, 1], 9999L)
  })
  if (all(at == 9999L)) NA_character_ else names(organ_words)[which.min(at)]
}
used <- unlist(map2(desc_sheet$pid, desc_sheet$more, \(a, n) a:(a + n)))
rest <- pieces |>
  mutate(
    named = map_chr(text, organ_in),
    organ = named,
    used = pid %in% used
  ) |>
  group_by(sentence) |>
  fill(organ) |>
  ungroup() |>
  mutate(
    organ = coalesce(organ, "frond"),
    run = consecutive_id(clause, used)
  ) |>
  filter(!used) |>
  summarise(
    block = first(block),
    rank = first(rank),
    organ = first(organ),
    trait_value_raw = paste(text, collapse = ", "),
    pdf_page = first(pdf_page),
    printed_page = first(printed_page),
    .by = run
  ) |>
  mutate(
    notes = flora_unmapped_note(
      organ,
      # "reducing towards apex" is no colour (it contains "red")
      flora_character_of(str_remove_all(trait_value_raw, "reduc\\w+")),
      NA_character_
    ),
    source_section = "Description"
  )

sec_paras <- paras |>
  filter(
    section %in%
      c(
        "Distribution",
        "Conservation status",
        "Ecology",
        "Taxonomy",
        "Notes",
        "Uses",
        "English name"
      ),
    rank != "key"
  )
sec_unmapped <- map_dfr(seq_len(nrow(sec_paras)), \(r) {
  p <- sec_paras[r, ]
  tibble(text = flora_split_sentences(p$text_n)) |>
    flora_chunk_pages(p$text_n, p) |>
    transmute(
      block = p$block,
      rank = p$rank,
      trait_value_raw = text,
      pdf_page,
      printed_page,
      notes = flora_unmapped_note("section", "text", str_to_lower(p$section)),
      source_section = p$section
    )
})

# ---- copy-down and assembly -------------------------------------------------------

higher <- mapped |> filter(rank %in% c("family", "genus"))
own <- mapped |> filter(rank == "species")
members <- taxa |>
  filter(rank == "species") |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = block,
    rank
  )
# The family states "monomorphic", but the text describes sterile and fertile
# fronds of different shape for H. dareicarpa (question 7): it is left out of
# the check and of the copy. Other family values span the four genera. "Rhizomes
# erect, short-creeping or long-creeping" are alternatives that two traits hold,
# so the genus "erect" is not copied either.
is_dimorph <- \(d) {
  d$block == "Haplopteris dareicarpa" & d$trait == "leaf_heterophylly"
}
copied <- flora_copy_down(
  higher |>
    filter(
      (rank == "genus" & trait != "stem_growth_habit") |
        trait %in% c("plant_growth_form", "leaf_heterophylly")
    ),
  own[!is_dimorph(own), ],
  members
)
rejected <- attr(copied, "rejected")
copied <- copied[!is_dimorph(copied), ]
if (NROW(rejected)) {
  print(rejected, n = 100, width = 200)
}

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  higher |> mutate(rank_scored_from = NA_character_),
  copied,
  rest |> select(-run, -organ),
  sec_unmapped
) |>
  select(-any_of("rank")) |>
  left_join(taxa, by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # Species descriptions are of plants in Peninsular Malaysia except where the
    # text says otherwise; genus, family and copied rows have no region.
    population_region = region,
    form,
    entity_measured,
    trait,
    trait_value_raw,
    trait_value,
    trait_value_clean,
    value_type,
    unit,
    source_section,
    pdf_page = as.character(pdf_page),
    printed_page = as.character(printed_page),
    notes,
    source_id
  ) |>
  # values of plants outside the region: no region and a note (SKILL.md, Regions)
  bind_rows(
    tribble(
      ~taxon_name                , ~trait       , ~trait_value_raw                   , ~trait_value        , ~trait_value_clean  , ~value_type , ~unit , ~pdf_page , ~printed_page , ~notes                                                     ,
      "Haplopteris angustifolia" , "leaf_width" , "(to 3.6 mm wide in Java)"         , "3.6"               , "3.6"               , "maximum"   , "mm"  , "33"      , "139"         , "Stated for plants in Java, not in Peninsular Malaysia."   ,
      "Haplopteris flexuosa"     , "leaf_shape" , "(to linear-lanceolate elsewhere)" , "linear-lanceolate" , "linear lanceolate" , "mode"      , NA    , "40"      , "146"         , "Stated for plants elsewhere, not in Peninsular Malaysia."
    ) |>
      mutate(
        taxon_rank = "species",
        entity_measured = "lamina",
        source_section = "Description"
      )
  ) |>
  flora_merge_duplicate_keys() |>
  flora_copy_genus_facts(taxa$block[taxa$rank == "species"]) |>
  flora_finalise(traits) |>
  arrange(taxon_name, is.na(trait), trait)

stopifnot(all(out$trait[!is.na(out$trait)] %in% names(traits)))
write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

flag_text <- c(
  status_note,
  `Haplopteris dareicarpa` = "Sterile and fertile fronds differ in shape (question 7)."
)
n_mapped <- out |>
  filter(!is.na(trait)) |>
  count(taxon_name, name = "n_mapped_rows")
taxa |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = "accepted",
    flag = unname(flag_text[block])
  ) |>
  bind_rows(tibble(
    taxon_name = "Adiantum hispidulum",
    taxon_rank = "species",
    status = "not included",
    flag = "Named in the Notes of the genus (p. 115) only; no description, not scored."
  )) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")

if (length(loose)) {
  message("Pieces matched inside, not at the start: ", length(loose))
  print(
    desc_sheet[loose, ] |> select(block, piece, raw),
    n = 200,
    width = 160
  )
}
message(
  nrow(out),
  " rows: ",
  sum(!is.na(out$trait)),
  " mapped, ",
  sum(is.na(out$trait)),
  " unmapped"
)
