# Build raw/trait_data.csv for Hovenkamp (2013), Polypodiaceae, Flora of
# Peninsular Malaysia Series I vol. 2: 97--198. Run from the repository root.
#
# Born-digital PDF: rows come from the PDF text layer (segment_source.R). Every
# Description sentence is split into ";" clauses and "," pieces outside
# parentheses (Jaman_2020 pattern). The pieces to score are listed by hand in
# raw/scored_pieces.txt; every other piece is kept verbatim as an unmapped row
# (consecutive unscored pieces of one clause form one row, length-to-width
# "index" pieces a row of their own). Fern mappings follow scoring_rules.md,
# "Ferns"; sterile, fertile, nest, foliage, simple and pinnatifid fronds are
# kept apart in entity_measured. Hedged statements and observations stated for
# other regions ("elsewhere ...") are not scored. Writes trait_data.csv,
# unmapped_terms.csv and taxon_flags.csv.
source("data/Hovenkamp_2013/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

traits <- yaml::read_yaml("config/traits.yml")$traits$elements
raw_dir <- "data/Hovenkamp_2013/raw"
PM <- "Peninsular Malaysia"
Q <- \(n) paste0("(Hovenkamp_2013 question ", n, ")")

paras <- paras |> mutate(text_n = flora_norm(text))
taxa <- paras |> distinct(block, rank)
stopifnot(identical(
  c(table(taxa$rank)),
  c(family = 1L, genus = 14L, species = 64L, variety = 4L)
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
  wood = "woodiness",
  sub = "plant_growth_substrate",
  cr = "rhizome_form",
  rf = "rhizome_form",
  ssh = "stem_shape",
  sth = "stem_hairs",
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
  con = "leaf_constitution",
  hr = "leaf_hairs_adult_leaves",
  nec = "extrafloral_nectaries",
  col = "leaf_surface_colour",
  gla = "leaf_glaucousness",
  pend = "leaf_pendulousness",
  phen = "leaf_phenology",
  disp = "dispersers",
  synd = "dispersal_syndrome"
)
# LLW, FLW: "a × b" of a lamina, of a pinna or lobe. FN: pairs of pinnae.
num_codes <- list(
  LLW = c("leaf_length", "leaf_width"),
  LL = "leaf_length",
  LW = "leaf_width",
  FLW = c("leaflet_length", "leaflet_width"),
  FL = "leaflet_length",
  FW = "leaflet_width",
  FN = "leaflet_count",
  NL = "leaf_count",
  PL = "petiole_length",
  PW = "petiole_width",
  SL = "stem_length",
  HE = "plant_height_epiphyte"
)
note_text <- c(
  phyl = "Two rows of phyllopodia on the upper side of the rhizome, so fronds in two rows.",
  pedate = "Printed with \"pedately\", which has no level.",
  climb = paste(
    "Climbing rhizome of an epiphyte or low climber, not a climbing plant form",
    Q(9)
  ),
  caudate = "\"Caudate\" has no level of its own.",
  narrowed = "Printed \"monomorphic or\" with a narrowed fertile part.",
  higher = "\"Rarely higher\" has no number.",
  belv = "Size without the fertile spike at the tip.",
  dura = paste(
    "Range of the whole species, wider than that of the variety in Peninsular Malaysia; only the maximum, which both share, is scored",
    Q(3)
  ),
  longissima = paste(
    "Species range, which includes varieties not found in Peninsular Malaysia; the largest size is not scored",
    Q(3)
  ),
  scales = paste("Scales are not hairs", Q(6)),
  longer = "\"Or longer\": the upper end is open, so it is not scored.",
  sheen = "Bluish green sheen of the living frond.",
  querc = paste(
    "The length, printed \"1--25(--30)\" with an index of 4--6, is a misprint and is not scored",
    Q(4)
  ),
  drought = paste("Lamina falls in drought, midribs stay", Q(7)),
  pend = "\"Pendent epiphyte\".",
  gland = paste(
    "Very inconspicuous glandular hairs, stated for the genus",
    Q(10)
  ),
  holttum = paste("Cited from Holttum (1968)", Q(11)),
  holttumclimb = "Cited from Holttum (1968).",
  less = "\"Less than 20 cm\".",
  herb = "\"Herbaceous\" texture has no level.",
  angustate = "\"Cuneate-angustate\".",
  sinuate = "\"Sinuate\" has no level.",
  taper = "Length of the whole pinnatifid lamina.",
  raresimple = "Rarely simple.",
  lower = "Lower surface.",
  basal = "Lateral lobes.",
  rheo = paste("Plant of stream beds, often under water in floods", Q(8)),
  fork = "Forked several times into unequal or equal lobes.",
  three = "Three foliage fronds usually present on a plant.",
  over = "\"Over 25 m\": scored as a minimum.",
  fugacious = paste("Hairs sometimes soon lost", Q(5)),
  longlitho = paste(
    "The paragraph gives rocks both as usual and as rare",
    Q(4)
  ),
  baseacum = "\"Base and apex acuminate\": the base has no level."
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
      "^([A-Za-z]+)(?:=([^>@~#%]+))?(?:>([^@~#%]+))?(?:\\{([^}]+)\\})?",
      "([~@][^#%]*)?(?:%([a-z]+))?(!min)?(?:#([a-z]+))?$"
    )
  )
  # "@entity" and "~commonness" come in either order, "!min" after them
  tail <- coalesce(m[, 6], "")
  tibble(
    code = m[, 2],
    terms = str_squish(m[, 3]),
    levels = coalesce(str_squish(m[, 4]), str_squish(m[, 3])),
    num = m[, 5],
    entity = str_match(tail, "@([^~!]+)")[, 2],
    cq = str_match(tail, "~([^@!]+)")[, 2],
    min_only = str_detect(tail, fixed("!min")) | !is.na(m[, 8]),
    form = m[, 7],
    note = unname(note_text[m[, 9]]),
    note_key = m[, 9]
  )
}
# PIN: a pinnate frond is both pinnately compound and compound
pinnate <- paste(
  "div=pinnate>pinnately_compound",
  "cmp=pinnate>compound",
  sep = " ; "
)
scores <- sheet |>
  mutate(
    scores = str_replace(scores, "\\bPIN\\b", pinnate),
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

first_num <- "\\(?\\d[\\d.\u2013()]*"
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
  if (s$code == "FN" && is.na(s$num)) {
    txt <- paste(str_extract(raw, first_num), "mm")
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
  if (s$min_only) {
    n$value_type <- "minimum"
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
      unit = coalesce(c(FN = "pairs", NL = "{count}")[s$code], unit),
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
      form = s$form,
      notes = s$note,
      source_id = if_else(
        str_starts(coalesce(s$note_key, ""), "holttum"),
        "Holttum_1968",
        NA_character_
      ),
      trait_value_raw = s$raw,
      pdf_page = s$pdf_page,
      printed_page = s$printed_page,
      source_section = s$source_section
    )
})
# Lobes of a pinnatifid or trilobed lamina are not true leaflets
cut_lamina <- mapped |>
  filter(
    trait == "leaf_lamina_division",
    str_detect(trait_value_clean, "pinnatifid|tripartite")
  ) |>
  distinct(block) |>
  pull()
add_note <- \(notes, new) str_c(coalesce(str_c(notes, " "), ""), new)
mapped <- mapped |>
  mutate(
    notes = case_when(
      str_starts(trait, "leaflet_") &
        block %in% c(cut_lamina, "Christiopteris tricuspis") ~
        add_note(
          notes,
          paste("Lobes of a lamina that is not fully pinnate", Q(1))
        ),
      !is.na(form) ~ add_note(
        notes,
        paste("Informal form of the species", Q(12))
      ),
      .default = notes
    )
  )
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
  rhizome = "rhizomes?",
  internodes = "internodes?",
  scales = "scales?",
  `nest frond` = "nest\\)?( sterile)? fronds?",
  `foliage frond` = "foliage fronds?",
  `fertile frond` = "fertile (fronds?|lamina|parts?)",
  `sterile frond` = "sterile (fronds?|lamina)",
  phyllopodia = "phyllopodia",
  stipe = "stipes?",
  hydathodes = "hydathodes?",
  nectaries = "nectaries",
  venation = "veins?|venation|veinlets?|areoles?",
  sori = "sori|sorus|soral|coenosori",
  paraphyses = "paraphys[ei]s",
  sporangia = "sporangia|sporangium|annulus",
  spores = "spores?|perine|perispore",
  hairs = "hairs?|indument(um)?|acumens?|rays?",
  pinnae = "pinnae?|segments?|lobes?",
  lamina = "lamina|blade|costa|midrib|rachis",
  frond = "fronds?|ferns?"
)
organ_in <- function(x) {
  # "0.2 times as long as the lamina" describes the stipe before it
  lx <- str_remove(str_to_lower(x), "times .*as long as (the )?(lamina|stipe)")
  at <- map_int(organ_words, \(w) {
    coalesce(str_locate(lx, paste0("\\b(", w, ")(?![a-z])"))[1, 1], 9999L)
  })
  if (all(at == 9999L)) NA_character_ else names(organ_words)[which.min(at)]
}
# Numbers that look misprinted: kept verbatim, with a question
misprints <- tribble(
  ~block                                       , ~wording           ,
  "Leptochilus macrophyllus var. pedunculatus" , "8 \u00d7 21.5 cm" ,
  "Microsorum scolopendria"                    , "8\u20137 mm"      ,
  "Goniophlebium prainii"                      , "3.5\u20132.2"
)
stopifnot(pmap_lgl(misprints, \(block, wording) {
  any(str_detect(pieces$text[pieces$block == block], fixed(wording)))
}))
used <- unlist(map2(desc_sheet$pid, desc_sheet$more, \(a, n) a:(a + n)))
rest <- pieces |>
  mutate(
    named = map_chr(text, organ_in),
    organ = named,
    used = pid %in% used,
    is_index = str_detect(text, "\\bindex\\b")
  ) |>
  group_by(sentence) |>
  fill(organ) |>
  ungroup() |>
  mutate(
    organ = coalesce(organ, "frond"),
    run = consecutive_id(clause, used, is_index)
  ) |>
  filter(!used) |>
  summarise(
    block = first(block),
    rank = first(rank),
    organ = first(organ),
    is_index = first(is_index),
    trait_value_raw = paste(text, collapse = ", "),
    pdf_page = first(pdf_page),
    printed_page = first(printed_page),
    .by = run
  ) |>
  mutate(
    notes = flora_unmapped_note(
      organ,
      if_else(
        is_index,
        "length to width ratio",
        flora_character_of(trait_value_raw)
      ),
      if_else(
        is_index,
        paste("index: length divided by width", Q(2)),
        NA_character_
      )
    ),
    notes = if_else(
      map2_lgl(block, trait_value_raw, \(b, r) {
        w <- misprints$wording[misprints$block == b]
        length(w) > 0 && any(str_detect(r, fixed(w)))
      }),
      str_c(
        notes,
        if_else(str_count(notes, fixed("|")) < 2, " | ", "; "),
        "looks misprinted ",
        Q(4)
      ),
      notes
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
        "Note",
        "Notes",
        "Uses"
      ),
    rank %in% c("family", "genus", "species", "variety")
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
own <- mapped |> filter(rank %in% c("species", "variety"))
members <- taxa |>
  filter(rank == "species") |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = block,
    rank
  )
varieties <- taxa |>
  filter(rank == "variety") |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2),
    rank
  )
# Shared by the whole family; "Ferns" and "herbaceous" are stated once.
copied <- flora_copy_down(
  higher |> filter(trait %notin% c("dispersers", "dispersal_syndrome")),
  own |> filter(rank == "species"),
  members
)
rejected <- attr(copied, "rejected")
if (NROW(rejected)) {
  print(rejected, n = 100, width = 200)
}
inherited <- flora_inherit_infraspecific(
  bind_rows(own, copied |> mutate(rank = "species")),
  varieties
)

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  higher |> mutate(rank_scored_from = NA_character_),
  copied,
  inherited,
  rest |> select(-run, -organ, -is_index),
  sec_unmapped
) |>
  select(-any_of("rank")) |>
  left_join(taxa, by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # Species descriptions describe the species in Peninsular Malaysia; family
    # and genus values and copied rows have no region.
    population_region = if_else(
      rank %in% c("species", "variety") & is.na(rank_scored_from),
      PM,
      NA_character_
    ),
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
  `Belvisia validinervis` = "Species description includes varieties of other regions; largest sizes not scored (question 3).",
  `Belvisia mucronata` = "Species description includes varieties of other regions (question 3).",
  `Microsorum pteropus` = "Rheophyte scored as semiaquatic (question 8).",
  `Drynaria quercifolia` = "Pinna length misprinted, not scored (question 4)."
)
n_mapped <- out |>
  filter(!is.na(trait)) |>
  count(taxon_name, name = "n_mapped_rows")
bind_rows(
  taxa |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = "accepted",
      flag = unname(flag_text[block])
    ),
  tibble(
    taxon_name = "Leptochilus minor",
    taxon_rank = "species",
    status = "not included",
    flag = "Mentioned under Leptochilus (p. 135) only; no description, not scored."
  )
) |>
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
