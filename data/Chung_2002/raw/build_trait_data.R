# Chung_2002: extract traits from the Tree Flora of Sabah and Sarawak
# Proteaceae treatment (R. C. K. Chung 2002, TFSS vol. 4: 169--201). Input is
# the PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Chung_2002/raw/trait_data.csv      mapped and unmapped records
#   data/Chung_2002/raw/unmapped_terms.csv  summary of unmapped records
#   data/Chung_2002/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Tawan_2004: each description is split into sentences (one
# organ each), ";" pieces and "," chunks. A chunk takes the organ it starts
# with, else the organ of its piece or sentence. Every clause that scores
# nothing stays as an unmapped row.
#
# Proteaceae specifics:
# - Heliciopsis has "Unlobed leaves" and "Deeply lobed leaves", described
#   apart: entity_measured keeps them apart for every leaf trait.
# - One perianth whorl of four tepals: perianth length -> flower_sepal_length.
# - Colours and gloss are of dried specimens ("when dry"): not scored.
# - Helicia sp. A (p. 189) is unnamed: kept as unmapped rows.
suppressPackageStartupMessages(library(tidyverse))
source("data/Chung_2002/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Chung_2002/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary
local_terms <- list(
  leaf_petiole_presence = c(
    "\\bsessile\\b" = "petiole_absent",
    "\\bpetiol(ed|ate)\\b" = "petiole_present"
  ),
  leaf_lobation = c("\\bunlobed\\b" = "unlobed"),
  leaf_margin = c("\\bteeth\\b" = "toothed"),
  leaf_base_shape = c("\\bnearly auriculate\\b" = ""),
  leaf_intramarginal_vein = c(
    "\\bintramarginal veins?\\b" = "intramarginal_vein_present"
  ),
  flower_anther_dehiscence = c("\\blengthwise\\b" = "longitudinal_slit"),
  flower_gynoecium_placentation = c("\\bfrom top of the cavity\\b" = "apical"),
  fruit_shape = c("\\bflattened laterally\\b" = "flattened"),
  fruit_surface_texture = c("\\bvertical ribs\\b" = "ribbed"),
  seed_shape = c("\\bhemispheric(al)?\\b" = "hemispheric")
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# ---- organs -------------------------------------------------------------------

sent_organs <- bind_rows(
  tribble(
    ~organ         , ~re                    ,
    "leaves"       , "^unlobed leaves\\b"   ,
    "lobed leaves" , "^deeply lobed leaves" ,
    "sapwood"      , "^sapwood\\b"          ,
    "stipules"     , "^stipules\\b"
  ),
  flora_sent_organs
)
leaf_organs <- bind_rows(
  tribble(
    ~organ    , ~re                    ,
    "lobes"   , "^(with .* )?lobes\\b" ,
    "sinuses" , "^sinuses\\b"
  ),
  flora_part_organs
)
other_organs <- bind_rows(
  tribble(
    ~organ     , ~re                                 ,
    "rachis"   , "^rachis\\b"                        ,
    "segments" , "^(perianth-)?segments\\b"          ,
    "limb"     , "^limb\\b"                          ,
    "stamens"  , "^stamens\\b"                       ,
    "filament" , "^filaments\\b"                     ,
    "anthers"  , "^male flower with anthers\\b"      ,
    "ovary"    , "^female flower with ovary\\b"      ,
    "disc"     , "^disk"                             ,
    "tip"      , "^tip\\b"                           ,
    "stipe"    , "^at base (shortly )?contracted\\b" ,
    "exocarp"  , "^exocarp\\b"                       ,
    "mesocarp" , "^mesocarp\\b"                      ,
    "endocarp" , "^endocarp\\b"                      ,
    "seeds"    , "^seeds?\\b"
  ),
  # leaf parts; "apex" of another organ stays with it
  filter(flora_part_organs, organ %notin% c("base", "margin", "apex"))
)

dims_re <- "\\d.*×.*\\bcm\\b"
# "tomentose, glabrescent and finally glabrous": one state that changes with age
aging_re <- paste0(
  "^(soon[- ]|late-|later |finally |becoming |soon becoming )*",
  "(glabrescent|glabrous)\\b"
)
split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    parts <- if (str_detect(s_org, "leaves")) leaf_organs else other_organs
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      start <- if (s_org == "leaves" && pi > 1) "lamina" else s_org
      cur <- coalesce(flora_match_organ(pieces[pi], parts), start)
      chunks <- flora_split_pieces(pieces[pi], ",")
      own <- map_chr(chunks, flora_match_organ, parts)
      owners <- accumulate(own, \(a, b) coalesce(b, a), .init = cur)[-1]
      # one clause per run of alternatives
      listed <- owners %in%
        c("lamina", "base", "margin", "apex") |
        owners == "leaves" & str_detect(chunks, "spiral|opposite|verticill")
      size <- str_detect(chunks, dims_re)
      aging <- str_detect(chunks, aging_re) &
        str_detect(lag(chunks, default = ""), flora_hair_re)
      joined <- owners == lag(owners, default = "") &
        (aging |
          listed &
            lag(listed, default = FALSE) &
            size == lag(size, default = FALSE))
      tibble(piece = pi, chunk = cumsum(!joined), organ = owners, chunks) |>
        summarise(
          text = paste(chunks, collapse = ", "),
          .by = c(piece, chunk, organ)
        ) |>
        mutate(piece_text = pieces[pi])
    }) |>
      mutate(sentence = si, sent_organ = s_org, sent_text = s)
  }) |>
    # "young parts subangular, laxly hairy, older ones terete, glabrous"
    mutate(
      young = case_when(
        str_detect(text, "\\byoung|\\btips\\b") ~ TRUE,
        str_detect(text, "\\bolder\\b") ~ FALSE
      )
    ) |>
    group_by(sentence, piece) |>
    fill(young) |>
    ungroup() |>
    mutate(young = coalesce(young, FALSE))
}

# ---- scorers ------------------------------------------------------------------

row <- flora_row
cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, x, dict, em)
}
len_rows <- function(trait, x, keyword = "long\\b", em = NA, notes = NA) {
  l <- flora_grab(x, keyword)
  if (!is.na(l)) {
    flora_value_rows(
      trait,
      l,
      em = as.character(em),
      notes = as.character(notes),
      cq_text = x
    )
  }
}
# the number after `before` in `x`
n_rows <- function(trait, x, before = "", notes = NA_character_) {
  n <- str_match(x, paste0(before, "(\\d+(?:\\((?:–|--)\\d+\\))?)"))[, 2]
  if (!is.na(n)) flora_count_rows(trait, x, n, notes = notes, cq_text = n)
}
dry_re <- "\\bdry(ing)?\\b"
misprint <- "petiole (0.5–)0.8–1.4 mm long"

leaf_hairs <- function(lx, em, note = NA_character_) {
  cat_rows("leaf_hairs_adult_leaves", lx, em) |>
    mutate(notes = coalesce(note, notes))
}

score_chunk <- function(cl) {
  x <- cl$text
  lx <- str_to_lower(x)
  if (
    str_detect(lx, dry_re) ||
      x == misprint ||
      str_detect(cl$sent_text, "\\(immature\\)") ||
      cl$organ == "twigs" && cl$young
  ) {
    return(NULL)
  }
  leaf_em <- case_when(
    str_detect(cl$sent_text, "^Unlobed") ~ "unlobed leaf",
    str_detect(cl$sent_text, "^Deeply") ~ "deeply lobed leaf"
  )
  sex <- str_to_lower(
    str_extract(paste(cl$text, cl$sent_text, sep = " "), "^(Fem|M|fem|m)ale")
  ) |>
    coalesce(str_to_lower(str_extract(cl$sent_text, "^(Fem|M)ale")))
  flower_em <- if (is.na(sex)) NA_character_ else paste(sex, "flower")
  infl_em <- if (is.na(sex)) NA_character_ else paste(sex, "inflorescence")
  out <- switch(
    cl$organ,
    habit = if (!str_detect(lx, "sometimes treelets")) {
      bind_rows(
        cat_rows("plant_growth_form", lx),
        len_rows("plant_height", x, "tall"),
        len_rows("plant_diameter_breast_height", x, "diameter")
      )
    },
    bark = bind_rows(
      cat_rows("bark_colour", lx),
      cat_rows("bark_texture", lx)
    ),
    twigs = bind_rows(
      cat_rows("stem_shape", lx, "twigs"),
      # "initially hairy, glabrescent"
      if (!str_detect(lx, "glabrescent")) cat_rows("stem_hairs", lx)
    ),
    stipules = cat_rows("leaf_stipule_presence", lx),
    leaves = bind_rows(
      if (cl$chunk == 1 && cl$piece == 1 && !is.na(leaf_em)) {
        row("leaf_lobation", "unlobed", raw = x)
      },
      if (is.na(leaf_em)) cat_rows("leaf_lobation", lx),
      cat_rows("leaf_phyllotaxis", lx, leaf_em),
      cat_rows("leaf_arrangement", lx, leaf_em),
      cat_rows("leaf_constitution", lx, leaf_em),
      if (cl$piece == 1) cat_rows("leaf_petiole_presence", lx, leaf_em),
      if (lx == "entire") cat_rows("leaf_margin", lx),
      if (lx == "glabrous") leaf_hairs(lx, leaf_em),
      if (str_detect(lx, "glabrous except midrib")) {
        leaf_hairs("hairy", leaf_em, "Hairs stated on the midrib.")
      }
    ),
    `lobed leaves` = bind_rows(
      if (str_detect(lx, "^deeply") && !str_detect(lx, "unknown")) {
        row("leaf_lobation", "deeply_lobed", "lobed_deep", raw = x)
      },
      flora_dim_rows(
        c("leaf_length", "leaf_width"),
        x,
        flora_grab_dims,
        em = leaf_em
      ),
      if (str_detect(lx, "glabrous$")) leaf_hairs("glabrous", leaf_em)
    ),
    lobes = if (str_detect(lx, "hairy below$")) leaf_hairs(lx, leaf_em),
    lamina = if (str_detect(x, dims_re)) {
      flora_dim_rows(
        c("leaf_length", "leaf_width"),
        x,
        flora_grab_dims,
        em = leaf_em
      )
    } else {
      bind_rows(
        cat_rows("leaf_shape", lx, leaf_em),
        if (is.na(leaf_em)) cat_rows("leaf_lobation", lx)
      )
    },
    base = cat_rows("leaf_base_shape", lx, leaf_em),
    margin = bind_rows(
      cat_rows("leaf_margin", lx, leaf_em),
      cat_rows("leaf_margin_posture", lx, leaf_em)
    ),
    # lobes have an apex too
    apex = if (cl$sent_organ == "leaves") {
      cat_rows("leaf_apex_shape", lx, leaf_em)
    },
    midrib = if (lx == "hairy") {
      leaf_hairs(lx, leaf_em, "Hairs stated on the midrib.")
    },
    `lateral veins` = cat_rows("leaf_intramarginal_vein", lx, leaf_em),
    petiole = bind_rows(
      len_rows("petiole_length", x, em = leaf_em),
      len_rows("petiole_width", x, "thick", em = leaf_em)
    ),
    `male inflorescences` = ,
    `female inflorescences` = ,
    inflorescences = bind_rows(
      # "solitary" is said of the inflorescence, not of the flowers
      cat_rows("inflorescence_type", str_remove(lx, "solitary.*"), infl_em),
      if (str_detect(lx, "long$")) {
        len_rows("inflorescence_length", x, em = infl_em)
      }
    ),
    bracts = len_rows("flower_bract_length", x),
    flowers = bind_rows(
      cat_rows("flower_perianth_symmetry", lx),
      cat_rows("flower_structural_sex_type", str_remove(lx, " \\(.*")),
      # the family: "bisexual or unisexual (plants dioecious)"
      if (!str_detect(lx, "bisexual or")) cat_rows("sex_type", lx)
    ),
    pedicel = if (!str_detect(lx, "from base")) {
      len_rows("pedicel_length", x, em = flower_em)
    },
    perianth = len_rows(
      "flower_sepal_length",
      x,
      "(long)?",
      em = flower_em,
      notes = "Perianth (tepal) length scored as sepal length."
    ),
    segments = n_rows("flower_perianth_merism", x, "segments[^\\d]* "),
    stamens = n_rows("flower_fertile_stamens_count", x, "^stamens "),
    filament = if (str_detect(lx, "connate with tepals")) {
      row(
        "flower_filament_fusion_categorical",
        "connate with tepals",
        "adnate",
        raw = x
      )
    },
    anthers = bind_rows(
      cat_rows("flower_anther_attachment", lx),
      cat_rows("flower_anther_orientation", lx),
      cat_rows("flower_anther_dehiscence", lx),
      # sterile anthers of female flowers (H. mahmudii)
      if (!str_detect(cl$piece_text, "sterile")) {
        len_rows("flower_anther_length", x, em = flower_em)
      }
    ),
    connective = if (str_detect(lx, "apiculate")) {
      row(
        "flower_anther_connective_extension",
        "apiculate",
        "present_general",
        raw = x
      )
    },
    ovary = bind_rows(
      cat_rows("flower_ovary_position", lx),
      if (str_detect(lx, "loculed")) {
        n_rows(
          "flower_structural_carpels_count",
          x,
          notes = "Ovary locules counted as carpels."
        )
      }
    ),
    style = cat_rows("flower_style_shape", lx),
    ovule = bind_rows(
      n_rows(
        "flower_ovules_per_functional_carpel_count",
        x,
        "^ovules ",
        notes = "Ovules per ovary (one locule)."
      ),
      cat_rows("flower_gynoecium_placentation", lx)
    ),
    fruits = bind_rows(
      cat_rows("fruit_type", lx),
      cat_rows("fruit_shape", lx),
      cat_rows("fruit_dehiscence", lx),
      flora_size_rows("fruit_length", "fruit_width", x),
      cat_rows("fruit_surface_hairs", lx),
      cat_rows("fruit_surface_texture", lx)
    ),
    pericarp = bind_rows(
      cat_rows("fruit_surface_texture", lx),
      len_rows("fruit_wall_thickness", x, "thick")
    ),
    seeds = bind_rows(
      n_rows("seeds_per_fruit", x, "(?i)^(?:or )?seeds? "),
      cat_rows("seed_shape", lx)
    )
  )
  if (is.null(out) || !nrow(out)) {
    return(NULL)
  }
  # "Seed 1, nearly globose, or seeds 2" (Heliciopsis, p. 190)
  if (cl$organ == "seeds" && str_detect(cl$piece_text, "or seeds 2")) {
    out <- mutate(
      out,
      value_type = case_when(
        trait != "seeds_per_fruit" ~ value_type,
        trait_value_clean == "1" ~ "minimum",
        .default = "maximum"
      )
    )
  }
  # the whole chunk; a size keeps the measurement as its raw text
  whole <- out$value_type == "mode" |
    str_detect(coalesce(out$unit, ""), "count")
  mutate(out, trait_value_raw = if_else(whole, x, trait_value_raw))
}

parse_description <- function(p) {
  # "Flowers: pedicels ...", "Twigs: young parts ..."
  text <- flora_norm(str_replace_all(
    p$text,
    "(?<=[Ff]lowers|\\(immature\\)|Twigs):",
    ";"
  ))
  cl <- split_clauses(text)
  cl$rows <- map(seq_len(nrow(cl)), \(i) score_chunk(as.list(cl[i, ])))
  cl <- flora_chunk_pages(cl, text, p)
  scored <- !map_lgl(cl$rows, is.null)
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, piece_text, rows) |>
    unnest(rows) |>
    # an unqualified state beside a rarer one is the usual state; "rarely
    # subterminal" qualifies the position, not "racemose"
    mutate(
      cq = flora_usually(cq, value_type == "mode"),
      .by = c(sentence, piece, trait, entity_measured)
    ) |>
    mutate(cq = if_else(trait_value %in% "racemose", NA_character_, cq)) |>
    select(-sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        if_else(
          str_detect(sent_organ, "leaves") & !str_detect(organ, "leaves"),
          paste("leaf", organ),
          organ
        ),
        flora_character_of(text),
        case_when(
          str_detect(text, "\\bunknown\\b") ~ "organ unknown",
          text == misprint ~
            "likely misprint; not scored (Chung_2002 question 1)",
          str_detect(text, dry_re) ~ "dried specimen",
          str_detect(sent_text, "\\(immature\\)") ~ "immature",
          .default = NA_character_
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped, unmapped) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions and later sections ------------------------------------------

unnamed <- "Helicia sp. A"
desc_paras <- paras |>
  filter(section == "Description", block != unnamed) |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))
stopifnot(!anyDuplicated(desc_paras$block))
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

# one unmapped row per sentence
later <- paras |>
  filter(
    section %notin%
      c("Description", "Nomenclature") |
      section == "Description" & block == unnamed
  ) |>
  mutate(trait_value_raw = map(text, flora_split_sentences)) |>
  select(block, section, pdf_page, printed_page, trait_value_raw) |>
  unnest(trait_value_raw) |>
  transmute(
    block,
    trait = NA_character_,
    trait_value_raw = str_squish(trait_value_raw),
    notes = flora_unmapped_note(
      "section",
      "text",
      if_else(
        block == unnamed,
        "unnamed species; not scored (Chung_2002 question 2)",
        str_to_lower(section)
      )
    ),
    source_section = section,
    pdf_page,
    printed_page
  )

# ---- copy-down and assembly ---------------------------------------------------

taxa <- desc_paras |>
  filter(rank %in% c("species", "variety")) |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2),
    rank,
    text
  )
copied <- flora_copy_down(
  higher_rows = filter(own, rank %in% c("family", "genus")),
  # a value of the unlobed leaves is a value of the species
  own_rows = mutate(
    own,
    entity_measured = if_else(
      entity_measured %in%
        c("unlobed leaf", "male inflorescence", "female inflorescence"),
      NA_character_,
      entity_measured
    )
  ),
  members = select(taxa, -text)
)
fruits_unknown <- taxa$block[str_detect(taxa$text, "[Ff]ruits unknown")]
flowers_unknown <- taxa$block[str_detect(taxa$text, "Flowers unknown")]
copied <- copied |>
  filter(
    !(block %in% fruits_unknown & str_detect(trait, "^(fruit|seed)")),
    !(block %in% flowers_unknown & str_detect(trait, "^(flower|inflor)"))
  )

out <- bind_rows(own, copied, later) |>
  left_join(distinct(paras, block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # a TFSS species description describes the taxon in Sabah and Sarawak;
    # copied values have no region
    population_region = if_else(
      taxon_rank %in%
        c("species", "variety") &
        is.na(rank_scored_from) &
        !is.na(trait),
      "Sabah and Sarawak",
      NA_character_
    ),
    form = NA_character_,
    entity_measured,
    trait,
    trait_value_raw,
    trait_value,
    trait_value_clean,
    value_type,
    unit,
    source_section,
    pdf_page,
    printed_page,
    notes,
    source_id = NA_character_
  ) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", "variety")),
    taxon_name,
    pdf_page
  ) |>
  flora_finalise(traits)

write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

flags <- paras |>
  distinct(taxon_name = block, taxon_rank = rank) |>
  mutate(
    status = if_else(taxon_name == unnamed, "unnamed", "accepted"),
    n_mapped_rows = map_int(taxon_name, \(t) {
      sum(out$taxon_name == t & !is.na(out$trait))
    }),
    flag = case_when(
      taxon_name == unnamed ~
        "Unnamed species: description kept as unmapped rows, not scored.",
      taxon_rank == "variety" ~
        "The only variety in the region: it carries the description of the species.",
      taxon_name %in% c("Helicia robusta", "Helicia serrata") ~
        "No description at species rank: see the variety.",
      taxon_name %in% fruits_unknown ~
        "Fruits unknown: no fruit value copied down.",
      taxon_name %in% flowers_unknown ~
        "Flowers unknown: no flower or inflorescence value copied down.",
      .default = ""
    )
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
