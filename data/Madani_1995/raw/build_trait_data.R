# Madani_1995: extract traits from the Tree Flora of Sabah and Sarawak
# Rhizophoraceae treatment (L. Madani & K. M. Wong 1995, TFSS vol. 1: 321--349).
# Input is the PDF text layer (2007 electronic version), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Madani_1995/raw/trait_data.csv      mapped and unmapped records
#   data/Madani_1995/raw/unmapped_terms.csv  summary of unmapped records
#   data/Madani_1995/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Tawan_2004: each description is split into sentences (one
# organ each), ";" pieces and "," chunks. A chunk takes the organ it starts
# with, else the organ of its piece or sentence. Every clause that scores
# nothing stays as an unmapped row.
#
# Rhizophoraceae specifics:
# - The hypocotyl grows out of the fruit on the tree: its size and shape are
#   neither fruit nor seed. "Germination viviparous" -> dispersal_unit.
# - Breathing roots (pneumatophores) have no level (Bojo_1995 question 4).
# - "1-celled" ovaries are ovaries whose cells are not separated (family
#   description): not scored as one carpel.
# - Fruits are measured without the persistent calyx-tube where the text gives
#   both; the calyx-tube is not scored.
# - Carallia sp. 1--5 are unnamed: kept as unmapped rows.
suppressPackageStartupMessages(library(tidyverse))
source("data/Madani_1995/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Madani_1995/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary
local_terms <- list(
  stem_base_form = c("\\bbuttress(ed|es)\\b" = "buttressed"),
  bark_texture = c(
    "\\bfinely cracked\\b" = "",
    "\\b(rough|cracking)-fissured\\b" = "furrowed"
  ),
  leaf_constitution = c("\\bsucculent\\b" = "fleshy"),
  leaf_intramarginal_vein = c(
    "\\bsubmarginal vein\\b" = "intramarginal_vein_present"
  ),
  inflorescence_type = c(
    "\\bin (each|a) leaf axil\\b|\\bin leaf[- ]axils\\b" = "axillary",
    "\\bin the axils of leaf-scars\\b" = "axillary"
  ),
  flower_petal_shape = c(
    "\\b2-lobed\\b|\\bbilobed\\b" = "bilobed",
    "\\bsuborbicular\\b" = "orbicular",
    "\\bobovate\\b" = "obovate",
    "\\belliptic\\b" = "elliptical"
  ),
  flower_ovary_position = c(
    "\\bsemi-inferior\\b" = "half_inferior",
    "\\binferior\\b" = "inferior"
  ),
  flower_style_shape = c("\\bconical\\b" = "conical"),
  flower_gynoecium_placentation = c("\\bapically attached\\b" = "apical"),
  fruit_shape = c("\\bobpyriform\\b.*" = ""),
  fruit_fleshiness = c("\\bpulpy\\b" = "fleshy"),
  dispersal_unit = c("\\bviviparous\\b" = "seedling"),
  seedling_germination_location = c("\\bepigeal\\b" = "epigeal")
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
    ~organ     , ~re            ,
    "sapwood"  , "^sapwood\\b"  ,
    "stipules" , "^stipules\\b"
  ),
  flora_sent_organs
)
leaf_organs <- bind_rows(
  tribble(
    ~organ          , ~re              ,
    "petiole"       , "^stalks?\\b"    ,
    "stipules"      , "^stipules?\\b"  ,
    "lower surface" , "^lower side\\b"
  ),
  flora_part_organs
)
other_organs <- bind_rows(
  tribble(
    ~organ        , ~re                                                          ,
    "buttresses"  , "^((often|sometimes) )?(with )?((small|short) )*buttress"    ,
    "stilt roots" , "^((sometimes|and) )*(with )?((small|short) )*stilt-roots"   ,
    "calyx lobes" , "^calyx-lobes"                                               ,
    "calyx"       , "^(flowers? (with )?)?calyx(?!-lobes)|^the tube\\b|^tube\\b" ,
    "petals"      , "^(flower )?petals\\b"                                       ,
    "stamens"     , "^stamens\\b"                                                ,
    "filament"    , "^filaments\\b"                                              ,
    "pedicel"     , "^(flowers with )?stalks?\\b"                                ,
    "hypocotyl"   , "^hypocotyl\\b"                                              ,
    "germination" , "^(seed )?germination\\b"                                    ,
    "seeds"       , "^seeds?\\b|^[^,]*-seeded$"
  ),
  # leaf parts; "apex" of another organ stays with it
  filter(flora_part_organs, organ %notin% c("base", "margin", "apex"))
)

dims_re <- "\\d.*×.*\\bcm\\b"
split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    parts <- if (s_org == "leaves") leaf_organs else other_organs
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      cur <- coalesce(flora_match_organ(pieces[pi], parts), s_org)
      chunks <- flora_split_pieces(pieces[pi], ",")
      own <- map_chr(chunks, flora_match_organ, parts)
      tibble(
        piece = pi,
        organ = accumulate(own, \(a, b) coalesce(b, a), .init = cur)[-1],
        text = chunks,
        piece_text = pieces[pi]
      )
    }) |>
      mutate(sentence = si, sent_organ = s_org)
  })
}

# ---- scorers ------------------------------------------------------------------

row <- flora_row
cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, x, dict, em)
}
len_rows <- function(trait, x, keyword = "long\\b", notes = NA_character_) {
  l <- flora_grab(x, keyword)
  if (!is.na(l)) flora_value_rows(trait, l, notes = notes, cq_text = x)
}
# the number after `before` and before `after` in `x`
n_rows <- function(trait, x, before = "", after = "", notes = NA_character_) {
  n <- str_match(x, paste0(before, "([(\\d][\\d()–]*)", after))[, 2]
  if (!is.na(n)) flora_count_rows(trait, x, n, notes = notes, cq_text = n)
}
petal_count_re <- "^petals [(\\d][\\d()–]*$"
misprints <- c("210 cm diameter", "style obscure or to 6 cm long")

score_chunk <- function(cl) {
  x <- cl$text
  lx <- str_to_lower(x)
  if (x %in% misprints || str_detect(lx, "\\bwhen (dry|young)\\b")) {
    return(NULL)
  }
  # stated of some genera only ("epigeal or in the mangrove species viviparous")
  if (str_detect(lx, "\\bin (the mangrove|rhizophora)\\b")) {
    return(NULL)
  }
  organ <- cl$organ
  # "calyx-tube ..., lobes 8" but "petals ..., the lobes 1/3 the length"
  if (organ == "lobes" && str_detect(cl$piece_text, "calyx")) {
    organ <- "calyx lobes"
  }
  in_fruit <- cl$sent_organ == "fruits"
  out <- switch(
    organ,
    habit = bind_rows(
      cat_rows("plant_growth_form", lx),
      cat_rows("stem_base_form", str_remove(lx, " and .*stilt-roots$")),
      cat_rows("root_system_type", str_extract(lx, "(sometimes )?[^,]*$")),
      len_rows("plant_height", x, "(tall)?$|tall\\b"),
      len_rows("plant_diameter_breast_height", x, "diameter")
    ),
    buttresses = if (!str_detect(lx, "if present")) {
      bind_rows(
        cat_rows("stem_base_form", str_remove(lx, " and .*stilt-roots$")),
        cat_rows("root_system_type", lx)
      )
    },
    `stilt roots` = cat_rows(
      "root_system_type",
      str_replace(lx, "at times", "sometimes")
    ),
    bark = bind_rows(
      cat_rows("bark_colour", lx),
      cat_rows("bark_texture", lx)
    ),
    leaves = if (str_detect(x, dims_re)) {
      flora_dim_rows(c("leaf_length", "leaf_width"), x, flora_grab_dims)
    } else {
      bind_rows(
        cat_rows("leaf_phyllotaxis", lx),
        cat_rows("leaf_arrangement", lx),
        cat_rows("leaf_constitution", lx),
        if (str_detect(lx, "submarginal")) {
          cat_rows("leaf_intramarginal_vein", lx)
        },
        if (str_detect(lx, "^(entire|leaves with entire)")) {
          cat_rows("leaf_margin", lx)
        },
        if (lx == "glabrous") cat_rows("leaf_hairs_adult_leaves", lx),
        if (!str_detect(lx, "stipules|margin|glabrescent|pubescent|dotted")) {
          cat_rows("leaf_shape", lx)
        }
      )
    },
    `lower surface` = if (
      str_detect(lx, "covered with") &&
        !str_detect(cl$piece_text, "glabrescent")
    ) {
      row("leaf_hairs_adult_leaves", "hairy", raw = x)
    },
    `lateral veins` = cat_rows("leaf_intramarginal_vein", lx),
    base = cat_rows("leaf_base_shape", lx),
    margin = bind_rows(
      cat_rows("leaf_margin", lx),
      cat_rows("leaf_margin_posture", lx)
    ),
    apex = cat_rows("leaf_apex_shape", lx),
    petiole = len_rows("petiole_length", x),
    stipules = bind_rows(
      if (str_detect(lx, "^stipules interpetiolar")) {
        row("leaf_stipule_presence", "stipules", "stipule_present", raw = x)
      },
      len_rows("leaf_stipule_length", x)
    ),
    inflorescences = bind_rows(
      cat_rows("inflorescence_type", lx),
      len_rows("inflorescence_length", x),
      n_rows("flowers_per_inflorescence", x, after = "-flowered"),
      n_rows("flowers_per_inflorescence", x, after = " flowers\\b")
    ),
    peduncle = len_rows("inflorescence_peduncle_length", x),
    flowers = bind_rows(
      cat_rows("inflorescence_type", lx),
      n_rows("flowers_per_inflorescence", x, after = "-flowered"),
      n_rows("flowers_per_inflorescence", x, "^Flowers ", " in a cyme"),
      len_rows("flower_length", x),
      cat_rows("flower_colour", lx),
      cat_rows("flower_perianth_symmetry", lx),
      cat_rows("flower_structural_sex_type", lx)
    ),
    pedicel = len_rows("pedicel_length", x),
    calyx = if (!in_fruit && cl$count_calyx) {
      n_rows("flower_perianth_merism", x, after = "-lobed", notes = calyx_note)
    },
    `calyx lobes` = if (!in_fruit) {
      bind_rows(
        if (cl$count_calyx) {
          n_rows(
            "flower_perianth_merism",
            x,
            "lobes ",
            "$",
            notes = calyx_note
          )
        },
        flora_size_rows(
          "flower_sepal_length",
          "flower_sepal_width",
          x,
          notes = "Calyx lobe size scored as sepal size."
        )
      )
    },
    petals = bind_rows(
      if (str_detect(x, petal_count_re)) {
        n_rows("flower_perianth_merism", x, notes = "Petals counted.")
      },
      if (lx == "free") cat_rows("flower_petal_fusion", lx),
      if (str_detect(lx, "^flower petals white$")) {
        cat_rows("flower_colour", lx)
      },
      if (!str_detect(lx, "apices|fringed|obtuse")) {
        cat_rows("flower_petal_shape", lx)
      },
      if (!str_detect(lx, "bristles|hairs")) {
        flora_size_rows("flower_petal_length", "flower_petal_width", x)
      }
    ),
    stamens = bind_rows(
      n_rows("flower_fertile_stamens_count", x, "^stamens ", "$"),
      len_rows("flower_stamen_length", x)
    ),
    filament = len_rows("flower_filament_length", x),
    anthers = bind_rows(
      cat_rows("flower_anther_attachment", lx),
      cat_rows("flower_anther_dehiscence", lx)
    ),
    ovary = bind_rows(
      cat_rows("flower_ovary_position", lx),
      if (!str_detect(lx, "\\b1-celled")) {
        bind_rows(
          n_rows(
            "flower_structural_carpels_count",
            x,
            after = "-celled",
            notes = "Ovary cells counted as carpels."
          ),
          n_rows(
            "flower_ovules_per_functional_carpel_count",
            x,
            "with ",
            " ovules per cell",
            notes = "Ovules per ovary cell."
          )
        )
      }
    ),
    ovule = bind_rows(
      cat_rows("flower_gynoecium_placentation", lx),
      n_rows(
        "flower_ovules_per_functional_carpel_count",
        x,
        "^ovules ",
        " per cell",
        notes = "Ovules per ovary cell."
      )
    ),
    style = bind_rows(
      cat_rows("flower_style_shape", lx),
      len_rows("flower_style_length", x)
    ),
    fruits = if (!str_detect(lx, "calyx")) {
      bind_rows(
        cat_rows("fruit_type", lx),
        cat_rows("fruit_shape", lx),
        cat_rows("fruit_fleshiness", lx),
        if (str_detect(lx, "ripening")) {
          cat_rows("fruit_colour", str_remove(lx, "^.*ripening "))
        },
        flora_size_rows("fruit_length", "fruit_width", x),
        len_rows("fruit_width", x, "across")
      )
    },
    seeds = bind_rows(
      n_rows("seeds_per_fruit", x, after = "-seeded$"),
      cat_rows("seed_shape", lx),
      len_rows("seed_length", x),
      len_rows("seed_width", x, "across")
    ),
    germination = bind_rows(
      cat_rows("dispersal_unit", lx),
      cat_rows("seedling_germination_location", lx)
    )
  )
  if (is.null(out) || !nrow(out)) {
    return(NULL)
  }
  # the whole chunk; a size keeps the measurement as its raw text
  whole <- out$value_type == "mode" |
    str_detect(coalesce(out$unit, ""), "count")
  mutate(out, trait_value_raw = if_else(whole, x, trait_value_raw))
}
calyx_note <- "Calyx lobes counted (petal number not stated here)."

parse_description <- function(p) {
  # minus signs in ranges ("2− 8 cm" is broken over two lines), "x" in sizes
  text <- p$text |>
    str_replace_all("−", "–") |>
    str_replace_all("(?<=\\d–) (?=\\d)", "") |>
    str_replace_all("(?<=\\d) x (?=\\d)", " × ") |>
    str_replace("but sometimes male", "or sometimes male") |>
    flora_norm()
  cl <- split_clauses(text)
  cl$count_calyx <- !any(str_detect(cl$text, petal_count_re))
  cl$rows <- map(seq_len(nrow(cl)), \(i) score_chunk(as.list(cl[i, ])))
  cl <- flora_chunk_pages(cl, text, p)
  scored <- !map_lgl(cl$rows, is.null)
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, piece_text, rows) |>
    unnest(rows) |>
    # an unqualified state beside a rarer one is the usual state
    mutate(
      cq = flora_usually(cq, value_type == "mode"),
      .by = c(sentence, piece, trait, entity_measured)
    ) |>
    select(-sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        if_else(
          sent_organ == "leaves" & organ != "leaves",
          paste("leaf", organ),
          organ
        ),
        flora_character_of(text),
        case_when(
          text %in% misprints ~
            "likely misprint; not scored (Madani_1995 question 1)",
          str_detect(text, "\\bwhen dry\\b") ~ "dried specimen",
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

unnamed <- paste("Carallia sp.", 1:5)
desc_paras <- paras |>
  filter(section == "Description", block %notin% unnamed) |>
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
      section == "Description" & block %in% unnamed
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
        block %in% unnamed,
        "unnamed species; not scored (Madani_1995 question 2)",
        str_to_lower(section)
      )
    ),
    source_section = section,
    pdf_page,
    printed_page
  )

# ---- copy-down and assembly ---------------------------------------------------

members <- desc_paras |>
  filter(rank == "species") |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = block,
    rank
  )
copied <- flora_copy_down(
  higher_rows = filter(own, rank != "species"),
  own_rows = own,
  members = members
) |>
  # "solitary ... or fascicled": the fascicle has no level
  filter(!(trait == "inflorescence_type" & trait_value == "solitary"))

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
      taxon_rank == "species" & is.na(rank_scored_from) & !is.na(trait),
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
    match(taxon_rank, c("family", "genus", "species")),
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
    status = if_else(taxon_name %in% unnamed, "unnamed", "accepted"),
    n_mapped_rows = map_int(taxon_name, \(t) {
      sum(out$taxon_name == t & !is.na(out$trait))
    }),
    flag = if_else(
      taxon_name %in% unnamed,
      "Unnamed species: description kept as unmapped rows, not scored.",
      ""
    )
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
