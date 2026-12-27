# Prance_2012_2: extract traits from the Flora of Peninsular Malaysia
# Lecythidaceae treatment (G.T. Prance 2012, FPM Series II vol. 3: 173--217).
# Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Prance_2012_2/raw/trait_data.csv      mapped and unmapped records
#   data/Prance_2012_2/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Prance_2012_2/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Pinard_2002 (the same family in Sabah and Sarawak): a
# description is split into sentences (one organ each), ";" pieces and ","
# chunks. A chunk takes the organ it starts with, else the organ of the chunk
# before it. Every chunk that scores nothing stays as an unmapped row. Later
# sections are kept one sentence per row; the few observations in them, and
# clauses that hold two statements, are in raw/manual_rows.csv. Keys and
# captions are not read. Names are as printed.
#
# Lecythidaceae specifics, all as in Pinard_2002 (question numbers are those of
# this dataset's metadata.yml):
# - hypanthium, cataphyll, staminal tube, staminodium and disc sizes, vein
#   pairs and twig and rachis thickness stay unmapped (questions 1 and 3);
# - calyx "closed in bud" / "open in bud" -> flower_sepal_fusion (question 2).
suppressPackageStartupMessages(library(tidyverse))
source("data/Prance_2012_2/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Prance_2012_2/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms the shared dictionary lacks
extra <- list(
  flower_petal_shape = c(
    "obovate" = "obovate",
    "ovate" = "ovate",
    "elliptic" = "elliptical",
    "oblong" = "oblong",
    "orbicular" = "orbicular"
  ),
  flower_style_colour = c("\\bpink\\b" = "pink", "\\bwhite\\b" = "white"),
  flower_style_shape = c("terete" = "terete", "filiform" = "filiform"),
  fruit_constitution = c(
    "fibrous" = "fibrous",
    "spongy" = "spongy",
    "woody" = "woody",
    "leathery" = "coriaceous",
    "fleshy" = "fleshy"
  ),
  fruit_shape = c("\\bconoid\\b" = "conical"),
  fruit_surface_texture = c("\\bfissured\\b" = "grooved"),
  leaf_apex_shape = c("obtusely acuminate" = "acuminate"),
  leaf_arrangement = c("in rosettes" = "rosette", "in clusters" = "clustered"),
  leaf_base_shape = c("\\bround\\b" = "rounded"),
  leaf_constitution = c("papyraceous" = "chartaceous"),
  seed_surface_texture = c("\\bfissured\\b" = "grooved"),
  stem_branching_form = c(
    "multi-stemmed" = "multi-stemmed",
    "many-stemmed|many trunked" = "many-stemmed",
    "\\bsingle\\b" = "single_basal_stem"
  ),
  stem_growth_habit = c("\\bbushy\\b" = "bushy", "in rosettes" = "rosette")
)
for (t in names(extra)) {
  dict[[t]] <- c(extra[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)
paras <- paras |> mutate(text = flora_apply_fixes(text, fixes, printed_page))

prep <- function(x) {
  x |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?(?=\\d)", "–") |>
    flora_norm()
}
cnt <- "(?:\\(\\d+–\\)\\s?)?\\d+(?:(?:–| or )\\d+)?(?:\\s?\\(–\\d+\\))?"

# ---- organs --------------------------------------------------------------------

# Sentence organs; the first sentence of a description is the habit.
sent_organs <- bind_rows(
  tribble(
    ~organ       , ~re                      ,
    "sapwood"    , "^sapwood\\b"            ,
    "stipules"   , "^stipules\\b"           ,
    "cataphylls" , "^(many )?cataphylls\\b" ,
    "growth"     , "^growth in flushes\\b"  ,
    "leaf scars" , "^leaf scars\\b"         ,
    "bracts"     , "^bracts\\b"             ,
    "calyx"      , "^calyx\\b"              ,
    "disc"       , "^disc\\b"               ,
    "style"      , "^style\\b"              ,
    "embryo"     , "^without cotyledons\\b"
  ),
  flora_sent_organs
)
# Piece and chunk labels inside a sentence (first match wins)
part_organs <- bind_rows(
  tribble(
    ~organ          , ~re                                                                        ,
    "bole"          , "^bole\\b"                                                                 ,
    "living bark"   , "^living bark\\b"                                                          ,
    "twigs"         , "^twigs\\b"                                                                ,
    "leaf scars"    , "^(with distinct )?leaf scars\\b"                                          ,
    "petiole"       , "^((leaves|narrowly winged|sessile|subsessile|with|or) )*petioles?\\b"     ,
    "base"          , "^(tapering|cuneate at)\\b.*\\bbase\\b"                                    ,
    "acumen"        , "^(acumen|mucro|tip)\\b"                                                   ,
    "lateral veins" , "^veins\\b"                                                                ,
    "cataphylls"    , "^cataphylls\\b"                                                           ,
    "rachis"        , "^rachis\\b"                                                               ,
    "pedicel"       , "^((flowers|sessile|subsessile|with|a|or|short) )*pedicels?\\b"            ,
    "flower buds"   , "^flower buds\\b"                                                          ,
    "hypanthium"    , "^(flowers with an unribbed |sparsely rufous furfuraceous )?hypanthium\\b" ,
    "calyx"         , "^calyx\\b"                                                                ,
    "sepals"        , "^sepals\\b"                                                               ,
    "petals"        , "^petals\\b"                                                               ,
    "staminal tube" , "^staminal tube\\b"                                                        ,
    "staminodia"    , "^(staminodia\\b|inner(most)? (one|whorl)\\b)"                             ,
    "stamens"       , "^(stamens|staminal whorls)\\b"                                            ,
    "filaments"     , "^(free )?filaments\\b"                                                    ,
    "ovule"         , paste0("^((with )?many |", cnt, " )?ovules\\b")                            ,
    "placenta"      , "^(axile )?placenta\\b"                                                    ,
    "pericarp"      , "^inner wall of pericarp\\b"                                               ,
    "embryo"        , "^(in later stages )?embryos?\\b"                                          ,
    "fruit layers"  , "^(exocarp|mesocarp|endocarp)\\b"                                          ,
    "wings"         , "^(with undulating )?wings\\b"
  ),
  flora_part_organs
)
# organs whose label covers one chunk only: the next unlabelled chunk is back
# to the organ of the piece ("base tetragonous, 4.5 cm long")
one_chunk <- c("apex", "base", "wings", "stalk")

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- coalesce(
        flora_match_organ(pieces[pi], part_organs),
        if (pi > 1 && s_org == "leaves") "lamina" else s_org
      )
      chunks <- flora_split_pieces(pieces[pi], ",")
      own <- map_chr(chunks, flora_match_organ, tab = part_organs)
      own[1] <- p_org
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = s_org,
        named = !is.na(own),
        organ = if_else(
          !named & lag(own) %in% one_chunk & s_org != "leaves",
          p_org,
          own
        ),
        piece_text = pieces[pi],
        text = chunks
      ) |>
        fill(organ)
    })
  })
}

# ---- scorers ---------------------------------------------------------------------

cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, x, dict, em)
}
size_rows <- function(organ, x) {
  flora_size_rows(paste0(organ, "_length"), paste0(organ, "_width"), x)
}
len_rows <- function(trait, x, em = NA_character_, keyword = "long\\b") {
  l <- flora_grab(x, keyword)
  if (!is.na(l)) flora_value_rows(trait, l, em = em, cq_text = x)
}
# "petioles 5--10 mm", "pedicels 4--8 cm", "style 3--7 cm": a stalk's one size
bare_len_rows <- function(trait, x) {
  if (str_detect(x, "\\blong\\b")) {
    return(len_rows(trait, x))
  }
  r <- len_rows(trait, x, keyword = "$")
  if (!is.null(r)) {
    mutate(r, notes = "Dimension not named; read as the length (question 4).")
  }
}
# `re` holds one "%s" where the count stands
n_rows <- function(trait, x, re, notes = NA_character_) {
  m <- str_match(str_to_lower(x), sprintf(re, paste0("(", cnt, ")")))[, 2]
  if (!is.na(m)) {
    flora_count_rows(trait, x, str_replace(m, " or ", "–"), notes = notes)
  }
}
thick_rows <- function(trait, x, em = NA_character_) {
  t <- flora_grab(x, "thick\\b")
  if (!is.na(t)) {
    flora_value_rows(trait, str_remove(t, "\\s?thick"), em = em, cq_text = x) |>
      mutate(trait_value_raw = t)
  }
}

score_chunk <- function(cl) {
  x <- as.character(flora_drop_asides(cl$text))
  lx <- str_to_lower(x)
  so <- cl$sent_organ
  # a hedged value, a dried or young state and a bud are not scored
  if (
    str_detect(lx, flora_hedge_re) ||
      str_detect(lx, "\\bwhen (dry|young)\\b|\\bdrying\\b") ||
      str_detect(cl$text, "\\(in bud\\)") ||
      cl$immature
  ) {
    return(NULL)
  }
  # a tint is not the ground colour; "to 3.5 cm" is not part of a shape
  ground <- str_remove(lx, "\\b(tinged|tinted|tipped|flushed|striped)\\b.*$")
  words <- str_remove(lx, "\\d.*$")
  rows <- switch(
    cl$organ,
    habit = list(
      cat_rows("plant_growth_form", str_remove(lx, "\\bto \\d+ m .*|\\d.*$")),
      cat_rows("stem_branching_form", lx),
      cat_rows("stem_growth_habit", lx),
      # "to 12 m tall and 25 cm diameter" holds two sizes
      len_rows(
        "plant_height",
        str_remove(x, " and \\d.*$"),
        keyword = "(tall\\b|$)"
      ),
      len_rows(
        "plant_diameter_breast_height",
        str_remove(x, "^.*tall and "),
        keyword = "diameter\\b"
      )
    ),
    bole = list(
      len_rows("plant_diameter_breast_height", x, keyword = "diameter\\b"),
      cat_rows("stem_base_form", lx)
    ),
    buttresses = list(cat_rows("stem_base_form", lx)),
    bark = list(cat_rows("bark_colour", lx), cat_rows("bark_texture", lx)),
    twigs = list(cat_rows("stem_hairs", lx), cat_rows("stem_shape", lx)),
    stipules = list(
      if (str_detect(lx, "^stipules (very|inserted)")) {
        flora_row(
          "leaf_stipule_presence",
          "stipules",
          "stipule_present",
          raw = x
        )
      },
      size_rows("leaf_stipule", x)
    ),
    leaves = list(
      cat_rows("leaf_arrangement", lx),
      cat_rows("leaf_phyllotaxis", lx),
      cat_rows("leaf_compoundness", lx),
      cat_rows("leaf_shape", str_remove(lx, "\\baround\\b.*")),
      cat_rows("stem_growth_habit", lx),
      if (str_detect(lx, "adventitious roots")) {
        flora_row("root_system_type", "adventitious_roots", raw = x)
      },
      if (lx == "glabrous") {
        flora_row("leaf_hairs_adult_leaves", "glabrous", raw = x)
      }
    ),
    petiole = list(
      if (str_detect(lx, "\\bsessile or\\b") && so == "leaves") {
        flora_row(
          "leaf_petiole_presence",
          "sessile petioles",
          "petiole_absent petiole_present",
          raw = x
        )
      },
      bare_len_rows("petiole_length", x)
    ),
    lamina = list(
      size_rows("leaf", x),
      cat_rows("leaf_shape", words),
      cat_rows("leaf_constitution", lx),
      cat_rows("leaf_glaucousness", lx),
      cat_rows(
        "leaf_surface_reflectivity",
        lx,
        em = case_when(
          str_detect(lx, "\\babove\\b") ~ "adaxial surface",
          str_detect(lx, "\\bbeneath\\b") ~ "abaxial surface"
        )
      ),
      cat_rows("leaf_surface_colour", lx),
      if (str_detect(lx, "^glabrous( on both surfaces)?$")) {
        flora_row("leaf_hairs_adult_leaves", "glabrous", raw = x)
      },
      if (str_detect(lx, "^densely hirsute")) {
        flora_row("leaf_hairs_adult_leaves", "hairy", raw = x)
      },
      if (lx == "sessile or subsessile") {
        flora_row("leaf_petiole_presence", "sessile", "petiole_absent", raw = x)
      }
    ),
    base = if (so == "leaves") list(cat_rows("leaf_base_shape", lx)),
    margin = if (so %in% c("leaves")) {
      list(cat_rows("leaf_margin", lx), cat_rows("leaf_margin_posture", lx))
    },
    apex = if (so == "leaves") list(cat_rows("leaf_apex_shape", lx)),
    `lateral veins` = list(
      if (str_detect(lx, "\\bform an? (fine )?intramarginal vein")) {
        flora_row(
          "leaf_intramarginal_vein",
          "intramarginal vein",
          "intramarginal_vein_present",
          raw = x
        )
      }
    ),
    inflorescences = list(
      {
        # "ramiflorous or rarely terminal": the rare state is a manual row
        r <- cat_rows(
          "inflorescence_type",
          str_remove(lx, "or rarely terminal")
        )
        if (!is.null(r) && str_detect(lx, "ramiflor|cauliflor|cauline")) {
          r$notes <- "Also or only on branches or trunk (no level for that)."
        }
        r
      },
      len_rows("inflorescence_length", x),
      {
        f <- str_match(
          x,
          "((?:up to |c\\. )?(?:\\(\\d–\\))?\\d+(?:–\\d+)?)[- ]flower"
        )[, 2]
        if (!is.na(f)) {
          flora_count_rows(
            "flowers_per_inflorescence",
            x,
            str_replace(f, "up to", "to")
          )
        }
      }
    ),
    rachis = list(
      len_rows("inflorescence_length", x, em = "inflorescence rachis")
    ),
    bracts = list(
      size_rows("flower_bract", str_replace(x, "\\bup to\\b", "to"))
    ),
    bracteole = list(size_rows("flower_bracteole", x)),
    pedicel = list(bare_len_rows("pedicel_length", x)),
    flowers = list(
      cat_rows("flower_structural_sex_type", lx),
      cat_rows("flower_perianth_symmetry", lx),
      cat_rows("flower_scent_production", lx)
    ),
    calyx = {
      f <- str_extract(lx, "\\b(open|closed)(?= in bud\\b)")
      list(
        if (!is.na(f)) {
          flora_row(
            "flower_sepal_fusion",
            f,
            if (f == "open") "free" else "connate",
            em = "calyx in bud",
            notes = "Prance_2012_2 question 2.",
            raw = x
          )
        }
      )
    },
    sepals = list(size_rows("flower_sepal", x)),
    petals = list(
      size_rows("flower_petal", x),
      cat_rows("flower_petal_shape", words),
      cat_rows("flower_colour", str_remove(ground, "\\d.*(mm|cm)")),
      n_rows(
        "flower_perianth_merism",
        x,
        "^petals %s$",
        notes = "Petals counted (Mabberley_2007 question 3)."
      )
    ),
    stamens = list(
      n_rows(
        "flower_androecium_structural_whorls_count",
        x,
        "^(?:staminal whorls|(?:stamens |inserted )?(?:in|with)) %s( (staminal )?whorls)?$"
      ),
      n_rows("flower_fertile_stamens_count", x, "^stamens numerous %s$"),
      len_rows("flower_stamen_length", x),
      if (str_detect(lx, "^(connate|fused) at base|united into a tube")) {
        flora_row(
          "flower_filament_fusion_categorical",
          str_extract(lx, "connate|fused|united"),
          "connate",
          raw = x
        )
      }
    ),
    filaments = list(len_rows(
      "flower_filament_length",
      x,
      em = if (str_detect(lx, "^free")) "free filament" else NA_character_
    )),
    anthers = list(
      cat_rows("flower_anther_attachment", lx),
      cat_rows("flower_anther_orientation", lx),
      len_rows("flower_anther_length", x)
    ),
    ovary = list(
      n_rows(
        "flower_structural_carpels_count",
        x,
        "(?<![\\d–(])%s[- ]locular\\b",
        notes = "Ovary locules counted as carpels."
      ),
      if (str_detect(lx, "\\binferior$")) {
        half <- if (str_detect(lx, "semi-inferior")) " half_inferior" else ""
        flora_row("flower_ovary_position", paste0("inferior", half), raw = x)
      },
      if (str_detect(lx, "nectar reservoir")) {
        flora_row(
          "flower_nectar_production",
          "nectar reservoir",
          "nectar_produced",
          raw = x
        )
      }
    ),
    ovule = list(
      n_rows(
        "flower_ovules_per_functional_carpel_count",
        x,
        "%s (ovules )?per locul(e|us)$",
        notes = "Ovules per locule."
      ),
      if (lx == "axile") flora_row("flower_gynoecium_placentation", lx, raw = x)
    ),
    placenta = list(
      if (str_detect(lx, "\\baxile\\b")) {
        flora_row("flower_gynoecium_placentation", "axile", raw = x)
      }
    ),
    style = list(
      bare_len_rows("flower_style_length", x),
      cat_rows("flower_style_shape", lx),
      if (!str_detect(lx, "at base|distally")) {
        cat_rows("flower_style_colour", lx)
      }
    ),
    fruits = list(
      size_rows("fruit", x),
      thick_rows("fruit_height", x),
      cat_rows("fruit_shape", str_remove(words, "\\balmost \\w+")),
      cat_rows("fruit_surface_texture", lx),
      if (
        str_detect(lx, "ripening|when mature|on maturity|^(green|reddish)\\b")
      ) {
        cat_rows("fruit_colour", str_remove(ground, "with age.*|and scurfy"))
      },
      if (str_detect(lx, "^glabrous$|puberulous$")) {
        cat_rows("fruit_surface_hairs", lx)
      },
      cat_rows("fruit_constitution", lx),
      if (lx == "fruits fleshy") cat_rows("fruit_fleshiness", lx)
    ),
    pericarp = list(
      thick_rows("fruit_wall_thickness", x, em = "pericarp"),
      cat_rows("fruit_fleshiness", lx),
      cat_rows("fruit_constitution", lx)
    ),
    seeds = list(
      size_rows("seed", x),
      thick_rows("seed_height", x),
      {
        r <- n_rows(
          "seeds_per_fruit",
          x,
          "^(?:seeds? (?:usually )?|rarely )%s( or .*)?$"
        )
        if (!is.null(r) && str_detect(lx, "or more$")) {
          r$value_type <- "minimum"
        }
        r
      },
      cat_rows("seed_shape", words),
      cat_rows("seed_surface_texture", lx)
    ),
    testa = list(cat_rows("seed_colour", lx))
  )
  out <- bind_rows(rows)
  # a categorical value keeps the whole clause, not the part that was scored
  if (nrow(out)) {
    mutate(
      out,
      trait_value_raw = if_else(value_type == "mode", x, trait_value_raw)
    )
  }
}

size_units <- c("mm", "cm", "m")

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text) |>
    mutate(
      id = row_number(),
      # "Fruit (immature) ..." covers its sentence
      immature = str_detect(first(piece_text), "\\(immature\\) \\d"),
      .by = sentence
    ) |>
    mutate(id = row_number())
  cl$rows <- map(cl$id, \(i) {
    r <- score_chunk(as.list(cl[i, ]))
    # a chunk that inherits its organ gives a size only when the number comes
    # first ("crowned by persistent sepals c. 1 cm long" is not the fruit's) or
    # after a shape ("elliptic 1.5--2 x 1--1.5 cm")
    if (
      !is.null(r) &&
        !cl$named[i] &&
        cl$organ[i] != "habit" &&
        !str_detect(cl$text[i], "^((up )?to |c\\. ?|ovate |elliptic )?[\\d(]")
    ) {
      r <- filter(r, unit %notin% size_units)
    }
    if (!is.null(r) && nrow(r)) r
  })
  # locate each chunk after the previous one for its page
  pos <- integer(nrow(cl))
  from <- 1L
  for (i in cl$id) {
    k <- str_locate(str_sub(text, from), fixed(str_sub(cl$text[i], 1, 25)))[1]
    from <- if (is.na(k)) from else from + k - 1L
    pos[i] <- from
  }
  pages <- map(round(pos * nchar(p$text) / nchar(text)), \(k) {
    flora_page_at(p, k)
  })
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))

  mapped <- cl |>
    filter(!map_lgl(rows, is.null)) |>
    select(id, sentence, piece, piece_text, pdf_page, printed_page, rows) |>
    unnest(rows) |>
    # a state printed next to a rarer one is the usual state
    mutate(
      cq = if_else(
        value_type == "mode" &
          is.na(cq) &
          any(cq %in% c("sometimes", "rarely", "occasionally")),
        "usually",
        cq
      ),
      .by = c(sentence, piece, trait, entity_measured)
    )
  unmapped <- cl |>
    filter(id %notin% mapped$id, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      notes = flora_unmapped_note(
        case_when(
          organ == "lamina" ~ "leaf blade",
          sent_organ == "leaves" &
            organ %in% c("margin", "acumen", "midrib", "lateral veins") ~
            paste("leaf", organ),
          organ %in% c(one_chunk, "margin") ~ paste(sent_organ, organ),
          TRUE ~ organ
        ),
        flora_unmapped_character(text),
        case_when(
          organ == "hypanthium" & str_detect(text, "\\d.*[mc]m") ~
            "candidate flower_hypanthium_length / _diameter (question 1)",
          organ %in%
            c("cataphylls", "staminal tube", "staminodia", "disc") &
            str_detect(text, "\\d.*[mc]m") ~
            paste(organ, "size; candidate trait"),
          immature ~ "immature organ",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(select(mapped, -id, -sentence, -piece), unmapped) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions and later sections ---------------------------------------------

desc_paras <- paras |> filter(section == "Description")
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
})

later_unmapped <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
  mutate(sentence = map(text, flora_split_sentences)) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
  unnest(sentence) |>
  transmute(
    block,
    rank,
    trait = NA_character_,
    trait_value_raw = str_squish(sentence),
    notes = flora_unmapped_note("section", "text", str_to_lower(section)),
    source_section = section,
    pdf_page,
    printed_page
  )

# observations in later sections and clauses with two statements; joined here
# so that subspecies inherit them and copy-down sees them
manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c", pdf_page = "i", printed_page = "i"),
  na = ""
)
own <- bind_rows(own, manual)

# ---- higher ranks, assembly ------------------------------------------------------

members <- paras |>
  filter(rank %in% c("species", "subspecies")) |>
  distinct(block, rank) |>
  mutate(
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2)
  )
species_own <- own |> filter(rank %notin% c("family", "genus"))
inherited <- flora_inherit_infraspecific(species_own, members)
copied <- flora_copy_down(
  higher_rows = own |> filter(rank %in% c("family", "genus"), !is.na(trait)),
  own_rows = bind_rows(species_own, inherited),
  members = members
)
# "Fruit unknown", "Flowers unknown", "Seed unknown", "Seed not seen"
unknown <- tribble(
  ~block                         , ~re              , ~flag                            ,
  "Barringtonia glomerata"       , "^(fruit|seed)"  , "fruit unknown"                  ,
  "Barringtonia pauciflora"      , "^(fruit|seed)"  , "fruit unknown"                  ,
  "Barringtonia terengganuensis" , "^(fruit|seed)"  , "fruit unknown"                  ,
  "Barringtonia longipes"        , "^seed"          , "seed unknown"                   ,
  "Barringtonia payensiana"      , "^(flower|seed)" , "flowers unknown, seed not seen"
)
copied <- copied |>
  left_join(select(unknown, block, re), by = "block") |>
  filter(!coalesce(str_detect(trait, coalesce(re, "^$")), FALSE)) |>
  select(-re)

out <- bind_rows(own, inherited, copied, later_unmapped) |>
  left_join(select(members, block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank = coalesce(taxon_rank, rank),
    rank_scored_from,
    commonness_qualifier = cq,
    # an FPM species description describes the species in Peninsular Malaysia
    population_region = if_else(
      taxon_rank %in%
        c("species", "subspecies") &
        coalesce(rank_scored_from, "species") == "species" &
        !is.na(trait),
      "Peninsular Malaysia",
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
    source_id
  ) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", "subspecies")),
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
members |>
  left_join(
    out |> filter(!is.na(trait)) |> count(taxon_name, name = "n_mapped_rows"),
    by = c("block" = "taxon_name")
  ) |>
  left_join(unknown, by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = "accepted",
    n_mapped_rows,
    flag = case_when(
      !is.na(flag) ~ paste0("'", flag, "': no values copied down for them."),
      block == "Barringtonia macrocarpa" ~
        "Only immature fruit described: its size and shape unmapped.",
      block == "Barringtonia zainudiniana" ~
        "Dubiously included by the author: type not located.",
      TRUE ~ ""
    )
  ) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
