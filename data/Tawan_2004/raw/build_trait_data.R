# Tawan_2004: extract traits from the Tree Flora of Sabah and Sarawak
# Thymelaeaceae treatment (C.S. Tawan 2004, TFSS vol. 5: 433--484). Input is
# the PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Tawan_2004/raw/trait_data.csv      mapped and unmapped records
#   data/Tawan_2004/raw/unmapped_terms.csv  summary of unmapped records
#   data/Tawan_2004/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Kochummen_1995_2: each description is split into
# sentences (one organ each), ";" pieces and "," chunks. A chunk takes the
# organ it starts with, else the organ of its piece or sentence. Every chunk
# that scores nothing stays as an unmapped row.
#
# Thymelaeaceae specifics:
# - The perianth is one whorl, the calyx: its lobes are counted in
#   flower_perianth_merism and measured as `calyx lobe`, and the shape of its
#   tube is flower_shape; the length of the tube, the
#   petaloid appendages and the parastyles have no trait (questions 1 and 2).
# - Organs printed as unknown ("Fruits unknown") block copy-down of that
#   organ; values from immature fruits are not scored.
# - Two incompletely known species (sp. 1) are kept unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/Tawan_2004/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Tawan_2004/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary
local_terms <- list(
  leaf_phyllotaxis = c("\\bternate\\b" = "whorled"),
  bark_texture = c("\\band fibrous$" = "fibrous"),
  # the inflorescence, not the flower, is solitary in this treatment
  inflorescence_type = c("\\bsolitary\\b" = ""),
  fruit_shape = c("\\brounded\\b" = "globoid"),
  fruit_constitution = c("\\bpartly fibrous\\b" = ""),
  seed_shape = c(
    "\\b(compressed|flattened) (sub)?ellipsoid\\b" = "ellipsoid_flattened"
  ),
  seed_colour = c("\\bgreyish\\b" = "grey"),
  seed_surface_hairs = c("\\b(hairy|puberulous)\\b" = "hairs"),
  flower_filament_fusion_categorical = c("^(usually )?free$" = "free"),
  flower_shape = c("\\bcylindrical\\b" = "tubulate")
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
    ~organ    , ~re                      ,
    "wood"    , "^wood\\b"               ,
    "sapwood" , "^sapwood\\b"            ,
    "leafbud" , "^vegetative buds\\b"    ,
    "flowers" , "^flowers? \\(mature\\)"
  ),
  flora_sent_organs
)
leaf_organs <- bind_rows(
  tribble(
    ~organ                , ~re                                   ,
    "acumen"              , "^acumen\\b"                          ,
    "lateral veins"       , "^lateral (and intermediate )?veins?" ,
    "intramarginal veins" , "^intramarginal veins?\\b"
  ),
  flora_part_organs
)
other_organs <- bind_rows(
  tribble(
    ~organ                , ~re                                                      ,
    "trunk"               , "^(trunk|bole|slightly fluted|sometimes with fluted)\\b" ,
    "young parts"         , "^young parts\\b"                                        ,
    "branches"            , "^(main|lateral) branch(es)?\\b"                         ,
    "rachis"              , "^rachis\\b"                                             ,
    "involucral bracts"   , "^involucral bracts?\\b"                                 ,
    "clusters"            , "^each (branch|cluster|umbel)"                           ,
    "calyx lobes"         , "^(calyx )?lobes\\b"                                     ,
    "calyx tube"          , "^(calyx )?tube\\b"                                      ,
    "calyx"               , "^calyx\\b"                                              ,
    "corolla"             , "^corolla\\b"                                            ,
    "petaloid appendages" , "^petaloid appendages?\\b"                               ,
    "stamens and style"   , "^stamens and style\\b"                                  ,
    "stamens"             , "^stamens?\\b"                                           ,
    "filaments, anthers"  , "^filaments and anthers\\b"                              ,
    "filaments"           , "^filaments?\\b"                                         ,
    "disc"                , "^disk\\b"                                               ,
    "parastyles"          , "^parastyles?\\b"                                        ,
    "suture"              , "^suture\\b"                                             ,
    "beak"                , "^beak\\b"                                               ,
    "mesocarp"            , "^exocarp\\b"                                            ,
    "endocarp"            , "^endocarp\\b"                                           ,
    "aril"                , "^partially enclosed by red aril"                        ,
    "funicle"             , "^(caruncle-like )?funicle\\b"                           ,
    "appendage"           , "^appendage\\b"                                          ,
    "hilum"               , "^hilum\\b"                                              ,
    "testa"               , "^with black crustaceous testa\\b"                       ,
    "endosperm"           , "^(with(out)? )?(or without )?endosperm\\b"              ,
    "radicle"             , "^radicle\\b"
  ),
  # leaf parts; "apex" of a bract, fruit or seed stays with its organ
  filter(flora_part_organs, organ %notin% c("base", "margin", "apex"))
)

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
      owners <- accumulate(own, \(a, b) coalesce(b, a), .init = cur)[-1]
      tibble(
        piece = pi,
        chunk = seq_along(chunks),
        organ = owners,
        piece_text = pieces[pi],
        text = chunks
      )
    }) |>
      mutate(sentence = si, sent_organ = s_org, sent_text = s)
  })
}

# ---- scorers ------------------------------------------------------------------

row <- flora_row
cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, x, dict, em)
}
size_rows <- function(organ, x, em = NA_character_) {
  flora_size_rows(
    paste0(organ, "_length"),
    paste0(organ, "_width"),
    x,
    em = em
  )
}
len_rows <- function(trait, x, keyword = "long\\b", em = NA_character_) {
  l <- flora_grab(x, keyword)
  if (!is.na(l)) flora_value_rows(trait, l, em = em, cq_text = x)
}
cnt <- "(?:\\(\\d+–\\)\\s?)?(?:c\\.\\s?|to\\s)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"
q_re <- "(?:(usually|sometimes|rarely) )?"
# "(<word> )<count><suffix>", every one in the chunk: "2-loculed or rarely
# 1-loculed"
count_rows <- function(trait, x, re, notes = NA_character_) {
  m <- str_match_all(str_to_lower(x), re)[[1]]
  if (!nrow(m)) {
    return(NULL)
  }
  cq <- m[, 2]
  if (any(cq %in% c("sometimes", "rarely"))) {
    cq <- coalesce(cq, "usually")
  }
  map2_dfr(m[, 3], cq, \(n, q) {
    r <- flora_count_rows(trait, x, n, notes = notes, cq_text = n)
    if (is.null(r)) {
      return(NULL)
    }
    mutate(
      r,
      cq = coalesce(cq, q),
      value_type = if (str_detect(x, "–many")) "minimum" else value_type
    )
  })
}
colour_re <- paste0(
  "^(fruits? |flowers |bark )?(((dull|dark|light|pale|deep|to|or|and|rarely|",
  "almost|blackish|black|whitish|white|creamy?|yellow(ish)?|green(ish)?|",
  "brown(ish)?|red(dish)?|orange|gr[ae]y(ish)?|ferruginous|fuscous)[ -]?)+)$"
)
dry_re <- "\\bdr(y|ying|ied)\\b"
hedged <- \(x) str_detect(x, paste0(flora_hedge_re, "|more or less"))

# Leaf hairs, whole leaf or per surface: hairy when a surface is hairy,
# glabrous when both are. Hairs on the midrib only, glabrescent leaves and
# "glabrous or hairy" alternatives are not scored.
leaf_hairs <- function(lx, piece) {
  if (str_detect(piece, "glabrescent")) {
    return(NULL)
  }
  if (str_detect(lx, "^(leaves )?glabrous( on both surfaces)?$")) {
    return(cat_rows("leaf_hairs_adult_leaves", lx))
  }
  hair <- str_extract(lx, flora_hair_re)
  if (
    !is.na(hair) && !str_detect(lx, "midrib|veins|glabrous|\\bor\\b|rarely")
  ) {
    row("leaf_hairs_adult_leaves", hair, "hairy", raw = lx)
  }
}

# sizes that contradict the rest of the description (question 3): seeds of
# G. augescens in a fruit 3–5 cm long, anthers of G. macrophyllus and filaments
# of G. nervosus longer than the stamens
misprints <- c(
  "c. 2.5 × 0.8 mm",
  "anthers c. 10 × 0.5 mm",
  "filaments c. 5 mm long"
)
# the ovary "c. 1.5 cm long" is of Wikstroemia indica
is_misprint <- function(text, organ) {
  text %in% misprints | (text == "c. 1.5 cm long" & organ == "ovary")
}

score_chunk <- function(cl) {
  x <- cl$text
  lx <- str_to_lower(x)
  if (
    is_misprint(x, cl$organ) ||
      hedged(lx) ||
      str_detect(as.character(flora_drop_asides(lx)), dry_re) ||
      str_detect(lx, "as seen in") ||
      # the fruit, and so its seeds, was seen only immature
      (cl$immature && cl$sent_organ %in% c("fruits", "seeds"))
  ) {
    return(NULL)
  }
  acc <- flora_collector()
  add <- acc$add
  is_colour <- str_detect(lx, colour_re)
  add(switch(
    cl$organ,
    habit = bind_rows(
      cat_rows(
        "plant_growth_form",
        str_remove(lx, "\\s*\\b(to |c\\. )?\\d.*$")
      ),
      len_rows("plant_height", x, "tall\\b"),
      len_rows("plant_diameter_breast_height", x, "diameter\\b")
    ),
    trunk = ,
    buttresses = if (!str_detect(lx, "absent")) {
      cat_rows("stem_base_form", lx)
    },
    bark = bind_rows(
      if (is_colour) cat_rows("bark_colour", lx),
      cat_rows("bark_texture", lx),
      len_rows("bark_thickness", x, "thick\\b")
    ),
    twigs = if (!str_detect(lx, "glabrescent|when young|initially")) {
      bind_rows(
        cat_rows("stem_shape", lx, em = "twigs"),
        # "pubescent, glabrescent"
        if (!str_detect(cl$piece_text, "glabrescent(?! when young)")) {
          cat_rows("stem_hairs", str_remove(lx, "^.*brown and (?=glab)"))
        }
      )
    },
    leaves = bind_rows(
      if (!str_detect(lx, "\\bblade\\b")) {
        bind_rows(
          cat_rows("leaf_arrangement", lx),
          cat_rows("leaf_phyllotaxis", lx)
        )
      },
      if (lx == "simple") cat_rows("leaf_compoundness", lx),
      if (lx == "entire") cat_rows("leaf_margin", lx),
      if (lx == "without stipules") {
        row("leaf_stipule_presence", "without", "stipule_absent", raw = x)
      },
      cat_rows("leaf_constitution", lx),
      if (str_detect(lx, "shin(y|ing)|glossy")) {
        cat_rows(
          "leaf_surface_reflectivity",
          lx,
          em = if (str_detect(lx, "above")) "adaxial surface" else NA
        )
      },
      leaf_hairs(lx, cl$piece_text)
    ),
    lamina = bind_rows(
      # "elliptic to almost rhomboid": the second shape is a near miss
      cat_rows("leaf_shape", str_remove(lx, " to almost [a-z]+$")),
      flora_dim_rows(c("leaf_length", "leaf_width"), x, flora_grab_dims)
    ),
    base = cat_rows("leaf_base_shape", lx),
    margin = cat_rows("leaf_margin_posture", lx),
    apex = cat_rows("leaf_apex_shape", lx),
    `lateral veins` = ,
    `intramarginal veins` = if (str_detect(lx, "intramarginal")) {
      absent <- str_detect(lx, "\\bnot\\b")
      row(
        "leaf_intramarginal_vein",
        if (absent) "not intramarginal" else "intramarginal",
        paste0("intramarginal_vein_", if (absent) "absent" else "present"),
        raw = x
      )
    },
    petiole = bind_rows(
      len_rows("petiole_length", x),
      len_rows("petiole_width", x, "(?=(thick|diameter)\\b)")
    ),
    inflorescences = bind_rows(
      # "usually branched with 2–3 umbels": usually branched, not usually umbels
      cat_rows("inflorescence_type", str_remove(lx, "^usually branched ")),
      len_rows("inflorescence_length", x),
      count_rows(
        "flowers_per_inflorescence",
        x,
        paste0("^(?:inflorescences )?", q_re, "(", cnt, ")(?:–many)?-flowered$")
      ),
      count_rows(
        "flowers_per_inflorescence",
        x,
        paste0("^()bearing (", cnt, ") flowers$")
      )
    ),
    peduncle = bind_rows(
      len_rows("inflorescence_peduncle_length", x),
      count_rows(
        "flowers_per_inflorescence",
        x,
        paste0("^()(", cnt, ")-flowered$")
      ),
      count_rows(
        "flowers_per_inflorescence",
        x,
        paste0("^()bearing (", cnt, ") flowers$")
      )
    ),
    bracts = size_rows("flower_bract", x),
    flowers = bind_rows(
      len_rows("flower_length", x),
      if (is_colour) cat_rows("flower_colour", lx),
      cat_rows("flower_structural_sex_type", lx),
      cat_rows("flower_perianth_symmetry", lx),
      count_rows(
        "flower_perianth_merism",
        x,
        paste0("^(?:flowers )?()(", cnt, ")-merous$")
      )
    ),
    pedicel = if (!str_detect(lx, "before anthesis")) {
      len_rows("pedicel_length", x)
    },
    bud = if (!str_detect(lx, "at anthesis")) {
      size_rows("bud", str_replace(x, "across", "diameter"), "flower bud")
    },
    calyx = bind_rows(
      cat_rows("flower_shape", lx),
      count_rows(
        "flower_perianth_merism",
        x,
        paste0("^()(", cnt, ")-lobed$"),
        "Calyx lobes counted."
      )
    ),
    `calyx tube` = bind_rows(
      if (is_colour) cat_rows("flower_colour", lx, em = "calyx tube"),
      cat_rows("flower_shape", lx)
    ),
    `calyx lobes` = bind_rows(
      size_rows("flower_sepal", x, "calyx lobe"),
      count_rows(
        "flower_perianth_merism",
        x,
        paste0("^()lobes (", cnt, ")$"),
        "Calyx lobes counted."
      )
    ),
    # the family has "2, 4 or many, in one or two (rarely three) whorls"
    stamens = if (cl$rank_ != "family") {
      bind_rows(
        count_rows(
          "flower_fertile_stamens_count",
          x,
          paste0("^()stamens (", cnt, ")$")
        ),
        count_rows(
          "flower_androecium_structural_whorls_count",
          str_replace_all(
            lx,
            c(
              "mostly arranged" = "usually",
              "a single|\\bone\\b" = "1",
              "two or three" = "2–3",
              "two" = "2"
            )
          ),
          paste0(q_re, "in (", cnt, ")(?= whorl| or rarely)")
        ),
        len_rows("flower_stamen_length", x),
        if (str_detect(lx, "^(usually )?free$")) {
          cat_rows("flower_filament_fusion_categorical", lx)
        }
      )
    },
    filaments = len_rows("flower_filament_length", x),
    `filaments, anthers` = map(
      c("flower_filament_length", "flower_anther_length"),
      \(t) len_rows(t, str_replace(x, "mm$", "mm long"))
    ) |>
      bind_rows(),
    anthers = bind_rows(
      cat_rows("flower_anther_attachment", lx),
      cat_rows("flower_anther_orientation", lx),
      flora_size_rows("flower_anther_length", NA, x)
    ),
    ovary = bind_rows(
      cat_rows("flower_ovary_position", lx),
      # "with a distinct stalk c. 2 mm long" measures the stalk
      if (!str_detect(lx, "stalk")) size_rows("flower_ovary", x),
      if (cl$rank_ != "family") {
        count_rows(
          "flower_structural_carpels_count",
          x,
          paste0(q_re, "(", cnt, ")-loculed"),
          "Ovary locules counted as carpels."
        )
      }
    ),
    style = bind_rows(
      len_rows("flower_style_length", x),
      cat_rows("flower_style_shape", lx)
    ),
    stigma = flora_size_rows("flower_stigma_length", NA, x),
    ovule = bind_rows(
      if (str_detect(lx, "\\bsolitary\\b")) {
        flora_count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          "1",
          notes = "One ovule per locule."
        )
      },
      if (str_detect(lx, "\\bapical\\b")) {
        row("flower_gynoecium_placentation", "apical", raw = x)
      }
    ),
    fruits = score_fruit(cl, x, lx, is_colour),
    pericarp = bind_rows(
      cat_rows("fruit_constitution", lx, em = "pericarp"),
      if (!str_detect(lx, "\\bor\\b")) cat_rows("fruit_fleshiness", lx),
      fruit_surface(x, lx, is_colour)
    ),
    mesocarp = cat_rows(
      "fruit_fleshiness",
      as.character(flora_drop_asides(lx))
    ),
    seeds = bind_rows(
      size_rows("seed", x),
      count_rows(
        "seeds_per_fruit",
        str_replace(x, "solitary", "1 per fruit"),
        paste0("^seeds ()(", cnt, ") per fruit$")
      ),
      if (!str_detect(lx, "funicle|appendage|testa")) {
        bind_rows(
          cat_rows("seed_shape", lx),
          cat_rows("seed_surface_hairs", lx),
          seed_coat(lx)
        )
      }
    ),
    testa = seed_coat(lx),
    aril = row("dispersal_appendage", "aril", raw = x)
  ))
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  # the whole chunk; a size keeps the measurement as its raw text
  mutate(
    out,
    trait_value_raw = if_else(
      value_type == "mode" | str_detect(coalesce(unit, ""), "count"),
      x,
      trait_value_raw
    )
  )
}

seed_coat <- function(lx) {
  bind_rows(
    if (!str_detect(lx, "\\bor\\b|hairs|ridges")) {
      cat_rows("seed_surface_texture", lx)
    },
    cat_rows("seed_surface_reflectivity", lx),
    cat_rows("seed_colour", lx)
  )
}
fruit_colour_note <- paste(
  "Fruit colour as printed; ripe or dried state not stated",
  "(Tawan_2004 question 5)."
)
fruit_surface <- function(x, lx, is_colour) {
  bind_rows(
    # "yellow, green or orange": green may be unripe
    if (is_colour) {
      r <- cat_rows("fruit_colour", str_remove(lx, "^green or "))
      if (!is.null(r)) {
        mutate(r, trait_value_raw = x, notes = fruit_colour_note)
      }
    },
    cat_rows("fruit_surface_hairs", lx),
    cat_rows("fruit_surface_texture", lx)
  )
}
score_fruit <- function(cl, x, lx, is_colour) {
  bind_rows(
    cat_rows("fruit_type", lx),
    cat_rows("fruit_dehiscence", lx),
    if (!str_detect(lx, "\\bapex\\b|\\bbase\\b|laterally")) {
      cat_rows("fruit_shape", lx)
    },
    # not the stalk ("into an elongated stalk, 10–12 mm long")
    if (!str_detect(cl$piece_text, "stalk, \\d") || str_detect(x, "×")) {
      if (!str_detect(lx, "stalk")) size_rows("fruit", x)
    },
    cat_rows("fruit_constitution", lx),
    count_rows(
      "seeds_per_fruit",
      x,
      paste0("^(?:fruits )?", q_re, "(", cnt, ")-seeded\\b")
    ),
    fruit_surface(x, lx, is_colour)
  )
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, "\\d\\s?(mm|cm|m)\\b") ~ "size",
    str_detect(lx, "gland|dots|pustul") ~ "glands",
    str_detect(lx, paste0("glabr|setulose|hirtellous|", flora_hair_re)) ~
      "indumentum",
    str_detect(lx, "vein|venation|reticulat|scalariform") ~ "venation",
    str_detect(lx, "caducous|persistent") ~ "persistence",
    str_detect(lx, "united|\\bfree\\b|fused") ~ "fusion",
    str_detect(lx, "\\d") ~ "count",
    str_detect(
      lx,
      "white|yellow|green|brown|\\bred(dish)?\\b|black|grey|cream"
    ) ~
      "colour",
    TRUE ~ "description"
  )
}

parse_description <- function(p) {
  scored_taxon <- !str_detect(p$block, " sp\\. 1$")
  # "Flowers: pedicels ..." starts a list of flower parts
  text <- flora_norm(str_replace(p$text, "(?<=\\. Flowers?):", ";"))
  cl <- split_clauses(text) |>
    mutate(
      rank_ = p$rank,
      immature = str_detect(.env$text, "Fruits \\(immature")
    )
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    if (scored_taxon) score_chunk(as.list(cl[i, ]))
  })
  # page of each chunk
  from <- 1L
  pos <- integer(nrow(cl))
  for (i in seq_len(nrow(cl))) {
    k <- str_locate(str_sub(text, from), fixed(cl$text[i]))[1, 1]
    from <- from + coalesce(k, 1L) - 1L
    pos[i] <- from
  }
  pages <- map(
    round(pos * nchar(p$text) / nchar(text)),
    \(k) flora_page_at(p, k)
  )
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))
  scored <- map_lgl(cl$rows, \(r) !is.null(r))
  # none for an incompletely known species
  mapped <- if (any(scored)) {
    cl |>
      filter(scored) |>
      # "testa usually crustaceous, black": black is qualified too
      mutate(
        piece_qualified = map2_lgl(piece_text, text, \(p, t) {
          str_detect(
            str_remove(p, paste0("\\Q", t, "\\E.*$")),
            flora_qual_re
          )
        })
      ) |>
      select(
        sentence,
        piece,
        pdf_page,
        printed_page,
        piece_text,
        piece_qualified,
        rows
      ) |>
      unnest(rows) |>
      # an unqualified state beside a rarer one is the usual state
      mutate(
        cq = if_else(
          value_type == "mode" &
            is.na(cq) &
            any(cq %in% c("sometimes", "rarely", "very rarely")),
          "usually",
          cq
        ),
        .by = c(sentence, piece, trait, entity_measured)
      ) |>
      select(-sentence, -piece)
  }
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
        character_of(text),
        case_when(
          !scored_taxon ~
            "incompletely known species; not scored (Tawan_2004 question 4)",
          str_detect(text, "(?i)^(flowers?|fruits?) unknown") ~ "organ unknown",
          is_misprint(text, organ) ~
            "likely misprint; not scored (Tawan_2004 question 3)",
          hedged(text) ~ "hedged",
          str_detect(text, dry_re) ~ "dried specimen",
          immature & sent_organ %in% c("fruits", "seeds") ~ "immature",
          organ %in% c("petaloid appendages", "parastyles", "disc") ~
            "candidate trait",
          organ == "calyx tube" & character_of(text) == "size" ~
            "candidate trait",
          .default = NA_character_
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped, unmapped) |>
    mutate(
      block = p$block,
      rank = p$rank,
      source_section = if (p$block %in% key_species) {
        "Description in key"
      } else {
        "Description"
      }
    )
}

# ---- descriptions and later sections ------------------------------------------

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))

# Native species described in full, but only in the key to species, are scored
# like the numbered ones (user, 2026-12-27). Their annotations are unmapped
# rows of manual_rows.csv; the text from the distribution on is not a
# description.
key_species <- c(
  "Wikstroemia androsaemifolia",
  "Wikstroemia brachyantha",
  "Wikstroemia indica"
)
key_paras <- manual |>
  filter(taxon_name %in% key_species) |>
  separate_wider_regex(
    trait_value_raw,
    c(
      Description = ".*?",
      " (?=Borneo, Java|Borneo and the Phil|India, SE Asia)",
      Annotation = ".*"
    )
  ) |>
  pivot_longer(
    c(Description, Annotation),
    names_to = "section",
    values_to = "text"
  ) |>
  transmute(
    block = taxon_name,
    rank = taxon_rank,
    section,
    # as in the segmented text
    text = str_replace_all(
      text,
      c("--" = "\u2013", "(?<=\\d) x (?=\\d)" = " \u00d7 ")
    ),
    pdf_page,
    printed_page,
    # each annotation is on one page
    line_start = list(1),
    line_pdf_page = as.list(pdf_page),
    line_printed_page = as.list(printed_page)
  )
manual <- filter(manual, taxon_name %notin% key_species)
paras <- bind_rows(paras, key_paras)

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes))
stopifnot(!anyDuplicated(desc_paras$block))
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

# one unmapped row per sentence; a sentence scored by hand is not kept again
later <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
  mutate(trait_value_raw = map(text, flora_split_sentences)) |>
  select(block, section, pdf_page, printed_page, trait_value_raw) |>
  unnest(trait_value_raw) |>
  transmute(
    block,
    trait = NA_character_,
    trait_value_raw = str_squish(trait_value_raw),
    notes = flora_unmapped_note("section", "text", str_to_lower(section)),
    source_section = section,
    pdf_page,
    printed_page
  ) |>
  anti_join(manual, by = c("block" = "taxon_name", "trait_value_raw"))

# ---- copy-down and assembly ---------------------------------------------------

taxa <- desc_paras |>
  filter(rank == "species") |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = block,
    rank,
    text
  )
members <- taxa |> filter(!str_detect(block, " sp\\. 1$")) |> select(-text)

copied <- flora_copy_down(
  higher_rows = filter(own, rank != "species"),
  own_rows = own,
  members = members
)
rejected <- attr(copied, "rejected")
fruits_unknown <- taxa$block[str_detect(taxa$text, "Fruits? unknown")]
copied <- copied |>
  filter(
    !(block %in% fruits_unknown & str_detect(trait, "^(fruit|seed|dispers)")),
    !(block == "Gonystylus nobilis" & str_detect(trait, "^flower_")),
    # "fibrous, woody" fruits of Gonystylus: half of it would contradict the
    # species with a "pericarp fibrous"
    trait != "fruit_constitution"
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
  bind_rows(manual) |>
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

n_mapped <- out |>
  filter(!is.na(trait)) |>
  count(taxon_name, name = "n_mapped_rows")
key_flag <- function(taxa, rank, flag) {
  tibble(
    taxon_name = taxa,
    taxon_rank = rank,
    status = "key annotation",
    flag = flag
  )
}
flags <- bind_rows(
  desc_paras |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = if_else(
        str_detect(block, " sp\\. 1$"),
        "incompletely known",
        "accepted"
      ),
      flag = case_when(
        status != "accepted" ~
          "Described but not scored; its description is kept as unmapped rows (question 4).",
        block %in% fruits_unknown ~
          "Fruits unknown: no fruit, seed or dispersal value copied down.",
        block == "Gonystylus nobilis" ~
          "Flowers unknown: no flower value copied down.",
        block %in% key_species ~
          "Described only in the key to Wikstroemia species (pp. 479--480), in full: scored like the numbered species (question 6).",
        TRUE ~ ""
      )
    ),
  key_flag(
    c("Drapetes", "Enkleia", "Linostoma"),
    "genus",
    "Described only in the key to genera (pp. 435--436); habit scored by hand at genus rank (raw/manual_rows.csv), the annotation unmapped."
  ),
  key_flag(
    c(
      "Drapetes ericoides",
      "Enkleia malaccensis",
      "Linostoma longiflorum",
      "Linostoma pauciflorum"
    ),
    "species",
    "Named in the annotation of its genus; no description; the genus habit is not copied to it (standing rule)."
  ),
  key_flag(
    c("Gonystylus affinis var. affinis", "Gonystylus affinis var. elegans"),
    "variety",
    "Variety described only in a key to varieties: not scored, inherits nothing; annotation kept as one unmapped row (user, 2026-12-07)."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
