# Kiew_2002: extract traits from the Tree Flora of Sabah and Sarawak Oleaceae
# treatment (R. Kiew 2002, TFSS vol. 4: 129--168). Input is the PDF text layer
# (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Kiew_2002/raw/trait_data.csv      mapped and unmapped records
#   data/Kiew_2002/raw/unmapped_terms.csv  summary of unmapped records
#   data/Kiew_2002/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Middleton_2004: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of its piece or sentence. Every chunk that scores
# nothing stays as an unmapped row. Later sections are kept one sentence per
# row. Names are as printed.
#
# Oleaceae specifics (question numbers are those of metadata.yml):
# - Colours, gloss and texture given for dried material ("drying ...") are not
#   scored; the thickness of a dried fruit wall is (question 6).
# - A whole corolla length is scored as flower_length, with entity_measured =
#   corolla, only where the flower itself has no length.
# - Sizes, shapes and textures of fruits printed as immature are not scored.
# - Infructescences, fruit stalks, vein numbers, twig nodes, corolla division
#   and lobe shape have no trait or no agreed level and stay unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/Kiew_2002/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Kiew_2002/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  bark_texture = c("flakes\\b" = "flaky"),
  leaf_compoundness = c("pinnately veined" = ""),
  leaf_lamina_division = c("pinnately veined" = ""),
  leaf_shape = c("\\brotund\\b" = "orbicular"),
  leaf_apex_shape = c("bluntly rounded into an acumen" = "acuminate"),
  inflorescence_type = c("racemose panicle" = "panicle", "subumbels" = ""),
  flower_colour = c("pinkish(?= white)" = ""),
  flower_colour_detailed = c("pinkish(?= white)" = ""),
  flower_scent_production = c("fragrance" = "scent_produced"),
  fruit_colour = c("cream-coloured" = "cream"),
  fruit_shape = c(
    "^curved\\b" = "curved",
    "\\brotund\\b" = "globoid",
    "laterally compressed" = "flattened"
  ),
  fruit_surface_texture = c(
    "longitudinal ridges" = "ribbed",
    "with brown warts" = "bumpy"
  )
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    # the minus sign is this treatment's range dash, also in "(16−)", "(−30)"
    str_replace_all("\u2212", "–") |>
    str_replace_all("\\(\\s?–\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?–\\s?\\)\\s?", "–)") |>
    # a rarer state in brackets is a commonness alternative; not one tied to
    # named species ("(rarely polygamous, C. macrobotrys and C. polygamus)")
    str_replace_all(
      "\\s?\\((rarely|sometimes|or sometimes) ([^()0-9.]+)\\)",
      ", \\1 \\2"
    ) |>
    # flora_norm() does this before "-ate", "-ous" and "-ic" only
    str_replace_all(" sometimes ((slightly )?unequal)", " or sometimes \\1") |>
    str_replace_all(" sometimes broadly so", ", sometimes broadly so") |>
    # "Male flowers: buds ..." heads the pieces of a flower sentence
    str_replace_all("\\b([Ff]lowers): ", "\\1; ") |>
    str_replace_all("Male flowers \\(buds\\) ", "Male flowers; buds ") |>
    str_replace_all("as for male but with ovary", "as for male; ovary") |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|(?:up )?to\\s)?",
  num,
  "(?:–",
  num,
  ")?(?:\\s?\\(–",
  num,
  "\\))?"
)
dry_re <- "\\bdr(y|ying|ied)\\b"
hair_re <- paste0(flora_hair_re, "|glabr|ferrugineous")

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ            , ~re                                                 ,
  "stipules"        , "^stipules?\\b"                                     ,
  "bark"            , "^bark\\b"                                          ,
  "sapwood"         , "^sapwood\\b"                                       ,
  "twigs"           , "^twigs?\\b"                                        ,
  "leaves"          , "^leaves\\b"                                        ,
  "leaflets"        , "^leaflets\\b"                                      ,
  "inflorescences"  , "^inflorescences?\\b"                               ,
  "flowers"         , "^((male|female|bisexual) )?flowers?\\b|^petals\\b" ,
  "infructescences" , "^infructescences?\\b"                              ,
  "fruits"          , "^fruits?\\b"                                       ,
  "seeds"           , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ               , ~re                                                                                                   , ~within          ,
  "bole"               , "^((clear )?bole|buttresses)\\b"                                                                      , "habit"          ,
  "flowering size"     , "^flowering at\\b"                                                                                    , "habit"          ,
  "single record"      , "^once recorded\\b"                                                                                   , "habit"          ,
  "inner bark"         , "^inner bark\\b"                                                                                      , "bark"           ,
  "heartwood"          , "^heartwood\\b"                                                                                       , "sapwood"        ,
  "twig nodes"         , "^nodes\\b"                                                                                           , "twigs"          ,
  "axillary buds"      , "^axillary buds\\b"                                                                                   , "twigs"          ,
  "base"               , "^base\\b"                                                                                            , "leaves"         ,
  "margin"             , "^margin\\b"                                                                                          , "leaves"         ,
  "acumen"             , "^acumen\\b"                                                                                          , "leaves"         ,
  "apex"               , "^apex\\b"                                                                                            , "leaves"         ,
  "midrib"             , "^midrib\\b"                                                                                          , "leaves"         ,
  "marginal vein"      , "^marginal veins?\\b"                                                                                 , "leaves"         ,
  "lateral veins"      , "^lateral veins\\b"                                                                                   , "leaves"         ,
  "intercostal veins"  , "^intercostal\\b"                                                                                     , "leaves"         ,
  "leaves"             , "^leaflets\\b"                                                                                        , "leaves"         ,
  "petiole"            , "^petioles?\\b"                                                                                       , "leaves"         ,
  "leaf rachis"        , "^rachis\\b"                                                                                          , "leaves"         ,
  "peduncle"           , "^peduncles?\\b"                                                                                      , "inflorescences" ,
  "bracts"             , "^bract(eole)?s\\b"                                                                                   , "inflorescences" ,
  "branches"           , "^((lower|upper|lateral) )?branch(es)?\\b|^(lowermost|lowest)\\b|^rachis\\b|^first order branches\\b" , "inflorescences" ,
  "flower arrangement" , "^flowers\\b|^each with\\b"                                                                           , "inflorescences" ,
  "buds"               , "^buds?\\b"                                                                                           , "flowers"        ,
  "pedicel"            , "^pedicels?\\b"                                                                                       , "flowers"        ,
  "calyx"              , "^calyx\\b"                                                                                           , "flowers"        ,
  "tube"               , "^tube\\b"                                                                                            , "flowers"        ,
  "lobes"              , "^(corolla |calyx )?lobes\\b"                                                                         , "flowers"        ,
  "corolla"            , "^corolla\\b"                                                                                         , "flowers"        ,
  "stamens"            , "^stamens?\\b"                                                                                        , "flowers"        ,
  "filaments"          , "^filaments?\\b"                                                                                      , "flowers"        ,
  "anthers"            , "^anthers?\\b"                                                                                        , "flowers"        ,
  "connective"         , "^connective\\b"                                                                                      , "flowers"        ,
  "disc"               , "^disc\\b"                                                                                            , "flowers"        ,
  "ovary"              , "^ovary\\b"                                                                                           , "flowers"        ,
  "ovules"             , "^ovules\\b"                                                                                          , "flowers"        ,
  "style"              , "^styles?\\b"                                                                                         , "flowers"        ,
  "stigma"             , "^stigma\\b"                                                                                          , "flowers"        ,
  "fruit apex"         , "^(apex|base)\\b"                                                                                     , "fruits"         ,
  "stigma"             , "^stigma\\b"                                                                                          , "fruits"         ,
  "fruit stalk"        , "^(stalk|pedicel)\\b"                                                                                 , "fruits"         ,
  "pericarp"           , "^pericarp\\b"                                                                                        , "fruits"         ,
  "epicarp"            , "^epicarp\\b"                                                                                         , "fruits"         ,
  "mesocarp"           , "^mesocarp\\b"                                                                                        , "fruits"         ,
  "endocarp"           , "^endocarp\\b"                                                                                        , "fruits"         ,
  "testa"              , "^testa\\b"                                                                                           , "seeds"          ,
  "endosperm"          , "^endosperm\\b"                                                                                       , "seeds"          ,
  "embryo"             , "^(embryo|cotyledons|radicle)\\b"                                                                     , "seeds"
)
# the parts of a leaflet are those of a leaf
part_organs <- bind_rows(
  part_organs,
  part_organs |> filter(within == "leaves") |> mutate(within = "leaflets")
)
# "apex rounded, smooth", "margin entire or toothed, coriaceous": back to the
# whole fruit or leaf
whole_re <- list(
  fruits = paste0(
    hair_re,
    "|smooth|green|creamy|ridged|curved|often galled|pimply|ripening"
  ),
  leaves = "^coriaceous|membranaceous|elliptic|lepidote"
)

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      if (si > 1) {
        stop("Sentence with no organ: ", s)
      }
      s_org <- "habit"
    }
    parts <- filter(part_organs, within == s_org)
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- coalesce(flora_match_organ(pieces[pi], parts), s_org)
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      organs <- character(length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- flora_match_organ(chunks[ci], parts)
        if (!is.na(c_org)) {
          cur <- c_org
        } else if (cur == "acumen") {
          # "acumen c. 1 cm long, rarely apiculate"
          cur <- "apex"
        } else if (
          cur == "twig nodes" ||
            (cur %in%
              c("fruit apex", "margin", "stigma") &&
              str_detect(chunks[ci], whole_re[[s_org]] %||% "(?!x)x"))
        ) {
          cur <- s_org
        }
        organs[ci] <- cur
      }
      tibble(
        sentence = si,
        piece = pi,
        sent_organ = s_org,
        sex = str_extract(
          str_to_lower(s),
          "^(male|female|bisexual)(?= flower)"
        ),
        # the tube and lobes of the calyx or of the corolla
        organ = if_else(
          organs %in% c("tube", "lobes"),
          paste(if (p_org == "calyx") "calyx" else "corolla", organs),
          organs
        ),
        # "Fruits (?immature) ovoid, ..."
        immature = str_detect(s, "^Fruits( green)? \\(\\??immature"),
        # "pericarp brownish green, ripening dark purple"
        unripe = rev(cumsum(rev(str_detect(chunks, "^ripening")))) > 0 &
          !str_detect(chunks, "ripening"),
        piece_text = pieces[pi],
        text = chunks
      )
    })
  })
}

# ---- scoring --------------------------------------------------------------------

row <- flora_row
cat_rows <- \(trait, x, em = NA_character_) {
  flora_cat_rows(trait, flora_drop_asides(x), dict, em)
}

score_chunk <- function(cl, rank, flower_measured) {
  x <- cl$text
  lx <- str_to_lower(x)
  core <- str_remove(lx, "^(leaves|twigs|flowers|corolla|fruits|seeds) ")
  dried <- str_detect(lx, dry_re)
  leaf_em <- if (
    cl$sent_organ == "leaflets" || str_detect(cl$piece_text, "^leaflets")
  ) {
    "leaflet"
  } else {
    NA_character_
  }
  # "male flower corolla", "corolla"
  part_em <- \(part) {
    str_c(c(if (!is.na(cl$sex)) paste(cl$sex, "flower"), part), collapse = " ")
  }
  sex_em <- if (is.na(cl$sex)) NA_character_ else paste(cl$sex, "flower")
  acc <- flora_collector()
  add <- acc$add
  cats <- \(traits_k, y = core, em = NA_character_, notes = NULL) {
    walk(traits_k, \(t) {
      r <- cat_rows(t, y, em)
      if (!is.null(r) && !is.null(notes)) {
        r$notes <- notes
      }
      add(r)
    })
  }
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    g <- flora_grab(x, keyword, rng)
    if (!is.na(g)) {
      g <- str_remove(g, "(?<=mm|cm|m) .*$")
      add(flora_value_rows(trait, g, em = em, notes = notes, cq_text = x))
    }
  }
  dims <- \(traits_k, em = NA_character_) {
    add(flora_dim_rows(traits_k, x, flora_grab_dims, em))
  }
  count <- \(trait, re, ...) {
    m <- str_match(lx, re)[1, 2]
    if (!is.na(m)) {
      add(flora_count_rows(trait, x, m, ...))
    }
  }
  # "glabrous", "minutely pubescent", "sparsely pubescent to glabrous"; not a
  # part of the organ or a young state
  hairs <- \(trait, y = core) {
    if (
      str_detect(y, hair_re) &&
        !str_detect(y, "\\b(when young|near|midrib|petiole|appearing)\\b") &&
        # "glabrous beneath, or densely hairy on midrib beneath"
        y != "glabrous beneath"
    ) {
      cats(trait, y)
    }
  }

  switch(
    cl$organ,
    habit = {
      cats("plant_growth_form", str_extract(lx, "^[^0-9]*"))
      cats("leaf_phenology", lx)
      if (cl$piece == 1) {
        # "Tree to 13 m and 25 cm diameter": "tall" can be missing, and "to"
        # holds for both sizes
        h <- str_extract(x, paste0(rng, " m\\b"))
        if (!is.na(h)) {
          add(flora_value_rows("plant_height", h, cq_text = x))
        }
        d <- str_extract(x, paste0(rng, " cm(?= diameter)"))
        if (!is.na(d)) {
          if (str_detect(x, "\\bto [\\d.]+ m( tall)? and \\d")) {
            d <- paste("to", d)
          }
          add(flora_value_rows(
            "plant_diameter_breast_height",
            d,
            notes = "Trunk diameter scored as plant_diameter_breast_height."
          ))
        }
      }
      # "bole to 10 m tall, sometimes with buttresses c. 1 m high"
      cats("stem_base_form", lx)
    },
    bole = cats(c("stem_base_form", "root_system_type"), lx),
    stipules = if (lx == "stipules absent") {
      add(row("leaf_stipule_presence", "absent", "stipule_absent", raw = x))
    },
    bark = {
      cats(c("bark_colour", "bark_texture"), lx)
      size("bark_thickness", "thick")
    },
    twigs = {
      if (str_detect(lx, "cross-section|\\bterete\\b")) {
        cats("stem_shape", lx, "twigs")
      }
      hairs("stem_hairs")
    },
    leaves = ,
    leaflets = if (!dried) {
      cats("leaf_phyllotaxis")
      cats("leaf_arrangement")
      cats("leaf_compoundness")
      cats("leaf_lamina_division")
      cats("leaf_constitution", em = leaf_em)
      if (str_detect(core, "\\bmargin\\b|\\bentire\\b")) {
        cats("leaf_margin", em = leaf_em)
      }
      cats("leaf_shape", str_remove(core, "^blade "), leaf_em)
      # "dull olive-brown above": dull is part of the colour
      if (str_detect(core, "above") && !str_detect(core, "brown|green")) {
        cats(
          "leaf_surface_reflectivity",
          em = str_c(
            c(leaf_em[!is.na(leaf_em)], "upper surface"),
            collapse = " "
          )
        )
      }
      hairs("leaf_hairs_adult_leaves")
      dims(
        if (is.na(leaf_em)) {
          c("leaf_length", "leaf_width")
        } else {
          c("leaflet_length", "leaflet_width")
        }
      )
      count("leaflet_count", "^(\\d–\\d)-foliolate")
      count(
        "leaflet_count",
        "^(\\d–\\d)-jugate",
        em = "lateral leaflets",
        unit = "pairs",
        notes = "Lateral leaflet pairs; the terminal leaflet is not counted."
      )
    },
    base = cats("leaf_base_shape", lx, leaf_em),
    margin = cats(c("leaf_margin", "leaf_margin_posture"), lx, leaf_em),
    apex = cats(
      "leaf_apex_shape",
      str_remove(lx, "(?<=acuminate) with .*$"),
      leaf_em
    ),
    `marginal vein` = {
      state <- case_when(
        str_detect(lx, "absent") ~ "absent",
        str_detect(lx, "from margin") ~ "present"
      )
      if (!is.na(state)) {
        add(row(
          "leaf_intramarginal_vein",
          if (state == "absent") "marginal vein absent" else "marginal vein",
          paste0("intramarginal_vein_", state),
          raw = x,
          notes = "Kiew_2002 question 3."
        ))
      }
    },
    petiole = size("petiole_length", "long"),
    # "basically cymose but often appearing racemose, paniculate or spicate"
    inflorescences = {
      if (rank != "family" || str_detect(lx, "^(axillary|terminal)$")) {
        cats("inflorescence_type", str_remove(lx, "\\bsolitary\\b"))
      }
      # "in bud 1–2.5 cm long, in flower 3–7 cm long"
      if (!str_detect(lx, "^in bud")) {
        size("inflorescence_length", "long")
      }
      count(
        "flowers_per_inflorescence",
        "^with (c\\. \\d+) regularly spaced .*flowers$"
      )
    },
    peduncle = size("inflorescence_peduncle_length", "long"),
    bracts = {
      part <- if (str_detect(cl$piece_text, "^bracteole")) {
        "bracteole"
      } else {
        "bract"
      }
      size_traits <- paste0("flower_", part, c("_length", "_width"))
      # Schrebera "5–5 × 1.5–2 mm": the length is a misprint (question 1)
      if (str_detect(x, "^5–5 ")) {
        size_traits[1] <- NA
      }
      if (is.null(flora_grab_dims(x))) {
        size(size_traits[1], "long")
      } else {
        dims(size_traits)
      }
    },
    flowers = {
      # "Male flowers frequently spreading": frequently is not of the sex
      if (!str_detect(lx, "spreading")) {
        cats(c("flower_structural_sex_type", "sex_type"))
      }
      cats("flower_scent_production")
      cats("flower_perianth_symmetry")
      if (!str_detect(core, paste0("\\d|tinged|inside|", hair_re))) {
        cats("flower_colour")
      }
      if (str_detect(lx, "\\bpedicel\\b")) {
        size("pedicel_length", "long")
      } else {
        size("flower_length", "long")
      }
    },
    pedicel = size("pedicel_length", "long"),
    buds = {
      # "male flower" + "flower bud"
      bud_em <- str_replace(part_em("flower bud"), "flower flower", "flower")
      size("bud_length", "long", bud_em)
      size(
        "bud_width",
        "(diameter|across)",
        bud_em,
        "Diameter scored as bud_width."
      )
    },
    `calyx lobes` = {
      size("flower_sepal_length", "long", part_em("calyx lobe"))
    },
    corolla = {
      if (!str_detect(lx, "divided|\\d")) {
        cats(c("flower_colour", "flower_shape"))
      }
      count("flower_perianth_merism", paste0("(\\(?", rng, "\\)?)-lobed"))
      count("flower_perianth_merism", "with (\\d) lobes")
      if (!flower_measured || !is.na(cl$sex)) {
        size(
          "flower_length",
          "long",
          part_em("corolla"),
          "Length of the whole corolla scored as flower_length."
        )
      }
    },
    `corolla tube` = size(
      "flower_tube_length",
      "long",
      part_em("corolla tube")
    ),
    `corolla lobes` = {
      if (!str_detect(lx, "\\d")) {
        cats(c("flower_colour", "flower_scent_production"))
      }
      count("flower_perianth_merism", paste0("^lobes (", rng, ")$"))
      dims(
        c("flower_corolla_lobe_length", "flower_petal_width"),
        part_em("corolla lobe")
      )
      size("flower_corolla_lobe_length", "long", part_em("corolla lobe"))
    },
    stamens = {
      count("flower_fertile_stamens_count", "^stamens (\\d)$")
      if (str_detect(lx, "filament")) {
        size("flower_filament_length", "long", sex_em)
      }
    },
    filaments = size("flower_filament_length", "long", sex_em),
    anthers = {
      dims(c("flower_anther_length", NA), sex_em)
      size("flower_anther_length", "long", sex_em)
      cats(c("flower_anther_attachment", "flower_anther_dehiscence"), lx)
      col <- str_extract(lx, "^(?:anthers? )?(yellow|white)$", group = 1)
      if (!is.na(col)) {
        add(row("flower_anther_colour", col, raw = x))
      }
      if (str_detect(lx, "apicul")) {
        add(connective_row(lx, x))
      }
    },
    connective = if (str_detect(lx, "apiculate")) add(connective_row(lx, x)),
    ovary = {
      cats("flower_ovary_position", lx)
      count(
        "flower_structural_carpels_count",
        "^(?:ovary )?(\\d)-loculed$",
        notes = "Ovary locules counted as carpels."
      )
      if (is.null(flora_grab_dims(x))) {
        size("flower_ovary_length", "long")
        size(
          "flower_ovary_width",
          "diameter",
          notes = "Diameter scored as flower_ovary_width."
        )
      } else {
        dims(c("flower_ovary_length", "flower_ovary_width"))
      }
    },
    ovules = count(
      "flower_ovules_per_functional_carpel_count",
      "^ovules (\\d) per locule"
    ),
    style = {
      size("flower_style_length", "long")
      cats("flower_style_shape", lx)
    },
    fruits = score_fruit(cl, x, lx, core, dried, rank, cats, size, dims, count),
    pericarp = {
      if (!cl$immature) {
        size(
          "fruit_wall_thickness",
          "thick",
          notes = if (dried) {
            "Measured on the dried fruit (Kiew_2002 question 6)."
          }
        )
        if (!dried) {
          cats("fruit_constitution")
          cats("fruit_surface_texture", str_remove(core, "^pericarp "))
        }
      }
      fruit_colour_rows(cl, core, cats)
    },
    mesocarp = size("fruit_wall_thickness", "thick", "mesocarp"),
    seeds = {
      if (!str_detect(lx, "\\bwing\\b")) {
        size("seed_length", "long")
      }
      count(
        "seeds_per_fruit",
        "^seeds (\\d–\\d)$",
        unit = "{count}/{count}"
      )
      cats("dispersal_appendage", lx)
    }
  )
  out <- bind_rows(acc$rows())
  if (nrow(out)) mutate(out, trait_value_raw = x)
}

# "connective slightly apiculate"; "without apiculum", "connective not apiculate"
connective_row <- function(lx, x) {
  absent <- str_detect(lx, "\\bnot\\b|without")
  if (!str_detect(lx, "sometimes")) {
    row(
      "flower_anther_connective_extension",
      if (absent) "not apiculate" else "apiculate",
      if (absent) "absent" else "present_general",
      raw = x,
      notes = "Kiew_2002 question 4."
    )
  }
}

fruit_colour_rows <- function(cl, core, cats) {
  # "green drying black", "purple with white spots or red-brown"
  y <- str_remove_all(core, " drying .*$|^pericarp | with white spots")
  if (
    !cl$unripe &&
      !str_detect(
        core,
        "^(pericarp )?drying|on drying|immature|with brown|lenticels"
      )
  ) {
    cats(
      "fruit_colour",
      y,
      notes = if (!str_detect(core, "\\bripe|mature")) {
        "Ripeness not stated (Kiew_2002 question 5)."
      }
    )
  }
}

score_fruit <- function(
  cl,
  x,
  lx,
  core,
  dried,
  rank,
  cats,
  size,
  dims,
  count
) {
  if (rank != "family") {
    cats(c("fruit_type", "fruit_dehiscence", "fruit_fleshiness"), lx)
  }
  if (str_detect(core, "seeded$")) {
    count("seeds_per_fruit", "^(.*)-seeded$", unit = "{count}/{count}")
  }
  if (cl$immature) {
    return(invisible(NULL))
  }
  dims(c("fruit_length", "fruit_width"))
  # Schrebera: "c. 1 cm wide at base, expanding to ..." is not scored
  if (!str_detect(lx, "expanding")) {
    size("fruit_length", "long")
  }
  # "or rotund with diameter 1.7 cm" is a second fruit form
  size("fruit_width", "diameter", notes = "Diameter scored as fruit_width.")
  if (rank != "family") {
    cats("fruit_shape", str_remove(core, " with rounded apex$"))
    cats(c("fruit_surface_texture", "fruit_constitution"))
  }
  fruit_colour_rows(cl, core, cats)
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?(mm|cm|m)\\b")) ~ "size",
    str_detect(lx, hair_re) ~ "indumentum",
    str_detect(lx, "pairs?\\b|\\d") ~ "count",
    str_detect(
      lx,
      paste0(
        "white|yellow|green|brown|\\bred|black|grey|purpl|orange|pink|cream|",
        "pale|ochre|fawn|darker|colou?rous"
      )
    ) ~ "colour",
    str_detect(
      lx,
      "smooth|rugose|rough|leathery|fleshy|woody|brittle|glossy|dull|lentic"
    ) ~ "texture",
    str_detect(
      lx,
      paste0(
        "flattened|curved|ovate|oid\\b|linear|oblong|acute|rounded|pointed|",
        "cuspid|taper|caudate|narrowed|globose|conical|lobed|capitate"
      )
    ) ~ "shape",
    .default = "description"
  )
}

parse_description <- function(p) {
  scored_taxon <- !str_detect(p$block, " sp\\. \\d$")
  text <- prep(p$text)
  cl <- split_clauses(text)
  flower_measured <- any(
    cl$organ == "flowers" &
      str_detect(cl$text, "\\d mm long$") &
      !str_detect(cl$text, "pedicel")
  ) &&
    p$rank == "species"
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    if (scored_taxon) score_chunk(as.list(cl[i, ]), p$rank, flower_measured)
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
  scored <- lengths(cl$rows) > 0
  mapped <- if (any(scored)) {
    cl |>
      filter(scored) |>
      select(sentence, piece, pdf_page, printed_page, rows, piece_text) |>
      unnest(rows) |>
      mutate(position = str_detect(trait_value_clean, "axillary|terminal")) |>
      # an unqualified state beside a rarer one is the usual state
      mutate(
        cq = if_else(
          value_type == "mode" &
            is.na(cq) &
            any(cq %in% c("sometimes", "rarely", "occasionally")),
          "usually",
          cq
        ),
        # "axillary, sometimes terminal, paniculate": the position is qualified,
        # not the kind of inflorescence
        .by = c(sentence, piece, trait, entity_measured, position)
      ) |>
      select(-sentence, -piece, -position)
  }
  unmapped <- cl |>
    filter(!scored, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        case_when(
          sent_organ %in%
            c("leaves", "leaflets") &
            organ %in% c("base", "margin", "apex", "acumen", "midrib") ~
            paste("leaf", organ),
          organ == "buds" ~ "flower buds",
          .default = organ
        ),
        character_of(text),
        case_when(
          !scored_taxon ~ "incompletely known species; not scored",
          str_detect(text, "(?i)unknown|not known") ~ "organ unknown",
          str_detect(text, flora_hedge_re) ~ "hedged",
          str_detect(str_to_lower(text), dry_re) ~ "dried specimen",
          immature ~ "immature",
          organ == "lateral veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          organ %in% c("acumen", "buds") ~ "candidate trait",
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

# ---- descriptions and later sections -----------------------------------------------

# Native species described in full, but only in the key to species, are scored
# like the numbered ones (user, 2026-12-27).
key_species <- c("Chionanthus longipetalus", "Chionanthus macrobotrys")

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes))
# the family, 4 genera, 30 species with a heading, 2 in the key, 3 incomplete
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 40)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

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
  )

# ---- copy-down and assembly ---------------------------------------------------

members <- desc_paras |>
  filter(rank == "species", !str_detect(block, " sp\\. \\d$")) |>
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
)
rejected <- attr(copied, "rejected")

# no value is copied for an organ the species text says is unknown
unknown <- desc_paras |>
  filter(block %in% members$block) |>
  transmute(
    block,
    flowers = str_detect(text, "(?i)\\bflowers unknown"),
    inflorescences = str_detect(text, "Inflorescences and flowers unknown"),
    corolla = str_detect(text, "corolla and stamens not known"),
    seeds = str_detect(text, "Seeds unknown")
  )
copied <- copied |>
  left_join(unknown, by = "block") |>
  filter(
    !(flowers & str_detect(trait, "^flower_|^sex_type")),
    !(inflorescences & str_detect(trait, "^inflorescence_")),
    !(corolla & str_detect(trait, "anther|petal|corolla|filament")),
    !(seeds & str_detect(trait, "^seed|^dispersal")),
    # the genus "bisexual" excepts C. macrobotrys by name
    !(block == "Chionanthus macrobotrys" &
      trait == "flower_structural_sex_type")
  ) |>
  select(-flowers, -inflorescences, -corolla, -seeds)

out <- bind_rows(own, copied, later) |>
  select(-rank) |>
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
    match(taxon_rank, c("family", "genus", "species")),
    taxon_name,
    pdf_page
  ) |>
  flora_finalise(traits)
# flora_finalise() drops the first colour of "yellow or white", which it reads
# from trait_value ("yellow white") as yellowish white: score the clause again
detailed <- which(out$trait %in% "flower_colour_detailed")
again <- map(out$trait_value_raw[detailed], \(x) {
  cat_rows("flower_colour_detailed", x)
})
out$trait_value[detailed] <- map_chr(again, "trait_value")
out$trait_value_clean[detailed] <- map_chr(again, "trait_value_clean")

write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

# ---- taxon flags ----------------------------------------------------------------

flags <- bind_rows(
  desc_paras |>
    left_join(unknown, by = "block") |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = if_else(
        str_detect(block, " sp\\. \\d$"),
        "incompletely known",
        "accepted"
      ),
      flag = case_when(
        status != "accepted" ~
          "Described but not scored; its description is kept as unmapped rows.",
        block %in% key_species ~
          "Described only in the key to Chionanthus species, in full: scored like the numbered species (user, 2026-12-27).",
        inflorescences ~
          "Inflorescences and flowers unknown: none of their values copied down.",
        flowers ~ "Flowers unknown: no flower value copied down.",
        corolla ~
          "Corolla and stamens not known: none of their values copied down.",
        .default = ""
      )
    ),
  tibble(
    taxon_name = c("Jasminum", "Myxopyrum"),
    taxon_rank = "genus",
    status = "key annotation",
    flag = "Climbing genus described only in the key to genera (p. 130); habit scored by hand at genus rank (raw/manual_rows.csv), the annotation unmapped."
  )
) |>
  left_join(
    out |> filter(!is.na(trait)) |> count(taxon_name, name = "n_mapped_rows"),
    by = "taxon_name"
  ) |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
