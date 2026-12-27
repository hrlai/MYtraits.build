# Middleton_2004: extract traits from the Tree Flora of Sabah and Sarawak
# Apocynaceae treatment (D.J. Middleton 2004, TFSS vol. 5: 1--61). Input is the
# PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Middleton_2004/raw/trait_data.csv      mapped and unmapped records
#   data/Middleton_2004/raw/unmapped_terms.csv  summary of unmapped records
#   data/Middleton_2004/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Kochummen_1995_2: each description is split into
# sentences (one organ each), ";" pieces and "," chunks. A chunk takes the
# organ it starts with, else the organ of its piece or sentence. Scorers run
# per organ; every chunk that scores nothing stays as an unmapped row. Later
# sections are kept one sentence per row. Keys and figure captions are not
# read. Names are as printed.
#
# Apocynaceae specifics (question numbers are those of metadata.yml):
# - Fruit sizes are those of one follicle or one mericarp (Ochrosia), given in
#   entity_measured; three-part sizes are length x width x height (question 3).
# - Corolla sizes "in mature bud" are not flower sizes: unmapped.
# - The seed coma is scored as dispersal_appendage = hairs (question 4).
# - Latex, domatia, twig diameter, the disc, stamen insertion, the pistil head,
#   corona, corolla lobe overlap and shape have no trait and stay unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/Middleton_2004/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Middleton_2004/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  inflorescence_type = c(
    "umbelliform or paniculate cymes" = "cyme",
    "umbellate branches" = ""
  ),
  flower_scent_production = c("unpleasant smell" = "scent_produced"),
  dispersal_appendage = c(
    "\\bwing-like\\b" = "",
    "\\bcoma\\b|\\bcilia\\b|\\bciliate margin\\b" = "hairs"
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
    # the minus sign is this treatment's range dash, also in "(20−)", "(−25)"
    str_replace_all("\u2212", "–") |>
    str_replace_all("\\(\\s?–\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?–\\s?\\)\\s?", "–)") |>
    str_replace_all(
      "\\b(or|to), ((?:(?:more|very) )?rarely|sometimes), ",
      "\\1 \\2 "
    ) |>
    # a rarer state in brackets is a commonness alternative
    str_replace_all("\\s?\\((rarely) (?!big)([^()0-9]+)\\)", ", \\1 \\2") |>
    # "26–35 (or more)-flowered", "8–24(–35 or more)-flowered"
    str_replace_all(" \\(or more\\)-| or more\\)-", \(m) {
      if_else(str_starts(m, " \\("), "-", ")-")
    }) |>
    # "Flowers: pedicels ..." heads the pieces of the flower sentence
    str_replace_all("\\bFlowers: ", "Flowers; ") |>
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
cnt <- "(?:\\(\\d+–\\)\\s?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"
grab <- \(x, keyword) flora_grab(x, keyword, rng)
# "c. 1.8 mm wide" -> "c. 1.8 mm"
grab_size <- \(x, keyword) str_remove(grab(x, keyword), "(?<=mm|cm|m) .*$")
dry_re <- "\\bdr(y|ying|ied)\\b"
hair_re <- paste0(flora_hair_re, "|puberul|glabr")

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                              ,
  "bark"           , "^bark\\b"                       ,
  "indumentum"     , "^indumentum\\b"                 ,
  "sapwood"        , "^sapwood\\b"                    ,
  "twigs"          , "^twigs?\\b"                     ,
  "stipules"       , "^(intrapetiolar )?stipules?\\b" ,
  "leaves"         , "^leaves\\b"                     ,
  "inflorescences" , "^inflorescences?\\b"            ,
  "flowers"        , "^flowers?\\b"                   ,
  "fruits"         , "^fruits?\\b"                    ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                                        , ~within          ,
  "inner bark"           , "^inner bark\\b"                                           , "bark"           ,
  "stipules"             , "^with(out)?( a)? distinct intrapetiolar stipule\\b"       , "leaves"         ,
  "leaves"               , "^blades?\\b"                                              , "leaves"         ,
  "base"                 , "^base\\b"                                                 , "leaves"         ,
  "margin"               , "^margin\\b"                                               , "leaves"         ,
  "acumen"               , "^acumen\\b"                                               , "leaves"         ,
  "apex"                 , "^apex\\b"                                                 , "leaves"         ,
  "midrib"               , "^midrib\\b"                                               , "leaves"         ,
  "intercostal venation" , "^intercostal\\b"                                          , "leaves"         ,
  "marginal vein"        , "^(intra|sub)marginal vein\\b"                             , "leaves"         ,
  "lateral veins"        , "^lateral veins\\b"                                        , "leaves"         ,
  "domatia"              , "^domatia\\b"                                              , "leaves"         ,
  "petiole"              , "^petioles?\\b"                                            , "leaves"         ,
  "peduncle"             , "^(delicate with a long thin )?peduncles?\\b"              , "inflorescences" ,
  "axes"                 , "^axes\\b"                                                 , "inflorescences" ,
  "bracts"               , "^bracts?\\b"                                              , "inflorescences" ,
  "pedicels"             , "^pedicels?\\b"                                            , "flowers"        ,
  "sepals"               , "^sepals?\\b"                                              , "flowers"        ,
  "calyx"                , "^calyx\\b"                                                , "flowers"        ,
  "bud"                  , "^(corolla )?in mature bud\\b"                             , "flowers"        ,
  "tube part"            , "^(lower|upper) part\\b"                                   , "flowers"        ,
  "tube"                 , "^(corolla )?tube\\b"                                      , "flowers"        ,
  "lobes"                , "^(corolla )?lobes\\b"                                     , "flowers"        ,
  "corolla"              , "^(mature )?corolla\\b"                                    , "flowers"        ,
  "throat"               , "^throat\\b"                                               , "flowers"        ,
  "corona"               , "^corona\\b"                                               , "flowers"        ,
  "filaments"            , "^filaments?\\b"                                           , "flowers"        ,
  "stamens"              , "^stamens?\\b"                                             , "flowers"        ,
  "anthers"              , "^anthers?\\b"                                             , "flowers"        ,
  "disc"                 , "^(thickening-like )?dis[ck]\\b"                           , "flowers"        ,
  "ovary"                , "^ovary\\b"                                                , "flowers"        ,
  "ovules"               , "^(with )?(ovules|2 ovules|many ovules|several ovules)\\b" , "flowers"        ,
  "pistil head"          , "^((style (and|plus) )?pistil[ -]head|pistil)\\b"          , "flowers"        ,
  "style"                , "^style\\b"                                                , "flowers"        ,
  "fruits"               , "^(each )?mericarps?\\b"                                   , "fruits"         ,
  "fruit apex"           , "^(apex|acumen|base)\\b"                                   , "fruits"         ,
  "fruit appendage"      , "^(spur|projection)\\b"                                    , "fruits"         ,
  "fruit wall"           , "^(exocarp|mesocarp|endocarps?|fibres)\\b"                 , "fruits"         ,
  "seeds"                , "^grains\\b"                                               , "seeds"          ,
  "coma"                 , "^(coma|hairs of coma|beak)\\b"                            , "seeds"          ,
  "seed ends"            , "^((one|the other) end|ends|apex)\\b"                      , "seeds"
)
# a chunk on the apex, base or margin of a flower part, or a stipule chunk, does
# not carry over: "sepals ovate, apex acute, glabrous"
no_carry <- c("stipules", "tube part")

# "apex acuminate, glabrous, 1–40-seeded": back to the whole fruit or seed
whole_re <- paste0(
  hair_re,
  "|\\bgreen\\b|\\bsmooth$|dehiscent|seeded$|ridged$|\\d ?× ?[\\d(]"
)

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    parts <- part_organs |> filter(within == s_org)
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- coalesce(flora_match_organ(pieces[pi], parts), s_org)
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      organs <- character(length(chunks))
      for (ci in seq_along(chunks)) {
        ch <- chunks[ci]
        c_org <- flora_match_organ(ch, parts)
        if (!is.na(c_org)) {
          cur <- c_org
        } else if (
          cur %in% c("fruit apex", "seed ends") && str_detect(ch, whole_re)
        ) {
          cur <- s_org
        } else if (cur %in% no_carry && !str_detect(ch, "\\blong$")) {
          cur <- if (p_org %in% no_carry) s_org else p_org
        }
        organs[ci] <- cur
      }
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = s_org,
        # the tube and lobes of a calyx or of the corolla
        organ = if_else(
          organs %in% c("tube", "lobes"),
          paste(if (p_org == "calyx") "calyx" else "corolla", organs),
          organs
        ),
        piece_text = pieces[pi],
        text = chunks,
        second_seed = cumany(str_detect(chunks, "second one"))
      )
    })
  })
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
num_rows <- flora_value_rows
count_rows <- flora_count_rows
dim_rows <- \(traits3, x, em = NA_character_) {
  flora_dim_rows(traits3, x, flora_grab_dims, em)
}
cat_rows <- \(trait, x, em = NA_character_) {
  flora_cat_rows(trait, flora_drop_asides(x), dict, em)
}
mut <- \(r, ...) if (is.null(r)) NULL else mutate(r, ...)
add_note <- \(r, n) {
  mut(r, notes = str_squish(paste(coalesce(notes, ""), n)))
}
# A chunk that states only the hairs of its organ. Alternatives ("glabrous or
# pubescent"), parts and changes with age do not match and stay unmapped.
hair_rows <- function(trait, core, x, hairy = "hairy", em = NA_character_) {
  m <- str_match(
    core,
    paste0(
      "^(?:(rarely|occasionally) )?",
      "(glabrous(?= on both (?:sides|surfaces)$|$)|",
      "(?:sparsely |brownish )?(?:pubescent|puberulent)",
      "(?= below$| on both sides$|$))"
    )
  )
  if (!is.na(m[1, 1])) {
    glab <- m[1, 3] == "glabrous"
    row(
      trait,
      m[1, 3],
      if (glab) "glabrous" else hairy,
      cq = m[1, 2],
      em = em,
      raw = x
    )
  }
}
follicle_genera <- c(
  "Alstonia",
  "Dyera",
  "Kibatalia",
  "Tabernaemontana",
  "Voacanga"
)

score_chunk <- function(cl, block, rank) {
  x <- cl$text
  lx <- str_to_lower(x)
  core <- str_remove(
    lx,
    "^(leaves|blades?|twigs|flowers|(mature )?corolla|(each )?mericarps?|fruits?|seeds?) "
  )
  dried <- str_detect(lx, dry_re)
  acc <- flora_collector()
  add <- acc$add
  # "4–25-flowered", "8–20 on each inflorescence"
  flower_count <- \() {
    m <- str_match(
      lx,
      paste0(
        "(?<![\\d–(])(",
        cnt,
        ")(?:-flowered\\b|\\)?,? (?:on each|per) inflorescence)|a few \\((",
        cnt,
        ")\\)"
      )
    )
    if (!is.na(m[1, 1])) {
      add(count_rows(
        "flowers_per_inflorescence",
        x,
        coalesce(m[1, 2], m[1, 3]),
        unit = "{count}/{count}"
      ))
    }
  }
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    g <- grab_size(x, keyword)
    if (!is.na(g)) {
      add(num_rows(trait, g, em = em, notes = notes, cq_text = x))
    }
  }

  switch(
    cl$organ,
    habit = {
      if (cl$piece == 1) {
        add(cat_rows("plant_growth_form", str_extract(lx, "^[^0-9]*")))
        size("plant_height", "(tall|high)\\b")
        size(
          "plant_diameter_breast_height",
          "diameter",
          notes = "Trunk diameter scored as plant_diameter_breast_height."
        )
      }
      add(cat_rows("stem_base_form", str_remove(lx, "buttresses absent")))
    },
    bark = if (!str_detect(lx, "latex|lenticel(?!lat)") || cl$chunk == 1) {
      bx <- str_remove(core, "^bark ") |>
        str_remove(" (or )?with .*$|(sometimes )?mottled with .*$")
      add(mut(cat_rows("bark_colour", bx), trait_value_raw = x))
      add(mut(cat_rows("bark_texture", bx), trait_value_raw = x))
    },
    twigs = {
      add(hair_rows("stem_hairs", core, x))
      if (!str_detect(lx, "\\byoung\\b")) {
        add(cat_rows("stem_shape", lx, em = "twigs"))
      }
    },
    stipules = {
      if (str_detect(lx, "^(intrapetiolar |with a distinct |stipules)")) {
        add(row(
          "leaf_stipule_presence",
          "stipule",
          "stipule_present",
          raw = x
        ))
      }
      size("leaf_stipule_length", "long")
    },
    leaves = if (!dried) {
      add(cat_rows("leaf_phyllotaxis", lx))
      add(cat_rows("leaf_arrangement", lx))
      if (core == "simple") {
        add(row("leaf_compoundness", "simple", raw = x))
      }
      if (!str_detect(core, "surface|vein")) {
        add(cat_rows("leaf_constitution", core))
      }
      add(hair_rows("leaf_hairs_adult_leaves", core, x))
      if (str_detect(core, "above|below") && !str_detect(core, "brown")) {
        side <- if (str_detect(core, "above")) "upper" else "lower"
        add(cat_rows(
          "leaf_surface_colour",
          core,
          em = paste(side, "surface")
        ))
        add(cat_rows("leaf_surface_reflectivity", core))
        add(cat_rows("leaf_glaucousness", core))
      }
      if (str_detect(lx, "\\bmargin\\b")) {
        add(cat_rows("leaf_margin", core))
      }
      if (!str_detect(core, "\\d")) {
        add(cat_rows("leaf_shape", core))
      }
      add(dim_rows(c("leaf_length", "leaf_width"), x))
      size("leaf_width", "wide")
      m <- str_match(lx, paste0("^(", rng, ") times as long as wide"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "leaf_length_to_width_ratio",
          x,
          m[1, 2],
          unit = "{dimensionless}",
          notes = "Length 'times as long as wide' scored as the ratio."
        ))
      }
    },
    base = add(cat_rows("leaf_base_shape", lx)),
    margin = add(cat_rows("leaf_margin", lx)),
    apex = add(cat_rows("leaf_apex_shape", str_remove(lx, " with a .*$"))),
    `lateral veins` = ,
    `marginal vein` = {
      m <- str_match(
        lx,
        paste0("(less than )?(", rng, ")°( angle)? with the midrib")
      )
      if (!is.na(m[1, 1])) {
        r <- count_rows(
          "leaf_secondary_vein_angle",
          x,
          m[1, 3],
          unit = "deg",
          notes = "Angle of the lateral veins with the midrib."
        )
        add(if (is.na(m[1, 2])) r else mut(r, value_type = "maximum"))
      }
      if (str_detect(lx, "perpendicular to the midrib")) {
        add(row(
          "leaf_secondary_vein_angle_categorical",
          "almost perpendicular",
          "perpendicular",
          raw = x,
          notes = "Middleton_2004 question 6."
        ))
      }
      # "sometimes joining near the margin to form a submarginal vein" varies
      if (
        str_detect(lx, "\\b(intra|sub)marginal vein") &&
          !str_detect(lx, "sometimes")
      ) {
        add(row(
          "leaf_intramarginal_vein",
          str_extract(lx, "\\b(intra|sub)marginal vein"),
          "intramarginal_vein_present",
          cq = str_extract(lx, "\\busually\\b"),
          raw = x
        ))
      }
      pos <- str_extract(lx, "right at margin|inset from margin")
      if (!is.na(pos)) {
        add(row(
          "leaf_intramarginal_vein_position",
          pos,
          if (pos == "right at margin") {
            "close_to_margin"
          } else {
            "remote_from_margin"
          },
          raw = x
        ))
      }
    },
    petiole = size("petiole_length", "long"),
    peduncle = {
      add(dim_rows(c("inflorescence_peduncle_length", NA), x))
      size("inflorescence_peduncle_length", "long")
    },
    inflorescences = {
      # "in whorls of 2–4, sometimes solitary": the inflorescence, not a flower
      if (!str_detect(lx, "solitary") || str_detect(lx, "\\bflower")) {
        add(cat_rows("inflorescence_type", lx))
      }
      size("inflorescence_length", "long")
      flower_count()
    },
    flowers = {
      add(cat_rows("flower_structural_sex_type", core))
      add(cat_rows("flower_perianth_symmetry", core))
      add(cat_rows("flower_shape", core))
      # "weakly or not scented" (Tabernaemontana pandacaqui) varies
      if (!str_detect(lx, "or not scented")) {
        add(cat_rows("flower_scent_production", core))
      }
      if (str_detect(core, "^5-merous$")) {
        add(count_rows("flower_perianth_merism", x, "5"))
      }
      flower_count()
    },
    pedicels = {
      add(dim_rows(c("pedicel_length", NA), x))
      size("pedicel_length", "long")
    },
    sepals = {
      add(dim_rows(c("flower_sepal_length", "flower_sepal_width"), x))
      size("flower_sepal_length", "long")
      # "free except at the very base", "connate only at base"
      if (str_detect(lx, "free except at|connate (only )?at base")) {
        add(row(
          "flower_sepal_fusion",
          str_extract(lx, "free except at (the very )?base|connate"),
          "connate",
          raw = x,
          notes = "Joined at the base only; Middleton_2004 question 5."
        ))
      }
    },
    `calyx lobes` = add(dim_rows(
      c("flower_sepal_length", "flower_sepal_width"),
      x,
      em = "calyx lobe"
    )),
    corolla = if (!str_detect(lx, "\\bbud\\b|throat|\\btop\\b")) {
      add(cat_rows("flower_shape", core))
      if (!str_detect(lx, paste0("\\d|", hair_re, "|\\btube\\b"))) {
        add(mut(
          cat_rows("flower_colour", str_remove(core, " with a .*$")),
          trait_value_raw = x
        ))
      }
    },
    `corolla tube` = if (!str_detect(lx, "\\bbud\\b")) {
      add(dim_rows(c("flower_tube_length", NA), x, em = "corolla tube"))
      size("flower_tube_length", "long", em = "corolla tube")
    },
    `corolla lobes` = add(dim_rows(
      c("flower_corolla_lobe_length", "flower_petal_width"),
      x,
      em = "corolla lobe"
    )),
    stamens = if (str_detect(lx, "free from each other")) {
      add(row(
        "flower_filament_fusion_categorical",
        "free from each other",
        "free",
        raw = x
      ))
    },
    filaments = size("flower_filament_length", "long"),
    anthers = {
      add(dim_rows(c("flower_anther_length", NA), x))
      add(cat_rows("flower_anther_attachment", lx))
      add(cat_rows("flower_anther_dehiscence", lx))
      add(cat_rows("flower_anther_orientation", str_remove(lx, "^anthers ")))
      if (lx == "dehiscing laterally") {
        add(row("flower_anther_orientation", lx, "latrorse", raw = x))
      }
    },
    ovary = {
      add(cat_rows("flower_ovary_position", lx))
      # the family text goes on to one-ovary alternatives
      if (rank != "family" && str_detect(lx, "\\b(2|two) [a-z ]*carpels\\b")) {
        add(count_rows("flower_structural_carpels_count", x, "2"))
      }
      add(dim_rows(c("flower_ovary_length", "flower_ovary_width"), x))
      size("flower_ovary_length", "(long|high)")
    },
    ovules = if (lx == "2 ovules per carpel") {
      add(count_rows("flower_ovules_per_functional_carpel_count", x, "2"))
    },
    style = {
      add(cat_rows("flower_style_shape", lx))
      size("flower_style_length", "long")
    },
    fruits = {
      em <- if (word(block, 1) %in% follicle_genera) {
        "follicle"
      } else if (word(block, 1) == "Ochrosia") {
        "mericarp"
      } else {
        NA_character_
      }
      if (rank != "species") {
        add(cat_rows("fruit_type", lx))
      }
      add(dim_rows(c("fruit_length", "fruit_width", "fruit_height"), x, em))
      size("fruit_length", "long", em = em)
      size("fruit_width", "diameter", em, "Diameter scored as fruit_width.")
      add(cat_rows("fruit_dehiscence", core))
      add(hair_rows("fruit_surface_hairs", core, x, em = em))
      m <- str_match(lx, paste0("^(", cnt, ")-seeded$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "seeds_per_fruit",
          x,
          m[1, 2],
          em = em,
          unit = "{count}/{count}"
        ))
      }
      if (!dried && !str_detect(core, "\\d")) {
        add(cat_rows("fruit_shape", core, em))
        add(cat_rows("fruit_surface_texture", core, em))
        add(cat_rows("fruit_constitution", core, em))
        add(cat_rows("fruit_surface_reflectivity", core, em))
        if (core == "fleshy") {
          add(row("fruit_fleshiness", "fleshy", em = em, raw = x))
        }
        if (!str_detect(core, hair_re)) {
          ripe <- str_detect(lx, "\\bripe|when mature|turning")
          fc <- cat_rows(
            "fruit_colour",
            str_remove_all(core, "^.*\\bturning |when (ripe|mature)|ripening"),
            em
          )
          if (!ripe) {
            fc <- add_note(
              fc,
              "Ripeness not stated (Kochummen_1995_2 question 3)."
            )
          }
          add(mut(fc, trait_value_raw = x))
        }
      }
    },
    # the rare small second seed of Ochrosia oppositifolia ("ellipsoid, 1–2.5 ×
    # 0.7–1.7 cm") is not scored; the hairs and colour after it are of all seeds
    seeds = if (!(cl$second_seed && str_detect(lx, "\\d|ellipsoid|second"))) {
      if (!str_detect(lx, "including wings")) {
        add(dim_rows(c("seed_length", "seed_width"), x))
      }
      add(hair_rows("seed_surface_hairs", core, x, hairy = "hairs"))
      add(cat_rows("dispersal_appendage", lx))
      if (!str_detect(lx, "\\d|aril|wing|coma|cilia")) {
        add(cat_rows("seed_shape", core))
        add(cat_rows("seed_colour", core))
      }
    },
    coma = if (str_detect(lx, "\\bcoma\\b")) {
      add(add_note(
        mut(cat_rows("dispersal_appendage", lx), trait_value_raw = x),
        "Middleton_2004 question 4."
      ))
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?(mm|cm|m)\\b")) ~ "size",
    str_detect(lx, hair_re) ~ "indumentum",
    str_detect(lx, "times as long") ~ "proportion",
    str_detect(lx, "overlapping") ~ "aestivation",
    str_detect(lx, "inserted|included|exserted") ~ "insertion",
    str_detect(lx, "pairs?\\b|\\d") ~ "count",
    str_detect(lx, "papery|leathery|fleshy|woody|soft") ~ "texture",
    str_detect(
      lx,
      "white|yellow|green|brown|\\bred|black|grey|purpl|orange|pink|cream|pale"
    ) ~ "colour",
    str_detect(lx, "winged|canaliculate|flattened|\\bshape|ovate|oid\\b") ~
      "shape",
    TRUE ~ "description"
  )
}

rare_q <- c("sometimes", "rarely", "occasionally", "very rarely")

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text)
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    score_chunk(as.list(cl[i, ]), p$block, p$rank)
  })
  # page of each chunk
  from <- 1L
  pos <- integer(nrow(cl))
  for (i in seq_len(nrow(cl))) {
    start <- fixed(str_sub(cl$text[i], 1, 25))
    k <- str_locate(str_sub(text, from), start)[1, 1]
    if (!is.na(k)) {
      from <- from + k - 1L
    }
    pos[i] <- from
  }
  pages <- map(
    round(pos * nchar(p$text) / nchar(text)),
    \(k) flora_page_at(p, k)
  )
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))
  scored <- lengths(cl$rows) > 0
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows) |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      cq = if_else(
        value_type == "mode" & is.na(cq) & any(cq %in% rare_q),
        "usually",
        cq
      )
    ) |>
    ungroup() |>
    select(-sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        if_else(
          sent_organ == "leaves" &
            organ %in% c("base", "margin", "apex", "midrib"),
          paste("leaf", organ),
          organ
        ),
        character_of(text),
        case_when(
          str_detect(str_to_lower(text), dry_re) ~
            "colour or surface on drying (herbarium)",
          organ == "bud" ~ "corolla in bud, not the open flower",
          organ == "disc" ~ "floral disc; candidate trait",
          organ == "domatia" ~ "candidate trait",
          str_detect(text, "\\blatex\\b") ~ "latex; candidate trait",
          str_detect(text, "pneumatophore") ~ "candidate trait",
          organ == "lateral veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          organ == "stamens" & str_detect(text, "inserted") ~
            "candidate trait",
          organ == "twigs" & str_detect(text, "diameter") ~
            "candidate trait",
          TRUE ~ ""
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
key_species <- c("Kopsia sleeseniana", "Tabernaemontana rostrata")
key_paras <- manual |>
  filter(taxon_name %in% key_species) |>
  separate_wider_regex(
    trait_value_raw,
    c(Description = ".*?", " (?=Only known from|India \\()", Annotation = ".*")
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
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 44)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

later_unmapped <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
  mutate(sentence = map(text, flora_split_sentences)) |>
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

# ---- higher ranks, assembly ----------------------------------------------------------

taxa <- desc_paras |>
  filter(rank == "species") |>
  distinct(block, rank)
members <- taxa |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = block,
    rank
  )
# Statements tied to a named genus or species ("(in Leuconotis)", "(except in A.
# angustifolia and A. macrophylla)") do not hold for the others.
named_re <- "\\b(in|In) ([A-Z]\\. )?[A-Z]?[a-z]+(, [A-Z][a-z]+)?\\)|\\b[A-Z]\\. [a-z]{4,}"
higher <- own |>
  filter(
    rank %in% c("family", "genus"),
    !str_detect(trait_value_raw, named_re)
  )
copied <- flora_copy_down(
  higher_rows = higher,
  own_rows = own,
  members = members
)
rejected <- attr(copied, "rejected")

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-rank) |>
  left_join(paras |> distinct(block, taxon_rank = rank), by = "block") |>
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

# ---- taxon flags -----------------------------------------------------------------------

n_mapped <- out |>
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
key_taxa <- manual |>
  distinct(taxon_name, taxon_rank) |>
  mutate(
    status = "key annotation",
    flag = case_when(
      taxon_rank == "variety" ~
        "Variety described only in the key to varieties (p. 40): not scored, inherits nothing; annotation kept as one unmapped row (user, 2026-12-07).",
      taxon_rank == "species" ~
        "Cultivated species described only in a key to species: habit scored by hand (raw/manual_rows.csv), the rest of the annotation unmapped (Middleton_2004 question 2).",
      TRUE ~
        "Genus described only in the key to genera (pp. 2--13): habit scored by hand at genus rank (raw/manual_rows.csv), the rest of the annotation unmapped."
    )
  )
flags <- bind_rows(
  taxa |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = "accepted",
      flag = if_else(
        block %in% key_species,
        "Described only in the key to species, in full: scored like the numbered species (question 2).",
        ""
      )
    ),
  key_taxa,
  tibble(
    taxon_name = "Vallariopsis",
    taxon_rank = "genus",
    status = "key annotation",
    flag = "In the key to genera but not collected in Sabah or Sarawak: not scored."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
