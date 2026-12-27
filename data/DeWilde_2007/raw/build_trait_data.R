# DeWilde_2007: extract traits from the Tree Flora of Sabah and Sarawak
# Polygalaceae treatment (W.J.J.O. de Wilde & B.E.E. Duyfjes 2007, TFSS vol. 6:
# 219--295). Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/DeWilde_2007/raw/trait_data.csv      mapped and unmapped records
#   data/DeWilde_2007/raw/unmapped_terms.csv  summary of unmapped records
#   data/DeWilde_2007/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Middleton_2004: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it starts
# with, else the organ of its piece or sentence. Scorers run per organ; every
# chunk that scores nothing stays as an unmapped row. Later sections are kept
# one sentence per row. Keys and figure captions are not read. Names are as
# printed.
#
# Xanthophyllum specifics (question numbers are those of metadata.yml):
# - Leaf colours, and fruit colours not labelled fresh or ripe, are herbarium
#   colours in this treatment ("light brown (blue when fresh)"): unmapped
#   (question 1).
# - Sepal whorls and petal kinds (longest, keel, lateral, upper, other) are
#   kept apart in entity_measured (question 2).
# - Axillary buds are resting leaf buds, entity_measured = axillary bud
#   (question 3).
# - Ovules are counted per ovary, not per carpel: unmapped (question 4).
# - Fruits described as young or immature are not scored.
suppressPackageStartupMessages(library(tidyverse))
source("data/DeWilde_2007/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/DeWilde_2007/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  leaf_apex_shape = c("\\bacutish\\b" = "acute"),
  leaf_glaucousness = c("\\bnot glaucous\\b" = "not_glaucous"),
  flower_petal_shape = c(
    "\\bboat-shaped\\b" = "boat-shaped",
    "\\bspathulate\\b" = "spathulate"
  ),
  flower_style_shape = c("\\bcurved\\b" = "curved"),
  fruit_constitution = c("\\bhard\\b" = "hard"),
  fruit_surface_reflectivity = c("\\bdull\\b" = "dull"),
  fruit_surface_texture = c(
    "\\bpustulate\\b" = "bumpy",
    # "irregularly 4-sulcate or not"
    "sulcate or not" = ""
  ),
  seed_shape = c("flattened-ovoid" = "ovoid_flattened"),
  dispersal_appendage = c("^inappendiculate$" = "none")
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    # "Flowers: pedicels ..." heads the pieces of the flower sentence
    str_replace("\\bFlowers: ", "Flowers; ") |>
    # "white (or rarely pink)": a commonness alternative
    str_replace_all(" \\(or (rarely [a-z]+)\\)", ", \\1") |>
    # the leaf tip of X. crassum is one chunk
    str_replace("with short, broad, blunt tip", "with short broad blunt tip") |>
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
dry_re <- "\\bdr(y|ying|ied)\\b"
colour_re <- paste0(
  "white|whitish|yellow|green|brown|\\bred|black|grey|purpl|orange|pink|",
  "cream|olive|violet|cinnamon"
)
hair_re <- paste0(flora_hair_re, "|glabr|ciliat|lanate|velvety|tuft")
# "(ovate-)elliptical", "acute (acuminate)": both states
open <- \(x) str_remove_all(x, "[()]")
# "1 (or 2)" and "1 or 2" as ranges
or_range <- function(x) {
  x |>
    str_replace_all("(\\d) \\(or (\\d+)\\)", "\\1(–\\2)") |>
    str_replace_all("(\\d) or (\\d+)", "\\1–\\2")
}

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                   ,
  "growth"         , "^growth\\b"          ,
  "bark"           , "^bark\\b"            ,
  "sapwood"        , "^sapwood\\b"         ,
  "twigs"          , "^twigs\\b"           ,
  "axillary buds"  , "^axillary buds?\\b"  ,
  "stipules"       , "^stipules?\\b"       ,
  "leaves"         , "^leaves\\b"          ,
  "inflorescences" , "^inflorescences?\\b" ,
  "flowers"        , "^flowers?\\b"        ,
  "fruits"         , "^fruits?\\b"         ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                              , ~within          ,
  "inner bark"           , "^(inner|slash) bark\\b"                         , "bark"           ,
  "lower trunk"          , "^older trunk\\b"                                , "bark"           ,
  "nodal glands"         , "^((with|without)( distinct)? )?nodal glands\\b" , "twigs"          ,
  "hairs"                , "^hairs\\b"                                      , "twigs"          ,
  "bud scales"           , "^scales\\b"                                     , "axillary buds"  ,
  "hairs"                , "^hairs\\b"                                      , "axillary buds"  ,
  "blade"                , "^blades?\\b"                                    , "leaves"         ,
  "base"                 , "^base\\b"                                       , "leaves"         ,
  "margin"               , "^margin\\b"                                     , "leaves"         ,
  "apex"                 , "^apex\\b"                                       , "leaves"         ,
  "leaf tip"             , "^tip\\b"                                        , "leaves"         ,
  "midrib"               , "^midrib\\b"                                     , "leaves"         ,
  "lateral veins"        , "^(lateral|basal|lowermost) veins\\b"            , "leaves"         ,
  "intercostal venation" , "^int(er|ra)costals? venation\\b"                , "leaves"         ,
  "leaf glands"          , "^(basal )?glands\\b"                            , "leaves"         ,
  "petiole"              , "^petioles?\\b"                                  , "leaves"         ,
  "nodal glands"         , "^nodal glands\\b"                               , "inflorescences" ,
  "axes"                 , "^ax(e|i)s\\b"                                   , "inflorescences" ,
  "internodes"           , "^internodes\\b"                                 , "inflorescences" ,
  "bracts"               , "^(lower |lowermost |basal )?bract(eole)?s\\b"   , "inflorescences" ,
  "hairs"                , "^(with )?hairs\\b"                              , "inflorescences" ,
  "pedicels"             , "^pedicels?\\b"                                  , "flowers"        ,
  "outer sepals"         , "^outer (sepals|ones)\\b"                        , "flowers"        ,
  "inner sepals"         , "^inner sepals\\b"                               , "flowers"        ,
  "sepals"               , "^sepals?\\b"                                    , "flowers"        ,
  "longest petal"        , "^(the )?longest( one| petal)?\\b"               , "flowers"        ,
  "keel"                 , "^keel\\b"                                       , "flowers"        ,
  "other petals"         , "^other petals\\b"                               , "flowers"        ,
  "lateral petals"       , "^lateral petals\\b"                             , "flowers"        ,
  "upper petals"         , "^(the )?upper (petals?|ones)\\b"                , "flowers"        ,
  "lower petals"         , "^((the )?three lower ones|lower petal)\\b"      , "flowers"        ,
  "petals"               , "^petals\\b"                                     , "flowers"        ,
  "perianth"             , "^perianth\\b"                                   , "flowers"        ,
  "stamens"              , "^stamens\\b"                                    , "flowers"        ,
  "filaments"            , "^filaments\\b"                                  , "flowers"        ,
  "anthers"              , "^anthers\\b"                                    , "flowers"        ,
  "disc"                 , "^disc\\b"                                       , "flowers"        ,
  "ovary"                , "^ovary\\b"                                      , "flowers"        ,
  "immature fruit"       , "^developing ovary\\b"                           , "flowers"        ,
  "ovules"               , "^ovules\\b"                                     , "flowers"        ,
  "pistil"               , "^pistil\\b"                                     , "flowers"        ,
  "style"                , "^style\\b"                                      , "flowers"        ,
  "stigma"               , "^stigma\\b"                                     , "flowers"        ,
  "hairs"                , "^(the )?hairs\\b"                               , "flowers"        ,
  "pericarp"             , "^pericarp\\b"                                   , "fruits"         ,
  "fruiting pedicels"    , "^fruiting pedicels?\\b"                         , "fruits"         ,
  "sepals in fruit"      , "^(sometimes )?sepals\\b"                        , "fruits"         ,
  "style in fruit"       , "^(the )?style\\b"                               , "fruits"         ,
  "embryo"               , "^(embryo|cotyledons|albumen)\\b"                , "seeds"
)
# these labels hold for their own chunk only, unless they head the piece:
# "without nodal glands, glabrous"
no_carry <- c("hairs", "nodal glands", "leaf tip")

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    if (str_detect(s, "^(Fruits|Seed) \\((young|immature)\\)")) {
      s_org <- "immature fruit"
    }
    parts <- part_organs |> filter(within == s_org)
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- coalesce(flora_match_organ(pieces[pi], parts), s_org)
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      organs <- character(length(chunks))
      for (ci in seq_along(chunks)) {
        # "petioles ..., glands absent" stays with the petiole
        c_org <- if (p_org == "petiole") {
          NA
        } else {
          flora_match_organ(chunks[ci], parts)
        }
        organs[ci] <- coalesce(c_org, cur)
        if (!is.na(c_org) && c_org %notin% no_carry) {
          cur <- c_org
        }
      }
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = s_org,
        organ = organs,
        piece_text = pieces[pi],
        text = chunks,
        # "flat, shiny and greenish above, paler and papillose below": the leaf
        # surface named next
        side = map_chr(seq_along(chunks), \(ci) {
          str_extract(
            paste(tail(chunks, length(chunks) - ci + 1), collapse = ", "),
            "\\babove\\b|\\bbelow\\b"
          )
        })
      )
    })
  })
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
count_rows <- flora_count_rows
cat_rows <- \(trait, x, em = NA_character_) flora_cat_rows(trait, x, dict, em)
mut <- \(r, ...) if (is.null(r)) NULL else mutate(r, ...)
# Hairs of a whole organ. "Glabrous or hairy" gives both levels. Not scored:
# parts of the organ, and an organ that turns glabrous with age (`piece`).
hair_rows <- function(trait, x, piece, hairy = "hairy") {
  lx <- str_remove_all(str_to_lower(x), "\\([^()]*\\)")
  if (
    str_detect(str_to_lower(piece), "glabrescent|younger parts") ||
      str_detect(lx, "ridges|remnant") ||
      !str_detect(lx, "glabrous|hairy|\\bhairs\\b")
  ) {
    return(NULL)
  }
  terms <- str_extract_all(lx, "(sub)?glabrous|hairy|\\bhairs\\b")[[1]]
  levels <- if_else(str_detect(terms, "glabrous"), "glabrous", hairy)
  row(
    trait,
    paste(unique(terms), collapse = " "),
    paste(unique(levels), collapse = " "),
    cq = str_match(lx, flora_qual_re)[, 2],
    raw = x
  )
}

score_chunk <- function(cl, rank) {
  x <- cl$text
  lx <- str_to_lower(x)
  core <- str_remove(
    lx,
    "^(leaves|blades?|twigs|flowers|petals|fruits?|pericarp|seeds?) "
  )
  dried <- str_detect(lx, dry_re)
  # sizes after "hairs" are of the hairs
  sx <- x |>
    str_remove("\\(?\\bhairs?\\b.*$") |>
    str_remove("\\(or more\\)") |>
    str_replace_all("\\bup to\\b", "to") |>
    # "to 15 m tall and 25 cm diameter": both are upper limits
    str_replace("\\b(to [^,]* tall) and (?=\\d)", "\\1 and to ")
  acc <- flora_collector()
  add <- acc$add
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    for (g in str_extract_all(sx, paste0(rng, "\\s?(mm|cm|m) ", keyword))[[
      1
    ]]) {
      r <- flora_value_rows(
        trait,
        str_extract(g, paste0(rng, "\\s?(mm|cm|m)\\b")),
        em = em,
        notes = notes,
        cq_text = sx
      )
      add(open_end(mut(r, trait_value_raw = x)))
    }
  }
  dims <- \(traits_k, em = NA_character_) {
    add(flora_dim_rows(traits_k, sx, \(y) flora_grab_dims(y, rng), em))
  }
  # "4–6(or more) cm": no upper limit
  open_end <- \(r) {
    if (str_detect(x, "\\(or more\\)")) r[r$value_type != "maximum", ] else r
  }
  sepals <- \(em = NA_character_) {
    dims(c("flower_sepal_length", "flower_sepal_width"), em)
    size("flower_sepal_length", "long\\b", em)
  }
  petals <- \(em = NA_character_) {
    dims(c("flower_petal_length", "flower_petal_width"), em)
    size("flower_petal_length", "long\\b", em)
    size("flower_petal_width", "wide\\b", em)
    if (!str_detect(lx, "\\d")) {
      add(cat_rows("flower_petal_shape", core, em))
    }
  }
  # ground colour of fresh petals; "the upper ones with a yellow spot" is a mark
  petal_colour <- \() {
    if (!dried && !str_detect(lx, paste0("\\d|", hair_re))) {
      r <- core |>
        str_remove(" and the upper .*$") |>
        str_remove_all("\\((light|pale|dark)\\) ") |>
        open() |>
        cat_rows(trait = "flower_colour")
      add(mut(r, trait_value_raw = x))
    }
  }
  # "dull green": dull describes the colour, not the gloss
  gloss <- str_remove_all(
    open(core),
    "\\bdull (?=[a-z -]*(green|grey|brown|glaucous))"
  )

  switch(
    cl$organ,
    habit = {
      add(cat_rows("plant_growth_form", str_extract(lx, "^[^0-9]*")))
      size("plant_height", "tall\\b")
      size(
        "plant_diameter_breast_height",
        "diameter\\b",
        notes = "Trunk diameter scored as plant_diameter_breast_height."
      )
      add(cat_rows("stem_base_form", lx))
    },
    bark = {
      bx <- core |>
        str_remove("^bark ") |>
        str_remove(" (or )?with .*$") |>
        str_remove_all("\\((light|pale|dark)\\) ") |>
        open()
      add(mut(cat_rows("bark_colour", bx), trait_value_raw = x))
      add(mut(cat_rows("bark_texture", bx), trait_value_raw = x))
    },
    twigs = {
      add(hair_rows("stem_hairs", x, cl$piece_text))
      add(cat_rows("stem_shape", lx, em = "twigs"))
    },
    `axillary buds` = if (!str_detect(lx, "smaller|scales")) {
      dims(c("bud_length", "bud_width"), "axillary bud")
      size("bud_length", "long\\b(?! stalk)", "axillary bud")
      if (str_detect(lx, "shorter than")) {
        size("bud_length", "?$", "axillary bud")
      }
    },
    stipules = if (lx == "stipules absent") {
      add(row("leaf_stipule_presence", "absent", "stipule_absent", raw = x))
    },
    leaves = {
      add(cat_rows("leaf_phyllotaxis", open(lx)))
      add(cat_rows("leaf_arrangement", lx))
      add(cat_rows("leaf_constitution", open(core)))
      if (core == "simple") {
        add(row("leaf_compoundness", "simple", raw = x))
      }
      if (core == "entire") {
        add(cat_rows("leaf_margin", core))
      }
      # glabrous: the whole leaf, with no hairs named in the piece; hairy: a
      # surface that always has hairs
      if (core == "glabrous" && !str_detect(cl$piece_text, "\\bhair")) {
        add(row("leaf_hairs_adult_leaves", "glabrous", raw = x))
      } else if (
        str_detect(core, "\\bhairy\\b") &&
          !str_detect(core, "glabrous|sometimes|often")
      ) {
        add(row("leaf_hairs_adult_leaves", "hairy", raw = x))
      } else if (
        str_detect(
          core,
          "^glabrous or [a-z -]*hairy( and not papillose)? below$"
        )
      ) {
        add(row("leaf_hairs_adult_leaves", "glabrous hairy", raw = x))
      }
      add(mut(
        cat_rows("leaf_glaucousness", str_remove(open(core), " or whitish")),
        trait_value_raw = x
      ))
      r <- cat_rows("leaf_surface_reflectivity", gloss)
      surface <- c(above = "upper surface", below = "lower surface")
      add(mut(r, trait_value_raw = x, entity_measured = surface[[cl$side]]))
    },
    blade = {
      if (!str_detect(core, "\\d")) {
        add(mut(cat_rows("leaf_shape", open(core)), trait_value_raw = x))
      }
      dims(c("leaf_length", "leaf_width"))
    },
    base = add(mut(
      cat_rows("leaf_base_shape", str_remove(open(lx), " (with|into) .*$")),
      trait_value_raw = x
    )),
    margin = if (!dried) {
      # the crenation of X. ellipticum is caused by glands
      add(cat_rows("leaf_margin", lx))
      add(cat_rows("leaf_margin_posture", lx))
    },
    apex = {
      ax <- str_remove(lx, " with .*$| \\(tip .*$")
      add(mut(cat_rows("leaf_apex_shape", open(ax)), trait_value_raw = x))
    },
    `lateral veins` = {
      # not scored: "sometimes", "forming ... or not", "not or only in apical
      # part", "or forming ..."
      if (
        str_detect(lx, "\\bint(ra|er)marginal vein\\b") &&
          !str_detect(lx, "sometimes|^or |\\bor (not|only)\\b|^veins and")
      ) {
        absent <- str_detect(lx, "^not forming")
        add(row(
          "leaf_intramarginal_vein",
          if (absent) "not forming" else "intramarginal vein",
          paste0("intramarginal_vein_", if (absent) "absent" else "present"),
          cq = str_extract(lx, "\\b(usually|mostly)\\b"),
          raw = x
        ))
      }
      m <- str_match(lx, paste0("(", rng, ")[º°] to the midrib"))
      if (!is.na(m[1, 1])) {
        add(count_rows("leaf_secondary_vein_angle", x, m[1, 2], unit = "deg"))
      }
    },
    petiole = {
      if (cl$chunk == 1) {
        size("petiole_length", "long\\b")
      }
      size("petiole_width", "thick\\b", notes = "Thickness scored as width.")
    },
    inflorescences = ,
    axes = {
      em <- if (cl$organ == "axes") "inflorescence axis" else NA_character_
      size("inflorescence_length", "long\\b", em)
      if (cl$organ == "inflorescences") {
        position <- c(
          axillary = "(?<!supra-)\\baxillary|\\bin the axils\\b",
          terminal = "terminal|\\bat the ends of young twigs\\b"
        )
        hit <- str_extract(lx, position)
        if (!all(is.na(hit))) {
          o <- order(str_locate(lx, position)[, 1], na.last = NA)
          add(row(
            "inflorescence_type",
            str_replace_all(paste(hit[o], collapse = "; "), " ", "_"),
            paste(names(position)[o], collapse = " "),
            raw = x
          ))
        }
        if (str_detect(lx, "raceme-like")) {
          add(cat_rows("inflorescence_type", lx))
        }
      }
      m <- str_match(
        lx,
        paste0(
          "(?<![\\d–(])(",
          cnt,
          ")( \\(or more\\))?(?:-flowered| (?:solitary )?flowers\\b)"
        )
      )
      if (!is.na(m[1, 1])) {
        r <- count_rows("flowers_per_inflorescence", x, m[1, 2])
        add(if (is.na(m[1, 3])) r else mut(r, value_type = "minimum"))
      }
    },
    flowers = {
      add(cat_rows("flower_structural_sex_type", core))
      add(cat_rows("flower_perianth_symmetry", core))
      if (str_detect(cl$piece_text, "^Flowers solitary")) {
        petal_colour()
      }
    },
    pedicels = size("pedicel_length", "long\\b"),
    sepals = {
      sepals()
      if (core == "free") {
        add(row(
          "flower_perianth_fusion_categorical",
          "sepals free",
          "perianth_parts_unfused",
          em = "sepals",
          raw = x
        ))
      }
    },
    `outer sepals` = ,
    `inner sepals` = sepals(cl$organ),
    petals = {
      petals()
      petal_colour()
      if (core == "free") {
        add(row("flower_petal_fusion", "free", raw = x))
      }
      if (rank == "genus" && lx == "petals 5") {
        add(count_rows("flower_perianth_merism", x, "5"))
      }
    },
    `longest petal` = ,
    keel = ,
    `other petals` = ,
    `lateral petals` = ,
    `lower petals` = ,
    `upper petals` = petals(cl$organ),
    stamens = {
      m <- str_match(
        or_range(lx),
        paste0("^(?:stamens|exceptionally) (", cnt, ")$")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_fertile_stamens_count", x, m[1, 2]))
      }
      size("flower_stamen_length", "long\\b")
      if (str_detect(lx, "(mon|tri)adelphous") && rank == "species") {
        add(row(
          "flower_filament_fusion_categorical",
          str_extract(lx, "(mon|tri)adelphous"),
          "connate",
          raw = x
        ))
      }
    },
    filaments = {
      size("flower_filament_length", "long\\b")
      terms <- str_extract_all(
        lx,
        "(?<!almost\\)? )\\bfree\\b(?! parts)|\\b(connate|united)\\b"
      )[[1]]
      if (length(terms)) {
        add(row(
          "flower_filament_fusion_categorical",
          paste(terms, collapse = " "),
          paste(if_else(terms == "free", "free", "connate"), collapse = " "),
          cq = str_extract(lx, "\\busually\\b"),
          raw = x
        ))
      }
    },
    anthers = {
      size("flower_anther_length", "long\\b")
      add(cat_rows("flower_anther_attachment", lx))
      # not "ciliate along slits", nor the family alternatives (pore or slits)
      if (str_detect(lx, "longitudinal slits$")) {
        add(cat_rows("flower_anther_dehiscence", lx))
        add(cat_rows("flower_anther_orientation", lx))
      }
    },
    ovary = {
      add(cat_rows("flower_ovary_position", lx))
      if (str_detect(lx, "composed of 2 median carpels")) {
        add(count_rows("flower_structural_carpels_count", x, "2"))
      }
      size(
        "flower_ovary_width",
        "diameter\\b",
        notes = "Diameter scored as width."
      )
    },
    style = {
      add(cat_rows("flower_style_shape", lx))
      size("flower_style_length", "long\\b")
    },
    fruits = {
      dims(c("fruit_length", "fruit_width"))
      size(
        "fruit_width",
        "diameter\\b",
        notes = "Diameter scored as fruit_width."
      )
      if (rank == "family") {
        add(cat_rows("fruit_type", lx))
      }
      add(cat_rows("fruit_dehiscence", core))
      add(hair_rows("fruit_surface_hairs", x, cl$piece_text))
      fresh <- str_match(lx, "\\(([^()]+) when (fresh|ripe)\\)")[, 2]
      if (!is.na(fresh)) {
        add(mut(cat_rows("fruit_colour", fresh), trait_value_raw = x))
      }
      if (!dried && !str_detect(lx, "\\d ?(mm|cm)")) {
        add(cat_rows("fruit_shape", open(core)))
        if (!str_detect(lx, "in apical part")) {
          add(cat_rows("fruit_surface_texture", core))
        }
        add(cat_rows("fruit_constitution", core))
        add(cat_rows("fruit_surface_reflectivity", gloss))
        add(cat_rows("fruit_fleshiness", core))
      }
    },
    pericarp = {
      size("fruit_wall_thickness", "thick\\b")
      add(hair_rows("fruit_surface_hairs", x, cl$piece_text))
      if (!dried) {
        add(cat_rows("fruit_surface_texture", core))
        if (!str_detect(lx, " or ")) {
          add(cat_rows("fruit_constitution", core, "pericarp"))
        }
      }
    },
    seeds = {
      m <- str_match(
        or_range(lx),
        paste0("^seeds? (more than )?(", cnt, ")( or more)?$")
      )
      if (!is.na(m[1, 1]) && rank != "genus" && rank != "family") {
        r <- count_rows("seeds_per_fruit", x, m[1, 3])
        open_end <- !is.na(m[1, 2]) || !is.na(m[1, 4])
        add(if (open_end) mut(r, value_type = "minimum") else r)
      }
      size("seed_length", "long\\b")
      add(cat_rows("seed_shape", core))
      add(cat_rows("dispersal_appendage", core))
      add(hair_rows("seed_surface_hairs", x, cl$piece_text, "hairs"))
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
    str_detect(lx, paste0(num, "\\)?\\s?(mm|cm|m)\\b")) ~ "size",
    str_detect(lx, hair_re) ~ "indumentum",
    str_detect(lx, "papill") ~ "papillae",
    str_detect(lx, "pairs?\\b|\\d") ~ "count",
    str_detect(lx, "\\bgland") ~ "glands",
    str_detect(lx, colour_re) ~ "colour",
    str_detect(lx, "reticulate|scalariform") ~ "venation pattern",
    str_detect(lx, "raised|sunken|prominent|flat\\b|bullate|obscure|distinct") ~
      "relief",
    str_detect(lx, "wrinkled|smooth|furrowed|corky") ~ "surface",
    str_detect(lx, "thin|thick|hard|soft|brittle|firm") ~ "texture",
    TRUE ~ "description"
  )
}

rare_q <- c(
  "sometimes",
  "rarely",
  "occasionally",
  "very rarely",
  "exceptionally"
)

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text)
  cl$rows <- map(seq_len(nrow(cl)), \(i) score_chunk(as.list(cl[i, ]), p$rank))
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
        value_type != "minimum" & is.na(cq) & any(cq %in% rare_q),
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
          organ %in% c("base", "margin", "apex", "midrib"),
          paste("leaf", organ),
          organ
        ),
        character_of(text),
        case_when(
          str_detect(str_to_lower(text), dry_re) ~
            "colour or surface on drying (herbarium)",
          str_detect(text, "\\b(unknown|not seen)\\b") ~ "not known",
          organ == "immature fruit" ~ "young or immature fruit",
          organ %in%
            c("leaves", "fruits", "pericarp") &
            str_detect(text, colour_re) ~
            "colour not stated to be of fresh material; question 1",
          organ == "lateral veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          organ %in% c("nodal glands", "leaf glands") ~ "candidate trait",
          organ == "intercostal venation" ~ "candidate trait",
          organ == "leaves" & str_detect(text, "papillose") ~
            "candidate trait",
          organ == "ovules" ~ "ovules per ovary; question 4",
          organ == "ovary" & str_detect(text, "stipitate|sessile") ~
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
      source_section = if (p$block == key_species) {
        "Description in key"
      } else {
        "Description"
      }
    )
}

# ---- descriptions and later sections -----------------------------------------------

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c", pdf_page = "i", printed_page = "i"),
  na = ""
)

# Native species described in full, but only in the key to species, is scored
# like the numbered ones (user, 2026-12-27). The text from the distribution on
# is not a description.
key_species <- "Xanthophyllum crassum"
key_paras <- manual |>
  filter(taxon_name == key_species) |>
  separate_wider_regex(
    trait_value_raw,
    c(Description = ".*?", " (?=Endemic in Borneo)", Annotation = ".*")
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
    text,
    pdf_page,
    printed_page,
    label_len = 0L,
    # the annotation is on one page
    line_start = list(1),
    line_pdf_page = as.list(pdf_page),
    line_printed_page = as.list(printed_page)
  )
manual <- filter(manual, taxon_name != key_species)
paras <- bind_rows(paras, key_paras)

desc_paras <- filter(paras, section == "Description")
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 54)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

unnamed_re <- " sp\\. [ABC]$"
later_unmapped <- paras |>
  filter(
    section %notin%
      c("Description", "Nomenclature") |
      # the unnamed species have remarks only, set as nomenclature
      (str_detect(block, unnamed_re) & !str_detect(text, "^\\(subgen"))
  ) |>
  mutate(
    section = if_else(section == "Nomenclature", "Remarks", section),
    sentence = map(text, flora_split_sentences)
  ) |>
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
  ) |>
  # two ripe fruit colours are scored by hand
  filter(
    str_remove(trait_value_raw, "\\.$") %notin%
      str_remove(manual$trait_value_raw, "\\.$")
  )

# ---- higher ranks, assembly ----------------------------------------------------------

taxa <- desc_paras |>
  filter(rank %in% c("species", "subspecies")) |>
  distinct(block, rank)
members <- taxa |>
  mutate(
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2)
  )
# Flowers or fruits printed as unknown or not seen get no copied value for them.
fruit_traits <- "^(fruit|seed|dispersal)_"
unknown <- tribble(
  ~block                                   , ~unknown_re                                   ,
  "Xanthophyllum contractum"               , "^flower_"                                    ,
  "Xanthophyllum hildebrandii"             , "^flower_"                                    ,
  "Xanthophyllum pachycarpon"              , "^flower_"                                    ,
  # the ovary is known
  "Xanthophyllum heterophyllum"            , "^flower_(?!ovary)"                           ,
  "Xanthophyllum longum"                   , "^flower_(?!ovary)"                           ,
  "Xanthophyllum nitidum"                  , paste0("^flower_(?!ovary)|", fruit_traits)    ,
  # stamens (and pistil) not seen
  "Xanthophyllum crassum"                  , paste0("^flower_(?!ovary|pe)|", fruit_traits) ,
  "Xanthophyllum korthalsianum"            , paste0("^flower_(?!ovary|pe)|", fruit_traits) ,
  # anthers not seen
  "Xanthophyllum discolor subsp. discolor" , "^flower_anther"                              ,
  "Xanthophyllum rectum"                   , "^flower_anther"                              ,
  "Xanthophyllum ceraceifolium"            , fruit_traits                                  ,
  "Xanthophyllum ovatifolium"              , fruit_traits                                  ,
  "Xanthophyllum reflexum"                 , fruit_traits
)
copied <- flora_copy_down(
  higher_rows = filter(own, rank %in% c("family", "genus")),
  # the leaves of X. ellipticum, "margin sometimes shallowly crenate", are
  # otherwise entire: no contradiction of the family statement
  own_rows = mutate(
    own,
    trait_value_clean = if_else(
      trait %in% "leaf_margin",
      paste("entire", trait_value_clean),
      trait_value_clean
    )
  ),
  members = members
)
rejected <- attr(copied, "rejected")
copied <- copied |>
  left_join(unknown, by = "block") |>
  filter(!str_detect(trait, coalesce(unknown_re, "(?!x)x"))) |>
  select(-unknown_re)

out <- bind_rows(own, copied, later_unmapped) |>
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
      taxon_rank %in%
        c("species", "subspecies") &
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
  bind_rows(manual) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", "subspecies", "variety")),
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

flags <- paras |>
  filter(rank %in% c("species", "subspecies")) |>
  distinct(taxon_name = block, taxon_rank = rank) |>
  bind_rows(distinct(manual, taxon_name, taxon_rank)) |>
  distinct() |>
  left_join(
    out |>
      filter(!is.na(trait), trait != "") |>
      count(taxon_name, name = "n_mapped_rows"),
    by = "taxon_name"
  ) |>
  mutate(
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    status = case_when(
      str_detect(taxon_name, unnamed_re) ~ "incompletely known",
      taxon_rank %in%
        c("genus", "variety") |
        str_detect(taxon_name, "^(Polygala|Salomonia)") ~ "key annotation",
      TRUE ~ "accepted"
    ),
    flag = case_when(
      status == "incompletely known" ~
        "Unnamed species with remarks only (pp. 294--295): not scored; the remarks are kept as unmapped rows.",
      taxon_name == key_species ~
        "Described only in the key to species (p. 226), in full: scored like the numbered species (user, 2026-12-27).",
      taxon_name == "Xanthophyllum discolor" ~
        "Described through its only subspecies in the region, subsp. discolor; no species-rank values.",
      taxon_rank == "subspecies" ~
        "The only subspecies in the region: its description is scored at subspecies rank.",
      taxon_rank == "variety" ~
        "Variety described only in a key to varieties: not scored, inherits nothing; annotation kept as one unmapped row (user, 2026-12-07).",
      taxon_rank == "genus" ~
        "Genus described only in the key to genera (pp. 220--221): habit scored by hand at genus rank, the rest of the annotation unmapped.",
      status == "key annotation" ~
        "Species named only in the key to genera or the family Ecology: habit scored by hand (raw/manual_rows.csv).",
      TRUE ~ ""
    )
  ) |>
  select(taxon_name, taxon_rank, status, n_mapped_rows, flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
