# Yao_2015: extract traits from the Flora of Peninsular Malaysia
# Aristolochiaceae treatment (T.L. Yao 2015, FPM Series II, vol. 5: 5--46).
# Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Yao_2015/raw/trait_data.csv      mapped and unmapped records
#   data/Yao_2015/raw/unmapped_terms.csv  summary of unmapped records
#   data/Yao_2015/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Middleton_2004: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of its piece or sentence. Scorers run per organ;
# every chunk that scores nothing stays as an unmapped row. Later sections are
# kept one sentence per row. Keys and figure captions are not read.
#
# Aristolochiaceae specifics (question numbers are those of metadata.yml):
# - One perianth whorl, so perianth traits and no corolla (question 1).
# - The utricle, limb lobes and base cup of the perianth, the stalk of pedicel
#   and ovary, and the shape of the style column have no trait: unmapped.
# - Capsules and seeds of Thottea parviflora are described from a Thai
#   specimen (Note, p. 30): unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/Yao_2015/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Yao_2015/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  plant_growth_form = c(
    "\\btop of trees\\b" = "",
    "\\bclimbing undershrubs or shrubs\\b" = "subshrub shrub climber",
    "\\bclimbing or scandent shrub\\b" = "shrub climber",
    "\\bcreeper or climber\\b" = "climber",
    "\\bcreeper\\b" = "climber",
    "\\bundershrubs?\\b" = "subshrub"
  ),
  stem_growth_habit = c(
    "\\berect\\b" = "erect",
    "\\bdecumbent\\b" = "decumbent",
    "\\btufted\\b" = "tufted"
  ),
  stem_branching_form = c(
    "\\b(not |un)branched\\b" = "unbranched",
    "\\b(sparsely|scarcely) branched\\b" = "sparsely-branched",
    "\\bmuch branched\\b" = "much-branched"
  ),
  leaf_lobation = c(
    "\\bnot lobed\\b|\\bentire\\b" = "unlobed",
    "\\bdeeply 3-lobed\\b" = "lobed_deep"
  ),
  leaf_surface_colour = c("\\bbluish green\\b" = "blue_green"),
  petiole_shape = c("\\bslender\\b" = "slender"),
  inflorescence_type = c(
    "\\bin axils of foliage leaves\\b" = "axillary"
  ),
  flower_colour = c("(?<![a-z])(light )?grey\\b" = "grey"),
  flower_orientation = c(
    "\\berect\\b" = "up",
    "\\bheld horizontally\\b" = "lateral"
  ),
  flower_filament_fusion_categorical = c(
    "\\bfree\\b" = "free",
    "\\badnate\\b" = "adnate"
  ),
  flower_anther_dehiscence = c(
    "\\blongitudinally dehiscing\\b" = "longitudinal_slit"
  ),
  fruit_type = c("\\bcapsulate\\b" = "capsule"),
  fruit_shape = c(
    "\\bstraight\\b" = "straight",
    "\\btwisted\\b" = "twisted",
    "\\bcurved\\b" = "curved"
  ),
  fruit_surface_hairs = c("\\bvillose\\b" = "hairy"),
  seed_shape = c("\\btriangular-orbicular\\b" = ""),
  seed_surface_texture = c(
    "\\ba few warts\\b" = "",
    "\\bwarty\\b|\\bpimply\\b" = "bumpy"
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
    # "c. 30 by 8 mm": flora_norm() stops on a text with two such sizes
    str_replace_all("(?<=\\d) by (?=\\d)", " × ") |>
    # "Leaves: petiole ..." heads the pieces of its sentence
    str_replace_all("\\b(Leaves|Flowers?|Fruits): ", "\\1; ") |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|to\\s)?",
  num,
  "(?:–",
  num,
  ")?(?:\\s?\\(–",
  num,
  "\\))?"
)
cnt <- "(?:\\(\\d+–\\)\\s?)?(?:c\\.\\s?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"
# "c. 1.8 mm wide" -> "c. 1.8 mm"
grab_size <- \(x, keyword) {
  str_remove(flora_grab(x, keyword, rng), "(?<=mm|cm|m) .*$")
}
hair_re <- paste0(flora_hair_re, "|villos|glabr|ciliate")

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                       ,
  "rhizome"        , "^rhizome\\b"             ,
  "old stem"       , "^old stem\\b"            ,
  "stem"           , "^stem\\b"                ,
  "plants"         , "^(hairs|plants)\\b"      ,
  "stipules"       , "^stipules\\b"            ,
  "leaves"         , "^leaves\\b"              ,
  "inflorescences" , "^inflorescences?\\b"     ,
  "bracts"         , "^bracts\\b"              ,
  "flowers"        , "^flowers?\\b"            ,
  "fruits"         , "^(fruits?|capsules?)\\b" ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ            , ~re                                                                                                        , ~within          ,
  "old stem"        , "^old stem\\b"                                                                                             , "stem"           ,
  "young stem"      , "^young stem\\b"                                                                                           , "stem"           ,
  "nodes"           , "^((above |constricted above )?nodes|scrambling stem)\\b"                                                  , "stem"           ,
  "leaf count"      , "^foliage leaves\\b"                                                                                       , "leaves"         ,
  "reduced leaves"  , "^(bract-like reduced leaves|leaves on lower part)\\b"                                                     , "leaves"         ,
  "petiole"         , "^petiole\\b"                                                                                              , "leaves"         ,
  "leaves"          , "^(lamina|indumentum|beneath|upper surface|lower surface)\\b"                                              , "leaves"         ,
  "first leaf"      , "^first foliage lamina\\b"                                                                                 , "leaves"         ,
  "sinus"           , "^(auricles|sinus)\\b"                                                                                     , "leaves"         ,
  "base"            , "^base\\b"                                                                                                 , "leaves"         ,
  "margin"          , "^margin\\b"                                                                                               , "leaves"         ,
  "apex"            , "^apex\\b"                                                                                                 , "leaves"         ,
  "leaf lobe"       , "^(mid-lobe|side lobes|lobes)\\b"                                                                          , "leaves"         ,
  "midrib"          , "^midrib\\b"                                                                                               , "leaves"         ,
  "venation"        , "^(venation|lateral veins|intercostal veins|(\\w+ )?basal pair|(palmate|pinnate|spaced) (pairs?|vein))\\b" , "leaves"         ,
  "peduncle"        , "^peduncle\\b"                                                                                             , "inflorescences" ,
  "bracts"          , "^bracts\\b"                                                                                               , "inflorescences" ,
  "pedicel"         , "^pedicel and ovary\\b"                                                                                    , "flowers"        ,
  "ovary"           , "^ovary\\b"                                                                                                , "flowers"        ,
  "held"            , "^perianth held\\b"                                                                                        , "flowers"        ,
  "perianth lobes"  , "^perianth lobes\\b"                                                                                       , "flowers"        ,
  "perianth tube"   , "^(perianth )?tube\\b"                                                                                     , "flowers"        ,
  "perianth"        , "^perianth\\b"                                                                                             , "flowers"        ,
  "stipe"           , "^with(out)? a stipe\\b"                                                                                   , "flowers"        ,
  "utricle"         , "^(utricle|inside utricle)\\b"                                                                             , "flowers"        ,
  "limb"            , "^(limb|front lobe|rear lobe)\\b"                                                                          , "flowers"        ,
  "mouth"           , "^mouth\\b"                                                                                                , "flowers"        ,
  "cup"             , "^the base contracted\\b|^base contracted\\b"                                                              , "flowers"        ,
  "perianth base"   , "^(base|lobes) \\b"                                                                                        , "flowers"        ,
  "gynostemium"     , "^gynostemium\\b"                                                                                          , "flowers"        ,
  "stamen whorl"    , "^(upper|lower) whorl\\b"                                                                                  , "flowers"        ,
  "stamens"         , "^stamens\\b"                                                                                              , "flowers"        ,
  "filaments"       , "^filaments?\\b"                                                                                           , "flowers"        ,
  "anthers"         , "^anthers\\b"                                                                                              , "flowers"        ,
  "style column"    , "^style column\\b"                                                                                         , "flowers"        ,
  "ovules"          , "^(ovules|placentation|carpels)\\b"                                                                        , "flowers"        ,
  "stigmatic lobes" , "^(stigmatic lobes|stigma)\\b"                                                                             , "flowers"        ,
  "fruit stalk"     , "^stalk\\b"                                                                                                , "fruits"         ,
  "fruits"          , "^capsule\\b"                                                                                              , "fruits"
)
# parts whose chunk does not carry over: "ripening brown, stalk 2--4 cm long,
# globose", "tube inner surface cream, mouth and lip beneath dark purple-red,
# 4--10.6 cm long"
no_carry <- c(
  "old stem",
  "young stem",
  "held",
  "stipe",
  "mouth",
  "perianth base",
  "leaf lobe",
  "stamen whorl"
)
carry_on <- \(cur, ch) {
  switch(
    cur,
    `old stem` = FALSE,
    `young stem` = FALSE,
    stipe = str_detect(ch, "\\blong$"),
    `leaf lobe` = !str_detect(ch, "outline|×"),
    `stamen whorl` = FALSE,
    `fruit stalk` = str_detect(ch, "\\blong$") && !str_detect(ch, "outline"),
    `perianth tube` = !str_detect(ch, "^(4–10\\.6 cm)"),
    cur %notin% no_carry
  )
}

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
    p_orgs <- map_chr(pieces, \(p) flora_match_organ(p, parts))
    # "peduncle not branched; 0.5--1.5 cm long": the size is the peduncle's
    cut_ped <- lag(p_orgs) %in% "peduncle" & is.na(p_orgs)
    p_orgs[cut_ped] <- "peduncle"
    p_orgs <- coalesce(p_orgs, s_org)
    map_dfr(seq_along(pieces), \(pi) {
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_orgs[pi]
      organs <- character(length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- flora_match_organ(chunks[ci], parts)
        if (!is.na(c_org)) {
          # "base not contracted" in the cup piece, "base rounded" of a bract
          cur <- c_org
        } else if (ci > 1 && !carry_on(cur, chunks[ci])) {
          cur <- if (p_orgs[pi] == cur) s_org else p_orgs[pi]
        }
        # "mid-lobe 11--15 cm long, apex acuminate": the apex of a lobe
        if (cur == "apex" && any(organs == "leaf lobe")) {
          cur <- "leaf lobe"
        }
        organs[ci] <- cur
      }
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = s_org,
        organ = organs,
        piece_text = pieces[pi],
        text = chunks
      )
    })
  })
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
num_rows <- flora_value_rows
count_rows <- flora_count_rows
dim_rows <- \(traits2, x, em = NA_character_) {
  flora_dim_rows(traits2, x, flora_grab_dims, em)
}
cat_rows <- \(trait, x, em = NA_character_) {
  flora_cat_rows(trait, flora_drop_asides(x), dict, em)
}
mut <- \(r, ...) if (is.null(r)) NULL else mutate(r, ...)
add_note <- \(r, n) {
  mut(r, notes = str_squish(paste(coalesce(notes, ""), n)))
}

glabrous_leaves <- c("Aristolochia acuminata", "Aristolochia curtisii")
hairy_leaves <- c("Aristolochia foveolata", "Aristolochia minutiflora")
# lobe sizes that contradict the rest of the description (question 6)
odd_lobes <- c("Thottea piperiformis", "Thottea tricornis")

# Ground colour of the perianth, without tinges, patches, veins and rims.
colour_rows <- function(x, block) {
  # "velvety dark blue": not a statement on hairs
  lx <- str_remove(str_to_lower(x), "\\bvelvety ")
  em <- case_when(
    str_detect(lx, "inner surface") ~ "perianth inner surface",
    str_detect(lx, "outer surface|beneath") ~ "perianth outer surface",
    TRUE ~ "perianth"
  )
  if (
    str_detect(
      lx,
      paste0("\\d|^veins|tinged pale greenish grey|with age|", hair_re, "$")
    ) ||
      # "venation distinct, dark purple-red": the veins (question 1)
      (block == "Thottea kamarudiniana" && lx == "dark purple-red")
  ) {
    return(NULL)
  }
  cx <- lx |>
    # a second colour form in brackets, confirmed in the Note (p. 43)
    str_replace("with dark purple-red rim \\((or [^)]+)\\)", "\\1") |>
    str_remove(" tinged .*$| with (purple|a creamy) .*$")
  mut(cat_rows("flower_colour", cx, em), trait_value_raw = x)
}

score_leaf <- function(cl, block, rank, add, size) {
  x <- cl$text
  lx <- str_to_lower(x)
  core <- str_remove(lx, "^(lamina( surface)?|leaves|upper surface) ")
  dried <- str_detect(core, "^drying")
  if (dried) {
    return(invisible(NULL))
  }
  add(cat_rows("leaf_phyllotaxis", lx))
  if (core == "simple") {
    add(row("leaf_compoundness", "simple", raw = x))
  }
  add(cat_rows("leaf_petiole_presence", lx))
  add(cat_rows("leaf_constitution", core))
  add(cat_rows("leaf_lobation", core))
  if (!str_detect(core, "\\d|outline")) {
    add(cat_rows("leaf_shape", core))
  }
  add(dim_rows(c("leaf_length", "leaf_width"), x))
  if (str_detect(core, "above$|beneath")) {
    side <- if (str_detect(core, "above$")) "upper" else "lower"
    add(cat_rows(
      "leaf_surface_colour",
      core,
      em = paste(side, "surface")
    ))
  }
  if (str_detect(core, "glaucous")) {
    add(mut(
      cat_rows("leaf_glaucousness", str_remove(core, " or drying brown")),
      trait_value_raw = x
    ))
  }
  m <- str_match(lx, paste0("^leaves (", cnt, ") on one stem"))
  if (!is.na(m[1, 1])) {
    add(count_rows("leaf_count", x, m[1, 2], notes = "Leaves per stem."))
  }
  # Hairs. Thottea: "indumentum beneath puberulent", "beneath glabrous".
  beneath <- str_match(
    lx,
    paste0(
      "^(?:indumentum )?beneath (?:sparsely |densely )?",
      "(puberulent|pubescent|tomentose|glabrous)"
    )
  )[1, 2]
  hair <- case_when(
    !is.na(beneath) ~ if_else(beneath == "glabrous", "glabrous", "hairy"),
    block %in% glabrous_leaves & core == "glabrous" ~ "glabrous",
    block %in% hairy_leaves & str_detect(core, "puberulent") ~ "hairy",
    block == "Thottea" & lx == "pubescent or tomentose" ~ "hairy"
  )
  if (!is.na(hair)) {
    add(row(
      "leaf_hairs_adult_leaves",
      coalesce(beneath, str_extract(core, "glabrous|puberulent|pubescent")),
      hair,
      raw = x,
      notes = case_when(
        block == "Thottea tomentosa" ~
          "Source adds '(at least the young ones), sometimes sparsely so'.",
        block == "Aristolochia minutiflora" ~
          "Sometimes hairy only on the veins.",
        block == "Thottea piscodora" ~
          "Lower surface; the genus is 'glabrous above' (p. 17).",
        hair == "hairy" & rank == "species" ~ "Lower surface."
      )
    ))
  }
}

score_chunk <- function(cl, block, rank) {
  x <- cl$text
  lx <- str_to_lower(x)
  is_sp <- rank == "species"
  acc <- flora_collector()
  add <- acc$add
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    g <- grab_size(x, keyword)
    if (!is.na(g)) {
      add(num_rows(trait, g, em = em, notes = notes, cq_text = x))
    }
  }
  count <- \(trait, value, em = NA_character_, notes = NA_character_) {
    if (!is.na(value)) {
      add(count_rows(trait, x, value, em = em, notes = notes))
    }
  }
  # capsule and seeds of a Thai specimen (Note, p. 30)
  if (
    block == "Thottea parviflora" && cl$sent_organ %in% c("fruits", "seeds")
  ) {
    return(NULL)
  }

  switch(
    cl$organ,
    habit = {
      gf <- cat_rows("plant_growth_form", lx)
      if (str_detect(lx, "creeper")) {
        gf <- add_note(gf, "Printed 'creeper'; question 2.")
      }
      add(gf)
      size("plant_height", "tall\\b")
      if (str_detect(lx, "climb")) {
        size("plant_height_climbing_plant", "high\\b")
      }
      size("stem_length", "long\\b")
      add(cat_rows(
        "stem_growth_habit",
        if (is_sp) "" else str_remove(lx, "herbs")
      ))
    },
    stem = {
      add(add_note(
        cat_rows("stem_growth_habit", lx),
        if (str_detect(lx, "at base|near base")) "At the base of the stem."
      ))
      add(add_note(
        cat_rows(
          "stem_branching_form",
          # "not branched or in some sparsely branched"
          str_replace(lx, "not branched or", "unbranched or")
        ),
        if (str_detect(lx, "scarcely")) {
          "'Scarcely branched' scored as sparsely-branched; question 3."
        }
      ))
      if (word(block, 1) == "Thottea" && is_sp) {
        g <- coalesce(
          grab_size(x, "diameter"),
          str_match(x, paste0("^diameter (", rng, "\\s?mm)"))[1, 2]
        )
        if (!is.na(g)) {
          add(num_rows(
            "stem_diameter",
            g,
            notes = "Position on the stem not stated; question 3.",
            cq_text = x
          ))
        }
      }
      add(cat_rows("stem_hairs", lx))
    },
    `old stem` = add(cat_rows("bark_texture", lx)),
    stipules = add(cat_rows("leaf_stipule_presence", lx)),
    `leaf count` = {
      m <- str_match(lx, paste0("^foliage leaves (", cnt, ") on one stem"))
      count("leaf_count", m[1, 2], notes = "Foliage leaves per stem.")
    },
    petiole = {
      size("petiole_length", "long")
      size("petiole_width", "thick", notes = "Printed 'thick'.")
      sl <- cat_rows("petiole_shape", lx)
      if (str_detect(cl$piece_text, "sometimes rather stout")) {
        sl <- mut(sl, cq = "usually")
      }
      add(sl)
    },
    leaves = score_leaf(cl, block, rank, add, size),
    `first leaf` = {
      if (!str_detect(lx, "\\d")) {
        add(cat_rows("leaf_shape", lx, em = "first foliage leaf"))
      }
      add(dim_rows(
        c("leaf_length", "leaf_width"),
        x,
        em = "first foliage leaf"
      ))
    },
    base = add(cat_rows("leaf_base_shape", lx)),
    margin = if (!str_detect(lx, "dried")) add(cat_rows("leaf_margin", lx)),
    apex = add(cat_rows("leaf_apex_shape", lx)),
    inflorescences = {
      # "solitary" is the inflorescence at its node, not a flower; the text on
      # flowers "elsewhere solitary" is not of Malaysian species
      ix <- str_remove(lx, " or elsewhere .*$")
      if (!str_detect(ix, "flower")) {
        ix <- str_remove(ix, "\\bsolitary\\b")
      }
      add(mut(cat_rows("inflorescence_type", ix), trait_value_raw = x))
    },
    peduncle = size("inflorescence_peduncle_length", "long"),
    bracts = add(dim_rows(c("flower_bract_length", "flower_bract_width"), x)),
    flowers = {
      add(cat_rows("flower_structural_sex_type", lx))
      add(cat_rows("flower_perianth_symmetry", lx))
      if (is_sp) {
        add(cat_rows("flower_orientation", lx))
      }
    },
    held = add(cat_rows("flower_orientation", lx)),
    ovary = {
      size("flower_ovary_width", "thick", notes = "Printed 'thick'.")
      if (rank != "species") {
        add(cat_rows("flower_ovary_position", lx))
        # "4- (in Thottea) or 6- (in Aristolochia) locular": from the genera
        m <- str_match(lx, "^(\\d)-(loculed|locular)$")
        count(
          "flower_structural_carpels_count",
          m[1, 2],
          notes = "From the number of locules."
        )
      }
    },
    ovules = add(cat_rows("flower_gynoecium_placentation", lx)),
    perianth = ,
    `perianth base` = ,
    mouth = {
      m <- str_match(lx, "^(?:perianth )?(?:obscurely )?(3)-lobed$")
      count("flower_perianth_merism", m[1, 2], notes = "Perianth lobes.")
      if (cl$organ == "perianth") {
        size("flower_length", "long", em = "perianth")
        size("flower_diameter", "diameter", em = "perianth")
        add(cat_rows("flower_shape", lx))
        add(colour_rows(x, block))
      }
    },
    limb = {
      # the 2-lobed limbs of the other species are a lip shape (question 1)
      count(
        "flower_perianth_merism",
        str_match(lx, "^(3)-lobed$")[1, 2],
        notes = "Perianth lobes (limb)."
      )
      size("flower_diameter", "diam", em = "perianth limb")
    },
    `perianth tube` = {
      if (!str_detect(lx, "surface")) {
        add(dim_rows(c("flower_tube_length", NA), x, em = "perianth tube"))
        size("flower_tube_length", "long", em = "perianth tube")
      }
    },
    `perianth lobes` = if (block %notin% odd_lobes) {
      add(dim_rows(
        c("flower_sepal_length", "flower_sepal_width"),
        x,
        em = "perianth lobe"
      ))
    },
    stamens = {
      if (!str_detect(lx, "greater elsewhere|in thottea")) {
        m <- str_match(
          lx,
          paste0("^stamens (?:consistently )?(", cnt, ")(?!\\d| ?whorl)")
        )
        count("flower_fertile_stamens_count", m[1, 2])
        # "stamens in 1 whorl, consistently 6"
        count(
          "flower_fertile_stamens_count",
          str_match(lx, "^consistently (\\d)$")[1, 2]
        )
        w <- str_match(lx, "\\bin (\\d)(?: or (\\d))? whorls?\\b")
        count(
          "flower_androecium_structural_whorls_count",
          if (is.na(w[1, 3])) w[1, 2] else paste0(w[1, 2], "–", w[1, 3])
        )
      }
      if (str_detect(lx, "merged with style column")) {
        add(row(
          "flower_filament_fusion_categorical",
          "adnate",
          raw = "merged with style column to form gynostemium"
        ))
      } else {
        add(cat_rows("flower_filament_fusion_categorical", lx))
      }
    },
    `stamen whorl` = {
      m <- str_match(
        lx,
        paste0("^(upper|lower) whorl (?:with )?(", cnt, ")(?: stamens)?$")
      )
      count(
        "flower_androecium_structural_merism",
        m[1, 3],
        em = paste(m[1, 2], "stamen whorl"),
        notes = "Stamens in this whorl; question 5."
      )
    },
    filaments = size("flower_filament_length", "long"),
    anthers = {
      m <- str_match(lx, "^anthers (\\d)$")
      count(
        "flower_fertile_stamens_count",
        m[1, 2],
        notes = "From the anther number; the key and genus say 6 stamens (question 5)."
      )
      add(dim_rows(c("flower_anther_length", NA), x))
      size("flower_anther_length", "long")
      add(cat_rows("flower_anther_orientation", lx))
      add(cat_rows("flower_anther_dehiscence", lx))
    },
    `style column` = size("flower_style_length", "long", em = "style column"),
    `stigmatic lobes` = size(
      "flower_stigma_length",
      "long",
      em = "stigmatic lobe"
    ),
    fruits = if (!str_detect(lx, "unknown")) {
      if (is_sp || !str_detect(lx, "\\bfruits? .*siliqu")) {
        add(mut(
          cat_rows(
            "fruit_type",
            str_extract(lx, "^(fruits? )?capsul(es?|ate)\\b") |> coalesce("")
          ),
          trait_value_raw = x
        ))
      } else {
        add(cat_rows("fruit_type", lx))
      }
      # "usually loculicidally dehiscing": the word is about the way of opening
      add(mut(
        cat_rows("fruit_dehiscence", str_remove(lx, "usually ")),
        trait_value_raw = x
      ))
      size("fruit_length", "long")
      size("fruit_width", "wide")
      size("fruit_width", "thick", notes = "Printed 'thick'.")
      if (!str_detect(lx, "\\d ?(mm|cm)")) {
        fx <- str_remove(lx, "\\bsub-(?=globose)")
        add(mut(cat_rows("fruit_shape", fx), trait_value_raw = x))
        if (!str_detect(lx, "glabrescent|when young")) {
          add(cat_rows("fruit_surface_hairs", lx))
        }
        add(cat_rows("fruit_surface_texture", lx))
        if (str_detect(lx, "ripening")) {
          add(cat_rows("fruit_colour", lx))
        }
      }
    },
    seeds = if (!str_detect(lx, "unknown|\\(in ")) {
      add(dim_rows(c("seed_length", "seed_width"), x))
      size("seed_length", "long")
      add(cat_rows("dispersal_appendage", lx))
      if (!str_detect(lx, "\\d ?mm")) {
        sx <- str_remove(lx, "-wrinkled")
        side <- str_match(lx, "^(upper|lower) surface\\b")[1, 2]
        em <- if (is.na(side)) NA_character_ else paste(side, "surface")
        if (!str_detect(lx, "ridged")) {
          add(cat_rows("seed_shape", sx))
        }
        add(cat_rows(
          "seed_surface_texture",
          str_replace(lx, "-wrinkled", ", wrinkled"),
          em
        ))
      }
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

# Why the clauses of an organ have no trait, for the notes of unmapped rows.
no_trait <- c(
  "utricle" = "chamber at the base of the perianth; candidate trait",
  "limb" = "perianth limb lobe; no trait",
  "cup" = "cup at the base of the perianth; candidate trait",
  "stipe" = "stalk between ovary and utricle; candidate trait",
  "pedicel" = "pedicel and ovary measured together; no trait",
  "reduced leaves" = "bract-like leaves at the stem base; no trait",
  "nodes" = "candidate trait"
)

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text)
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    score_chunk(as.list(cl[i, ]), p$block, p$rank)
  })
  cl <- flora_chunk_pages(cl, text, p)
  scored <- lengths(cl$rows) > 0
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows) |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      # not for a family or genus list of inflorescence kinds and positions
      cq = if (p$rank == "species" || first(trait) != "inflorescence_type") {
        flora_usually(cq, value_type == "mode")
      } else {
        cq
      }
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
        case_when(
          organ %in% c("base", "margin", "apex") ~ paste("leaf", organ),
          TRUE ~ organ
        ),
        # "reduced to bract-like structures" is not red
        if_else(
          str_detect(text, "reduced to bract-like"),
          "description",
          flora_character_of(text)
        ),
        case_when(
          str_detect(text, "drying|dried") ~
            "colour or surface on drying (herbarium)",
          p$block == "Thottea parviflora" &
            sent_organ %in% c("fruits", "seeds") ~
            "described from a Thai specimen (Note, p. 30)",
          p$block == "Thottea kamarudiniana" & text == "dark purple-red" ~
            "colour of the veins",
          p$block %in%
            odd_lobes &
            organ == "perianth lobes" &
            str_detect(text, "×") ~
            "size contradicts the description (question 6)",
          organ == "leaves" &
            word(p$block, 1) == "Aristolochia" &
            p$rank == "species" &
            str_detect(text, "glabr|puberul") ~
            "side not clear or the upper side only (question 4)",
          organ == "venation" & str_detect(text, "pairs?") ~
            "vein pairs; candidate trait",
          organ == "stigmatic lobes" & str_detect(text, "\\d$") ~
            "stigma lobe number; candidate trait",
          organ == "peduncle" & str_detect(text, "thick") ~
            "peduncle thickness; candidate trait",
          organ == "stem" & str_detect(text, "thick") ~
            "stem thickness of a climber, position not stated (question 3)",
          TRUE ~ coalesce(unname(no_trait[organ]), "")
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped, unmapped) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions and later sections -----------------------------------------------

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes))
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 25)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct() |>
  mutate(
    # "sometimes climbing 20 m high to top of trees": the highest seen
    value_type = if_else(
      trait %in% "plant_height_climbing_plant" & value_type == "mean",
      "maximum",
      value_type
    ),
    # Note p. 14: the seeds are described after Hou (1984)
    source_id = if_else(
      block == "Aristolochia jackii" & str_starts(coalesce(trait, ""), "seed_"),
      "Hou_1984",
      NA_character_
    ),
    notes = case_when(
      is.na(trait) ~ notes,
      !is.na(source_id) ~ str_squish(paste(
        coalesce(notes, ""),
        "Adapted from Hou (1984) (Note, p. 14)."
      )),
      TRUE ~ notes
    )
  )
# where the flower was described from (Notes; question 7)
flower_notes <- c(
  "Aristolochia curtisii" = "Flower described from Gamble's drawing (Note, p. 12).",
  "Aristolochia jackii" = "Flower partly adapted from Ridley (1924) (Note, p. 14).",
  "Thottea anthonysamyi" = "Largest flower seen 'might not be fully developed' (Note, p. 21).",
  "Thottea kamarudiniana" = "Flowers known only from photographs (Note, p. 26)."
)
own <- own |>
  mutate(
    notes = if_else(
      block %in%
        names(flower_notes) &
        str_starts(coalesce(trait, ""), "flower_") &
        !str_starts(coalesce(trait, ""), "flower_bract"),
      str_squish(paste(coalesce(notes, ""), flower_notes[block])),
      notes
    )
  )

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
# a capsule not assigned to a species (p. 46)
undetermined <- paras |>
  filter(rank == "undetermined") |>
  transmute(
    block = "Thottea",
    rank = "genus",
    trait = NA_character_,
    trait_value_raw = text,
    notes = flora_unmapped_note(
      "section",
      "text",
      "undetermined specimen, not assigned to a species"
    ),
    source_section = "Undetermined Specimen",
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
copied <- flora_copy_down(
  higher_rows = own |>
    filter(rank %in% c("family", "genus")) |>
    select(-source_id),
  own_rows = own,
  members = members
)
# "Capsule and seed unknown" blocks the values of that organ
no_fruit <- c(
  "Aristolochia vallisicola",
  "Thottea longipedunculata",
  "Thottea papilionis",
  "Thottea piscodora",
  "Thottea ruthiae"
)
stopifnot(setequal(
  no_fruit,
  desc_paras$block[str_detect(
    desc_paras$text,
    "(Capsule|Fruit) and seed unknown"
  )]
))
copied <- copied |>
  filter(
    !(block %in% no_fruit & str_starts(trait, "fruit_|seed_|dispers")),
    # the genus has "in axils of foliage leaves and/or on bare stem"; this
    # species has "on bare stem"
    !(block == "Aristolochia vallisicola" & trait == "inflorescence_type")
  )

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  later_unmapped |> mutate(rank_scored_from = NA_character_),
  undetermined |> mutate(rank_scored_from = NA_character_)
) |>
  select(-rank) |>
  left_join(paras |> distinct(block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # an FPM species description describes the taxon in Peninsular Malaysia;
    # copied values and values from another work have no region
    population_region = if_else(
      taxon_rank == "species" &
        is.na(rank_scored_from) &
        !is.na(trait) &
        is.na(source_id),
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
  bind_rows(manual) |>
  flora_copy_genus_facts(setdiff(taxa$block, no_fruit)) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("family", "genus", "species")),
    taxon_name,
    pdf_page
  ) |>
  flora_finalise(traits) |>
  # The shared dictionary has no grey for flower_colour_detailed: "red and light
  # grey" (A. minutiflora, p. 14)
  mutate(
    grey = trait %in%
      "flower_colour_detailed" &
      str_detect(trait_value_raw, "light grey"),
    trait_value = if_else(grey, "red light_grey", trait_value),
    trait_value_clean = if_else(grey, "red grey", trait_value_clean),
    grey = NULL
  )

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
flag_text <- c(
  "Aristolochia jackii" = "Seeds adapted from Hou (1984); flower partly from Ridley (1924).",
  "Aristolochia curtisii" = "Flower described from a drawing.",
  "Aristolochia vallisicola" = "Fruit and seed unknown: no fruit or seed values copied.",
  "Thottea anthonysamyi" = "Flower possibly not fully developed (question 7).",
  "Thottea kamarudiniana" = "Seed unknown; flowers known only from photographs (question 7).",
  "Thottea longipedunculata" = "Capsule and seed unknown: no fruit or seed values copied.",
  "Thottea papilionis" = "Capsule and seed unknown: no fruit or seed values copied. Described from a transplanted population.",
  "Thottea parviflora" = "Capsule and seeds described from a Thai specimen: unmapped.",
  "Thottea piscodora" = "Capsule and seed unknown: no fruit or seed values copied.",
  "Thottea ruthiae" = "Capsule and seed unknown: no fruit or seed values copied."
)
cultivated <- paste(
  "Aristolochia",
  c("gigantea", "grandiflora", "littoralis", "odoratissima", "ringens")
)
flags <- bind_rows(
  desc_paras |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = "accepted",
      flag = coalesce(unname(flag_text[block]), "")
    ),
  tibble(
    taxon_name = cultivated,
    taxon_rank = "species",
    status = "mentioned",
    flag = "Cultivated ornamental named in the genus Uses (p. 8) without a description: not scored."
  ),
  tibble(
    taxon_name = "Littke WL 698",
    taxon_rank = "specimen",
    status = "undetermined",
    flag = "Undetermined Thottea specimen (p. 46): one unmapped row under the genus."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
