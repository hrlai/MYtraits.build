# Middleton_2011: extract traits from the Flora of Peninsular Malaysia
# treatment of Apocynaceae subfam. Apocynoideae (D.J. Middleton 2011, Series
# II, vol. 2: 114--206). Input is the PDF text layer (born-digital), segmented
# in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Middleton_2011/raw/trait_data.csv      mapped and unmapped records
#   data/Middleton_2011/raw/unmapped_terms.csv  summary of unmapped records
#   data/Middleton_2011/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Middleton_2004 (same author, Tree Flora of Sabah and
# Sarawak): each description is split into sentences (one organ each), ";"
# pieces and "," chunks. A chunk takes the organ it starts with, else the organ
# of its piece or sentence. Scorers run per organ; every chunk that scores
# nothing stays as an unmapped row. Later sections are kept one sentence per
# row. Keys and figure captions are not read. Names are as printed.
#
# Specifics of this treatment (question numbers are those of metadata.yml):
# - The family-rank block is the subfamily, as in Hou_2000.
# - Most species are climbers: heights go to plant_height_climbing_plant, stem
#   diameters stay unmapped.
# - Hairs of twigs, leaves, fruits and seeds are read from all hair clauses of
#   the organ together (hair_states()), as the text lists alternatives.
# - Seed sizes printed for the "seed grain" leave out the beak and coma; fruit
#   sizes are those of one follicle (questions 3 and 4).
# - Beak and coma sizes, latex, domatia, the disc, corona, style head, stamen
#   insertion, corolla lobe overlap and leaf vein pairs have no trait and stay
#   unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/Middleton_2011/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Middleton_2011/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  plant_climbing_mechanism = c("\\btwining\\b" = "twining"),
  leaf_apex_shape = c("\\bblunt acuminate\\b" = "acuminate"),
  inflorescence_type = c("\\bumbelliform\\b" = ""),
  flower_petal_shape = c(
    "\\b(ovate|elliptic|oblong)-linear\\b" = "ovate linear",
    "\\bfalcate-obovate\\b" = "falcate obovate",
    "\\bobdeltoid\\b" = "",
    "\\bobovate\\b" = "obovate",
    "\\bovate\\b" = "ovate",
    "\\belliptic\\b" = "elliptical",
    "\\boblong\\b" = "oblong",
    "\\btriangular\\b" = "triangular",
    "\\bfalcate\\b" = "falcate",
    "\\blanceolate\\b" = "lanceolate",
    "\\blinear\\b" = "linear"
  ),
  flower_ovary_position = c(
    "\\b(slightly|somewhat) semi-inferior\\b" = "",
    "\\bsemi-inferior\\b" = "half_inferior"
  ),
  fruit_shape = c(
    "\\b(slightly|rather) flattened\\b" = "",
    "\\bflattened\\b" = "flattened",
    "\\btorulose\\b" = "constricted",
    "\\blinear\\b" = "linear",
    "\\bsomewhat spiral\\b" = "",
    "\\b(spiral|strongly curled)\\b" = "coiled"
  ),
  fruit_surface_texture = c(
    "\\blenticellate or not\\b" = "",
    "\\bnot lenticellate\\b" = ""
  ),
  seed_shape = c("\\bnarrowly ellipsoid\\b" = "ellipsoid"),
  dispersal_appendage = c("\\bcoma\\b" = "hairs")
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
    str_replace_all("\u2212", "–") |>
    str_replace_all("\\(\\s?–\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?–\\s?\\)\\s?", "–)") |>
    # "70°–90°"
    str_replace_all("(?<=\\d)°(?=–\\d)", "") |>
    str_replace_all(
      "\\b(or|to|and), ((?:(?:more|very) )?rarely|sometimes|often), ",
      "\\1 \\2 "
    ) |>
    # "Leaves: petiole ..." heads the pieces of the leaf sentence
    str_replace_all("\\b(Leaves|Flowers|bud club-shaped): ", "\\1; ") |>
    # the hairs of one surface, printed as two chunks (Wrightia dubia)
    str_replace_all("beneath, only on midrib", "beneath only on midrib") |>
    str_replace_all("Liana c\\.", "Liana, c.") |>
    # "disc 5-crenate; 0.2 mm long": the size is that of the disc
    str_replace_all("(disc [0-9a-z-]+); (?=\\d|surrounding)", "\\1, ") |>
    str_replace_all("ellipsoid, flattened", "ellipsoid-flattened") |>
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
# "c. 1.8 mm wide" -> "c. 1.8 mm"
grab_size <- \(x, keyword) {
  str_remove(flora_grab(x, keyword, rng), "(?<=mm|cm|m) .*$")
}
dry_re <- "\\bdr(y|ying|ied)\\b"
hair_re <- paste0(flora_hair_re, "|puberul|hispid|glabr")

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                              ,
  "bark"           , "^bark\\b"                       ,
  "twigs"          , "^(stems|branch(let)?(es|s))\\b" ,
  "leaves"         , "^leaves\\b"                     ,
  "inflorescences" , "^inflorescences?\\b"            ,
  "flowers"        , "^flowers?\\b"                   ,
  "fruits"         , "^fruits?\\b"                    ,
  "seeds"          , "^(intact )?seeds?\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                                                                     , ~within          ,
  "bark"                 , "^(outer )?bark\\b"                                                                     , "habit"          ,
  "inner bark"           , "^inner bark\\b"                                                                        , "habit"          ,
  "wood"                 , "^(soft|sap)?wood\\b"                                                                   , "habit"          ,
  "buttresses"           , "^((with|sometimes|short) )*buttresses\\b"                                              , "habit"          ,
  "trunk"                , "^(trunk|stems?)\\b"                                                                    , "habit"          ,
  "inner bark"           , "^inner bark\\b"                                                                        , "bark"           ,
  "wood"                 , "^(soft|sap)?wood\\b"                                                                   , "bark"           ,
  "leaves"               , "^laminas?\\b"                                                                          , "leaves"         ,
  "young leaves"         , "^(young|first) leaves\\b"                                                              , "leaves"         ,
  "base"                 , "^base\\b"                                                                              , "leaves"         ,
  "margin"               , "^margins?\\b"                                                                          , "leaves"         ,
  "apex"                 , "^apex\\b"                                                                              , "leaves"         ,
  "midrib"               , "^midrib\\b"                                                                            , "leaves"         ,
  "intercostal venation" , "^intercostal\\b"                                                                       , "leaves"         ,
  "lateral veins"        , "^lateral veins\\b|^\\d[\\d–]* pairs of veins\\b"                                       , "leaves"         ,
  "domatia"              , "^(with(out)? or without |with(out)? )?domatia\\b"                                      , "leaves"         ,
  "petiole"              , "^petioles?\\b"                                                                         , "leaves"         ,
  "peduncle"             , "^peduncles?\\b"                                                                        , "inflorescences" ,
  "inflorescence axis"   , "^ax[ie]s\\b"                                                                           , "inflorescences" ,
  "bracteoles"           , "^(with )?bracteoles\\b"                                                                , "inflorescences" ,
  "bracts"               , "^bracts?\\b"                                                                           , "inflorescences" ,
  "pedicels"             , "^pedicels?\\b"                                                                         , "inflorescences" ,
  "sepal glands"         , "^(with |often with )?(a (continuous )?row of )?glands\\b|^continuous row of glands\\b" , "flowers"        ,
  "sepals"               , "^sepal(s| lobes)\\b"                                                                   , "flowers"        ,
  "calyx"                , "^(entire )?calyx\\b"                                                                   , "flowers"        ,
  "bud"                  , "^((mature|corolla|whole) )?buds?\\b|^in bud\\b|^head\\b"                               , "flowers"        ,
  "tube part"            , "^(lower|upper) part\\b|^no obvious upper tube"                                         , "flowers"        ,
  "lobe tail"            , "^with long narrow tails\\b"                                                            , "flowers"        ,
  "corona"               , "^((ante|alterni)petalous|alternating)\\b|^corona\\b"                                   , "flowers"        ,
  "tube"                 , "^(corolla )?tube\\b"                                                                   , "flowers"        ,
  "lobes"                , "^(corolla )?lobes\\b"                                                                  , "flowers"        ,
  "corolla"              , "^((mature|open) )?corolla\\b|^mature flower\\b"                                        , "flowers"        ,
  "filaments"            , "^(stamens with )?filaments?\\b"                                                        , "flowers"        ,
  "stamens"              , "^stamens\\b"                                                                           , "flowers"        ,
  "anther base"          , "^(sagittate base|tails)\\b"                                                            , "flowers"        ,
  "anthers"              , "^anthers?\\b"                                                                          , "flowers"        ,
  "disc"                 , "^disc\\b"                                                                              , "flowers"        ,
  "gynoecium"            , "^gynoecium\\b"                                                                         , "flowers"        ,
  "ovary"                , "^ovar(y|ies)\\b"                                                                       , "flowers"        ,
  "ovules"               , "^ovules\\b"                                                                            , "flowers"        ,
  "style head"           , "^style (and style )?head\\b"                                                           , "flowers"        ,
  "style"                , "^style\\b"                                                                             , "flowers"        ,
  "beak"                 , "^((plus|with) a )?beak\\b|^bearing a coma\\b"                                          , "seeds"          ,
  "coma"                 , "^coma\\b"                                                                              , "seeds"
)
# these chunks do not carry over to the next one
no_carry <- c("tube part", "anther base", "young leaves", "sepal glands")

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- flora_match_organ(s, sent_organs)
    if (is.na(s_org) && si == 1) {
      s_org <- "habit"
    }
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
          prev <- cur
          cur <- c_org
        } else if (cur %in% no_carry && ci > 1) {
          cur <- if (prev %in% no_carry) p_org else prev
        }
        if (
          is.na(c_org) &&
            s_org == "leaves" &&
            cur %in% c("base", "apex", "margin") &&
            str_detect(ch, paste0(hair_re, "|punctate|shiny|coriaceous"))
        ) {
          # back to the whole blade after its base
          cur <- "leaves"
        }
        if (s_org == "leaves" && str_detect(ch, "\\bglaucous\\b")) {
          # "intercostal veins obscure, ..., glaucous beneath"
          cur <- "leaves"
        }
        organs[ci] <- cur
      }
      owner <- case_when(
        p_org == "calyx" ~ "calyx",
        p_org == "corona" & cumall(organs != "corolla") ~ "corona",
        TRUE ~ "corolla"
      )
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = s_org,
        organ = case_when(
          organs %in% c("tube", "lobes") & owner == "corona" ~ "corona",
          organs %in% c("tube", "lobes") ~ paste(owner, organs),
          TRUE ~ organs
        ),
        piece_text = pieces[pi],
        text = chunks
      )
    })
  })
}

# ---- hairs --------------------------------------------------------------------

# State of an organ from all its hair chunks: a tibble of `state` (hairy or
# glabrous) and `cq`, or NULL when the text gives alternatives without a
# commonness word ("glabrous or puberulent"), a change with age or hairs in
# vein axils only.
no_hair_state_re <- paste0(
  "becoming|turning|glabrescent|glabrate|when young|\\byoung\\b|",
  "\\baxils?\\b|axes|domatia|patches"
)
hair_states <- function(chunks) {
  chunks <- str_to_lower(chunks) |>
    str_remove(",? becoming less densely so with age")
  chunks <- chunks[str_detect(chunks, hair_re)]
  if (!length(chunks) || any(str_detect(chunks, no_hair_state_re))) {
    return(NULL)
  }
  d <- map_dfr(chunks, \(ch) {
    alt <- str_split_1(ch, "\\b(?=(?:or|to|but|and)\\b)")
    tibble(
      state = case_when(
        str_detect(alt, "almost glabrous") ~ "almost",
        str_detect(alt, "glabrous") ~ "glabrous",
        str_detect(alt, hair_re) ~ "hairy"
      ),
      # a commonness word holds to the end of its chunk
      cq = str_match(alt, flora_qual_re)[, 2]
    ) |>
      fill(cq)
  }) |>
    filter(!is.na(state)) |>
    distinct()
  main <- unique(d$state[is.na(d$cq)])
  if (length(main) > 1 || any(main == "almost")) {
    return(NULL)
  }
  if (length(main)) {
    rare <- d |> filter(!is.na(cq), state != main)
    d <- bind_rows(
      tibble(state = main, cq = if (nrow(rare)) "usually" else NA_character_),
      rare
    )
  }
  filter(d, state != "almost")
}

# One surface is always hairy, whatever the other: "sparsely pubescent ...,
# more rarely glabrous or densely pubescent all over above, sparsely to densely
# pubescent beneath". The two sides cannot be told from alternatives by rule.
leaf_hairy <- c(
  "Chonemorpha fragrans",
  "Chonemorpha verrucosa",
  "Urceola elastica"
)
hair_traits <- tribble(
  ~sent_organ , ~trait                    , ~organs                                              ,
  "twigs"     , "stem_hairs"              , "twigs"                                              ,
  "leaves"    , "leaf_hairs_adult_leaves" , c("leaves", "lateral veins", "intercostal venation") ,
  "fruits"    , "fruit_surface_hairs"     , "fruits"                                             ,
  "seeds"     , "seed_surface_hairs"      , "seeds"
)
# Fruits of Parsonsia are one follicle, those of Wrightia pubescens two joined
# ones; the others are measured on one of a pair.
fruit_entity <- function(block) {
  if (str_starts(block, "Wrightia pubescens")) {
    "connate follicles"
  } else {
    "follicle"
  }
}
# Adds hair rows to the clause table `cl` of one description: the row goes with
# the first hair chunk of the organ, the others count as scored.
add_hairs <- function(cl, block) {
  cl$used <- FALSE
  for (k in seq_len(nrow(hair_traits))) {
    h <- hair_traits[k, ]
    lx <- str_to_lower(cl$text)
    i <- which(
      cl$sent_organ == h$sent_organ &
        cl$organ %in% h$organs[[1]] &
        str_detect(lx, hair_re) &
        # the coma has its own trait
        !str_detect(lx, "\\bhairs of coma\\b") &
        # "lateral veins 8–19 pairs, glabrous": the veins, not the blade
        !(cl$organ %in%
          c("lateral veins", "intercostal venation") &
          !str_detect(lx, "above|beneath|surface|midrib"))
    )
    if (!length(i)) {
      next
    }
    s <- hair_states(cl$text[i])
    if (h$sent_organ == "leaves") {
      if (block %in% leaf_hairy) {
        s <- tibble(state = "hairy", cq = NA_character_)
      } else if (block == "Wrightia pubescens subsp. lanitii") {
        s <- tibble(state = "hairy", cq = "usually")
      }
    }
    if (is.null(s)) {
      next
    }
    raw <- paste(cl$text[i], collapse = ", ")
    rows <- pmap_dfr(s, \(state, cq) {
      word <- if (state == "glabrous") {
        "glabrous"
      } else {
        str_extract(str_to_lower(raw), paste0("[a-z]*(", hair_re, ")[a-z]*"))
      }
      flora_row(
        h$trait,
        if (state == "hairy" && str_detect(word, "glabr")) "hairy" else word,
        if (state == "hairy" && h$trait == "seed_surface_hairs") {
          "hairs"
        } else {
          state
        },
        cq = cq,
        em = if (h$sent_organ == "fruits") fruit_entity(block) else NA,
        raw = raw
      )
    })
    cl$rows[[i[1]]] <- bind_rows(cl$rows[[i[1]]], rows)
    cl$used[i] <- TRUE
  }
  cl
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

kind_re <- paste0(
  "\\b(dichasial )?cymes?\\b|\\bcymose\\b|\\b(umbelliform )?panicles?\\b|",
  "\\bpaniculate\\b"
)
# "mostly axillary delicate cymes", "and rarely terminal cymes": the commonness
# word is about the position, not the kind.
infl_rows <- function(x) {
  # "seemingly axillary", "appearing as an axillary cyme": not the position
  y <- str_remove_all(
    x,
    paste0(
      "\\b((or|although) )?((often|rarely) )?(seemingly|appearing)",
      "( as an?)? axillary\\b"
    )
  )
  out <- if (
    str_detect(y, paste0(flora_qual_re, " (axillary|terminal)\\b")) &&
      str_detect(y, kind_re)
  ) {
    bind_rows(
      cat_rows("inflorescence_type", str_remove_all(y, kind_re)),
      cat_rows("inflorescence_type", str_extract(y, kind_re))
    )
  } else {
    cat_rows("inflorescence_type", y)
  }
  if (!is.null(out) && nrow(out)) mutate(out, trait_value_raw = x)
}

tree_genera <- c("Holarrhena", "Kibatalia", "Spirolobium", "Wrightia")

score_chunk <- function(cl, block, rank) {
  x <- cl$text
  lx <- str_to_lower(x)
  core <- str_remove(
    lx,
    paste0(
      "^(leaves|laminas?|branch(let)?(es|s)|flowers|((mature|open) )?corolla|",
      "mature flower|fruits?|seeds?( grains?)?) "
    )
  )
  dried <- str_detect(lx, dry_re)
  acc <- flora_collector()
  add <- acc$add
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    g <- grab_size(x, keyword)
    if (!is.na(g)) {
      add(num_rows(trait, g, em = em, notes = notes, cq_text = x))
    }
  }
  switch(
    cl$organ,
    habit = ,
    trunk = ,
    buttresses = {
      climbs <- word(block, 1) %notin% tree_genera
      if (
        cl$piece == 1 &&
          cl$chunk <= 2 &&
          !str_detect(lx, "when young|before beginning")
      ) {
        add(cat_rows("plant_growth_form", str_extract(lx, "^[^0-9]*")))
        add(cat_rows("plant_climbing_mechanism", lx))
      }
      if (cl$organ == "habit") {
        # "Shrub or tree to 15 m": no "tall"
        g <- str_extract(x, paste0(rng, "\\s?m\\b"))
        if (!is.na(g)) {
          add(num_rows(
            if (climbs) "plant_height_climbing_plant" else "plant_height",
            g,
            cq_text = x
          ))
        }
      }
      if (!climbs) {
        size(
          "plant_diameter_breast_height",
          "diameter",
          notes = "Trunk diameter scored as plant_diameter_breast_height."
        )
      }
      if (!str_detect(lx, "absent")) {
        add(cat_rows("stem_base_form", lx))
      }
      add(cat_rows("leaf_phenology", lx))
    },
    bark = {
      bx <- str_remove(core, "^(outer )?bark ")
      add(mut(cat_rows("bark_colour", bx), trait_value_raw = x))
      add(mut(cat_rows("bark_texture", bx), trait_value_raw = x))
    },
    twigs = add(cat_rows("stem_shape", lx, em = "twigs")),
    leaves = if (!dried) {
      add(cat_rows("leaf_phyllotaxis", lx))
      if (core == "petiolate") {
        add(row("leaf_petiole_presence", core, "petiole_present", raw = x))
      }
      if (!str_detect(core, "surface|vein|gland|\\d")) {
        add(cat_rows("leaf_constitution", core))
        add(cat_rows("leaf_shape", core))
      }
      if (core == "entire") {
        add(row("leaf_margin", core, raw = x))
      }
      add(cat_rows("leaf_surface_reflectivity", core))
      add(cat_rows("leaf_glaucousness", core))
      add(dim_rows(c("leaf_length", "leaf_width"), x))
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
    apex = add(cat_rows("leaf_apex_shape", str_remove(lx, " with a .*$"))),
    `lateral veins` = {
      m <- str_match(lx, paste0("(", rng, ")°"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "leaf_secondary_vein_angle",
          x,
          m[1, 2],
          unit = "deg",
          notes = "Angle of the lateral veins with the midrib."
        ))
      }
      if (str_detect(lx, "perpendicular to (the )?midrib")) {
        add(row(
          "leaf_secondary_vein_angle_categorical",
          "almost perpendicular",
          "perpendicular",
          raw = x,
          notes = "Middleton_2004 question 6."
        ))
      }
      if (str_detect(lx, "\\bintramarginal vein")) {
        absent <- str_detect(lx, "\\bnot forming")
        add(row(
          "leaf_intramarginal_vein",
          paste0(if (absent) "not forming an ", "intramarginal vein"),
          paste0("intramarginal_vein_", if (absent) "absent" else "present"),
          raw = x
        ))
      }
    },
    petiole = {
      if (str_detect(lx, paste0("^petioles? ", rng, " mm$"))) {
        add(num_rows(
          "petiole_length",
          str_remove(x, "^petioles? "),
          notes = "Dimension not printed; read as the length (question 5)."
        ))
      } else if (block != "Urceola rosea") {
        # Urceola rosea "0.8–2.2 mm long" is probably cm (question 1)
        size("petiole_length", "long")
      }
    },
    inflorescences = {
      add(infl_rows(lx))
      size("inflorescence_length", "long")
      # "flowers solitary or in a 2–3 flowered cyme" is not a plain count
      m <- str_match(lx, paste0("(?<![\\d–(])(", cnt, ")[- ]flowered\\b"))
      if (!is.na(m[1, 1]) && !str_detect(lx, "solitary")) {
        add(count_rows(
          "flowers_per_inflorescence",
          x,
          m[1, 2],
          unit = "{count}/{count}"
        ))
      }
    },
    `inflorescence axis` = size(
      "inflorescence_length",
      "long",
      em = "inflorescence axis"
    ),
    peduncle = size("inflorescence_peduncle_length", "long"),
    pedicels = size("pedicel_length", "long"),
    bracts = {
      add(dim_rows(c("flower_bract_length", "flower_bract_width"), x))
      size("flower_bract_length", "long")
    },
    flowers = {
      add(cat_rows("flower_perianth_symmetry", core))
      add(cat_rows("flower_shape", core))
      add(cat_rows("flower_scent_production", core))
      add(cat_rows("flower_orientation", core))
      if (str_detect(core, "^5-merous\\b")) {
        add(count_rows("flower_perianth_merism", x, "5"))
      }
    },
    sepals = {
      add(dim_rows(c("flower_sepal_length", "flower_sepal_width"), x))
      size("flower_sepal_length", "long")
      size("flower_sepal_width", "wide")
      if (str_detect(lx, "^(sepals (5, )?|sepal lobes )?free$")) {
        add(row("flower_sepal_fusion", "free", raw = x))
      }
      if (str_detect(lx, "^connate at the very base$")) {
        add(row(
          "flower_sepal_fusion",
          "connate",
          raw = x,
          notes = "Joined at the base only; Middleton_2004 question 5."
        ))
      }
    },
    calyx = if (str_detect(lx, "^calyx of a tube at the base")) {
      add(row("flower_sepal_fusion", "tube", "connate", raw = x))
    },
    `calyx lobes` = add(dim_rows(
      c("flower_sepal_length", "flower_sepal_width"),
      x,
      em = "calyx lobe"
    )),
    corolla = if (lx == "corolla in a tube with free lobes") {
      add(row("flower_petal_fusion", "in a tube", "connate", raw = x))
    } else if (!str_detect(lx, "\\bbud\\b")) {
      if (!str_detect(lx, "\\d")) {
        add(mut(
          cat_rows("flower_shape", str_remove(core, " with .*$")),
          trait_value_raw = x
        ))
        add(cat_rows("flower_scent_production", core))
      }
      if (!str_detect(lx, paste0("\\d|\\bbase\\b|", hair_re, "|\\btube\\b"))) {
        add(mut(
          cat_rows(
            "flower_colour",
            core |>
              # colours of the parts of a white or yellow corolla
              str_remove(" with maroon or purplish parts$") |>
              str_remove_all(" with .*?(?= or |$)")
          ),
          trait_value_raw = x
        ))
      }
    },
    `corolla tube` = {
      size("flower_tube_length", "long", em = "corolla tube")
      if (lx == "white or greenish-white") {
        # "corolla tube narrow, white or greenish-white" (Holarrhena), the only
        # colour given for the genus
        add(cat_rows("flower_colour", lx, em = "corolla tube"))
      }
    },
    `corolla lobes` = {
      add(dim_rows(
        c("flower_corolla_lobe_length", "flower_petal_width"),
        x,
        em = "corolla lobe"
      ))
      size("flower_corolla_lobe_length", "long", em = "corolla lobe")
      size("flower_petal_width", "wide", em = "corolla lobe")
      # "2.3–4.2 times as long as wide" is not a width, nor "apex" a lobe shape
      if (!str_detect(lx, "\\bapex\\b|tube")) {
        add(cat_rows("flower_petal_shape", lx, em = "corolla lobe"))
      }
      if (str_detect(lx, "funnel|infundibul|salverform")) {
        add(cat_rows("flower_shape", lx))
      }
      if (str_detect(lx, "^lobes reddish")) {
        add(cat_rows("flower_colour", lx, em = "corolla lobe"))
      }
    },
    filaments = size("flower_filament_length", "long"),
    anthers = {
      # the acumen is part of the anther
      x <- str_remove(x, " of which .*$")
      add(dim_rows(c("flower_anther_length", NA), x))
      if (str_detect(lx, "^(anthers|\\d)")) {
        size("flower_anther_length", "long")
      }
    },
    gynoecium = {
      if (str_detect(lx, "\\b2-carpellate|\\b(2|two) [a-z -]*carpels\\b")) {
        add(count_rows("flower_structural_carpels_count", x, "2"))
      }
      if (lx == "superior") {
        add(cat_rows("flower_ovary_position", lx))
      }
      if (str_detect(lx, "semi-inferior")) {
        add(cat_rows(
          "flower_ovary_position",
          str_extract(lx, ".*semi-inferior")
        ))
      }
    },
    ovary = {
      if (str_detect(lx, "semi-inferior")) {
        add(cat_rows(
          "flower_ovary_position",
          str_extract(lx, ".*semi-inferior")
        ))
      }
      if (str_detect(lx, paste0("^ovaries ", rng, " mm$"))) {
        add(num_rows(
          "flower_ovary_length",
          str_remove(x, "^ovaries "),
          notes = "Dimension not printed; read as the length (question 5)."
        ))
      }
      if (str_detect(lx, "\\b2 separate carpels\\b")) {
        add(count_rows("flower_structural_carpels_count", x, "2"))
      }
      size("flower_ovary_length", "(long|high)")
    },
    style = {
      add(cat_rows("flower_style_shape", lx))
      size("flower_style_length", "long")
    },
    fruits = {
      em <- fruit_entity(block)
      add(cat_rows("fruit_type", lx))
      size("fruit_length", "long", em = em)
      size("fruit_width", "wide", em = em)
      size("fruit_width", "diameter", em, "Diameter scored as fruit_width.")
      add(cat_rows("fruit_dehiscence", core))
      if (!str_detect(core, "\\d")) {
        add(cat_rows("fruit_shape", core, em))
        add(cat_rows("fruit_surface_texture", core, em))
      }
    },
    seeds = {
      em <- if (str_detect(cl$piece_text, "(?i)^seed grain")) {
        "seed grain"
      } else {
        NA_character_
      }
      add(cat_rows("dispersal_appendage", lx))
      # the beak and the coma have their own sizes
      x <- str_remove(x, " (with|of which) .*$")
      add(dim_rows(c("seed_length", "seed_width"), x, em))
      size("seed_length", "long", em = em)
      size("seed_width", "wide", em = em)
      size("seed_width", "diameter", em, "Diameter scored as seed_width.")
      if (!str_detect(lx, "\\d|coma")) {
        add(cat_rows("seed_shape", core))
      }
    },
    beak = ,
    coma = add(mut(
      cat_rows(
        "dispersal_appendage",
        coalesce(str_extract(lx, "\\bcoma\\b"), "-")
      ),
      trait_value_raw = x
    ))
  )
  bind_rows(acc$rows())
}

rare_q <- c(flora_rare_q, "very occasionally")
# "terminal, sometimes also axillary", "cymes, sometimes forming a panicle": an
# added state, not an alternative, so the first gets no `usually`
added_re <- "\\balso\\b|\\bforming\\b|^and (more )?(rarely|sometimes)"

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text)
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    score_chunk(as.list(cl[i, ]), p$block, p$rank)
  })
  cl <- add_hairs(cl, p$block)
  cl <- flora_chunk_pages(cl, text, p)
  scored <- map_int(cl$rows, NROW) > 0
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows) |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      cq = flora_usually(
        cq,
        value_type == "mode" &
          !any(str_detect(trait_value_raw, added_re) & !is.na(cq))
      )
    ) |>
    ungroup() |>
    select(-sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !used, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        case_when(
          organ %in% c("base", "margin", "apex", "midrib") ~
            paste("leaf", organ),
          TRUE ~ organ
        ),
        case_when(
          str_detect(text, "times as (long|high)") ~ "proportion",
          str_detect(text, "overlapping|valvate|twisted") ~ "aestivation",
          str_detect(text, "inserted|included|exserted") ~ "insertion",
          TRUE ~ flora_character_of(text)
        ),
        case_when(
          str_detect(str_to_lower(text), dry_re) ~
            "state of the dried specimen",
          organ == "coma" & str_detect(text, "\\d") ~
            "coma length; candidate trait",
          organ == "beak" ~ "seed beak; candidate trait",
          organ == "bud" ~ "corolla in bud, not the open flower",
          organ == "disc" ~ "floral disc; candidate trait",
          organ == "corona" ~ "corona; candidate trait",
          organ == "domatia" ~ "candidate trait",
          organ == "corolla tube" & str_detect(text, "mm wide") ~
            "corolla tube width; candidate trait",
          organ == "style head" & str_detect(text, "\\d") ~
            "style head alone or with the style; candidate trait",
          str_detect(text, "\\blatex\\b") ~ "latex; candidate trait",
          organ == "lateral veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          str_detect(text, "stamens inserted") ~
            "stamen insertion; candidate trait",
          str_detect(text, "semi-inferior") ~
            "ovary position; degree not given (question 6)",
          organ == "habit" & str_detect(text, "diameter") ~
            "diameter of a climbing stem",
          p$block == "Urceola rosea" &
            organ == "petiole" &
            str_detect(text, "\\d") ~ "unit in doubt (question 1)",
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
      source_section = "Description",
      # as printed (undo prep())
      trait_value_raw = str_replace_all(
        trait_value_raw,
        "ellipsoid-flattened",
        "ellipsoid, flattened"
      )
    )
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
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 73)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct() |>
  # the woody climber of the note (raw/manual_rows.csv) is the specific form
  filter(!(block == "Vallariopsis lancifolia" & trait %in% "plant_growth_form"))

later_unmapped <- paras |>
  filter(section %notin% c("Description", "Nomenclature", "Unlabelled note")) |>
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

infra <- c("species", "subspecies")
taxa <- desc_paras |>
  filter(rank %in% infra) |>
  distinct(block, rank)
members <- taxa |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2),
    rank
  )
# Organs the text calls unknown or not seen take no copied values. The one
# species without a coma (Eucorymbia alba) does not take the coma.
fruit_re <- "^(fruit|seed|dispersal)"
seed_re <- "^(seed|dispersal)"
not_copied <- tribble(
  ~block                     , ~re                       ,
  "Aganosma wallichii"       , fruit_re                  ,
  "Anodendron axillare"      , fruit_re                  ,
  "Anodendron gracile"       , fruit_re                  ,
  "Urceola malayana"         , fruit_re                  ,
  "Urceola malayana"         , "^plant_"                 ,
  "Epigynum auritum"         , "^flower_ovary_position$" ,
  "Epigynum ridleyi"         , seed_re                   ,
  "Parsonsia philippinensis" , seed_re                   ,
  "Strophanthus perakensis"  , seed_re                   ,
  "Eucorymbia alba"          , "^dispersal_appendage$"
)
copied <- flora_copy_down(
  higher_rows = own |>
    filter(rank %in% c("family", "genus")) |>
    # one habit for the whole genus, not alternatives: "climbers or
    # scramblers" are both climbers (undone below)
    mutate(
      trait_value_raw = str_replace(
        trait_value_raw,
        "^(climbers) or (?=(scramblers|trailers)\\b)",
        "\\1 / "
      )
    ),
  own_rows = own,
  members = members
)
blocked <- pmap(not_copied, \(block, re) {
  copied$block == block & str_detect(copied$trait, re)
}) |>
  reduce(`|`)
copied <- copied[!blocked, ] |>
  mutate(
    trait_value_raw = str_replace(
      trait_value_raw,
      "^climbers / ",
      "climbers or "
    )
  )

# Presumed to occur, not yet recorded in Peninsular Malaysia (pp. 126, 150)
not_recorded <- c("Anodendron nervosum", "Holarrhena pubescens")

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-rank) |>
  left_join(paras |> distinct(block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    # the family-rank block is the subfamily Apocynoideae
    taxon_rank = if_else(taxon_rank == "family", "subfamily", taxon_rank),
    rank_scored_from,
    commonness_qualifier = cq,
    # an FPM species description describes the taxon in Peninsular Malaysia;
    # copied values have no region
    population_region = if_else(
      taxon_rank %in%
        infra &
        is.na(rank_scored_from) &
        !is.na(trait) &
        taxon_name %notin% not_recorded,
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
    notes = if_else(
      taxon_name %in%
        not_recorded &
        is.na(rank_scored_from) &
        !is.na(trait),
      str_squish(paste(
        coalesce(notes, ""),
        "Not yet recorded in Peninsular Malaysia (question 2)."
      )),
      notes
    ),
    source_id = NA_character_
  ) |>
  bind_rows(manual) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("subfamily", "genus", "species", "subspecies")),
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
flags <- bind_rows(
  taxa |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = "accepted",
      flag = case_when(
        block %in% not_recorded ~
          "Presumed to occur, not yet recorded in Peninsular Malaysia: scored with a blank region (question 2).",
        block == "Wrightia pubescens subsp. lanitii" ~
          "The only subspecies in the region; the species has no description of its own.",
        TRUE ~ ""
      )
    ),
  tribble(
    ~taxon_name              , ~taxon_rank , ~status              , ~flag                                                                    ,
    "Anodendron lanceolatum" , "species"   , "incompletely known" , "Species incompletely known (p. 130): not scored."                       ,
    "Strophanthus gratus"    , "species"   , "cultivated"         , "West African shrub named under Uses of the genus (p. 181): habit only." ,
    "Kopsia majumdarii"      , "species"   , "excluded"           , "Excluded species (p. 206), = Kayea kunstleri (Guttiferae)."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
