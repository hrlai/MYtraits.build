# Kochummen_1995_2: extract traits from the Tree Flora of Sabah and Sarawak
# Celastraceae treatment (K.M. Kochummen 1995, TFSS vol. 1: 107--154). Input is
# the PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Kochummen_1995_2/raw/trait_data.csv      mapped and unmapped records
#   data/Kochummen_1995_2/raw/unmapped_terms.csv  summary of unmapped records
#   data/Kochummen_1995_2/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Kochummen_1996 (same author and layout): each description
# is split into sentences (one organ each), ";" pieces and "," chunks. A chunk
# takes the organ it starts with, else the organ of its piece or sentence.
# Scorers run per organ; every chunk that scores nothing stays as an unmapped
# row. Later sections are kept one sentence per row; months in Ecology are
# scored. Keys and figure captions are not read. Names are as printed.
#
# Celastraceae specifics:
# - Family and genus descriptions are scored with the species scorers;
#   unqualified single-level values are copied down (flora_copy_down()).
# - Organs printed as unknown ("Fruits unknown") block copy-down of that organ.
# - "semi-inferior" ovaries are scored half_inferior (question 1).
# - Twig cross-section goes to stem_shape (entity_measured = twigs);
#   statements about the youngest twigs only are not scored.
# - Incipient bracts (Microtropis), the floral disc, vein details, gland-dots,
#   papillae and pustules have no trait and stay unmapped.
# - Colours on dried specimens are not scored.
suppressPackageStartupMessages(library(tidyverse))
source("data/Kochummen_1995_2/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Kochummen_1995_2"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary
dict$flower_ovary_position <- c(
  "\\bsemi-inferior\\b" = "half_inferior",
  dict$flower_ovary_position
)
dict$stem_shape <- c(
  dict$stem_shape,
  "\\b(terete|rounded)\\b" = "terete",
  "\\b(angled|rectangular)\\b" = "angular"
)
dict$flower_perianth_symmetry <- c(
  dict$flower_perianth_symmetry,
  "\\bregular\\b" = "actinomorphic_general"
)
# Petal-only wording is petal fusion (maintainer, 2026-12-26, #290); the shared
# dictionary still sends "petals free" to the perianth trait.
dict$flower_petal_fusion <- c(
  "^petals free" = "free",
  "united (at base|half-way|to more than half)" = "connate"
)
dict$flower_petal_shape <- c(
  "\\boblong\\b" = "oblong",
  "\\bobovate\\b" = "obovate",
  "\\bovate\\b" = "ovate",
  "\\belliptic\\b" = "elliptical",
  "\\b(rounded|suborbicular)\\b" = "orbicular",
  "\\b(triangular|deltoid)\\b" = "triangular"
)
dict$flower_style_shape <- c("\\bcylindric(al)?\\b" = "terete")
dict$flower_anther_orientation <- c(
  dict$flower_anther_orientation,
  "\\blateral\\b" = "latrorse"
)
dict$flower_anther_dehiscence <- c(
  dict$flower_anther_dehiscence,
  "transversely dehiscent" = "transverse_slit"
)
dict$fruit_dehiscence <- c(
  dict$fruit_dehiscence,
  "\\bsplitting\\b" = "dehiscent"
)

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    # "2-" at a line end: "2- celled" (not "4- or 5-merous")
    str_replace_all("(?<=\\d)- (?=(celled|lobed|angled|merous)\\b)", "-") |>
    str_replace_all("(?<=\\d)–\\s(?=\\d)", "–") |>
    str_replace_all("\\(\\s?[-–]\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    # a rarer state in brackets is a commonness alternative
    str_replace_all(
      "\\s?\\(((?:very )?rarely|sometimes|occasionally) (\\d-merous|[^()0-9]+)\\)",
      ", \\1 \\2"
    ) |>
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
unit_re <- "(mm|cm|m)\\b"
cnt <- "(?:\\(\\d+–\\)\\s?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"

grab <- \(x, keyword) flora_grab(x, keyword, rng)
grab_dims <- flora_grab_dims
hedged <- \(x) {
  str_detect(x, paste0(flora_hedge_re, "|more-or-less|more or less"))
}
hair_re <- "pubescen|tomentose|hairy|hairs|hirsute|pilose|sericeous|puberul"
dry_re <- "\\bdr(y|ying|ied)\\b"
young_re <- "\\byoung(est)?\\b"

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ             , ~re                                     ,
  "bark"             , "^bark\\b"                              ,
  "sapwood"          , "^sapwood\\b"                           ,
  "incipient bracts" , "^(incipient bracts?|terminal node)\\b" ,
  "twigs"            , "^(young(est)? )?twigs?\\b"             ,
  "stipules"         , "^stipules?\\b"                         ,
  "leaves"           , "^leaves\\b"                            ,
  "infructescences"  , "^infructescences?\\b"                  ,
  "inflorescences"   , "^inflorescences?\\b"                   ,
  "flowers"          , "^flowers?\\b"                          ,
  "fruits"           , "^fruits?\\b"                           ,
  "seeds"            , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                                             , ~within   ,
  "middle bark"          , "^middle bark\\b"                                               , "bark"    ,
  "inner bark"           , "^inner bark\\b"                                                , "bark"    ,
  "surface"              , "^(upper|lower|under) surfaces?\\b"                             , "leaves"  ,
  "stipules"             , "^stipules?\\b"                                                 , "leaves"  ,
  "base"                 , "^(leaf )?bases?\\b"                                            , "leaves"  ,
  "margin"               , "^margins?\\b"                                                  , "leaves"  ,
  "apex"                 , "^(apex|tip)\\b"                                                , "leaves"  ,
  "midrib"               , "^midribs?\\b"                                                  , "leaves"  ,
  "intercostal venation" , "^intercostal"                                                  , "leaves"  ,
  "lateral veins"        , "^lateral (and intercostal )?veins?\\b"                         , "leaves"  ,
  "petiole"              , "^petioles?\\b"                                                 , "leaves"  ,
  "peduncle"             , "^peduncles?\\b"                                                , "flowers" ,
  "axes"                 , "^rachis\\b"                                                    , "flowers" ,
  "bracts"               , "^(bracts?|bracteoles?)\\b"                                     , "flowers" ,
  "pedicels"             , "^pedicels?\\b"                                                 , "flowers" ,
  "in panicles"          , "^in [^,;]*(panicles?|racemes?|cymes?|fascicles?|clusters?)\\b" , "flowers" ,
  "buds"                 , "^(flower )?buds?\\b"                                           , "flowers" ,
  "calyx lobes"          , "^(calyx[- ]lobes?|sepals?)\\b"                                 , "flowers" ,
  "calyx"                , "^calyx\\b"                                                     , "flowers" ,
  "petals"               , "^petals?\\b"                                                   , "flowers" ,
  "staminodes"           , "^staminodes?\\b"                                               , "flowers" ,
  "filaments"            , "^(stamens? )?filaments?\\b"                                    , "flowers" ,
  "stamens"              , "^stamens?\\b"                                                  , "flowers" ,
  "anthers"              , "^anthers?\\b"                                                  , "flowers" ,
  "connective"           , "^connective\\b"                                                , "flowers" ,
  "disc"                 , "^discs?\\b"                                                    , "flowers" ,
  "ovary"                , "^(free part of the )?ovary\\b"                                 , "flowers" ,
  "ovules"               , "^ovules?\\b"                                                   , "flowers" ,
  "style"                , "^styles?\\b"                                                   , "flowers" ,
  "stigma"               , "^stigmas?\\b"                                                  , "flowers" ,
  "calyx"                , "^calyx\\b"                                                     , "fruits"  ,
  "mesocarp"             , "^mesocarp\\b"                                                  , "fruits"  ,
  "stalks"               , "^(on [^,;]*)?stalks?\\b"                                       , "fruits"  ,
  "aril"                 , "^aril\\b"                                                      , "seeds"   ,
  "endosperm"            , "^endosperm\\b"                                                 , "seeds"   ,
  "embryo"               , "^embryo\\b"                                                    , "seeds"   ,
  "cotyledons"           , "^cotyledons?\\b"                                               , "seeds"   ,
  "seedling"             , "^(germination|seedlings?)\\b"                                  , "seeds"
)
leaf_parts <- part_organs$organ[part_organs$within == "leaves"]

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    grp <- if (s_org == "inflorescences") "flowers" else s_org
    parts <- part_organs |> filter(within == grp)
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- flora_match_organ(pieces[pi], parts)
      if (is.na(p_org) || p_org == "surface") {
        p_org <- s_org
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      c_orgs <- map_chr(chunks, flora_match_organ, parts)
      owners <- character(length(chunks))
      cur <- p_org
      for (ci in seq_along(chunks)) {
        c_org <- c_orgs[ci]
        # a surface chunk does not carry over: "lower surface without
        # gland-dots, elliptic, 7–17 × 3–5 cm" sizes the leaf
        if (!is.na(c_org) && c_org != "surface") {
          cur <- c_org
        } else if (
          # "yellowish, in clusters, 5-merous": only a size stays with the
          # inflorescence
          cur == "in panicles" && !str_detect(chunks[ci], "\\blong$")
        ) {
          cur <- s_org
        }
        owners[ci] <- if (c_org %in% "surface") "surface" else cur
      }
      map_dfr(seq_along(chunks), \(ci) {
        named <- !is.na(c_orgs[ci]) || ci == 1
        tibble(
          sentence = si,
          piece = pi,
          chunk = ci,
          sent_organ = s_org,
          sent_text = s,
          piece_organ = p_org,
          organ = owners[ci],
          named = named,
          piece_text = pieces[pi],
          text = chunks[ci]
        )
      })
    })
  })
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
num_rows <- flora_value_rows
count_rows <- flora_count_rows
dim_rows <- function(
  traits2,
  raw_text,
  em = NA_character_,
  cq_text = raw_text
) {
  flora_dim_rows(traits2, raw_text, grab_dims, em, cq_text)
}
cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, flora_drop_asides(x), dict, em)
}
mut <- \(r, ...) if (is.null(r)) NULL else mutate(r, ...)
add_note <- \(r, n) {
  mut(r, notes = str_squish(paste(coalesce(notes, ""), n)))
}

texture_only <- paste0(
  "^((membranous|chartaceous|papery|subcoriaceous|coriaceous|leathery|",
  "thinly|thickly)( to | or |[ -]|$))+$"
)
marks_re <- "\\s*\\b(with|and) [^,;]*\\b(tinge|stripe|dot|bands?|rings?|vein)[a-z]*\\b.*$"
# "5 or 4" -> "4–5"
cnt_norm <- function(lx) {
  lx |>
    str_replace("\\b(\\d)-? or (\\d)\\b", \(m) {
      d <- sort(as.integer(str_extract_all(m, "\\d")[[1]]))
      paste(d, collapse = "–")
    }) |>
    str_remove_all("\\s*\\((?![–\\d])[^)]*\\)")
}
fresh_note <- paste(
  "Colour of the fresh fruit; ripeness not stated",
  "(Kochummen_1995_2 question 3)."
)
wing_note <- "Size printed as including the wing (Kochummen_1995_2 question 4)."
new_trait_note <- "Kochummen_1995_2 question 8."
# "stamen filaments united at base", "stamens united at the lower half"
stamen_fusion <- function(lx) {
  lev <- if (str_detect(lx, "\\b(united|joined)\\b(?! part)")) {
    "connate"
  } else if (lx == "stamens free") {
    "free"
  }
  if (is.null(lev)) {
    return(NULL)
  }
  term <- str_extract(lx, "united|joined|free")
  add_note(
    row("flower_filament_fusion_categorical", term, lev, raw = lx),
    new_trait_note
  )
}
connective_level <- function(lx) {
  if (!str_detect(lx, "connective") || !str_detect(lx, "prolong|protrud")) {
    return(NULL)
  }
  neg <- str_detect(lx, "\\b(not|without)\\b")
  add_note(
    row(
      "flower_anther_connective_extension",
      str_extract(lx, "((not|without) )?(distinctly )?(prolonged|protruding)"),
      if (neg) "absent" else "present_general",
      raw = lx
    ),
    "Kochummen_1995_2 question 5."
  )
}

score_chunk <- function(cl) {
  organ <- cl$organ
  x <- cl$text
  lx <- str_to_lower(x)
  so <- cl$sent_organ
  lp <- str_to_lower(cl$piece_text)
  # "Bark similar to Kokoona", "(E. javanicus)": another taxon
  lx0 <- flora_drop_asides(lx)
  if (hedged(lx) || str_detect(lx0, "\\bas in\\b|similar to|like that of")) {
    return(NULL)
  }
  dried <- str_detect(lx, dry_re)
  acc <- flora_collector()
  add <- acc$add
  switch(
    organ,
    habit = {
      # "rarely reaching 12 m tall" is a maximum
      hx <- str_replace(x, "\\breaching (?=\\d)", "to ")
      if (cl$piece == 1) {
        pre <- str_extract(str_to_lower(hx), "^[^0-9]*") |>
          str_remove("\\s*\\b((very )?rarely )?(up to|to|c\\.)\\s*$")
        # "or rarely pole-sized treelet to 6 m tall": still a tree
        if (cl$chunk == 1 || !str_detect(pre, "treelet")) {
          add(cat_rows("plant_growth_form", pre))
        }
        h <- grab(hx, "tall\\b")
        if (!is.na(h)) {
          add(num_rows("plant_height", h, cq_text = hx))
        }
        d <- grab(hx, "diameter")
        if (!is.na(d)) {
          add(num_rows(
            "plant_diameter_breast_height",
            str_remove(d, "\\s?diameter.*"),
            notes = "Trunk diameter scored as plant_diameter_breast_height.",
            cq_text = hx
          ))
        }
      } else if (str_detect(lx, "buttress|fluted")) {
        # "with or without buttresses" (Lophopetalum) varies: not scored
        if (!str_detect(lx, "with or without")) {
          add(cat_rows("stem_base_form", str_remove(lx, "\\bat base$")))
        }
      }
    },
    bark = if (!dried) {
      lc <- str_remove(lx, marks_re)
      add(mut(cat_rows("bark_colour", lc), trait_value_raw = x))
      add(cat_rows("bark_texture", lx))
    },
    twigs = if (
      !dried && !str_detect(lx, paste0(young_re, "|node|pustule|petiole"))
    ) {
      add(cat_rows("stem_shape", lx, em = "twigs"))
    },
    # "small, falling off early or absent" (family) is not scored
    stipules = if (!str_detect(lp, "\\babsent\\b")) {
      if (str_detect(lx, "^stipules\\b")) {
        add(row(
          "leaf_stipule_presence",
          "stipules",
          "stipule_present",
          raw = x
        ))
      }
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("leaf_stipule_length", l, cq_text = x))
      }
    },
    leaves = {
      core <- str_remove(lx, "^leaves ")
      if (!dried) {
        if (!str_detect(core, "gland-dots|pustul")) {
          # "opposite-decussate sometimes with dark spots": the word governs
          # the spots
          ax <- str_remove(lx, " sometimes with .*$")
          # "decussate, occasionally subopposite or alternate" (Kokoona)
          main_state <- str_detect(lp, "^leaves decussate, occasionally")
          add(mut(
            cat_rows("leaf_arrangement", ax),
            cq = if (main_state) "usually" else cq,
            trait_value_raw = x
          ))
          add(mut(cat_rows("leaf_phyllotaxis", ax), trait_value_raw = x))
        }
        if (core == "simple") {
          add(row("leaf_compoundness", "simple", raw = x))
        }
        if (core == "entire") {
          add(cat_rows("leaf_margin", core))
        }
        if (core == "glabrous") {
          add(row("leaf_hairs_adult_leaves", "glabrous", raw = x))
        }
        if (str_detect(core, texture_only)) {
          add(cat_rows("leaf_constitution", core))
        }
        # "not pale whitish below" is not a glaucous state
        if (str_detect(core, "glaucous")) {
          add(cat_rows("leaf_glaucousness", core))
        }
        if (lx == "shiny") {
          add(cat_rows("leaf_surface_reflectivity", lx))
        }
        if (!str_detect(core, "\\d|sheen|dots|papill|pustul|surface")) {
          add(cat_rows("leaf_shape", core))
        }
        if (!is.null(grab_dims(x))) {
          add(dim_rows(c("leaf_length", "leaf_width"), x))
        }
      }
    },
    base = if (!dried) add(cat_rows("leaf_base_shape", lx)),
    margin = if (!dried) {
      # "almost entire", like "nearly entire", is not scored
      if (!str_detect(lx, "almost entire")) {
        add(cat_rows("leaf_margin", lx))
      }
      add(cat_rows("leaf_margin_posture", lx))
    },
    apex = if (!dried) add(cat_rows("leaf_apex_shape", lx)),
    petiole = {
      # "petioles 3–8 mm." without "long" (E. cochinchinensis)
      l <- coalesce(
        grab(x, "long"),
        str_extract(lx, paste0("(?<=^petioles )", rng, "\\s?", unit_re, "$"))
      )
      if (!is.na(l)) add(num_rows("petiole_length", l, cq_text = x))
    },
    peduncle = {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("inflorescence_peduncle_length", l, cq_text = x))
      }
    },
    inflorescences = if (cl$piece == 1) {
      # "axillary, solitary or paired" (Bhesa) counts the inflorescences
      if (!str_detect(lx, "solitary or paired")) {
        add(cat_rows("inflorescence_type", lx))
      }
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("inflorescence_length", l, cq_text = x))
    },
    `in panicles` = {
      add(cat_rows("inflorescence_type", lx))
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("inflorescence_length", l, cq_text = x))
    },
    flowers = {
      # "Flowers in panicles", "Flowers in condensed cymes"
      if (str_detect(lx, "^flowers in ")) {
        add(cat_rows("inflorescence_type", lx))
      }
      add(cat_rows("flower_structural_sex_type", lx0))
      add(cat_rows("flower_perianth_symmetry", lx))
      add(cat_rows("flower_scent_production", lx))
      m <- str_match(
        cnt_norm(lx),
        paste0("^(?:flowers )?(?:([a-z ]+) )?(", cnt, ")-merous$")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_perianth_merism", x, m[1, 3], cq_text = lx))
      }
      d <- grab(x, "across")
      if (!is.na(d)) {
        add(num_rows(
          "flower_diameter",
          str_remove(d, "\\s?across.*"),
          cq_text = x
        ))
      }
      if (!str_detect(lx, "\\d|merous|unknown")) {
        yellow_petals <- str_detect(lx, "with yellow petals")
        add(mut(
          cat_rows(
            "flower_colour",
            str_remove(lx, "^flowers "),
            em = if (yellow_petals) "petals" else NA_character_
          ),
          trait_value_raw = x
        ))
      }
    },
    pedicels = {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("pedicel_length", l, cq_text = x))
    },
    buds = {
      d <- grab(x, "across")
      if (!is.na(d)) {
        add(num_rows(
          "bud_width",
          str_remove(d, "\\s?across.*"),
          em = "flower bud",
          notes = "Diameter or width 'across' scored as the width.",
          cq_text = x
        ))
      }
    },
    `calyx lobes` = {
      em <- if (str_detect(lp, "^sepals?\\b")) NA_character_ else "calyx lobe"
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("flower_sepal_length", "flower_sepal_width"), x, em))
      } else if (!is.na(grab(x, "long"))) {
        add(num_rows(
          "flower_sepal_length",
          grab(x, "long"),
          em = em,
          cq_text = x
        ))
      }
    },
    petals = {
      # "petals free or united" (Microtropis) varies
      if (!str_detect(lx, "\\bor\\b|staminal|corolla")) {
        add(cat_rows(
          "flower_petal_fusion",
          if (lx == "free") "petals free" else lx
        ))
      }
      m <- str_match(cnt_norm(lx), paste0("^petals (usually )?(", cnt, ")$"))
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_perianth_merism", x, m[1, 3], cq_text = lx))
      }
      # the lobes of united petals are not petals
      if (!str_detect(lx, "\\d|almost|slightly|^lobes|similar")) {
        shp <- cat_rows("flower_petal_shape", str_remove(lx, " with .*$"))
        add(add_note(mut(shp, trait_value_raw = x), new_trait_note))
      }
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("flower_petal_length", "flower_petal_width"), x))
      }
    },
    stamens = {
      add(stamen_fusion(lx))
      m <- str_match(cnt_norm(lx), paste0("^stamens (", cnt, ")$"))
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_fertile_stamens_count", x, m[1, 2]))
      }
      l <- grab(x, "long")
      if (!is.na(l)) {
        # "stamens with distinct (1.5 mm long) filaments" (L. javanicum)
        add(num_rows(
          if (str_detect(lx, "filaments?\\b")) {
            "flower_filament_length"
          } else {
            "flower_stamen_length"
          },
          l,
          cq_text = x
        ))
      }
    },
    filaments = {
      add(stamen_fusion(lx))
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_filament_length", l, cq_text = x))
    },
    anthers = {
      add(connective_level(lx))
      add(cat_rows("flower_anther_attachment", lx))
      # "longitudinally or laterally dehiscent" (family) mixes slit and side
      if (!str_detect(lx, "longitudinally or laterally")) {
        add(cat_rows("flower_anther_orientation", lx))
        add(cat_rows("flower_anther_dehiscence", lx))
      }
      l <- grab(x, "long")
      if (!is.na(l) && !str_detect(lx, "connective")) {
        add(num_rows("flower_anther_length", l, cq_text = x))
      }
    },
    connective = add(connective_level(lx)),
    ovules = {
      add(cat_rows("flower_gynoecium_placentation", lx))
      ox <- str_replace_all(lx, c("\\bone\\b" = "1", "\\btwo\\b" = "2"))
      m <- str_match(
        ox,
        paste0("^ovules? (?:(mostly|usually) )?(", cnt, ") in each cell$")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          m[1, 3],
          notes = "Ovules per ovary cell scored as ovules per carpel.",
          cq_text = coalesce(m[1, 2], "")
        ))
      }
    },
    style = if (!str_detect(lx, "\\bor\\b")) {
      add(add_note(cat_rows("flower_style_shape", lx), new_trait_note))
    },
    ovary = {
      add(cat_rows("flower_ovary_position", lx))
      m <- str_match(
        lx,
        paste0("(?:(mostly|usually) )?(", cnt, ")-celled\\b")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          m[1, 3],
          notes = "Ovary cell (locule) number scored as carpel number (one locule per carpel assumed).",
          cq_text = coalesce(m[1, 2], "")
        ))
      }
    },
    fruits = if (!str_detect(lp, "\\(immature\\)")) {
      sx <- str_remove(lx, "^fruits? ")
      if (str_detect(sx, "^(an? |or )?(capsul|drup|berr)")) {
        add(cat_rows("fruit_type", sx))
      }
      if (!str_detect(sx, "\\d|\\bapex\\b(?<!truncate apex)") && !dried) {
        add(cat_rows("fruit_shape", str_remove(sx, "^when fresh ")))
      }
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("fruit_length", "fruit_width"), x))
      } else if (!is.na(grab(x, "long"))) {
        add(num_rows("fruit_length", grab(x, "long"), cq_text = x))
      } else if (!is.na(grab(x, "diameter"))) {
        add(num_rows(
          "fruit_width",
          str_remove(grab(x, "diameter"), "\\s?diameter.*"),
          notes = "Fruit diameter scored as fruit_width.",
          cq_text = x
        ))
      }
      add(cat_rows("fruit_dehiscence", sx))
      if (!dried) {
        if (str_detect(sx, "ripening|when ripe")) {
          rc <- str_remove_all(sx, "\\b(on ripening|ripening|when ripe)\\b")
          add(mut(cat_rows("fruit_colour", rc), trait_value_raw = x))
        } else if (
          # green fruits may be unripe: not scored
          !str_detect(lp, "ripe") && !str_detect(sx, "green|\\d")
        ) {
          add(add_note(
            mut(
              cat_rows("fruit_colour", str_remove(sx, "\\s*when fresh.*$")),
              trait_value_raw = x
            ),
            fresh_note
          ))
        }
        if (!str_detect(lx, " or |with \\d")) {
          add(cat_rows("fruit_surface_texture", lx))
        }
      }
      m <- str_match(lx, paste0("^(", cnt, ")-seeded$"))
      if (!is.na(m[1, 1])) {
        add(count_rows("seeds_per_fruit", x, m[1, 2], unit = "{count}/{count}"))
      }
    },
    seeds = {
      sx <- str_remove(lx, "^seeds? ")
      # "Seeds 2–4" is per fruit; "6–8 in each cell" is not scored
      m <- str_match(sx, paste0("^(usually )?(", cnt, ")$"))
      if (cl$chunk == 1 && !is.na(m[1, 1])) {
        add(count_rows(
          "seeds_per_fruit",
          x,
          m[1, 3],
          unit = "{count}/{count}",
          cq_text = sx
        ))
      }
      if (!is.null(grab_dims(x))) {
        d <- dim_rows(c("seed_length", "seed_width"), x)
        add(
          if (str_detect(lp, "including (the )?wing")) {
            add_note(d, wing_note)
          } else {
            d
          }
        )
      }
      if (!str_detect(sx, "aril")) {
        add(cat_rows("seed_colour", sx))
      }
      if (!str_detect(sx, "\\d|aril|hilum|wing")) {
        add(cat_rows("seed_shape", sx))
      }
      if (!str_detect(lx, "sometimes")) {
        add(cat_rows("dispersal_appendage", str_remove(lx, "\\(.*\\)$")))
      }
    },
    aril = if (!str_detect(lx, "absent")) {
      add(cat_rows("dispersal_appendage", lx))
    },
    seedling = if (lx == "germination epigeal") {
      add(row("seedling_germination_location", "epigeal", raw = x))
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
    str_detect(lx, paste0(num, "\\s?", unit_re)) ~ "size",
    str_detect(lx, "gland-dots|papill|pustul") ~ "glands",
    str_detect(lx, paste0("glabr|furfurac|", hair_re)) ~ "indumentum",
    str_detect(lx, "leathery|papery|fleshy|corky|thick|stiff") ~ "texture",
    str_detect(lx, "vein|venation|reticulat|scalariform") ~ "venation",
    str_detect(lx, "falling|persistent|deciduous") ~ "persistence",
    str_detect(lx, "united|free|adnate") ~ "fusion",
    str_detect(lx, "\\d") ~ "count",
    str_detect(
      lx,
      "white|yellow|green|brown|\\bred|black|grey|purpl|orange|pink|cream|ochre|pale"
    ) ~ "colour",
    TRUE ~ "description"
  )
}

rare_q <- c("sometimes", "rarely", "occasionally", "very rarely")

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text)
  cl$id <- seq_len(nrow(cl))
  cl$rows <- map(seq_len(nrow(cl)), \(i) score_chunk(as.list(cl[i, ])))
  # page of each chunk
  pos <- rep(NA_integer_, nrow(cl))
  from <- 1L
  for (i in seq_len(nrow(cl))) {
    k <- str_locate(str_sub(text, from), fixed(str_sub(cl$text[i], 1, 25)))[
      1,
      1
    ]
    if (!is.na(k)) {
      pos[i] <- from + k - 1L
      from <- pos[i]
    }
  }
  pos <- round(coalesce(pos, 1L) * nchar(p$text) / max(nchar(text), 1))
  pages <- map(pos, \(k) flora_page_at(p, k))
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))
  scored <- map_lgl(cl$rows, \(r) !is.null(r) && nrow(r) > 0)
  stopifnot(any(scored))
  mapped <- cl |>
    filter(scored) |>
    select(id, sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows) |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      cq = if_else(
        (value_type == "mode" |
          coalesce(unit, "") %in% c("{count}/{count}", "{count}")) &
          is.na(cq) &
          any(cq %in% rare_q),
        "usually",
        cq
      )
    ) |>
    ungroup() |>
    select(-id, -sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        case_when(
          organ == "surface" ~ "leaf surface",
          organ %in% leaf_parts & sent_organ == "leaves" ~ paste("leaf", organ),
          organ == "stalks" ~ "fruit stalk",
          TRUE ~ organ
        ),
        character_of(text),
        case_when(
          hedged(text) ~ "hedged",
          str_detect(str_to_lower(text), dry_re) ~
            "colour or surface on drying (herbarium)",
          str_detect(piece_text, "\\(immature\\)") ~ "immature",
          str_detect(
            str_to_lower(text),
            "^(flowers?|fruits?|.*and flowers) unknown"
          ) ~
            "organ unknown",
          organ == "incipient bracts" ~
            "reduced leaf pairs at the terminal node; candidate trait",
          organ == "lateral veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          organ == "stalks" ~ "candidate fruit_pedicel_length",
          organ == "disc" ~ "floral disc; candidate trait",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped, unmapped) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions ------------------------------------------------------------------

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes))
stopifnot(!anyDuplicated(desc_paras$block))

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
})

# A size range printed with min > max (Lophopetalum beccarianum seeds "1.5–1.2
# cm" wide) is a source error: that size goes unmapped (question 6).
rev_range <- function(x) {
  m <- str_match(x, "(\\d+(?:\\.\\d+)?)\\s?[–-]+\\s?(\\d+(?:\\.\\d+)?)")
  !is.na(m[, 1]) & as.numeric(m[, 2]) > as.numeric(m[, 3])
}
own <- own |>
  mutate(
    rev = !is.na(trait) &
      unit %in% c("mm", "cm", "m") &
      rev_range(trait_value_raw),
    notes = if_else(
      rev,
      flora_unmapped_note(
        str_replace(coalesce(trait, "none"), "_(length|width)$", ""),
        "size",
        "range printed with minimum above maximum (Kochummen_1995_2 question 6)"
      ),
      notes
    ),
    across(
      c(
        trait,
        trait_value,
        trait_value_clean,
        value_type,
        unit,
        cq,
        entity_measured
      ),
      \(v) if_else(rev, NA, v)
    )
  ) |>
  select(-rev) |>
  distinct() |>
  mutate(
    notes = case_when(
      trait == "flower_ovary_position" &
        str_detect(trait_value_raw, "semi-inferior") ~
        str_squish(paste(
          coalesce(notes, ""),
          "Kochummen_1995_2 question 1."
        )),
      # printed without "to": a single length, a maximum or a lost range
      trait == "inflorescence_length" &
        block %in%
          c(
            "Glyptopetalum quadrangulare",
            "Kokoona ochracea",
            "Lophopetalum rigidum"
          ) ~
        str_squish(paste(
          coalesce(notes, ""),
          "Kochummen_1995_2 question 7."
        )),
      .default = notes
    )
  )

# ---- later sections ----------------------------------------------------------------

later <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
  mutate(sentence = map(text, \(t) flora_split_sentences(t))) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
  unnest(sentence) |>
  mutate(sentence = str_squish(sentence)) |>
  filter(sentence != "")

month_re <- paste(month.name, collapse = "|")
pheno_part <- function(s, what) {
  re <- if (what == "flower") {
    "(?i)\\bflowering\\b(?:(?!fruit)[^;.])*"
  } else {
    "(?i)\\bfruiting\\b[^;.]*"
  }
  str_extract(s, re)
}
pheno_rows <- later |>
  filter(section == "Ecology", rank %in% c("species", "subspecies")) |>
  mutate(
    sentence = flora_norm(sentence),
    flower = map_chr(sentence, pheno_part, "flower"),
    fruit = map_chr(sentence, pheno_part, "fruit")
  ) |>
  pivot_longer(c(flower, fruit), names_to = "what", values_to = "part") |>
  filter(!is.na(part), str_detect(part, month_re)) |>
  transmute(
    block,
    rank,
    trait = if_else(what == "flower", "flowering_time", "fruiting_time"),
    cq = NA_character_,
    trait_value_raw = sentence,
    trait_value = part |>
      str_remove("(?i)^(flowering|fruiting) in ") |>
      str_remove("(,| and|, and)\\s*$"),
    trait_value_clean = map_chr(part, flora_calendar),
    value_type = "mode",
    notes = "Months as printed; from herbarium collections.",
    source_section = "Ecology",
    pdf_page,
    printed_page
  )

later_unmapped <- later |>
  transmute(
    block,
    rank,
    trait = NA_character_,
    trait_value_raw = sentence,
    notes = flora_unmapped_note("section", "text", str_to_lower(section)),
    source_section = section,
    pdf_page,
    printed_page
  )

# ---- higher ranks, inheritance, assembly ------------------------------------------

taxa <- desc_paras |>
  filter(rank %in% c("species", "subspecies")) |>
  distinct(block, rank) |>
  mutate(genus = word(block, 1), species = word(block, 1, 2))
members <- taxa |>
  transmute(block, genus, group = NA_character_, species, rank)

# Statements tied to a named genus or species ("(E. javanicus)", "in
# Microtropis") hold for that taxon only.
gen_named <- paste0("\\b(", gen_re, ")\\b|\\b[A-Z]\\. [a-z]{4,}")
higher <- own |>
  filter(
    rank %in% c("family", "genus"),
    !str_detect(coalesce(trait_value_raw, ""), gen_named),
    !str_detect(coalesce(piece_text, ""), gen_named)
  )
copied <- flora_copy_down(
  higher_rows = higher,
  own_rows = own,
  members = members
)
rejected <- attr(copied, "rejected")
# "Inflorescences and flowers unknown", "Fruits unknown" block copy-down of
# those organs
unknown <- own |>
  filter(str_detect(coalesce(notes, ""), "organ unknown")) |>
  transmute(
    block,
    organ_re = if_else(
      str_detect(trait_value_raw, "(?i)^fruit"),
      "^(fruit_|seed|dispersal_)",
      "^(flower_|inflorescence_|sex_type|pedicel)"
    )
  ) |>
  distinct()
# "rarely flowers in fascicles (E. javanicus)" excepts that species from the
# axillary cymes of the genus
unknown <- unknown |>
  add_row(block = "Euonymus javanicus", organ_re = "^inflorescence_type$")
copied <- copied |>
  left_join(unknown, by = "block") |>
  filter(!str_detect(trait, coalesce(organ_re, "(?!)"))) |>
  select(-organ_re)

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))
# a sentence scored by hand is not also kept unmapped
later_unmapped <- later_unmapped |>
  filter(
    paste(block, trait_value_raw) %notin%
      paste(manual$taxon_name, manual$trait_value_raw)
  )

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  pheno_rows |> mutate(rank_scored_from = NA_character_),
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-any_of(c("piece_text", "rank", "piece_qualified", "single_term"))) |>
  left_join(
    paras |> distinct(block, taxon_rank = rank),
    by = "block"
  ) |>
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
    match(
      taxon_rank,
      c("family", "genus", "species", "subspecies", "variety")
    ),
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
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
key_genera <- c(
  "Celastrus",
  "Loeseneriella",
  "Maytenus",
  "Reissantia",
  "Salacia"
)
flags <- bind_rows(
  taxa |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = "accepted",
      flag = case_when(
        rank == "subspecies" ~
          "Only infraspecific taxon in Sabah and Sarawak: the description is scored at subspecies rank.",
        species %in% sole_species ~
          "Only species of its genus in Sabah and Sarawak; heading unnumbered.",
        block %in% setdiff(unknown$block, "Euonymus javanicus") ~
          "Flowers or fruits unknown: no values for those organs copied down.",
        TRUE ~ ""
      )
    ),
  tibble(
    taxon_name = key_genera,
    taxon_rank = "genus",
    status = "key annotation",
    flag = "Climbing genus described only in the key to genera (pp. 108--109); habit scored by hand at genus rank (raw/manual_rows.csv), the annotation unmapped."
  ),
  tibble(
    taxon_name = "Maytenus emarginatus",
    taxon_rank = "species",
    status = "key annotation",
    flag = "Named in the Maytenus annotation (p. 108), one collection from Sabah; no description; the genus habit is not copied to it (standing rule)."
  ),
  tibble(
    taxon_name = c(
      "Kokoona littoralis var. bakoensis",
      "Kokoona littoralis var. littoralis",
      "Kokoona littoralis var. longifolia",
      "Microtropis grandifolia var. grandifolia",
      "Microtropis grandifolia var. longipetiolatus"
    ),
    taxon_rank = "variety",
    status = "key annotation",
    flag = "Variety described only in a key to varieties: not scored, inherits nothing; annotation kept as one unmapped row (user, 2026-12-07)."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
