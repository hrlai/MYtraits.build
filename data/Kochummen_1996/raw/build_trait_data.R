# Kochummen_1996: extract traits from the Tree Flora of Sabah and Sarawak
# Anacardiaceae treatment (K.M. Kochummen 1996, TFSS vol. 2: 1--92). Input is
# the PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Kochummen_1996/raw/trait_data.csv      mapped and unmapped records
#   data/Kochummen_1996/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Kochummen_1996/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Turner_2014 (compound leaves after Hou_2000): each
# description is split into sentences (one organ each), ";" pieces and ","
# chunks. A chunk takes the organ it starts with, else the organ of its piece
# or sentence. Scorers run per organ; every chunk that scores nothing stays as
# an unmapped row. Later sections are kept one sentence per row; months in
# Ecology are scored. Keys and figure captions are not read. Names are as
# printed.
#
# Anacardiaceae specifics:
# - Family and genus descriptions are scored with the species scorers, plus
#   hand rows for statements the scorers do not read (higher_hand below);
#   unqualified single-level values are copied down (flora_copy_down()).
# - Compound leaves (Dracontomelon, Koordersiodendron, Parishia, Pentaspadon,
#   Pleiogynium, Rhus, Solenocarpus): the leaf sentence gives the leaflet
#   number; the "Leaflets ..." sentence gives the leaflet (shape, size, base,
#   apex and hairs with entity_measured = leaflet), as in Hou_2000.
# - Leaf hairs are often given per surface in their own piece ("lower surface
#   not glaucous, densely velvety hairy"): hairy when a surface is hairy,
#   glabrous when both are.
# - The fruit is a drupe. The fleshy hypocarp (Semecarpus), the enlarged
#   wing-like petals (Gluta, Swintonia) and calyx lobes (Parishia), the pulp
#   and the fruit stalk are not the fruit: they stay unmapped.
# - Mangifera pentandra and M. odorata are described inside the key to
#   Mangifera species as introduced, cultivated species; they are scored like
#   native species with a note and a blank population_region (standing rule).
#   Rhus borneensis is described inside the key to Rhus species: only its
#   habit is scored (raw/manual_rows.csv), as for Pegia in the key to genera.
# - Colours on dried specimens are not scored.
suppressPackageStartupMessages(library(tidyverse))
source("data/Kochummen_1996/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Kochummen_1996"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# key-described taxa: habit by hand only; their text stays unmapped
key_only <- c("Pegia", "Rhus borneensis")
cultivated <- c("Mangifera pentandra", "Mangifera odorata")
cultivated_note <- paste(
  "Introduced species known only in cultivation, described inside the key to",
  "Mangifera species; scored like a native species (standing rule), blank",
  "population_region."
)

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    str_replace_all("\\(\\s?[-–]\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    str_replace_all("(?<=\\d) (mm|cm) [x×] ", " \\1 × ") |>
    # a rarer state in brackets is a commonness alternative
    str_replace_all(
      "\\s?\\(((?:very )?rarely|sometimes|occasionally) ([^()0-9]+)\\)",
      ", \\1 \\2"
    ) |>
    # "Flowers: calyx ..." -> sentence organ + pieces
    str_replace_all("(?<=^|\\. )(Flowers|Fruits):\\s", "\\1; ") |>
    # "Inflorescences: males to 30 cm long, ..., females ..."
    str_replace_all("(?<=^|\\. )Inflorescences:\\s", "Inflorescences, ") |>
    str_replace_all(
      "(?<=^|\\. )(Flowers \\(only (?:male|female) seen\\)):\\s",
      "\\1; "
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

grab <- function(x, keyword) {
  str_extract(x, paste0(rng, "\\s?", unit_re, "\\s?", keyword))
}
grab_dims <- flora_grab_dims

hedged <- \(x) {
  str_detect(x, paste0(flora_hedge_re, "|more-or-less|more or less"))
}
qualifier <- \(x) str_match(x, flora_qual_re)[, 2]
negative <- \(x) str_detect(x, "\\b(without|not|absent|lacking|no|non|none)\\b")
hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsute|pilose|",
  "villous|villose|sericeous|velutinous|velvety|woolly|puberul|setose|",
  "strigose|scabrid|lanate|floccose|stellate"
)
dry_re <- "\\bdr(y|ying|ied)\\b"
change_re <- paste0(
  "glabrescent|caducous|when young|initially|becoming|at first|early|young|",
  "with age|older|later"
)

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                                                         ,
  "bark"           , "^(outer )?bark\\b"                                         ,
  "inner bark"     , "^inner bark\\b"                                            ,
  "sapwood"        , "^sapwood\\b"                                               ,
  "buds"           , "^(terminal|axillary|leaf|apical) (and axillary )?buds?\\b" ,
  "twigs"          , "^(young(est)? )?(twigs?|branchlets?|shoots?)\\b"           ,
  "stipules"       , "^stipules?\\b"                                             ,
  "leaflets"       , "^leaflets?\\b"                                             ,
  "leaves"         , "^leaves|^leaf\\b"                                          ,
  "inflorescences" , "^((male|female) )?(inflorescences?|infructescences?)\\b"   ,
  "flowers"        , "^((male|female|bisexual) )?flowers?\\b"                    ,
  "fruits"         , "^fruits?\\b"                                               ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                                                                                                          ,
  "inner bark"           , "^inner bark\\b"                                                                                                             ,
  "bark"                 , "^(outer )?bark\\b"                                                                                                          ,
  "surface"              , "^(upper|lower) (leaf |leaflet )?surfaces?\\b"                                                                               ,
  "papillae"             , "^papillae\\b"                                                                                                               ,
  "domatia"              , "^(with )?(hairy )?domatia\\b"                                                                                               ,
  "lamina"               , "^(leaf )?blades?\\b"                                                                                                        ,
  "base"                 , "^(leaf |leaflet )?bases?\\b"                                                                                                ,
  "margin"               , "^(leaf |leaflet )?margins?\\b"                                                                                              ,
  "apex"                 , "^(apex|apices)\\b"                                                                                                          ,
  "acumen"               , "^acumen\\b"                                                                                                                 ,
  "midrib"               , "^midribs?\\b"                                                                                                               ,
  "lateral veins"        , "^(lateral|main lateral) veins?\\b|^veins?\\b"                                                                               ,
  "intercostal venation" , "^(intercostals?|tertiary)"                                                                                                  ,
  "petiolules"           , "^petiolules?\\b"                                                                                                            ,
  "petiole"              , "^petioles?\\b"                                                                                                              ,
  "rachis"               , "^(basal part of )?rach(is|ises)\\b"                                                                                         ,
  "peduncle"             , "^peduncles?\\b"                                                                                                             ,
  "axes"                 , "^axes\\b"                                                                                                                   ,
  "bracts"               , "^(bracts?|bracteoles?)\\b"                                                                                                  ,
  "pedicels"             , "^pedicels?\\b"                                                                                                              ,
  "in panicles"          , "^in [^,;]*(panicles?|racemes?)\\b"                                                                                          ,
  "buds"                 , "^(flower )?buds?\\b"                                                                                                        ,
  "calyx lobes"          , "^(calyx lobes?|sepals?)\\b"                                                                                                 ,
  "calyx"                , "^(calyx|hypanthium)\\b"                                                                                                     ,
  "petals"               , "^petals?\\b"                                                                                                                ,
  "staminodes"           , "^staminodes?\\b"                                                                                                            ,
  "stamens"              , "^((fertile|sterile) )?stamens?\\b|^stamen filaments\\b"                                                                     ,
  "anthers"              , "^anthers?\\b"                                                                                                               ,
  "filaments"            , "^filaments?\\b"                                                                                                             ,
  "disc"                 , "^discs?\\b"                                                                                                                 ,
  "ovary"                , "^ovar(y|ies)\\b"                                                                                                            ,
  "carpels"              , "^carpels?\\b"                                                                                                               ,
  "style"                , "^styles?\\b"                                                                                                                ,
  "stigma"               , "^stigmas?\\b"                                                                                                               ,
  "pistillodes"          , "^pistillodes?\\b"                                                                                                           ,
  "hypocarp"             , "^hypocarps?\\b"                                                                                                             ,
  "wings"                , "^(with )?(enlarged|persistent|accrescent) [a-z ]*(petals?|calyx|wings?|lobes)\\b|^(enlarged )?(calyx )?lobes\\b|^wings?\\b" ,
  "pulp"                 , "^(pulp|mesocarp|epicarp|endocarp|exocarp)\\b"                                                                               ,
  "stalks"               , "^(fruit )?(stalks?|stipes?)\\b"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}
flower_parts <- c(
  "calyx lobes",
  "calyx",
  "petals",
  "staminodes",
  "stamens",
  "anthers",
  "filaments",
  "disc",
  "ovary",
  "carpels",
  "style",
  "stigma",
  "pistillodes",
  "pedicels",
  "bracts",
  "buds",
  "in panicles"
)
leaf_parts <- c(
  "surface",
  "papillae",
  "domatia",
  "lamina",
  "base",
  "margin",
  "apex",
  "acumen",
  "midrib",
  "lateral veins",
  "intercostal venation",
  "petiolules",
  "petiole",
  "rachis"
)

split_clauses <- function(text, first_par = TRUE) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1 && first_par) "habit" else match_organ(s, sent_organs)
    if (is.na(s_org)) {
      s_org <- str_to_lower(word(s, 1)) |> str_remove("[^a-z]+$")
    }
    # leaf part labels only name leaf parts in a leaf sentence; flower part
    # labels only in a flower or inflorescence sentence
    parts <- part_organs |>
      filter(
        organ %notin% leaf_parts | s_org %in% c("leaves", "leaflets"),
        organ %notin%
          c(flower_parts, "wings", "hypocarp", "pulp") |
          s_org %in% c("flowers", "inflorescences", "fruits", "habit"),
        # wings and hypocarp are fruit parts ("lobes" in a flower sentence
        # are calyx or disc lobes)
        organ %notin%
          c("wings", "hypocarp", "pulp", "stalks") |
          s_org == "fruits",
        organ %notin%
          c("bark", "inner bark") |
          s_org %in% c("bark", "inner bark")
      )
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- match_organ(pieces[pi], parts)
      if (is.na(p_org)) {
        p_org <- if (
          pi > 1 &&
            s_org %in% c("leaves", "leaflets") &&
            !str_detect(str_to_lower(pieces[pi]), "^each with|^(sub)?opposite")
        ) {
          "lamina"
        } else {
          s_org
        }
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      chunk_rows <- vector("list", length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- match_organ(chunks[ci], parts)
        named <- !is.na(c_org) || ci == 1
        if (!is.na(c_org)) {
          cur <- c_org
        }
        chunk_rows[[ci]] <- tibble(
          sentence = si,
          piece = pi,
          chunk = ci,
          sent_organ = s_org,
          sent_text = s,
          piece_organ = p_org,
          organ = cur,
          named = named,
          piece_text = pieces[pi],
          text = chunks[ci]
        )
      }
      bind_rows(chunk_rows)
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
pairs_note <- "Pairs of leaflets (unit pairs, doubled by config/unit_conversions.csv; provisional, Hou_2000 question 1)."

hairs_only <- paste0(
  "^((sparsely|densely|minutely|finely|shortly|thinly|very|rather|evenly|",
  "loosely|softly|faintly|slightly|appressed|adpressed|simple|persistently|",
  "short|long|dense|golden|silvery|brownish|brown|greyish|grey|whitish|",
  "yellowish|rusty|reddish|red-brown|pale|buff|tawny|rufous|fulvous|cream|",
  "covered with|spreading|rough|yellow|dark|or|and|to|-)[ -]?)*",
  "(glabrous|",
  hair_re,
  ")[a-z]*$"
)
hair_core <- \(x) str_squish(str_remove(x, "\\s+with [a-z ,-]*\\bhairs?$"))
texture_only <- "^((membranaceous|membranous|chartaceous|subcoriaceous|coriaceous|thin-coriaceous|thick-coriaceous|thinly|thickly|thin|thick)( to | or |[ -]|$))+$"
fruit_texture_re <- "ribbed|ridged|furrowed|grooved|tubercul|warty|smooth|wrinkled|rugose|lenticellate"
marks_re <- "\\s*\\b(with|and) [^,;]*\\b(streak|stripe|mark|fleck|spot|blotch|dot|patch)[a-z]*\\b.*$"
perianth_colour_ok <- function(lx) {
  !str_detect(lx, "^(or|to|and) ") &&
    !str_detect(
      lx,
      paste0(
        hair_re,
        "|",
        dry_re,
        "|\\bat (the )?(base|apex)\\b|tinge|stripe|ridge|",
        "spot|blotch|fleck|streak|mark|veins?|outside|inside|exposed|margin|",
        "surface|tip|flushed|suffused|mottled|when|covered|appear|towards"
      )
    )
}
# ripe colour: after "ripening" or "turning", or before "when ripe"
ripe_colour_text <- function(lx) {
  lx <- str_remove(lx, marks_re)
  if (str_detect(lx, dry_re)) {
    lx <- str_remove(lx, paste0("\\s*", dry_re, ".*$"))
  }
  if (str_detect(lx, "ripening|turning|when (ripe|mature)")) {
    if (str_detect(lx, "when (ripe|mature)")) {
      return(str_remove(lx, "\\s*when (ripe|mature).*$"))
    }
    return(str_remove(
      str_remove(lx, "^.*\\b(ripening|turning)\\b( to)?"),
      "\\s*on ripening.*$"
    ))
  }
  NA_character_
}
# "5-merous", "4- or 5-merous", "4–5-merous"
merism_rows <- function(x, em = NA_character_) {
  lx <- str_to_lower(x)
  lx <- str_replace(lx, "\\b(\\d)- or (\\d)-merous", "\\1–\\2-merous")
  m <- str_match(
    lx,
    "^(?:flowers )?((?:mostly|usually|often) )?(\\d(?:–\\d)?)-merous$"
  )
  if (is.na(m[1, 1])) {
    return(NULL)
  }
  count_rows("flower_perianth_merism", x, m[1, 3], em = em)
}

score_chunk <- function(cl) {
  organ <- cl$organ
  x <- cl$text
  lx <- str_to_lower(x)
  so <- coalesce(cl$sent_organ, "")
  lp <- str_to_lower(cl$piece_text)
  if (is.na(organ) || hedged(lx) || str_detect(x, "\\b[A-Z]\\. [a-z]{4,}\\b")) {
    return(NULL)
  }

  dried <- str_detect(lx, dry_re)
  leaflet <- so == "leaflets"
  lem <- if (leaflet) "leaflet" else NA_character_
  acc <- flora_collector()
  add <- acc$add
  switch(
    organ,
    habit = {
      if (cl$piece == 1) {
        pre <- str_remove(
          str_extract(lx, "^[^0-9]*"),
          "\\s*\\b(up to|to|c\\.)\\s*$"
        )
        add(cat_rows("plant_growth_form", pre))
        h <- grab(x, "(tall|high)\\b")
        if (is.na(h) && cl$chunk <= 2) {
          h <- str_extract(
            x,
            paste0("\\b(up )?to ", rng, "\\s?m\\b(?!\\s?(diam|thick))")
          )
        }
        if (!is.na(h)) {
          add(num_rows("plant_height", h, cq_text = x))
        }
        d <- grab(x, "(in )?(diam(eter|\\.)?|dbh)")
        if (!is.na(d)) {
          add(num_rows(
            "plant_diameter_breast_height",
            str_remove(d, "\\s?(in )?(diam|dbh).*"),
            notes = "Trunk diameter scored as plant_diameter_breast_height.",
            cq_text = x
          ))
        }
      }
      add(cat_rows("sex_type", lx))
      add(cat_rows("leaf_phenology", lx))
      # "either with small buttresses or with stilt-roots" (Campnosperma)
      # varies between species: not scored
      if (!str_detect(lx, "\\bor\\b")) {
        # "without buttresses": stem_base_form has no absent level
        if (str_detect(lx, "buttress") && !str_detect(lx, "without buttress")) {
          add(cat_rows("stem_base_form", lx))
        }
        if (str_detect(lx, "stilt[- ]?root")) {
          add(cat_rows("root_system_type", lx))
        }
      }
    },
    bark = if (so == "bark" && !dried) {
      lc <- str_remove(lx, marks_re)
      if (!str_detect(lc, "patch|blotch|exudate|lenticel|inside|resin")) {
        add(cat_rows("bark_colour", lc))
      }
      add(cat_rows("bark_texture", lx))
    },
    twigs = if (so == "twigs" && !dried) {
      core <- hair_core(str_remove(
        lx,
        "^(young(est)? )?(twigs?|branchlets?|shoots?) "
      ))
      if (str_detect(core, hairs_only) && !str_detect(lp, change_re)) {
        add(cat_rows("stem_hairs", core))
      }
    },
    stipules = if (str_detect(lx, "^stipules? absent$")) {
      add(row(
        "leaf_stipule_presence",
        "stipules absent",
        "stipule_absent",
        raw = x
      ))
    },
    leaves = if (so == "leaves" && !dried) {
      core <- str_remove(lx, "^leaves ")
      # "with opposite or subopposite leaflets" is leaflet arrangement
      if (!str_detect(lx, paste0(hair_re, "|leaflets"))) {
        add(cat_rows("leaf_arrangement", lx))
        add(cat_rows("leaf_phyllotaxis", lx))
      }
      if (str_detect(core, "^(simple|unifoliolate)$")) {
        add(row("leaf_compoundness", "simple", raw = x))
      }
      if (
        str_detect(core, "\\b(compound|pinnate|imparipinnate|trifoliolate)\\b")
      ) {
        add(row("leaf_compoundness", "compound", raw = x))
        add(cat_rows("leaf_lamina_division", core))
      }
      if (str_detect(core, "^trifoliolate$")) {
        add(count_rows("leaflet_count", x, "3"))
      }
      if (str_detect(core, texture_only)) {
        add(cat_rows("leaf_constitution", core))
      }
      if (!str_detect(core, " or |appearance|when fresh|faintly|slightly")) {
        add(cat_rows("leaf_glaucousness", core))
      }
      add(leaflet_counts(x))
      # "Leaves oblanceolate or elliptic, 7–40 × 2–13 cm; base ..."
      if (
        cl$piece == 1 &&
          !str_detect(core, paste0("\\d|", hair_re, "|glabr|", dry_re))
      ) {
        add(cat_rows("leaf_shape", core))
      }
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      } else if (str_detect(lx, "^leaves \\d")) {
        # the whole compound leaf: "Leaves 50–80 cm long"
        l <- grab(x, "long")
        if (!is.na(l)) {
          add(num_rows("leaf_length", l, em = "compound leaf", cq_text = x))
        }
      }
    },
    leaflets = if (leaflet && !dried) {
      core <- str_remove(lx, "^leaflets? ")
      if (str_detect(core, texture_only)) {
        add(cat_rows("leaf_constitution", core, em = lem))
      }
      if (!str_detect(core, " or |appearance|when fresh|faintly|slightly")) {
        add(cat_rows("leaf_glaucousness", core, em = lem))
      }
      add(leaflet_counts(x))
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("leaflet_length", "leaflet_width"), x, em = lem))
      }
    },
    surface = if (!dried) {
      core <- str_remove(lx, "^(upper|lower) (leaf |leaflet )?surfaces? ")
      if (
        str_detect(lx, "^lower") &&
          !str_detect(core, " or |appearance|faintly|slightly|only")
      ) {
        add(cat_rows("leaf_glaucousness", core, em = lem))
      }
    },
    lamina = if (!dried) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(
          if (leaflet) {
            c("leaflet_length", "leaflet_width")
          } else {
            c("leaf_length", "leaf_width")
          },
          x,
          em = lem
        ))
      } else if (
        !str_detect(
          lx,
          "\\d|shiny|dull|glossy|above|below|beneath|bullate|plane|between|length|width|surface|variable"
        )
      ) {
        add(cat_rows("leaf_shape", lx, em = lem))
      }
    },
    base = if (!dried && !str_detect(lx, "petiole|gland")) {
      # "without auricles", "not auricled": negated shapes are not scored
      lb <- str_remove(lx, "(^|\\s*,?\\s*(and )?)\\b(not|without)\\b.*$")
      if (nzchar(lb)) {
        add(mut(cat_rows("leaf_base_shape", lb, em = lem), trait_value_raw = x))
      }
    },
    margin = if (!dried) add(cat_rows("leaf_margin", lx, em = lem)),
    apex = if (!dried) add(cat_rows("leaf_apex_shape", lx, em = lem)),
    petiole = if (so == "leaves") {
      l <- grab(x, "long")
      if (!is.na(l) && !str_detect(lx, "absent or|sessile or")) {
        add(num_rows("petiole_length", l, cq_text = x))
      }
    },
    inflorescences = if (so == "inflorescences" && cl$piece == 1) {
      add(cat_rows("inflorescence_type", lx))
      l <- grab(x, "long")
      # an infructescence is not scored as inflorescence length
      if (
        !is.na(l) &&
          !str_detect(lx, "peduncle|pedicel|branch|axis|axes|stalk") &&
          !str_detect(str_to_lower(cl$sent_text), "^infructescence")
      ) {
        sx <- str_match(lx, "^(male|female)s? ")[, 2]
        add(num_rows(
          "inflorescence_length",
          l,
          em = if (is.na(sx)) NA_character_ else paste(sx, "inflorescence"),
          cq_text = x
        ))
      }
    },
    `in panicles` = if (so == "flowers") {
      add(cat_rows("inflorescence_type", lx))
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("inflorescence_length", l, cq_text = x))
    },
    flowers = if (so == "flowers") {
      add(cat_rows("flower_structural_sex_type", lx))
      if (str_detect(lx, "\\(plants dioecious\\)")) {
        add(row("sex_type", "plants dioecious", "dioecious", raw = x))
      }
      add(cat_rows("flower_perianth_symmetry", lx))
      if (str_detect(lx, "fragrant|scented|sweet-smelling")) {
        add(cat_rows("flower_scent_production", lx))
      }
      add(merism_rows(x))
      lc <- str_remove(lx, marks_re)
      lc <- str_remove(lc, "^((male|female|bisexual) )?flowers? ")
      if (perianth_colour_ok(lc) && !str_detect(lc, "\\d|merous")) {
        add(mut(cat_rows("flower_colour", lc), trait_value_raw = x))
      }
    },
    pedicels = if (so %in% c("flowers", "inflorescences")) {
      l <- grab(x, "long")
      if (!is.na(l) && !str_detect(lx, "in fruit")) {
        add(num_rows("pedicel_length", l, cq_text = x))
      }
    },
    `calyx lobes` = if (so == "flowers") {
      l <- if (is.null(grab_dims(x))) grab(x, "long") else NA
      if (!is.null(grab_dims(x))) {
        add(dim_rows(
          c("flower_sepal_length", "flower_sepal_width"),
          x,
          em = "calyx lobe"
        ))
      } else if (!is.na(l)) {
        add(num_rows("flower_sepal_length", l, em = "calyx lobe", cq_text = x))
      }
    },
    # "calyx ..., lobes triangular, 0.6–1 mm long": the lobes' own chunk
    calyx = if (so == "flowers" && str_detect(lx, "^lobes\\b")) {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("flower_sepal_length", l, em = "calyx lobe", cq_text = x))
      }
    },
    petals = if (so == "flowers") {
      lc <- str_remove(str_remove(lx, marks_re), "^petals? ")
      if (perianth_colour_ok(lc) && !str_detect(lc, "\\d")) {
        add(mut(
          cat_rows("flower_colour", lc, em = "petals"),
          trait_value_raw = x
        ))
      }
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("flower_petal_length", "flower_petal_width"), x))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) add(num_rows("flower_petal_length", l, cq_text = x))
      }
    },
    stamens = if (so == "flowers") {
      st <- str_to_lower(cl$sent_text)
      fert <- str_match(
        lx,
        paste0("^fertile stamens? (one|", cnt, ")(?![\\d.–]|\\s?(mm|cm))")
      )
      if (!is.na(fert[1, 1])) {
        add(count_rows(
          "flower_fertile_stamens_count",
          x,
          if (fert[1, 2] == "one") "1" else fert[1, 2]
        ))
      } else if (!str_detect(st, "fertile|sterile|staminod|imperfect|abort")) {
        m <- str_match(
          lx,
          paste0(
            "^stamens? (c\\. ?)?(",
            cnt,
            ")(?![\\d.–]|\\s?(mm|cm|×|or |to ))"
          )
        )
        if (!is.na(m[1, 1])) {
          add(count_rows(
            "flower_fertile_stamens_count",
            x,
            paste0(coalesce(m[1, 2], ""), m[1, 3])
          ))
        }
      }
      l <- coalesce(
        grab(x, "long"),
        str_extract(lx, paste0("(?<=^stamens? )", rng, "\\s?mm$"))
      )
      if (!is.na(l) && (str_detect(lx, "^stamens?") || !cl$named)) {
        add(num_rows("flower_stamen_length", l, cq_text = x))
      }
    },
    anthers = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_anther_length", l, cq_text = x))
    },
    filaments = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_filament_length", l, cq_text = x))
    },
    style = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l) && str_detect(lx, "^styles?\\b")) {
        add(num_rows("flower_style_length", l, cq_text = x))
      }
    },
    ovary = if (so == "flowers" || cl$rank_ %in% c("family", "genus")) {
      if (!str_detect(lp, "appearing|male flower")) {
        add(cat_rows("flower_ovary_position", lx))
      }
    },
    fruits = if (so == "fruits" && !str_detect(lp, "\\((immature|young)\\)")) {
      sx <- str_remove(lx, "^fruits? ")
      if (str_detect(sx, "^an? ")) {
        add(cat_rows("fruit_type", sx))
      }
      if (
        !str_detect(sx, "\\d|^(solitary|usually|mostly|often|edible)") &&
          !dried &&
          is.na(ripe_colour_text(sx))
      ) {
        add(cat_rows("fruit_shape", sx))
      }
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("fruit_length", "fruit_width"), x))
      } else if (!is.na(grab(x, "long"))) {
        add(num_rows("fruit_length", grab(x, "long"), cq_text = x))
      } else {
        d <- grab(x, "(in )?(diam(eter|\\.)?|across)")
        if (!is.na(d)) {
          add(num_rows(
            "fruit_width",
            str_remove(d, "\\s?(in )?(diam|across).*"),
            notes = "Fruit diameter scored as fruit_width.",
            cq_text = x
          ))
        }
      }
      rc <- ripe_colour_text(lx)
      if (!is.na(rc)) {
        add(mut(cat_rows("fruit_colour", rc), trait_value_raw = x))
      }
      if (
        !dried &&
          str_detect(hair_core(sx), hairs_only) &&
          !str_detect(lp, change_re)
      ) {
        add(cat_rows("fruit_surface_hairs", hair_core(sx)))
      }
      if (
        !dried && str_detect(lx, fruit_texture_re) && !str_detect(lx, " or ")
      ) {
        add(cat_rows("fruit_surface_texture", lx))
      }
    }
  )
  out <- bind_rows(acc$rows())
  # "Flowers (only immature male flowers seen)": sizes are not adult sizes
  if (nrow(out) && str_detect(str_to_lower(cl$sent_text), "only immature")) {
    out <- out |> filter(coalesce(unit, "") %notin% c("mm", "cm", "m"))
  }
  if (!nrow(out)) {
    return(NULL)
  }
  # "Male flowers ...", "Flowers (only male seen) ...": one sex
  st <- str_to_lower(cl$sent_text)
  sex <- coalesce(
    str_match(st, "^(male|female) (flowers?|inflorescences?)")[, 2],
    str_match(st, "^(?:flowers|inflorescences) \\(only (male|female) seen\\)")[,
      2
    ]
  )
  if (!is.na(sex) && so %in% c("flowers", "inflorescences")) {
    out <- out |>
      mutate(
        entity_measured = str_squish(paste(
          paste(sex, if (so == "flowers") "flower" else "inflorescence"),
          coalesce(entity_measured, "")
        ))
      )
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

# Leaflet number of a compound leaf: "each with 4–8 pairs of leaflets", "each
# with 1–21 leaflets", "lateral leaflets up to 9 pairs"
leaflet_counts <- function(x) {
  lx <- str_to_lower(x)
  lx0 <- str_remove_all(lx, "\\((?![–\\d])[^)]*\\)")
  m <- str_match(
    lx0,
    paste0(
      "(?:each |with |^leaflets )(?:usually |often )?(?:with )?(",
      cnt,
      ") pairs? of [a-z ]*leaflets|^leaflets [a-z ]*?(",
      cnt,
      ") pairs\\b|lateral leaflets (?:up )?(to ",
      cnt,
      ") pairs\\b"
    )
  )
  if (!is.na(m[1, 1])) {
    v <- coalesce(m[1, 2], m[1, 3], m[1, 4])
    return(count_rows(
      "leaflet_count",
      x,
      v,
      unit = "pairs",
      notes = pairs_note
    ))
  }
  m <- str_match(
    lx0,
    paste0("(?:each (?:usually |often )?with )(", cnt, ") leaflets\\b")
  )
  if (!is.na(m[1, 1])) {
    return(count_rows("leaflet_count", x, m[1, 2]))
  }
  NULL
}

# Leaf (leaflet) hairs per surface: the first piece of the leaf sentence and
# any "upper surface ..." / "lower surface ..." piece. Hairy when a surface is
# hairy; glabrous when the leaf is glabrous or both surfaces are; nothing for
# alternatives, changes with age, or hairs confined to veins or domatia.
leaf_hairs <- function(pieces, em) {
  lp <- str_to_lower(pieces)
  lp <- lp[
    str_detect(lp, "^(leaves|leaflets?)\\b") &
      seq_along(lp) == 1 |
      str_detect(lp, "^(upper|lower) (leaf |leaflet )?surfaces?\\b")
  ]
  if (!length(lp)) {
    return(NULL)
  }
  ch <- unlist(map(lp, \(p) str_to_lower(flora_split_pieces(p, ","))))
  ch <- str_remove(ch, "^(leaves|leaflets?) ")
  h <- ch[str_detect(ch, paste0("glabr|", hair_re))]
  if (
    !length(h) ||
      any(str_detect(
        h,
        paste0(
          "glabr[a-z]* (or|to) |(",
          hair_re,
          ")[a-z]* (or|to) [a-z -]*glabr|",
          change_re,
          "|except|midrib|vein|domatia|margin|petiole|base|when|dry|",
          "^or |\\bbut\\b|usually|sometimes|rarely|often|almost|subglabrous|",
          "mostly|only"
        )
      )) ||
      any(hedged(pieces))
  ) {
    return(NULL)
  }
  hairy <- str_detect(h, hair_re) & !str_detect(h, "^glabrous\\b")
  raw <- paste(pieces[str_to_lower(pieces) %in% lp], collapse = "; ")
  if (any(hairy)) {
    return(row("leaf_hairs_adult_leaves", "hairy", em = em, raw = raw))
  }
  surf <- str_match(lp, "^(upper|lower)")[, 2]
  whole <- any(str_detect(h, "^glabrous$") & is.na(surf[1]))
  both <- any(str_detect(h, "both (sides|surfaces)")) ||
    all(c("upper", "lower") %in% surf) ||
    (any(str_detect(h, "above")) && any(str_detect(h, "below|beneath")))
  if (whole || both) {
    row("leaf_hairs_adult_leaves", "glabrous", em = em, raw = raw)
  } else {
    NULL
  }
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?", unit_re)) ~ "size",
    str_detect(lx, "glands?\\b|papill") ~ "glands",
    str_detect(lx, paste0("glabr|scale|", hair_re)) ~ "indumentum",
    str_detect(lx, "spin|prickl|thorn") ~ "armature",
    str_detect(
      lx,
      "coriaceous|chartaceous|membran|woody|fleshy|corky|laminated|granular|fibrous|bony|hard"
    ) ~ "texture",
    str_detect(lx, "vein|venation|reticulat|scalariform") ~ "venation",
    str_detect(lx, "caducous|persistent|deciduous") ~ "persistence",
    str_detect(lx, "connate|united|free|adnate|fused") ~ "fusion",
    str_detect(lx, "\\d") ~ "count",
    str_detect(
      lx,
      "\\b(white|yellow|green|brown|red|black|grey|purple|orange|pink|cream|violet|lilac)"
    ) ~ "colour",
    TRUE ~ "description"
  )
}

rare_q <- c(
  "sometimes",
  "rarely",
  "occasionally",
  "very rarely",
  "less often",
  "more rarely",
  "less commonly"
)

parse_description <- function(p, score = TRUE) {
  text <- prep(p$text)
  cl <- split_clauses(text, p$first_par)
  if (!nrow(cl)) {
    return(NULL)
  }
  cl$id <- seq_len(nrow(cl))
  cl$rank_ <- p$rank
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    if (!score) {
      return(NULL)
    }
    r <- score_chunk(as.list(cl[i, ]))
    # an inherited-organ chunk gives a number only when it starts with one
    if (
      !is.null(r) &&
        !cl$named[i] &&
        !str_detect(
          str_to_lower(cl$text[i]),
          paste0(
            "^((males?|females?) (usually )?)?((",
            paste(rare_q, collapse = "|"),
            ") )?((up )?to |c\\. ?)?[\\d(]"
          )
        )
    ) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    r
  })
  cl$hair_done <- FALSE
  if (score) {
    for (s in unique(cl$sentence[cl$sent_organ %in% c("leaves", "leaflets")])) {
      ids <- cl$id[cl$sentence == s]
      pieces <- unique(cl$piece_text[ids])
      em <- if (cl$sent_organ[ids[1]] == "leaflets") {
        "leaflet"
      } else {
        NA_character_
      }
      h <- leaf_hairs(pieces, em)
      if (!is.null(h)) {
        i <- ids[1]
        cl$rows[[i]] <- bind_rows(cl$rows[[i]], h)
        hair_ids <- ids[
          (cl$piece[ids] == 1 |
            str_detect(str_to_lower(cl$piece_text[ids]), "^(upper|lower) ")) &
            str_detect(str_to_lower(cl$text[ids]), paste0("glabr|", hair_re))
        ]
        cl$hair_done[hair_ids] <- TRUE
      }
    }
  }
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
  # a block with nothing scored (key annotations) keeps a placeholder row
  if (!any(scored)) {
    cl$rows[[1]] <- row("none", NA, raw = NA_character_)
  }
  mapped <- cl |>
    filter(scored | !any(scored) & id == 1) |>
    select(id, sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows) |>
    filter(trait != "none") |>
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
    ungroup()
  # only the first size of a trait in a piece is scored, unless it is a rarer
  # alternative ("Tree to 20 m, rarely to 30 m tall")
  dup_size <- mapped |>
    filter(unit %in% c("mm", "cm", "m"), cq %notin% rare_q) |>
    arrange(id) |>
    group_by(sentence, piece, trait, entity_measured) |>
    filter(id != first(id)) |>
    pull(id)
  mapped <- mapped |>
    filter(!(id %in% dup_size & unit %in% c("mm", "cm", "m"))) |>
    select(-sentence, -piece)
  scored[cl$id %in% dup_size & cl$id %notin% mapped$id] <- FALSE
  unmapped <- cl |>
    filter(!scored, !hair_done) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        case_when(
          organ %in% leaf_parts & sent_organ %in% c("leaves", "leaflets") ~
            paste(
              if_else(sent_organ == "leaflets", "leaflet", "leaf"),
              str_replace(organ, "lamina", "blade")
            ),
          organ == "wings" ~ "fruit wing",
          organ == "stalks" & sent_organ == "fruits" ~ "fruit stalk",
          organ %in%
            c("calyx lobes", "calyx", "petals", "stamens") &
            str_detect(str_to_lower(sent_text), "^(male|female) ") ~
            paste(
              str_extract(str_to_lower(sent_text), "^(male|female)"),
              "flower",
              organ
            ),
          TRUE ~ organ
        ),
        character_of(text),
        case_when(
          hedged(text) ~ "hedged",
          str_detect(text, "\\b[A-Z]\\. [a-z]{4,}\\b") ~ "names another taxon",
          str_detect(str_to_lower(text), dry_re) ~
            "colour or surface on drying (herbarium)",
          organ == "wings" ~
            "enlarged persistent petals or calyx lobes (fruit wings); candidate trait",
          organ ==
            "hypocarp" ~ "fleshy hypocarp (calyx and floral axis); candidate trait",
          organ == "stalks" & sent_organ == "fruits" ~
            "candidate fruit_pedicel_length",
          organ == "lateral veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          str_detect(str_to_lower(piece_text), "\\((immature|young)\\)") ~
            "immature fruit",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped |> select(-id), unmapped) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions ------------------------------------------------------------------

desc_paras <- paras |>
  filter(
    section == "Description",
    rank %in% c("family", "genus", "species")
  ) |>
  group_by(block) |>
  mutate(first_par = row_number() == 1) |>
  ungroup() |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(
    desc_paras[i, ],
    score = desc_paras$block[i] %notin% key_only
  )
})

# A size range printed with min > max (Gluta macrocarpa leaves "7.5–2 × 2.5–5
# cm") is a source error: that size goes unmapped (Kochummen_1996 question 6).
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
        "range printed with minimum above maximum (Kochummen_1996 question 6)"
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
  distinct()

# Higher-rank statements the scorers do not read, by hand. raw is the chunk
# text as split, so the matching unmapped chunk is dropped.
hh <- function(block, trait, raw, value, cq = NA, em = NA_character_, page) {
  tibble(
    block = block,
    rank = if (block == "Anacardiaceae") "family" else "genus",
    trait = trait,
    trait_value_raw = raw,
    trait_value = str_replace_all(value, "_", " "),
    trait_value_clean = value,
    value_type = "mode",
    cq = cq,
    entity_measured = em,
    source_section = "Description",
    pdf_page = as.integer(page),
    printed_page = as.integer(page) - 6L
  )
}
higher_hand <- bind_rows(
  hh("Anacardiaceae", "fruit_type", "Fruit a drupe", "drupe", page = 8),
  hh(
    "Bouea",
    "flower_structural_sex_type",
    "Flowers male and bisexual",
    "unisexual bisexual",
    page = 11
  ),
  hh(
    "Mangifera",
    "flower_structural_sex_type",
    "Flowers bisexual or male",
    "unisexual bisexual",
    page = 38
  ),
  hh(
    "Drimycarpus",
    "flower_ovary_position",
    "ovary inferior",
    "inferior",
    page = 26
  ),
  hh(
    "Buchanania",
    "seedling_germination_location",
    "germination epigeal",
    "epigeal",
    page = 15
  ),
  hh(
    "Dracontomelon",
    "seedling_germination_location",
    "germination epigeal",
    "epigeal",
    page = 23
  ),
  hh(
    "Gluta",
    "seedling_germination_location",
    "germination hypogeal",
    "hypogeal",
    page = 29
  ),
  hh(
    "Pentaspadon",
    "seedling_germination_location",
    "germination epigeal",
    "epigeal",
    page = 71
  )
) |>
  mutate(notes = NA_character_)
own <- own |>
  filter(
    !(rank %in%
      c("family", "genus") &
      is.na(trait) &
      paste(block, trait_value_raw) %in%
        paste(higher_hand$block, higher_hand$trait_value_raw))
  ) |>
  bind_rows(higher_hand)

# ---- later sections ----------------------------------------------------------------

later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature"),
    rank %in% c("family", "genus", "species", "variety")
  ) |>
  mutate(sentence = map(text, \(t) flora_split_sentences(t))) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
  unnest(sentence) |>
  mutate(sentence = str_squish(sentence)) |>
  filter(sentence != "")

months <- month.name
month_re <- paste(months, collapse = "|")
pheno_part <- function(s, what) {
  re <- if (what == "flower") {
    "(?i)\\bflower(ing|s|ed)?( and fruiting)?\\b(?:(?!fruit)[^;.])*"
  } else {
    "(?i)\\bfruit(ing|s|ed)?\\b[^;.]*"
  }
  str_extract(s, re)
}
pheno <- later |>
  filter(section == "Ecology", rank %in% c("species", "variety")) |>
  mutate(
    sentence = flora_norm(sentence),
    flower = map_chr(sentence, pheno_part, "flower"),
    fruit = map_chr(sentence, pheno_part, "fruit")
  ) |>
  pivot_longer(c(flower, fruit), names_to = "what", values_to = "part") |>
  filter(
    !is.na(part),
    str_detect(part, paste0(month_re, "|throughout the year")),
    !hedged(part)
  ) |>
  mutate(value = map_chr(part, flora_calendar))
pheno_rows <- bind_rows(
  pheno,
  pheno |>
    filter(what == "flower", str_detect(part, "(?i)^flowering and fruiting")) |>
    mutate(what = "fruit")
) |>
  distinct(block, rank, what, value, .keep_all = TRUE) |>
  transmute(
    block,
    rank,
    trait = if_else(what == "flower", "flowering_time", "fruiting_time"),
    cq = NA_character_,
    trait_value_raw = sentence,
    trait_value = str_squish(str_remove(
      part,
      "(?i)^(flowering|fruiting|flowers|fruits)( and (flowering|fruiting))?( [a-z ]*?)?( in| from| between)?\\s*(?=[A-Z]|throughout)"
    )),
    trait_value_clean = value,
    value_type = "mode",
    notes = if_else(
      value == strrep("y", 12),
      "Months as printed: 'throughout the year' scored as every month.",
      "Months as printed; from herbarium collections."
    ),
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

taxa <- paras |>
  filter(rank %in% c("species", "variety")) |>
  distinct(block, rank, status) |>
  mutate(
    genus = word(block, 1),
    species = word(block, 1, 2),
    has_description = block %in% desc_paras$block
  )
members <- taxa |>
  filter((has_description & block %notin% key_only) | rank != "species") |>
  transmute(block, genus, group = NA_character_, species, rank)

# Family and genus statements tied to named genera or to part of the group
# ("in some species", "(Gluta spp.)", "Mangifera") hold for those taxa only.
gen_named <- paste0(
  "\\b(",
  gen_re,
  "|Pegia|Anacardium|Spondias)\\b|\\bspecies\\b|\\bspp\\b|\\bsome\\b|\\bfew\\b|",
  "\\b[A-Z]\\. [a-z]{4,}"
)
higher <- own |>
  filter(
    rank %in% c("family", "genus"),
    block %notin% key_only,
    !str_detect(coalesce(trait_value_raw, ""), gen_named),
    !str_detect(coalesce(piece_text, ""), gen_named)
  )
copied <- flora_copy_down(
  higher_rows = higher,
  own_rows = own,
  members = members |> filter(rank == "species")
)
rejected <- attr(copied, "rejected")
# "Inflorescences and flowers unknown", "Flowers (only male seen)", "Fruits
# unknown" block copy-down of those organs
unknown <- own |>
  filter(
    rank == "species",
    str_detect(
      trait_value_raw,
      "(?i)^(inflorescences and )?flowers unknown|^fruits unknown|only male seen"
    )
  ) |>
  transmute(
    block,
    what = case_when(
      str_detect(trait_value_raw, "(?i)only male seen") ~ "female",
      str_detect(trait_value_raw, "(?i)^fruits") ~ "fruit",
      TRUE ~ "flower"
    )
  ) |>
  distinct()
flower_traits <- "^(flower_|inflorescence_|sex_type|pedicel)"
fruit_traits <- "^(fruit_|seed|seedling)"
blocked <- function(d) {
  d |>
    left_join(unknown, by = "block", relationship = "many-to-many") |>
    filter(
      is.na(what) |
        !(what == "flower" &
          str_detect(trait, flower_traits) |
          what == "fruit" & str_detect(trait, fruit_traits) |
          what == "female" &
            str_detect(coalesce(entity_measured, ""), "^female"))
    ) |>
    select(-what) |>
    distinct()
}
copied <- blocked(copied)

inherited <- flora_inherit_infraspecific(
  own_rows = bind_rows(
    own,
    copied |> left_join(taxa |> select(block, rank), by = "block")
  ) |>
    filter(rank %in% c("species", "variety")),
  members = members
) |>
  select(-any_of("rank"))

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))
# an Ecology sentence scored by hand is not also kept unmapped
later_unmapped <- later_unmapped |>
  filter(
    paste(block, trait_value_raw) %notin%
      paste(manual$taxon_name, manual$trait_value_raw)
  )

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  inherited,
  pheno_rows |> mutate(rank_scored_from = NA_character_),
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-any_of(c("piece_text", "rank", "piece_qualified", "single_term"))) |>
  left_join(
    bind_rows(
      taxa |> select(block, taxon_rank = rank),
      paras |>
        filter(rank %in% c("family", "genus")) |>
        distinct(block, taxon_rank = rank)
    ),
    by = "block"
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # a TFSS species description describes the taxon in Sabah and Sarawak;
    # copied values and the two introduced Mangifera species have none
    population_region = if_else(
      taxon_rank %in%
        c("species", "variety") &
        is.na(rank_scored_from) &
        !is.na(trait) &
        block %notin% cultivated,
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
    notes = if_else(
      block %in% cultivated & !is.na(trait),
      str_squish(paste(coalesce(notes, ""), cultivated_note)),
      notes
    ),
    source_id = NA_character_
  ) |>
  bind_rows(manual)

out <- out |>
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
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
flags <- taxa |>
  left_join(n_mapped, by = c("block" = "taxon_name")) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = case_when(
      block %in% cultivated ~ "cultivated",
      block %in% key_only ~ "key annotation",
      TRUE ~ status
    ),
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      block %in% cultivated ~
        "Introduced, known only in cultivation; described inside the key to Mangifera species (pp. 34--35); scored like a native species with a blank population_region (Kochummen_1996 question 1).",
      block == "Rhus borneensis" ~
        "Described only inside the key to Rhus species (p. 70); habit scored by hand (raw/manual_rows.csv), the rest unmapped (Kochummen_1996 question 1).",
      block %in% sole_species ~
        "Only species of its genus in Sabah and Sarawak; heading unnumbered.",
      rank == "variety" ~
        "Variety in the key to varieties with nomenclature and distribution only; species values inherited.",
      block %in% unknown$block ~
        "Flowers or fruits unknown (or female flowers not seen): no values for those organs copied down.",
      TRUE ~ ""
    )
  ) |>
  bind_rows(tibble(
    taxon_name = c("Pegia", "Pegia sarmentosa"),
    taxon_rank = c("genus", "species"),
    status = "key annotation",
    n_mapped_rows = c(
      n_mapped$n_mapped_rows[n_mapped$taxon_name == "Pegia"],
      0L
    ),
    flag = c(
      "Woody-climber genus described only as an annotation in the key to genera (p. 4); habit scored by hand at genus rank (raw/manual_rows.csv), the annotation unmapped.",
      "Named in the Pegia key annotation (p. 4) as the one Bornean species, recorded from Sabah; no description; the genus habit is not copied to it (standing rule)."
    )
  ))
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
