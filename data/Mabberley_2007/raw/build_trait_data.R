# Mabberley_2007: extract traits from the Tree Flora of Sabah and Sarawak
# Meliaceae treatment (D.J. Mabberley & C.M. Pannell, with J.M. Edmonds & A.M.
# Sing, 2007, TFSS vol. 6: 17--218). Input is the PDF text layer
# (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Mabberley_2007/raw/trait_data.csv      mapped and unmapped records
#   data/Mabberley_2007/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Mabberley_2007/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Ng_2002 and Hou_2000: each description is split into
# sentences (one organ each), ";" pieces and "," chunks. A chunk takes the
# organ it starts with, else the organ of its piece or sentence. Every chunk
# that scores nothing stays as an unmapped row. Later sections are kept one
# sentence per row. Keys and figure captions are not read. Names as printed.
#
# Meliaceae specifics:
# - Compound leaves (Hou_2000 rules): the leaf piece is the whole leaf
#   (leaf_length with entity_measured = compound leaf); "lateral leaflets 3–5
#   on each side of rachis" is leaflet_count in unit pairs with
#   entity_measured = lateral leaflets (Mabberley_2007 question 1); the
#   "blades" piece is the leaflet (leaflet_length / leaflet_width; shape, base
#   and apex on the leaf traits with entity_measured = leaflet). Simple
#   (unifoliolate) leaves are scored on the leaf traits.
# - Indumentum: hairs (simple, bifid, stellate) are hairs; peltate and
#   stellate scales are not (no level; Mabberley_2007 question 2).
# - Petal (or corolla lobe) number is scored as flower_perianth_merism
#   (Mabberley_2007 question 3); anther number as flower_fertile_stamens_count
#   (one stamen per anther of the staminal tube); ovary locules as carpels
#   (placentation axile); calyx lobe length as flower_sepal_length with
#   entity_measured = calyx lobe.
# - Subspecies described inside a key to subspecies are scored at subspecies
#   rank and inherit silent traits from the species (after Ng_2002 question 1;
#   Mabberley_2007 question 4). A single subspecies in the region carries the
#   description at subspecies rank.
# - Genus descriptions are scored with the species scorers and reviewed: rows
#   that do not hold for the genus are dropped (genus_drop below). The family
#   description gives only alternatives; one row (radial symmetry) is scored by
#   hand.
# - Planted genera described only in the key to genera (Melia, Swietenia,
#   Khaya, Cedrela) and the planted Azadirachta indica (key to Azadirachta)
#   get their habit by hand in raw/manual_rows.csv; incompletely known species
#   are not scored.
suppressPackageStartupMessages(library(tidyverse))
source("data/Mabberley_2007/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Mabberley_2007"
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

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    str_replace_all("\\(\\s?[-–]\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    str_replace_all("\\babout (?=\\d)", "c. ") |>
    str_replace_all(
      "\\bone (?=(collateral |superposed )?(ovule|seed|locule))",
      "1 "
    ) |>
    # counts: "(2 or)3–6" -> "(2–)3–6", "3–5 (or 6)" -> "3–5(–6)",
    # "6 or 7" -> "6–7" (not before a unit)
    str_replace_all("\\((\\d+) or\\)\\s?(?=\\d)", "(\\1–)") |>
    # "2- or 3-locular" -> "2–3-locular"
    str_replace_all("\\b(\\d+)- or (\\d+)-(?=[a-z])", "\\1–\\2-") |>
    str_replace_all(
      "(?<=\\d)\\s?\\(or (?:rarely |sometimes |occasionally )?(\\d+)\\)",
      "(–\\1)"
    ) |>
    str_replace_all(
      "(?<![\\d.–])(\\d+) or (\\d+)(?![\\d.]|\\s?(mm|cm|m)\\b|-)",
      "\\1–\\2"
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
  str_detect(
    x,
    paste0(flora_hedge_re, "|\\(\\?|\\?\\)|\\?[a-z]|more-or-less|suggest")
  )
}
qualifier <- \(x) str_match(x, flora_qual_re)[, 2]
hair_re <- paste0(
  "pubescen|puberul|tomentose|tomentum|tomentell|hairy|hairs?\\b|hirsute|",
  "pilose|villous|villose|sericeous|velutinous|velvety|woolly|setose|",
  "strigose|hispid|lanate|floccose|trichomes"
)
scale_re <- "scales?\\b|lepidote"
dry_re <- "\\bdr(y|ying|ied)\\b|in herbarium"
change_re <- paste0(
  "glabrescent|caducous|deciduous|when young|initially|becoming|at first|",
  "young|unripe|immature|with age|older|later"
)
colour_re <- paste0(
  "\\b(white|whitish|yellow|yellowish|green|greenish|brown|brownish|red|",
  "reddish|black|blackish|grey|greyish|purple|purplish|orange|cream|creamy|",
  "pink|pinkish|claret|violet|maroon|crimson|scarlet)"
)
negative <- \(x) {
  str_detect(
    x,
    "\\b(without|not|no|never|absent|lacking)\\b|\\bnon-|\\bex-?arillate"
  )
}
glabrescent_re <- "glabresc|glabr[a-z]* (with age|when (mature|old))|becoming (more or less |\\w+ )?glabr|caducous|deciduous|soon glabr"

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ            , ~re                                                                                              ,
  "unknown"         , "^((male|female) )?(flowers?|fruits?|inflorescences?)( and [a-z ]+)? (unknown|not (seen|known))" ,
  "bark"            , "^(outer |inner )?bark\\b|^slash\\b"                                                             ,
  "sapwood"         , "^(sapwood|heartwood|wood)\\b"                                                                   ,
  "twigs"           , "^((young|ultimate|leafy|apical) )?(twigs?|shoots?|branchlets?|branches)\\b"                     ,
  "buds"            , "^((apical|terminal|leaf) )?buds?\\b|^bud scales"                                                ,
  "indumentum"      , "^indumentum\\b|^all (foliage|parts)"                                                            ,
  "leaves"          , "^leaves\\b|^leaf\\b"                                                                            ,
  "leaflets"        , "^(lateral )?leaflets?\\b"                                                                       ,
  "infructescences" , "^(infructescences?|fruiting (rachis|inflorescences?|axes))\\b"                                  ,
  "inflorescences"  , "^((male|female) )?(inflorescences?|thyrses?)\\b"                                                ,
  "flowers"         , "^((male|female|bisexual|staminate|pistillate) )?flowers?\\b"                                    ,
  "fruits"          , "^fruits?\\b"                                                                                    ,
  "seeds"           , "^seeds?\\b"                                                                                     ,
  "germination"     , "^(germination|eophylls|seedlings?)\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                                          ,
  "bole"                 , "^((clear|main) )?(bole|trunk)s?\\b"                         ,
  "buttresses"           , "^(l-shaped |small )?buttress"                               ,
  "crown"                , "^crown\\b"                                                  ,
  "inner bark"           , "^inner bark\\b"                                             ,
  "latex"                , "^(latex|exudate|sap)\\b"                                    ,
  "petiole"              , "^petioles?\\b"                                              ,
  "rachis"               , "^(leaf )?rach(is|ises)\\b"                                  ,
  "lateral leaflets"     , "^(lateral (leaflets?|ones)|leaflets? [\\d(]|with [\\d(])"   ,
  "leaflets"             , "^leaflets?\\b"                                              ,
  "blades"               , "^(leaflet )?blades?\\b|^lamina"                             ,
  "base"                 , "^(leaflet )?bases?\\b"                                      ,
  "margin"               , "^margins?\\b"                                               ,
  "apex"                 , "^(apex|apices)\\b"                                          ,
  "acumen"               , "^acumen\\b"                                                 ,
  "midrib"               , "^midribs?\\b"                                               ,
  "lateral veins"        , "^(lateral|main lateral|secondary) veins?\\b|^veins?\\b"     ,
  "intercostal venation" , "^(intercostal|tertiary|reticulate|fine) (venation|veins)"   ,
  "petiolules"           , "^petiolules?\\b"                                            ,
  "males"                , "^males?\\b"                                                 ,
  "females"              , "^females?\\b"                                               ,
  "pedicels"             , "^pedicels?\\b"                                              ,
  "bracts"               , "^(bracts?|bracteoles?)\\b"                                  ,
  "calyx lobes"          , "^calyx lobes?\\b"                                           ,
  "calyx"                , "^calyx\\b"                                                  ,
  "sepals"               , "^sepals?\\b"                                                ,
  "corolla"              , "^corolla\\b"                                                ,
  "petals"               , "^petals?\\b"                                                ,
  "staminal tube"        , "^(staminal tube|androecium|androgynophore|tube)\\b"         ,
  "stamens"              , "^stamens?\\b"                                               ,
  "antherodes"           , "^antherodes?\\b"                                            ,
  "anthers"              , "^anthers?\\b"                                               ,
  "filaments"            , "^filaments?\\b"                                             ,
  "disc"                 , "^(nectary )?disc\\b"                                        ,
  "ovary"                , "^ovary\\b"                                                  ,
  "locules"              , "^locules?\\b"                                               ,
  "ovules"               , "^((each (locule )?)?(containing|with) [\\d(]|ovules?\\b)"   ,
  "stigma"               , "^(stigma|stylehead)s?\\b"                                   ,
  "style"                , "^styles?\\b"                                                ,
  "hilum"                , "^hil(um|a)\\b"                                              ,
  "pericarp"             , "^(inner |outer |innermost )?(pericarp|valves?|endocarp)\\b" ,
  "aril"                 , "^(aril|sarcotesta)\\b"                                      ,
  "testa"                , "^testa\\b"                                                  ,
  "seed body"            , "^seed body\\b"                                              ,
  "stipe"                , "^(stipes?|stalks?)\\b|^columella\\b"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}
leaf_parts <- c(
  "blades",
  "base",
  "margin",
  "apex",
  "acumen",
  "midrib",
  "lateral veins",
  "intercostal venation",
  "petiolules",
  "petiole",
  "rachis",
  "lateral leaflets",
  "leaflets"
)

split_clauses <- function(text, first_par = TRUE) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1 && first_par) "habit" else match_organ(s, sent_organs)
    if (is.na(s_org)) {
      s_org <- str_to_lower(word(s, 1)) |> str_remove("[^a-z]+$")
    }
    # "Flowers: pedicels ...", "Leaflets: blades ...": the label names the
    # sentence organ; the part after it is labelled by its own word
    s_body <- str_remove(s, "^[A-Za-z ]+:\\s")
    pieces <- flora_split_pieces(s_body, ";")
    in_leaf <- s_org %in% c("leaves", "leaflets")
    parts <- if (in_leaf) {
      part_organs
    } else {
      part_organs[part_organs$organ %notin% leaf_parts, ]
    }
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- match_organ(pieces[pi], parts)
      if (is.na(p_org)) {
        p_org <- s_org
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      chunk_rows <- vector("list", length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- if (ci == 1) p_org else match_organ(chunks[ci], parts)
        # "each locule containing 0–1 seed" in a fruit sentence is an aside
        if (
          ci > 1 &&
            c_org %in% c("ovules", "locules") &&
            s_org %in% c("fruits", "seeds", "infructescences")
        ) {
          c_org <- NA_character_
        }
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

texture_only <- "^((leaflets?|blades?|leaves) )?((very |thinly |thickly |rather |somewhat )?(membranaceous|membranous|chartaceous|subcoriaceous|coriaceous|thin|thick)( to | or |[ -]|$))+$"
fruit_texture_re <- "ribbed|ridged|furrowed|grooved|tubercul|warty|smooth|wrinkled|rugose|rugulose|lenticellate|pustular"

# Hair state of one clause: "hairy", "glabrous" or NA. Scales are not hairs;
# alternatives, changes with age and qualified states are not scored.
hair_state <- function(x) {
  lx <- str_to_lower(flora_drop_asides(x))
  if (hedged(lx) || str_detect(lx, change_re) || str_detect(lx, dry_re)) {
    return(NA_character_)
  }
  hairs <- str_detect(lx, hair_re)
  glab <- str_detect(lx, "(?<!sub)glabrous\\b")
  # "scales or hairs": either indumentum
  if (
    hairs &&
      str_detect(lx, "glabr") ||
      hairs && str_detect(lx, scale_re) && str_detect(lx, "\\bor\\b")
  ) {
    return(NA_character_)
  }
  if (str_detect(lx, "\\b(sometimes|rarely|occasionally|usually|often)\\b")) {
    return(NA_character_)
  }
  if (hairs) {
    return("hairy")
  }
  if (glab && !str_detect(lx, scale_re)) {
    return("glabrous")
  }
  NA_character_
}

# Leaf indumentum, read per chunk of a leaf or leaflet piece (Turner_2014
# rule): hairy when a surface is hairy, glabrous when only glabrous surfaces
# are named. Not scored: hairs named only on the midrib or veins, scales (no
# hair level), "hairs simple" (hair type), subglabrous, alternatives and
# changes with age.
leaf_hair_state <- function(x) {
  lx <- str_to_lower(flora_drop_asides(x))
  if (str_detect(lx, "^hairs |pseudogemmul|petiol|rachis|\\bbuds?\\b|except")) {
    return(NA_character_)
  }
  vein_only <- str_detect(
    lx,
    "\\bon (the )?([a-z]+ )?(midrib|(lateral )?veins)"
  ) &&
    !str_detect(
      lx,
      "especially on|rest of|elsewhere|lamina|blade|and (a )?(few|sparsely|scattered|numerous)"
    )
  if (vein_only) {
    return(NA_character_)
  }
  hair_state(lx)
}

# Lateral leaflets on each side of the rachis: "lateral leaflets 9–12(–17) on
# each side of rachis", "lateral ones (1–)2–4(–7) on each side", "with 3–5(–6)
# leaflets on each side", "leaflets 1–3 on each side".
leaflet_counts <- function(x) {
  lx <- str_to_lower(flora_drop_asides(x))
  m <- str_match(
    lx,
    paste0(
      "(?:(?:leaflets?|lateral ones|with)[a-z ]*?\\s|^)((?:to |c\\. )?",
      cnt,
      ")(?: [a-z]+)*? on each side of (?:the )?rach"
    )
  )
  if (
    is.na(m[1, 1]) ||
      str_detect(lx, "\\bor more|more than|many|young|juvenile|seedling")
  ) {
    return(NULL)
  }
  v <- str_replace(m[1, 2], "^to ", "to ")
  count_rows(
    "leaflet_count",
    x,
    v,
    em = "lateral leaflets",
    unit = "pairs",
    notes = "Lateral leaflets on each side of the rachis, scored as pairs (Mabberley_2007 question 1)."
  )
}

# Merism from the petal number ("petals 4", "petals (3–)4–5", "corolla ...
# divided into 5 lobes"); not from a size
merism <- function(x, em) {
  lx <- str_to_lower(flora_drop_asides(x))
  m <- str_match(
    lx,
    paste0("^petals? (", cnt, ")(?![\\d.–]|\\s?(mm|cm|×))")
  )
  if (is.na(m[1, 1])) {
    m <- str_match(
      lx,
      paste0("into (", cnt, ")(?: [a-z-]+)* lobes\\b")
    )
  }
  if (is.na(m[1, 1])) {
    return(NULL)
  }
  count_rows(
    "flower_perianth_merism",
    x,
    m[1, 2],
    em = em,
    notes = "Petal (or corolla lobe) number scored as merism (Mabberley_2007 question 3)."
  )
}

ripe_colour <- function(lx) {
  if (str_detect(lx, "ripening|turning|becoming")) {
    return(str_extract(lx, "(?<=ripening|turning|becoming) .*$"))
  }
  lx
}

score_chunk <- function(cl) {
  organ <- cl$organ
  x <- cl$text
  lx <- str_to_lower(x)
  so <- coalesce(cl$sent_organ, "")
  lp <- str_to_lower(cl$piece_text)
  if (
    is.na(organ) ||
      hedged(lx) ||
      str_detect(x, "\\b[A-Z]\\. [a-z]{4,}\\b|\\bsubsp\\. [a-z]")
  ) {
    return(NULL)
  }
  dried <- str_detect(lx, dry_re)
  sex <- str_match(
    str_to_lower(cl$sent_text),
    "^(male|female|bisexual) (flowers?|inflorescences?)"
  )[, 2]
  sex_em <- \(what) if (is.na(sex)) what else paste(sex, what)
  compound <- isTRUE(cl$compound)
  acc <- flora_collector()
  add <- acc$add
  # leaflets on each side of the rachis, wherever the chunk sits in the leaf
  # sentence
  if (
    so %in%
      c("leaves", "leaflets") &&
      str_detect(lx, "on each side of (the )?rach")
  ) {
    add(leaflet_counts(x))
  }
  switch(
    organ,
    habit = if (!str_detect(lx, "flower|fruit|reproduc|sterile")) {
      if (cl$piece == 1 && cl$chunk <= 2) {
        pre <- str_remove(
          str_extract(lx, "^[^0-9]*"),
          "\\s*\\b(up to|to|c\\.)\\s*$"
        )
        gf <- cat_rows("plant_growth_form", pre)
        # one form: a commonness word qualifies the size ("Usually a small
        # tree"), not the form
        if (
          !is.null(gf) &&
            nrow(gf) == 1 &&
            !str_detect(gf$trait_value_clean, " ")
        ) {
          gf$cq <- NA_character_
        }
        add(gf)
      }
      add(cat_rows("sex_type", lx))
      h <- grab(x, "(tall|high)\\b")
      if (is.na(h) && cl$piece == 1 && cl$chunk <= 2) {
        h <- str_extract(
          x,
          paste0("\\b(up )?to ", rng, "\\s?m\\b(?!\\s?(diam|thick|out|long))")
        )
      }
      if (!is.na(h) && cl$piece == 1) {
        add(num_rows("plant_height", h, cq_text = x))
      }
      d <- grab(x, "(in )?(diam(eter|\\.)?|dbh)")
      if (!is.na(d)) {
        add(num_rows(
          "plant_diameter_breast_height",
          str_remove(d, "\\s?(in )?(diam|dbh).*"),
          cq_text = x
        ))
      }
    },
    bole = {
      d <- grab(x, "(in )?(diam(eter|\\.)?|dbh)")
      if (!is.na(d)) {
        add(num_rows(
          "plant_diameter_breast_height",
          str_remove(d, "\\s?(in )?(diam|dbh).*"),
          notes = "Bole diameter scored as plant_diameter_breast_height.",
          cq_text = x
        ))
      }
      if (str_detect(lx, "fluted|buttress")) add(cat_rows("stem_base_form", lx))
    },
    buttresses = if (
      cl$chunk == 1 &&
        !negative(lp) &&
        !str_detect(lp, " or not|with or without|if present")
    ) {
      add(row("stem_base_form", "buttressed", cq = qualifier(lx), raw = x))
    },
    bark = if (
      so == "bark" &&
        !dried &&
        !str_detect(
          lx,
          "^inner|aromatic|lenticel|patch|inside|when cut|slash|smell|scent"
        )
    ) {
      add(cat_rows("bark_colour", lx))
      add(cat_rows("bark_texture", lx))
    },
    twigs = if (so == "twigs" && !dried) {
      h <- hair_state(str_remove(
        lx,
        "^((young|ultimate|leafy|apical) )?(twigs?|shoots?|branchlets?) "
      ))
      if (!is.na(h) && !str_detect(lp, glabrescent_re)) {
        add(row("stem_hairs", h, raw = x))
      }
    },
    leaves = if (so == "leaves" && !dried && cl$piece == 1) {
      core <- str_remove(lx, "^leaves ")
      add(cat_rows("leaf_compoundness", core))
      add(cat_rows("leaf_lamina_division", core))
      if (!str_detect(lx, hair_re)) {
        add(cat_rows("leaf_arrangement", core))
        if (!str_detect(core, "leaflet")) {
          add(cat_rows("leaf_phyllotaxis", core))
        }
      }
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows(
          "leaf_length",
          l,
          em = if (compound) "compound leaf" else NA_character_,
          cq_text = x
        ))
      }
      if (!compound && str_detect(core, texture_only)) {
        add(cat_rows("leaf_constitution", core))
      }
    },
    leaflets = if (so %in% c("leaves", "leaflets") && !dried) {
      core <- str_remove(lx, "^(lateral )?leaflets? ")
      if (str_detect(lx, texture_only)) {
        add(cat_rows(
          "leaf_constitution",
          core,
          em = if (compound) "leaflet" else NA_character_
        ))
      }
      # subspecies text: "Leaflets to 40 × 18 cm"
      if (
        so == "leaflets" &&
          cl$piece == 1 &&
          cl$chunk == 1 &&
          !is.null(grab_dims(x))
      ) {
        add(dim_rows(c("leaflet_length", "leaflet_width"), x))
      }
    },
    blades = if (so %in% c("leaves", "leaflets") && !dried) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(
          if (compound) {
            c("leaflet_length", "leaflet_width")
          } else {
            c("leaf_length", "leaf_width")
          },
          x
        ))
      } else if (
        !str_detect(
          lx,
          "\\d|shiny|dull|glossy|above|below|beneath|bullate|surface|that of"
        )
      ) {
        add(cat_rows(
          "leaf_shape",
          str_remove(lx, "^(leaflet )?blades? "),
          em = if (compound) "leaflet" else NA_character_
        ))
      }
    },
    base = if (
      so %in%
        c("leaves", "leaflets") &&
        !dried &&
        !str_detect(lx, "gland|petiol")
    ) {
      add(cat_rows(
        "leaf_base_shape",
        lx,
        em = if (compound) "leaflet" else NA_character_
      ))
    },
    margin = if (so %in% c("leaves", "leaflets") && !dried) {
      add(cat_rows(
        "leaf_margin",
        lx,
        em = if (compound) "leaflet" else NA_character_
      ))
    },
    apex = if (so %in% c("leaves", "leaflets") && !dried) {
      add(cat_rows(
        "leaf_apex_shape",
        lx,
        em = if (compound) "leaflet" else NA_character_
      ))
    },
    petiole = if (so %in% c("leaves", "leaflets") && cl$chunk == 1) {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("petiole_length", l, cq_text = x))
    },
    inflorescences = if (so == "inflorescences") {
      em <- sex_em("inflorescence")
      if (cl$piece == 1) {
        l <- grab(x, "long")
        if (!is.na(l) && !str_detect(lx, "branch|stalk|pedicel|peduncle")) {
          add(num_rows("inflorescence_length", l, em = em, cq_text = x))
        }
        if (
          !(str_detect(lx, "\\bor\\b") &&
            str_detect(
              lx,
              "supra-?axillary|extra-?axillary|ramiflor|cauliflor|bole|trunk|branches|twigs"
            ))
        ) {
          add(cat_rows("inflorescence_type", lx, em = em))
        }
      }
    },
    males = ,
    females = if (so == "inflorescences") {
      em <- paste(str_remove(organ, "s$"), "inflorescence")
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("inflorescence_length", l, em = em, cq_text = x))
      }
    },
    flowers = if (so == "flowers" && cl$piece == 1) {
      em <- sex_em("flower")
      if (!is.null(grab_dims(x)) && !str_detect(lx, "pedicel|bud")) {
        add(dim_rows(c("flower_length", NA), x, em = em))
      } else {
        l <- grab(x, "long")
        d <- grab(x, "(in )?diam(eter|\\.)?")
        if (!is.na(l)) {
          add(num_rows("flower_length", l, em = em, cq_text = x))
        } else if (!is.na(d) && !str_detect(lx, "pedicel|bud")) {
          add(num_rows(
            "flower_diameter",
            str_remove(d, "\\s?(in )?diam.*"),
            em = em,
            cq_text = x
          ))
        }
      }
      add(cat_rows("flower_structural_sex_type", lx))
      add(cat_rows("flower_scent_production", lx, em = em))
      add(cat_rows("sex_type", lx))
    },
    pedicels = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("pedicel_length", l, em = sex_em("flower"), cq_text = x))
      }
    },
    `calyx lobes` = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows(
          "flower_sepal_length",
          l,
          em = sex_em("flower calyx lobe"),
          cq_text = x
        ))
      }
    },
    sepals = if (so == "flowers") {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(
          c("flower_sepal_length", "flower_sepal_width"),
          x,
          em = sex_em("flower")
        ))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) {
          add(num_rows(
            "flower_sepal_length",
            l,
            em = sex_em("flower"),
            cq_text = x
          ))
        }
      }
    },
    corolla = ,
    petals = if (so == "flowers") {
      em <- sex_em("flower")
      if (cl$chunk == 1 || str_detect(lx, "lobes")) {
        add(merism(x, em))
      }
      if (
        str_detect(lx, colour_re) &&
          !str_detect(
            lx,
            "outside|inside|when dry|tinge|tinged|spot|stripe|vein|margin|base|tip|apex|in bud|hairs|scales|trichomes"
          )
      ) {
        add(mut(
          cat_rows(
            "flower_colour",
            str_remove(lx, "^(corolla|petals?) "),
            em = em
          ),
          trait_value_raw = x
        ))
      }
      if (organ == "petals" && !str_detect(lp, "in bud")) {
        if (!is.null(grab_dims(x))) {
          add(dim_rows(
            c("flower_petal_length", "flower_petal_width"),
            x,
            em = em
          ))
        } else {
          l <- grab(x, "long")
          if (!is.na(l)) {
            add(num_rows("flower_petal_length", l, em = em, cq_text = x))
          }
        }
      }
    },
    stamens = ,
    anthers = if (so == "flowers" && !str_detect(lp, "antherode")) {
      em <- sex_em("flower")
      m <- str_match(
        lx,
        paste0(
          "^(?:anthers?|stamens?) (c\\. ?)?(",
          cnt,
          ")(?![\\d.–]|\\s?(mm|cm|×|or |to |whorl))"
        )
      )
      if (!is.na(m[1, 1]) && !str_detect(lp, "\\bin (2|two) whorls\\b")) {
        add(count_rows(
          "flower_fertile_stamens_count",
          x,
          paste0(coalesce(m[1, 2], ""), m[1, 3]),
          em = em,
          notes = if (organ == "anthers") {
            "Anther number scored as stamen number (anthers of the staminal tube)."
          } else {
            NA_character_
          }
        ))
      }
      if (
        organ == "anthers" &&
          !str_detect(
            lx,
            "^(anthers? )?(\\(|c\\. )?\\d+(–\\d+)?(\\s|$|,)(?!.*(mm|cm))"
          )
      ) {
        d <- grab_dims(x)
        if (!is.null(d)) {
          add(dim_rows(c("flower_anther_length", NA), x, em = em))
        } else {
          l <- grab(x, "long")
          if (!is.na(l)) {
            add(num_rows("flower_anther_length", l, em = em, cq_text = x))
          }
        }
      }
    },
    locules = if (so == "flowers" || so == "ovary") {
      m <- str_match(lx, paste0("^locules? (", cnt, ")(?![\\d.–]|\\s?(mm|cm))"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          m[1, 2],
          em = sex_em("flower"),
          notes = "Ovary locules scored as carpels (placentation axile)."
        ))
      }
    },
    ovary = if (so == "flowers") {
      m <- str_match(lx, paste0("\\b(", cnt, ")-locular\\b"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          m[1, 2],
          em = sex_em("flower"),
          notes = "Ovary locules scored as carpels (placentation axile)."
        ))
      }
      if (str_detect(lx, "\\bsuperior\\b") && !str_detect(lx, "\\bor\\b")) {
        add(row("flower_ovary_position", "superior", raw = x))
      }
      if (!is.null(grab_dims(x))) {
        add(dim_rows(
          c("flower_ovary_length", "flower_ovary_width"),
          x,
          em = sex_em("flower")
        ))
      }
    },
    style = if (
      so == "flowers" && str_detect(lx, "^(\\(|c\\. |to )?\\d|^styles? ")
    ) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("flower_style_length", NA), x, em = sex_em("flower")))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) {
          add(num_rows(
            "flower_style_length",
            l,
            em = sex_em("flower"),
            cq_text = x
          ))
        }
      }
    },
    stigma = if (
      so == "flowers" &&
        str_detect(lx, "^(\\(|c\\. |to )?\\d|^(stigma|stylehead)s? ")
    ) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("flower_stigma_length", NA), x, em = sex_em("flower")))
      } else {
        l <- grab(x, "(long|tall)")
        if (!is.na(l)) {
          add(num_rows(
            "flower_stigma_length",
            str_remove(l, "\\s?(long|tall)$"),
            em = sex_em("flower"),
            cq_text = x
          ))
        }
      }
    },
    ovules = if (so == "flowers" || so == "ovary") {
      m <- str_match(
        lx,
        paste0(
          "(?:containing|with|ovules?) (",
          cnt,
          ")(?: [a-z]+)? ovules?\\b|^ovules? (",
          cnt,
          ")\\b(?!\\s?(mm|cm))"
        )
      )
      v <- coalesce(m[1, 2], m[1, 3])
      if (!is.na(v) && !str_detect(lx, "many|several|numerous")) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          v,
          em = sex_em("flower"),
          notes = "Ovules per locule."
        ))
      }
    },
    fruits = if (
      so == "fruits" &&
        !dried &&
        !str_detect(lx, "unripe|young|immature") &&
        !str_detect(
          lp,
          "^fruits? \\((immature|young)\\)|^(immature|young) fruits"
        )
    ) {
      sx <- str_remove(lx, "^fruits? (a |an )?")
      add(cat_rows("fruit_type", lx))
      add(cat_rows("fruit_dehiscence", lx))
      if (
        !str_detect(
          sx,
          "\\d|^(solitary|usually|mostly|often|borne|in |on |with)"
        ) &&
          !str_detect(sx, colour_re)
      ) {
        add(cat_rows("fruit_shape", sx))
      }
      if (str_detect(lx, "stalk|stipe|beak|peduncle|pedicel|wing|lobe")) {
        NULL
      } else if (!is.null(grab_dims(x))) {
        add(dim_rows(c("fruit_length", "fruit_width"), x))
      } else {
        d <- grab(x, "(in )?diam(eter|\\.)?")
        l <- grab(x, "long")
        if (!is.na(d)) {
          add(num_rows(
            "fruit_width",
            str_remove(d, "\\s?(in )?diam.*"),
            notes = "Fruit diameter scored as fruit_width.",
            cq_text = x
          ))
        } else if (!is.na(l)) {
          add(num_rows("fruit_length", l, cq_text = x))
        }
      }
      if (
        str_detect(lx, colour_re) &&
          !str_detect(
            lx,
            "\\d|inside|inner|hairs|scales|trichomes|tinge|spot|stripe|lenticel|aril|seed|flesh|pericarp"
          )
      ) {
        add(mut(cat_rows("fruit_colour", ripe_colour(lx)), trait_value_raw = x))
      }
      h <- hair_state(str_remove(lx, "^fruits? "))
      if (
        !is.na(h) &&
          !str_detect(lp, glabrescent_re) &&
          !str_detect(lx, "inside|inner")
      ) {
        add(row("fruit_surface_hairs", h, raw = x))
      }
      if (
        str_detect(lx, fruit_texture_re) && !str_detect(lx, "\\bor\\b|seed")
      ) {
        add(cat_rows("fruit_surface_texture", lx))
      }
    },
    pericarp = if (
      so == "fruits" &&
        str_detect(lx, "^(pericarp|endocarp)") &&
        !str_detect(lx, "^(inner|outer)")
    ) {
      t <- grab(x, "thick")
      if (!is.na(t)) {
        add(num_rows(
          "fruit_wall_thickness",
          str_remove(t, "\\s?thick.*"),
          em = if (str_detect(lx, "^endocarp")) "endocarp" else NA_character_,
          cq_text = x
        ))
      }
    },
    seeds = if (so == "seeds" && !dried) {
      m <- str_match(
        lx,
        paste0(
          "^seeds? ((?:c\\. )?",
          cnt,
          ")(?![\\d.–]|\\s?(mm|cm|×|per locule|in each|to))"
        )
      )
      if (!is.na(m[1, 1]) && cl$chunk == 1) {
        add(count_rows("seeds_per_fruit", x, m[1, 2], unit = "{count}/{count}"))
      }
      if (!str_detect(lp, "wing")) {
        if (!is.null(grab_dims(x))) {
          add(dim_rows(c("seed_length", "seed_width", "seed_height"), x))
        } else {
          l <- grab(x, "long")
          if (!is.na(l)) {
            add(num_rows("seed_length", l, cq_text = x))
          }
          w <- grab(x, "(diam(eter|\\.)?|across|wide|broad)")
          if (!is.na(w)) {
            add(num_rows(
              "seed_width",
              str_remove(w, "\\s?(diam|across|wide|broad).*"),
              notes = "Seed diameter scored as seed_width.",
              cq_text = x
            ))
          }
        }
      }
      if (str_detect(lx, "aril|sarcotesta|wing") && !negative(lx)) {
        add(cat_rows("dispersal_appendage", lx))
      }
    },
    `seed body` = if (so == "seeds") {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("seed_length", "seed_width"), x, em = "seed body"))
      }
    },
    aril = if (
      so %in%
        c("seeds", "fruits") &&
        cl$chunk == 1 &&
        !negative(lp) &&
        !hedged(lp)
    ) {
      add(cat_rows("dispersal_appendage", lx))
    },
    testa = if (so == "seeds" && str_detect(lx, colour_re) && !dried) {
      add(cat_rows("seed_colour", lx))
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
    str_detect(lx, paste0("glabr|", hair_re, "|", scale_re)) ~ "indumentum",
    str_detect(
      lx,
      "coriaceous|chartaceous|membran|woody|fleshy|corky|brittle|leathery"
    ) ~ "texture",
    str_detect(lx, "vein|venation|reticulat") ~ "venation",
    str_detect(lx, "\\d|solitary|clusters") ~ "count",
    str_detect(lx, colour_re) ~ "colour",
    TRUE ~ "description"
  )
}

rare_q <- c("sometimes", "rarely", "occasionally", "very rarely", "less often")

parse_description <- function(p, score = TRUE) {
  text <- prep(p$text)
  cl <- split_clauses(text, p$first_par)
  if (!nrow(cl)) {
    return(NULL)
  }
  cl$compound <- p$compound
  cl$id <- seq_len(nrow(cl))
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
            "^((",
            paste(rare_q, collapse = "|"),
            ") )?((up )?to )?(c\\. ?)?[\\d(]"
          )
        )
    ) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    r
  })
  cl$hair_done <- FALSE
  if (score) {
    # leaf hairs, read per chunk and summed per leaf or leaflet piece
    leafy <- cl$sent_organ %in%
      c("leaves", "leaflets") &
      cl$organ %in% c("leaves", "leaflets", "blades")
    cl$leaf_hair <- if_else(leafy, map_chr(cl$text, leaf_hair_state), NA)
    for (k in unique(cl$id[!is.na(cl$leaf_hair)])) {
      same <- cl$sentence == cl$sentence[k] & cl$piece == cl$piece[k]
      if (
        k != min(cl$id[same & !is.na(cl$leaf_hair)]) ||
          str_detect(str_to_lower(cl$piece_text[k]), glabrescent_re)
      ) {
        next
      }
      st <- cl$leaf_hair[same & !is.na(cl$leaf_hair)]
      h <- if ("hairy" %in% st) "hairy" else "glabrous"
      ids <- cl$id[same & cl$leaf_hair %in% h]
      cl$rows[[k]] <- bind_rows(
        cl$rows[[k]],
        row(
          "leaf_hairs_adult_leaves",
          h,
          em = if (isTRUE(p$compound)) "leaflet" else NA_character_,
          raw = paste(cl$text[ids], collapse = "; ")
        )
      )
      cl$hair_done[ids] <- TRUE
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
          coalesce(unit, "") %in% c("{count}", "pairs") |
          trait == "plant_height") &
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
            if_else(
              organ %in%
                c(
                  "leaflets",
                  "lateral leaflets",
                  "petiolules",
                  "petiole",
                  "rachis"
                ),
              organ,
              paste(
                if (isTRUE(p$compound)) "leaflet" else "leaf",
                str_replace(organ, "blades", "blade")
              )
            ),
          organ %in% c("males", "females") ~ paste(
            str_remove(organ, "s$"),
            "inflorescences"
          ),
          organ == "unknown" ~ str_to_lower(str_remove(
            sent_text,
            " (unknown|not).*$"
          )),
          organ == "habit" &
            str_detect(str_to_lower(text), "flower|fruit") ~ "habit",
          TRUE ~ organ
        ),
        if_else(organ == "unknown", "presence", character_of(text)),
        case_when(
          hedged(text) ~ "hedged",
          str_detect(
            text,
            "\\b[A-Z]\\. [a-z]{4,}\\b|\\bsubsp\\. [a-z]"
          ) ~ "names another taxon",
          str_detect(
            str_to_lower(text),
            dry_re
          ) ~ "colour or surface on drying (herbarium)",
          str_detect(
            str_to_lower(text),
            scale_re
          ) ~ "scales (peltate or stellate); no hair level (Mabberley_2007 question 2)",
          organ == "habit" &
            str_detect(
              str_to_lower(text),
              "flowering|fruiting"
            ) ~ "size at first flowering; candidate trait",
          organ == "unknown" ~ "organ not known",
          organ == "lateral veins" ~ "lateral vein number; candidate trait",
          organ == "latex" ~ "latex or exudate; candidate trait",
          organ == "staminal tube" ~ "staminal tube",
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
    rank %in% c("family", "genus", "species", "subspecies"),
    status == "accepted"
  ) |>
  group_by(block) |>
  mutate(
    first_par = row_number() == 1,
    # compound leaves: the leaf sentence names a pinnate or trifoliolate leaf
    # or leaflets
    compound = any(str_detect(
      text,
      "(?i)pinnate|trifoliolate|\\bleaflets\\b"
    )) &
      !any(str_detect(text, "(?i)Leaves (all )?simple"))
  ) |>
  ungroup() |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))
# a subspecies described inside a key, or the single subspecies, has the
# leaf type of its species
sp_compound <- desc_paras |>
  filter(rank == "species") |>
  distinct(block, compound)
desc_paras <- desc_paras |>
  mutate(
    sp = if_else(rank == "subspecies", str_remove(block, " subsp\\..*$"), NA)
  ) |>
  left_join(
    sp_compound |> rename(sp = block, sp_compound = compound),
    by = "sp"
  ) |>
  mutate(
    compound = if_else(
      rank == "subspecies",
      coalesce(sp_compound, compound) | compound,
      compound
    )
  ) |>
  select(-sp, -sp_compound)
# single-infra taxa: the species has no description, the subspecies carries it
single_infra <- c(
  "Aglaia exstipulata subsp. brunneostellata",
  "Aglaia lawii subsp. oligocarpa",
  "Chisocheton cumingianus subsp. kinabaluensis",
  "Dysoxylum acutangulum subsp. acutangulum",
  "Dysoxylum mollissimum subsp. mollissimum"
)

own_sp <- map_dfr(which(desc_paras$rank %in% c("species", "subspecies")), \(i) {
  parse_description(desc_paras[i, ])
})
# Misprinted sizes are not scored: a range whose minimum is above its maximum
# (Walsura dehiscens fruit "1.7–1.5 × 0.6–0.9 cm", p. 210) and a third seed
# dimension larger than the second (Aglaia subsessilis seeds
# "3.6–4.2 × 1.2–1.7 × 0.6–10 mm", p. 100).
misprint <- own_sp |>
  filter(!is.na(trait), value_type %in% c("minimum", "maximum")) |>
  group_by(block, trait, entity_measured, trait_value_raw) |>
  mutate(
    lo = if_else(value_type == "minimum", as.numeric(trait_value), -Inf),
    hi = if_else(value_type == "maximum", as.numeric(trait_value), Inf)
  ) |>
  filter(max(lo) > min(hi)) |>
  select(-lo, -hi) |>
  ungroup() |>
  bind_rows(
    own_sp |> filter(block == "Aglaia subsessilis", trait == "seed_height")
  )
own_sp <- own_sp |>
  anti_join(
    misprint,
    by = c("block", "trait", "trait_value_raw", "value_type", "trait_value")
  ) |>
  bind_rows(
    misprint |>
      distinct(
        block,
        rank,
        source_section,
        pdf_page,
        printed_page,
        trait_value_raw,
        piece_text
      ) |>
      mutate(
        trait = NA_character_,
        notes = flora_unmapped_note(
          "size",
          "size",
          "misprinted range; not scored"
        )
      )
  )

# Genus descriptions are scored chunk by chunk; rows that do not hold for the
# whole genus or name an exception are dropped after review (genus_drop).
own_genus <- map_dfr(which(desc_paras$rank == "genus"), \(i) {
  parse_description(desc_paras[i, ])
})
# family description: alternatives throughout; kept unmapped, except the
# radially symmetrical flowers (p. 17)
fam_par <- desc_paras |> filter(rank == "family")
own_family <- map_dfr(seq_len(nrow(fam_par)), \(i) {
  parse_description(fam_par[i, ], score = FALSE)
}) |>
  bind_rows(
    row(
      "flower_perianth_symmetry",
      "radially symmetrical",
      "actinomorphic_general",
      raw = "radially symmetrical"
    ) |>
      mutate(
        block = "Meliaceae",
        rank = "family",
        source_section = "Description",
        piece_text = "Flowers bisexual and/or more usually, unisexual with well developed rudiments of opposite sex present, radially symmetrical",
        pdf_page = 7L,
        printed_page = 17L
      )
  )

# genus rows that do not hold for the whole genus: alternatives split across
# clauses (Aglaia "berry (?) or ... capsule"; Walsura "berry or ... weakly
# dehiscent capsule"; Aglaia "imparipinnate ... or simple"; Walsura
# "imparipinnate ... or unifoliolate"), juvenile leaves
# (Chukrasia bipinnate "in juveniles"), "subterminal appearing terminal" and
# an ovule count of one of two placentation types (Vavaea)
genus_drop <- tribble(
  ~block      , ~trait                                      ,
  "Aglaia"    , "fruit_type"                                ,
  "Aglaia"    , "fruit_dehiscence"                          ,
  "Aglaia"    , "leaf_lamina_division"                      ,
  "Chukrasia" , "leaf_lamina_division"                      ,
  "Chukrasia" , "inflorescence_type"                        ,
  "Walsura"   , "fruit_dehiscence"                          ,
  "Walsura"   , "leaf_lamina_division"                      ,
  "Vavaea"    , "flower_ovules_per_functional_carpel_count"
)
dropped <- own_genus |>
  semi_join(genus_drop, by = c("block", "trait")) |>
  # Chukrasia: only the "appearing terminal" inflorescence row
  filter(
    !(block == "Chukrasia" &
      trait == "inflorescence_type" &
      trait_value_clean != "terminal")
  )
own_genus <- own_genus |>
  anti_join(
    dropped,
    by = c(
      "block",
      "trait",
      "trait_value_raw",
      "value_type",
      "trait_value_clean"
    )
  ) |>
  bind_rows(
    dropped |>
      distinct(
        block,
        rank,
        source_section,
        pdf_page,
        printed_page,
        trait_value_raw,
        piece_text
      ) |>
      mutate(
        trait = NA_character_,
        notes = flora_unmapped_note(
          "genus",
          "description",
          "alternatives or juvenile state in the genus description; not scored"
        )
      )
  )

own <- bind_rows(own_sp, own_genus, own_family)

# ---- later sections ----------------------------------------------------------------

later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature"),
    rank %in% c("family", "genus", "species", "subspecies"),
    status == "accepted"
  ) |>
  mutate(sentence = map(text, \(t) flora_split_sentences(t))) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
  unnest(sentence) |>
  mutate(sentence = str_squish(sentence)) |>
  filter(sentence != "")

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
  filter(rank %in% c("species", "subspecies")) |>
  distinct(block, rank, status) |>
  mutate(
    genus = word(block, 1),
    species = word(block, 1, 2),
    has_description = block %in% desc_paras$block
  )
members <- taxa |>
  filter(status == "accepted", has_description | rank != "species") |>
  transmute(block, genus, group = NA_character_, species, rank)

copied <- flora_copy_down(
  higher_rows = own |> filter(rank == "genus"),
  own_rows = own,
  members = members
)
rejected <- attr(copied, "rejected")
# "Flowers unknown", "Male flowers unknown" ...: no flower values copied down
# or inherited for that sex
unknown <- own |>
  filter(str_detect(
    trait_value_raw,
    "(?i)^((male|female) )?(flowers?|inflorescences?)( and [a-z ]+)? (unknown|not (seen|known))"
  )) |>
  transmute(
    block,
    sex = str_to_lower(str_extract(
      trait_value_raw,
      "(?i)^(Male|Female|Flowers?|Inflorescences?)"
    )),
    sex = if_else(sex %in% c("male", "female"), sex, "flowers")
  )
blocked <- function(d) {
  d |>
    left_join(unknown, by = "block", relationship = "many-to-many") |>
    filter(
      is.na(sex) |
        !(sex == "flowers" &
          str_detect(
            coalesce(entity_measured, ""),
            "flower|inflorescence"
          ) |
          sex == "flowers" &
            str_detect(trait, "^flower|^pedicel|^inflorescence") |
          sex == "male" & str_detect(coalesce(entity_measured, ""), "^male") |
          sex == "female" &
            str_detect(coalesce(entity_measured, ""), "^female"))
    ) |>
    select(-sex) |>
    distinct()
}
copied <- blocked(copied)

inherited <- flora_inherit_infraspecific(
  own_rows = bind_rows(
    own,
    copied |> left_join(taxa |> select(block, rank), by = "block")
  ) |>
    filter(rank %in% c("species", "subspecies")),
  members = members
) |>
  select(-rank) |>
  blocked()

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  inherited,
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-any_of(c("piece_text", "rank"))) |>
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
    # a TFSS species description describes the taxon in Sabah and Sarawak
    population_region = if_else(
      taxon_rank %in% c("species", "subspecies") & !is.na(trait),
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
  )

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))
out <- bind_rows(out, manual)

out <- out |>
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

key_described <- c(
  "Aglaia elliptica subsp. elliptica",
  "Aglaia elliptica subsp. clementis",
  "Aglaia tenuicaulis subsp. tenuicaulis",
  "Aglaia tenuicaulis subsp. semengohensis",
  "Aglaia tomentosa subsp. tomentosa",
  "Aglaia tomentosa subsp. kabaensis",
  "Aglaia tomentosa subsp. cordata",
  "Chisocheton pentandrus subsp. pentandrus",
  "Chisocheton pentandrus subsp. paucijugus",
  "Chisocheton pentandrus subsp. medius"
)
n_mapped <- out |>
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
flags <- taxa |>
  left_join(n_mapped, by = c("block" = "taxon_name")) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status,
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      status != "accepted" ~ "Incompletely known species; not scored.",
      block %in%
        single_infra ~ "One subspecies in Sabah and Sarawak: the description is under the subspecies (subspecies rank).",
      rank == "species" &
        block %in%
          word(
            single_infra,
            1,
            2
          ) ~ "One subspecies in Sabah and Sarawak: values are under the subspecies.",
      block %in%
        key_described ~ "Subspecies described inside the key to subspecies; scored at subspecies rank, silent traits inherited from the species (Mabberley_2007 question 4).",
      rank == "subspecies" &
        has_description ~ "Subspecies with its own description; silent traits inherited from the species.",
      rank ==
        "subspecies" ~ "Subspecies with distribution only; species values inherited.",
      block %in%
        unknown$block ~ "Some flowers unknown: no values for those flowers copied down or inherited.",
      TRUE ~ ""
    )
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
