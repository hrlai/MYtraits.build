# Ng_2002: extract traits from the Tree Flora of Sabah and Sarawak Ebenaceae
# treatment (F.S.P. Ng 2002, TFSS vol. 4: 29--100). Input is the PDF text
# layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Ng_2002/raw/trait_data.csv      mapped and unmapped records
#   data/Ng_2002/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Ng_2002/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Turner_2014: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of its piece or sentence. Every chunk that scores
# nothing stays as an unmapped row. Later sections are kept one sentence per
# row. Keys and figure captions are not read. Names are as printed.
#
# Ebenaceae specifics:
# - One genus (Diospyros). The family statement is a scope statement only. The
#   genus description is scored chunk by chunk with the same scorers as a
#   species, but only for its habit, leaf, flower, ovary and fruit-type
#   statements (see genus_rows); everything else in it stays unmapped.
# - Male and female inflorescences and flowers are kept apart by
#   entity_measured. Calyx lobe number is scored as flower_perianth_merism
#   (Ng_2002 question 2); corolla length as flower_length with
#   entity_measured = "<sex> flower corolla", never for a corolla "in bud".
# - The accrescent fruit calyx is not the fruit: its sentence stays unmapped.
#   Fruit stalks and numbers of fruits per cluster are unmapped too.
# - Varieties of six species are described inside a key to varieties; those
#   descriptions are scored at variety rank and silent traits are inherited
#   from the species (Ng_2002 question 1).
# - Colours and surfaces on dried specimens are not scored.
suppressPackageStartupMessages(library(tidyverse))
source("data/Ng_2002/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Ng_2002"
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
hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsute|pilose|",
  "villous|villose|sericeous|velutinous|velvety|woolly|puberul|setose|",
  "strigose|scabrid|lanate|floccose|stellate"
)
dry_re <- "\\bdr(y|ying|ied)\\b|puckered|crushed|crinkle"
change_re <- paste0(
  "glabrescent|caducous|when young|initially|becoming|at first|early|young|",
  "maturing|with age|older|later"
)

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                                                                                   ,
  "unknown"        , "^(male|female|male and female) inflorescences? and flowers unknown|^flowers unknown" ,
  "bark"           , "^(outer |inner )?bark\\b|^sapwood"                                                   ,
  "twigs"          , "^(twigs?|shoots?)\\b"                                                                ,
  "leaves"         , "^leaves|^leaf\\b"                                                                    ,
  "inflorescences" , "^((male and female|male|female) )?inflorescences?\\b"                                ,
  "flowers"        , "^((male and female|male|female) )?flowers?\\b"                                       ,
  "fruit calyx"    , "^fruit(ing)? calyx"                                                                  ,
  "fruits"         , "^fruits?\\b"                                                                         ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                            ,
  "base"                 , "^(leaf )?bases?\\b"                           ,
  "margin"               , "^margins?\\b"                                 ,
  "apex"                 , "^(apex|apices)\\b"                            ,
  "midrib"               , "^midribs?\\b"                                 ,
  "lateral veins"        , "^(lateral|main lateral) veins?\\b|^veins?\\b" ,
  "intercostal venation" , "^(intercostal|tertiary|shorter veins)"        ,
  "petiole"              , "^petioles?\\b"                                ,
  "calyx"                , "^(with )?calyx\\b"                            ,
  "corolla"              , "^corolla\\b"                                  ,
  "stamens"              , "^stamens?\\b"                                 ,
  "stalks"               , "\\bstalks?\\b|^subsessile"                    ,
  "trunk"                , "^trunk\\b"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}

split_clauses <- function(text, first_par = TRUE) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1 && first_par) "habit" else match_organ(s, sent_organs)
    if (is.na(s_org)) {
      s_org <- str_to_lower(word(s, 1)) |> str_remove("[^a-z]+$")
    }
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- match_organ(
        pieces[pi],
        part_organs[part_organs$organ != "stalks", ]
      )
      if (is.na(p_org)) {
        p_org <- if (pi > 1 && identical(s_org, "leaves")) "lamina" else s_org
      }
      # "Male flowers with calyx divided ..." names the calyx after "with"
      if (
        pi == 1 && s_org == "flowers" && str_detect(pieces[pi], "\\bcalyx\\b")
      ) {
        p_org <- "calyx"
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      # leaf part labels ("apex depressed") only name leaf parts in a leaf
      # sentence; elsewhere they describe the organ of the sentence
      parts <- if (identical(s_org, "leaves")) {
        part_organs
      } else {
        part_organs[
          part_organs$organ %notin%
            c(
              "base",
              "margin",
              "apex",
              "midrib",
              "lateral veins",
              "intercostal venation"
            ),
        ]
      }
      chunk_rows <- vector("list", length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- match_organ(chunks[ci], parts)
        named <- !is.na(c_org) || ci == 1
        # a stalk chunk ("on 0.5–1 cm long stalks") does not carry on
        if (identical(c_org, "stalks")) {
          cur <- p_org
        } else if (!is.na(c_org)) {
          cur <- c_org
        }
        chunk_rows[[ci]] <- tibble(
          sentence = si,
          piece = pi,
          chunk = ci,
          sent_organ = s_org,
          sent_text = s,
          piece_organ = p_org,
          organ = coalesce(if (identical(c_org, "stalks")) c_org, cur),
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

hairs_only <- paste0(
  "^((sparsely|densely|minutely|finely|shortly|thinly|very|rather|evenly|",
  "loosely|softly|faintly|slightly|appressed|adpressed|simple|persistently|",
  "short|long|dense|golden|silvery|brownish|brown|greyish|grey|whitish|",
  "yellowish|rusty|reddish|red-brown|pale|buff|tawny|rufous|fulvous|cream|",
  "covered with|spreading|bristly|or|and|to|-)[ -]?)*",
  "(glabrous|",
  hair_re,
  ")[a-z]*$"
)
hair_core <- \(x) str_squish(str_remove(x, "\\s+with [a-z ,-]*\\bhairs?$"))
texture_only <- "^((membranaceous|membranous|chartaceous|coriaceous|thinly|thickly|thin|thick)( to | or |[ -]|$))+$"
fruit_texture_re <- "ribbed|ridged|furrowed|grooved|pimpl|tubercul|warty|smooth|wrinkled|rugose|lenticellate"

# Intramarginal vein from the lateral-vein piece. Ng's key (couplet 17) sets
# the rule: an intramarginal vein is the inarching lateral veins "linked up at
# the margins and strengthened as a continuous vein"; veins "diminishing till
# inconspicuous, or if inarching, the arches not strengthened" have none.
# Vein-loops are neither (unmapped); alternatives are not scored.
intramarginal <- function(piece) {
  lp <- str_to_lower(piece)
  if (
    hedged(lp) ||
      !is.na(qualifier(lp)) ||
      str_detect(
        lp,
        "\\bor\\b.*(inarch|intramarginal)|(inarch|intramarginal).*\\bor\\b|loops?\\b|tendency|tending"
      )
  ) {
    return(NULL)
  }
  if (
    str_detect(lp, "(not|without) [a-z ]*intramarginal|not prominent enough")
  ) {
    return(row(
      "leaf_intramarginal_vein",
      "not forming distinct intramarginal veins",
      "intramarginal_vein_absent",
      raw = piece,
      notes = "Ng_2002 question 3"
    ))
  }
  if (
    str_detect(
      lp,
      "(form|forming|linked up [a-z ]*by) (an? )?(distinct |prominent |pronounced )?intramarginal veins?\\b"
    )
  ) {
    out <- row(
      "leaf_intramarginal_vein",
      "intramarginal vein",
      "intramarginal_vein_present",
      raw = piece
    )
    pos <- case_when(
      str_detect(
        lp,
        "very close to|close to (the )?(leaf )?margin|near (the )?(leaf )?margin"
      ) ~ "close_to_margin",
      str_detect(
        lp,
        "at a distance from|one third of the distance|distant from"
      ) ~ "remote_from_margin",
      TRUE ~ NA_character_
    )
    if (!is.na(pos)) {
      out <- bind_rows(
        out,
        row(
          "leaf_intramarginal_vein_position",
          str_replace(pos, "_", " "),
          pos,
          raw = piece
        )
      )
    }
    return(out)
  }
  if (
    str_detect(lp, "diminishing toward") &&
      !str_detect(lp, "inarch|intramarginal|join")
  ) {
    return(row(
      "leaf_intramarginal_vein",
      "diminishing toward leaf margin",
      "intramarginal_vein_absent",
      raw = piece,
      notes = "Ng_2002 question 3"
    ))
  }
  NULL
}

# Calyx lobes or teeth of one sex, scored as flower_perianth_merism
merism <- function(x, em) {
  lx <- str_to_lower(flora_drop_asides(str_replace_all(
    x,
    "\\(\\s?(rarely|sometimes) (\\d)\\s?\\)",
    ", \\1 \\2"
  )))
  lx0 <- str_to_lower(x)
  m <- str_match(
    lx0,
    paste0(
      "into (",
      cnt,
      ")(?: or (\\d+))?(?!\\d|,| ?×| ?cm)\\s?(\\((rarely|sometimes) (\\d+)\\))?"
    )
  )
  if (is.na(m[1, 1])) {
    return(NULL)
  }
  v <- if (!is.na(m[1, 3])) paste0(m[1, 2], "–", m[1, 3]) else m[1, 2]
  note <- "Calyx lobe (or tooth) number scored as merism (Ng_2002 question 2)."
  out <- count_rows(
    "flower_perianth_merism",
    x,
    v,
    em = em,
    notes = note,
    cq_text = ""
  )
  if (!is.na(m[1, 5])) {
    out <- bind_rows(
      out |> mutate(cq = "usually"),
      count_rows(
        "flower_perianth_merism",
        x,
        m[1, 6],
        em = em,
        notes = note,
        cq_text = ""
      ) |>
        mutate(cq = m[1, 5])
    )
  }
  out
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
  sex <- str_match(
    str_to_lower(cl$sent_text),
    "^(male and female|male|female) (flowers?|inflorescences?)"
  )[, 2]
  sex_em <- \(what) if (is.na(sex)) what else paste(sex, what)
  acc <- flora_collector()
  add <- acc$add
  switch(
    organ,
    habit = if (cl$piece == 1) {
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
      if (!is.na(h)) add(num_rows("plant_height", h, cq_text = x))
    },
    twigs = if (so == "twigs" && !dried) {
      core <- hair_core(str_remove(lx, "^(twigs?|shoots?) "))
      if (str_detect(core, hairs_only) && !str_detect(lp, change_re)) {
        add(cat_rows("stem_hairs", core))
      }
    },
    leaves = if (so == "leaves" && !dried && cl$piece == 1) {
      core <- str_remove(lx, "^leaves ")
      # key-to-varieties text gives the blade size straight after "Leaves"
      if (str_detect(core, "^(c\\. ?)?[\\d(]") && !is.null(grab_dims(x))) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      }
      if (str_detect(core, texture_only)) {
        add(cat_rows("leaf_constitution", core))
      }
      # "not subglaucous below": not even slightly glaucous (Ng_2002 question 4)
      if (
        str_detect(core, "\\bnot (sub)?glaucous (below|beneath)$") &&
          !str_detect(core, " or ")
      ) {
        add(row("leaf_glaucousness", "not glaucous", "not_glaucous", raw = x))
      } else if (!str_detect(core, " or |appearance|when fresh")) {
        add(cat_rows("leaf_glaucousness", core))
      }
      if (
        str_detect(
          core,
          "^(upper ?surface |under ?surface |lower surface )?(smooth and )?(shiny|glossy|dull)( (above|below|on upper surface))?$"
        )
      ) {
        add(cat_rows("leaf_surface_reflectivity", core))
      }
    },
    lamina = if (so == "leaves" && !dried) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      } else if (
        !str_detect(
          lx,
          "\\d|shiny|dull|glossy|above|below|beneath|bullate|plane|between"
        )
      ) {
        add(cat_rows("leaf_shape", lx))
      }
    },
    base = if (so == "leaves" && !dried && !str_detect(lx, "gland|petiole")) {
      add(cat_rows("leaf_base_shape", lx))
    },
    margin = if (so == "leaves" && !dried) add(cat_rows("leaf_margin", lx)),
    apex = if (so == "leaves" && !dried) add(cat_rows("leaf_apex_shape", lx)),
    petiole = if (so == "leaves") {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("petiole_length", l, cq_text = x))
    },
    inflorescences = if (so == "inflorescences") {
      em <- sex_em("inflorescence")
      if (cl$piece == 1) {
        l <- grab(x, "long")
        if (
          !is.na(l) &&
            !str_detect(lx, "excluding|stalk|pedicel|shoot|twig|branch|raceme")
        ) {
          add(num_rows("inflorescence_length", l, em = em, cq_text = x))
        }
      }
      lf <- str_replace_all(lx, "\\babout ", "c. ")
      if (
        str_detect(
          lf,
          "^each (usually )?bearing (usually )?(a |tiny )?solitary flower$|consisting of a solitary flower"
        )
      ) {
        add(row(
          "flowers_per_inflorescence",
          "solitary",
          "1",
          vt = "mean",
          unit = "{count}/{count}",
          cq = qualifier(lf),
          em = em,
          raw = x
        ))
      } else {
        m <- str_match(
          lf,
          paste0(
            "^each (?:usually )?(?:bearing|terminating in) (?:usually )?((?:c\\. |up to |to )?",
            cnt,
            ")(?: [a-z]+)* flowers?\\b"
          )
        )
        if (!is.na(m[1, 1]) && !str_detect(lf, "or more|many|several|few")) {
          v <- str_replace(m[1, 2], "^up to ", "to ")
          add(count_rows(
            "flowers_per_inflorescence",
            x,
            v,
            em = em,
            unit = "{count}/{count}"
          ))
        }
      }
    },
    calyx = if (so == "flowers") {
      add(merism(x, sex_em("flower")))
    },
    corolla = if (so == "flowers" && !str_detect(lp, "in bud")) {
      em <- sex_em("flower corolla")
      add(cat_rows("flower_shape", lx, em = sex_em("flower")))
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("flower_length", NA), x, em = em))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) add(num_rows("flower_length", l, em = em, cq_text = x))
      }
    },
    fruits = if (
      so == "fruits" &&
        !dried &&
        !str_detect(lx, change_re) &&
        !str_detect(lp, "\\(immature\\)")
    ) {
      sx <- str_remove(lx, "^fruits? ")
      if (!str_detect(sx, "\\d|^(solitary|subsessile|usually|mostly|often)")) {
        add(cat_rows("fruit_shape", sx))
      }
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("fruit_length", "fruit_width"), x))
      } else {
        d <- grab(x, "diam(eter|\\.)?")
        if (!is.na(d)) {
          add(num_rows(
            "fruit_width",
            str_remove(d, "\\s?diam.*"),
            notes = "Fruit diameter scored as fruit_width.",
            cq_text = x
          ))
        }
      }
      if (str_detect(hair_core(lx), hairs_only) && !str_detect(lp, change_re)) {
        add(cat_rows("fruit_surface_hairs", hair_core(lx)))
      }
      if (
        str_detect(lx, fruit_texture_re) &&
          !str_detect(lp, "when dry|on drying|when dried")
      ) {
        add(cat_rows("fruit_surface_texture", lx))
      }
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

# Leaf indumentum is stated per surface in the first leaf piece (Turner_2014
# rule): hairy when a surface is hairy, glabrous when both are; nothing when a
# surface is glabrescent or the hairs are confined to the veins.
leaf_hairs <- function(piece) {
  lp <- str_to_lower(piece)
  if (!str_detect(lp, "^leaves\\b")) {
    return(NULL)
  }
  ch <- str_remove(str_to_lower(flora_split_pieces(piece, ",")), "^leaves ")
  h <- ch[str_detect(ch, paste0("glabr|", hair_re))]
  if (!length(h) || hedged(piece)) {
    return(NULL)
  }
  # test only the hair clauses: "not bullate between veins" or "drying with a
  # yellowish tinge" elsewhere in the piece says nothing about the hairs
  if (
    any(str_detect(
      h,
      paste0(
        "(glabr)[a-z -]* (or|to) [a-z -]*(",
        hair_re,
        ")|",
        "(",
        hair_re,
        ")[a-z -]* (or|to) [a-z -]*(glabr)|except|midrib|vein|",
        "margin|petiole|base|young|mature|when|dry|",
        # alternatives and qualified states: "glabrous, or bearing short hairs"
        # (D. confertiflora), "usually glabrous but sometimes ... hairy"
        "^or |\\bbut\\b|usually|sometimes|rarely|often"
      )
    ))
  ) {
    return(NULL)
  }
  if (any(str_detect(h, hair_re) & !str_detect(h, "^glabrous\\b"))) {
    return(row("leaf_hairs_adult_leaves", "hairy", raw = piece))
  }
  if (any(str_detect(h, "^glabrous$"))) {
    return(row("leaf_hairs_adult_leaves", "glabrous", raw = piece))
  }
  NULL
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?", unit_re)) ~ "size",
    str_detect(lx, paste0("glabr|", hair_re)) ~ "indumentum",
    str_detect(lx, "accrescent") ~ "size",
    str_detect(
      lx,
      "coriaceous|chartaceous|membran|woody|fleshy|corky|brittle"
    ) ~ "texture",
    str_detect(lx, "vein|venation|reticulat|scalariform") ~ "venation",
    str_detect(lx, "\\d|solitary|clusters") ~ "count",
    str_detect(
      lx,
      "\\b(white|yellow|green|brown|red|black|grey|purple|orange|cream)"
    ) ~ "colour",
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
    for (i in cl$id[
      cl$sent_organ %in% "leaves" & cl$piece == 1 & cl$chunk == 1
    ]) {
      h <- leaf_hairs(cl$piece_text[i])
      if (!is.null(h)) {
        cl$rows[[i]] <- bind_rows(cl$rows[[i]], h)
        ids <- cl$id[
          cl$sentence == cl$sentence[i] &
            cl$piece == 1 &
            str_detect(str_to_lower(cl$text), paste0("glabr|", hair_re))
        ]
        cl$hair_done[ids] <- TRUE
      }
    }
    for (i in cl$id[cl$organ %in% "lateral veins" & cl$named]) {
      v <- intramarginal(cl$piece_text[i])
      if (!is.null(v)) {
        cl$rows[[i]] <- bind_rows(cl$rows[[i]], v)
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
          coalesce(unit, "") == "{count}/{count}" |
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
          organ %in%
            c(
              "lamina",
              "base",
              "margin",
              "apex",
              "midrib",
              "lateral veins",
              "intercostal venation"
            ) &
            sent_organ %in% "leaves" ~ paste(
            "leaf",
            str_replace(organ, "lamina", "blade")
          ),
          organ %in%
            c("calyx", "corolla", "stamens") &
            str_detect(str_to_lower(sent_text), "^(male|female) ") ~
            paste(
              str_extract(str_to_lower(sent_text), "^(male|female)"),
              "flower",
              organ
            ),
          organ == "stalks" & sent_organ == "fruits" ~ "fruit stalk",
          organ == "unknown" ~ str_to_lower(str_remove(
            sent_text,
            " unknown.*$"
          )),
          organ == "inflorescences" &
            str_detect(str_to_lower(sent_text), "^(male|female) ") ~
            paste(
              str_extract(str_to_lower(sent_text), "^(male|female)"),
              "inflorescences"
            ),
          organ == "flowers" &
            str_detect(str_to_lower(sent_text), "^(male|female) ") ~
            paste(
              str_extract(str_to_lower(sent_text), "^(male|female)"),
              "flowers"
            ),
          TRUE ~ organ
        ),
        if_else(organ == "unknown", "presence", character_of(text)),
        case_when(
          hedged(text) ~ "hedged",
          str_detect(text, "\\b[A-Z]\\. [a-z]{4,}\\b") ~ "names another taxon",
          str_detect(
            str_to_lower(text),
            dry_re
          ) ~ "colour or surface on drying (herbarium)",
          organ == "fruit calyx" ~ "accrescent fruit calyx; candidate trait",
          organ == "stalks" &
            sent_organ == "fruits" ~ "candidate fruit_pedicel_length",
          organ == "lateral veins" &
            str_detect(text, "pairs") ~ "lateral vein pairs; candidate trait",
          organ == "unknown" ~ "organ not known",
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
    rank %in% c("genus", "species", "variety")
  ) |>
  group_by(block) |>
  mutate(first_par = row_number() == 1) |>
  ungroup() |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))

own_sp <- map_dfr(which(desc_paras$rank != "genus"), \(i) {
  parse_description(desc_paras[i, ])
})

# Genus description (p. 29--30): the habit, leaf, flower, ovary and fruit-type
# statements are scored from their own clauses; every other clause stays
# unmapped. Sex and flower sexuality carry a rarer alternative in brackets.
genus_par <- desc_paras |> filter(rank == "genus")
genus_un <- parse_description(genus_par, score = FALSE)
g <- function(trait, clause, ...) {
  r <- cat_rows(trait, clause, ...)
  if (is.null(r)) {
    stop("genus clause not scored: ", trait, " / ", clause)
  }
  r |> mutate(trait_value_raw = clause)
}
gp <- flora_page_at(genus_par, 1)
genus_rows <- bind_rows(
  g("plant_growth_form", "trees"),
  row(
    "sex_type",
    "dioecious",
    "dioecious",
    cq = "usually",
    raw = "Dioecious (very rarely monoecious)"
  ),
  row(
    "sex_type",
    "monoecious",
    "monoecious",
    cq = "very rarely",
    raw = "Dioecious (very rarely monoecious)"
  ),
  g("leaf_compoundness", "simple"),
  g("leaf_phyllotaxis", "alternate"),
  g("leaf_margin", "entire"),
  row(
    "leaf_stipule_presence",
    "exstipulate",
    "stipule_absent",
    raw = "exstipulate"
  ),
  row(
    "leaf_petiole_presence",
    "petiolate",
    "petiole_present",
    raw = "petiolate"
  ),
  row(
    "flower_structural_sex_type",
    "unisexual",
    "unisexual",
    cq = "usually",
    raw = "Flowers unisexual (sporadically bisexual)"
  ),
  row(
    "flower_structural_sex_type",
    "bisexual",
    "bisexual",
    cq = "sporadically",
    raw = "Flowers unisexual (sporadically bisexual)"
  ),
  g("flower_perianth_symmetry", "radially symmetrical"),
  count_rows("flower_perianth_merism", "3–5(–8)-merous", "3–5(–8)"),
  g("flower_anther_attachment", "anthers basifixed", em = "male flower"),
  g(
    "flower_anther_dehiscence",
    "dehiscing by longitudinal slits",
    em = "male flower"
  ),
  row(
    "flower_ovary_position",
    "superior",
    "superior",
    raw = "ovary superior",
    em = "female flower"
  ),
  g("fruit_type", "Fruit a berry"),
  count_rows("seeds_per_fruit", "Seeds 1–16", "1–16", unit = "{count}/{count}"),
  row(
    "seedling_germination_location",
    "epigeal",
    "epigeal",
    cq = "most",
    raw = "Germination of most species epigeal"
  ),
  row(
    "seedling_germination_location",
    "hypogeal",
    "hypogeal",
    cq = "a few",
    raw = "a few hypogeal or durian"
  )
) |>
  mutate(
    block = "Diospyros",
    rank = "genus",
    source_section = "Description",
    pdf_page = if_else(
      trait %in%
        c(
          "fruit_type",
          "seeds_per_fruit",
          "seedling_germination_location",
          "flower_ovary_position",
          "flower_anther_attachment",
          "flower_anther_dehiscence"
        ),
      9L,
      8L
    ),
    printed_page = pdf_page + 21L
  )
# genus clauses now scored are dropped from the unmapped rows
scored_re <- "^Dioecious|^trees without latex$|^Leaves simple$|^alternate$|^entire$|^exstipulate$|^petiolate$|^Flowers unisexual|^radially symmetrical$|merous$|^anthers basifixed$|^dehiscing by longitudinal slits$|^ovary superior$|^Fruit a berry$|^Seeds 1–16$|^Germination of most species epigeal$|^a few hypogeal or durian$"
genus_un <- genus_un |> filter(!str_detect(trait_value_raw, scored_re))
# "trees without latex": the absence of latex has no trait
genus_un <- bind_rows(
  genus_un,
  tibble(
    trait = NA_character_,
    trait_value_raw = "without latex",
    notes = flora_unmapped_note("habit", "presence", "latex absent"),
    pdf_page = 8L,
    printed_page = 29L,
    block = "Diospyros",
    rank = "genus",
    source_section = "Description"
  )
)
own <- bind_rows(own_sp, genus_rows, genus_un)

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
  filter(has_description | rank != "species") |>
  transmute(block, genus, group = NA_character_, species, rank)

copied <- flora_copy_down(
  higher_rows = own |> filter(rank == "genus"),
  own_rows = own,
  members = members
)
rejected <- attr(copied, "rejected")
# "Male (Female) inflorescences and flowers unknown" blocks the male (female)
# flower values; "Flowers unknown" blocks both
unknown <- own |>
  filter(str_detect(
    trait_value_raw,
    "(?i)(inflorescences and )?flowers unknown"
  )) |>
  transmute(
    block,
    sex = str_to_lower(str_extract(
      trait_value_raw,
      "^(Male and female|Male|Female|Flowers)"
    ))
  )
blocked <- function(d) {
  d |>
    left_join(unknown, by = "block", relationship = "many-to-many") |>
    filter(
      is.na(sex) |
        !(sex %in%
          c("male and female", "flowers") &
          str_detect(coalesce(entity_measured, ""), "flower") |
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
    filter(rank %in% c("species", "variety")),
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
      taxon_rank %in% c("species", "variety") & !is.na(trait),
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
    status,
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      block ==
        "Diospyros curranii" ~ "One variety in Sabah and Sarawak: the description is under var. curranii (variety rank).",
      rank == "variety" &
        has_description ~ "Variety described inside the key to varieties; scored at variety rank, silent traits inherited from the species (Ng_2002 question 1).",
      rank ==
        "variety" ~ "Variety in the key to varieties with distribution only; species values inherited (Ng_2002 question 1).",
      block %in%
        unknown$block ~ "Some flowers unknown (male, female or both): no values for those flowers copied down or inherited.",
      TRUE ~ ""
    )
  ) |>
  bind_rows(tibble(
    taxon_name = c(
      "Diospyros sororia",
      "Diospyros curranii var. kalimantanensis"
    ),
    taxon_rank = c("species", "variety"),
    status = c("excluded", "not treated"),
    n_mapped_rows = 0L,
    flag = c(
      "Excluded Species (p. 100): = Ilex borneensis (Aquifoliaceae); not scored.",
      "Named in the Notes of D. curranii (p. 52) as occurring in Kalimantan only, outside the treatment's region; not scored."
    )
  ))
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
