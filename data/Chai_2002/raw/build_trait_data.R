# Chai_2002: extract traits from the Tree Flora of Sabah and Sarawak Sapotaceae
# treatment (P.P.K. Chai & P.C. Yii 2002, TFSS vol. 4: 203--345). Input is the
# PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Chai_2002/raw/trait_data.csv      mapped and unmapped records
#   data/Chai_2002/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Chai_2002/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Wilkie_2011: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of its piece or sentence. Scorers run per organ;
# every chunk that scores nothing stays as an unmapped row. Later sections
# (Distribution, Ecology, Uses, Notes, vernacular names) are kept one sentence
# per row. Keys and figure captions are not read, except the descriptions of
# the two cultivated species printed in keys. Observations from later
# sections are scored by hand in raw/manual_rows.csv. Names are as printed.
#
# Sapotaceae specifics:
# - Latex, indumentum and seed scar have no trait (unmapped).
# - Stipule presence and size: "Stipules absent" -> stipule_absent; a
#   described stipule -> stipule_present; stipule sizes -> leaf_stipule_length
#   / leaf_stipule_width (Chai_2002 question 1).
# - Sepals in two whorls ("outer sepals ..., inner sepals ...") are kept apart
#   by entity_measured (Chai_2002 question 2). Sepal number is not merism:
#   flower_perianth_merism counts the corolla lobes (Mabberley_2007 question 3).
# - Corolla length -> flower_length (entity_measured = corolla), corolla tube
#   length -> flower_length (corolla tube) only when the whole corolla is not
#   measured, corolla lobe size -> flower_petal_length / _width (corolla lobe;
#   DeKok_2023 question 4). A corolla measured "in bud" is not scored.
# - Ovary locules are counted as carpels, except in Diploknema and Sarcosperma,
#   whose genus descriptions give central, apical or basal placentation.
# - Fruit stalk, persistent sepals and style, seed scar, cotyledons and
#   endosperm stay unmapped. Testa colour, hairs and gloss are the seed's.
# - Colours on dried specimens are not scored. Fruit colour is the ripe
#   colour.
suppressPackageStartupMessages(library(tidyverse))
source("data/Chai_2002/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Chai_2002"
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
paras <- paras |> mutate(text = flora_apply_fixes(text, fixes, printed_page))

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("º", "°") |>
    str_replace_all("(?<=\\d)\\s?°", "") |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    str_replace_all("(?<=\\d)–\\s(?=\\d)", "–") |>
    str_replace_all("\\(\\s?[-–]\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    str_replace_all("\\bc\\.(?=\\d)", "c. ") |>
    str_replace_all("\\babout (?=\\d)", "c. ") |>
    # a rarer state in brackets is a commonness alternative
    str_replace_all(
      "\\s?\\(((?:very )?(?:occasionally|rarely|sometimes)) ([a-z][a-z-]+)\\)",
      ", \\1 \\2"
    ) |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|to\\s|up to\\s)?",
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
grab_dims <- \(x) flora_grab_dims(x, rng)

hedged <- \(x) str_detect(x, flora_hedge_re)
qualifier <- \(x) str_match(x, flora_qual_re)[, 2]
negative <- \(x) {
  str_detect(x, "\\b(without|not|absent|lacking|no|non|none|if present)\\b")
}
hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsute|pilose|",
  "villous|villose|sericeous|velutinous|velvety|woolly|puberul|setose|",
  "strigose|scabrid|lanate|floccose|stellate|silky|barbate|ciliate"
)
dry_re <- "\\bdr(y|ying|ied)\\b|\\bin herbarium\\b"
change_re <- paste0(
  "glabrescent|caducous|when young|initially|becoming|at first|early|young|",
  "especially|towards|soon|later"
)
# genera whose genus description gives a placentation other than axile
non_axile <- c("Diploknema", "Sarcosperma")

# ---- organs ---------------------------------------------------------------------

# Sentence organs (the description order of the TFSS guide). The first sentence
# of a description is the habit.
sent_organs <- tribble(
  ~organ           , ~re                                                       ,
  "indumentum"     , "^(all parts|indumentum|young parts)\\b"                  ,
  "latex"          , "^latex\\b"                                               ,
  "bark"           , "^(outer |inner )?bark\\b"                                ,
  "sapwood"        , "^(sapwood|heartwood)\\b"                                 ,
  "twigs"          , "^(young(est|er)? )?twigs?\\b"                            ,
  "stipules"       , "^stipules?\\b"                                           ,
  "terminal buds"  , "^(terminal|leaf) buds?\\b"                               ,
  "leaves"         , "^leaves|^leaf\\b"                                        ,
  "infructescence" , "^infructescences?\\b"                                    ,
  "inflorescences" , "^inflorescences?\\b"                                     ,
  "flower buds"    , "^flower buds?\\b"                                        ,
  "flowers"        , "^((male|female|bisexual) )?flowers?\\b|^sepals\\b"       ,
  "young fruit"    , "^(young|immature) fruits?\\b"                            ,
  "fruits"         , "^fruits?\\b"                                             ,
  "seeds"          , "^seeds?\\b"
)
# Piece and chunk labels inside a sentence (first match wins)
part_organs <- tribble(
  ~organ                 , ~re                                                                             ,
  "inner bark"           , "^inner bark\\b"                                                                ,
  "bark"                 , "^(outer )?bark\\b"                                                             ,
  "sapwood"              , "^(sapwood|heartwood)\\b"                                                       ,
  "buttresses"           , "^(with )?(small |steep |low )?buttress"                                        ,
  "bole"                 , "^bole\\b"                                                                      ,
  "crown"                , "^crown\\b"                                                                     ,
  "trunk"                , "^trunk\\b"                                                                     ,
  "twigs"                , "^(young(est|er)? |older )?twigs?\\b"                                           ,
  "bud scales"           , "^bud[- ]scales?\\b"                                                            ,
  "terminal buds"        , "^terminal buds?\\b"                                                            ,
  "stipules"             , "^stipules?\\b"                                                                 ,
  "stipels"              , "^stipels?\\b"                                                                  ,
  "lamina"               , "^(leaf )?blades?\\b"                                                           ,
  "base"                 , "^bases?\\b"                                                                    ,
  "margin"               , "^margins?\\b"                                                                  ,
  "acumen"               , "^(with an? [a-z ]*)?acumen\\b"                                                 ,
  "outer sepals"         , "^(persistent )?outer sepals?\\b"                                               ,
  "inner sepals"         , "^(persistent )?inner sepals?\\b"                                               ,
  "persistent"           , "^persistent\\b"                                                                ,
  "sepals"               , "^sepals?\\b|^calyx\\b"                                                         ,
  "corolla lobes"        , "^corolla lobes?\\b"                                                            ,
  "corolla tube"         , "^corolla tube\\b"                                                              ,
  "lobes"                , "^(inner |outer )?lobes?\\b"                                                    ,
  "tube"                 , "^tube\\b"                                                                      ,
  "apex"                 , "^(apex|apices)\\b"                                                             ,
  "midrib"               , "^midribs?\\b"                                                                  ,
  "lateral veins"        , "^(lateral|main lateral) veins?\\b|^veins?\\b"                                  ,
  "intercostal venation" , "^(intercostal|tertiary|higher order|minor)"                                    ,
  "petiole"              , "^petioles?\\b"                                                                 ,
  "brachyblasts"         , "^brachyblasts?\\b"                                                             ,
  "bracts"               , "^(bracts?|bracteoles?)\\b"                                                     ,
  "pedicels"             , "^pedicels?\\b"                                                                 ,
  "corolla"              , "^(corolla|petals?)\\b"                                                         ,
  "staminal tube"        , "^staminal tube\\b"                                                             ,
  "staminodes"           , "^staminodes?\\b"                                                               ,
  "stamens"              , "^stamens?\\b"                                                                  ,
  "filaments"            , "^(free )?filaments?\\b"                                                        ,
  "anthers"              , "^anthers?\\b"                                                                  ,
  "disk"                 , "^(disk|disc|nectary)\\b"                                                       ,
  "ovary"                , "^ovary\\b"                                                                     ,
  "ovules"               , "^ovules?\\b"                                                                   ,
  "styles"               , "^styles?\\b"                                                                   ,
  "stigma"               , "^stigmas?\\b"                                                                  ,
  "pericarp"             , "^(pericarp|rind|mesocarp|exocarp|endocarp)\\b"                                 ,
  "stalk"                , "^(fruit )?stalks?\\b"                                                          ,
  "testa"                , "^testa\\b"                                                                     ,
  "scar"                 , "^(seed )?scars?\\b"                                                            ,
  "cotyledons"           , "^(cotyledons?|endosperm|embryo)\\b"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}

split_clauses <- function(text, first_par = TRUE) {
  # "Flowers: pedicels ..., sepals ..." -> sentence organ + pieces
  text <- str_replace_all(
    text,
    "(?<=^|\\. )([A-Z][a-z]+( [a-z]+)?):\\s",
    "\\1; "
  )
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    # the first sentence is the habit, unless it names an organ (the
    # descriptions of varieties in the key to varieties start "Leaves")
    s_org <- if (si == 1 && first_par && is.na(match_organ(s, sent_organs))) {
      "habit"
    } else {
      match_organ(s, sent_organs)
    }
    # an unrecognised sentence keeps its first word as organ
    if (is.na(s_org)) {
      s_org <- str_to_lower(word(s, 1)) |> str_remove("[^a-z]+$")
    }
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- match_organ(pieces[pi], part_organs)
      if (is.na(p_org)) {
        p_org <- if (pi > 1 && identical(s_org, "leaves")) "lamina" else s_org
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      cur_text <- chunks[1]
      chunk_rows <- vector("list", length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- if (ci == 1) p_org else match_organ(chunks[ci], part_organs)
        # "lobes" and "tube" belong to the corolla of their piece
        if (identical(c_org, "lobes")) {
          c_org <- if (cur %in% c("corolla", "corolla tube", "corolla lobes")) {
            "corolla lobes"
          } else {
            NA_character_
          }
        }
        if (identical(c_org, "tube")) {
          c_org <- if (cur %in% c("corolla", "corolla lobes")) {
            "corolla tube"
          } else {
            NA_character_
          }
        }
        named <- !is.na(c_org) || ci == 1
        if (!is.na(c_org)) {
          cur <- c_org
          cur_text <- chunks[ci]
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
          organ_text = cur_text,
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
# cite a metadata question in the notes of the rows
qn <- \(r, n) {
  mut(
    r,
    notes = str_squish(paste(
      coalesce(notes, ""),
      paste0("Chai_2002 question ", n, ".")
    ))
  )
}
# a count chunk: "15(–16)", "stamens 10", "c. 15", "to 15"
count_of <- function(lx, label) {
  m <- str_match(
    lx,
    paste0(
      "^(?:",
      label,
      " )?((?:c\\.|to) ?)?(",
      cnt,
      ")",
      # not a size, a pair count, "2-loculed" or a range cut short at "(–28)"
      "(?![\\d.–(-]|\\s?(mm|cm|×|\\(|or |pairs?\\b|locul))"
    )
  )
  if (is.na(m[1, 1])) NA_character_ else paste0(coalesce(m[1, 2], ""), m[1, 3])
}
# the length, or length and width, of an organ chunk
size_rows <- function(x, tr_len, tr_wid = NA_character_, em = NA_character_) {
  if (!is.null(grab_dims(x))) {
    return(dim_rows(c(tr_len, tr_wid), x, em = em))
  }
  out <- NULL
  l <- grab(x, "long")
  if (!is.na(l)) {
    out <- num_rows(tr_len, l, em = em, cq_text = x)
  }
  if (!is.na(tr_wid)) {
    w <- grab(x, "(diam(eter|\\.)?|across|wide|broad)")
    if (!is.na(w)) {
      out <- bind_rows(
        out,
        num_rows(
          tr_wid,
          str_remove(w, "\\s?(diam|across|wide|broad).*"),
          em = em,
          notes = "Diameter or width 'across' scored as the width.",
          cq_text = x
        )
      )
    }
  }
  out
}

# ---- scorers --------------------------------------------------------------------

# A chunk that states only the indumentum of its organ ("rusty-brown
# tomentose", "glabrous"): no scales, no alternative ("glabrous to sparsely
# hairy"), no part of the organ ("at apex", "on the veins"). `piece` is checked
# for a change with age and for a commonness word.
hairs_only <- function(core, piece, qual_text = piece) {
  lp <- str_to_lower(piece)
  str_detect(
    core,
    paste0("^(with |covered |densely |sparsely )?.*(", hair_re, ")|^glabrous$")
  ) &&
    !str_detect(core, "scale|lepidot|scurf|\\bwithout\\b|\\bnot\\b") &&
    !str_detect(
      lp,
      paste0(
        "glabr[a-z]* (or|to) |(",
        hair_re,
        ")[a-z]* (or|to) [a-z -]*glabr|\\bor (with|glabr)"
      )
    ) &&
    !str_detect(lp, change_re) &&
    !str_detect(str_to_lower(qual_text), flora_qual_re) &&
    !str_detect(
      core,
      paste0(
        "\\b(on|along|near|towards|at|in|inside|outside|within|above|below|",
        "beneath) (the )?(apex|base|veins?|midrib|margins?|axils?|lower|",
        "upper|young|nodes|tips?|both)|\\b(inside|outside|within|above|below|",
        "beneath)$"
      )
    )
}
marks_re <- paste0(
  "\\s*\\b(with|and) [^,;]*\\b(streak|stripe|mark|fleck|spot|blotch|dot|mottle)",
  "[a-z]*\\b.*$"
)
perianth_colour_ok <- function(lx) {
  !str_detect(lx, "^(or|to|and) ") &&
    !str_detect(
      lx,
      paste0(
        hair_re,
        "|",
        dry_re,
        "|\\bat (the )?(base|apex)\\b|tinge|stripe|spot|blotch|fleck|streak|",
        "mark|veins?|outside|inside|outer|inner|exposed|margin|surface|tip|",
        "flushed|suffused|mottled|when|covered|appear|becoming|turning|throat"
      )
    )
}
# ripe colour: after "ripening" or "turning", or before "when ripe"; plain
# colour otherwise
fruit_colour_text <- function(lx) {
  lx <- str_remove(lx, marks_re)
  if (
    str_detect(
      lx,
      paste0(dry_re, "|\\byoung\\b|when fresh|inner|outer|surface|unripe")
    )
  ) {
    return(NA_character_)
  }
  if (str_detect(lx, "ripening|turning|becoming|when ripe|ripe")) {
    if (str_detect(lx, "when ripe")) {
      return(str_remove(lx, "\\s*when ripe.*$"))
    }
    # "ripening yellow then reddish": the last colour is the ripe one
    lx <- str_remove(lx, "\\s*\\b(upon|on|when) ripening.*$")
    lx <- str_remove(lx, "^.*?\\b(ripening|turning|becoming)\\b")
    if (str_detect(lx, "\\bthen\\b")) {
      lx <- str_remove(lx, "^.*\\bthen\\b")
    }
    return(lx)
  }
  if (str_detect(lx, hair_re)) NA_character_ else lx
}

score_chunk <- function(cl) {
  organ <- cl$organ
  x <- cl$text
  lx <- str_to_lower(x)
  so <- coalesce(cl$sent_organ, "")
  lp <- str_to_lower(cl$piece_text)
  # another taxon named in the chunk is not this taxon's value
  if (is.na(organ) || hedged(lx) || str_detect(x, "\\b[A-Z]\\. [a-z]{4,}\\b")) {
    return(NULL)
  }
  dried <- str_detect(lx, dry_re)
  acc <- flora_collector()
  add <- acc$add
  switch(
    organ,
    habit = {
      pre <- str_remove(
        str_extract(lx, "^[^0-9]*"),
        "\\s*\\b(up to|to|c\\.)\\s*$"
      )
      add(cat_rows("plant_growth_form", pre))
      h <- grab(x, "(tall|high)\\b")
      # "Tree to 20 m, usually smaller": the first habit chunk may lack "tall"
      if (is.na(h) && cl$chunk <= 2) {
        h <- str_extract(
          x,
          paste0("\\bto ", rng, "\\s?m\\b(?!\\s?(diam|thick))")
        )
      }
      if (!is.na(h) && !str_detect(lx, "buttress|bole")) {
        add(num_rows("plant_height", h, cq_text = x))
      }
      d <- grab(x, "(in )?(diam(eter|\\.)?|dbh)")
      if (!is.na(d) && !str_detect(lx, "buttress|bole|twig")) {
        add(num_rows(
          "plant_diameter_breast_height",
          str_remove(d, "\\s?(in )?(diam|dbh).*"),
          cq_text = x
        ))
      }
    },
    buttresses = if (so == "habit") {
      # "buttresses small or absent", "if present" are alternatives
      if (
        !negative(lp) &&
          !str_detect(lp, "\\bor\\b") &&
          is.na(qualifier(lp)) &&
          !hedged(lp)
      ) {
        add(row("stem_base_form", "buttresses", "buttressed", raw = x))
      }
    },
    bole = if (so == "habit" && is.na(qualifier(lx)) && !hedged(lp)) {
      add(cat_rows("stem_base_form", lx))
    },
    crown = if (so == "habit") add(cat_rows("plant_canopy_form", lx)),
    bark = if (
      so == "bark" &&
        !dried &&
        !str_detect(lx, "aromatic|lenticel|inside|when cut|slash|latex|exud")
    ) {
      # ground colour only: "greenish to reddish brown, with grey mottles"
      add(cat_rows("bark_colour", str_remove(lx, "\\s*\\bwith\\b.*$")))
      add(cat_rows("bark_texture", lx))
    },
    twigs = if (so == "twigs" && !dried) {
      core <- str_squish(str_remove(lx, "^(young(est|er)? )?twigs? "))
      core <- str_squish(str_remove(core, "^\\(young\\) "))
      if (hairs_only(core, cl$piece_text)) {
        add(cat_rows("stem_hairs", core))
      }
    },
    `terminal buds` = if (so %in% c("terminal buds", "twigs")) {
      add(size_rows(x, "bud_length", "bud_width", em = "leaf bud"))
    },
    stipules = if (so == "stipules") {
      ls <- str_to_lower(cl$sent_text)
      if (cl$chunk == 1 && cl$piece == 1) {
        if (str_detect(ls, "^stipules? absent$")) {
          add(row(
            "leaf_stipule_presence",
            "absent",
            "stipule_absent",
            raw = x,
            notes = "Chai_2002 question 1."
          ))
        } else if (
          !str_detect(
            ls,
            "absent|not (seen|known)|unknown|\\bor\\b|if present|\\bnone\\b"
          ) &&
            !hedged(ls)
        ) {
          add(row(
            "leaf_stipule_presence",
            "stipules",
            "stipule_present",
            raw = cl$sent_text,
            notes = "Chai_2002 question 1."
          ))
        }
      }
      if (!str_detect(lx, "scar")) {
        add(qn(
          size_rows(x, "leaf_stipule_length", "leaf_stipule_width"),
          1
        ))
      }
    },
    leaves = if (so == "leaves" && !dried) {
      if (!str_detect(lx, hair_re)) {
        add(cat_rows("leaf_arrangement", lx))
        add(cat_rows("leaf_phyllotaxis", lx))
      }
      if (str_detect(lx, "\\bsimple\\b")) {
        add(cat_rows("leaf_compoundness", lx))
      }
      if (
        str_detect(
          lx,
          "^(leaves )?((thinly|thickly) )?(membranaceous|chartaceous|coriaceous)( to ((sub|thinly |thickly )?(membranaceous|chartaceous|coriaceous)))?$"
        )
      ) {
        add(cat_rows("leaf_constitution", lx))
      }
      # "Leaves 2–23 × 1.5–10 cm" in the key to varieties
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      }
    },
    lamina = if (so == "leaves" && !dried) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      } else if (
        !str_detect(
          lx,
          paste0(
            "\\d|shiny|shining|dull|glossy|above|below|beneath|lobe|wax|",
            "glabr|",
            hair_re
          )
        )
      ) {
        add(cat_rows("leaf_shape", lx))
      }
    },
    base = if (so == "leaves" && !dried && !str_detect(lx, "gland|petiole|vein")) {
      add(cat_rows("leaf_base_shape", lx))
    },
    margin = if (so == "leaves" && !dried) {
      add(cat_rows("leaf_margin", lx))
      add(cat_rows("leaf_margin_posture", lx))
    },
    apex = if (so == "leaves" && !dried) {
      add(cat_rows("leaf_apex_shape", lx))
    },
    `lateral veins` = if (so == "leaves") {
      # "ascending at an angle of 50–55 from midrib"
      m <- str_match(
        lx,
        paste0("at an angle of (c\\. |up to |to )?(", cnt, ")")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "leaf_secondary_vein_angle",
          x,
          paste0(str_remove(coalesce(m[1, 2], ""), "^up "), m[1, 3]),
          unit = "deg",
          notes = "Angle of the lateral veins with the midrib (Soepadmo_2000 question 10)."
        ))
      }
    },
    petiole = if (so == "leaves") {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("petiole_length", l, cq_text = x))
    },
    inflorescences = if (so == "inflorescences") {
      if (!str_detect(lx, "unknown|\\bor\\b")) {
        add(cat_rows("inflorescence_type", lx))
      }
      l <- grab(x, "long")
      if (
        !is.na(l) &&
          !str_detect(lx, "branch|brachyblast|shoot|peduncle|\\bor\\b")
      ) {
        add(num_rows("inflorescence_length", l, cq_text = x))
      }
      lf <- str_replace(lx, "\\b(\\d+)- or (\\d+)-flowered", "\\1–\\2-flowered")
      m <- str_match(
        lf,
        paste0("(?<![\\d–(])(", cnt, "|single)[- ]flowered\\b")
      )
      if (
        !is.na(m[1, 1]) &&
          !str_detect(lf, "\\d[–-](few|several|many)|branch")
      ) {
        v <- if (m[1, 2] == "single") "1" else m[1, 2]
        add(count_rows(
          "flowers_per_inflorescence",
          x,
          v,
          unit = "{count}/{count}"
        ))
      }
    },
    pedicels = if (so %in% c("inflorescences", "flowers", "pedicels")) {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("pedicel_length", l, cq_text = x))
    },
    `flower buds` = if (so == "flower buds" && !dried) {
      add(size_rows(x, "bud_length", "bud_width", em = "flower bud"))
    },
    flowers = if (
      so == "flowers" && !str_detect(lx, "unknown|not (seen|known)")
    ) {
      add(cat_rows("flower_structural_sex_type", lx))
      add(cat_rows("flower_perianth_symmetry", lx))
      add(cat_rows("flower_scent_production", lx))
      lc <- str_remove(lx, marks_re)
      # the colour of the flower, not of its parts
      if (
        perianth_colour_ok(lc) &&
          cl$piece == 1 &&
          !str_detect(
            lc,
            "anther|stamen|carpel|stigma|style|sepal|calyx|lobe|bract|disc|pedicel"
          )
      ) {
        add(mut(cat_rows("flower_colour", lc), trait_value_raw = x))
      }
      w <- grab(x, "(diam(eter|\\.)?|across)")
      if (!is.na(w) && cl$piece == 1) {
        add(num_rows(
          "flower_diameter",
          str_remove(w, "\\s?(diam|across).*"),
          cq_text = x
        ))
      }
    },
    sepals = ,
    `outer sepals` = ,
    `inner sepals` = if (
      so == "flowers" && !str_detect(str_to_lower(cl$organ_text), "^persistent")
    ) {
      em <- switch(
        organ,
        sepals = NA_character_,
        `outer sepals` = "outer sepals",
        `inner sepals` = "inner sepals"
      )
      r <- size_rows(x, "flower_sepal_length", "flower_sepal_width", em = em)
      if (!is.null(r) && !is.na(em)) {
        r <- r |>
          mutate(
            notes = str_squish(paste(
              coalesce(notes, ""),
              "Sepal whorls kept apart (Chai_2002 question 2)."
            ))
          )
      }
      add(r)
    },
    corolla = if (so == "flowers" && !str_detect(lp, "in bud")) {
      add(size_rows(x, "flower_length", em = "corolla"))
      lc <- str_remove(lx, "^(corolla|petals?) ")
      add(cat_rows("flower_shape", lc))
      if (perianth_colour_ok(lc) && !str_detect(lc, "\\d")) {
        add(mut(cat_rows("flower_colour", lc), trait_value_raw = x))
      }
    },
    `corolla tube` = if (so == "flowers" && !str_detect(lp, "in bud")) {
      add(size_rows(x, "flower_length", em = "corolla tube"))
    },
    `corolla lobes` = if (so == "flowers" && !str_detect(lp, "in bud")) {
      if (!str_detect(lx, "^(inner|outer) lobes")) {
        add(qn(
          size_rows(
            x,
            "flower_petal_length",
            "flower_petal_width",
            em = "corolla lobe"
          ),
          3
        ))
      }
    },
    stamens = if (so == "flowers" && !str_detect(lx, "sterile|rudimentary")) {
      v <- count_of(lx, "stamens?")
      if (!is.na(v)) {
        add(count_rows("flower_fertile_stamens_count", x, v))
      }
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_stamen_length", l, cq_text = x))
    },
    anthers = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_anther_length", l, cq_text = x))
      add(cat_rows("flower_anther_orientation", lx))
    },
    ovary = if (
      so %in% c("flowers", "habit") || cl$rank_ %in% c("family", "genus")
    ) {
      # one locule per carpel: placentation axile or not stated
      m <- str_match(
        lx,
        paste0("(?<![\\d–(])(", cnt, ")-(loculed|locular|celled)\\b")
      )
      if (!is.na(m[1, 1]) && cl$genus_ %notin% non_axile) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          m[1, 2],
          notes = "Ovary locules counted as carpels."
        ))
      }
      if (so == "flowers" && !str_detect(lx, "locul|celled")) {
        add(qn(size_rows(x, "flower_ovary_length", "flower_ovary_width"), 6))
      }
      if (str_detect(lx, "\\bsuperior\\b")) {
        add(row("flower_ovary_position", "superior", "superior", raw = x))
      }
    },
    styles = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_style_length", l, cq_text = x))
    },
    fruits = if (so == "fruits") {
      add(cat_rows("fruit_type", lx))
      if (!dried) {
        add(size_rows(x, "fruit_length", "fruit_width"))
      }
      m <- str_match(lx, paste0("(?<![\\d–(])(", cnt, ")-seeded\\b"))
      if (!is.na(m[1, 1])) {
        add(count_rows("seeds_per_fruit", x, m[1, 2], unit = "{count}/{count}"))
      }
      fc <- fruit_colour_text(lx)
      if (!is.na(fc)) {
        add(mut(cat_rows("fruit_colour", fc), trait_value_raw = x))
      }
      if (
        !dried &&
          hairs_only(
            str_squish(str_remove(lx, "^fruits? ")),
            cl$piece_text,
            lx
          )
      ) {
        add(cat_rows("fruit_surface_hairs", lx))
      }
      if (!dried && !str_detect(lx, "\\d|×|when dry")) {
        add(cat_rows("fruit_shape", lx))
        add(cat_rows("fruit_surface_texture", lx))
      }
      if (!dried && str_detect(lx, "\\d-(ribbed|ridged)")) {
        add(cat_rows("fruit_surface_texture", str_remove_all(lx, "[\\d–(]+-")))
      }
    },
    pericarp = if (so == "fruits" && !dried) {
      if (str_detect(str_to_lower(cl$organ_text), "^pericarp")) {
        if (
          str_detect(lx, "\\bfleshy\\b") &&
            !str_detect(lp, "\\bor\\b|woody") &&
            is.na(qualifier(lp))
        ) {
          add(qn(cat_rows("fruit_fleshiness", lx), 4))
        }
        # the pericarp is the fruit surface ("pericarp thin, densely yellowish
        # tomentose")
        core <- str_squish(str_remove(lx, "^pericarp "))
        if (hairs_only(core, cl$piece_text, lx)) {
          add(qn(cat_rows("fruit_surface_hairs", core), 4))
        }
        t <- grab(x, "thick")
        if (!is.na(t)) {
          add(num_rows(
            "fruit_wall_thickness",
            str_remove(t, "\\s?thick.*"),
            em = "pericarp",
            cq_text = x
          ))
        }
        if (str_detect(lx, "ripe|ripening")) {
          fc <- fruit_colour_text(lx)
          if (!is.na(fc)) {
            add(mut(cat_rows("fruit_colour", fc), trait_value_raw = x))
          }
        }
      }
    },
    seeds = if (so == "seeds") {
      ls <- str_replace(lx, "^(seeds? )(\\d+) or (\\d+)\\b", "\\1\\2–\\3")
      v <- if (cl$chunk == 1) count_of(ls, "seeds?") else NA_character_
      if (!is.na(v)) {
        add(count_rows("seeds_per_fruit", x, v, unit = "{count}/{count}"))
      }
      if (!dried) {
        add(size_rows(x, "seed_length", "seed_width"))
        if (!str_detect(lx, "\\d")) {
          add(cat_rows("seed_shape", lx))
          add(cat_rows("seed_colour", lx))
          add(cat_rows("seed_surface_texture", lx))
        }
      }
    },
    testa = if (so == "seeds" && !dried) {
      core <- str_squish(str_remove(lx, "^testa "))
      add(qn(cat_rows("seed_colour", core), 4))
      add(qn(cat_rows("seed_surface_reflectivity", core), 4))
      add(cat_rows("seed_surface_texture", core))
      if (core == "glabrous") {
        add(qn(row("seed_surface_hairs", "glabrous", "glabrous", raw = x), 4))
      }
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

# Leaf indumentum is stated per surface ("glabrous above, densely rusty-brown
# tomentose below"): hairy when a surface is hairy, glabrous when both are;
# nothing when a surface is glabrescent (a change with age), a list of
# alternatives ("glabrous or sparsely tomentose beneath"), or only hairy on the
# midrib or veins. Scales and scurf are not hairs.
leaf_hairs <- function(piece) {
  lp <- str_to_lower(flora_drop_asides(piece))
  ch <- flora_split_pieces(lp, ",")
  ch <- str_squish(str_remove(ch, "^leaves "))
  ch <- ch[str_detect(ch, paste0("glabr|", hair_re))]
  if (!length(ch) || any(str_detect(ch, paste0(change_re, "|sub-?glabrous")))) {
    return(NULL)
  }
  surf_of <- function(c) {
    case_when(
      str_detect(c, "\\b(on )?both (sides|surfaces)\\b") ~ "both",
      str_detect(c, "\\b(above|upper surface|on upper side)\\b") ~ "upper",
      str_detect(c, "\\b(below|beneath|underneath|lower surface|on lower side)\\b") ~ "lower",
      TRUE ~ NA_character_
    )
  }
  state <- c(upper = NA_character_, lower = NA_character_)
  for (c in ch) {
    s <- surf_of(c)
    if (is.na(s)) {
      return(NULL)
    }
    alt <- str_detect(
      c,
      paste0(
        "glabr[a-z]* (or|to) |(",
        hair_re,
        ")[a-z]* (or|to) [a-z -]*glabr|\\bor (with|glabr)"
      )
    )
    local <- str_detect(
      c,
      "midrib|vein|axil|margin|\\bbase\\b|basal|domatia|except|\\bbut\\b"
    )
    # "glabrous on both surfaces or sparsely brown-hairy beneath": any "or"
    # gives an alternative
    alt <- alt || str_detect(c, "\\bor\\b")
    st <- if (alt || local || str_detect(c, flora_qual_re) || hedged(c)) {
      "unclear"
    } else if (
      str_detect(c, hair_re) &&
        !str_detect(c, "^glabrous\\b|\\bwithout\\b|scal|lepidot|scurf")
    ) {
      "hairy"
    } else if (str_detect(c, "^glabrous\\b")) {
      "glabrous"
    } else {
      "unclear"
    }
    targets <- if (s == "both") c("upper", "lower") else s
    state[targets] <- st
  }
  if (any(state %in% "hairy")) {
    return(row("leaf_hairs_adult_leaves", "hairy", raw = piece))
  }
  if (all(state %in% "glabrous")) {
    return(row("leaf_hairs_adult_leaves", "glabrous", raw = piece))
  }
  NULL
}

# Intramarginal vein from the lateral-vein piece, as defined by the family
# description: lateral veins "diminishing and becoming inconspicuous towards
# leaf margin" (absent) or "arching and joining to form a smooth intramarginal
# vein" (present). Vein-loops are neither (unmapped); alternatives are not
# scored (Ng_2002 question 3).
intramarginal <- function(piece) {
  lp <- str_to_lower(piece)
  if (
    hedged(lp) ||
      !is.na(qualifier(lp)) ||
      str_detect(
        lp,
        "\\bor\\b.*(arch|intramarginal|diminish)|(arch|intramarginal|diminish).*\\bor\\b|loops?\\b"
      )
  ) {
    return(NULL)
  }
  if (
    str_detect(
      lp,
      "(joining|join|joined|forming|form|united) (in)?to (form )?(an? )?(smooth |distinct |continuous )?intramarginal veins?\\b"
    )
  ) {
    out <- row(
      "leaf_intramarginal_vein",
      "intramarginal vein",
      "intramarginal_vein_present",
      raw = piece,
      notes = "Ng_2002 question 3"
    )
    if (str_detect(lp, "close to|near|along (the )?(leaf )?margin")) {
      out <- bind_rows(
        out,
        row(
          "leaf_intramarginal_vein_position",
          "close to margin",
          "close_to_margin",
          raw = piece
        )
      )
    }
    return(out)
  }
  if (
    str_detect(lp, "diminishing( and becoming inconspicuous)? towards?") &&
      !str_detect(lp, "intramarginal|join")
  ) {
    return(row(
      "leaf_intramarginal_vein",
      "diminishing towards leaf margin",
      "intramarginal_vein_absent",
      raw = piece,
      notes = "Ng_2002 question 3"
    ))
  }
  NULL
}

# Flower merism from the corolla lobes ("corolla 4–5-lobed", "lobes 12–16",
# "petals 6"); one row per paragraph (Mabberley_2007 question 3).
merism_rows <- function(cl) {
  pieces <- cl |>
    filter(sent_organ == "flowers" | rank_ %in% c("family", "genus")) |>
    distinct(sentence, piece, piece_text, piece_organ)
  for (i in seq_len(nrow(pieces))) {
    lp <- str_to_lower(pieces$piece_text[i])
    if (str_detect(lp, "in bud")) {
      next
    }
    ch <- flora_split_pieces(lp, ",")
    lab <- NA_character_
    for (c in ch) {
      if (str_detect(c, "^(corolla|petals?)\\b")) {
        lab <- "corolla"
      } else if (str_detect(c, "^(sepals?|calyx|stamens?|staminodes?|ovary|style|filaments|anthers)\\b")) {
        lab <- NA_character_
      }
      if (is.na(lab)) {
        next
      }
      m <- str_match(
        c,
        paste0(
          "(?<![\\d–(])(",
          cnt,
          ")-lobed\\b|^(?:corolla )?(?:lobes|petals) (",
          cnt,
          ")(?![\\d.–]|\\s?(mm|cm|×|-))"
        )
      )
      if (!is.na(m[1, 1])) {
        v <- coalesce(m[1, 2], m[1, 3])
        r <- count_rows(
          "flower_perianth_merism",
          c,
          v,
          notes = "Corolla lobes counted (Mabberley_2007 question 3)."
        )
        if (!is.null(r)) {
          r$sentence <- pieces$sentence[i]
          r$piece <- pieces$piece[i]
          return(r)
        }
      }
    }
  }
  NULL
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?", unit_re)) ~ "size",
    str_detect(lx, paste0("glabr|lepidot|scale|scurf|indument|", hair_re)) ~
      "indumentum",
    str_detect(
      lx,
      "coriaceous|chartaceous|membran|woody|fleshy|corky|rigid|fibrous|leathery|papery|soft"
    ) ~ "texture",
    str_detect(lx, "vein|venation|reticulat|scalariform|tessellate") ~
      "venation",
    str_detect(lx, "caducous|persistent|fugaceous|deciduous") ~ "persistence",
    str_detect(lx, "\\d") ~ "count",
    str_detect(
      lx,
      "\\b(white|yellow|green|brown|red|black|grey|purple|orange|pink|crimson|cream|mauve)"
    ) ~ "colour",
    TRUE ~ "description"
  )
}

rare_q <- c(
  "sometimes",
  "rarely",
  "occasionally",
  "very rarely",
  "very occasionally",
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
  cl$genus_ <- word(p$block, 1)
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    if (!score) {
      return(NULL)
    }
    r <- score_chunk(as.list(cl[i, ]))
    # A chunk that inherits its organ gives a number only when the number
    # comes first ("5–25 cm long"), or follows a blade shape ("oblong 18–33 ×
    # 6–13 cm")
    if (
      !is.null(r) &&
        !cl$named[i] &&
        !(cl$organ[i] %in%
          c("lamina", "seeds", "fruits") &&
          str_detect(cl$text[i], "^[a-z-]+( to [a-z-]+)? \\(?\\d")) &&
        !str_detect(str_to_lower(cl$text[i]), "^((up )?to |c\\. ?)?[\\d(]")
    ) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    r
  })
  cl$hair_done <- FALSE
  if (score) {
    # leaf indumentum per surface: the first piece of a leaf sentence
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
    for (i in cl$id[
      cl$organ %in% "lateral veins" & cl$named & cl$sent_organ %in% "leaves"
    ]) {
      v <- intramarginal(cl$piece_text[i])
      if (!is.null(v)) {
        cl$rows[[i]] <- bind_rows(cl$rows[[i]], v)
      }
    }
    mr <- merism_rows(cl)
    if (!is.null(mr)) {
      ids <- cl$id[cl$sentence == mr$sentence[1] & cl$piece == mr$piece[1]]
      hit <- ids[str_detect(
        str_to_lower(cl$text[ids]),
        "-lobed|^(corolla )?(lobes|petals) [\\d(]"
      )]
      i1 <- if (length(hit)) hit[1] else ids[1]
      cl$rows[[i1]] <- bind_rows(cl$rows[[i1]], select(mr, -sentence, -piece))
    }
  }
  # locate each chunk after the previous one for its page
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
  mapped <- cl |>
    filter(scored) |>
    select(id, sentence, piece, piece_text, pdf_page, printed_page, rows) |>
    unnest(rows)
  # a paragraph with nothing scored still needs the row columns
  mapped <- bind_rows(
    flora_row(NA_character_, NA, raw = NA_character_)[0, ],
    mapped
  )
  mapped <- mapped |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      cq = if_else(
        (value_type == "mode" | coalesce(unit, "") == "{count}/{count}") &
          is.na(cq) &
          any(cq %in% rare_q),
        "usually",
        cq
      ),
      piece_qualified = FALSE
    ) |>
    ungroup()
  # only the first size of a trait in a piece is scored; later sizes stay
  # unmapped
  dup_size <- mapped |>
    filter(unit %in% c("mm", "cm", "m")) |>
    arrange(id) |>
    group_by(sentence, piece, trait, entity_measured) |>
    filter(id != first(id)) |>
    pull(id)
  # one seed count per paragraph: the fruit sentence ("1-seeded") before the
  # seed sentence ("Seeds 1–5"); one corolla length: the whole corolla before
  # its tube
  dup_count <- mapped |>
    filter(trait == "seeds_per_fruit") |>
    arrange(id) |>
    filter(id != first(id)) |>
    pull(id)
  dup_tube <- if (
    any(mapped$trait == "flower_length" & mapped$entity_measured %in% "corolla")
  ) {
    mapped$id[mapped$entity_measured %in% "corolla tube"]
  } else {
    integer()
  }
  drop_ids <- c(dup_size, dup_count, dup_tube)
  mapped <- mapped |>
    filter(
      !(id %in% dup_size & unit %in% c("mm", "cm", "m")),
      !(id %in% dup_count & trait == "seeds_per_fruit"),
      !(id %in% dup_tube & entity_measured %in% "corolla tube")
    ) |>
    select(-sentence, -piece)
  scored[cl$id %in% drop_ids & cl$id %notin% mapped$id] <- FALSE
  # asides inside a scored chunk are kept as unmapped rows
  asides <- cl |>
    filter(scored) |>
    mutate(aside = str_extract_all(text, "\\([^()]*[a-z]{3,}[^()]*\\)")) |>
    select(organ, sent_organ, aside, pdf_page, printed_page) |>
    unnest(aside)
  unmapped <- bind_rows(
    cl |> filter(!scored, !hair_done) |> mutate(aside = NA_character_),
    asides |> mutate(text = aside)
  ) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      notes = flora_unmapped_note(
        case_when(
          organ %in%
            c(
              "lamina",
              "base",
              "margin",
              "apex",
              "acumen",
              "midrib",
              "lateral veins",
              "intercostal venation"
            ) &
            sent_organ %in% "leaves" ~ paste(
            "leaf",
            str_replace(organ, "lamina", "blade")
          ),
          organ %in% c("base", "apex", "margin") ~ paste(sent_organ, organ),
          organ == "stalk" ~ "fruit stalk",
          organ == "persistent" ~ "fruit persistent calyx or style",
          organ %in%
            c("outer sepals", "inner sepals", "sepals") &
            sent_organ == "fruits" ~ "fruit persistent calyx or style",
          organ == "scar" ~ "seed scar",
          organ == "testa" ~ "seed testa",
          organ == "cotyledons" ~ "seed embryo",
          organ == "terminal buds" ~ "leaf bud",
          TRUE ~ organ
        ),
        character_of(text),
        case_when(
          !score ~ "incompletely known species; not scored (Chai_2002 question 5)",
          !is.na(aside) ~ "aside in a scored clause",
          hedged(text) ~ "hedged",
          str_detect(text, "\\b[A-Z]\\. [a-z]{4,}\\b") ~ "names another taxon",
          str_detect(
            str_to_lower(text),
            dry_re
          ) ~ "colour or surface on drying (herbarium)",
          organ == "latex" |
            str_detect(str_to_lower(text), "\\blatex\\b") ~
            "latex; candidate trait",
          organ == "stalk" &
            character_of(text) == "size" ~ "fruit stalk size; candidate trait",
          organ == "twigs" &
            character_of(text) == "size" ~ "twig diameter; candidate trait",
          organ == "acumen" &
            character_of(text) == "size" ~ "acumen length; candidate trait",
          organ == "buttresses" ~ "buttress size or presence with alternatives",
          organ == "scar" ~ "seed scar; candidate trait",
          organ == "lateral veins" &
            str_detect(text, "pairs") ~ "lateral vein pairs; candidate trait",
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
    rank %in% c("family", "genus", "species", "variety")
  ) |>
  group_by(block) |>
  mutate(first_par = row_number() == 1) |>
  ungroup()

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(
    desc_paras[i, ],
    score = desc_paras$status[i] != "incompletely known"
  )
})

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

# ---- higher ranks, assembly -------------------------------------------------------

taxa <- paras |>
  filter(rank %in% c("species", "variety")) |>
  distinct(block, rank, status) |>
  mutate(
    genus = word(block, 1),
    species = word(block, 1, 2),
    has_description = block %in% desc_paras$block
  )
# Isonandra lanceolata and Payena obscura are described as species; their
# varieties (in the keys to varieties) inherit from the species.
key_varieties <- taxa$block[taxa$rank == "variety"]
members <- taxa |>
  filter(
    has_description,
    rank == "species",
    status != "incompletely known"
  ) |>
  transmute(block, genus, group = NA_character_, species, rank)

# Family and genus statements tied to named genera or to part of the group
# ("(Chrysophyllum and Pouteria)", "in some species") hold for those taxa only.
named_genus <- paste0(
  "\\b(",
  gen_re,
  "|Manilkara)\\b|\\bspecies\\b|\\bsome\\b|\\bfew\\b|\\b[A-Z]\\. [a-z]{4,}"
)
higher <- own |>
  filter(
    rank %in% c("family", "genus"),
    !is.na(trait),
    !str_detect(coalesce(trait_value_raw, ""), named_genus),
    !str_detect(coalesce(piece_text, ""), named_genus)
  )
copied <- flora_copy_down(
  higher_rows = higher,
  own_rows = own |> filter(rank %in% c("species", "variety")),
  members = members
)
rejected <- attr(copied, "rejected")
# "Flowers unknown", "Fruits unknown" block copy-down of those organs
unknown <- own |>
  filter(str_detect(
    trait_value_raw,
    "^(Inflorescences and flowers|(Fully developed |Mature )?[Ff]lowers|Fruits?( and seeds)?|Seeds) (are )?(unknown|not (seen|known))"
  )) |>
  transmute(
    block,
    what = str_to_lower(str_extract(
      trait_value_raw,
      "(?i)inflorescences|flowers|fruits?|seeds"
    )),
    phrase = trait_value_raw
  )
flower_traits <- c(
  "flower_structural_sex_type",
  "flower_perianth_merism",
  "flower_colour",
  "flower_scent_production",
  "flower_perianth_symmetry",
  "flower_fertile_stamens_count",
  "flower_structural_carpels_count",
  "flower_ovary_position",
  "flower_anther_orientation",
  "inflorescence_type"
)
fruit_traits <- c(
  "fruit_type",
  "fruit_fleshiness",
  "fruit_colour",
  "fruit_shape",
  "fruit_surface_hairs",
  "seeds_per_fruit",
  "seed_shape",
  "seed_colour",
  "seed_surface_reflectivity"
)
block_unknown <- function(d) {
  d |>
    left_join(
      unknown |>
        group_by(block) |>
        summarise(what = paste(what, collapse = " "), .groups = "drop"),
      by = "block"
    ) |>
    filter(
      !(str_detect(coalesce(what, ""), "inflorescences|flowers") &
        trait %in% flower_traits),
      !(str_detect(coalesce(what, ""), "fruit") & trait %in% fruit_traits),
      !(str_detect(coalesce(what, ""), "seeds") & str_detect(trait, "^seed"))
    ) |>
    select(-what)
}
copied <- block_unknown(copied)

inherit_from <- bind_rows(own, copied |> mutate(rank = "species")) |>
  filter(rank == "species")
inherited <- flora_inherit_infraspecific(
  inherit_from,
  taxa |>
    filter(block %in% key_varieties) |>
    transmute(block, genus, group = NA_character_, species, rank)
)

cultivated <- taxa$block[taxa$status == "cultivated"]
cultivated_note <- c(
  `Manilkara zapota` = "Introduced cultivated tree, described in the key to genera (pp. 205--206); not native, no regional scope.",
  `Chrysophyllum cainito` = "Introduced cultivated tree, described in the key to Chrysophyllum species (p. 210); not native, no regional scope."
)

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  inherited,
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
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
    # a TFSS species description describes the species in Sabah and Sarawak;
    # the cultivated species are not native and have no regional scope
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
      str_squish(paste(
        coalesce(notes, ""),
        cultivated_note[block]
      )),
      notes
    ),
    source_id = NA_character_
  )

# observations from later sections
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
  left_join(
    unknown |>
      group_by(block) |>
      summarise(
        what = paste0("'", phrase, "'", collapse = ", "),
        .groups = "drop"
      ),
    by = "block"
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status,
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      status ==
        "incompletely known" ~ "Incompletely known species (p. 342): described but not scored; its description is kept as unmapped rows.",
      status == "cultivated" ~ cultivated_note[block],
      block %in%
        key_varieties &
        has_description ~ "Variety described in the key to varieties: scored at variety rank, silent traits inherited from the species (Ng_2002 question 1).",
      block %in%
        key_varieties ~ "Variety in the key to varieties with distribution only; species values inherited (Ng_2002 question 1).",
      block %in%
        sole_species ~ "Only species of its genus in Sabah and Sarawak; heading unnumbered.",
      !is.na(what) ~ paste0(
        "Description says ",
        what,
        ": no values for those organs copied down."
      ),
      TRUE ~ ""
    )
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
