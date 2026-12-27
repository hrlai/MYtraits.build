# Ashton_2011: extract traits from the Tree Flora of Sabah and Sarawak
# Myrtaceae s.l. treatment (P.S. Ashton 2011, TFSS vol. 7: 87--330). Input is
# the PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Ashton_2011/raw/trait_data.csv      mapped and unmapped records
#   data/Ashton_2011/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Ashton_2011/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Chai_2002: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of its piece or sentence. Scorers run per organ;
# every chunk that scores nothing stays as an unmapped row. Later sections
# (Distribution, Ecology, Uses, Notes, vernacular names) are kept one sentence
# per row. Keys and figure captions are not read. The habit of the two exotic
# genera described in the key to genera and observations from later sections
# are scored by hand in raw/manual_rows.csv. Names are as printed.
#
# Myrtaceae specifics:
# - Sizes are often printed as the average then the range in brackets ("c. 40
#   x 11(18-45 x 6-16) cm"; genus notes, p. 130): the average is a mean on a
#   `usually` row, the range a minimum and maximum on `extreme_range` rows.
# - Flower buds are measured, not open flowers: bud_length / bud_width with
#   entity_measured = flower bud (Ashton_2004). The hypanthium and its
#   pseudostalk stay unmapped (Nooteboom_2010 question 8).
# - Calyx lobes are sepals: their size is flower_sepal_length / _width
#   (entity_measured = calyx lobe), their number the merism when the petals
#   are not counted. Petals are free: flower_petal_length / _width.
# - "stamens many, exserting to 10 mm" is not a stamen length; "stamens c. 8
#   mm long" is.
# - "Parts glabrous" (the whole plant) gives stem_hairs and
#   leaf_hairs_adult_leaves = glabrous (Ashton_2011 question 3).
# - Twig cross-section ("round", "4-angled", "4-winged") is stem_shape with
#   entity_measured = twigs.
# - An intramarginal vein described in the leaf sentence is
#   leaf_intramarginal_vein = present (Ashton_2011 question 4).
# - Fruits "(young)" and colours on dried specimens are not scored. Fruit
#   colour is the ripe colour.
# - The 8 unnamed Syzygium (sp. A--H) are not scored (Chai_2002 question 5);
#   names not confirmed for Sabah and Sarawak or rejected are not scored.
suppressPackageStartupMessages(library(tidyverse))
source("data/Ashton_2011/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Ashton_2011"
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

num <- "\\d+(?:\\.\\d+)?"
# average then range in brackets: "c. 40 × 11(18–45 × 6–16) cm" ->
# "(18–)c. 40(–45) × (6–)c. 11(–16) cm"; "c. 12(6–20) mm" -> "(6–)c. 12(–20)
# mm" (the genus notes, p. 130: "the average leaf blade size is quoted, then
# size range in parentheses")
typical_range <- function(x) {
  x |>
    str_replace_all(
      paste0(
        "(?<![–\\d.])(?:c\\. ?)?(",
        num,
        ") ?× ?(",
        num,
        ") ?\\((",
        num,
        ")–(",
        num,
        ") ?× ?(",
        num,
        ")–(",
        num,
        ")\\)"
      ),
      "(\\3–)c. \\1(–\\4) × (\\5–)c. \\2(–\\6)"
    ) |>
    str_replace_all(
      paste0(
        "(?<![–\\d.])(?:c\\. ?)?(",
        num,
        ") ?\\((",
        num,
        ")–(",
        num,
        ")\\)"
      ),
      "(\\2–)c. \\1(–\\3)"
    )
}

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
    typical_range() |>
    # a rarer state in brackets is a commonness alternative
    str_replace_all(
      "\\s?\\(((?:very )?(?:occasionally|rarely|sometimes)) ([a-z][a-z-]+)\\)",
      ", \\1 \\2"
    ) |>
    flora_norm()
}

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
# a size with no keyword ("petioles stout, c. 6 mm", "pedicel c. 1 mm"): not a
# thickness, width or diameter
grab_bare <- function(x) {
  m <- str_extract(
    x,
    paste0(
      "(?<![\\d.–×])",
      rng,
      "\\s?(mm|cm)\\b(?!\\s?(thick|diam|wide|broad|across|high|×|apart|from|within|deep))"
    )
  )
  if (is.na(m) || str_detect(x, "×")) NA_character_ else m
}

hedged <- \(x) str_detect(x, flora_hedge_re)
qualifier <- \(x) str_match(x, flora_qual_re)[, 2]
negative <- \(x) {
  str_detect(x, "\\b(without|not|absent|lacking|no|non|none|if present)\\b")
}
hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsute|pilose|",
  "villous|villose|sericeous|velutinous|velvety|woolly|puberul|setose|",
  "strigose|scabrid|lanate|floccose|stellate|silky|barbate|ciliate|downy"
)
dry_re <- "\\bdr(y|ying|ied)\\b|\\bin herbarium\\b"
change_re <- paste0(
  "glabrescent|caducous|when young|initially|becoming|at first|early|young|",
  "especially|towards|soon|later"
)
qnote <- \(n) paste0("Ashton_2011 question ", n, ".")

# ---- organs ---------------------------------------------------------------------

# Sentence organs (the description order of the TFSS guide). The first sentence
# of a description is the habit.
sent_organs <- tribble(
  ~organ           , ~re                                                                                          ,
  "indumentum"     , "^(all parts|parts|young parts|(young )?exposed( living)? parts|living parts|indumentum)\\b" ,
  "bark"           , "^(outer |inner )?bark\\b"                                                                   ,
  "sapwood"        , "^(sapwood|heartwood)\\b"                                                                    ,
  "twigs"          , "^(young(est|er)? )?(twigs?|branchlets?)\\b"                                                 ,
  "stipules"       , "^stipules?\\b"                                                                              ,
  "terminal buds"  , "^(terminal|leaf|apical) buds?\\b"                                                           ,
  "leaves"         , "^leaves|^leaf\\b"                                                                           ,
  "infructescence" , "^infructescences?\\b"                                                                       ,
  "inflorescences" , "^inflorescences?\\b"                                                                        ,
  "flower buds"    , "^(flower )?buds?\\b"                                                                        ,
  "flowers"        , "^flowers?\\b|^hypanthium\\b"                                                                ,
  "young fruit"    , "^(young|immature) fruits?\\b|^fruits? \\((young|immature)\\)"                               ,
  "fruits"         , "^fruits?\\b"                                                                                ,
  "seeds"          , "^seeds?\\b"
)
# Piece and chunk labels inside a sentence (first match wins)
part_organs <- tribble(
  ~organ                 , ~re                                                             ,
  "inner bark"           , "^inner bark\\b"                                                ,
  "bark"                 , "^(outer )?bark\\b"                                             ,
  "sapwood"              , "^(sapwood|heartwood)\\b"                                       ,
  "stilt roots"          , "^(with |without )?(short |small |prominent )?stilt[- ]?roots?" ,
  "buttresses"           , "^(with )?(small |steep |low |thin |stout )?buttress"           ,
  "bole"                 , "^bole\\b"                                                      ,
  "crown"                , "^crown\\b"                                                     ,
  "trunk"                , "^trunk\\b"                                                     ,
  "twigs"                , "^(young(est|er)? |older )?twigs?\\b"                           ,
  "terminal buds"        , "^((terminal|apical) (leaf )?|leaf )buds?\\b"                   ,
  "stipules"             , "^stipules?\\b"                                                 ,
  "lamina"               , "^(leaf )?blades?\\b"                                           ,
  "base"                 , "^(leaf )?bases?\\b"                                            ,
  "margin"               , "^margins?\\b"                                                  ,
  "acumen"               , "^(with an? [a-z ]*)?acumen\\b"                                 ,
  "apex"                 , "^(leaf )?(apex|apices)\\b"                                     ,
  "midrib"               , "^midribs?\\b"                                                  ,
  "intramarginal"        , "^(the )?(inner )?intramarginal veins?\\b"                      ,
  "intercostal venation" , "^(intercostal|tertiary|higher order|minor)"                    ,
  "lateral veins"        , "^(main )?(lateral|main lateral) veins?\\b|^veins?\\b"          ,
  "venation"             , "^venation\\b"                                                  ,
  "petiole"              , "^petioles?\\b"                                                 ,
  "rachis"               , "^rachis\\b"                                                    ,
  "peduncle"             , "^peduncles?\\b"                                                ,
  "bracts"               , "^(bracts?|bracteoles?)\\b"                                     ,
  "pedicels"             , "^pedicels?\\b"                                                 ,
  "flower buds"          , "^(flower |mature )?buds?\\b"                                   ,
  "hypanthium"           , "^hypanthium\\b"                                                ,
  "pseudostalk"          , "^pseudostalks?\\b"                                             ,
  "calyx lobes"          , "^(calyx lobes?|sepals?)\\b"                                    ,
  "calyx"                , "^calyx\\b"                                                     ,
  "lobes"                , "^lobes?\\b"                                                    ,
  "petals"               , "^(petals?|corolla)\\b"                                         ,
  "stamens"              , "^stamens?\\b"                                                  ,
  "filaments"            , "^filaments?\\b"                                                ,
  "anthers"              , "^anthers?\\b"                                                  ,
  "disk"                 , "^(disk|disc)\\b"                                               ,
  "ovary"                , "^ovary\\b"                                                     ,
  "ovules"               , "^ovules?\\b"                                                   ,
  "styles"               , "^styles?\\b"                                                   ,
  "stigma"               , "^stigmas?\\b"                                                  ,
  "pericarp"             , "^(pericarp|flesh|mesocarp|exocarp|endocarp)\\b"                ,
  "testa"                , "^testa\\b"                                                     ,
  "cotyledons"           , "^(cotyledons?|endosperm|embryo)\\b"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}

split_clauses <- function(text, first_par = TRUE) {
  # "Flowers: buds ..., calyx lobes ..." -> sentence organ + pieces
  text <- str_replace_all(
    text,
    "(?<=^|\\. )([A-Z][a-z]+( [a-z]+)?):\\s",
    "\\1; "
  )
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    # the first sentence is the habit, unless it names an organ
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
        # "lobes" belong to the calyx of their piece
        if (identical(c_org, "lobes")) {
          c_org <- if (cur %in% c("calyx", "calyx lobes", "flower buds")) {
            "calyx lobes"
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
  mut(r, notes = str_squish(paste(coalesce(notes, ""), qnote(n))))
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
      "(?![\\d.–(-]|\\s?(mm|cm|×|\\(|or |pairs?\\b|locul|per\\b))"
    )
  )
  if (is.na(m[1, 1])) NA_character_ else paste0(coalesce(m[1, 2], ""), m[1, 3])
}
# the length, or length and width, of an organ chunk; `bare` also reads a size
# with no keyword as the length
size_rows <- function(
  x,
  tr_len,
  tr_wid = NA_character_,
  em = NA_character_,
  bare = FALSE
) {
  if (!is.null(grab_dims(x))) {
    return(dim_rows(c(tr_len, tr_wid), x, em = em))
  }
  out <- NULL
  l <- grab(x, "long")
  if (is.na(l) && bare) {
    l <- grab_bare(x)
  }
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

# A chunk that states only the indumentum of its organ ("densely silvery-grey
# downy", "glabrous"): no scales, no alternative, no part of the organ. `piece`
# is checked for a change with age and for a commonness word.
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
  "\\s*\\b(with|and) [^,;]*\\b(streak|stripe|mark|fleck|spot|blotch|dot|",
  "mottle|flush|tinge|blush)[a-z]*\\b.*$"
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
        "flushed|suffused|mottled|when|covered|appear|becoming|turning|throat|",
        "towards"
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
      paste0(
        dry_re,
        "|\\byoung\\b|when fresh|inner|outer|surface|unripe|immature|",
        "flesh|suffused|tinged|flushed"
      )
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
      if (cl$chunk == 1 || !str_detect(lx, "\\b(in|of|than)\\b")) {
        add(cat_rows("plant_growth_form", pre))
      }
      # "sometimes exceeding 60 cm diameter", "over 30 m" are open bounds
      open_bound <- str_detect(lx, "exceed|more than|over \\d|at least")
      h <- grab(x, "(tall|high)\\b")
      # "Tree to 20 m, usually smaller": the first habit chunk may lack "tall"
      if (is.na(h) && cl$chunk <= 2) {
        h <- str_extract(
          x,
          paste0("\\bto ", rng, "\\s?m\\b(?!\\s?(diam|thick))")
        )
      }
      if (!is.na(h) && !str_detect(lx, "buttress|bole") && !open_bound) {
        add(num_rows("plant_height", h, cq_text = x))
      }
      d <- grab(x, "(in )?(diam(eter|\\.)?|dbh)")
      # "to 30 m tall, 80 cm diameter": the "to" governs both sizes
      if (
        !is.na(d) &&
          str_detect(d, paste0("^", num, "\\s")) &&
          str_detect(lp, paste0("\\bto ", num, "\\s?m (tall|high), ", num))
      ) {
        d <- paste("to", d)
      }
      if (!is.na(d) && !str_detect(lx, "buttress|bole|twig") && !open_bound) {
        add(num_rows(
          "plant_diameter_breast_height",
          str_remove(d, "\\s?(in )?(diam|dbh).*"),
          cq_text = x
        ))
      }
    },
    `stilt roots` = if (so == "habit" && !hedged(lp) && is.na(qualifier(lx))) {
      if (str_detect(lx, "^without stilt")) {
        add(row("root_system_type", x, "stilt_roots_absent", raw = x))
      } else if (!negative(lx) && !str_detect(lx, "\\bor\\b")) {
        add(row("root_system_type", "stilt roots", "stilt_roots", raw = x))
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
        !str_detect(lx, "aromatic|lenticel|inside|when cut|slash|exud|scrape")
    ) {
      # ground colour only: "smooth, brown, mottled", "with grey patches"
      add(cat_rows("bark_colour", str_remove(lx, "\\s*\\bwith\\b.*$")))
      add(cat_rows("bark_texture", lx))
    },
    twigs = if (so == "twigs" && !dried) {
      core <- str_squish(str_remove(lx, "^(young(est|er)? )?twigs? "))
      if (hairs_only(core, cl$piece_text)) {
        add(cat_rows("stem_hairs", core))
      }
      add(qn(mut(cat_rows("stem_shape", lx), entity_measured = "twigs"), 7))
    },
    `terminal buds` = if (so %in% c("terminal buds", "twigs")) {
      add(size_rows(x, "bud_length", "bud_width", em = "leaf bud"))
    },
    leaves = if (so == "leaves" && !dried) {
      if (!str_detect(lx, paste0(hair_re, "|pit|dot|gland|pimpl"))) {
        add(cat_rows("leaf_arrangement", lx))
        add(cat_rows("leaf_phyllotaxis", lx))
      }
      if (str_detect(lx, "\\bsimple\\b")) {
        add(cat_rows("leaf_compoundness", lx))
      }
      if (
        str_detect(
          lx,
          "^(leaves )?((thinly|thickly|stiffly|softly) )?(membranaceous|chartaceous|coriaceous|leathery|papery)( to ((sub|thinly |thickly )?(membranaceous|chartaceous|coriaceous|leathery|papery)))?$"
        )
      ) {
        add(cat_rows("leaf_constitution", lx))
      }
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
            "\\d|shiny|shining|dull|glossy|glisten|above|below|beneath|lobe|bud|",
            "wax|glabr|laminar|",
            hair_re
          )
        )
      ) {
        add(cat_rows("leaf_shape", lx))
      }
    },
    # "base wedge-shaped tapering into petiole": the shape before how the base
    # meets the petiole
    base = if (so == "leaves" && !dried) {
      lb <- str_remove(
        lx,
        paste0(
          "\\s*\\b((shortly|abruptly|gradually|distinctly|hardly|not|more or ",
          "less) )*(tapering|terminating|ending|narrowing|continuing|",
          "decurrent)\\b.*$"
        )
      )
      if (lb != "" && !str_detect(lb, "gland|petiole|vein")) {
        add(cat_rows("leaf_base_shape", lb))
      }
    },
    margin = if (so == "leaves" && !dried) {
      add(cat_rows("leaf_margin", lx))
      add(cat_rows("leaf_margin_posture", lx))
    },
    apex = if (so == "leaves" && !dried) {
      add(cat_rows("leaf_apex_shape", lx))
    },
    petiole = if (so == "leaves") {
      add(size_rows(x, "petiole_length", bare = TRUE))
    },
    inflorescences = if (so == "inflorescences") {
      if (!str_detect(lx, "unknown|\\bor\\b|not seen")) {
        add(cat_rows("inflorescence_type", lx))
      }
      l <- grab(x, "long")
      if (
        !is.na(l) &&
          !str_detect(lx, "branch|shoot|peduncle|\\bor\\b|rachis")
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
    rachis = if (so == "inflorescences") {
      l <- grab(x, "long")
      if (!is.na(l) && !str_detect(lx, "branch")) {
        add(num_rows(
          "inflorescence_length",
          l,
          em = "inflorescence rachis",
          cq_text = x
        ))
      }
    },
    peduncle = if (so %in% c("inflorescences", "flowers")) {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("inflorescence_peduncle_length", l, cq_text = x))
      }
    },
    pedicels = if (
      so %in% c("inflorescences", "flowers", "flower buds", "pedicels")
    ) {
      add(size_rows(x, "pedicel_length", bare = TRUE))
    },
    # "bracts ... to 4 × 2 mm", "bracteoles ... c. 3 mm long"; "bracts and
    # bracteoles" together are not scored
    bracts = if (
      so %in%
        c("inflorescences", "flowers", "flower buds") &&
        !str_detect(
          str_to_lower(cl$organ_text),
          "bracts? and bracteoles?|bracteoles? and bracts?"
        )
    ) {
      tr <- if (str_detect(str_to_lower(cl$organ_text), "^bracteoles?")) {
        c("flower_bracteole_length", "flower_bracteole_width")
      } else {
        c("flower_bract_length", "flower_bract_width")
      }
      add(size_rows(x, tr[1], tr[2]))
    },
    `flower buds` = if (so %in% c("flower buds", "flowers") && !dried) {
      add(size_rows(x, "bud_length", "bud_width", em = "flower bud"))
    },
    flowers = if (
      so == "flowers" && !str_detect(lx, "unknown|not (seen|known)")
    ) {
      add(cat_rows("flower_structural_sex_type", lx))
      add(cat_rows("flower_perianth_symmetry", lx))
      add(cat_rows("flower_scent_production", lx))
      if (str_detect(lx, "^flowers? solitary\\b") && is.na(qualifier(lx))) {
        add(row("inflorescence_type", "solitary", "solitary", raw = x))
      }
      lf <- str_replace(lx, "\\b(\\d+)- or (\\d+)-flowered", "\\1–\\2-flowered")
      m <- str_match(lf, paste0("(?<![\\d–(])(", cnt, ")[- ]flowered\\b"))
      if (!is.na(m[1, 1]) && !str_detect(lp, "\\bor\\b")) {
        add(count_rows(
          "flowers_per_inflorescence",
          x,
          m[1, 2],
          unit = "{count}/{count}"
        ))
      }
      lc <- str_remove(lx, marks_re)
      # the colour of the flower, not of its parts
      if (
        perianth_colour_ok(lc) &&
          cl$piece == 1 &&
          !str_detect(
            lc,
            "anther|stamen|carpel|stigma|style|sepal|calyx|lobe|bract|disc|pedicel|bud|hypanth"
          )
      ) {
        add(mut(cat_rows("flower_colour", lc), trait_value_raw = x))
      }
      # the flower itself measured ("Flowers ..., c. 7 mm long, c. 3 mm
      # diameter"), not in bud or after anthesis
      if (
        cl$piece == 1 &&
          str_detect(lx, "^(flowers? )?(c\\. |to )?\\d") &&
          !str_detect(lp, "anthesis|in bud|bud")
      ) {
        add(size_rows(x, "flower_length", "flower_diameter"))
      }
    },
    # "calyx lobes 4, ..., to 25 mm diameter, spreading": the open calyx,
    # not a lobe
    `calyx lobes` = if (
      so %in% c("flowers", "flower buds") && !str_detect(lx, "diam|across")
    ) {
      add(size_rows(
        x,
        "flower_sepal_length",
        "flower_sepal_width",
        em = "calyx lobe"
      ))
    },
    petals = if (so %in% c("flowers", "flower buds")) {
      add(size_rows(x, "flower_petal_length", "flower_petal_width"))
      lc <- str_remove(lx, "^(corolla|petals?) ")
      if (perianth_colour_ok(lc) && !str_detect(lc, "\\d")) {
        add(mut(cat_rows("flower_colour", lc), trait_value_raw = x))
      }
    },
    stamens = if (so %in% c("flowers", "flower buds")) {
      v <- count_of(lx, "stamens?")
      if (!is.na(v)) {
        add(count_rows("flower_fertile_stamens_count", x, v))
      }
      l <- grab(x, "long")
      if (!is.na(l) && !str_detect(lx, "exsert")) {
        add(num_rows("flower_stamen_length", l, cq_text = x))
      }
    },
    filaments = if (so %in% c("flowers", "flower buds")) {
      l <- grab(x, "long")
      if (!is.na(l) && !str_detect(lx, "exsert")) {
        add(num_rows("flower_filament_length", l, cq_text = x))
      }
    },
    anthers = if (so %in% c("flowers", "flower buds")) {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("flower_anther_length", l, cq_text = x))
      }
      if (
        !str_detect(lp, "\\bor\\b") && str_detect(lx, "longitudinal|pores?\\b")
      ) {
        add(cat_rows("flower_anther_dehiscence", lx))
      }
    },
    ovary = if (
      so %in%
        c("flowers", "flower buds", "habit") ||
        cl$rank_ %in% c("family", "genus")
    ) {
      # one locule per carpel: placentation axile in the family
      m <- str_match(
        lx,
        paste0("(?<![\\d–(])(", cnt, ")-(loculed|locular|celled)\\b")
      )
      # "imperfectly 1–2-locular" (Osbornia) does not give the carpel number
      if (!is.na(m[1, 1]) && !str_detect(lx, "imperfectly")) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          m[1, 2],
          notes = "Ovary locules counted as carpels (placentation axile)."
        ))
      }
      if (!str_detect(lp, "\\bor\\b") && is.na(qualifier(lp))) {
        if (str_detect(lx, "\\b(semi|half)-inferior\\b")) {
          add(row(
            "flower_ovary_position",
            "semi-inferior",
            "half_inferior",
            raw = x
          ))
        } else if (str_detect(lx, "(?<!-)\\binferior\\b")) {
          add(row("flower_ovary_position", "inferior", "inferior", raw = x))
        }
      }
      m <- str_match(
        lx,
        paste0("each locule with (c\\. ?)?(", cnt, ") ovules")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          paste0(coalesce(m[1, 2], ""), m[1, 3])
        ))
      }
    },
    ovules = {
      m <- str_match(
        lx,
        paste0("^ovules? (c\\. ?)?(", cnt, ") (in each|per) locule")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          paste0(coalesce(m[1, 2], ""), m[1, 3])
        ))
      }
    },
    # "style c. 12 mm long", "style to 15 mm"; not how far it is exserted
    styles = if (
      so %in%
        c("flowers", "flower buds") &&
        !str_detect(lx, "exsert|extend|longer|shorter|than")
    ) {
      add(size_rows(x, "flower_style_length", bare = TRUE))
    },
    fruits = if (so == "fruits" && !str_detect(lp, "\\b(young|immature)\\b")) {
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
      if (!dried && !str_detect(lx, "\\d|×|when dry|crown|calyx|rim")) {
        add(cat_rows("fruit_shape", lx))
        add(cat_rows("fruit_surface_texture", lx))
        add(cat_rows("fruit_fleshiness", lx))
        add(cat_rows("fruit_dehiscence", lx))
      }
      if (!dried && str_detect(lx, "\\d-(ribbed|ridged)")) {
        add(cat_rows("fruit_surface_texture", str_remove_all(lx, "[\\d–(]+-")))
      }
    },
    seeds = if (so == "seeds") {
      ls <- str_replace(lx, "^(seeds? )(\\d+) or (\\d+)\\b", "\\1\\2–\\3")
      v <- if (cl$chunk == 1) count_of(ls, "seeds?") else NA_character_
      if (!is.na(v)) {
        add(count_rows("seeds_per_fruit", x, v, unit = "{count}/{count}"))
      }
      if (!dried && !str_detect(lx, "wing")) {
        add(size_rows(x, "seed_length", "seed_width"))
        if (!str_detect(lx, "\\d")) {
          add(cat_rows("seed_shape", lx))
          add(cat_rows("seed_colour", lx))
          add(cat_rows("seed_surface_texture", lx))
        }
      }
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

# "Parts glabrous" (the whole plant): twigs and adult leaves are glabrous
# (Ashton_2011 question 3). Young parts glabrous, exposed parts or living parts
# with an indumentum stay unmapped.
whole_plant_glabrous <- function(sentence) {
  ls <- str_to_lower(sentence)
  if (
    !str_detect(ls, "^(all )?parts (entirely |wholly )?glabrous( throughout)?$")
  ) {
    return(NULL)
  }
  bind_rows(
    row("stem_hairs", "glabrous", "glabrous", raw = sentence, notes = qnote(3)),
    row(
      "leaf_hairs_adult_leaves",
      "glabrous",
      "glabrous",
      raw = sentence,
      notes = qnote(3)
    )
  )
}

# Leaf indumentum is stated per surface ("glabrous above, densely hairy
# beneath"): hairy when a surface is hairy, glabrous when both are; nothing
# when a surface is glabrescent (a change with age), a list of alternatives, or
# only hairy on the midrib or veins.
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
      str_detect(
        c,
        "\\b(below|beneath|underneath|lower surface|on lower side)\\b"
      ) ~ "lower",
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
        ")[a-z]* (or|to) [a-z -]*glabr|\\bor (with|glabr)|\\bor\\b"
      )
    )
    local <- str_detect(
      c,
      "midrib|vein|axil|margin|\\bbase\\b|basal|domatia|except|\\bbut\\b|petiole"
    )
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

# An intramarginal vein described in the leaf sentence ("intramarginal vein
# 2–3 mm within margin, looped") is present (Ashton_2011 question 4); an
# obscure, absent or hedged one is not scored.
intramarginal <- function(piece) {
  lp <- str_to_lower(piece)
  if (
    hedged(lp) ||
      !is.na(qualifier(lp)) ||
      str_detect(
        lp,
        "obscure|absent|invisible|indistinct|not (visible|evident|distinct)|\\bor\\b"
      )
  ) {
    return(NULL)
  }
  row(
    "leaf_intramarginal_vein",
    "intramarginal vein",
    "intramarginal_vein_present",
    raw = piece,
    notes = qnote(4)
  )
}

# Flower merism: "N-merous", else the petals counted, else the calyx lobes
# ("calyx lobes 4"); one row per paragraph.
merism_rows <- function(cl) {
  pieces <- cl |>
    filter(
      sent_organ %in%
        c("flowers", "flower buds") |
        rank_ %in% c("family", "genus")
    ) |>
    distinct(sentence, piece, piece_text, piece_organ)
  try_re <- list(
    merous = list(
      re = paste0("(?<![\\d–(])(", cnt, ")-merous\\b"),
      note = NA_character_
    ),
    petals = list(
      re = paste0(
        "^petals ([1-9]\\d*(?:–\\d+)?)(?![\\d.–]|\\s?(mm|cm|×|-|or\\b|\\())"
      ),
      note = "Petals counted."
    ),
    calyx = list(
      re = paste0(
        "^(?:calyx lobes|sepals) (",
        cnt,
        ")(?![\\d.–]|\\s?(mm|cm|×|-|or\\b|\\())|^calyx (",
        cnt,
        ")-lobed\\b|^(?:hypanthium )?(?:[a-z]+ )?(",
        cnt,
        ")-lobed$"
      ),
      note = "Calyx lobes counted (the petals are not counted); Ashton_2011 question 5."
    )
  )
  for (k in names(try_re)) {
    for (i in seq_len(nrow(pieces))) {
      lp <- str_to_lower(pieces$piece_text[i])
      # an "N-lobed" chunk counts the calyx only in a calyx or hypanthium piece
      if (
        k == "calyx" &&
          !str_detect(lp, "^(flowers?; )?(calyx|hypanthium|sepals)")
      ) {
        next
      }
      ch <- flora_split_pieces(lp, ",")
      for (c in ch) {
        m <- str_match(c, try_re[[k]]$re)
        if (!is.na(m[1, 1])) {
          # the first count group that matched (lookahead groups stay NA)
          v <- m[1, -1][!is.na(m[1, -1])][1]
          if (is.na(v)) {
            next
          }
          r <- count_rows(
            "flower_perianth_merism",
            c,
            v,
            notes = try_re[[k]]$note
          )
          if (!is.null(r)) {
            r$sentence <- pieces$sentence[i]
            r$piece <- pieces$piece[i]
            return(r)
          }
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
    str_detect(lx, "\\bpits?\\b|pitted|dots?\\b|dotted|gland|pimpl") ~ "glands",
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

parse_description <- function(p, score = TRUE, why = NA_character_) {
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
    # comes first ("5–25 cm long"), or follows a shape ("oblong 18–33 × 6–13
    # cm", calyx lobes "ovate c. 4 × 4 mm")
    if (
      !is.null(r) &&
        !cl$named[i] &&
        !(cl$organ[i] %in%
          c(
            "lamina",
            "seeds",
            "fruits",
            "flower buds",
            "calyx lobes",
            "petals",
            "bracts"
          ) &&
          str_detect(
            cl$text[i],
            "^[a-z-]+( to [a-z-]+)? (c\\. |to )?\\(?\\d"
          )) &&
        !str_detect(str_to_lower(cl$text[i]), "^((up )?to |c\\. ?)?[\\d(]")
    ) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    r
  })
  cl$hair_done <- FALSE
  if (score) {
    # the whole plant glabrous
    for (i in cl$id[
      cl$sent_organ %in% "indumentum" & cl$chunk == 1 & cl$piece == 1
    ]) {
      g <- whole_plant_glabrous(cl$sent_text[i])
      if (!is.null(g)) {
        cl$rows[[i]] <- bind_rows(cl$rows[[i]], g)
      }
    }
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
      cl$organ %in% "intramarginal" & cl$named & cl$sent_organ %in% "leaves"
    ]) {
      if (cl$chunk[i] == 1) {
        v <- intramarginal(cl$piece_text[i])
        if (!is.null(v)) {
          cl$rows[[i]] <- bind_rows(cl$rows[[i]], v)
        }
      }
    }
    mr <- merism_rows(cl)
    if (!is.null(mr)) {
      ids <- cl$id[cl$sentence == mr$sentence[1] & cl$piece == mr$piece[1]]
      hit <- ids[str_detect(
        str_to_lower(cl$text[ids]),
        "-merous|-lobed|^(calyx lobes|sepals|petals) [\\d(]"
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
  # seed sentence ("Seeds 1–3")
  dup_count <- mapped |>
    filter(trait == "seeds_per_fruit") |>
    arrange(id) |>
    filter(id != first(id)) |>
    pull(id)
  drop_ids <- c(dup_size, dup_count)
  mapped <- mapped |>
    filter(
      !(id %in% dup_size & unit %in% c("mm", "cm", "m")),
      !(id %in% dup_count & trait == "seeds_per_fruit")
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
    cl |>
      filter(!scored, !hair_done, !flora_label_only(text, piece_text)) |>
      mutate(aside = NA_character_),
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
              "intramarginal",
              "intercostal venation",
              "venation"
            ) &
            sent_organ %in% "leaves" ~ paste(
            "leaf",
            str_replace_all(
              organ,
              c(lamina = "blade", intramarginal = "intramarginal vein")
            )
          ),
          organ %in% c("base", "apex", "margin") ~ paste(sent_organ, organ),
          organ == "terminal buds" ~ "leaf bud",
          organ == "flower buds" ~ "flower bud",
          organ == "calyx lobes" & sent_organ == "fruits" ~ "fruit calyx crown",
          organ == "cotyledons" ~ "seed embryo",
          organ == "indumentum" ~ "plant",
          TRUE ~ organ
        ),
        character_of(text),
        case_when(
          !score ~ why,
          !is.na(aside) ~ "aside in a scored clause",
          hedged(text) ~ "hedged",
          str_detect(text, "\\b[A-Z]\\. [a-z]{4,}\\b") ~ "names another taxon",
          str_detect(
            str_to_lower(text),
            dry_re
          ) ~ "colour or surface on drying (herbarium)",
          sent_organ == "young fruit" |
            str_detect(str_to_lower(text), "\\((young|immature)\\)") ~
            "young fruit; not the mature fruit",
          organ == "habit" &
            str_detect(
              str_to_lower(text),
              "canopy|understorey|emergent|subcanopy"
            ) ~ "canopy position; candidate trait",
          organ == "twigs" &
            character_of(text) == "size" ~ "twig diameter; candidate trait",
          organ == "acumen" &
            character_of(text) == "size" ~ "acumen length; candidate trait",
          organ ==
            "pseudostalk" ~ "pseudostalk of the flower bud; candidate trait",
          organ == "hypanthium" ~ "hypanthium; candidate trait",
          organ == "stamens" &
            str_detect(
              str_to_lower(text),
              "exsert"
            ) ~ "stamen exsertion; candidate trait",
          organ == "buttresses" ~ "buttress size or presence with alternatives",
          organ == "lateral veins" &
            str_detect(text, "pairs") ~ "lateral vein pairs; candidate trait",
          character_of(text) ==
            "glands" ~ "leaf pits or gland dots; candidate trait",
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

infra_ranks <- c("subspecies", "variety")
scored_ranks <- c("family", "genus", "species", infra_ranks)
# An infraspecific description in a key to subspecies runs on into its
# unlabelled distribution and ecology: the description ends at the first
# sentence that does not start with a habit or organ word.
desc_sentence_re <- paste0(
  "^((A |An )?[A-Z][A-Za-z ,-]{0,50}?\\b(trees?|shrubs?|treelets?)\\b|",
  "(Trees?|Treelets?|Shrubs?|Bark|Twigs?|Leaves|Leaf|Inflorescences?|",
  "Flowers?|Fruits?|Seeds?|Parts|Young|Living|Exposed|Petioles?)\\b)"
)
split_infra <- function(p) {
  s <- flora_split_sentences(p$text)
  keep <- cumsum(!str_detect(s, desc_sentence_re)) == 0
  list(
    desc = paste(str_replace(s[keep], "[.]?$", "."), collapse = " "),
    rest = s[!keep]
  )
}
desc_all <- paras |>
  filter(section == "Description", rank %in% scored_ranks) |>
  group_by(block) |>
  mutate(first_par = row_number() == 1) |>
  ungroup()
infra_rest <- list()
for (i in which(desc_all$rank %in% infra_ranks)) {
  sp <- split_infra(desc_all[i, ])
  desc_all$text[i] <- sp$desc
  if (length(sp$rest)) {
    infra_rest[[length(infra_rest) + 1]] <- tibble(
      block = desc_all$block[i],
      rank = desc_all$rank[i],
      section = "Note",
      pdf_page = desc_all$pdf_page[i],
      printed_page = desc_all$printed_page[i],
      sentence = sp$rest
    )
  }
}
desc_paras <- desc_all |> filter(status == "accepted", text != "")
unscored <- desc_all |> filter(status != "accepted")

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
})
# Printed values that may be misprints, intended value not certain: not
# scored (Ashton_2011 question 6). "Seeds 12" in the Osbornia genus (p. 110,
# image-checked; ovary "imperfectly 1–2-locular"); "c. 12 mm diameter" for an
# 8 m tree (S. fossiramulosum p. 209; cm?).
misprints <- tribble(
  ~block                    , ~trait                         , ~organ  , ~character , ~detail                                                                                             ,
  "Osbornia"                , "seeds_per_fruit"              , "seeds" , "count"    , "'Seeds 12' may be a misprint for 1--2; not scored (Ashton_2011 question 6)"                        ,
  "Syzygium fossiramulosum" , "plant_diameter_breast_height" , "habit" , "size"     , "'c. 12 mm diameter' for an 8 m tree may be a misprint for cm; not scored (Ashton_2011 question 6)"
)
for (k in seq_len(nrow(misprints))) {
  hit <- own$block == misprints$block[k] & own$trait %in% misprints$trait[k]
  own <- bind_rows(
    own[!hit, ],
    own[hit, ][1, ] |>
      mutate(
        across(
          c(trait, trait_value, trait_value_clean, value_type, unit, cq),
          \(x) NA
        ),
        notes = flora_unmapped_note(
          misprints$organ[k],
          misprints$character[k],
          misprints$detail[k]
        )
      )
  )
}
own_unscored <- map_dfr(seq_len(nrow(unscored)), \(i) {
  parse_description(
    unscored[i, ],
    score = FALSE,
    why = "unnamed species; not scored (Chai_2002 question 5)"
  )
})

# ---- later sections ----------------------------------------------------------------

later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature"),
    rank %in% scored_ranks,
    status %in% c("accepted", "unnamed species")
  ) |>
  mutate(sentence = map(text, \(t) flora_split_sentences(t))) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
  unnest(sentence)
# the unlabelled distribution and ecology of an infraspecific taxon sit in its
# nomenclature paragraph after the synonyms and type
nomen_re <- paste0(
  "^\\(|Basionym|Synonyms?:|synonyms?:|Type:|Lectotype|Syntypes?:|",
  "op\\. cit|holotype|isotype|\\(\\d{4}\\) \\d|^[A-Z][a-z]+\\.? [A-Z]?[a-z]*\\.? ",
  "\\d+, \\d|^(Kew Bull|Gard\\. Bull|Brunonia|Blumea|Bot\\. Jahrb)"
)
infra_nomen <- paras |>
  filter(section == "Nomenclature", rank %in% infra_ranks) |>
  mutate(sentence = map(text, \(t) flora_split_sentences(t))) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
  unnest(sentence) |>
  filter(!str_detect(sentence, nomen_re)) |>
  mutate(section = "Note")
later <- bind_rows(later, bind_rows(infra_rest), infra_nomen) |>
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
  filter(rank %in% c("species", infra_ranks)) |>
  distinct(block, rank, status) |>
  mutate(
    genus = word(block, 1),
    species = word(block, 1, 2),
    has_description = block %in% desc_paras$block
  )
# Melaleuca cajuputi is described through its one subspecies in the region;
# the other infraspecific taxa sit in keys to subspecies or varieties after a
# species description and inherit from it. S. filiforme subsp. filiforme is not
# recorded from Sabah or Sarawak (Brunei only in Borneo): not scored.
single_infra <- "Melaleuca cajuputi subsp. cumingiana"
out_of_region <- "Syzygium filiforme subsp. filiforme"
key_infra <- taxa$block[
  taxa$rank %in% infra_ranks & taxa$block %notin% c(single_infra, out_of_region)
]
members <- taxa |>
  filter(
    has_description,
    status == "accepted",
    rank == "species" | block %in% single_infra
  ) |>
  transmute(block, genus, group = NA_character_, species, rank)

# Family and genus statements tied to named genera or to part of the group
# ("(in Borneo)" is the region, not a group) hold for those taxa only.
named_genus <- paste0(
  "\\b(",
  gen_re,
  "|Psidium|Eucalyptus)\\b|\\bspecies\\b|\\bsome\\b|\\bfew\\b|\\b[A-Z]\\. [a-z]{4,}"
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
  own_rows = own |> filter(rank %in% c("species", infra_ranks)),
  members = members
)
rejected <- attr(copied, "rejected")
# "Flowers unknown", "Fruits unknown" block copy-down of those organs
unknown <- own |>
  filter(str_detect(
    trait_value_raw,
    "^(Inflorescences( and flowers)?|(Mature |Open )?[Ff]lowers|Fruits?( and seeds)?|Seeds) (are )?(unknown|not (seen|known))"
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
  "flower_ovules_per_functional_carpel_count",
  "inflorescence_type"
)
fruit_traits <- c(
  "fruit_type",
  "fruit_fleshiness",
  "fruit_dehiscence",
  "fruit_colour",
  "fruit_shape",
  "fruit_surface_hairs",
  "fruit_surface_texture",
  "seeds_per_fruit",
  "seed_shape",
  "seed_colour"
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
    filter(block %in% key_infra) |>
    transmute(block, genus, group = NA_character_, species, rank)
)

# "four are only known in cultivation" (Syzygium Distribution, p. 124): scored
# with a note and no regional scope (standing rule on cultivated taxa)
cultivated_note <- c(
  `Syzygium aqueum` = "Cultivated, not native: 'Native to S Asia but widely cultivated'; 'A popular orchard tree' (pp. 124, 170).",
  `Syzygium aromaticum` = "Cultivated, not native: native of the Moluccas (pp. 124, 171).",
  `Syzygium malaccense` = "Cultivated, not native: 'In Borneo commonly planted in village orchards' (pp. 124, 241).",
  `Syzygium samarangense` = "Cultivated, not native: 'In Borneo, widely cultivated in orchards and home gardens' (pp. 124, 282)."
)
cultivated <- names(cultivated_note)

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  own_unscored |> mutate(rank_scored_from = NA_character_),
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
        c("species", infra_ranks) &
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
      str_squish(paste(coalesce(notes, ""), cultivated_note[block])),
      notes
    ),
    source_id = NA_character_
  )

# habit of the exotic genera described in the key; observations from later
# sections
manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))
fruits_unknown <- unknown$block[str_detect(unknown$what, "fruit")]
out <- bind_rows(out, manual) |>
  flora_copy_genus_facts(
    c(members$block, key_infra) |>
      keep(\(x) word(x, 1, 2) %notin% fruits_unknown)
  ) |>
  mutate(
    notes = if_else(
      trait %in% "dispersers" & taxon_name %in% cultivated,
      paste(notes, cultivated_note[taxon_name]),
      notes
    )
  )

out <- out |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", infra_ranks)),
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
        "unnamed species" ~ "Unnamed species (Syzygium sp. A--H, pp. 302--305): described but not scored; its text is kept as unmapped rows (Chai_2002 question 5).",
      status ==
        "not confirmed in Sabah and Sarawak" ~ "Name recorded from Borneo by Merrill & Perry (1939) but not confirmed from Sabah and Sarawak (pp. 306--308); not scored.",
      status ==
        "rejected name" ~ "Name rejected for loss of its type (p. 308); not scored.",
      block ==
        "Melaleuca cajuputi" ~ "Described through its one subspecies in Borneo (subsp. cumingiana); no species-rank rows.",
      block %in%
        single_infra ~ "The only subspecies in Borneo: its description is scored at subspecies rank; doubtfully native in Borneo (Distribution).",
      block %in%
        out_of_region ~ "Subspecies not recorded from Sabah or Sarawak (Thailand to Java; Brunei only in Borneo): not scored, nothing inherited.",
      block %in%
        key_infra &
        has_description ~ "Infraspecific taxon in a key to subspecies or varieties with a short description: scored at its rank, silent traits inherited from the species.",
      block %in%
        key_infra ~ "Infraspecific taxon in a key to subspecies or varieties with distribution only (its key couplet is not scored): species values inherited.",
      block %in%
        sole_species ~ "Only species of its genus in Sabah and Sarawak; heading unnumbered.",
      block %in%
        cultivated ~ paste(
        "Only known in cultivation in Sabah and Sarawak: scored, rows noted, no regional scope.",
        cultivated_note[block]
      ),
      !is.na(what) ~ paste0(
        "Description says ",
        what,
        ": no values for those organs copied down."
      ),
      TRUE ~ ""
    )
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
