# Wilkie_2011: extract traits from the Tree Flora of Sabah and Sarawak
# Sterculiaceae s.l. treatment (P. Wilkie & Berhaman A. 2011, TFSS vol. 7:
# 331--407). Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Wilkie_2011/raw/trait_data.csv      mapped and unmapped records
#   data/Wilkie_2011/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Wilkie_2011/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Turner_2014: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of its piece or sentence. Scorers run per organ;
# every chunk that scores nothing stays as an unmapped row. Later sections
# (Distribution, Ecology, Uses, Notes, vernacular names) are kept one sentence
# per row. Keys and figure captions are not read, but Melochia corchorifolia,
# described only in the key to species, is scored like the numbered species
# (key_species below). The habit of the genera annotated only in keys
# (Byttneria, Abroma) and observations from later sections are scored by hand
# in raw/manual_rows.csv.
# Names are as printed.
#
# Sterculiaceae specifics:
# - Most genera have an apocarpous fruit of free follicles (Sterculia,
#   Firmiana, Scaphium, Pterocymbium, Pterygota) or samaroid carpels
#   (Heritiera). The follicle or fruit carpel is the fruitlet and is scored as
#   the fruit (entity_measured = follicle / fruit carpel), as for the monocarps
#   of Turner_2014; the number of follicles, their stalk and the nut and wing
#   of a samaroid carpel have no trait (unmapped). Capsules are the fruit.
# - The flowers of most genera have no corolla: the calyx is the perianth.
#   Calyx lobe length is flower_sepal_length (entity_measured = calyx lobe);
#   the whole calyx or its tube stays unmapped. Calyx lobe number is
#   flower_perianth_merism when the flower has no corolla.
# - Male, female and bisexual flowers are kept apart by entity_measured. The
#   anthers of the androgynophore are counted as fertile stamens (one stamen
#   per anther), sterile anthers of female flowers are not.
# - Palmately compound and trifoliate leaves: the blades are leaflets.
# - Colours on dried specimens are not scored. Fruit colour is the ripe
#   colour ("pale green turning slightly red-brown" -> red brown).
suppressPackageStartupMessages(library(tidyverse))
source("data/Wilkie_2011/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Wilkie_2011"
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
    str_replace_all("(?<=\\d)°", "") |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    str_replace_all("(?<=\\d)–\\s(?=\\d)", "–") |>
    str_replace_all("\\(\\s?[-–]\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    # "c.1 mm", "4–5- lobed"
    str_replace_all("\\bc\\.(?=\\d)", "c. ") |>
    str_replace_all("(?<=\\d-) (?=[a-z])", "") |>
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
negative <- \(x) {
  str_detect(x, "\\b(without|not|absent|lacking|no|non|none|if present)\\b")
}
hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsute|pilose|",
  "villous|villose|sericeous|velutinous|velvety|woolly|puberul|setose|",
  "strigose|scabrid|lanate|floccose|stellate"
)
dry_re <- "\\bdr(y|ying|ied)\\b"
num_words <- c(one = "1", two = "2", single = "1", three = "3", four = "4")

# ---- organs ---------------------------------------------------------------------

# Sentence organs (the description order of the TFSS guide). The first sentence
# of a description is the habit.
sent_organs <- tribble(
  ~organ           , ~re                                                                    ,
  "indumentum"     , "^(all parts|indumentum)\\b"                                           ,
  "bark"           , "^(outer |inner )?bark\\b"                                             ,
  "sapwood"        , "^sapwood\\b"                                                          ,
  "twigs"          , "^(young(est|er)? )?twigs?\\b"                                         ,
  "stipules"       , "^stipules?\\b"                                                        ,
  "terminal buds"  , "^(terminal|leaf) buds?\\b"                                            ,
  "leaves"         , "^leaves|^leaf\\b"                                                     ,
  "infructescence" , "^infructescences?\\b"                                                 ,
  "inflorescences" , "^inflorescences?\\b"                                                  ,
  "flower buds"    , "^flower buds?\\b"                                                     ,
  "flowers"        , "^((males?|female|bisexual|staminate|pistillate) )?flowers?\\b|^calyx" ,
  "young fruit"    , "^(young|immature) fruits?\\b"                                         ,
  "fruits"         , "^fruits?\\b"                                                          ,
  "seeds"          , "^seeds?\\b"
)
# Piece and chunk labels inside a sentence (first match wins)
part_organs <- tribble(
  ~organ                 , ~re                                                                             ,
  "inner bark"           , "^inner bark\\b"                                                                ,
  "bark"                 , "^(outer )?bark\\b"                                                             ,
  "buttresses"           , "^buttress"                                                                     ,
  "bole"                 , "^bole\\b"                                                                      ,
  "crown"                , "^crown\\b"                                                                     ,
  "twigs"                , "^(young(est|er)? |older )?twigs?\\b"                                           ,
  "leaflets"             , "^((central|middle|lateral) )?leaflets?\\b"                                     ,
  "lamina"               , "^(leaf )?blades?\\b"                                                           ,
  "basal veins"          , "^(with )?(\\d |\\d–\\d )?(pairs? of )?basal (veins?|venation|pair)"            ,
  "base"                 , "^bases?\\b"                                                                    ,
  "margin"               , "^margins?\\b"                                                                  ,
  "calyx lobes"          , "^calyx lobes?\\b"                                                              ,
  "corolla lobes"        , "^corolla lobes?\\b"                                                            ,
  "lobes"                , "^lobes?\\b"                                                                    ,
  "apex"                 , "^(apex|apices)\\b"                                                             ,
  "surface"              , "^(upper|lower|outer|inner|both)( and (upper|lower|outer|inner))? surfaces?\\b" ,
  "midrib"               , "^midribs?\\b"                                                                  ,
  "lateral veins"        , "^(lateral|main lateral) veins?\\b|^veins?\\b"                                  ,
  "intercostal venation" , "^(intercostal|tertiary|higher order|minor)"                                    ,
  "petiolules"           , "^petiolules?\\b"                                                               ,
  "petiole"              , "^petioles?\\b"                                                                 ,
  "rachis"               , "^(rachis|peduncles?)\\b"                                                       ,
  "bracts"               , "^(bracts?|bracteoles?)\\b"                                                     ,
  "pedicels"             , "^pedicels?\\b"                                                                 ,
  "calyx"                , "^calyx\\b"                                                                     ,
  "corolla"              , "^(corolla|petals?)\\b"                                                         ,
  "androgynophore"       , "^androgynophores?\\b"                                                          ,
  "staminodes"           , "^staminodes?\\b"                                                               ,
  "stamens"              , "^stamens?\\b"                                                                  ,
  "anthers"              , "^anthers?\\b"                                                                  ,
  "carpels"              , "^carpels?\\b"                                                                  ,
  "ovary"                , "^ovary\\b"                                                                     ,
  "ovules"               , "^ovules?\\b"                                                                   ,
  "styles"               , "^styles?\\b"                                                                   ,
  "stigma"               , "^stigmas?\\b"                                                                  ,
  "follicles"            , "^follicles?\\b"                                                                ,
  "nuts"                 , "^nuts?\\b"                                                                     ,
  "wing"                 , "^(dorsal and ventral )?wings?\\b"                                              ,
  "stalk"                , "^stalks?\\b"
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
    # descriptions of varieties in the key to varieties start "Stipules")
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
        # "lobes" belong to the calyx or corolla of their piece
        if (identical(c_org, "lobes")) {
          c_org <- if (cur %in% c("calyx", "corolla", "calyx lobes")) {
            paste(str_remove(cur, " lobes$"), "lobes")
          } else if (p_org %in% c("calyx", "corolla")) {
            paste(p_org, "lobes")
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
fruitlet_note <- c(
  follicle = "Follicle (fruitlet of the apocarpous fruit) scored as the fruit.",
  `fruit carpel` = "Samaroid or woody fruit carpel (fruitlet of the apocarpous fruit) scored as the fruit."
)
note_for <- \(em) if (is.na(em)) NA_character_ else fruitlet_note[[em]]
# a count chunk: "15(–16)", "anthers 10", "c. 15", "to 15"
count_of <- function(lx, label) {
  m <- str_match(
    lx,
    paste0(
      "^(?:",
      label,
      " )?((?:c\\.|to) ?)?(",
      cnt,
      ")",
      # not a size, a pair count, "2-locular" or a range cut short at "(–28)"
      "(?![\\d.–(-]|\\s?(mm|cm|×|\\(|or |pairs?\\b|locul))"
    )
  )
  if (is.na(m[1, 1])) NA_character_ else paste0(coalesce(m[1, 2], ""), m[1, 3])
}

# ---- scorers --------------------------------------------------------------------

# A chunk that states only the indumentum of its organ ("with dense rusty
# stellate hairs", "glabrous"): no scales, no alternative ("glabrous to
# densely stellate hairy", "glabrous or with ..."), no part of the organ
# ("towards apex", "on the veins"). `piece` is checked for a change with age
# and for a commonness word.
hairs_only <- function(core, piece, qual_text = piece) {
  lp <- str_to_lower(piece)
  str_detect(
    core,
    paste0("^(with |covered |densely |sparsely )?.*(", hair_re, ")|^glabrous$")
  ) &&
    !str_detect(core, "scale|lepidot|\\bwithout\\b|\\bnot\\b") &&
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
      "\\b(on|along|near|towards|at|in) (the )?(apex|base|veins?|midrib|margins?|axils?|lower|upper|young)"
    )
}
change_re <- paste0(
  "glabrescent|caducous|when young|initially|becoming|at first|early|young|",
  "especially|towards"
)
marks_re <- paste0(
  "\\s*\\b(with|and) [^,;]*\\b(streak|stripe|mark|fleck|spot|blotch|dot)",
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
        "flushed|suffused|mottled|when|covered|appear|becoming|turning"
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
      paste0(dry_re, "|\\byoung\\b|when fresh|inner|outer|surface")
    )
  ) {
    return(NA_character_)
  }
  if (str_detect(lx, "ripening|turning|becoming|when ripe")) {
    if (str_detect(lx, "when ripe")) {
      return(str_remove(lx, "\\s*when ripe.*$"))
    }
    return(str_remove(lx, "^.*\\b(ripening|turning|becoming)\\b"))
  }
  if (str_detect(lx, hair_re)) NA_character_ else lx
}

score_chunk <- function(cl) {
  organ <- cl$organ
  x <- cl$text
  lx <- str_to_lower(x)
  so <- coalesce(cl$sent_organ, "")
  # another taxon named in the chunk is not this taxon's value
  if (hedged(lx) || str_detect(x, "\\b[A-Z]\\. [a-z]{4,}\\b")) {
    return(NULL)
  }
  dried <- str_detect(lx, dry_re)
  acc <- flora_collector()
  add <- acc$add
  if (is.na(organ)) {
    return(NULL)
  }
  switch(
    organ,
    habit = {
      pre <- str_remove(
        str_extract(lx, "^[^0-9]*"),
        "\\s*\\b(up to|to|c\\.)\\s*$"
      )
      add(cat_rows("plant_growth_form", pre))
      add(cat_rows("leaf_phenology", lx))
      h <- grab(x, "(tall|high)\\b")
      # "Tree to 20 m, usually smaller": the first habit chunk may lack "tall"
      if (is.na(h) && cl$chunk <= 2) {
        h <- str_extract(
          x,
          paste0("\\bto ", rng, "\\s?m\\b(?!\\s?(diam|thick))")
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
          cq_text = x
        ))
      }
    },
    buttresses = if (so == "habit" && cl$chunk == 1) {
      # "buttresses to 1.2 m tall or absent", "if present small",
      # "present or absent" are alternatives, not a state
      if (
        !negative(str_to_lower(cl$piece_text)) &&
          !str_detect(str_to_lower(cl$piece_text), "\\bor\\b")
      ) {
        add(row("stem_base_form", "buttresses", "buttressed", raw = x))
      }
    },
    bole = if (so == "habit") add(cat_rows("stem_base_form", lx)),
    crown = if (so == "habit") add(cat_rows("plant_canopy_form", lx)),
    bark = if (
      so == "bark" &&
        !dried &&
        !str_detect(lx, "aromatic|lenticel|inside|when cut|slash")
    ) {
      # ground colour only: "red-brown with grey mottled appearance",
      # "reddish brown with grey patches"
      add(cat_rows("bark_colour", str_remove(lx, "\\s*\\bwith\\b.*$")))
      add(cat_rows("bark_texture", lx))
    },
    # "Twigs, buds and stipules with dense rusty stellate hairs": a sentence
    # listing several organs stays unmapped (skill open question, #171)
    twigs = if (
      so == "twigs" &&
        !dried &&
        !str_detect(str_to_lower(cl$sent_text), "^(young )?twigs?(,| and) ")
    ) {
      core <- str_squish(str_remove(lx, "^(young(est|er)? )?twigs? "))
      if (hairs_only(core, cl$piece_text)) {
        add(cat_rows("stem_hairs", core))
      }
    },
    `terminal buds` = if (so == "terminal buds") {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("bud_length", "bud_width"), x, em = "leaf bud"))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) {
          add(num_rows("bud_length", l, em = "leaf bud", cq_text = x))
        }
      }
    },
    leaves = if (so == "leaves" && !dried) {
      if (!str_detect(lx, hair_re)) {
        add(cat_rows("leaf_arrangement", lx))
        add(cat_rows("leaf_phyllotaxis", lx))
        add(cat_rows("leaf_phenology", lx))
      }
      compound <- str_detect(lx, "compound|foliate")
      if (str_detect(lx, "\\bsimple\\b") || compound) {
        add(cat_rows("leaf_compoundness", lx))
        # "simple or palmately compound": the division is an alternative,
        # not a state of every member (Sterculia genus)
        if (!str_detect(str_to_lower(cl$piece_text), "\\bsimple\\b")) {
          add(cat_rows("leaf_lamina_division", lx))
        }
      }
      # "palmately compound with 5–7 leaflets", "with 5–7-leaflets"
      m <- str_match(lx, paste0("with (", cnt, ")[- ]leaflets"))
      if (!is.na(m[1, 1])) {
        add(count_rows("leaflet_count", x, m[1, 2]))
      }
      # "Leaves ovate-lanceolate" with no blade piece
      if (
        str_detect(lx, "^leaves [a-z]+-[a-z]+$") &&
          identical(cl$leaf_kind, "simple")
      ) {
        add(cat_rows("leaf_shape", lx))
      }
      # "Leaves papery, 5–16 × 2–16 cm" with no blade piece
      if (!is.null(grab_dims(x)) && identical(cl$leaf_kind, "simple")) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      }
    },
    leaflets = if (so == "leaves") {
      if (!is.null(grab_dims(x))) {
        # "central leaflet larger than others, 9–13 × 4.5–7.5 cm"
        if (identical(cl$leaf_kind, "compound")) {
          add(dim_rows(c("leaflet_length", "leaflet_width"), x))
        }
      } else {
        v <- count_of(lx, "leaflets")
        if (!is.na(v)) add(count_rows("leaflet_count", x, v))
      }
    },
    lamina = if (so == "leaves" && !dried && !is.na(cl$leaf_kind)) {
      em <- if (cl$leaf_kind == "compound") "leaflet" else NA_character_
      if (!is.null(grab_dims(x))) {
        tr <- if (cl$leaf_kind == "compound") {
          c("leaflet_length", "leaflet_width")
        } else {
          c("leaf_length", "leaf_width")
        }
        add(dim_rows(tr, x))
      } else if (
        str_detect(lx, "^glabrous( on both surfaces)?$") &&
          !str_detect(
            str_to_lower(cl$piece_text),
            paste0(change_re, "|", hair_re)
          )
      ) {
        # "blades papery, glabrous": both surfaces
        add(row("leaf_hairs_adult_leaves", "glabrous", raw = x))
      } else if (str_detect(lx, "times as long as wide")) {
        m <- str_match(lx, paste0("^(", rng, ") times as long as wide"))
        if (!is.na(m[1, 1])) {
          add(count_rows(
            "leaf_length_to_width_ratio",
            x,
            m[1, 2],
            em = em,
            unit = "{dimensionless}",
            notes = "Length 'times as long as wide' scored as the ratio."
          ))
        }
      } else if (
        !str_detect(lx, "\\d|shiny|dull|glossy|above|below|beneath|lobe")
      ) {
        add(cat_rows("leaf_shape", lx, em = em))
      }
    },
    base = if (
      so == "leaves" &&
        !dried &&
        !is.na(cl$leaf_kind) &&
        !str_detect(lx, "gland|petiole|vein")
    ) {
      em <- if (cl$leaf_kind == "compound") "leaflet" else NA_character_
      add(cat_rows("leaf_base_shape", lx, em = em))
    },
    margin = if (so == "leaves" && !dried && !is.na(cl$leaf_kind)) {
      em <- if (cl$leaf_kind == "compound") "leaflet" else NA_character_
      add(cat_rows("leaf_margin", lx, em = em))
    },
    apex = if (so == "leaves" && !dried && !is.na(cl$leaf_kind)) {
      em <- if (cl$leaf_kind == "compound") "leaflet" else NA_character_
      add(cat_rows("leaf_apex_shape", lx, em = em))
    },
    `lateral veins` = if (so == "leaves") {
      # "arising from midrib at an angle of (40–)50–70"
      m <- str_match(lx, paste0("at an angle of (", cnt, ")"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "leaf_secondary_vein_angle",
          x,
          m[1, 2],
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
      if (!str_detect(lx, "unknown|branch")) {
        add(cat_rows("inflorescence_type", lx))
      }
      l <- grab(x, "long")
      if (!is.na(l) && !str_detect(lx, "branch")) {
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
    pedicels = if (so %in% c("inflorescences", "flowers")) {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("pedicel_length", l, cq_text = x))
    },
    `flower buds` = if (so == "flower buds" && !dried) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("bud_length", "bud_width"), x, em = "flower bud"))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) {
          add(num_rows("bud_length", l, em = "flower bud", cq_text = x))
        }
        w <- grab(x, "(diam(eter|\\.)?|across|wide)")
        if (!is.na(w) && !str_detect(lx, "\\bat (the )?base")) {
          add(num_rows(
            "bud_width",
            str_remove(w, "\\s?(diam|across|wide).*"),
            em = "flower bud",
            notes = "Bud diameter scored as bud_width.",
            cq_text = x
          ))
        }
      }
    },
    flowers = if (
      so == "flowers" && !str_detect(lx, "unknown|not (seen|known)")
    ) {
      add(cat_rows("flower_structural_sex_type", lx))
      add(cat_rows("flower_perianth_symmetry", lx))
      add(cat_rows("flower_scent_production", lx))
      lc <- str_remove(lx, marks_re)
      # the colour of the flower, not of its anthers, stamens or other parts,
      # and not in a male or female flower sentence ("yellow anthers")
      if (
        perianth_colour_ok(lc) &&
          cl$piece == 1 &&
          !str_detect(
            str_to_lower(cl$sent_text),
            "^(males?|female|bisexual) flowers?"
          ) &&
          !str_detect(
            lc,
            "anther|stamen|androgynophore|carpel|stigma|style|calyx|lobe|bract|disc"
          )
      ) {
        add(mut(cat_rows("flower_colour", lc), trait_value_raw = x))
      }
      l <- grab(x, "long")
      # the flower itself measured ("Male flowers 3–5 mm long"), not a part
      # in the same chunk ("Male flowers with androgynophore 0.1–0.2 mm long")
      if (
        !is.na(l) &&
          str_detect(
            lx,
            "^((males?|female|bisexual) )?flowers? (c\\. |to )?[\\d(]"
          )
      ) {
        add(num_rows("flower_length", l, cq_text = x))
      }
      m <- str_match(lx, "\\b(\\d)-merous\\b")
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_perianth_merism", x, m[1, 2]))
      }
    },
    `calyx lobes` = if (so == "flowers") {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(
          c("flower_sepal_length", "flower_sepal_width"),
          x,
          em = "calyx lobe"
        ))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) {
          add(num_rows(
            "flower_sepal_length",
            l,
            em = "calyx lobe",
            cq_text = x
          ))
        }
      }
    },
    `corolla lobes` = ,
    corolla = if (so == "flowers") {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("flower_petal_length", "flower_petal_width"), x))
      } else {
        l <- grab(x, "long")
        if (!is.na(l)) add(num_rows("flower_petal_length", l, cq_text = x))
      }
    },
    stamens = if (
      so == "flowers" &&
        !str_detect(lx, "sterile|rudimentary") &&
        !str_detect(str_to_lower(cl$sent_text), "^female")
    ) {
      v <- count_of(lx, "stamens?")
      if (!is.na(v)) {
        add(count_rows("flower_fertile_stamens_count", x, v))
      }
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_stamen_length", l, cq_text = x))
    },
    anthers = if (
      so == "flowers" &&
        !str_detect(str_to_lower(cl$sent_text), "^female") &&
        # sterile anthers, not the anthers around the rudimentary carpels
        !str_detect(
          lx,
          "\\(?(sterile|rudimentary)\\)? anthers|anthers \\(?sterile|smaller"
        )
    ) {
      v <- count_of(lx, "anthers?")
      # the anthers are counted only where the stamens are not
      if (!is.na(v) && !str_detect(str_to_lower(cl$sent_text), "stamens \\d")) {
        add(count_rows(
          "flower_fertile_stamens_count",
          x,
          v,
          notes = "Anthers of the androgynophore counted as fertile stamens (one stamen per anther)."
        ))
      }
    },
    carpels = if (
      (so %in% c("flowers", "habit") || cl$rank_ %in% c("family", "genus")) &&
        !str_detect(lx, "^\\(?(rudimentary|sterile)") &&
        !str_detect(str_to_lower(cl$sent_text), "^males? flowers?")
    ) {
      v <- count_of(lx, "carpels?")
      if (!is.na(v)) {
        add(count_rows("flower_structural_carpels_count", x, v))
      }
      m <- str_match(
        lx,
        paste0("each (?:with|containing) (c\\. ?)?(", cnt, ") ovules")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          paste0(coalesce(m[1, 2], ""), m[1, 3])
        ))
      }
    },
    ovary = if (
      so %in% c("flowers", "habit") || cl$rank_ %in% c("family", "genus")
    ) {
      # one locule per carpel: placentation axile in the family
      m <- str_match(
        lx,
        paste0("(?<![\\d–(])(", cnt, ")-(locular|carpellate)\\b")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          m[1, 2],
          notes = if (m[1, 3] == "locular") {
            "Ovary locules counted as carpels."
          } else {
            NA_character_
          }
        ))
      }
    },
    ovules = {
      m <- str_match(
        lx,
        paste0("^ovules? (c\\. ?)?(", cnt, ") (in|per) each carpel")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_ovules_per_functional_carpel_count", x, m[1, 3]))
      }
    },
    styles = if (so == "flowers") {
      l <- grab(x, "long")
      if (!is.na(l)) add(num_rows("flower_style_length", l, cq_text = x))
    },
    fruits = ,
    follicles = if (so == "fruits") {
      em <- cl$fruit_em
      if (organ == "fruits") {
        add(cat_rows("fruit_type", lx))
      }
      add(mut(cat_rows("fruit_dehiscence", lx), notes = note_for(em)))
      # "Fruit comprising 2–5 ...", "a cluster of 1–5 ...": a count of
      # follicles, not a size
      count_first <- str_detect(
        lx,
        "^(fruits?|follicles?) (a |an |comprising |a cluster of |composed of )?(c\\. |to )?\\d"
      ) &&
        !str_detect(lx, "\\d\\s?(mm|cm)\\b")
      if (!count_first) {
        if (!is.null(grab_dims(x))) {
          add(mut(
            dim_rows(c("fruit_length", "fruit_width"), x, em = em),
            notes = str_squish(paste(notes, coalesce(note_for(em), "")))
          ))
        } else {
          d <- grab(x, "(in )?(diam(eter|\\.)?|across|wide)")
          if (!is.na(d)) {
            add(num_rows(
              "fruit_width",
              str_remove(d, "\\s?(in )?(diam|across|wide).*"),
              em = em,
              notes = str_squish(paste(
                "Diameter scored as fruit_width.",
                coalesce(note_for(em), "")
              )),
              cq_text = x
            ))
          }
          l <- grab(x, "long")
          if (!is.na(l)) {
            add(num_rows(
              "fruit_length",
              l,
              em = em,
              notes = note_for(em),
              cq_text = x
            ))
          }
        }
      }
      fc <- fruit_colour_text(lx)
      if (!is.na(fc)) {
        add(mut(
          cat_rows("fruit_colour", fc, em = em),
          trait_value_raw = x,
          notes = note_for(em)
        ))
      }
      if (
        !dried &&
          hairs_only(
            str_squish(str_remove(lx, "^(fruits?|follicles?) ")),
            cl$piece_text,
            lx
          )
      ) {
        add(cat_rows("fruit_surface_hairs", lx, em = em))
      }
      if (!str_detect(lx, "\\d|×")) {
        add(cat_rows("fruit_shape", lx, em = em))
      }
    },
    surface = if (
      so == "fruits" &&
        str_detect(str_to_lower(cl$organ_text), "^outer surface")
    ) {
      em <- cl$fruit_em
      core <- str_squish(str_remove(lx, "^outer surface "))
      if (hairs_only(core, cl$piece_text, lx)) {
        add(cat_rows("fruit_surface_hairs", core, em = em))
      }
    },
    wing = if (so == "fruits" && cl$chunk == 1 && !negative(lx)) {
      add(row(
        "dispersal_appendage",
        "wing",
        "wings",
        em = cl$fruit_em,
        raw = x,
        notes = "Wing of the fruit carpel."
      ))
    },
    seeds = if (so == "seeds") {
      ls <- str_replace(lx, "^(seeds? )(\\d+) or (\\d+)\\b", "\\1\\2–\\3")
      for (w in names(num_words)) {
        ls <- str_replace(
          ls,
          paste0("^(seeds? )", w, "\\b"),
          paste0("\\1", num_words[[w]])
        )
      }
      m <- str_match(
        ls,
        paste0(
          "^seeds? (c\\. )?(",
          cnt,
          ")(?: \\([^)]*\\))?\\s+(in|per)\\s+(each )?(follicle|fruit carpel|carpel|fruit)\\b"
        )
      )
      if (!is.na(m[1, 1]) && !is.na(cl$fruit_em_par)) {
        add(count_rows(
          "seeds_per_fruit",
          x,
          paste0(coalesce(m[1, 2], ""), m[1, 3]),
          em = cl$fruit_em_par,
          unit = "{count}/{count}",
          notes = note_for(cl$fruit_em_par)
        ))
      }
      # sizes of winged seeds include the wing (Pterospermum, Pterygota,
      # Melochia): not scored, as in Mabberley_2007
      winged <- str_detect(
        str_to_lower(cl$sent_text),
        "\\bwing(ed)?\\b(?! ?less)"
      ) &&
        !str_detect(str_to_lower(cl$sent_text), "without (a )?wing")
      if (!dried) {
        l <- grab(x, "long")
        w <- grab(x, "(diam(eter|\\.)?|across|wide|broad)")
        if (!is.na(l) && !winged) {
          add(num_rows("seed_length", l, cq_text = x))
        }
        if (!is.na(w) && !winged) {
          add(num_rows(
            "seed_width",
            str_remove(w, "\\s?(diam|across|wide|broad).*"),
            notes = "Seed diameter scored as seed_width.",
            cq_text = x
          ))
        }
        if (!str_detect(lx, "\\d")) {
          add(cat_rows("seed_shape", lx))
          # "seeds with a red aril": the aril colour is not the seed colour
          if (!str_detect(lx, "aril")) {
            add(cat_rows("seed_colour", lx))
          }
          add(cat_rows("seed_surface_texture", lx))
          if (str_detect(lx, "^(seeds? )?winged\\b")) {
            add(row("dispersal_appendage", "winged", "wings", raw = x))
          }
          if (
            str_detect(lx, "\\baril\\b") &&
              !str_detect(lx, "\\b(without|no|lacking) (an? )?aril")
          ) {
            add(row("dispersal_appendage", "aril", "aril", raw = x))
          }
        }
      }
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  # "Male flowers: ...", "Female flowers with ...", "Bisexual flowers: ...":
  # the parts belong to the flowers of one sex
  sex <- str_match(
    str_to_lower(cl$sent_text),
    "^(males?|female|bisexual|staminate|pistillate) flowers?"
  )[, 2]
  if (!is.na(sex) && so == "flowers") {
    sex <- c(
      male = "male",
      males = "male",
      staminate = "male",
      female = "female",
      pistillate = "female",
      bisexual = "bisexual"
    )[[sex]]
    out <- out |>
      filter(trait != "flower_structural_sex_type") |>
      mutate(
        entity_measured = str_squish(paste(
          paste(sex, "flower"),
          coalesce(entity_measured, "")
        ))
      )
  }
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

# Leaf indumentum is stated per surface ("upper surface glabrous, lower
# surface with dense stellate hairs"): hairy when a surface is hairy, glabrous
# when both are; nothing when a surface is glabrescent (a change with age), a
# list of alternatives ("glabrous to densely stellate hairy"), or only hairy on
# the midrib, veins or in vein axils. Scales are not hairs.
leaf_hairs <- function(piece) {
  lp <- str_to_lower(flora_drop_asides(piece))
  if (str_detect(lp, paste0(change_re, "|sub-?glabrous|hedged"))) {
    return(NULL)
  }
  ch <- flora_split_pieces(lp, ",")
  surf <- rep(NA_character_, length(ch))
  cur <- NA_character_
  for (i in seq_along(ch)) {
    s <- str_match(
      ch[i],
      "^(upper|lower|both|lower and upper|upper and lower) surfaces?"
    )[, 2]
    if (!is.na(s)) {
      cur <- if (s %in% c("upper", "lower")) s else "both"
    }
    surf[i] <- cur
  }
  state <- c(upper = NA_character_, lower = NA_character_)
  for (s in c("upper", "lower")) {
    sc <- ch[surf %in% c(s, "both")]
    if (!length(sc)) {
      next
    }
    alt <- str_detect(
      sc,
      paste0(
        "glabr[a-z]* (or|to) |(",
        hair_re,
        ")[a-z]* (or|to) [a-z -]*glabr|",
        "\\bor (with|glabr)"
      )
    )
    if (any(alt) || any(str_detect(sc, flora_qual_re))) {
      state[s] <- "unclear"
      next
    }
    local <- str_detect(sc, "midrib|vein|axil|margin|base|domatia|except|but")
    hairy <- str_detect(sc, hair_re) &
      !str_detect(sc, "^glabrous\\b") &
      !str_detect(sc, "\\bwithout\\b") &
      !local
    gl <- str_detect(sc, "\\bglabrous\\b") & !local
    state[s] <- if (any(hairy)) {
      "hairy"
    } else if (any(gl) && !any(local)) {
      "glabrous"
    } else {
      "unclear"
    }
  }
  if (any(state %in% "hairy")) {
    return(row("leaf_hairs_adult_leaves", "hairy", raw = piece))
  }
  if (all(state %in% "glabrous")) {
    return(row("leaf_hairs_adult_leaves", "glabrous", raw = piece))
  }
  NULL
}

# Flower merism from the corolla, or from the calyx when there is no corolla
# ("calyx (4–)5-lobed", "lobes 5"); one row per flower sentence.
merism_rows <- function(cl, has_corolla) {
  pieces <- cl |>
    filter(sent_organ == "flowers") |>
    distinct(sentence, piece, piece_text, piece_organ, sent_text)
  out <- list()
  for (i in seq_len(nrow(pieces))) {
    lp <- str_to_lower(pieces$piece_text[i])
    target <- if (has_corolla) {
      "^(corolla|petals)"
    } else {
      "^(calyx|flowers?; calyx)"
    }
    if (
      !str_detect(lp, paste0(target, "\\b")) &&
        pieces$piece_organ[i] %notin% c(if (has_corolla) "corolla" else "calyx")
    ) {
      next
    }
    if (str_detect(lp, "^(male|female|bisexual)")) {
      next
    }
    m <- str_match(
      lp,
      paste0(
        "(?<![\\d–(])(",
        cnt,
        ")-lobed\\b|\\blobes (",
        cnt,
        ")(?![\\d.–]|\\s?(mm|cm|×))"
      )
    )
    if (is.na(m[1, 1])) {
      next
    }
    v <- coalesce(m[1, 2], m[1, 3])
    sex <- str_match(
      str_to_lower(pieces$sent_text[i]),
      "^(male|female|bisexual) flowers?"
    )[, 2]
    r <- count_rows(
      "flower_perianth_merism",
      pieces$piece_text[i],
      v,
      em = if (is.na(sex)) NA_character_ else paste(sex, "flower"),
      notes = if (has_corolla) {
        "Corolla lobes counted."
      } else {
        "Calyx lobes counted: the flower has no corolla."
      }
    )
    if (!is.null(r)) {
      r$sentence <- pieces$sentence[i]
      r$piece <- pieces$piece[i]
      out[[length(out) + 1]] <- r
    }
  }
  bind_rows(out)
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?", unit_re)) ~ "size",
    str_detect(lx, paste0("glabr|lepidot|scale|", hair_re)) ~ "indumentum",
    str_detect(
      lx,
      "coriaceous|chartaceous|membranous|woody|fleshy|corky|rigid|fibrous|leathery|papery"
    ) ~ "texture",
    str_detect(lx, "vein|venation|reticulat|scalariform") ~ "venation",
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

parse_description <- function(p, leaf_kind, fruit_em_par) {
  text <- prep(p$text)
  cl <- split_clauses(text, p$first_par)
  if (!nrow(cl)) {
    return(NULL)
  }
  cl$id <- seq_len(nrow(cl))
  cl$rank_ <- p$rank
  cl$leaf_kind <- leaf_kind
  cl$fruit_em_par <- fruit_em_par
  # the fruitlet of a fruit sentence
  cl$fruit_em <- case_when(
    str_detect(str_to_lower(cl$sent_text), "follicle") ~ "follicle",
    str_detect(
      str_to_lower(cl$sent_text),
      "fruit carpels?|carpels samaroid"
    ) ~ "fruit carpel",
    TRUE ~ NA_character_
  )
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    r <- score_chunk(as.list(cl[i, ]))
    # A chunk that inherits its organ gives a number only when the number
    # comes first ("5–25 cm long")
    # ("5–25 cm long"), or follows a blade shape ("oblong-obovate 30–50 ×
    # 15–25 cm")
    if (
      !is.null(r) &&
        !cl$named[i] &&
        !(cl$organ[i] %in%
          c("lamina", "leaflets") &&
          str_detect(cl$text[i], "^[a-z-]+( to [a-z-]+)? \\(?\\d")) &&
        !str_detect(str_to_lower(cl$text[i]), "^((up )?to |c\\. ?)?[\\d(]")
    ) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    r
  })
  cl$hair_done <- FALSE
  # leaf indumentum per surface: the surface pieces of a leaf sentence
  surf_pieces <- cl |>
    filter(
      sent_organ %in% "leaves",
      str_detect(
        str_to_lower(piece_text),
        "^(upper|lower|both|lower and upper|upper and lower) surfaces?\\b"
      )
    ) |>
    distinct(sentence, piece, piece_text)
  for (k in seq_len(nrow(surf_pieces))) {
    h <- leaf_hairs(surf_pieces$piece_text[k])
    ids <- cl$id[
      cl$sentence == surf_pieces$sentence[k] & cl$piece == surf_pieces$piece[k]
    ]
    if (!is.null(h)) {
      cl$rows[[ids[1]]] <- bind_rows(cl$rows[[ids[1]]], h)
      hair_ids <- ids[str_detect(
        str_to_lower(cl$text[ids]),
        paste0("glabr|", hair_re)
      )]
      cl$hair_done[hair_ids] <- TRUE
    }
  }
  # merism
  has_corolla <- str_detect(
    str_to_lower(text),
    "\\b(corolla|petals)\\b(?! absent)"
  )
  mr <- merism_rows(cl, has_corolla)
  if (nrow(mr)) {
    for (k in seq_len(nrow(mr))) {
      ids <- cl$id[cl$sentence == mr$sentence[k] & cl$piece == mr$piece[k]]
      hit <- ids[str_detect(cl$text[ids], "-lobed|^lobes \\d")]
      i1 <- if (length(hit)) hit[1] else ids[1]
      cl$rows[[i1]] <- bind_rows(
        cl$rows[[i1]],
        select(mr[k, ], -sentence, -piece)
      )
    }
  }
  cl <- flora_chunk_pages(cl, text, p)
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
      # a commonness word earlier in the piece qualifies the chunks after it
      piece_qualified = FALSE
    ) |>
    ungroup() |>
    select(-sentence, -piece)
  # only the first size of a trait in a piece is scored; later sizes stay
  # unmapped
  dup_size <- mapped |>
    filter(unit %in% c("mm", "cm", "m")) |>
    left_join(cl |> select(id, sentence, piece), by = "id") |>
    arrange(id) |>
    group_by(sentence, piece, trait, entity_measured) |>
    filter(id != first(id)) |>
    pull(id)
  mapped <- mapped |> filter(!(id %in% dup_size & unit %in% c("mm", "cm", "m")))
  scored[cl$id %in% dup_size & cl$id %notin% mapped$id] <- FALSE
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
              "midrib",
              "lateral veins",
              "basal veins",
              "intercostal venation",
              "surface"
            ) &
            sent_organ %in% "leaves" ~ paste(
            "leaf",
            str_replace(organ, "lamina", "blade")
          ),
          organ %in% c("base", "apex", "margin", "surface") ~ paste(
            sent_organ,
            organ
          ),
          organ == "stalk" ~ "fruit stalk",
          organ == "nuts" ~ "fruit carpel nut",
          organ == "wing" ~ "fruit carpel wing",
          TRUE ~ organ
        ),
        character_of(text),
        case_when(
          !is.na(aside) ~ "aside in a scored clause",
          hedged(text) ~ "hedged",
          str_detect(text, "\\b[A-Z]\\. [a-z]{4,}\\b") ~ "names another taxon",
          str_detect(
            str_to_lower(text),
            dry_re
          ) ~ "colour or surface on drying (herbarium)",
          organ == "androgynophore" ~ "androgynophore; candidate trait",
          organ == "calyx" &
            character_of(text) ==
              "size" ~ "whole calyx or calyx tube length; candidate trait",
          organ == "stalk" &
            character_of(text) == "size" ~ "fruit stalk size; candidate trait",
          organ == "nuts" ~ "nut of the samaroid fruit carpel; candidate trait",
          organ == "wing" &
            character_of(text) == "size" ~ "wing size; candidate trait",
          organ == "petiolules" &
            character_of(text) == "size" ~ "candidate petiolule length",
          organ == "twigs" &
            character_of(text) == "size" ~ "twig diameter; candidate trait",
          organ == "buttresses" ~ "buttress size or presence with alternatives",
          sent_organ == "fruits" &
            str_detect(
              str_to_lower(text),
              "(cluster|comprising|composed) of (\\(?\\d|\\d)"
            ) ~ "number of follicles or carpels per fruit; candidate trait",
          organ == "lateral veins" &
            str_detect(text, "pairs") ~ "lateral vein pairs; candidate trait",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped |> select(-id), unmapped) |>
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

# ---- descriptions ------------------------------------------------------------------

# habit of the taxa annotated only in keys; observations from later sections
manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))

# Melochia corchorifolia is described in full, but only in the key to
# Melochia species: scored like the numbered species.
key_species <- "Melochia corchorifolia"
paras <- bind_rows(
  paras,
  flora_key_paras(manual, key_species, until = "A weedy species") |>
    mutate(status = "accepted")
)
manual <- filter(manual, taxon_name %notin% key_species | !is.na(trait))

desc_paras <- paras |>
  filter(
    section == "Description",
    rank %in% c("family", "genus", "species", "variety")
  ) |>
  group_by(block) |>
  mutate(first_par = row_number() == 1) |>
  ungroup()

# Leaf kind per block: compound when the leaf sentence names only compound
# leaves; NA (blades not scored) when it names simple and compound leaves.
leaf_kind_of <- function(txt) {
  s <- str_to_lower(flora_drop_asides(prep(txt)))
  leaf <- str_extract(s, "\\bleaves[^.;]*")
  if (is.na(leaf)) {
    return("simple")
  }
  comp <- str_detect(leaf, "compound|foliate|leaflets")
  simp <- str_detect(leaf, "\\bsimple\\b")
  case_when(comp & simp ~ NA_character_, comp ~ "compound", TRUE ~ "simple")
}
# seed counts per fruitlet: the fruit of the block
fruit_em_of <- function(txt) {
  s <- str_to_lower(txt)
  case_when(
    str_detect(s, "follicle") ~ "follicle",
    str_detect(s, "fruit carpels?|carpels samaroid") ~ "fruit carpel",
    TRUE ~ NA_character_
  )
}
block_kind <- desc_paras |>
  group_by(block) |>
  summarise(
    leaf_kind = leaf_kind_of(paste(text, collapse = " ")),
    fruit_em_par = fruit_em_of(paste(text, collapse = " ")),
    .groups = "drop"
  )
desc_paras <- desc_paras |> left_join(block_kind, by = "block")

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(
    desc_paras[i, ],
    desc_paras$leaf_kind[i],
    desc_paras$fruit_em_par[i]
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
# Sterculia rubiginosa is described as a species and its three varieties in
# the key to varieties; they inherit from the species. S. coccinea and S.
# cordata are described only through their one variety in the region.
key_varieties <- paste(
  "Sterculia rubiginosa",
  c("var. setistipula", "var. rubiginosa", "var. divaricata")
)
members <- taxa |>
  filter(has_description, block %notin% key_varieties) |>
  transmute(block, genus, group = NA_character_, species, rank)

# Family and genus statements tied to named genera or to part of the group
# ("in some species", "Bornean species") hold for those taxa only.
named_genus <- paste0(
  "\\b(",
  gen_re,
  "|Abroma|Byttneria)\\b|\\bspecies\\b|\\bsect\\.|\\bsome\\b|\\bfew\\b|",
  "\\bin tree\\b|\\b[A-Z]\\. [a-z]{4,}"
)
higher <- own |>
  filter(
    rank %in% c("family", "genus"),
    !str_detect(coalesce(trait_value_raw, ""), named_genus),
    !str_detect(coalesce(piece_text, ""), named_genus),
    # "Leaves spirally arranged or alternate": neither state is universal
    !str_detect(
      str_to_lower(coalesce(trait_value_raw, "")),
      "(spiral[a-z]*( arranged)?|alternate|distichous) or (spiral|alternate|distichous)"
    )
  )
copied <- flora_copy_down(
  higher_rows = higher,
  own_rows = own |> filter(rank %in% c("species", "variety")),
  members = members
)
# "Flowers unknown", "Female flowers unknown", "Fruits unknown" block copy-down
# of those organs
unknown <- own |>
  filter(str_detect(
    trait_value_raw,
    "^(Inflorescences and flowers|Flowers|Male flowers|Female flowers|Fruits?( and seeds| carpels)?|Seeds) (are )?unknown"
  )) |>
  transmute(
    block,
    what = str_to_lower(word(trait_value_raw, 1, 2)),
    phrase = str_extract(trait_value_raw, "^.*unknown")
  )
flower_traits <- c(
  "flower_structural_sex_type",
  "flower_perianth_merism",
  "flower_colour",
  "flower_scent_production",
  "flower_perianth_symmetry",
  "flower_fertile_stamens_count",
  "flower_structural_carpels_count",
  "flower_ovules_per_functional_carpel_count",
  "inflorescence_type"
)
fruit_traits <- c(
  "fruit_type",
  "fruit_dehiscence",
  "fruit_colour",
  "fruit_shape",
  "fruit_surface_hairs",
  "seed_shape",
  "seed_colour",
  "dispersal_appendage"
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
      !(str_detect(
        coalesce(what, ""),
        "inflorescences and|flowers unknown|^flowers"
      ) &
        trait %in% flower_traits),
      !(str_detect(coalesce(what, ""), "male flowers") &
        str_detect(coalesce(entity_measured, ""), "^male flower")),
      !(str_detect(coalesce(what, ""), "female flowers") &
        str_detect(coalesce(entity_measured, ""), "^female flower")),
      !(str_detect(coalesce(what, ""), "fruit") & trait %in% fruit_traits)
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
    # a TFSS species description describes the species in Sabah and Sarawak
    population_region = if_else(
      taxon_rank %in%
        c("species", "variety") &
        is.na(rank_scored_from) &
        !is.na(trait) &
        # recorded in Borneo, with no Sabah or Sarawak locality
        taxon_name %notin% key_species,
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

fruits_unknown <- unknown$block[str_detect(unknown$what, "fruit|seed")]
out <- bind_rows(out, manual) |>
  flora_copy_genus_facts(
    setdiff(c(members$block, key_varieties), fruits_unknown)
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
        "incompletely known" ~ "Incompletely known species (p. 407): nomenclature only, no description; not scored.",
      block %in%
        c(
          "Sterculia coccinea",
          "Sterculia cordata"
        ) ~ "Described only through its one variety in Sabah and Sarawak; no species-rank rows.",
      block %in%
        c(
          "Sterculia coccinea var. coccinea",
          "Sterculia cordata var. montana"
        ) ~ "The only variety in Sabah and Sarawak: its description is scored at variety rank.",
      block %in%
        key_varieties ~ "Variety described in the key to varieties (pp. 403--404): scored at variety rank, silent traits inherited from the species.",
      block %in%
        key_species ~ "Herb or shrub described only in the key to Melochia species (p. 362), in full: scored like the numbered species. Recorded in Borneo with no Sabah or Sarawak locality.",
      block %in%
        sole_species ~ "Only species of its genus in Sabah and Sarawak; heading unnumbered.",
      !is.na(what) ~ paste0(
        "Description says ",
        what,
        ": no values for those organs copied down."
      ),
      TRUE ~ ""
    )
  ) |>
  bind_rows(
    tibble(
      taxon_name = c("Byttneria", "Abroma"),
      taxon_rank = "genus",
      status = "key annotation",
      flag = c(
        "Climbing genus (c. 4 species in Sabah and Sarawak) described only as an annotation in the key to genera (pp. 332--333); only its habit is scored, at genus rank, from raw/manual_rows.csv; the annotation is kept as one unmapped row.",
        "Shrubby genus (less than 4 m tall; 'probably only a single variable species, A. augusta') described only as an annotation in the key to genera (p. 333); only its habit is scored, at genus rank, from raw/manual_rows.csv; the annotation is kept as one unmapped row."
      )
    ) |>
      left_join(n_mapped, by = "taxon_name") |>
      mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L))
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
