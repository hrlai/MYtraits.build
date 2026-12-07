# DeWilde_2000: extract traits from the Tree Flora of Sabah and Sarawak
# Myristicaceae treatment (W.J.J.O. de Wilde 2000, TFSS vol. 3: 335--473).
# Input is the PDF text layer (2007 electronic edition, born-digital),
# segmented in raw/segment_source.R. Clause parser after DeWilde_2018, the
# FPM treatment of the same family by the same first author; the two are
# separate sources and no description is shared.
#
# Writes (run from the repository root):
#   data/DeWilde_2000/raw/trait_data.csv      mapped and unmapped records
#   data/DeWilde_2000/raw/unmapped_terms.csv  summary of the unmapped records
#   data/DeWilde_2000/raw/taxon_flags.csv     headings processed, rank, flags
#
# Each description is split into sentences (one organ each), ";" pieces and
# "," chunks. A chunk takes the organ it starts with, else the organ of its
# piece or sentence. In a TFSS leaf sentence the blade piece has no label
# ("Leaves chartaceous, ...; elliptic, 10--20 x 4--8 cm, base ..."): an
# unlabelled piece after the first is the blade. "Male flowers:" and "Female
# flowers:" sentences put their values on `entity_measured` (male / female
# flower, male / female flower bud). Scorers run per organ; every chunk that
# scores nothing stays as an unmapped row. Parenthetical asides that are not
# numbers are taken out before scoring and kept as unmapped rows. Later
# sections (Distribution, Ecology, Uses, Taxonomic notes, Notes, vernacular
# names) are kept one sentence per row; flowering and fruiting months are
# scored from Ecology sentences; the family Ecology statements are in
# raw/manual_rows.csv. Keys and figures are not read. Names are as printed.
suppressPackageStartupMessages(library(tidyverse))
source("data/DeWilde_2000/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "DeWilde_2000"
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

aside_re <- "\\s?\\((?![–\\d]|c\\.)[^)]*\\)"

prep <- function(x) {
  x |>
    # "Trees, monoecious (always?)", "aril yellow (always?)", "?without starch":
    # the author's query is a hedge
    str_replace_all("\\s?\\(always\\?\\)", " possibly") |>
    str_replace_all("\\?(?=[a-z])", "possibly ") |>
    # "(ob)ovoid" names two shapes; "(sub)globose" is subglobose
    str_replace_all("\\(ob\\)([a-z]+)", "\\1 or ob\\1") |>
    str_replace_all("\\(sub\\) ?([a-z]+)", "sub\\1") |>
    # counts: "lobes (2 or) 3 or 4", "anthers (6 or) 7--11", "lobes 3 or 4"
    str_replace_all("\\((\\d+) or\\) ?(?=\\d)", "(\\1–)") |>
    # "perianth (3- or) 4-lobed in male, (2- or) 3-lobed in female"
    str_replace_all("\\((\\d)- or\\) ?(?=\\d-lobed)", "(\\1–)") |>
    str_replace_all(
      "\\b(lobes|anthers) (\\(\\d+–\\))?(\\d+) or (\\d+)\\b",
      "\\1 \\2\\3–\\4"
    ) |>
    # "Treelet 2 m tall to tree 12 m tall": one height range; "beginning to
    # flower at 2 m" is not the plant height (skill step 4)
    str_replace_all(
      "\\b(beginning to flower|flowering) at [\\d.]+ m( tall)?\\s?",
      ""
    ) |>
    str_replace_all("(\\d+) m tall to tree (\\d+) m", "\\1–\\2 m") |>
    # "yellowish or (in New Guinea) bright red": the alternative after an
    # out-of-region aside is out of scope (Regions rule)
    str_remove_all(",? or \\((in New Guinea|elsewhere)\\) [^,;.]+") |>
    # other non-numeric asides are scored nowhere (see asides_of())
    str_remove_all(aside_re) |>
    # "Male flowers: ..." / "Leaves: petiole ..." / "Seed: aril red"
    str_replace_all("(?<=^|\\. )([A-Z][a-z]+( [a-z]+)?):\\s", "\\1; ") |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    str_replace_all("\\(\\s?[-–]\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    flora_norm()
}

# Non-numeric asides of a paragraph, for unmapped rows
asides_of <- function(x) {
  x <- str_replace_all(x, "\\((ob|sub)\\) ?(?=[a-z])", "")
  x <- str_remove_all(x, "\\s?\\(always\\?\\)|\\(\\d+ or\\)")
  a <- str_squish(str_extract_all(x, aside_re)[[1]])
  a[!str_detect(a, "^\\([a-z]{1,2}\\)$")]
}

# Organ of an aside: that of the last piece before it in its paragraph
aside_organ <- function(x, a) {
  before <- str_sub(x, 1, str_locate(x, fixed(a))[1, 1] - 1)
  cl <- last(split_clauses(prep(before)))
  if (is.null(cl) || !nrow(cl)) {
    return("habit")
  }
  unmapped_organ(
    coalesce(cl$organ, cl$piece_organ, cl$sent_organ, "habit"),
    cl$sent_organ
  )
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
cnt <- "(?:\\(\\d+–\\)\\s?)?(?:c\\.\\s?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"

grab <- \(x, keyword) flora_grab(x, keyword, rng)
# a length printed without "long" ("peduncle 1--1.5 cm")
grab_len <- function(x) {
  str_extract(
    x,
    paste0(
      rng,
      "\\s?",
      unit_re,
      "(?!\\s?(wide|broad|thick|diam|across|high|tall))"
    )
  )
}
grab_dims <- \(x) flora_grab_dims(x, rng)

hedged <- \(x) str_detect(x, flora_hedge_re)
hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsut|pilose|",
  "villous|sericeous|velutinous|woolly|puberul|setose|strigose|lanate|",
  "indumentum|scurfy|felty|velvety"
)
# chunks that only qualify the hairs of the clause before ("powdery",
# "dense, rusty brown", "easily rubbed off")
hair_adj_re <- paste0(
  "^((and|or|to|more-or-less|very|dense|densely|sparse|sparsely|appressed|",
  "persistent|subpersistent|powdery|mealy|scurfy|stellate|dendroid|sessile|",
  "stalked|woolly|shaggy|felty|velvety|rough|soft|stiff|coarse|fine|minute|",
  "short|long|conspicuous|inconspicuous|weak|mixed|scale-like|easily|rubbed|",
  "off|rusty|brown|brownish|grey|greyish|pale|whitish|white|yellowish|",
  "reddish|golden|red|dark|light|buff|fulvous)[ -]?)+$"
)
age_re <- paste0(
  "glabrescent|when young|young|initially|at first|becoming|soon|",
  "when mature|with age|later|older|shed"
)
# colour markings and tinges are not the ground colour (standing rule)
marking_re <- "tinge|tinged|suffused|flushed|patch|spot|blotch|stripe|wart|variegat|marks|dots"
# comparisons with another taxon or flower sex are not scored
compare_re <- "\\b(than in|as in|like (that|those) of|similar to|differs|unlike)\\b"

# ---- organs ---------------------------------------------------------------------

# Sentence organs (the description order of the FPM guide)
sent_organs <- tribble(
  ~organ            , ~re                                                                                                                                                     ,
  "habit"           , "^((small|medium|medium-sized|big|large|slender|usually a|or|to|and) )*(trees?|treelets?|shrubs?)\\b|^(dioecious|monoecious)\\b|^(stem|stilt roots)\\b" ,
  # "Bark of twig not flaky" (H. xanthina subsp. macrophylla) is twig bark
  "twigs"           , "^(young |older )?twigs?|^bark of (the )?twigs?"                                                                                                        ,
  "bark"            , "^bark"                                                                                                                                                 ,
  "leaf bud"        , "^(terminal )?leaf buds?"                                                                                                                               ,
  "leaves"          , "^leaves|^leaf\\b(?! buds?)"                                                                                                                            ,
  "inflorescences"  , "^(male |female )?inflorescences?"                                                                                                                      ,
  "infructescences" , "^infructescences?"                                                                                                                                     ,
  "male flowers"    , "^male (flowers?|buds?)\\b"                                                                                                                             ,
  "female flowers"  , "^female (flowers?|buds?)\\b"                                                                                                                           ,
  "flowers"         , "^flowers?\\b"                                                                                                                                          ,
  "fruits"          , "^fruits?\\b"                                                                                                                                           ,
  "seeds"           , "^seeds?\\b"
)
# Piece and chunk labels inside a sentence
part_organs <- tribble(
  ~organ                  , ~re                                                                                                                                                          ,
  "bole"                  , "^bole\\b"                                                                                                                                                   ,
  "buttresses"            , "^((often|sometimes|occasionally|occasional|mostly) )?((with|without|with or without) )?((a few|few) )?((small|short|low|weak|thick|plank|steep) )*buttress" ,
  "stilt roots"           , "^((often|sometimes|occasionally|mostly) )?((with|without|with or without) )?((a few|few) )?((small|short|low|weak) )*stilt[ -]roots"                        ,
  "crown"                 , "^crown\\b"                                                                                                                                                  ,
  "sapwood"               , "^sapwood"                                                                                                                                                   ,
  "heartwood"             , "^heartwood"                                                                                                                                                 ,
  "inner bark"            , "^inner bark"                                                                                                                                                ,
  "sap"                   , "^sap\\b"                                                                                                                                                    ,
  "bark"                  , "^(outer )?bark"                                                                                                                                             ,
  "lenticels"             , "^lenticels?\\b"                                                                                                                                             ,
  "petiole"               , "^petioles?\\b"                                                                                                                                              ,
  "lamina"                , "^(lamina|blades?)\\b"                                                                                                                                       ,
  "upper surface"         , "^upper (leaf )?surface\\b"                                                                                                                                  ,
  "lower surface"         , "^lower (leaf )?surface\\b"                                                                                                                                  ,
  "base"                  , "^bases?\\b"                                                                                                                                                 ,
  "margin"                , "^margins?\\b"                                                                                                                                               ,
  "apex"                  , "^(apex|apices)\\b"                                                                                                                                          ,
  "midrib"                , "^midribs?\\b"                                                                                                                                               ,
  "lateral veins"         , "^lateral (leaf )?veins?\\b"                                                                                                                                 ,
  "interarching veins"    , "^interarching veins\\b"                                                                                                                                     ,
  "intercostal veins"     , "^(intercostal|secondary|tertiary) (venation|veins)|^venation\\b|^reticulation\\b|^veins\\b"                                                                 ,
  "dots"                  , "^dots\\b"                                                                                                                                                   ,
  "leaf bud"              , "^(terminal )?leaf buds?\\b"                                                                                                                                 ,
  # "Inflorescences ...; males 4--18 x 3--7 cm, ...; females 2--6 cm long"
  "male inflorescences"   , "^(in )?male inflorescences?\\b|^in male\\b|^males\\b"                                                                                                       ,
  "female inflorescences" , "^(in )?female inflorescences?\\b|^in female\\b|^females\\b"                                                                                                 ,
  "peduncle"              , "^peduncles?\\b"                                                                                                                                             ,
  "short shoot"           , "^short shoots?\\b"                                                                                                                                          ,
  "basal cataphylls"      , "^basal cataphylls?\\b"                                                                                                                                      ,
  "bracts"                , "^bracts?\\b"                                                                                                                                                ,
  "bracteole"             , "^bracteoles?\\b"                                                                                                                                            ,
  "pedicel"               , "^pedicels?\\b"                                                                                                                                              ,
  "bud"                   , "^(male |female )?buds?\\b"                                                                                                                                  ,
  "perianth"              , "^perianths?\\b"                                                                                                                                             ,
  "lobes"                 , "^lobes\\b"                                                                                                                                                  ,
  "tube"                  , "^tube\\b"                                                                                                                                                   ,
  "androecium"            , "^androecium\\b"                                                                                                                                             ,
  "staminal disc"         , "^staminal disc\\b"                                                                                                                                          ,
  "synandrium"            , "^synandrium\\b"                                                                                                                                             ,
  "androphore"            , "^androphore\\b"                                                                                                                                             ,
  "anther locules"        , "^(anther )?locules\\b"                                                                                                                                      ,
  "anthers"               , "^anthers?\\b"                                                                                                                                               ,
  "staminal column"       , "^staminal column\\b"                                                                                                                                        ,
  "column"                , "^(central )?column\\b"                                                                                                                                      ,
  "connective"            , "^connectives?\\b"                                                                                                                                           ,
  "disc"                  , "^disc\\b"                                                                                                                                                   ,
  "ovary"                 , "^ovar(y|ies)\\b"                                                                                                                                            ,
  "style"                 , "^styles?\\b"                                                                                                                                                ,
  "stigma"                , "^stigmas?\\b"                                                                                                                                               ,
  "ovule"                 , "^ovules?\\b"                                                                                                                                                ,
  "pericarp"              , "^(dry )?pericarps?\\b"                                                                                                                                      ,
  "aril"                  , "^arils?\\b"                                                                                                                                                 ,
  "stalk"                 , "^stalks?\\b"                                                                                                                                                ,
  "testa"                 , "^testa\\b"                                                                                                                                                  ,
  "endosperm"             , "^endosperm\\b"                                                                                                                                              ,
  "embryo"                , "^embryo\\b"                                                                                                                                                 ,
  "cotyledons"            , "^cotyledons?\\b"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- match_organ(s, sent_organs)
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- match_organ(pieces[pi], part_organs)
      # TFSS leaf sentence: an unlabelled piece after the first is the blade
      # ("Leaves membranous, ...; elliptic to oblanceolate, 15--35 x 5--10
      # cm, base ...")
      if (is.na(p_org) && s_org %in% "leaves" && pi > 1) {
        p_org <- "lamina"
      }
      if (is.na(p_org)) {
        p_org <- s_org
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      cur_text <- chunks[1]
      # chunks since the last organ label: "hairs rusty brown, powdery,
      # 0.1--0.3 mm long" gives the hair length, not the organ's
      ctx <- ""
      in_hairs <- FALSE
      chunk_rows <- vector("list", length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- match_organ(chunks[ci], part_organs)
        named <- !is.na(c_org) || ci == 1
        if (!is.na(c_org)) {
          cur <- c_org
          cur_text <- chunks[ci]
          ctx <- ""
          in_hairs <- FALSE
        }
        ctx_before <- ctx
        hairs_before <- in_hairs
        ctx <- paste(ctx, chunks[ci])
        lc <- str_to_lower(chunks[ci])
        # a hair clause ("hairs rusty brown", "with dense hairs") runs on
        # through chunks of hair adjectives ("powdery") until another
        # character starts
        if (
          str_detect(lc, "^(with )?([a-z-]+ ){0,4}hairs\\b|^indumentum\\b") &&
            !str_detect(lc, "\\d")
        ) {
          in_hairs <- TRUE
        } else if (!str_detect(lc, hair_adj_re)) {
          in_hairs <- FALSE
        }
        chunk_rows[[ci]] <- tibble(
          ctx = ctx_before,
          hair_ctx = hairs_before,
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

# Organ named in an unmapped note ("leaf blade", "male flower bud")
unmapped_organ <- function(organ, sent_organ) {
  sex <- str_extract(coalesce(sent_organ, ""), "^(male|female)")
  case_when(
    organ %in%
      c("lamina", "base", "margin", "apex", "upper surface", "lower surface") &
      sent_organ %in% "leaves" ~ paste(
      "leaf",
      str_replace(organ, "lamina", "blade")
    ),
    organ %in% c("male flowers", "female flowers") ~ str_remove(organ, "s$"),
    !is.na(sex) & organ %notin% c("male flowers", "female flowers") ~ paste(
      sex,
      "flower",
      organ
    ),
    TRUE ~ coalesce(organ, sent_organ, "habit")
  )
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
# "margin not revolute", "crowded towards the apex or not": negations are not
# scored, except where the trait has a level for them
negated_ok <- c("flower_scent_production", "root_system_type")
cat_rows <- function(trait, x, em = NA_character_) {
  if (trait %notin% negated_ok && str_detect(x, "\\b(not|never|non)\\b")) {
    return(NULL)
  }
  flora_cat_rows(trait, x, dict, em)
}
# length, width and diameter of one organ ("bud ..., 1.5--1.6 mm long,
# 1.3--1.4 mm wide"; "Male buds 1--1.5 mm diameter")
size_rows <- function(
  len_trait,
  wid_trait,
  x,
  em = NA_character_,
  notes = NA_character_
) {
  out <- list()
  if (!is.null(grab_dims(x))) {
    return(dim_rows(c(len_trait, wid_trait), x, em = em))
  }
  l <- grab(x, "long")
  if (!is.na(l) && !is.na(len_trait)) {
    out[[1]] <- num_rows(len_trait, l, em = em, notes = notes, cq_text = x)
  }
  w <- grab(x, "(wide|broad)")
  if (!is.na(w) && !is.na(wid_trait)) {
    out[[2]] <- num_rows(wid_trait, w, em = em, notes = notes, cq_text = x)
  }
  d <- grab(x, "(in )?diam(eter|\\.)?")
  if (!is.na(d) && !is.na(wid_trait)) {
    dn <- paste(
      c(notes[!is.na(notes)], "Diameter scored as width (skill step 4)."),
      collapse = " "
    )
    out[[3]] <- num_rows(
      wid_trait,
      str_remove(d, "\\s?(in )?diam.*"),
      em = em,
      notes = dn,
      cq_text = x
    )
  }
  bind_rows(out)
}

# ---- scorers --------------------------------------------------------------------

score_chunk <- function(cl) {
  organ <- cl$organ
  x <- cl$text
  lx <- str_to_lower(x)
  so <- coalesce(cl$sent_organ, "")
  if (hedged(lx) || is.na(organ) || str_detect(lx, compare_re)) {
    return(NULL)
  }
  # hair lengths ("with minute hairs c. 0.1 mm long") are not organ sizes
  hairs_chunk <- str_detect(lx, hair_re)
  piece_l <- str_to_lower(cl$piece_text)
  side_before <- str_detect(
    str_sub(
      piece_l,
      1,
      coalesce(str_locate(piece_l, fixed(lx))[1, 1], 1L) - 1L
    ),
    "\\b(inside|outside)\\b"
  )
  sex <- str_extract(so, "^(male|female)")
  em_flower <- if (!is.na(sex)) paste(sex, "flower") else NA_character_
  acc <- flora_collector()
  add <- acc$add
  switch(
    organ,
    habit = if (so == "habit") {
      words <- str_remove_all(
        lx,
        paste0("(up )?to ", num, "\\s?m( tall| high)?")
      )
      # a commonness word qualifies only the word it governs (standing rule):
      # "rarely monoecious or paroecious trees" (Myristica) and "trees
      # occasionally with stilt roots" (family) do not make trees rare
      gf_words <- words |>
        str_remove_all(paste0(
          "\\b((",
          paste(flora_qual_words, collapse = "|"),
          ") )?",
          "(dioecious|monoecious|paroecious)( or)?\\b"
        )) |>
        str_remove(paste0(
          "\\s(",
          paste(flora_qual_words, collapse = "|"),
          ") with\\b.*$"
        ))
      add(cat_rows("plant_growth_form", gf_words))
      add(cat_rows("sex_type", lx))
      h <- str_extract(x, paste0(rng, "\\s?m\\b(?!\\s?(diam|wide|high))"))
      if (!is.na(h) && !hairs_chunk) {
        add(num_rows("plant_height", h, cq_text = x))
      }
      add(cat_rows("root_system_type", lx))
      add(cat_rows("stem_base_form", lx))
    },
    bole = ,
    buttresses = ,
    `stilt roots` = if (so == "habit") {
      d <- grab(x, "diam(eter|\\.)?")
      if (!is.na(d)) {
        dr <- num_rows(
          "plant_diameter_breast_height",
          str_remove(d, "\\s?diam.*"),
          notes = "Bole diameter scored as diameter at breast height.",
          cq_text = x
        )
        add(dr)
      }
      # "buttresses absent", "buttresses small or absent": stem_base_form has
      # no absent level
      if (!str_detect(lx, "\\babsent\\b")) {
        add(cat_rows("stem_base_form", lx))
      }
      add(cat_rows("root_system_type", lx))
    },
    crown = if (so == "habit") add(cat_rows("plant_canopy_form", lx)),
    bark = if (
      so == "bark" &&
        !str_detect(lx, paste0(marking_re, "|inner|inside|cut|sap")) &&
        !str_detect(lx, age_re)
    ) {
      add(cat_rows("bark_colour", lx))
      add(cat_rows("bark_texture", lx))
    },
    twigs = if (
      so == "twigs" && !str_detect(str_to_lower(cl$piece_text), age_re)
    ) {
      if (
        str_detect(
          lx,
          paste0(
            "^(twigs? )?(densely |sparsely |thinly )?(with .*)?(",
            hair_re,
            ")|^(twigs? )?glabrous$"
          )
        )
      ) {
        add(cat_rows("stem_hairs", str_remove(lx, "\\d.*")))
      }
    },
    leaves = if (so == "leaves") {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      } else if (!str_detect(lx, "\\d")) {
        add(cat_rows("leaf_compoundness", lx))
        add(cat_rows("leaf_margin", lx))
        add(cat_rows("leaf_phyllotaxis", lx))
        add(cat_rows("leaf_arrangement", lx))
        # "Leaves elliptic-oblong to oblong-lanceolate, 16--33 x 6--12 cm"
        # (key annotations give the blade in the leaf piece)
        if (!str_detect(lx, "dry|drying|widest|broadest|curved")) {
          add(cat_rows("leaf_shape", str_remove(lx, "^leaves ")))
        }
      } else if (!is.na(grab(x, "long"))) {
        # "Leaves up to 65 cm long" (Knema genus)
        add(num_rows("leaf_length", grab(x, "long"), cq_text = x))
      }
    },
    lamina = if (so == "leaves" && !str_detect(lx, "dry|drying")) {
      if (!is.null(grab_dims(x))) {
        add(dim_rows(c("leaf_length", "leaf_width"), x))
      } else if (!is.na(grab(x, "long")) && !hairs_chunk) {
        # "blades up to 45 cm long" (Horsfieldia genus)
        add(num_rows("leaf_length", grab(x, "long"), cq_text = x))
      } else if (!str_detect(lx, "\\d|broadest|widest|curved")) {
        add(cat_rows("leaf_shape", str_remove(lx, "^lamina ")))
      }
    },
    base = if (so == "leaves") add(cat_rows("leaf_base_shape", lx)),
    margin = if (so == "leaves" && !str_detect(lx, "dry|drying|or not")) {
      add(cat_rows("leaf_margin", lx))
      add(cat_rows("leaf_margin_posture", lx))
    },
    apex = if (so == "leaves") add(cat_rows("leaf_apex_shape", lx)),
    `lateral veins` = if (so == "leaves") {
      # "at an angle of (35--)40--50(--55)° with the midrib"; not "more than
      # 45°" (a bound)
      a <- str_match(x, paste0("angle of (", rng, ")\\s?[°º]"))[, 2]
      if (!is.na(a)) {
        add(count_rows(
          "leaf_secondary_vein_angle",
          x,
          a,
          notes = "Angle of the lateral veins to the midrib (skill step 4, Soepadmo_2000 question 10).",
          unit = "deg"
        ))
      }
    },
    petiole = if (!hairs_chunk) {
      l <- grab_len(x)
      if (!is.na(l)) {
        add(num_rows("petiole_length", l, cq_text = x))
      }
      w <- grab(x, "(wide|broad)")
      if (!is.na(w)) {
        add(num_rows("petiole_width", w, cq_text = x))
      }
      # "petiole 0.6--1.5 cm long, 0.1--0.3 cm thick" (TFSS): a terete
      # petiole's thickness is its width (Coode_2018, Kochummen_1995)
      th <- grab(x, "thick")
      if (is.na(w) && !is.na(th)) {
        add(num_rows(
          "petiole_width",
          str_remove(th, "\\s?thick$"),
          notes = "Petiole thickness scored as petiole_width.",
          cq_text = x
        ))
      }
    },
    `leaf bud` = if (!hairs_chunk) {
      add(size_rows(
        "bud_length",
        "bud_width",
        x,
        em = "leaf bud",
        notes = "Leaf bud size scored as bud size (skill step 4, Ashton_2004 questions 1--5)."
      ))
    },
    inflorescences = ,
    `male inflorescences` = ,
    `female inflorescences` = if (so == "inflorescences") {
      em <- case_when(
        organ == "male inflorescences" |
          str_detect(lx, "^(in )?male\\b|\\bin males$") ~ "male inflorescence",
        organ == "female inflorescences" |
          str_detect(lx, "^(in )?female\\b|\\bin females$") ~
          "female inflorescence",
        TRUE ~ NA_character_
      )
      # "flowers solitary or in clusters", "flowers in subumbels" place the
      # flowers on the inflorescence; they are not its type
      if (
        !str_detect(lx, "-like|like a|flowers|subumbel|supra-axillary") &&
          !str_detect(str_to_lower(cl$ctx), "flowers")
      ) {
        add(cat_rows("inflorescence_type", lx, em = em))
      }
      l <- grab(x, "long")
      # "sessile or peduncle 1--5 mm long", "lateral branches to 5 mm long"
      if (!hairs_chunk && !str_detect(lx, "pedunc|branch|stalk")) {
        if (!is.null(grab_dims(x))) {
          # "males 4--18 x 3--7(--10) cm": the first dimension is the length
          add(dim_rows(c("inflorescence_length", NA), x, em = em))
        } else if (!is.na(l)) {
          add(num_rows("inflorescence_length", l, em = em, cq_text = x))
        }
      }
    },
    # flower pedicels (skill step 4, Turner_2014 question 6); fruiting
    # pedicels and fruit stalks are not scored
    pedicel = if (
      so %in% c("male flowers", "female flowers", "flowers") && !hairs_chunk
    ) {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("pedicel_length", l, em = em_flower, cq_text = x))
      }
    },
    bracteole = if (!hairs_chunk) {
      l <- grab(x, "long")
      if (!is.na(l)) {
        add(num_rows("flower_bract_length", l, em = "bracteole", cq_text = x))
      }
    },
    flowers = if (so == "flowers") {
      add(cat_rows("flower_structural_sex_type", lx))
      add(cat_rows("flower_scent_production", lx))
      m <- str_match(lx, paste0("(", cnt, ")-merous"))[, 2]
      if (!is.na(m)) {
        add(count_rows("flower_perianth_merism", x, m))
      }
      # dried colours are never scored; a colour after an inside or outside
      # chunk may be that surface's or the hairs' ("glabrous inside,
      # rusty-brown or cream-coloured", Myristica)
      if (
        !hairs_chunk &&
          !side_before &&
          !str_detect(
            lx,
            paste0(marking_re, "|inside|outside|\\d|dirty|dry|drying")
          )
      ) {
        add(cat_rows("flower_colour", str_remove(lx, "^flowers? ")))
      }
    },
    `male flowers` = ,
    `female flowers` = if (
      so %in%
        c("male flowers", "female flowers") &&
        str_detect(lx, "^(male|female) (flower )?buds?\\b")
    ) {
      add(size_rows(
        "bud_length",
        "bud_width",
        x,
        em = paste(sex, "flower bud"),
        notes = "Flower bud size scored as bud size (skill step 4, Ashton_2004 questions 1--5)."
      ))
    },
    bud = if (!is.na(sex) && !hairs_chunk) {
      add(size_rows(
        "bud_length",
        "bud_width",
        x,
        em = paste(sex, "flower bud"),
        notes = "Flower bud size scored as bud size (skill step 4, Ashton_2004 questions 1--5)."
      ))
    },
    perianth = if (
      so %in% c("flowers", "male flowers", "female flowers", "inflorescences")
    ) {
      if (str_detect(lx, "uniseriate")) {
        add(row(
          "flower_perianth_whorls_count",
          1,
          vt = "mean",
          unit = "{count}",
          raw = x,
          em = em_flower,
          notes = "'uniseriate' scored as one perianth whorl."
        ))
      }
      add(cat_rows("flower_shape", lx, em = em_flower))
      # "perianth 3-lobed", "perianth 2- or 3-lobed"
      m <- str_match(
        str_replace_all(lx, "(\\d)- or (\\d)-lobed", "\\1–\\2-lobed"),
        paste0("(", cnt, ")-lobed")
      )[, 2]
      if (!is.na(m)) {
        # "4-lobed in male, 3-lobed in female"
        in_sex <- str_match(lx, "\\bin (male|female)\\b")[, 2]
        em_l <- if (!is.na(in_sex)) paste(in_sex, "flower") else em_flower
        add(count_rows(
          "flower_perianth_merism",
          x,
          m,
          em = em_l,
          notes = "Number of perianth lobes scored as perianth merism."
        ))
      }
      # "inside glabrous, greenish creamy": a colour after an inside or outside
      # chunk may be that surface's, so it stays unmapped (ownership unclear)
      if (
        !hairs_chunk &&
          !side_before &&
          !str_detect(lx, paste0(marking_re, "|inside|outside|\\d|lobes"))
      ) {
        add(cat_rows(
          "flower_colour",
          str_remove(lx, "^perianth "),
          em = em_flower
        ))
      }
    },
    lobes = if (!is.na(sex) || so == "flowers") {
      # "lobes 3--5", not "lobes 1--1.5 mm thick"
      m <- str_match(
        lx,
        paste0("^lobes (", cnt, ")(?![\\d.–(]|\\s?\\(|\\s?(mm|cm)|-)")
      )[, 2]
      if (!is.na(m)) {
        add(count_rows(
          "flower_perianth_merism",
          x,
          m,
          em = em_flower,
          notes = "Number of perianth lobes scored as perianth merism."
        ))
      }
    },
    anthers = if (!hairs_chunk) {
      m <- str_match(
        lx,
        paste0("^anthers? (", cnt, ")(?![\\d.–(]|\\s?\\(|\\s?(mm|cm)|-)")
      )[, 2]
      if (
        !is.na(m) &&
          so != "female flowers" &&
          !str_detect(lx, "\\d or \\(|to about")
      ) {
        add(count_rows(
          "flower_fertile_stamens_count",
          x,
          m,
          em = if (is.na(em_flower)) "male flower" else em_flower,
          notes = "Number of (fused) anthers scored as fertile stamen count (question 3)."
        ))
      }
      add(cat_rows("flower_anther_orientation", lx))
      add(cat_rows("flower_anther_dehiscence", lx))
    },
    synandrium = ,
    androecium = ,
    `staminal disc` = if (!hairs_chunk) {
      # "synandrium ... with 2--6 completely fused ... anthers"
      m <- str_match(
        lx,
        paste0(
          "\\bwith (?:at the margin )?(",
          cnt,
          ")(?!\\s?(mm|cm)|-)[a-z ,()-]* anthers\\b"
        )
      )[, 2]
      if (
        !is.na(m) &&
          so != "female flowers" &&
          !str_detect(lx, "\\d or \\(|to about")
      ) {
        add(count_rows(
          "flower_fertile_stamens_count",
          x,
          m,
          em = if (is.na(em_flower)) "male flower" else em_flower,
          notes = "Number of (fused) anthers scored as fertile stamen count (question 3)."
        ))
      }
      add(cat_rows("flower_anther_orientation", lx))
      add(cat_rows("flower_anther_dehiscence", lx))
    },
    ovary = {
      if (str_detect(lx, "monocarpellate")) {
        add(row(
          "flower_structural_carpels_count",
          1,
          vt = "mean",
          unit = "{count}",
          raw = x,
          notes = "'monocarpellate' scored as one carpel."
        ))
      }
      add(cat_rows("flower_ovary_position", lx))
    },
    style = {
      add(cat_rows("flower_style_differentiation", lx))
      l <- grab(x, "long")
      # "style and stigma 2--2.5 mm long" measures both
      if (!is.na(l) && !str_detect(str_to_lower(cl$organ_text), "stigma")) {
        add(num_rows("flower_style_length", l, cq_text = x))
      }
    },
    fruits = if (so == "fruits") {
      core <- str_squish(str_remove(lx, "^fruits?\\b"))
      piece <- str_to_lower(cl$piece_text)
      add(cat_rows("fruit_dehiscence", lx))
      if (!hairs_chunk && !str_detect(lx, "infructescence|together|panicle")) {
        add(size_rows("fruit_length", "fruit_width", x))
      }
      # "glabrous", "red or brownish tomentose"; not "tomentose or early
      # glabrescent" (glabrescence is a change with age)
      if (
        str_detect(lx, paste0("glabrous|", hair_re)) &&
          !str_detect(piece, age_re) &&
          !str_detect(lx, "\\bin grooves|at the base|near the|persistent")
      ) {
        add(cat_rows("fruit_surface_hairs", str_remove(lx, "\\d.*")))
      }
      # ground colour of the ripe fruit: "yellow-orange drying dark brown" ->
      # yellow orange
      col <- str_remove(core, "\\s?(drying|when dry|on drying)\\b.*$")
      # "yellowish green, ripening yellowish red" -> the ripe colour only
      ripe_only <- str_detect(piece, "ripening")
      if (
        !hairs_chunk &&
          (!ripe_only || str_detect(col, "ripening")) &&
          !str_detect(
            col,
            paste0(
              marking_re,
              "|young|immature|unripe|inside|\\d|granul|lenticel|\\bwith\\b"
            )
          )
      ) {
        add(cat_rows("fruit_colour", col))
      }
    },
    pericarp = if (so == "fruits") {
      # "leathery or somewhat fleshy", "fleshy-leathery" are intermediate
      if (!str_detect(lx, "leathery|somewhat|woody|\\bor\\b")) {
        add(cat_rows("fruit_fleshiness", lx))
      }
      t <- grab(x, "thick")
      if (!is.na(t)) {
        add(num_rows(
          "fruit_wall_thickness",
          str_remove(t, "\\s?thick$"),
          notes = if (str_detect(lx, "^dry ")) {
            "Pericarp thickness scored as fruit_wall_thickness; measured on the dry pericarp (herbarium specimens)."
          } else {
            "Pericarp thickness scored as fruit_wall_thickness."
          },
          cq_text = x
        ))
      }
    },
    aril = if (so %in% c("fruits", "seeds") && cl$named) {
      add(row(
        "dispersal_appendage",
        "aril",
        raw = x,
        notes = "Aril stated in the description; scored as an aril dispersal appendage."
      ))
    },
    seeds = if (so == "seeds") {
      if (str_detect(lx, "^seeds? one\\b")) {
        add(row("seed_count", 1, vt = "mean", unit = "{count}", raw = x))
      }
      if (!str_detect(lx, "\\d")) {
        add(cat_rows("seed_shape", str_remove(lx, "^seeds? ")))
      }
      if (!hairs_chunk) add(size_rows("seed_length", "seed_width", x))
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = x)
}

# Leaf indumentum is stated per surface ("upper surface ..., glabrous, lower
# surface early glabrescent"): hairy when a surface is hairy, glabrous when
# both are; nothing when a surface is glabrescent or only young leaves are
# described. Chunks of the lamina and surface pieces are read in order.
leaf_hairs <- function(cl_leaf) {
  ch <- cl_leaf |>
    filter(
      organ %in% c("lamina", "upper surface", "lower surface", "apex", "base")
    )
  if (!nrow(ch)) {
    return(NULL)
  }
  surf <- rep(NA_character_, nrow(ch))
  cur <- NA_character_
  for (i in seq_len(nrow(ch))) {
    lx <- str_to_lower(ch$text[i])
    if (str_detect(lx, "^upper surface|\\babove\\b")) {
      cur <- "upper"
    }
    if (str_detect(lx, "^lower surface|\\bbeneath\\b|\\bbelow\\b")) {
      cur <- "lower"
    }
    if (str_detect(lx, "both surfaces")) {
      cur <- "both"
    }
    surf[i] <- cur
  }
  lx <- str_to_lower(ch$text)
  h <- str_detect(lx, paste0("glabr|", hair_re)) & !is.na(surf)
  if (!any(h)) {
    return(NULL)
  }
  hx <- lx[h]
  hs <- surf[h]
  # hair scars, hair bases and glabrescence are not a state of the adult surface
  if (
    any(str_detect(
      hx,
      paste0(age_re, "|scar|bases|except|\\bor\\b|sometimes|hedged")
    )) ||
      any(str_detect(hx, flora_qual_re)) ||
      any(hedged(hx))
  ) {
    return(NULL)
  }
  hairy <- str_detect(hx, hair_re) &
    !str_detect(hx, "^(upper surface |lower surface )?glabrous\\b")
  raw <- paste(ch$text[h], collapse = ", ")
  if (any(hairy)) {
    return(list(
      row = row("leaf_hairs_adult_leaves", "hairy", raw = raw),
      ids = ch$id[h]
    ))
  }
  if (any(hs == "both") || all(c("upper", "lower") %in% hs)) {
    return(list(
      row = row("leaf_hairs_adult_leaves", "glabrous", raw = raw),
      ids = ch$id[h]
    ))
  }
  NULL
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?", unit_re)) ~ "size",
    str_detect(lx, "gland|\\bdots\\b") ~ "glands",
    str_detect(lx, paste0("glabr|", hair_re)) ~ "indumentum",
    str_detect(
      lx,
      "coriaceous|chartaceous|membran|woody|leathery|fleshy|carnose|brittle"
    ) ~ "texture",
    str_detect(
      lx,
      "vein|venation|reticulat|papill|prominul|prominent|raised|sunken"
    ) ~ "venation",
    str_detect(lx, "caducous|persistent") ~ "persistence",
    str_detect(lx, "\\d") ~ "count",
    str_detect(
      lx,
      "\\b(white|yellow|green|brown|red|black|grey|purple|orange|pink|cream|olivaceous|rusty)"
    ) ~ "colour",
    str_detect(
      lx,
      "ellipsoid|globose|ovoid|oblong|obovoid|elliptic|lanceolate|shaped|triangular"
    ) ~ "shape",
    TRUE ~ "description"
  )
}

rare_q <- c(
  "sometimes",
  "rarely",
  "occasionally",
  "very rarely",
  "more rarely",
  "exceptionally",
  "less frequently"
)

parse_description <- function(p) {
  asides <- asides_of(p$text)
  text <- prep(p$text)
  cl <- split_clauses(text)
  if (!nrow(cl)) {
    return(NULL)
  }
  cl$id <- seq_len(nrow(cl))
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    r <- score_chunk(as.list(cl[i, ]))
    # A chunk that inherits its organ gives a number only when the number
    # comes first ("5--25 cm long")
    if (
      !is.null(r) &&
        !cl$named[i] &&
        !str_detect(str_to_lower(cl$text[i]), "^((up )?to |c\\. ?|at )?[\\d(]")
    ) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    # ... nor right after a hair clause ("hairs rusty brown, powdery,
    # 0.1--0.3 mm long" is the hair length)
    if (!is.null(r) && !cl$named[i] && cl$hair_ctx[i]) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    r
  })
  # leaf indumentum per surface, once per leaves sentence
  cl$hair_done <- FALSE
  for (s in unique(cl$sentence[cl$sent_organ %in% "leaves"])) {
    h <- leaf_hairs(cl |> filter(sentence == s))
    if (!is.null(h)) {
      i <- min(h$ids)
      cl$rows[[i]] <- bind_rows(cl$rows[[i]], h$row)
      cl$hair_done[cl$id %in% h$ids] <- TRUE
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
  # a commonness word earlier in the piece bars the later chunks'
  # higher-rank rows from copy-down ("Bark generally greyish, smooth";
  # Kochummen_2000), but not the chunks before it ("Leaves simple, entire,
  # alternate, usually distichous": alternate is universal)
  cl <- cl |>
    group_by(sentence, piece) |>
    mutate(piece_qualified = cumany(str_detect(text, flora_qual_re))) |>
    ungroup()
  scored <- map_lgl(cl$rows, \(r) !is.null(r) && nrow(r) > 0)
  # an organ label alone ("Leaves", "Male flowers") is not a clause
  label_only <- str_detect(
    str_to_lower(cl$text),
    "^((male|female) )?(leaves|flowers?|seeds?|inflorescences)$"
  )
  mapped <- cl |>
    filter(scored) |>
    select(
      id,
      sentence,
      piece,
      pdf_page,
      printed_page,
      piece_qualified,
      rows
    ) |>
    unnest(rows)
  if (!nrow(mapped)) {
    mapped <- mapped |>
      mutate(
        trait = character(),
        entity_measured = character(),
        cq = character(),
        value_type = character()
      )
  }
  mapped <- mapped |>
    # "base rounded, rarely ovate": the unqualified alternative is `usually`
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      cq = if_else(
        value_type == "mode" & is.na(cq) & any(cq %in% rare_q),
        "usually",
        cq
      )
    ) |>
    ungroup() |>
    select(-sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !hair_done, !label_only) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      notes = flora_unmapped_note(
        unmapped_organ(organ, sent_organ),
        character_of(text),
        case_when(
          hedged(text) ~ "hedged",
          str_detect(str_to_lower(text), compare_re) ~ "comparison",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  aside_rows <- tibble(
    trait = NA_character_,
    trait_value_raw = asides,
    notes = flora_unmapped_note(
      map_chr(trait_value_raw, \(a) aside_organ(p$text, a)),
      "description",
      case_when(
        str_detect(
          trait_value_raw,
          "elsewhere|New Guinea|Brazil"
        ) ~ "outside the flora region",
        str_detect(trait_value_raw, "^\\([A-Z][a-z]+\\)$") ~ "names a genus",
        TRUE ~ NA_character_
      )
    ),
    pdf_page = p$pdf_page,
    printed_page = p$printed_page
  )
  bind_rows(mapped |> select(-id), unmapped, aside_rows) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions ------------------------------------------------------------------

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
})

# Horsfieldia sterilis fruits "2.2--1.8 cm long" (printed 392): a range
# printed high to low, intended reading unknown (question 8); kept unmapped
typo <- own$block %in%
  "Horsfieldia sterilis" &
  own$trait %in% "fruit_length" &
  str_detect(coalesce(own$trait_value_raw, ""), "2\\.2.1\\.8 cm")
if (any(typo)) {
  own <- bind_rows(
    own[!typo, ],
    own[typo, ][1, ] |>
      mutate(
        trait = NA_character_,
        trait_value = NA_character_,
        trait_value_clean = NA_character_,
        value_type = NA_character_,
        unit = NA_character_,
        cq = NA_character_,
        notes = flora_unmapped_note(
          "fruits",
          "size",
          "source typo: range printed high to low (DeWilde_2000 question 8)"
        )
      )
  )
}

# ---- later sections ----------------------------------------------------------------

# A taxon annotated in a key has one unlabelled paragraph after its
# description: distribution sentences, then ecology ones (labelled
# Distribution in segment_source.R). Ecology starts at the first sentence on
# habitat, altitude or phenology; "Vernacular name: ..." is its own section.
eco_start <- paste0(
  "^(In |Mainly |Often |Common |Locally |Flowering|Fruiting|Found |",
  "Along |On |Up to )"
)
later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature"),
    rank %in% c("family", "genus", "species", "subspecies", "variety", "forma")
  ) |>
  mutate(
    annotated = section == "Distribution" &
      rank %in% c("subspecies", "variety", "forma") &
      block %notin% (paras |> filter(section == "Ecology") |> pull(block)),
    sentence = map(text, \(t) flora_split_sentences(t))
  ) |>
  select(block, rank, section, annotated, pdf_page, printed_page, sentence) |>
  unnest(sentence) |>
  mutate(sentence = str_squish(sentence)) |>
  filter(sentence != "") |>
  group_by(block, section) |>
  mutate(
    section = case_when(
      annotated & str_detect(sentence, "^Vernacular names?:") ~
        "Vernacular name",
      annotated & cumany(str_detect(sentence, eco_start)) ~ "Ecology",
      TRUE ~ section
    )
  ) |>
  ungroup() |>
  select(-annotated)

month_re <- paste(month.name, collapse = "|")
pheno_part <- function(s, what) {
  re <- if (what == "flower") {
    "(?i)\\bflower(ing|s|ed)?( and fruiting)?\\b(?:(?!fruit)[^;.])*"
  } else {
    "(?i)\\bfruit(ing|s|ed)?\\b[^;.]*"
  }
  str_extract(s, re)
}
pheno <- later |>
  filter(
    section == "Ecology",
    rank %in% c("species", "subspecies", "variety", "forma")
  ) |>
  mutate(
    sentence = flora_norm(sentence),
    # "Flowering throughout the year, but most collections in
    # June--September" (H. polyspherula var. polyspherula): the months after
    # "but most" are the main season
    flower = map_chr(sentence, pheno_part, "flower"),
    fruit = map_chr(sentence, pheno_part, "fruit")
  ) |>
  pivot_longer(c(flower, fruit), names_to = "what", values_to = "part") |>
  filter(
    !is.na(part),
    str_detect(part, paste0(month_re, "|throughout the year|year round")),
    !str_detect(part, "\\b(almost|probably|possibly)\\b")
  ) |>
  # "Flowering throughout the year, but most collections in June--September"
  mutate(
    part = map(part, \(p) {
      if (str_detect(p, ", but most collections in ")) {
        str_split_1(p, ", but most collections in ") |>
          (\(s) c(s[1], paste("mainly in", s[2])))()
      } else {
        p
      }
    })
  ) |>
  unnest(part) |>
  mutate(
    # "mainly in June--August"; "Flowering in Borneo in July--October"
    cq = str_match(part, "\\b(mainly)\\b")[, 2],
    value = map_chr(part, flora_calendar)
  )
pheno_rows <- bind_rows(
  pheno |>
    transmute(
      block,
      rank,
      trait = if_else(what == "flower", "flowering_time", "fruiting_time"),
      part,
      cq,
      value,
      pdf_page,
      printed_page,
      sentence
    ),
  # "Flowering and fruiting throughout the year" names both
  pheno |>
    filter(what == "flower", str_detect(part, "(?i)^flowering and fruiting")) |>
    transmute(
      block,
      rank,
      trait = "fruiting_time",
      part,
      cq,
      value,
      pdf_page,
      printed_page,
      sentence
    )
) |>
  distinct() |>
  transmute(
    block,
    rank,
    trait,
    cq,
    trait_value_raw = sentence,
    trait_value = str_remove(
      part,
      "(?i)^(flowering|fruiting)( and (flowering|fruiting))?( [a-z ,]*?)?( in| between)?( Borneo in)?\\s*(?=[A-Z]|all|throughout)"
    ),
    trait_value_clean = value,
    value_type = "mode",
    notes = if_else(
      value == strrep("y", 12),
      "Months as printed: 'throughout the year' scored as every month (standing rule).",
      "Months as printed."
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

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c", pdf_page = "i", printed_page = "i")
)

# ---- higher ranks, inheritance, assembly -------------------------------------------

infra_ranks <- c("subspecies", "variety", "forma")
taxa <- paras |>
  filter(rank %in% c("species", infra_ranks)) |>
  distinct(block, rank, status) |>
  mutate(
    species = word(block, 1, 2),
    genus = word(block, 1),
    has_description = block %in% desc_paras$block
  )
# copy-down members: taxa with a description, and infraspecific taxa
# annotated in a key without one (they inherit their species description;
# Ng_2002, Mabberley_2007)
members <- taxa |>
  filter(has_description | rank %in% infra_ranks) |>
  transmute(block, genus, group = NA_character_, species, rank)

# Organs a description says are not seen or unknown get no copied or
# inherited value. "Male flowers are not known in var. pilocarpa" (K.
# hirtella Notes, printed 413).
unseen <- desc_paras |>
  group_by(block) |>
  summarise(text = paste(text, collapse = " "), .groups = "drop") |>
  transmute(
    block,
    female = str_detect(text, "Female flowers (not seen|unknown)"),
    male = str_detect(text, "Male flowers (not seen|unknown)"),
    fruit = str_detect(text, "Fruits (not seen|unknown)")
  ) |>
  bind_rows(tibble(
    block = "Knema hirtella var. pilocarpa",
    female = FALSE,
    male = TRUE,
    fruit = FALSE
  )) |>
  group_by(block) |>
  summarise(across(c(female, male, fruit), any), .groups = "drop")
female_traits <- c(
  "flower_ovary_position",
  "flower_structural_carpels_count",
  "flower_style_differentiation"
)
male_traits <- c(
  "flower_anther_orientation",
  "flower_anther_dehiscence",
  "flower_fertile_stamens_count"
)
drop_unseen <- function(d) {
  d |>
    left_join(unseen, by = "block") |>
    filter(
      !(coalesce(female, FALSE) &
        (trait %in%
          female_traits |
          str_detect(coalesce(entity_measured, ""), "^female"))),
      !(coalesce(male, FALSE) &
        (trait %in%
          male_traits |
          str_detect(coalesce(entity_measured, ""), "^male"))),
      !(coalesce(fruit, FALSE) & str_detect(trait, "^(fruit|seed|dispersal)"))
    ) |>
    select(-female, -male, -fruit)
}

# Family and genus statements naming a genus or some members ("(Knema)",
# "most species of Myristica") are not copied.
named_genus <- paste0("\\b(", gen_re, ")\\b|\\bspecies\\b|\\bsome\\b|\\bfew\\b")
copied <- flora_copy_down(
  higher_rows = own |>
    filter(
      !piece_qualified,
      !str_detect(coalesce(trait_value_raw, ""), named_genus)
    ),
  own_rows = own,
  members = members
) |>
  drop_unseen()
rejected <- attr(copied, "rejected")
inherited <- flora_inherit_infraspecific(
  own_rows = own |> filter(rank %notin% c("genus", "family")),
  members = members
) |>
  select(-rank) |>
  drop_unseen()

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  inherited,
  pheno_rows |> mutate(rank_scored_from = NA_character_),
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-piece_qualified) |>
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
    # copied family and genus values and inherited rows carry no region
    population_region = if_else(
      taxon_rank %in%
        c("species", infra_ranks) &
        !is.na(trait) &
        is.na(rank_scored_from),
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
  bind_rows(manual |> mutate(across(c(pdf_page, printed_page), as.integer))) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(
      taxon_rank,
      c("family", "genus", "species", "subspecies", "variety", "forma")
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

single_infra <- taxa |>
  filter(rank != "species") |>
  count(species) |>
  filter(n == 1) |>
  pull(species)
flags <- taxa |>
  left_join(
    out |>
      filter(!is.na(trait), trait != "") |>
      count(taxon_name, name = "n_mapped_rows"),
    by = c("block" = "taxon_name")
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = if_else(
      rank != "species" & species %notin% single_infra,
      "key annotation",
      status
    ),
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      rank == "species" & block %in% single_infra ~
        "Only one infraspecific taxon in Sabah and Sarawak; no species description, so the infraspecific taxon carries the description.",
      rank != "species" & species %in% single_infra ~
        "Single infraspecific taxon in Sabah and Sarawak; its description is the local description of the species (infraspecific rank).",
      rank != "species" & has_description ~
        "Annotated in the key to infraspecific taxa; its short description is scored at its rank, other traits inherited from the species description (provisional, question 1).",
      rank != "species" ~
        "Annotated in the key to infraspecific taxa with distribution and ecology only; traits inherited from the species description (provisional, question 1).",
      TRUE ~ ""
    )
  ) |>
  mutate(
    flag = case_when(
      taxon_name == "Knema hirtella var. pilocarpa" ~ paste(
        flag,
        "Male flowers not known (species Notes); no male flower value inherited."
      ),
      taxon_rank == "forma" ~ paste(
        flag,
        "Forma treated as an infraspecific rank (question 2)."
      ),
      TRUE ~ flag
    )
  ) |>
  bind_rows(tribble(
    ~taxon_name                                 , ~taxon_rank , ~status       , ~n_mapped_rows , ~flag                                                                                                                                                                                          ,
    "Knema latericia subsp. ridleyi forma nana" , "forma"     , "remark only" , 0L             , "Named in a remark under subsp. ridleyi (printed 420) that compares it with the subspecies and with K. minima; no description, so not scored (comparison kept as unmapped Distribution text)." ,
    "Myristica fragrans"                        , "species"   , "cultivated"  , 0L             , "Nutmeg; named only in the family Uses paragraph (printed 336); no description or habit statement, so not scored."
  ))
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
