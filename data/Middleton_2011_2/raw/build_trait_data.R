# Middleton_2011_2: extract traits from the Flora of Peninsular Malaysia
# treatment of Apocynaceae subfam. Rauvolfioideae (D.J. Middleton 2011, Series
# II, vol. 2: 14--113). Input is the PDF text layer (born-digital), segmented
# in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Middleton_2011_2/raw/trait_data.csv      mapped and unmapped records
#   data/Middleton_2011_2/raw/unmapped_terms.csv  summary of unmapped records
#   data/Middleton_2011_2/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Middleton_2011 (same author and volume): each description
# is split into sentences (one organ each), ";" pieces and "," chunks. A chunk
# takes the organ it starts with, else the organ of its piece or sentence.
# Scorers run per organ; every chunk that scores nothing stays as an unmapped
# row. Later sections are kept one sentence per row. Keys and figure captions
# are not read. Names are as printed.
#
# Specifics of this treatment (question numbers are those of metadata.yml):
# - The family-rank block is the subfamily, as in Hou_2000 and Middleton_2011.
# - Heights of climbers go to plant_height_climbing_plant.
# - A calyx (or "sepals") measured whole and by its lobes: the lobes are the
#   sepal sizes, the whole length stays unmapped (Nooteboom_2010 question 2).
# - Fruit sizes are those of one follicle, one mericarp of a pair or one article
#   of a chain, named in entity_measured (question 3).
# - Corolla sizes "in mature bud" are not flower sizes: unmapped.
# - Fruits that are unknown or immature take no scored or copied fruit values.
# - Latex, the disc, corona, style head, stamen insertion, lobe overlap, vein
#   pairs, drupe spurs and seed cilia length have no trait and stay unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/Middleton_2011_2/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Middleton_2011_2/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  plant_growth_form = c("\\bcreepers?\\b" = "climber"),
  bark_texture = c("\\bcorky lenticels\\b" = ""),
  leaf_petiole_presence = c(
    "\\bsubsessile\\b" = "",
    "\\bpetiolate\\b" = "petiole_present",
    "\\bsessile\\b" = "petiole_absent"
  ),
  leaf_apex_shape = c("\\b(short )?blunt acuminate\\b" = "acuminate"),
  inflorescence_type = c(
    "\\bumbelliform or paniculate cymes\\b" = "cyme",
    "\\bumbelliform\\b" = "",
    "\\bpleiochasi(um|a)\\b" = "cyme"
  ),
  flower_petal_shape = c(
    "\\bobovate\\b" = "obovate",
    "\\bovate\\b" = "ovate",
    "\\belliptic\\b" = "elliptical",
    "\\boblong\\b" = "oblong",
    "\\borbicular\\b" = "orbicular",
    "\\bfalcate\\b" = "falcate",
    "\\blanceolate\\b" = "lanceolate",
    "\\blinear\\b" = "linear"
  ),
  flower_ovary_position = c("\\bsemi-inferior\\b" = "half_inferior"),
  fruit_type = c("\\bberry-like capsule\\b" = "capsule"),
  fruit_shape = c(
    "\\b(slightly|weakly) (laterally )?(flattened|compressed)\\b" = "",
    "\\bflattened to various degrees\\b" = ""
  ),
  seed_shape = c(
    "\\bflattened-ellipsoid\\b" = "ellipsoid_flattened",
    "\\bcompressed ovoid\\b" = "ovoid_flattened",
    "\\bcylindrical\\b" = "cylindrical"
  ),
  seed_surface_texture = c("\\blongitudinal grooves\\b" = "grooved"),
  dispersal_appendage = c(
    "\\bwing-like\\b" = "",
    "\\bcilia\\b|\\bciliate margin\\b" = "hairs"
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
    str_replace_all("\u2212", "–") |>
    str_replace_all("º", "°") |>
    str_replace_all("[‘’]", "'") |>
    str_replace_all("(?<=\\d)\\s?–\\s?(?=\\d)", "–") |>
    str_replace_all("\\(\\s?–\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?–\\s?\\)\\s?", "–)") |>
    # "10–65– flowered", "3–15–flowered", "grey–brown"
    str_replace_all("(?<=[\\da-z])–\\s?(?=flowered)", "-") |>
    str_replace_all("(?<=[a-z])–(?=[a-z])", "-") |>
    str_replace_all(
      "\\b(or|to|and), ((?:(?:more|very) )?rarely|sometimes|often), ",
      "\\1 \\2 "
    ) |>
    # "Leaves: petiole ..." heads the pieces of the leaf sentence
    str_replace_all("\\b(Leaves|Flowers): ", "\\1; ") |>
    # keeps the age with the hairs it is said of (Kopsia grandifolia)
    str_replace_all(", at least when young", " at least when young") |>
    # the axes and branches of an inflorescence have their own sizes (Kopsia)
    str_replace_all(" (with|of which the) axes ", ", \\1 axes ") |>
    str_replace_all("ellipsoid, flattened", "ellipsoid-flattened") |>
    str_replace_all("flattened, ellipsoid", "flattened-ellipsoid") |>
    flora_norm()
}
# trait_value_raw as printed: undoes the rewording of prep()
unprep <- function(x) {
  x |>
    str_replace_all("ellipsoid-flattened", "ellipsoid, flattened") |>
    str_replace_all("flattened-ellipsoid", "flattened, ellipsoid") |>
    str_replace_all(" at least when young", ", at least when young")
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
  ~organ           , ~re                                          ,
  "bark"           , "^bark\\b"                                   ,
  "wood"           , "^sapwood\\b"                                ,
  "twigs"          , "^(twigs|stems|branch(let)?(es|s))\\b"       ,
  "stipules"       , "^stipules\\b"                               ,
  "leaves"         , "^leaves\\b"                                 ,
  "inflorescences" , "^inflorescences?\\b"                        ,
  "flowers"        , "^flowers?\\b"                               ,
  "immature fruit" , "^(immature fruits?|fruits? \\(immature\\))" ,
  "fruits"         , "^fruits?\\b"                                ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ                 , ~re                                                                                    , ~within          ,
  "bark"                 , "^bark\\b"                                                                             , "habit"          ,
  "twigs"                , "^(branch(let)?(es|s)|smooth branches)\\b"                                             , "habit"          ,
  "trunk"                , "^(bole|to \\d[^,;]* diameter)\\b"                                                     , "habit"          ,
  "trunk base"           , "buttress|flut|^spreading for|pneumatophore|exposed roots"                             , "habit"          ,
  "inner bark"           , "^inner bark\\b"                                                                       , "bark"           ,
  "wood"                 , "^(sap)?wood\\b"                                                                       , "bark"           ,
  "tendrils"             , "\\btendrils\\b"                                                                       , "twigs"          ,
  "spines"               , "\\bspines\\b"                                                                         , "twigs"          ,
  "stipules"             , "^with(out)?( a)?( distinct)? intrapetiolar stipule\\b"                                , "leaves"         ,
  "petiole"              , "^(leaves sessile or )?petioles?\\b"                                                   , "leaves"         ,
  "leaf glands"          , "\\bglands?\\b|\\bcolleter|\\boch?rea\\b|stipule-like"                                 , "leaves"         ,
  "leaves"               , "^laminas?\\b"                                                                         , "leaves"         ,
  "base"                 , "^base\\b"                                                                             , "leaves"         ,
  "margin"               , "^margins?\\b"                                                                         , "leaves"         ,
  "acumen"               , "^acumen\\b"                                                                           , "leaves"         ,
  "apex"                 , "^apex\\b"                                                                             , "leaves"         ,
  "midrib"               , "^midrib\\b"                                                                           , "leaves"         ,
  "intercostal venation" , "^(secondary and )?intercostal\\b|^with (slightly )?weaker|^mostly with weaker"        , "leaves"         ,
  "lateral veins"        , "^lateral veins\\b|^\\d[\\d–]* pairs of .*veins\\b|\\b(intra|sub-?)marginal vein\\b"   , "leaves"         ,
  "venation"             , "^(venation|veins)\\b"                                                                 , "leaves"         ,
  "peduncle"             , "^peduncles?\\b"                                                                       , "inflorescences" ,
  "inflorescence axis"   , "^((with|of which the) )?ax[ie]s\\b"                                                   , "inflorescences" ,
  "bracteoles"           , "^(with several to many )?bracteoles\\b"                                               , "inflorescences" ,
  "bracts"               , "^(subtending )?bracts?\\b"                                                            , "inflorescences" ,
  "pedicels"             , "^((flowers sub)?sessile or (with )?)?pedicels?\\b"                                    , "inflorescences" ,
  "flowers"              , "^flowers?\\b"                                                                         , "inflorescences" ,
  "sepal glands"         , "^(with |without )?(a |many )?(small |row of )?glands?\\b"                             , "flowers"        ,
  "calyx lobes"          , "^calyx lobes\\b"                                                                      , "flowers"        ,
  "sepals"               , "^sepals?\\b|^connate at base"                                                         , "flowers"        ,
  "calyx"                , "^calyx\\b"                                                                            , "flowers"        ,
  "bud"                  , "^(corolla )?(in mature bud|buds?)\\b|^corolla with an ovoid bud|in the mature bud\\b" , "flowers"        ,
  "corona"               , "^(corona|with a corona)\\b"                                                           , "flowers"        ,
  "tube"                 , "^((corolla|mature) )?tube\\b|^salverform with a narrow tube"                          , "flowers"        ,
  "lobes"                , "^(corolla )?lobes\\b"                                                                 , "flowers"        ,
  "throat"               , "^throat\\b"                                                                           , "flowers"        ,
  "corolla"              , "^((mature|open) )?corolla\\b|^mature flower\\b|^yellow when open"                     , "flowers"        ,
  "filaments"            , "^filaments?\\b"                                                                       , "flowers"        ,
  "anther tip"           , "^(anther apex|tips?( of anthers)?|apex [\\d.–]+ mm from|apex at corolla throat)\\b"   , "flowers"        ,
  "anthers"              , "^anthers?\\b"                                                                         , "flowers"        ,
  "stamens"              , "^stamens?\\b|^stamen insertion"                                                       , "flowers"        ,
  "disc"                 , "^(disc|with (an?|or without a) [a-z -]*disc-like)\\b"                                 , "flowers"        ,
  "ovules"               , "ovules?\\b"                                                                           , "flowers"        ,
  "gynoecium"            , "^gynoecium\\b"                                                                        , "flowers"        ,
  "ovary"                , "^(ovar(y|ies)|carpels)\\b"                                                            , "flowers"        ,
  "style head"           , "^style ((and|with) )?(style )?head\\b"                                                , "flowers"        ,
  "style"                , "^style\\b"                                                                            , "flowers"        ,
  "article"              , "^articles\\b"                                                                         , "fruits"         ,
  "fruit stalk"          , "^(stalks|with a very short stalk|(shortly )?stipitate)\\b"                            , "fruits"         ,
  "fruit apex"           , "^((base and )?apex|base|with a blunt or narrowly acute apex)\\b"                      , "fruits"         ,
  "fruit appendage"      , "^((usually )?with (a blunt hooked spur|spines|spur-like)|spur\\b|angle/spur)"         , "fruits"         ,
  "fruit wall"           , "^(exocarp|mesocarp|endocarps?|pericarp)\\b"                                           , "fruits"         ,
  "fruits"               , "^(carpels|fruits?)\\b"                                                                , "fruits"         ,
  "seed wing"            , "^with (wing|a broadly)\\b"                                                            , "seeds"          ,
  "cilia"                , "\\bcilia\\b"                                                                          , "seeds"          ,
  "seed ends"            , "^((one|the other|other) end|ends|blunt ended|(acute|rounded|acuminate) at)\\b"        , "seeds"          ,
  "endosperm"            , "\\bendosperm\\b"                                                                      , "seeds"
)
# these chunks do not carry over to the next one
no_carry <- c(
  "sepal glands",
  "leaf glands",
  "throat",
  "anther tip",
  "stipules",
  "fruit stalk"
)
# "apex acute, sparsely puberulent, 1.5–2.5 cm long": back to the whole fruit
whole_re <- paste0(
  hair_re,
  "|seeded$|ridged$|torulose|reflexed|^black|\\d ?× ?[\\d(]|",
  "\\d (mm|cm) (long|wide|diameter)"
)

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
      chunks <- flora_split_pieces(pieces[pi], ",")
      # by its first chunk: "glands in the axils" is no heading of its piece
      p_org <- coalesce(flora_match_organ(chunks[1], parts), s_org)
      cur <- p_org
      prev <- s_org
      # the lobes and tube after "sepals" or "calyx" are those of the calyx
      owner <- "corolla"
      organs <- character(length(chunks))
      for (ci in seq_along(chunks)) {
        ch <- chunks[ci]
        c_org <- flora_match_organ(ch, parts)
        if (s_org == "habit" && is.na(c_org) && str_detect(ch, hair_re)) {
          # "branches smooth ..., lenticellate or not; puberulous"
          c_org <- "twigs"
        }
        if (!is.na(c_org)) {
          if (cur %notin% no_carry) {
            prev <- cur
          }
          cur <- c_org
        } else if (cur %in% no_carry && ci > 1) {
          cur <- if (prev %in% no_carry) s_org else prev
        } else if (
          cur %in%
            c("fruit apex", "seed ends") &&
            str_detect(ch, whole_re) ||
            cur == "fruit appendage" && str_detect(ch, hair_re) ||
            # "flowers clustered at the branch ends, 4.8–15.3 cm long"
            cur == "flowers" &&
              s_org == "inflorescences" &&
              str_detect(ch, "\\d cm long")
        ) {
          cur <- s_org
        } else if (
          s_org == "leaves" &&
            cur %in% c("base", "apex", "margin", "acumen", "lateral veins") &&
            str_detect(
              ch,
              paste0(
                hair_re,
                "|punctate|shiny|\\bdull|coriaceous|papery|glaucous"
              )
            )
        ) {
          # back to the whole blade after its base or veins
          cur <- "leaves"
        }
        if (cur %in% c("sepals", "calyx", "calyx lobes")) {
          owner <- "calyx"
        } else if (cur %in% c("corolla", "bud")) {
          owner <- "corolla"
        }
        organs[ci] <- if (cur == "lobes" || cur == "tube") {
          paste(owner, cur)
        } else {
          cur
        }
      }
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = if_else(organs == "twigs", "twigs", s_org),
        organ = organs,
        piece_text = pieces[pi],
        text = chunks,
        # a calyx measured whole and by its lobes
        whole_calyx = any(organs == "calyx lobes")
      )
    })
  })
}

# ---- hairs --------------------------------------------------------------------

# State of an organ from all its hair chunks: a tibble of `state` (hairy or
# glabrous) and `cq`, or NULL when the text gives alternatives without a
# commonness word ("glabrous or puberulent"), a change with age or hairs on
# parts only.
no_hair_state_re <- paste0(
  "becoming|turning|glabrescent|glabrate|when young|\\byoung\\b|",
  "\\baxils?\\b|axes|domatia|patches|at ends$"
)
vein_re <- "\\b(midrib|veins?)\\b"
hair_states <- function(chunks) {
  chunks <- str_to_lower(chunks)
  chunks <- chunks[str_detect(chunks, hair_re)]
  if (!length(chunks) || any(str_detect(chunks, no_hair_state_re))) {
    return(NULL)
  }
  d <- map_dfr(chunks, \(ch) {
    alt <- str_split_1(ch, "\\b(?=(?:or|to|but|and)\\b)")
    tibble(
      state = case_when(
        str_detect(alt, "glabrous") ~ "glabrous",
        str_detect(alt, hair_re) ~ "hairy"
      ),
      # a commonness word holds to the end of its chunk
      cq = str_match(alt, flora_qual_re)[, 2],
      vein = str_detect(ch, vein_re)
    ) |>
      fill(cq)
  }) |>
    filter(!is.na(state)) |>
    distinct()
  main <- unique(d$state[is.na(d$cq)])
  if (length(main) > 1) {
    return(NULL)
  }
  if (length(main)) {
    rare <- d |> filter(!is.na(cq), state != main)
    d <- bind_rows(
      tibble(
        state = main,
        cq = if (nrow(rare)) "usually" else NA_character_,
        vein = all(d$vein[is.na(d$cq)])
      ),
      rare
    )
  }
  # hairs that are rare and on the midrib only are not a state of the leaf
  d |>
    filter(!(vein & state == "hairy" & !is.na(cq))) |>
    distinct(state, cq)
}

hair_traits <- tribble(
  ~sent_organ , ~trait                    , ~organs                      ,
  "twigs"     , "stem_hairs"              , "twigs"                      ,
  "leaves"    , "leaf_hairs_adult_leaves" , c("leaves", "lateral veins") ,
  "fruits"    , "fruit_surface_hairs"     , c("fruits", "article")       ,
  "seeds"     , "seed_surface_hairs"      , "seeds"
)

# The part of the fruit that sizes, shapes and hairs are of (question 3).
follicle_genera <- c("Alstonia", "Catharanthus", "Dyera", "Tabernaemontana")
fruit_entity <- function(block) {
  g <- word(block, 1)
  case_when(
    block == "Alstonia rostrata" ~ "connate follicles",
    g %in% follicle_genera ~ "follicle",
    g == "Alyxia" ~ "fruit article",
    g %in% c("Hunteria", "Ochrosia") | block == "Rauvolfia verticillata" ~
      "mericarp"
  )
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
        # "lateral veins 8–19 pairs, glabrous": the veins, not the blade
        !(cl$organ == "lateral veins" & !str_detect(lx, "above|beneath"))
    )
    if (!length(i)) {
      next
    }
    s <- hair_states(cl$text[i])
    if (is.null(s) || !nrow(s)) {
      next
    }
    raw <- paste(cl$text[i], collapse = ", ")
    rows <- pmap_dfr(s, \(state, cq) {
      word <- if (state == "glabrous") {
        "glabrous"
      } else {
        str_extract(
          str_to_lower(raw),
          "[a-z-]*(tomentose|pubescen|puberul|velutin|hispid|pilos|hair)[a-z]*"
        )
      }
      flora_row(
        h$trait,
        coalesce(word, "hairy"),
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
mut <- \(r, ...) if (is.null(r)) NULL else mutate(r, ...)
# "oblong or more rarely elliptic": the splitter knows "or rarely" only
cat_rows <- \(trait, x, em = NA_character_) {
  y <- str_replace_all(
    flora_drop_asides(x),
    "\\bor more rarely\\b",
    "or rarely"
  )
  mut(flora_cat_rows(trait, y, dict, em), trait_value_raw = x)
}
add_note <- \(r, n) {
  mut(r, notes = str_squish(paste(coalesce(notes, ""), n)))
}

# "seemingly axillary", "appearing axillary": not the position
appearing_re <- paste0(
  "\\b((or|although|but) )?((often|sometimes|rarely) )?",
  "(seemingly|appearing) (as an? )?(axillary|lateral|fasciculate)\\b"
)
# These words qualify how the cymes branch or join, not their type or place
branching_re <- paste0(
  "\\b(often|mostly) (also )?with (robust )?cincinnate branches|",
  "\\bterminal nodes\\b|\\bwith a terminal compound pleiochasium"
)
infl_rows <- function(x) {
  if (str_detect(x, branching_re)) {
    return(NULL)
  }
  y <- str_squish(str_remove_all(x, appearing_re)) |>
    str_remove("^most frequently ") |>
    str_remove("^or of compound pleiochasia and then ") |>
    str_replace("forming (a |large )terminal", "forming \\1")
  # "axillary and usually also terminal", "axillary and rarely terminal cymes":
  # the qualifier is of the second place only
  m <- str_match(
    y,
    "\\baxillary and (usually|rarely) (also )?terminal( cymes)?$"
  )
  if (!is.na(m[1, 1])) {
    return(bind_rows(
      row("inflorescence_type", "axillary", raw = x),
      row("inflorescence_type", "terminal", cq = m[1, 2], raw = x),
      if (!is.na(m[1, 4])) row("inflorescence_type", "cymes", "cyme", raw = x)
    ))
  }
  mut(cat_rows("inflorescence_type", y), trait_value_raw = x)
}

# Sizes with a doubtful unit or number, or of fruits "(possibly immature)"
# (question 1)
doubtful <- tribble(
  ~block                      , ~organ         , ~re                        ,
  "Dyera"                     , "corolla tube" , "1\\.5 cm"                 ,
  "Kopsia grandifolia"        , "style"        , "1\\.5–15 mm"              ,
  "Leuconotis eugeniifolia"   , "fruits"       , "3\\.8 cm|2\\.3 cm"        ,
  "Tabernaemontana polyneura" , "fruits"       , "\\b(37|14) cm"            ,
  "Willughbeia coriacea"      , "pedicels"     , "5\\.3 cm"                 ,
  "Willughbeia flavescens"    , "seeds"        , "\\d mm (long|wide|thick)"
)
is_doubtful <- function(block, organ, text) {
  any(
    doubtful$block == block &
      doubtful$organ == organ &
      str_detect(text, doubtful$re)
  )
}

score_chunk <- function(cl, block, rank) {
  x <- cl$text
  lx <- str_to_lower(x)
  core <- str_remove(
    lx,
    paste0(
      "^(leaves|laminas?|twigs|branch(let)?(es|s)|flowers|mature flower|",
      "((mature|open) )?corolla|fruits?|articles|carpels|seeds?( grains?)?) "
    )
  )
  acc <- flora_collector()
  add <- acc$add
  # "or elsewhere opposite": outside Malaysia
  if (
    str_detect(lx, dry_re) ||
      str_detect(lx, "^or elsewhere\\b") ||
      is_doubtful(block, cl$organ, x)
  ) {
    return(NULL)
  }
  has_dims <- !is.null(flora_grab_dims(x))
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    g <- if (has_dims) NA_character_ else grab_size(x, keyword)
    if (!is.na(g)) {
      add(num_rows(trait, g, em = em, notes = notes, cq_text = x))
    }
  }
  # "peduncle 0.3–6 cm" with no dimension named
  size_or_bare <- \(trait, label, em = NA_character_) {
    if (str_detect(lx, paste0("^(", label, ")?", rng, " (mm|cm)$"))) {
      add(num_rows(
        trait,
        str_remove(x, paste0("^(", label, ")")),
        em = em,
        notes = "Dimension not printed; read as the length (Middleton_2011_2 question 4)."
      ))
    } else {
      size(trait, "long", em = em)
    }
  }
  flower_count <- \() {
    y <- str_replace(lx, "\\b1 or 2\\b", "1–2") |>
      # "8–24(– more than 35)-flowered": the extreme has no upper limit
      str_remove("\\(\\s?– ?more than \\d+\\)")
    m <- str_match(
      y,
      paste0(
        "(?<![\\d–(×.] ?)(",
        cnt,
        ")(?:-flowered\\b| (?:to more than \\d+ )?flowers\\b)|",
        "^flowers (?:usually |more than )?(",
        cnt,
        ")(?:$| on each inflorescence)"
      )
    )
    v <- coalesce(m[1, 2], m[1, 3])
    if (!is.na(v) && !str_detect(lx, "many-flowered|\\bmm\\b|\\bcm\\b")) {
      add(count_rows(
        "flowers_per_inflorescence",
        x,
        v,
        unit = "{count}/{count}"
      ))
    }
  }
  switch(
    cl$organ,
    habit = ,
    trunk = ,
    `trunk base` = {
      if (cl$organ == "habit" && cl$piece == 1) {
        add(add_note(
          cat_rows("plant_growth_form", str_remove(lx, "\\b(to|c\\.) \\d.*$")),
          if (str_detect(lx, "creeper")) {
            "Source says 'ground creepers', scored as climber (user, 2026-12-28)."
          } else {
            ""
          }
        ))
        g <- str_extract(x, paste0(rng, "\\s?m\\b"))
        if (!is.na(g)) {
          climbs <- str_detect(cl$piece_text, "(?i)climber") &&
            !str_detect(cl$piece_text, "(?i)\\b(tree|shrub)")
          add(num_rows(
            if (climbs) "plant_height_climbing_plant" else "plant_height",
            g,
            notes = if (str_detect(lx, "reported")) {
              "Source says 'reported to'."
            } else {
              NA_character_
            },
            cq_text = x
          ))
        }
        if (lx == "erect herb") {
          add(row("stem_growth_habit", "erect", raw = x))
        }
      }
      size(
        "plant_diameter_breast_height",
        "diameter",
        notes = "Trunk diameter scored as plant_diameter_breast_height."
      )
      # "buttresses usually absent or low" gives no state
      if (!str_detect(lx, "absent")) {
        add(cat_rows("stem_base_form", lx))
      }
    },
    bark = if (!str_detect(lx, "latex")) {
      bx <- str_remove(core, "^bark ") |>
        str_remove(" (or )?with .*$")
      add(mut(cat_rows("bark_colour", bx), trait_value_raw = x))
      add(mut(cat_rows("bark_texture", bx), trait_value_raw = x))
    },
    twigs = if (!str_detect(lx, "ribbed")) {
      add(cat_rows("stem_shape", lx, em = "twigs"))
    },
    tendrils = add(cat_rows("plant_climbing_mechanism", lx)),
    spines = add(row(
      "plant_physical_defence_structures",
      "spines",
      "spine",
      raw = x
    )),
    stipules = {
      if (str_detect(lx, "^(stipules|with (a )?(distinct )?intrapetiolar)")) {
        add(row(
          "leaf_stipule_presence",
          "stipule",
          "stipule_present",
          raw = x
        ))
      }
      size("leaf_stipule_length", "long")
    },
    leaves = {
      add(cat_rows("leaf_phyllotaxis", lx))
      if (str_detect(lx, "^leaves\\b|whorl|spiral")) {
        add(cat_rows("leaf_arrangement", lx))
      }
      if (!str_detect(lx, "\\d")) {
        add(cat_rows("leaf_petiole_presence", core))
      }
      if (!str_detect(core, "surface|vein|gland|\\d|\\bshapes\\b")) {
        add(cat_rows("leaf_constitution", core))
        add(cat_rows("leaf_shape", core))
      }
      if (core == "entire" || str_detect(core, "\\bat margin\\b")) {
        add(cat_rows("leaf_margin", core))
      }
      if (!str_detect(core, "\\bor not\\b")) {
        add(cat_rows("leaf_surface_reflectivity", core))
        add(cat_rows("leaf_glaucousness", core))
      }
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
    margin = if (!str_detect(lx, "\\bor not\\b|inrolled or")) {
      add(cat_rows("leaf_margin", lx))
      add(cat_rows("leaf_margin_posture", lx))
    },
    base = add(cat_rows("leaf_base_shape", lx)),
    apex = add(cat_rows("leaf_apex_shape", str_remove(lx, " with .*$"))),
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
      # "sometimes joining near the margin to form a submarginal vein" varies
      if (
        str_detect(
          lx,
          paste0(
            "\\b(into|form|forming) (an?|the)? ?.*\\b(intra|sub-?)marginal vein|",
            "^intramarginal vein present"
          )
        ) &&
          !str_detect(lx, "sometimes")
      ) {
        add(row(
          "leaf_intramarginal_vein",
          str_extract(lx, "\\b(intra|sub-?)marginal vein"),
          "intramarginal_vein_present",
          raw = x
        ))
        pos <- str_extract(lx, "close to the margin|inset from margin")
        if (!is.na(pos)) {
          add(row(
            "leaf_intramarginal_vein_position",
            pos,
            if (str_starts(pos, "close")) {
              "close_to_margin"
            } else {
              "remote_from_margin"
            },
            raw = x
          ))
        }
      }
    },
    petiole = {
      size("petiole_length", "long")
      if (str_detect(lx, "\\bstipules\\b")) {
        add(row(
          "leaf_stipule_presence",
          "stipules",
          "stipule_present",
          raw = x
        ))
      }
    },
    inflorescences = {
      # the inflorescence, not a flower, is solitary in "rarely solitary"
      if (!str_detect(lx, "solitary") || str_detect(lx, "\\bflower")) {
        add(infl_rows(lx))
      }
      size("inflorescence_length", "long")
      flower_count()
    },
    # Kopsia gives the whole inflorescence as well as its axes
    `inflorescence axis` = if (!str_starts(block, "Kopsia")) {
      size_or_bare(
        "inflorescence_length",
        "to nothing ",
        em = "inflorescence axis"
      )
      flower_count()
    },
    peduncle = {
      add(dim_rows(c("inflorescence_peduncle_length", NA), x))
      size_or_bare("inflorescence_peduncle_length", "peduncle ")
    },
    pedicels = size_or_bare("pedicel_length", "pedicels? "),
    bracts = {
      add(dim_rows(c("flower_bract_length", "flower_bract_width"), x))
      size("flower_bract_length", "long")
    },
    flowers = {
      add(cat_rows("flower_perianth_symmetry", core))
      add(cat_rows("flower_shape", core))
      # "weakly or not scented" (Tabernaemontana pandacaqui) varies
      if (!str_detect(lx, "or not scented")) {
        add(cat_rows("flower_scent_production", core))
      }
      if (str_detect(core, "^[45]-merous$")) {
        add(count_rows("flower_perianth_merism", x, str_sub(core, 1, 1)))
      }
      flower_count()
    },
    sepals = ,
    calyx = {
      if (!cl$whole_calyx) {
        add(dim_rows(c("flower_sepal_length", "flower_sepal_width"), x))
        size("flower_sepal_length", "long")
      }
      if (str_detect(lx, "^(sepals )?(of )?free( lobes)?$")) {
        add(row("flower_sepal_fusion", "free", raw = x))
      }
      if (str_detect(lx, "\\b(connate|fused) at (the )?base")) {
        add(row(
          "flower_sepal_fusion",
          str_extract(lx, "connate|fused"),
          "connate",
          cq = str_match(lx, flora_qual_re)[, 2],
          raw = x,
          notes = "Joined at the base only; Middleton_2004 question 5."
        ))
      }
    },
    `calyx lobes` = add(dim_rows(
      c("flower_sepal_length", "flower_sepal_width"),
      x,
      em = "calyx lobe"
    )),
    corolla = {
      if (lx == "corolla tubular with free lobes") {
        add(row("flower_petal_fusion", "tubular", "connate", raw = x))
      } else if (!str_detect(lx, "\\bbud\\b|at top of")) {
        add(mut(
          cat_rows("flower_shape", str_remove(core, " with .*$")),
          trait_value_raw = x
        ))
        add(mut(
          cat_rows("flower_scent_production", core),
          trait_value_raw = x
        ))
      }
      # colours of the ground, not of the eye, a tinge or the parts
      cx <- core |>
        str_remove("^with various combinations of ") |>
        str_remove(" when open$") |>
        str_remove_all(" with an? (?:(?!\\bwith\\b).)*?\\beye\\b") |>
        # "with a purple, pink or yellow eye": the second chunk
        str_remove("^[a-z ]*\\beye$") |>
        str_remove(
          "^or with an? .* tube and .*$|\\bor with an? .* tube and .*$"
        ) |>
        str_remove(" becoming .*$") |>
        str_remove_all(" with .*?(?= or |$)")
      if (
        !str_detect(
          cx,
          paste0("\\d|\\bbase\\b|\\btube\\b|\\blobed?|tinge|", hair_re)
        ) &&
          !str_detect(cx, "^occasionally$")
      ) {
        add(mut(cat_rows("flower_colour", cx), trait_value_raw = x))
      }
    },
    `corolla tube` = {
      size("flower_tube_length", "long", em = "corolla tube")
      if (str_detect(lx, "^salverform")) {
        add(cat_rows("flower_shape", lx))
      }
    },
    `corolla lobes` = {
      add(dim_rows(
        c("flower_corolla_lobe_length", "flower_petal_width"),
        x,
        em = "corolla lobe"
      ))
      size("flower_corolla_lobe_length", "long", em = "corolla lobe")
      # "2.3–4.2 times as long as wide" is not a width, nor "apex" a lobe shape
      if (!str_detect(lx, "\\bapex\\b|\\bbase\\b|tube|overlapping")) {
        add(cat_rows("flower_petal_shape", lx, em = "corolla lobe"))
      }
    },
    filaments = size("flower_filament_length", "long"),
    anthers = {
      add(dim_rows(c("flower_anther_length", NA), x))
      if (lx == "dehiscing laterally") {
        add(row("flower_anther_orientation", lx, "latrorse", raw = x))
      }
    },
    gynoecium = ,
    ovary = {
      if (!str_detect(lx, "\\d(–\\d)?\\s?mm")) {
        add(cat_rows("flower_ovary_position", lx))
      }
      # the subfamily goes on to one-ovary alternatives
      if (
        rank != "family" &&
          str_detect(
            lx,
            paste0(
              "\\b2-carpellate|\\b(2|two)[- ]([a-z]+ )*carpels\\b|",
              "with 2 parietal placentas"
            )
          )
      ) {
        add(count_rows("flower_structural_carpels_count", x, "2"))
      }
      if (str_detect(lx, "\\bbilocular\\b")) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          "2",
          notes = "Bilocular ovary, one locule per carpel."
        ))
      }
      if (str_detect(lx, "parietal placentas")) {
        add(row(
          "flower_gynoecium_placentation",
          "parietal",
          raw = x
        ))
      }
      size("flower_ovary_length", "(long|high)")
    },
    ovules = {
      m <- str_match(
        lx,
        paste0(
          "^(?:each locule )?(?:with )?(\\d(?:–\\d)?) ovules",
          "(?: per carpel| in each locule|$)|^ovules (2) in each carpel"
        )
      )
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          coalesce(m[1, 2], m[1, 3]),
          notes = if (str_detect(lx, "locule")) {
            "Ovules per locule, one locule per carpel."
          } else {
            NA_character_
          }
        ))
      }
    },
    style = {
      add(cat_rows("flower_style_shape", lx))
      size("flower_style_length", "long")
    },
    article = ,
    fruits = {
      em <- fruit_entity(block)
      add(cat_rows("fruit_type", lx))
      add(dim_rows(c("fruit_length", "fruit_width", "fruit_height"), x, em))
      size("fruit_length", "long", em = em)
      size("fruit_width", "wide", em = em)
      size("fruit_width", "diameter", em, "Diameter scored as fruit_width.")
      size("fruit_height", "thick", em, "Thickness scored as fruit_height.")
      m <- str_match(lx, paste0("^(", cnt, "|four)[- ]seeded\\b"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "seeds_per_fruit",
          x,
          str_replace(m[1, 2], "four", "4"),
          em = em,
          unit = "{count}/{count}"
        ))
      }
      if (!str_detect(core, "\\d|\\b(im)?mature$|\\byoung\\b|\\bpaired\\b")) {
        add(cat_rows("fruit_dehiscence", core))
        add(cat_rows("fruit_constitution", core, em))
        if (!str_detect(lx, "flesh$")) {
          add(cat_rows("fruit_fleshiness", core, em))
        }
        if (!str_detect(core, "\\bapex\\b|sides?\\b.*\\bsides?\\b")) {
          add(cat_rows("fruit_shape", core, em))
        }
        add(cat_rows("fruit_surface_texture", core, em))
      }
      if (str_detect(lx, "dehiscing")) {
        add(cat_rows("fruit_dehiscence", core))
      }
      if (!str_detect(core, paste0("\\d|", hair_re))) {
        fc <- cat_rows(
          "fruit_colour",
          str_remove_all(core, "when (ripe|mature)|\\b(ripening|maturing)\\b"),
          em
        )
        if (!str_detect(lx, "\\bripe|when mature|\\bmaturing")) {
          fc <- add_note(
            fc,
            "Ripeness not stated (Kochummen_1995_2 question 3)."
          )
        }
        add(mut(fc, trait_value_raw = x))
      }
    },
    seeds = {
      em <- if (str_detect(cl$piece_text, "(?i)^seed grain")) {
        "seed grain"
      } else {
        NA_character_
      }
      add(cat_rows("dispersal_appendage", lx))
      add(dim_rows(c("seed_length", "seed_width", "seed_height"), x, em))
      size("seed_length", "long", em = em)
      size("seed_width", "wide", em = em)
      size("seed_width", "diameter", em, "Diameter scored as seed_width.")
      size("seed_height", "thick", em, "Thickness scored as seed_height.")
      if (!str_detect(lx, "\\d|aril|reported")) {
        add(cat_rows("seed_shape", core))
        add(cat_rows("seed_surface_texture", core))
      }
    },
    `seed wing` = add(cat_rows("dispersal_appendage", lx)),
    cilia = if (!str_detect(lx, "\\bone end\\b")) {
      add(add_note(
        mut(
          cat_rows(
            "dispersal_appendage",
            coalesce(str_extract(lx, "\\bcilia\\b"), "-")
          ),
          trait_value_raw = x
        ),
        "Middleton_2004 question 4."
      ))
    }
  )
  bind_rows(acc$rows())
}

# "terminal, sometimes also axillary", "a cyme, often forming a panicle": an
# added state, not an alternative, so the first gets no `usually`
added_re <- paste0(
  "\\balso\\b|\\bforming\\b|\\btorulose\\b|",
  "\\band (more )?(rarely|sometimes)"
)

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
          organ %in% c("base", "margin", "apex", "midrib", "acumen") ~
            paste("leaf", organ),
          TRUE ~ organ
        ),
        case_when(
          str_detect(text, "times as (long|high)") ~ "proportion",
          str_detect(text, "overlapping|twisted") ~ "aestivation",
          str_detect(text, "inserted|included|exserted") ~ "insertion",
          TRUE ~ flora_character_of(text)
        ),
        case_when(
          map2_lgl(organ, text, \(o, t) is_doubtful(p$block, o, t)) ~
            "size in doubt (Middleton_2011_2 question 1)",
          organ == "immature fruit" ~ "immature fruit",
          str_detect(str_to_lower(text), dry_re) ~
            "state of the dried specimen",
          organ == "bud" ~ "corolla in bud, not the open flower",
          whole_calyx &
            organ %in% c("sepals", "calyx") &
            str_detect(text, "\\d") ~
            "whole calyx, lobes scored",
          organ == "disc" ~ "floral disc; candidate trait",
          organ == "corona" ~ "corona; candidate trait",
          organ == "corolla tube" & str_detect(text, "mm wide") ~
            "corolla tube width; candidate trait",
          organ == "style head" & str_detect(text, "\\d") ~
            "style head alone or with the style; candidate trait",
          organ == "fruit appendage" ~ "spur or spine of the fruit",
          organ == "trunk base" & str_detect(text, "pneumatophore") ~
            "pneumatophores; candidate trait",
          str_detect(text, "\\blatex\\b") ~ "latex; candidate trait",
          organ == "lateral veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          str_detect(text, "stamens inserted") ~
            "stamen insertion; candidate trait",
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
      trait_value_raw = unprep(trait_value_raw)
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
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 78)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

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

infra <- c("species", "variety")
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
# Fruits the text calls unknown take no copied or inherited values.
no_fruit <- c(
  "Kopsia deverrei",
  "Kopsia griffithii var. pubescens",
  "Kopsia teoi"
)
blocked <- \(d) {
  filter(
    d,
    !(block %in% no_fruit & str_detect(trait, "^(fruit|seed|dispers)"))
  )
}
inherited <- flora_inherit_infraspecific(own, members) |>
  select(-rank) |>
  blocked()
copied <- flora_copy_down(
  # "opposite or in whorls or spirally arranged": alternatives over two traits
  higher_rows = filter(
    own,
    rank %in% c("family", "genus"),
    !(rank == "family" & trait %in% "leaf_arrangement")
  ),
  own_rows = bind_rows(
    own,
    left_join(inherited, taxa, by = "block")
  ),
  members = members
) |>
  blocked()
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)

# Not native, or not yet recorded: no Peninsular Malaysian record (question 2)
no_region <- c(
  "Allamanda cathartica" = "Cultivated, not native (p. 15).",
  "Catharanthus roseus" = "Cultivated and naturalised, not native (p. 38).",
  "Carissa spinarum" = "Not yet recorded in Peninsular Malaysia (Middleton_2011_2 question 2)."
)

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  inherited,
  copied,
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-rank) |>
  left_join(paras |> distinct(block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    # the family-rank block is the subfamily Rauvolfioideae
    taxon_rank = if_else(taxon_rank == "family", "subfamily", taxon_rank),
    rank_scored_from,
    commonness_qualifier = cq,
    # an FPM species description describes the taxon in Peninsular Malaysia;
    # copied values have no region
    population_region = if_else(
      taxon_rank %in%
        infra &
        (is.na(rank_scored_from) | rank_scored_from == "species") &
        !is.na(trait) &
        taxon_name %notin% names(no_region),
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
      taxon_name %in% names(no_region) & !is.na(trait),
      str_squish(paste(coalesce(notes, ""), no_region[taxon_name])),
      notes
    ),
    source_id = NA_character_
  ) |>
  bind_rows(manual) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  # flowering, fruiting and dispersal stated for all Malaysian Cerbera
  flora_copy_genus_facts(setdiff(taxa$block, no_fruit)) |>
  arrange(
    match(taxon_rank, c("subfamily", "genus", "species", "variety")),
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
      status = if_else(
        block %in% names(no_region)[1:2],
        "cultivated or naturalised",
        "accepted"
      ),
      flag = coalesce(
        unname(no_region[block]),
        case_when(
          block == "Kopsia pauciflora var. pauciflora" ~
            "The only variety in the region; the species has no description of its own.",
          block == "Kopsia arborea" ~
            "Mostly known from cultivated trees in Peninsular Malaysia (p. 60).",
          TRUE ~ ""
        )
      )
    )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
