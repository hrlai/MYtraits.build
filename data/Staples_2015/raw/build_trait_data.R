# Staples_2015: extract traits from the Flora of Peninsular Malaysia treatment
# of Convolvulaceae (G.W. Staples & S. Syahida-Emiza 2015, Series II, vol. 5:
# 55--198). Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Staples_2015/raw/trait_data.csv      mapped and unmapped records
#   data/Staples_2015/raw/unmapped_terms.csv  summary of unmapped records
#   data/Staples_2015/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Middleton_2011_2: each description is split into
# sentences (one organ each), ";" pieces and "," chunks. A chunk takes the
# organ it starts with, else the organ of its piece or sentence. Lists of
# alternatives for one organ are joined again before scoring. Scorers run per
# organ; every chunk that scores nothing stays as an unmapped row. Later
# sections are kept one sentence per row. Keys and figure captions are not
# read. Names are as printed.
#
# Specifics of this treatment (question numbers are those of metadata.yml):
# - Unnamed species (sp. A, sp. B) are described but not scored (question 2).
# - Stem lengths of climbers go to plant_height_climbing_plant, those of
#   plants that trail on the ground to stem_length (question 3).
# - A size with no dimension named is read as the length (question 4).
# - Sepals are measured by whorl: entity_measured is outer or inner sepals.
# - Locules are not counted as carpels: the family is 2-carpellate with up to
#   four locules (question 6).
# - Flowers known only from buds take no flower sizes but the bud's.
# - Midpetaline bands, lobules, nectaries, stamen insertion, pollen spines,
#   vein pairs, cotyledons and fruiting calyces have no trait and stay
#   unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/Staples_2015/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Staples_2015/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  life_history = c("\\bannual\\b" = "annual", "\\bperennial\\b" = "perennial"),
  bark_colour = c("\\bgreyish\\b" = "grey"),
  stem_shape = c(
    "\\bsquarish\\b|\\bangulate\\b" = "angular",
    "\\bcylindrical\\b" = "terete"
  ),
  leaf_shape = c(
    "\\bcircular\\b" = "orbicular",
    "\\bcordiform\\b|\\bcordate\\b" = "cordate",
    "\\breniform\\b|\\bkidney-shaped\\b" = "reniform",
    "\\btransversely elliptic\\b" = "oblate",
    "\\bpeltate\\b" = "peltate"
  ),
  leaf_base_shape = c(
    "\\bbasal lobes?\\b.*" = "",
    "\\bhastate\\b" = "hastate",
    "\\bsagittate\\b" = "sagittate"
  ),
  leaf_apex_shape = c("\\babruptly acuminate\\b" = "acuminate"),
  leaf_surface_colour = c("\\byellowish green\\b" = "green_yellow"),
  leaf_margin_posture = c("\\bwhen dry\\b" = ""),
  leaf_constitution = c("\\bsemi-succulent\\b" = ""),
  leaf_lobation = c(
    "\\bentire\\b" = "unlobed",
    "\\blobed to or beyond middle\\b" = "lobed_deep",
    "\\b(shallowly|vaguely|obscurely) [\\d–]*-?lobed\\b" = "lobed_shallow",
    "\\bdeeply [\\d–]*-?(lobed|divided)\\b" = "lobed_deep",
    "\\b(divided|parted) (nearly )?to (the )?(base|midrib)\\b" = "lobed_deep"
  ),
  leaf_lamina_division = c(
    "\\bpinnately parted to the midrib\\b" = "pinnatisect",
    "\\bpedately lobed or compound\\b" = "",
    "\\bpalmately\\b.*\\b(lobed|divided)\\b" = "palmately_lobed"
  ),
  inflorescence_type = c(
    "\\bumbelliform or capitate cymes\\b|\\bumbellate cymes?\\b|\\bumbelliform[- ]cymose\\b" = "cyme",
    "\\bumbellately branched\\b|\\bcymose units\\b" = "",
    "\\bcapitula\\b" = "head",
    "\\bsub-?paniculate\\b" = "panicle"
  ),
  flower_opening_time = c("\\bdiurnal\\b" = "day", "\\bnocturnal\\b" = "night"),
  flower_shape = c("\\bsub-?tubular\\b" = "tubulate"),
  flower_colour = c(
    "\\blavender\\b" = "blue_purple",
    "\\bmagenta\\b" = "blue_purple"
  ),
  flower_anther_colour = c("\\bpinkish\\b" = "pink", "\\bwhite\\b" = "white"),
  flower_gynoecium_placentation = c("\\bovules basal\\b" = "basal"),
  flower_pollen_aperture_shape = c(
    "\\b(3-|poly)?colpate\\b" = "colpus",
    "\\bpantoporate\\b" = "pore",
    "\\b(poly)?rugate\\b" = ""
  ),
  flower_petal_fusion = c("\\bsympetalous\\b" = "connate"),
  flower_sepal_fusion = c("\\bfree\\b" = "free"),
  fruit_type = c("\\butricle\\b" = "utricle"),
  fruit_dehiscence = c(
    "\\bnot circumscissile\\b" = "",
    "\\bcircumscissile\\b|\\bopening irregularly\\b" = "dehiscent",
    "\\birregularly shattering\\b" = "dehiscent"
  ),
  fruit_colour = c(
    "\\bmagenta\\b" = "purple",
    "\\blilac-pink\\b|\\bviolet-pink\\b" = "purple pink",
    "\\bstraw-coloured\\b" = "yellow",
    "\\btan(-coloured)?\\b" = "brown",
    "\\bblackish\\b" = "black",
    "\\bbrownish\\b" = "brown"
  ),
  fruit_shape = c("\\bbroader than\\b.*" = ""),
  fruit_surface_texture = c("\\bscurfy\\b" = "scaly"),
  fruit_fleshiness = c("\\bscarcely fleshy\\b|\\ba little fleshy\\b" = ""),
  fruit_constitution = c(
    "\\bscarcely fleshy\\b|\\ba little fleshy\\b" = "",
    "\\bsemi-?woody\\b" = "",
    "\\bpapery\\b" = "chartaceous"
  ),
  seed_shape = c("\\bglobular\\b" = "globoid"),
  seed_colour = c("\\bgreyish-white\\b" = "white_cream"),
  seed_surface_texture = c("\\bscurfy\\b" = "scaly"),
  dispersal_appendage = c("\\bwing-like\\b|\\bedges winged with\\b" = "")
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

unnamed <- c("Argyreia sp. A", "Erycibe sp. A", "Erycibe sp. B")
bare_note <- paste(
  "Dimension not printed; read as the length",
  "(Staples_2015 question 4)."
)

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("[‘’]", "'") |>
    # "Leaves: petiole ..." heads the pieces of its sentence
    str_replace_all(
      paste0(
        "\\b(Leaves|Flowers?( (diurnal|nocturnal))?|Inflorescences?|Fruits?|",
        "Seed|sepals|corolla|stamens): "
      ),
      "\\1; "
    ) |>
    # rarer states in brackets are alternatives; "bright red (or white)" is a
    # cultivar not seen in the region (Ipomoea quamoclit)
    str_replace_all(
      " \\(((?:rarely [^()]*|or (?!white\\)|indehiscent)[^()]*))\\)",
      ", \\1"
    ) |>
    str_replace_all(", (or (?:less|fewer))\\b", " \\1") |>
    str_replace_all("\\bup to (?=\\d)", "to ") |>
    # "4–6 (or less)" keeps one chunk; "Seeds usually 4"
    # "c. 9 mm diam. Seeds ovoid" keeps its full stop
    str_replace_all("\\bdiam\\.(?= [A-Z])", "diameter.") |>
    str_replace_all("\\bdiam\\.", "diameter") |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|to\\s(?:c\\.\\s?)?)?",
  num,
  "(?:–",
  num,
  ")?(?:\\s?\\(–\\s?",
  num,
  "\\))?"
)
cnt <- "(?:\\(\\d+–\\)\\s?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"
unit_re <- "\\s?(?:mm|cm|m)"
size_re <- "\\d\\)?\\s?(mm|cm|m)\\b"
hair_re <- paste0(
  flora_hair_re,
  "|strigill|hispid|hirtell|tomentell|floccose|bristl|glabr"
)

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                                    ,
  "comparison"     , "^differing\\b"                        ,
  "stems"          , "^(lower )?stems?\\b"                  ,
  "twigs"          , "^twigs\\b"                            ,
  "leaves"         , "^leaves\\b"                           ,
  "inflorescences" , "^inflorescences?\\b"                  ,
  "flowers"        , "^(flowers?|corolla|stamens)\\b"       ,
  "fruits"         , "^(fruits?|berry|capsule|gynoecia)\\b" ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ               , ~re                                                                                                                                                                                                        , ~within          ,
  "roots"              , "^(tap )?roots?\\b|^from stout root|^with a stout root"                                                                                                                                                    , "habit"          ,
  "sap"                , "\\bsap\\b|\\blatex\\b|haustoria"                                                                                                                                                                          , "habit"          ,
  "young stems"        , "^(young (stems|shoots)|innovations)\\b"                                                                                                                                                                   , "habit"          ,
  "stems"              , "^(stems?|axial parts)\\b"                                                                                                                                                                                 , "habit"          ,
  "all parts"          , "^all parts\\b|^indumentum\\b"                                                                                                                                                                             , "habit"          ,
  "sap"                , "\\bsap\\b|haustoria"                                                                                                                                                                                      , "stems"          ,
  "twigs"              , "^(ultimate )?branch(es)?\\b"                                                                                                                                                                              , "stems"          ,
  "young twigs"        , "^(young (branches|ones)|innovations)\\b"                                                                                                                                                                  , "stems"          ,
  "older twigs"        , "^older\\b"                                                                                                                                                                                                , "stems"          ,
  "stem nodes"         , "^or nodes\\b"                                                                                                                                                                                             , "stems"          ,
  "young twigs"        , "^young branches\\b"                                                                                                                                                                                       , "twigs"          ,
  "older twigs"        , "^older\\b"                                                                                                                                                                                                , "twigs"          ,
  "inner bark"         , "^inner bark\\b"                                                                                                                                                                                           , "twigs"          ,
  "outer bark"         , "^outer bark\\b"                                                                                                                                                                                           , "twigs"          ,
  "petiole"            , "^petioles?\\b"                                                                                                                                                                                            , "leaves"         ,
  "leaf glands"        , "\\bglands\\b"                                                                                                                                                                                             , "leaves"         ,
  "upper surface"      , "^upper (side|surface)\\b"                                                                                                                                                                                 , "leaves"         ,
  "lower surface"      , "^(underside|undersurface|(lower|abaxial) (side|surface)|leaves underneath)\\b"                                                                                                                            , "leaves"         ,
  "upper leaves"       , "^upper leaves\\b"                                                                                                                                                                                         , "leaves"         ,
  "midrib"             , "^mid(rib|vein)\\b"                                                                                                                                                                                        , "leaves"         ,
  "lateral veins"      , "^((all|with \\d.*|lower and middle pair|lower pair).*|lateral )veins?\\b|^lower (and|pair)\\b"                                                                                                            , "leaves"         ,
  "venation"           , "^(intercostal|venation|veins)\\b|venation (pedate|reticulate)"                                                                                                                                            , "leaves"         ,
  "leaf lobes"         , "^((middle|lateral|basal|lowermost) (lobes?|segments?|ones)|lobes|segments|the lowermost)\\b"                                                                                                              , "leaves"         ,
  "leaf lobes"         , "^with [\\d()–]* pairs of filiform segments"                                                                                                                                                               , "leaves"         ,
  "trichomes"          , "^the trichomes\\b"                                                                                                                                                                                        , "leaves"         ,
  "young leaves"       , "^young leaves\\b"                                                                                                                                                                                         , "leaves"         ,
  "base"               , "^((both|two) ends|base)\\b"                                                                                                                                                                               , "leaves"         ,
  "margin"             , "^margins?\\b"                                                                                                                                                                                             , "leaves"         ,
  "apex"               , "^apex\\b|^long attenuate"                                                                                                                                                                                 , "leaves"         ,
  "leaves"             , "^(laminas?|both sides)\\b"                                                                                                                                                                                , "leaves"         ,
  "peduncle"           , "^peduncles?\\b"                                                                                                                                                                                           , "inflorescences" ,
  "pedicels"           , "^(ultimate )?pedicels?\\b"                                                                                                                                                                                , "inflorescences" ,
  "bracteoles"         , "^((ultimate )?bracteoles?|bracts and bracteoles)\\b"                                                                                                                                                      , "inflorescences" ,
  "outer bracts"       , "^outer bracts?\\b"                                                                                                                                                                                        , "inflorescences" ,
  "inner bracts"       , "^(inner|upper) bracts?\\b"                                                                                                                                                                                , "inflorescences" ,
  "bracts"             , "^((lower|basal|inflorescence) )?bracts?\\b"                                                                                                                                                               , "inflorescences" ,
  "bud"                , "^flower buds\\b"                                                                                                                                                                                          , "inflorescences" ,
  "inflorescence axis" , "^(primary|secondary|tertiary|axes|very short branches|umbellately)\\b"                                                                                                                                    , "inflorescences" ,
  "bracts"             , "^(protruding beyond )?bracts\\b"                                                                                                                                                                          , "flowers"        ,
  "peduncle"           , "^peduncles?\\b"                                                                                                                                                                                           , "flowers"        ,
  "pedicels"           , "^pedicels?\\b"                                                                                                                                                                                            , "flowers"        ,
  "bud"                , "^buds?\\b"                                                                                                                                                                                                , "flowers"        ,
  "flower part"        , "^(outer|inner) surface\\b"                                                                                                                                                                                , "flowers"        ,
  "outer sepals"       , "^((two|three|[23]) )?outer\\b"                                                                                                                                                                            , "flowers"        ,
  "inner sepals"       , "^((two|three|[23]) )?inner\\b"                                                                                                                                                                            , "flowers"        ,
  "other sepal"        , "^(middle sepal|sepal \\d|sepals \\d and|one margin of)\\b"                                                                                                                                                , "flowers"        ,
  "sepals"             , "^((all|fruiting) )?sepals?\\b|^calyx\\b"                                                                                                                                                                  , "flowers"        ,
  "corolla scales"     , "\\bscales?\\b"                                                                                                                                                                                            , "flowers"        ,
  "corolla lobules"    , "^(corolla |lateral |each lobe again )?.{0,2}lobul(es?|ate)\\b"                                                                                                                                            , "flowers"        ,
  "midpetaline bands"  , "\\bmidpetaline bands?\\b(?!, brownish)|^limb with 5 dark"                                                                                                                                                 , "flowers"        ,
  "corolla tube"       , "^(corolla )?tube\\b|^upper tube\\b|^sometimes tube"                                                                                                                                                       , "flowers"        ,
  "corolla lobes"      , "^(the |corolla )?lobes?\\b"                                                                                                                                                                               , "flowers"        ,
  "corolla limb"       , "^limb\\b"                                                                                                                                                                                                 , "flowers"        ,
  "corolla centre"     , "^((cent(re|er)|with an? (paler|darker) centre))\\b"                                                                                                                                                       , "flowers"        ,
  "corolla part"       , "^(rest of|the connecting|corolla otherwise|yellow inside|rose-pink inside|darker)\\b"                                                                                                                     , "flowers"        ,
  "corolla"            , "^corolla\\b"                                                                                                                                                                                              , "flowers"        ,
  "filaments"          , "^((upper )?filaments?|flattened portion|free and fil)\\b"                                                                                                                                                 , "flowers"        ,
  "anthers"            , "^anthers?\\b"                                                                                                                                                                                             , "flowers"        ,
  "stamens"            , "^stamens?\\b"                                                                                                                                                                                             , "flowers"        ,
  "pollen"             , "^pollen\\b|^apertures\\b"                                                                                                                                                                                 , "flowers"        ,
  "nectary"            , "^nectary\\b"                                                                                                                                                                                              , "flowers"        ,
  "pistil"             , "^pistil\\b"                                                                                                                                                                                               , "flowers"        ,
  "ovules"             , "^ovules\\b"                                                                                                                                                                                               , "flowers"        ,
  "stigma"             , "^stigmas?\\b"                                                                                                                                                                                             , "flowers"        ,
  "style"              , "^(each )?styles?\\b|^style\\(s\\)"                                                                                                                                                                        , "flowers"        ,
  "ovary"              , "^ovary\\b"                                                                                                                                                                                                , "flowers"        ,
  "flower part"        , paste0("^(apex|margins?|base|bases|(upper|exposed) margins?|outside|inside|mucro|", "longitudinal|hairs|both margins|attachment|which|of which|basally|", "with [a-z]+ margins?|apically|at the apex)\\b") , "flowers"        ,
  "flowers"            , "^flowers?\\b"                                                                                                                                                                                             , "flowers"        ,
  "fruiting pedicel"   , "^pedicels?\\b"                                                                                                                                                                                            , "fruits"         ,
  "fruiting calyx"     , "calyx|sepals|nectary|^subtended|^enclosed|capped"                                                                                                                                                         , "fruits"         ,
  "exocarp"            , "^(exocarp|outer wall|pericarp)\\b"                                                                                                                                                                        , "fruits"         ,
  "mesocarp"           , "^(mesocarp|inside)\\b"                                                                                                                                                                                    , "fruits"         ,
  "fruit valves"       , "^(the 4 )?valves?\\b"                                                                                                                                                                                     , "fruits"         ,
  "fruit septa"        , "^septa\\b"                                                                                                                                                                                                , "fruits"         ,
  "fruit opening"      , "interstylar|^upper portion|^separating|^which shatters"                                                                                                                                                   , "fruits"         ,
  "fruit base"         , "^(base|tapering|obtuse at|both ends)\\b"                                                                                                                                                                  , "fruits"         ,
  "fruit apex"         , "^apex\\b"                                                                                                                                                                                                 , "fruits"         ,
  "fruits"             , "^(fruits?|berry|capsule)\\b"                                                                                                                                                                              , "fruits"         ,
  "seed margin"        , "^(margins?|edges|sides|abaxial edges)\\b|on margins$|^with longer hairs"                                                                                                                                  , "seeds"          ,
  "hilum"              , "\\bhilum\\b"                                                                                                                                                                                              , "seeds"          ,
  "cotyledons"         , "^(cotyledons?|embryo)\\b"                                                                                                                                                                                 , "seeds"          ,
  "seed apex"          , "^apex\\b"                                                                                                                                                                                                 , "seeds"          ,
  "seeds"              , "^seeds?\\b"                                                                                                                                                                                               , "seeds"
)
# these chunks do not carry over to the next one
no_carry <- c(
  "flower part",
  "corolla part",
  "leaf glands",
  "sap",
  "stem nodes",
  "trichomes",
  "upper leaves",
  "fruit base",
  "fruit apex",
  "fruit opening",
  "seed margin",
  "hilum",
  "seed apex"
)
plain_colour_re <- paste0(
  "^(pure |pale |bright |deep |dark |waxy )*(white|whitish|pink|pinkish|",
  "purple|purplish|yellow|yellowish|rose-pink|red|blue|lilac)\\b"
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
      cur <- coalesce(flora_match_organ(chunks[1], parts), s_org)
      p_org <- cur
      prev <- s_org
      organs <- character(length(chunks))
      for (ci in seq_along(chunks)) {
        lx <- str_to_lower(chunks[ci])
        c_org <- flora_match_organ(chunks[ci], parts)
        if (!is.na(c_org)) {
          if (cur %notin% no_carry) {
            prev <- cur
          }
          cur <- c_org
          if (
            p_org == "petiole" &&
              cur %in% c("base", "margin", "apex") &&
              prev == "petiole"
          ) {
            cur <- "petiole"
          }
        } else if (cur %in% no_carry && ci > 1) {
          cur <- if (prev %in% no_carry) s_org else prev
        } else if (
          s_org == "leaves" &&
            cur %in% c("base", "apex", "margin") &&
            str_detect(
              lx,
              paste0(hair_re, "|coriaceous|chartaceous|succulent|", size_re)
            )
        ) {
          # back to the whole blade
          cur <- "leaves"
        } else if (cur == "corolla limb" && str_detect(lx, plain_colour_re)) {
          # "limb 5-angled, white": the corolla
          cur <- "corolla"
        }
        organs[ci] <- cur
      }
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = s_org,
        organ = organs,
        piece_text = pieces[pi],
        text = chunks
      )
    })
  })
}

# Joins the chunks of one list again: "apex obtuse, truncate or emarginate"
# is one statement. Chunks with a size or hairs stay apart. In organs with
# several characters only a chunk that opens with "or" or a commonness word is
# joined to the one before it.
join_all <- c("base", "apex", "margin", "leaves", "corolla")
join_or <- c("habit", "stems", "inflorescences", "fruits", "seeds", "exocarp")
join_lists <- function(cl) {
  lx <- str_to_lower(cl$text)
  own <- str_detect(
    lx,
    paste0(
      size_re,
      "|",
      hair_re,
      "|inside|outside|centre|\\bdr(y|ying|ied)\\b|above|beneath|coriaceous|",
      "chartaceous|leathery|fleshy|succulent|aging|fading|in fruit|\\bwith\\b|",
      "typically axillary"
    )
  )
  starts_or <- str_detect(
    lx,
    paste0("^(or|to|and|less often) |^", flora_qual_re)
  )
  same <- cl$organ == lag(cl$organ, default = "") &
    cl$piece == lag(cl$piece, default = 0L) &
    cl$sentence == lag(cl$sentence, default = 0L) &
    !own &
    !lag(own, default = TRUE)
  joined <- same &
    (cl$organ %in% join_all | cl$organ %in% join_or & starts_or)
  cl |>
    mutate(run = cumsum(!joined)) |>
    summarise(
      text = paste(text, collapse = ", "),
      across(-text, first),
      .by = run
    ) |>
    select(-run)
}

# ---- hairs --------------------------------------------------------------------

age_re <- paste0(
  "glabrescent|glabrate|\\byoung\\b|\\blater\\b|\\bearly\\b|older|at first|",
  "\\bsoon\\b|becoming"
)
# "glabrous", "hairy", "glabrous hairy" (alternatives), "age" or NA
hair_state <- function(x) {
  lx <- str_to_lower(x) |>
    str_remove_all("\\b(or nearly so|almost|nearly|more-or-less) ?") |>
    # hairs on the midrib of a glabrous blade
    str_remove_all(
      paste0(
        " (except (for )?the strigose midrib|or few hairs along midrib|",
        "or slightly hairy on the midrib|along midvein)"
      )
    ) |>
    str_replace("without hairs", "glabrous")
  alt <- str_split_1(lx, ", |\\b(?=(?:or|to)\\b)")
  glab <- str_detect(alt, "glabrous")
  hairy <- str_detect(alt, hair_re) & !glab
  if (str_detect(lx, age_re)) {
    "age"
  } else if (any(glab) && any(hairy)) {
    "glabrous hairy"
  } else if (any(glab)) {
    "glabrous"
  } else if (any(hairy)) {
    "hairy"
  } else {
    NA_character_
  }
}
hair_word <- function(raw, state) {
  words <- str_extract_all(
    str_to_lower(raw),
    paste0(
      "[a-z-]*(glabrous|tomentos|tomentose|tomentellous|pubescen|puberul|",
      "velutin|hispid|hirtellous|hirsut|strigos|strigill|sericeous|villous|",
      "woolly|pilos|hair|velvety)[a-z]*"
    )
  )[[1]]
  glab <- str_detect(words, "glabrous")
  c(
    if (str_detect(state, "glabrous")) first(words[glab]),
    if (str_detect(state, "hairy")) first(c(words[!glab], "hairy"))
  ) |>
    paste(collapse = " ")
}
# One state per organ from all its hair clauses: none when they disagree or
# change with age.
hair_rows <- function(trait, x, state = NULL, levels = NULL, notes = NA) {
  state <- state %||%
    {
      s <- unique(na.omit(map_chr(x, hair_state)))
      if (length(s) == 1 && s != "age") s else NA_character_
    }
  if (is.na(state)) {
    return(NULL)
  }
  raw <- paste(x, collapse = ", ")
  flora_row(
    trait,
    hair_word(raw, state),
    if (is.null(levels)) state else str_replace(state, "hairy", levels),
    raw = raw,
    notes = as.character(notes)
  )
}

# State of the leaf from its surfaces: hairy when one is always hairy,
# glabrous when both are; with alternatives on one surface and nothing hairy on
# the other, both states. None when a surface changes with age (user rule).
leaf_hair_state <- function(cl) {
  st <- map_chr(cl$text, hair_state)
  lx <- str_to_lower(cl$text)
  side <- case_when(
    str_detect(lx, "above and beneath|both (sides|surfaces)") ~ "both",
    cl$organ == "upper surface" |
      str_detect(lx, "\\babove$|above or\\b|adaxially|^glabrous above") ~
      "upper",
    cl$organ == "lower surface" |
      str_detect(lx, "beneath|underneath|abaxial") ~
      "lower",
    TRUE ~ "both"
  )
  ok <- !is.na(st)
  st <- st[ok]
  side <- side[ok]
  if (!length(st) || any(st == "age")) {
    NA_character_
  } else if (any(st == "hairy")) {
    "hairy"
  } else if (any(side == "both") || all(c("upper", "lower") %in% side)) {
    if (any(st == "glabrous hairy")) "glabrous hairy" else "glabrous"
  } else {
    NA_character_
  }
}

# Adds the hair rows to the clause table of one description; the row goes with
# the first hair clause of the organ, the others count as scored.
all_parts_note <- "Stated for all parts of the plant."
add_hairs <- function(cl, block) {
  cl$used <- FALSE
  lx <- str_to_lower(cl$text)
  is_hair <- str_detect(lx, hair_re) &
    !str_detect(lx, "\\bdr(y|ying|ied)\\b|scurf")
  put <- \(cl, i, rows) {
    if (!is.null(rows) && length(i)) {
      cl$rows[[i[1]]] <- bind_rows(cl$rows[[i[1]]], rows)
      cl$used[i] <- TRUE
    }
    cl
  }
  whole <- which(
    cl$sent_organ == "habit" &
      is_hair &
      (cl$organ == "all parts" | str_detect(lx, "^(entirely )?glabrous$"))
  )
  stem <- which(cl$organ %in% c("stems", "twigs") & is_hair)
  leaf <- which(
    cl$organ %in%
      c("leaves", "upper surface", "lower surface") &
      cl$sent_organ == "leaves" &
      is_hair &
      !str_detect(lx, "^glabrescent on|\\bbullate\\b")
  )
  leaf_state <- leaf_hair_state(cl[leaf, ])
  # "all parts" gives way to what is said of the organ itself
  if (length(whole)) {
    st <- hair_state(cl$text[whole[1]])
    if (st %in% c("glabrous", "hairy", "glabrous hairy")) {
      w <- cl$text[whole[1]]
      if (!length(stem)) {
        cl <- put(
          cl,
          whole,
          hair_rows("stem_hairs", w, st, notes = all_parts_note)
        )
      }
      if (!length(leaf)) {
        cl <- put(
          cl,
          whole,
          hair_rows("leaf_hairs_adult_leaves", w, st, notes = all_parts_note)
        )
      }
    }
  }
  if (length(stem)) {
    cl <- put(cl, stem, hair_rows("stem_hairs", cl$text[stem]))
  }
  if (length(leaf) && !is.na(leaf_state)) {
    cl <- put(
      cl,
      leaf,
      hair_rows("leaf_hairs_adult_leaves", cl$text[leaf], leaf_state)
    )
  }
  fruit <- which(
    cl$organ %in%
      c("fruits", "exocarp") &
      is_hair &
      !str_detect(lx, "\\bapically\\b|near apex")
  )
  if (length(fruit)) {
    cl <- put(cl, fruit, hair_rows("fruit_surface_hairs", cl$text[fruit]))
  }
  seed <- which(
    cl$organ == "seeds" & is_hair & !str_detect(lx, "margin|along|edges")
  )
  if (length(seed)) {
    cl <- put(
      cl,
      seed,
      hair_rows("seed_surface_hairs", cl$text[seed], levels = "hairs")
    )
  }
  cl
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
num_rows <- flora_value_rows
count_rows <- flora_count_rows
dim_rows <- \(traits3, x, em = NA_character_) {
  flora_dim_rows(traits3, x, \(y) flora_grab_dims(y, rng), em)
}
mut <- \(r, ...) if (is.null(r)) NULL else mutate(r, ...)
cat_rows <- \(trait, x, em = NA_character_, raw = x) {
  mut(
    flora_cat_rows(trait, flora_drop_asides(x), dict, em),
    trait_value_raw = raw
  )
}
add_note <- \(r, n) {
  mut(r, notes = str_squish(paste(coalesce(notes, ""), n)))
}

# Growth form from the habit clause: woody and herbaceous climbers have their
# own levels, and the general one is kept only when neither is stated.
growth_form <- function(lx, block, raw) {
  terms <- c(
    climber_woody = paste0(
      "\\blianas?\\b|\\bwoody\\b[a-z, -]*\\b(climbers?|twiners?)\\b|",
      "^twiners, woody"
    ),
    climber_herbaceous = paste0(
      "\\bvine\\b|\\bherbaceous\\b[a-z, -]*\\b(climbers?|twiners?|creepers?)|",
      "\\btwin(ing|ers?)\\b[a-z, ]*\\bherb(s|aceous)?\\b"
    ),
    climber = "\\bclimbers?\\b|\\bcreepers?\\b|\\bscramblers?\\b|\\btwiners?\\b",
    subshrub = "\\bsub-?shrubs?\\b|\\bundershrubs?\\b",
    shrub = "(?<!sub-?|under)\\bshrubs?\\b",
    tree = "\\btree(s|lets?)?\\b",
    herb = "\\bherbs?\\b"
  )
  alts <- str_split_1(lx, "(?<=[a-z]), (?=(less often|rarely))")
  d <- map_dfr(alts, \(a) {
    hit <- names(terms)[str_detect(a, terms)]
    if (any(str_detect(hit, "climber_"))) {
      hit <- setdiff(hit, "climber")
    }
    if ("climber_herbaceous" %in% hit && !str_detect(a, "prostrate|creeping")) {
      hit <- setdiff(hit, "herb")
    }
    if (block %in% twining_herbs && "herb" %in% hit) {
      hit <- union("climber_herbaceous", hit)
    }
    if (!length(hit)) {
      return(NULL)
    }
    if (block %in% names(ground_creepers)) {
      hit <- "herb"
    }
    tibble(
      level = paste(hit, collapse = " "),
      cq = str_match(a, "^(rarely|less often)")[, 2],
      value = str_squish(str_remove(a, "^(rarely|less often) "))
    )
  })
  if (!nrow(d)) {
    return(NULL)
  }
  if (!all(is.na(d$cq))) {
    d$cq <- coalesce(d$cq, "usually")
  }
  words <- str_extract_all(
    d$value,
    paste0(
      "\\b(woody|herbaceous|twining|prostrate|scandent|climbing|vine|lianas?|",
      "herbs?|sub-?shrubs?|undershrubs?|shrubs?|trees?|treelets?|climbers?|",
      "twiners?|creepers?|creeping|scramblers?)\\b"
    )
  )
  row(
    "plant_growth_form",
    str_replace(
      map_chr(words, \(w) paste(unique(w), collapse = " ")),
      "^herbs?$",
      # the same word is climber_herbaceous + herb in genera that twine
      if (block %in% twining_herbs) "herb, twining or trailing" else "herb"
    ),
    d$level,
    cq = d$cq,
    raw = raw,
    notes = case_when(
      block %in% names(ground_creepers) ~
        paste0(
          "Source says 'creeper', scored as herb, not climber: ",
          ground_creepers[block],
          " (user, 2026-12-31; Staples_2015 question 8)."
        ),
      str_detect(lx, "creeper") ~
        "Source says 'creeper', scored as climber (user, 2026-12-28).",
      block %in% twining_herbs ~
        "The stems twine or trail (Staples_2015 question 5)."
    )
  )
}
# herbs whose stems are said to twine in another clause
twining_herbs <- c(
  "Aniseia",
  "Cuscuta",
  "Hewittia",
  "Hewittia malabarica",
  "Ipomoea indica",
  "Ipomoea sagittifolia",
  "Xenostegia",
  "Xenostegia tridentata"
)
# creepers that run along the ground and seldom climb: herbs, with the reason
ground_creepers <- c(
  "Ipomoea aquatica" = paste(
    "the stems are 'floating or prostrate and rooting at nodes',",
    "and no climbing is stated"
  ),
  "Ipomoea imperati" = paste(
    "the stems are 'rooting at nodes', and no climbing is stated"
  ),
  "Ipomoea littoralis" = paste(
    "the stems are 'prostrate, rooting at nodes, or tips twining',",
    "so at most the tips climb"
  ),
  "Ipomoea pes-caprae" = paste(
    "the stems are 'prostrate, sometimes twining, rooting at nodes',",
    "so it seldom climbs"
  ),
  "Merremia hirta" = paste(
    "the stems are 'rooting' with 'tips twining', so at most the tips climb"
  )
)
# plants that trail on the ground: stem lengths are no climbing height
trailing <- c(
  "Evolvulus nummularius",
  "Ipomoea imperati",
  "Ipomoea pes-caprae",
  "Merremia hirta"
)
self_standing <- c("Erycibe albida", "Ipomoea carnea")

# Sizes with a doubtful unit or number (question 1)
doubtful <- tribble(
  ~block                   , ~organ           , ~re               ,
  "Argyreia lamii"         , "seeds"          , "\\?"             ,
  "Argyreia roseopurpurea" , "seeds"          , "\\?"             ,
  "Erycibe leucoxyloides"  , "seeds"          , "5–7 × 2–3 cm"    ,
  "Erycibe magnifica"      , "inflorescences" , "\\(2–4\\)–13"    ,
  # the acumen
  "Erycibe strigosa"       , "leaves"         , "^1\\.4–1\\.6 cm" ,
  "Erycibe sapotacea"      , "petiole"        , "mm thick"        ,
  "Erycibe stapfiana"      , "inflorescences" , "6\\.5 mm"        ,
  "Ipomoea cairica"        , "leaf lobes"     , "3–55"
)
is_doubtful <- function(block, organ, text) {
  any(
    doubtful$block == block &
      doubtful$organ == organ &
      str_detect(text, doubtful$re)
  )
}
bud_only <- c("Erycibe sapotacea", "Erycibe strigosa")

# A size of another part or stage than the organ of its clause
other_size_re <- paste0(
  "in fruit|inserted|insertion|above (the )?(corolla )?base|\\bacumen\\b|",
  "\\bhairs\\b|\\bmucro\\b|\\bawn\\b|glabrous margin|thick$|wide\\b|",
  "coherent|equalling|c\\. half|near base"
)

score_chunk <- function(cl, block, rank) {
  x <- cl$text
  lx <- str_to_lower(flora_drop_asides(x))
  organ <- cl$organ
  acc <- flora_collector()
  add <- acc$add
  dry <- str_detect(lx, "\\bdr(y|ying|ied)\\b(?! or sometimes)")
  if (
    block %in%
      unnamed ||
      dry ||
      cl$sent_organ == "comparison" ||
      is_doubtful(block, organ, x)
  ) {
    return(NULL)
  }
  # the clause without the organ noun it opens with
  core <- str_remove(
    lx,
    paste0(
      "^(leaves|laminas?|petioles?|inflorescences?|peduncles?|pedicels?|",
      "flowers?|corolla|fruits?|berry|capsule|seeds?|stems?|exocarp|limb) "
    )
  )
  has_size <- str_detect(lx, size_re)
  dims <- \(tr, em = NA_character_) {
    if (!str_detect(lx, "in fruit")) add(dim_rows(tr, x, em))
  }
  # a length: "2–5 cm long", or the size alone ("petiole 2–5 cm")
  len <- \(trait, em = NA_character_, key = "(long|tall)") {
    if (!has_size || !is.null(flora_grab_dims(x, rng))) {
      return(NULL)
    }
    long <- if (str_detect(lx, "lengthening in fruit|or absent$")) {
      NA_character_
    } else {
      flora_grab(x, key, rng)
    }
    if (!is.na(long)) {
      if (!str_detect(lx, str_remove(other_size_re, "\\|thick.*wide.."))) {
        add(num_rows(trait, str_remove(long, " [a-z]+$"), em, cq_text = x))
      }
      return(NULL)
    }
    y <- flora_drop_asides(x) |>
      str_remove(" (or absent|lengthening in fruit)$") |>
      str_squish()
    bare <- str_extract(y, paste0(rng, unit_re, "( long)?$")) |>
      str_remove(" long$")
    if (!is.na(bare) && !str_detect(str_to_lower(y), other_size_re)) {
      add(num_rows(trait, bare, em, notes = bare_note, cq_text = x))
    }
  }
  wid <- \(trait, key, em = NA_character_, notes = NA_character_) {
    y <- str_replace(x, " in diameter", " diameter")
    g <- if (is.null(flora_grab_dims(y, rng))) flora_grab(y, key, rng) else NA
    if (!is.na(g)) {
      add(num_rows(trait, str_remove(g, " [a-z]+$"), em, notes, cq_text = x))
    }
  }
  cats <- \(tr, y = core, em = NA_character_) {
    if (!is.na(y)) {
      walk(tr, \(t) add(cat_rows(t, y, em, raw = x)))
    }
  }
  flower_count <- \() {
    v <- str_match(lx, paste0("(?<![\\d–(×.] ?)(", cnt, ")-flowered\\b"))[, 2]
    if (!is.na(v) && !has_size) {
      add(count_rows("flowers_per_inflorescence", x, v))
    }
  }
  merism <- \(n) {
    if (!is.na(n)) {
      add(mut(
        count_rows("flower_perianth_merism", x, n),
        value_type = if (str_detect(n, "–")) value_type else "mean"
      ))
    }
  }
  height <- \() {
    y <- str_replace(x, "to more than (\\d+ m)", "to \\1")
    g <- str_extract(y, paste0(rng, "\\s?(m|cm)\\b"))
    if (is.na(g) || str_detect(lx, "diameter")) {
      return(NULL)
    }
    lower <- str_detect(lx, "more than|or more")
    note <- if (lower) {
      "The source says 'or more': a lower bound."
    } else {
      NA_character_
    }
    if (block %in% trailing) {
      add(num_rows("stem_length", g, notes = note, cq_text = "-"))
    } else if (block %in% self_standing) {
      add(num_rows(
        "plant_height",
        g,
        em = if (organ == "stems") "stem" else NA,
        cq_text = x
      ))
    } else if (rank %notin% c("family", "genus")) {
      if (str_detect(lx, "\\blong\\b")) {
        note <- str_squish(paste(
          coalesce(note, ""),
          "Climber length ('m long') scored as plant_height_climbing_plant."
        ))
      }
      add(num_rows(
        "plant_height_climbing_plant",
        g,
        notes = note,
        cq_text = "-"
      ))
    }
  }
  stem_habit <- \() {
    if (str_detect(lx, "\\btips? twining|twining or not")) {
      return(NULL)
    }
    twines <- str_detect(lx, "\\btwin(ing|ers?)\\b") &&
      !str_detect(lx, "never twining")
    # Ipomoea: "Stems usually twining" speaks for the genus
    if (twines && !(block == "Ipomoea" && organ == "habit")) {
      add(mut(
        row(
          "plant_climbing_mechanism",
          str_extract(lx, "\\btwin(ing|ers?)\\b"),
          "twining",
          cq = str_match(
            lx,
            paste0(flora_qual_re, " twin")
          )[, 2],
          raw = x
        )
      ))
    }
    if (str_detect(lx, "\\bhairs\\b") || str_detect(lx, hair_re)) {
      return(NULL)
    }
    y <- lx
    if (str_detect(y, "prostrate") && str_detect(cl$near, "rooting at nodes")) {
      if (
        !str_detect(cl$near, "occasionally rooting|sometimes rooting|not root")
      ) {
        y <- str_replace(y, "prostrate", "creeping")
      }
    }
    lev <- c(
      twining = "climbing",
      creeping = "creeping",
      prostrate = "prostrate",
      floating = "floating",
      erect = "erect",
      # "Stems 10–15 m tall, spreading" describes climbers of Argyreia
      if (block == "Evolvulus") c(spreading = "spreading")
    )
    if (block == "Convolvulaceae") {
      # "less often prostrate, ascending or erect"
      y <- str_replace(y, "^ascending or erect", "less often erect")
    }
    found <- lev[str_detect(y, paste0("\\b", names(lev), "\\b"))]
    if (
      !length(setdiff(found, "climbing")) ||
        cl$sent_organ == "habit" &&
          str_detect(y, "creepers?|erect (shrub|under|sub)")
    ) {
      found <- if (str_detect(y, "^erect shrub")) lev["erect"] else character()
    }
    if (length(found)) {
      alts <- str_split_1(
        y,
        ", (?=less often|rarely|sometimes)| or (?=sometimes)"
      )
      d <- map_dfr(alts, \(a) {
        f <- found[str_detect(a, paste0("\\b", names(found), "\\b"))]
        if (!length(f)) {
          return(NULL)
        }
        f <- f[order(str_locate(a, names(f))[, 1])]
        tibble(
          value = paste(names(f), collapse = " "),
          level = paste(f, collapse = " "),
          cq = str_match(a, "\\b(usually|less often|rarely|sometimes)\\b")[, 2]
        )
      })
      add(row(
        "stem_growth_habit",
        d$value,
        d$level,
        cq = if (nrow(d) > 1) coalesce(d$cq, "usually") else d$cq,
        raw = x,
        notes = if ("creeping" %in% found) {
          "Prostrate and rooting at the nodes."
        } else {
          NA_character_
        }
      ))
    }
  }
  # colours of the ground, not of the inside, a tinge or a part
  flower_colour <- \(em = NA_character_) {
    y <- core |>
      str_remove("^rarely almost ") |>
      str_remove_all(
        paste0(
          " with (an? )?(dark|deep|pale|pink|yellow|white|green)[a-z -]*",
          "(centre|star|tinges?|tube|streaks|bands).*$"
        )
      ) |>
      str_remove(" with (sometimes )?.*$") |>
      str_remove(" outside$") |>
      str_remove(" or tinged pink$") |>
      str_replace("^almost white", "white")
    if (str_detect(core, "^rarely almost white")) {
      y <- "rarely white"
    }
    if (
      !str_detect(
        y,
        paste0(
          size_re,
          "|inside|centre|tinged?\\b|gland|aging|fading|flaring|base|",
          "darker|variously colou?red|",
          hair_re
        )
      )
    ) {
      cats("flower_colour", y, em)
    }
  }
  switch(
    organ,
    habit = {
      add(growth_form(str_remove(lx, "\\b(to|c\\.) \\d.*$"), block, x))
      cats("life_history")
      if (rank == "genus" && block == "Cuscuta") {
        add(row(
          "parasitic",
          "parasitic, stems with haustoria",
          "stem_parasitic",
          raw = x,
          notes = "Stems twine and attach to the host with haustoria."
        ))
      }
      height()
      stem_habit()
    },
    roots = {
      if (str_detect(lx, "tuberous")) {
        add(row("storage_organ", "tuberous", "root_tuber", raw = x))
      }
      if (str_detect(lx, "fleshy")) {
        add(row("root_system_type", "fleshy", "fleshy_roots", raw = x))
      }
    },
    stems = ,
    twigs = {
      if (str_detect(lx, "^stipules absent")) {
        add(row(
          "leaf_stipule_presence",
          "stipules absent",
          "stipule_absent",
          raw = x
        ))
      }
      height()
      stem_habit()
      if (!has_size) {
        cats(
          "stem_shape",
          lx,
          if (organ == "twigs") "twigs" else NA_character_
        )
      }
    },
    `outer bark` = cats("bark_colour", lx, "outer bark"),
    leaves = {
      em <- if (cl$sent_organ == "leaves" && !is.na(cl$leaf_kind)) {
        cl$leaf_kind
      } else {
        NA_character_
      }
      dims(c("leaf_length", "leaf_width"), em)
      len("leaf_length", em)
      if (!has_size) {
        if (str_detect(lx, "lobed|divided|parted")) {
          # Merremia dissecta: the segments are lobed again
          y <- str_remove(core, "(?<=to base) into .*$")
          cats("leaf_lobation", y)
          cats("leaf_lamina_division", y)
        } else if (core == "entire" || core == "lamina entire") {
          cats("leaf_margin")
        }
        # lobed to the base is still a simple leaf
        if (!str_detect(lx, "parted|divided")) {
          cats("leaf_compoundness")
        }
        cats(c("leaf_phyllotaxis", "leaf_arrangement", "leaf_petiole_presence"))
        if (!str_detect(core, "lobed|angled|base|vein")) {
          cats("leaf_shape", str_remove(core, " in outline.*$"), em)
        } else if (str_detect(core, "in outline")) {
          cats("leaf_shape", str_remove(core, " in outline.*$"), em)
        }
        if (!str_detect(core, "gland|\\bdots\\b|punctate|surface")) {
          cats("leaf_constitution")
        }
        side <- if (str_detect(core, ", paler underneath$")) {
          NA_character_
        } else if (str_detect(core, "above")) {
          "upper surface"
        } else if (str_detect(core, "beneath|underneath")) {
          "lower surface"
        } else {
          NA_character_
        }
        if (!str_detect(core, hair_re) || str_detect(core, "glossy")) {
          cats("leaf_surface_reflectivity", em = side)
        }
        if (str_detect(core, "green|light brown")) {
          cats("leaf_surface_colour", em = side)
        }
      }
    },
    `lower surface` = ,
    `upper surface` = if (!has_size && !str_detect(lx, "drying|not shining")) {
      cats("leaf_surface_reflectivity", em = organ)
    },
    margin = {
      cats("leaf_margin")
      if (str_detect(lx, "lobed")) {
        cats("leaf_lobation")
      }
      cats("leaf_margin_posture")
    },
    base = cats("leaf_base_shape", str_remove(lx, " with .*$")),
    apex = if (!has_size) {
      # "acuminate to cuspidate with a narrow, acute, mucronulate acumen"
      if (!str_detect(lx, "acumen$|point$") || str_detect(lx, "^apex")) {
        cats("leaf_apex_shape", str_remove(lx, " with .*$"))
      }
    },
    petiole = {
      len("petiole_length")
      wid("petiole_width", "thick", notes = "Thickness of a terete petiole.")
      if (str_detect(lx, "or absent$")) {
        add(row(
          "leaf_petiole_presence",
          "petiole absent",
          "petiole_present petiole_absent",
          raw = x
        ))
      }
    },
    `lateral veins` = if (
      str_detect(lx, "to form an? (looped )?intramarginal vein") &&
        !str_detect(lx, "sometimes")
    ) {
      add(row(
        "leaf_intramarginal_vein",
        "looped intramarginal vein",
        "intramarginal_vein_present",
        raw = x
      ))
    },
    inflorescences = {
      y <- core |>
        str_remove("\\bsolitary( or(?= (in|sometimes))|(?=, racemose))") |>
        str_remove("\\btogether.*$")
      if (!str_detect(y, "^solitary$|\\bor in glomerules\\b")) {
        cats("inflorescence_type", y)
      } else {
        cats("inflorescence_type", str_extract(y, "axillary|terminal"))
      }
      len("inflorescence_length")
      wid("inflorescence_diameter", "diameter")
      flower_count()
    },
    peduncle = {
      len("inflorescence_peduncle_length")
      flower_count()
      if (!has_size) {
        cats("inflorescence_type", str_replace(core, "cymosely", "cymose"))
      }
    },
    pedicels = len("pedicel_length"),
    bracts = ,
    `outer bracts` = {
      em <- if (organ == "bracts") NA_character_ else organ
      if (!str_detect(lx, "^(lower|basal)")) {
        dims(c("flower_bract_length", "flower_bract_width"), em)
        len("flower_bract_length", em)
      }
    },
    bracteoles = {
      if (!str_detect(cl$near, "in fruit") || !str_detect(lx, "cm")) {
        dims(c("flower_bracteole_length", "flower_bracteole_width"))
        len("flower_bracteole_length")
      }
    },
    bud = wid(
      "bud_width",
      "diameter",
      "flower bud",
      "Diameter scored as bud_width."
    ),
    flowers = {
      cats(c(
        "flower_opening_time",
        "flower_structural_sex_type",
        "flower_scent_production"
      ))
      if (!str_detect(lx, "weakly zygomorphic")) {
        cats("flower_perianth_symmetry")
      }
      if (str_detect(lx, "\\berect\\b")) {
        add(row("flower_orientation", "erect", "up", raw = x))
      }
      cats("inflorescence_type")
      m <- str_match(lx, "\\b(4- or 5|5)-merous")[, 2]
      merism(str_replace(m, "- or ", "–"))
      len("flower_length")
    },
    sepals = ,
    `outer sepals` = ,
    `inner sepals` = {
      em <- if (organ == "sepals") NA_character_ else organ
      if (block %notin% bud_only) {
        dims(c("flower_sepal_length", "flower_sepal_width"), em)
        if (!str_detect(lx, "calyx")) {
          len("flower_sepal_length", em)
        }
        if (str_detect(lx, "\\d mm wide")) {
          wid("flower_sepal_width", "wide", em, "Width near the base.")
        }
      }
      merism(str_match(lx, "^sepals (\\d)$")[, 2])
      if (!has_size && str_detect(lx, "\\bfree\\b")) {
        cats("flower_sepal_fusion")
      }
    },
    corolla = {
      if (block %notin% bud_only) {
        len("flower_length", "corolla")
        wid("flower_diameter", "(diameter|across)", "corolla")
        if (!has_size) {
          cats("flower_shape")
          flower_colour()
        }
      }
      cats("flower_petal_fusion", str_extract(lx, "sympetalous"))
      merism(str_match(lx, "\\b(\\d)-(lobed|parted)")[, 2])
    },
    `corolla limb` = {
      wid("flower_diameter", "diameter", "corolla limb")
      merism(str_match(lx, "\\b(\\d)-(lobed|parted|toothed)( (to|or) .*)?$")[,
        2
      ])
      if (!has_size) {
        flower_colour("corolla limb")
      }
    },
    `corolla tube` = if (block %notin% bud_only) {
      len("flower_tube_length", "corolla tube")
    },
    `corolla lobes` = if (block %notin% bud_only) {
      dims(
        c("flower_corolla_lobe_length", "flower_petal_width"),
        "corolla lobe"
      )
      len("flower_corolla_lobe_length", "corolla lobe")
    },
    stamens = {
      len("flower_stamen_length")
      m <- str_match(lx, "^stamens (\\d)$")[, 2]
      if (!is.na(m)) {
        add(count_rows("flower_fertile_stamens_count", x, m))
      }
    },
    filaments = if (block %notin% bud_only) len("flower_filament_length"),
    anthers = {
      if (block %notin% bud_only) {
        len("flower_anther_length")
      }
      if (str_detect(lx, "dehisc")) {
        cats("flower_anther_dehiscence", lx)
        if (str_detect(lx, "\\blaterally\\b")) {
          add(row(
            "flower_anther_orientation",
            "laterally dehiscing",
            "latrorse",
            raw = x
          ))
        }
      }
      if (!has_size) {
        cats("flower_anther_colour", lx)
      }
      if (str_detect(lx, "\\bversatile\\b")) {
        return(NULL)
      }
    },
    pollen = if (!str_detect(lx, "\\bor\\b|usually|variously")) {
      cats("flower_pollen_aperture_shape", lx)
      m <- str_match(lx, "\\b(\\d)-colpate")[, 2]
      if (!is.na(m)) {
        add(count_rows("flower_pollen_apertures_count", x, m))
      }
    },
    pistil = if (block %notin% bud_only) len("flower_pistil_length"),
    ovary = {
      if (block %notin% bud_only) {
        dims(c("flower_ovary_length", "flower_ovary_width"))
        len("flower_ovary_length")
      }
      if (!has_size) {
        cats("flower_ovary_position", lx)
      }
      if (str_detect(lx, "2-carpellate")) {
        add(count_rows("flower_structural_carpels_count", x, "2"))
      }
    },
    ovules = cats("flower_gynoecium_placentation", lx),
    style = if (!str_detect(lx, "style lobes")) {
      len("flower_style_length")
      cats("flower_style_shape", lx)
      if (str_detect(lx, "^style and stigmas white$")) {
        add(row("flower_style_colour", "white", raw = x))
      }
    },
    fruits = {
      cats("fruit_type", str_remove(lx, "dry or sometimes fleshy "))
      if (!str_detect(lx, "indehiscent\\?")) {
        cats("fruit_dehiscence", str_remove(lx, "usually (?=4-valved)"))
      }
      dims(c("fruit_length", "fruit_width"))
      len("fruit_length")
      wid("fruit_width", "diameter", notes = "Diameter scored as fruit_width.")
      if (!has_size) {
        cats(c("fruit_shape", "fruit_surface_texture", "fruit_constitution"))
        cats("fruit_fleshiness", str_replace(core, "berry-like, ", ""))
        cats("fruit_surface_reflectivity")
        fruit_colour(add, core, x, cl$near)
      }
    },
    exocarp = {
      y <- str_remove(core, "\\bimmature\\b.*$")
      cats(c("fruit_surface_texture", "fruit_constitution"), y, "exocarp")
      cats("fruit_dehiscence", y)
      fruit_colour(add, core, x, cl$near)
    },
    mesocarp = if (!str_detect(lx, "orang")) {
      cats("fruit_fleshiness", lx, "mesocarp")
    },
    seeds = {
      n <- str_match(
        lx,
        paste0(
          "^seeds? (usually )?(c\\. )?(\\d(?:–\\d)?)",
          "(?:\\s?\\(–(\\d)\\))?( or (?:less|fewer))?(?= per fruit|$)"
        )
      )
      if (!is.na(n[1, 4])) {
        r <- count_rows("seeds_per_fruit", x, n[1, 4])
        if (!is.na(n[1, 6])) {
          r$value_type <- "maximum"
        }
        if (!is.na(n[1, 5])) {
          r$cq <- "usually"
          add(mut(
            r,
            trait_value = n[1, 5],
            trait_value_clean = n[1, 5],
            cq = "extreme_range"
          ))
        }
        add(r)
      }
      dims(c("seed_length", "seed_width"))
      len("seed_length")
      wid("seed_width", "wide")
      wid("seed_width", "diameter", notes = "Diameter scored as seed_width.")
      if (!has_size && !str_detect(core, "\\bone\\b|\\bconforming\\b")) {
        cats(c("seed_shape", "seed_surface_texture"))
        if (!str_detect(core, hair_re)) {
          cats(c("seed_colour", "seed_surface_reflectivity"))
        }
        cats("dispersal_appendage")
      }
    }
  )
  bind_rows(acc$rows())
}

# The ripe colour: what follows "ripening", never that of immature fruits
fruit_colour <- function(add, core, x, near) {
  if (str_detect(near, "ripening") && !str_detect(core, "ripening")) {
    return(NULL)
  }
  y <- if (str_detect(core, "\\bripening\\b")) {
    str_remove(core, "^.*\\bripening ")
  } else {
    core
  }
  if (!str_detect(y, paste0("immature|inside|", hair_re))) {
    r <- cat_rows("fruit_colour", y, raw = x)
    if (!str_detect(core, "ripening|\\bripe\\b")) {
      r <- add_note(r, "Ripeness not stated (Kochummen_1995_2 question 3).")
    }
    add(r)
  }
}

# Position and kind of an inflorescence go to separate rows, so that a
# commonness word of one does not reach the other ("cymes, typically axillary,
# less often terminal"). flora_merge_duplicate_keys() joins them again when
# both are unqualified.
split_position <- function(d) {
  pos_re <- "^(axillary|terminal)$"
  take <- \(x, pos) {
    w <- str_split_1(x, " ")
    paste(w[str_detect(w, pos_re) == pos], collapse = " ")
  }
  d$position <- d$trait == "inflorescence_type" &
    str_detect(d$trait_value_clean, "axillary|terminal")
  both <- d$position &
    str_detect(
      d$trait_value_clean,
      "cyme|corymb|head|panicle|raceme|solitary|spike|umbel"
    )
  kinds <- d[both, ]
  kinds$position <- FALSE
  for (v in c("trait_value", "trait_value_clean")) {
    kinds[[v]] <- map_chr(kinds[[v]], take, pos = FALSE)
    d[[v]][both] <- map_chr(d[[v]][both], take, pos = TRUE)
  }
  bind_rows(d, kinds)
}

# Rows read by hand. Those of a Description replace the parser's rows for the
# same taxon and trait.
manual_file <- file.path(raw_dir, "manual_rows.csv")
manual <- read_csv(manual_file, col_types = cols(.default = "c"), na = "") |>
  mutate(across(c(pdf_page, printed_page), as.integer))

# Clauses the parser reads wrongly and that get no value by hand either.
not_scored <- tribble(
  ~block                 , ~trait                    ,
  # hairs only "in leaf axils, on petioles, or veins", as an alternative
  "Argyreia linggaensis" , "leaf_hairs_adult_leaves" ,
  # "indumentum of simple trichomes": the kind of hair, not where it grows
  "Bonamia"              , "leaf_hairs_adult_leaves" ,
  "Bonamia"              , "stem_hairs"              ,
  # "always revolute when dry, rarely flat"
  "Erycibe albida"       , "leaf_margin_posture"
)
by_hand <- bind_rows(
  not_scored,
  filter(manual, source_section == "Description") |>
    transmute(block = taxon_name, trait)
)

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text) |>
    flora_chunk_pages(text, p) |>
    join_lists() |>
    mutate(
      leaf_kind = case_when(
        organ != "leaves" ~ NA_character_,
        str_detect(text, "^laminas on stem") ~ "stem leaves",
        str_detect(text, "^laminas near inflorescences") ~
          "leaves near inflorescences"
      )
    ) |>
    group_by(sentence, piece) |>
    fill(leaf_kind) |>
    ungroup() |>
    # "Stems prostrate, rooting at nodes": the clauses beside this one
    mutate(near = paste(piece_text, collapse = "; "), .by = sentence)
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    score_chunk(as.list(cl[i, ]), p$block, p$rank)
  })
  cl <- if (p$block %in% unnamed) {
    mutate(cl, used = FALSE)
  } else {
    add_hairs(cl, p$block)
  }
  # traits read by hand for this taxon, or not scored
  cl$rows <- map(cl$rows, \(x) {
    if (NROW(x)) {
      x <- filter(x, trait %notin% by_hand$trait[by_hand$block == p$block])
    }
    x
  })
  scored <- map_int(cl$rows, NROW) > 0
  # a clause read together with another one stays unmapped unless kept there
  kept <- unlist(map(cl$rows, \(x) if (NROW(x)) x$trait_value_raw))
  cl$used <- cl$used & map_lgl(cl$text, \(t) any(str_detect(kept, fixed(t))))
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows)
  if (nrow(mapped)) {
    # "sepals 5 ... limb 5-lobed" is one count
    mapped <- mapped |>
      mutate(
        trait_value_raw = if_else(
          trait == "flower_perianth_merism",
          paste(unique(trait_value_raw), collapse = " | "),
          trait_value_raw
        ),
        .by = c(trait, trait_value, value_type)
      ) |>
      filter(
        trait != "flower_perianth_merism" |
          !duplicated(paste(trait, trait_value, value_type))
      ) |>
      split_position() |>
      mutate(
        cq = flora_usually(cq, value_type == "mode"),
        .by = c(sentence, trait, entity_measured, position)
      ) |>
      select(-sentence, -piece, -position)
  }
  unmapped <- cl |>
    filter(!scored, !used, !flora_label_only(text, piece_text)) |>
    unmapped_rows(p$block)
  # an aside of a scored clause
  asides <- cl |>
    filter(scored | used) |>
    mutate(text = map(text, \(x) attr(flora_drop_asides(x), "asides"))) |>
    unnest(text) |>
    unmapped_rows(p$block, "aside")
  bind_rows(mapped, unmapped, asides) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

unmapped_rows <- function(cl, block, detail = NULL) {
  cl |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        if_else(
          organ %in% c("base", "margin", "apex"),
          paste("leaf", organ),
          if_else(organ == "comparison", "plant", organ)
        ),
        flora_character_of(text),
        detail %||%
          case_when(
            block %in% unnamed ~ "unnamed species (Staples_2015 question 2)",
            map2_lgl(organ, text, \(o, t) is_doubtful(block, o, t)) ~
              case_when(
                str_detect(text, "\\?") ~ "hedged",
                block == "Erycibe strigosa" ~ "length of the acumen",
                TRUE ~ "size in doubt (Staples_2015 question 1)"
              ),
            organ == "comparison" ~ "compared with the other variety",
            str_detect(text, "\\bdr(y|ying|ied)\\b") ~
              "state of the dried specimen",
            block %in% bud_only & sent_organ == "flowers" ~
              "flowers known only from buds",
            organ == "midpetaline bands" ~ "midpetaline bands; candidate trait",
            organ == "corolla lobules" ~ "lobules of a corolla lobe",
            str_detect(text, "\\binserted\\b") ~
              "stamen insertion; candidate trait",
            organ == "lateral veins" & str_detect(text, "\\d") ~
              "lateral vein count; candidate trait",
            organ == "anthers" & str_detect(text, "thick") ~
              "anther width; candidate trait",
            organ == "ovary" & str_detect(text, "locular") ~
              "locules, not carpels (Staples_2015 question 6)",
            organ == "fruiting calyx" ~ "calyx in fruit; candidate trait",
            organ == "cotyledons" ~ "cotyledon folding; candidate trait",
            organ == "sap" ~ "latex; candidate trait",
            TRUE ~ ""
          )
      ),
      pdf_page,
      printed_page
    )
}

# ---- descriptions and later sections -----------------------------------------------

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes))
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 104)

hand <- filter(manual, source_section == "Description")
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  filter(
    !map2_lgl(block, trait_value_raw, \(b, x) {
      any(hand$taxon_name == b & str_detect(hand$trait_value_raw, fixed(x)))
    }) |
      !is.na(trait)
  ) |>
  bind_rows(
    hand |>
      select(
        block = taxon_name,
        rank = taxon_rank,
        cq = commonness_qualifier,
        entity_measured,
        trait,
        trait_value_raw,
        trait_value,
        trait_value_clean,
        value_type,
        unit,
        notes,
        source_section,
        pdf_page,
        printed_page
      )
  ) |>
  # "Annual or perennial, parasitic herbs": one habit, true of each species
  mutate(
    single_term = block %in% twining_herbs & trait %in% "plant_growth_form"
  )

# "Flowering September and November; fruiting February and December." Months
# of herbarium specimens unless the text says otherwise (p. 58).
season_rows <- function(sentence) {
  x <- str_replace_all(sentence, "\\b(through|until)\\b", "to")
  if (
    !str_detect(
      x,
      "(?i)^(seasonally )?(flowering|fruiting) |[”.] Flowering |; flowering and"
    )
  ) {
    return(NULL)
  }
  x <- str_remove(x, "^.*(”\\s*|; )(?=(Flowering|flowering and) )")
  parts <- if (str_detect(x, "(?i)flowering and fruiting")) {
    list(flowering_time = x, fruiting_time = x)
  } else {
    halves <- str_split_1(x, "(?i)(; |, and |, )(?=(and )?fruiting)")
    keep <- set_names(
      halves,
      if_else(
        str_detect(halves, "(?i)flowering"),
        "flowering_time",
        "fruiting_time"
      )
    )
    as.list(keep)
  }
  imap_dfr(parts, \(part, trait) {
    except <- str_detect(part, "every month except")
    cal <- flora_calendar(part)
    if (is.na(cal)) {
      return(NULL)
    }
    if (except) {
      cal <- chartr("yn", "ny", cal)
    }
    row(
      trait,
      str_squish(str_remove(
        part,
        "(?i)^(and )?(seasonally )?(flowering|fruiting)( and fruiting)?( in| from)? "
      )),
      cal,
      raw = sentence,
      notes = "Months as printed, from herbarium specimens (p. 58)."
    )
  })
}

later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature", "Unlabelled note")
  )
later <- map_dfr(seq_len(nrow(later)), \(i) {
  # "Curr. Sci." and "Malay. Nat. J." do not end a sentence
  text <- str_replace_all(
    later$text[i],
    "\\b(Trop|Ecol|Malay|Nat|Curr|For|Sci|App|Econ|Pen|Mohd|Bot|Sg|Fl)\\. ",
    "\\1.\u00a0"
  )
  tibble(text = str_squish(flora_split_sentences(text))) |>
    flora_chunk_pages(str_squish(later$text[i]), later[i, ]) |>
    mutate(
      block = later$block[i],
      rank = later$rank[i],
      source_section = later$section[i]
    )
})
later$rows <- pmap(
  list(later$text, later$source_section, later$block),
  \(x, s, b) {
    if (str_detect(s, "cology") && b %notin% unnamed) season_rows(x)
  }
)
seasons <- later |>
  select(block, rank, source_section, pdf_page, printed_page, rows) |>
  unnest(rows)
by_hand_later <- filter(manual, source_section != "Description")
later_unmapped <- later |>
  filter(
    map_int(rows, NROW) == 0,
    !map2_lgl(block, text, \(b, x) {
      any(
        by_hand_later$taxon_name == b &
          str_detect(x, fixed(by_hand_later$trait_value_raw))
      )
    })
  ) |>
  transmute(
    block,
    rank,
    trait = NA_character_,
    trait_value_raw = text,
    notes = flora_unmapped_note(
      "section",
      "text",
      str_to_lower(source_section)
    ),
    source_section,
    pdf_page,
    printed_page
  )

# ---- higher ranks, assembly ----------------------------------------------------------

infra <- c("species", "subspecies", "variety")
taxa <- desc_paras |>
  filter(rank %in% infra) |>
  distinct(block, rank)
members <- taxa |>
  filter(block %notin% unnamed) |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2),
    rank
  )
# Fruits the text calls unknown or not seen take no copied values.
no_fruit <- c(
  "Argyreia corneri",
  "Erycibe expansa",
  "Erycibe festiva",
  "Erycibe strigosa"
)
# Cuscuta is a leafless parasite: no leaf value of the family holds for it,
# only what its genus description says.
blocked <- \(d) {
  filter(
    d,
    !(block %in% no_fruit & str_detect(trait, "^(fruit|seed|dispers)")),
    !(str_starts(block, "Cuscuta") &
      str_detect(trait, "^leaf") &
      rank_scored_from == "family")
  )
}
inherited <- flora_inherit_infraspecific(own, members) |>
  select(-rank) |>
  blocked()
copied <- flora_copy_down(
  higher_rows = filter(own, rank %in% c("family", "genus")),
  own_rows = bind_rows(own, left_join(inherited, taxa, by = "block")),
  members = members
) |>
  blocked()
message("Not copied down:")
print(attr(copied, "rejected"), n = 80)

# Not native: no Peninsular Malaysian population_region
no_region <- c(
  "Aniseia martinicensis" = "Naturalised, not native (p. 64).",
  "Cuscuta campestris" = "Naturalised, not native (p. 99).",
  "Evolvulus alsinoides" = "Naturalised, not native (p. 134).",
  "Evolvulus nummularius" = "Naturalised, not native (p. 135).",
  "Ipomoea carnea" = "Naturalised, not native (p. 147).",
  "Ipomoea carnea subsp. fistulosa" = "Naturalised, not native (p. 147).",
  "Ipomoea hederifolia" = "Naturalised, not native (p. 149).",
  "Ipomoea indica" = "Naturalised, not native (p. 151).",
  "Ipomoea mauritiana" = "Naturalised, not native (p. 154).",
  "Ipomoea nil" = "Naturalised, not native (p. 154).",
  "Ipomoea quamoclit" = "Naturalised, not native (p. 161).",
  "Ipomoea triloba" = "Naturalised, not native (p. 164).",
  "Merremia dissecta" = "Naturalised, not native (p. 170).",
  "Operculina turpethum" = "Naturalised, not native (p. 188)."
)

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  inherited,
  copied,
  seasons |> mutate(rank_scored_from = NA_character_),
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-rank) |>
  left_join(paras |> distinct(block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank,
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
  bind_rows(by_hand_later) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  flora_copy_genus_facts(setdiff(members$block, no_fruit)) |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", "subspecies", "variety")),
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
message(
  "Rows: ",
  nrow(out),
  ", unmapped: ",
  round(100 * mean(is.na(out$trait) | out$trait == "")),
  "%"
)

# ---- taxon flags -----------------------------------------------------------------------

# Named in keys or remarks only. The habit is scored where stated.
key_only <- tribble(
  ~taxon_name                                                              , ~taxon_rank  , ~flag ,
  "Argyreia nervosa"                                                       , "species"    ,
  "Cultivated ornamental, in the key only (pp. 57, 67)."                   ,
  "Evolvulus glomeratus subsp. grandiflorus"                               , "subspecies" ,
  "Cultivated ornamental, in the key only (pp. 56, 132)."                  ,
  "Ipomoea alba"                                                           , "species"    ,
  "Cultivated ornamental, in the key only (pp. 56, 139). No habit stated." ,
  "Ipomoea batatas"                                                        , "species"    ,
  "Sweet potato, a crop, in the key only (pp. 56, 140). No habit stated."  ,
  "Jacquemontia pentanthos"                                                , "species"    ,
  "Cultivated ornamental, in the key only (pp. 56, 166). No habit stated." ,
  "Porana volubilis"                                                       , "species"    ,
  "Cultivated ornamental, in the keys only (p. 57)."                       ,
  "Stictocardia beraviensis"                                               , "species"    ,
  "Cultivated ornamental, named in the genus Uses (p. 191)."
)
not_recorded <- tribble(
  ~taxon_name                                                                       , ~taxon_rank , ~flag ,
  "Calystegia hederacea"                                                            , "species"   ,
  "Not documented in Peninsular Malaysia; collected once as a casual weed (p. 58)." ,
  "Dichondra micrantha"                                                             , "species"   ,
  "Not documented in Peninsular Malaysia (p. 58)."
)
n_mapped <- out |>
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
flags <- bind_rows(
  taxa |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = case_when(
        block %in% unnamed ~ "unnamed, not scored",
        block %in% names(no_region) ~ "naturalised",
        TRUE ~ "accepted"
      ),
      flag = coalesce(
        unname(no_region[block]),
        case_when(
          block %in% unnamed ~
            "No published name; description kept as unmapped rows (question 2).",
          block %in% c("Erycibe praecipua subsp. praecipua") ~
            "The only subspecies in the region.",
          block %in% bud_only ~ "Flowers known only from buds.",
          block %in% no_fruit ~ "Fruits unknown in the region.",
          TRUE ~ ""
        )
      )
    ),
  mutate(key_only, status = "key annotation"),
  mutate(not_recorded, status = "not recorded in the region")
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L)) |>
  select(taxon_name, taxon_rank, status, n_mapped_rows, flag)
stopifnot(!anyDuplicated(flags$taxon_name))
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
