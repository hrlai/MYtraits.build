# DeWilde_2012: extract traits from the Flora of Peninsular Malaysia treatment
# of Cucurbitaceae (W.J.J.O. de Wilde & B.E.E. Duyfjes 2012, Series II, vol. 3:
# 57--148). Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/DeWilde_2012/raw/trait_data.csv      mapped and unmapped records
#   data/DeWilde_2012/raw/unmapped_terms.csv  summary of unmapped records
#   data/DeWilde_2012/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after DeWilde_2018 (same authors) and Middleton_2011_2: each
# description is split into sentences (one organ each), ";" pieces and ","
# chunks. A chunk takes the organ it starts with, else the organ of its piece
# or sentence. Scorers run per organ on the chunk without its asides; the raw
# value keeps them. Every chunk that scores nothing stays as an unmapped row,
# and so does a dropped aside of a scored chunk. Later sections are kept one
# sentence per row. Keys and figure captions are not read. Names are as
# printed.
#
# Specifics of this treatment (question numbers are those of metadata.yml):
# - All taxa are climbers: lengths go to plant_height_climbing_plant.
# - Male and female flowers and inflorescences are named in entity_measured.
# - "(elsewhere ...)", "(in Africa)" in genus descriptions and "(... in subsp.
#   indica)" describe other taxa: asides, not scored. A value of a scored taxon
#   from outside the region has a blank population_region.
# - "laminas entire" is said beside "lobed": it is an unlobed blade, not an
#   entire margin (question 4).
# - The free receptacle tube is a flower tube (Prance_2012 question 2).
# - Probracts, tendril branching, glands, cystoliths, receptacle tube width,
#   petal threads and scales, synandrium, disc, staminodes, fruit stalks and
#   pulp, and seed wings have no trait and stay unmapped.
suppressPackageStartupMessages(library(tidyverse))
source("data/DeWilde_2012/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/DeWilde_2012/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  life_history = c("\\bannual\\b" = "annual", "\\bperennial\\b" = "perennial"),
  stem_growth_habit = c(
    "\\bclimbing\\b" = "climbing",
    "\\bcreeping\\b" = "creeping"
  ),
  bark_colour = c("\\bpale\\b" = ""),
  leaf_compoundness = c("\\bentire or \\S+-palmately lobed\\b" = "simple"),
  leaf_lamina_division = c(
    "\\bpalmately lobed or 3-foliolate\\b" = "palmately_lobed trifoliate",
    "\\bpalmately ([\\d(][\\d()–]*-)?lobed\\b" = "palmately_lobed",
    "\\bsubpalmately [\\d(][\\d()–]*-foliolate\\b" = "palmately_compound",
    # "3–5-foliolate": trifoliate is one state of several
    "–\\)?\\d-foliolate" = ""
  ),
  leaf_lobation = c(
    "\\bnot lobed\\b" = "unlobed",
    "\\bentire\\b" = "unlobed",
    "\\bshallowly or deeply\\b.*-lobed\\b" = "lobed_shallow lobed_deep",
    "\\bshallowly( [^ ,;]+)?-lobed\\b" = "lobed_shallow",
    "\\bfaintly [a-z ]*lobed\\b" = "lobed_shallow",
    "\\bdeeply( palmately)? [\\d(][^ ,;]*-lobed\\b" = "lobed_deep"
  ),
  leaf_shape = c(
    "\\bcircular\\b" = "orbicular",
    "\\bcordiform\\b" = "cordate",
    "\\breniform\\b" = "reniform",
    "\\bhastate\\b" = ""
  ),
  leaf_base_shape = c(
    "\\bhastate\\b" = "hastate",
    "\\bsagittate\\b" = "sagittate"
  ),
  leaf_margin = c("\\bteeth\\b" = "toothed"),
  leaf_margin_posture = c("\\bwavy-dentate\\b" = ""),
  leaf_constitution = c("\\bslightly succulent\\b" = ""),
  inflorescence_type = c(
    "\\bsub-?umbellate\\b" = "",
    "\\bspike-like\\b" = "",
    "\\bco-axillary\\b.*" = "",
    "\\bsolitary male flower pedicel\\b" = "",
    # the ends of the branches of a panicle
    "\\bcondensed terminal racemes\\b|\\bminute short racemes\\b" = "",
    "\\baxillary clusters?\\b" = ""
  ),
  flower_shape = c(
    "\\bbowl-shaped\\b" = "",
    "\\btubular receptacle\\b" = ""
  ),
  # as in "greenish white"
  flower_colour = c("\\bgreenish (?=cream)" = ""),
  flower_petal_shape = c(
    "\\bobovate\\b" = "obovate",
    "\\bovate\\b" = "ovate",
    "\\belliptic\\b" = "elliptical",
    "\\boblong\\b" = "oblong",
    "\\blanceolate\\b" = "lanceolate",
    "\\btriangular\\b" = "triangular",
    "\\brhomboid\\b" = "rhomboidal"
  ),
  flower_anther_attachment = c(
    "\\bbasi-dorsifixed\\b" = "dorsifixed_at_base"
  ),
  flower_anther_orientation = c("\\blateral-introrse\\b" = "introrse"),
  flower_anther_dehiscence = c(
    "\\bvertical slit\\b" = "longitudinal_slit",
    "\\btransverse slit\\b" = "transverse_slit"
  ),
  flower_ovary_position = c(
    "\\b3/4 inferior\\b" = "three_quarters_inferior",
    "\\blargely inferior\\b" = "",
    "\\blargely or completely inferior\\b" = ""
  ),
  fruit_type = c("\\bpepo\\b" = "pepo"),
  fruit_dehiscence = c(
    "\\bnot dehiscent\\b" = "indehiscent",
    "\\bopening\\b|\\bbursting\\b|\\bsplitting\\b|\\b3-valved\\b" = "dehiscent"
  ),
  fruit_fleshiness = c("\\bjuicy\\b" = "fleshy"),
  fruit_shape = c(
    "\\bhalf-globose\\b" = "hemispheric",
    "\\bcylindrical-clavate\\b" = "cylindrical clavate",
    "\\bclaviform\\b" = "clavate"
  ),
  fruit_constitution = c("\\bcartilaginous\\b" = "cartilaginous"),
  fruit_surface_texture = c(
    "\\bsoft-spiny\\b|\\bspiny\\b|\\bsoft spines\\b" = "spiny",
    "\\bridges\\b" = "ribbed",
    "\\bpustulate\\b" = "bumpy",
    "\\bpitted\\b" = "pitted"
  ),
  seed_colour = c("(?<![a-z])grey\\b" = "grey"),
  seed_surface_reflectivity = c("\\bdull (?=[a-z])" = ""),
  seed_surface_texture = c(
    "\\b(almost|nearly) smooth\\b" = "",
    "\\bscrobiculate\\b|\\bpitted\\b" = "pitted",
    "\\bwarted\\b|\\bverrucose\\b|\\btubercled\\b" = "bumpy"
  ),
  dispersal_appendage = c("\\bwing-like\\b" = "")
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# ---- text preparation ---------------------------------------------------------

# Rewording of the whole paragraph. Keeps the source's words; "subfam. X" is
# not a sentence end.
prep <- function(x) {
  x |>
    str_replace_all("subfam\\. ", "subfam.~") |>
    # one state, not two chunks
    str_replace_all(
      "bracteate, pedunculate raceme",
      "bracteate pedunculate raceme"
    ) |>
    str_replace_all("\\s?×\\s?(?=[\\d(])", " × ") |>
    str_replace_all(
      paste0(
        "(?<=^|\\. )((?:(?:Male|Female) )?",
        "(?:[Ii]nflorescences?|racemes?|flowers|Leaves|Flowers|Fruits|Probract))",
        "( \\(Sumatra\\))?: "
      ),
      "\\1\\2; "
    ) |>
    flora_norm()
}
label_re <- paste0(
  "^((Male|Female) )?([Ii]nflorescences?|racemes?|[Ff]lowers|Leaves|Fruits|",
  "Probract)( \\(Sumatra\\))?$"
)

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

# The chunk as scored: optional prefixes read, counts with "or" as ranges and
# every aside that is not an extreme of a range taken out.
aside_re <- "\\s?\\((?!–[\\d.]+\\)|[\\d.]+–\\))(?:[^()]|\\([^()]*\\))*\\)"
readable <- function(x) {
  x |>
    str_replace_all("\\(–40, cultivated\\)", "") |>
    str_replace_all("\\(5–11 cm long\\)", "5–11 cm long") |>
    str_replace_all("few \\(c\\. 6\\)", "c. 6") |>
    # doubted states become asides, so the rest of the clause is still scored
    str_replace_all("Dioecious\\(\\?\\)", "(Dioecious?)") |>
    str_replace_all(" or dioecious \\(\\?", " (or dioecious ?") |>
    str_replace_all(
      "(with above or .* tuber) \\(always\\?\\)",
      "(\\1 always?)"
    ) |>
    str_replace_all("\\(ob\\)([a-z]+)", "\\1 or ob\\1") |>
    str_replace_all("\\(sub\\) ?([a-z]+)", "sub\\1") |>
    # "(2- or) 3- or 5-locular", "1 (or 2)", "3- or 5- (or 7-)foliolate"
    str_replace_all("\\((\\d+)-? or\\) ?(?=\\d)", "(\\1–)") |>
    str_replace_all("(\\d+)-? or (\\d+)", "\\1–\\2") |>
    str_replace_all("(\\d)-? \\(or (\\d+)(-?)\\)\\s?", "\\1(–\\2)\\3 ") |>
    str_replace_all("- (?=(foliolate|lobed))", "-")
}
# an aside leaves a space: "Fruits (ovoid-)ellipsoid", "ripening (orange-)red"
clean <- \(x) str_squish(str_replace_all(readable(x), aside_re, " "))
# asides that only soften or combine the next word: "(sparsely)", "(ovoid-)"
minor_aside_re <- paste0(
  "^\\(([a-z]+ly( [a-z]+)?|almost|long|short|thick|co-axillary|[a-z-]+-|",
  "-[a-z -]+|s|c\\. 6|raceme-like|scar|usually|glandular)\\)$"
)
asides_of <- function(x) {
  a <- str_squish(str_extract_all(readable(x), aside_re)[[1]])
  a[!str_detect(a, minor_aside_re)]
}

age_re <- paste0(flora_age_re, "|juvenile|\\bpartly\\b|remnant")
dry_re <- "\\bdr(y|ying|ied)\\b"
compare_re <- "\\b(as in|than in|like those of|larger than|resembling|very like)\\b"
hair_re <- paste0(flora_hair_re, "|glabrous|scabr|hispid|papillos")
marking_re <- "vein|blotch|strip|streak|flamed|\\bat base\\b|threads"

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ                  , ~re                                                 ,
  "probract"              , "^probracts?\\b"                                    ,
  "tendrils"              , "^tendrils?\\b"                                     ,
  "stipules"              , "^stipules\\b"                                      ,
  "leaves"                , "^leaves\\b(?! and stems)"                          ,
  "male inflorescences"   , "^male (inflorescences?|racemes?)\\b"               ,
  "female inflorescences" , "^female (inflor[a-z]+|racemes?)\\b"                ,
  "male flowers"          , "^male flowers\\b"                                  ,
  "female flowers"        , "^female flowers\\b"                                ,
  "inflorescences"        , "^inflorescences\\b"                                ,
  "infructescences"       , "^infructescences\\b"                               ,
  "flowers"               , "^flowers\\b"                                       ,
  "fruits"                , "^fruits?\\b"                                       ,
  "seeds"                 , "^seeds?\\b"                                        ,
  "habit"                 , "^(small or medium climbers|lateral shoots and)\\b"
)
sent_group <- c(
  "male inflorescences" = "inflorescences",
  "female inflorescences" = "inflorescences",
  "male flowers" = "flowers",
  "female flowers" = "flowers"
)
part_organs <- tribble(
  ~organ              , ~re                                                                                               , ~within          ,
  "young plant"       , "^young plant"                                                                                    , "habit"          ,
  "leaves"            , "^leaves and stems"                                                                               , "habit"          ,
  "cystoliths"        , "\\bcystoliths\\b"                                                                                , "habit"          ,
  "bark"              , "\\bbark\\b"                                                                                      , "habit"          ,
  "roots"             , "^(roots?\\b|with (perennial |or without )?(above|rootstock|tuber)|.*\\btuber(s|ous)?\\b)"        , "habit"          ,
  "stems"             , "^((leafy|main|older|young) )*(stems?|shoots|branches|twigs)\\b"                                  , "habit"          ,
  "petiolules"        , "^petiolules?\\b|^those of the outer"                                                             , "leaves"         ,
  "petioles"          , "^petioles?\\b(?!-scar)"                                                                          , "leaves"         ,
  "petioles"          , "^petiole-scar"                                                                                   , "leaves"         ,
  "lateral leaflets"  , "^lateral leaflets\\b"                                                                            , "leaves"         ,
  "middle leaflet"    , "^middle leaflet\\b"                                                                              , "leaves"         ,
  "outer leaflets"    , "^outer leaflets\\b"                                                                              , "leaves"         ,
  "leaflets"          , "^leaflets\\b"                                                                                    , "leaves"         ,
  "both surfaces"     , "^(both|upper and lower) surfaces?\\b"                                                            , "leaves"         ,
  "upper surface"     , "^upper surface\\b"                                                                               , "leaves"         ,
  "lower surface"     , "^lower surface\\b"                                                                               , "leaves"         ,
  "glands"            , "\\bglands?\\b"                                                                                   , "leaves"         ,
  "cystoliths"        , "\\bcystoliths\\b"                                                                                , "leaves"         ,
  "acumen"            , "^acumen\\b"                                                                                      , "leaves"         ,
  "base"              , "^base\\b"                                                                                        , "leaves"         ,
  "margin"            , "^margin\\b|^with minute teeth"                                                                   , "leaves"         ,
  "apex"              , "^apex\\b(?! of)"                                                                                 , "leaves"         ,
  "lobes"             , "^(the )?lobes\\b|^apex of side-lobes"                                                            , "leaves"         ,
  "veins"             , "\\b(veined|venation|reticulation|areoles|veinlets|midvein)\\b|^(main |lateral |the .* )?veins"   , "leaves"         ,
  "lamina"            , "^laminas?\\b"                                                                                    , "leaves"         ,
  "peduncle"          , "^peduncles?\\b"                                                                                  , "inflorescences" ,
  "rachis"            , "^rachis\\b|^racemes?\\b(?!-)"                                                                    , "inflorescences" ,
  "bracts"            , "^bracts?\\b"                                                                                     , "inflorescences" ,
  "branches"          , "^((lateral|the ultimate) )?branches\\b"                                                          , "inflorescences" ,
  "pedicel"           , "^pedicels?\\b"                                                                                   , "inflorescences" ,
  "male flower"       , "^mature male flower\\b"                                                                          , "inflorescences" ,
  "pedicel"           , "^pedicels?\\b|^in flowers in racemes\\b|^\\d[^,;]* for flowers in"                               , "flowers"        ,
  "peduncle"          , "^peduncles?\\b"                                                                                  , "flowers"        ,
  "stalk"             , "^stalk\\b|^each flower stalk"                                                                    , "flowers"        ,
  "bracts"            , "^bracts?\\b|^with bract\\b"                                                                      , "flowers"        ,
  "bud"               , "^((male )?buds?|in bud)\\b"                                                                      , "flowers"        ,
  "calyx and corolla" , "^calyx and corolla\\b(?!.*petals larger)"                                                        , "flowers"        ,
  "calyx"             , "^calyx\\b(?! and)"                                                                               , "flowers"        ,
  "receptacle"        , "^the receptacle tube below|^base of receptacle|^receptacle and sepals"                           , "flowers"        ,
  "receptacle tube"   , "^receptacle([- ]tube)?\\b"                                                                       , "flowers"        ,
  "receptacle part"   , "^(basal part|the tube above|throat)\\b"                                                          , "flowers"        ,
  "sepals"            , "^sepals?\\b(?! and petals)"                                                                      , "flowers"        ,
  "petal threads"     , "^threads\\b"                                                                                     , "flowers"        ,
  "petal scales"      , "^(basal )?scales\\b|^two or all with|^1–3 with|^at base with"                                    , "flowers"        ,
  "petals"            , "^(expanded )?petals\\b|but petals larger"                                                        , "flowers"        ,
  "petal marks"       , "^(the|of which) three\\b"                                                                        , "flowers"        ,
  "corolla lobes"     , "^lobes\\b"                                                                                       , "flowers"        ,
  "corolla"           , "^(open )?corolla\\b"                                                                             , "flowers"        ,
  "stamens"           , "^stamens?\\b"                                                                                    , "flowers"        ,
  "filaments"         , "^filaments?\\b"                                                                                  , "flowers"        ,
  "synandrium"        , "^(apex of )?synandrium\\b|globular synandrium|into .*synandrium|^staminal column|^androecium\\b" , "flowers"        ,
  "connective"        , "^(the |with (swollen )?)?connectives?\\b"                                                        , "flowers"        ,
  "locules"           , "^(the )?locules\\b|^(two|one) \\d-locular"                                                       , "flowers"        ,
  "anthers"           , "^anthers?\\b"                                                                                    , "flowers"        ,
  "disc"              , "^(floral )?disc\\b"                                                                              , "flowers"        ,
  "pistillode"        , "^pistillode\\b"                                                                                  , "flowers"        ,
  "staminodes"        , "^staminodes?\\b|^two paired and"                                                                 , "flowers"        ,
  "neck"              , "\\bneck\\b"                                                                                      , "flowers"        ,
  "ovules"            , "^ovules?\\b|^each locule\\b"                                                                     , "flowers"        ,
  "ovary"             , "^ovary\\b|^the inferior part"                                                                    , "flowers"        ,
  "style"             , "^styles?\\b(?!-arms)|^the style\\b"                                                              , "flowers"        ,
  "stigma"            , "^(style-arms|stigmas?|stigma-lobes)\\b"                                                          , "flowers"        ,
  "fruits"            , "^splitting\\b"                                                                                   , "fruits"         ,
  "scar"              , "\\bscars?\\b"                                                                                    , "fruits"         ,
  "seeds"             , "\\bseeds\\b"                                                                                     , "fruits"         ,
  "operculum"         , "^operculum\\b"                                                                                   , "fruits"         ,
  "inner layer"       , "^inside with\\b"                                                                                 , "fruits"         ,
  "exocarp"           , "^(with (woody|age leaving the) )?exocarp\\b"                                                     , "fruits"         ,
  "mesocarp"          , "^mesocarp\\b"                                                                                    , "fruits"         ,
  "pericarp"          , "^(dry )?pericarp\\b"                                                                             , "fruits"         ,
  "pyrenes"           , "\\bpyrenes\\b|^with firm pulp|^subovoid"                                                         , "fruits"         ,
  "pulp"              , "^(fruit )?pulp\\b"                                                                               , "fruits"         ,
  "fruit stalk"       , "^(fruit stalks?|the distal|with a slightly narrower)\\b"                                         , "fruits"         ,
  "peduncle"          , "^peduncle\\b"                                                                                    , "fruits"         ,
  "bract"             , "^bract\\b"                                                                                       , "fruits"         ,
  "fruit base"        , "^base\\b|^tapering at"                                                                           , "fruits"         ,
  "fruit apex"        , "^(at )?apex\\b|^with flattened|^\\d.* beaked"                                                    , "fruits"         ,
  "fruits"            , "^(ripe )?fruits?\\b|^or fruits\\b"                                                               , "fruits"         ,
  "seed wing"         , "\\bwings?\\b|^the edge with|^supporting"                                                         , "seeds"          ,
  "testa"             , "^testa\\b"                                                                                       , "seeds"          ,
  "seed faces"        , "^(the |or )?faces\\b"                                                                            , "seeds"          ,
  "seed margin"       , "^(margin|edge|with broad)\\b|\\bmargin(ed)?$|^square"                                            , "seeds"          ,
  "seed ends"         , "^(base|apex)\\b|chisel-shaped"                                                                   , "seeds"          ,
  "seeds"             , "^seeds?\\b"                                                                                      , "seeds"          ,
  "embryo"            , "^embryo\\b"                                                                                      , "seeds"          ,
  "endosperm"         , "^endosperm\\b"                                                                                   , "seeds"
)
# these organs hold for their own chunk only, not for the next one
no_carry <- c(
  "scar",
  "seeds in fruit",
  "fruit base",
  "fruit apex",
  "inner layer",
  "seed margin",
  "seed ends",
  "seed faces",
  "petal marks",
  "neck"
)
carry_on_re <- paste0(
  # ends: what follows them is still said of them
  "^(more-or-less|broadly|slightly|sometimes|narrowly|coarsely|finely|",
  "scattered|variously|subacute|acute|convex|not separated|apically|the)\\b"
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
    group <- coalesce(unname(sent_group[s_org]), s_org)
    parts <- part_organs |> filter(within == group)
    sent_sex <- str_extract(s_org, "^(male|female)")
    pieces <- flora_split_pieces(s, ";")
    leaflet <- FALSE
    map_dfr(seq_along(pieces), \(pi) {
      raw <- flora_split_pieces(pieces[pi], ",")
      text <- map_chr(raw, clean)
      cur <- group
      prev <- group
      sex <- sent_sex
      organs <- sexes <- character(length(raw))
      for (ci in seq_along(raw)) {
        lx <- str_to_lower(text[ci])
        own_sex <- str_match(
          lx,
          "^(?:solitary or |flowers solitary or |solitary or in |in |or )?(male|female)\\b"
        )[, 2]
        if (!is.na(own_sex)) {
          sex <- own_sex
        }
        hit <- flora_match_organ(text[ci], parts)
        # the lobes of a stigma, not of the corolla
        if (hit %in% "corolla lobes" && cur == "stigma") {
          hit <- "stigma"
        }
        if (!is.na(hit)) {
          if (cur %notin% no_carry) {
            prev <- cur
          }
          cur <- hit
        } else if (
          cur %in% no_carry && ci > 1 && !str_detect(lx, carry_on_re)
        ) {
          cur <- prev
        } else if (
          cur == "lobes" &&
            str_detect(
              lx,
              "\\bcm (long|wide|diam)|^more-or-less ovate|outline|glaucous"
            )
        ) {
          # Solena, Luffa: back to the whole blade after its lobes
          cur <- "lamina"
        }
        organs[ci] <- cur
        sexes[ci] <- sex
      }
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(raw),
        sent_organ = s_org,
        group = group,
        sex = sexes,
        organ = organs,
        named = map_lgl(text, \(t) !is.na(flora_match_organ(t, parts))) |
          seq_along(raw) == 1,
        piece_text = pieces[pi],
        raw = raw,
        text = text
      )
    })
  }) |>
    # base, margin, apex and surfaces after a leaflet label are the leaflet's
    group_by(sentence) |>
    mutate(
      leaflet = case_when(
        organ == "outer leaflets" ~ "leaflets",
        str_detect(organ, "leaflets?$") ~ organ,
        organ == "lamina" & named ~ "blade"
      )
    ) |>
    fill(leaflet) |>
    ungroup() |>
    mutate(
      leaflet = na_if(leaflet, "blade"),
      sex = na_if(sex, "")
    )
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
num_rows <- flora_value_rows
count_rows <- flora_count_rows
dim_rows <- \(traits2, x, em = NA_character_) {
  flora_dim_rows(traits2, x, \(y) flora_grab_dims(y, rng), em)
}
mut <- \(r, ...) if (is.null(r)) NULL else mutate(r, ...)
cat_rows <- \(trait, x, em = NA_character_) flora_cat_rows(trait, x, dict, em)
add_note <- \(r, n) {
  mut(r, notes = str_squish(paste(coalesce(notes, ""), n)))
}
# rows of several parts, each its own chunk of one clause
em_sex <- \(sex, what) {
  if (is.na(sex)) NA_character_ else paste(sex, what)
}

# Growth form of the habit clause. "Subwoody" and "soft-woody" are woody and
# "sub-herbaceous" herbaceous ("Sub" terms rule); a creeper is a climber (user,
# 2026-12-28).
growth_form <- function(lx, raw) {
  if (!str_detect(lx, "climber|climbing|creeper")) {
    return(NULL)
  }
  herb <- str_detect(lx, "herbaceous|\\bherbs\\b")
  woody <- str_detect(lx, "woody")
  level <- paste(
    c(
      if (herb) "climber_herbaceous",
      if (woody) "climber_woody",
      if (!herb && !woody) "climber"
    ),
    collapse = " "
  )
  words <- str_extract_all(
    lx,
    paste0(
      "\\b((sub|soft-|sub-)?(herbaceous|woody)|herbs|climbers?|climbing|",
      "creepers?|creeping)\\b"
    )
  )[[1]]
  row(
    "plant_growth_form",
    paste(unique(words), collapse = " "),
    level,
    raw = raw,
    notes = if (str_detect(lx, "creeper")) {
      "Source says 'creeper or climber', scored as climber (user, 2026-12-28)."
    } else {
      NA_character_
    }
  )
}

# Number of flowers of an inflorescence, fascicle or node
flower_count <- function(x, lx, em) {
  if (
    str_detect(
      lx,
      "cluster|ultimately|bundles|\\beach\\b|co-axillary|\\bshort raceme\\b|to \\d+ fascicled"
    )
  ) {
    return(NULL)
  }
  m <- str_match(
    lx,
    paste0(
      "(",
      cnt,
      ")-flowered|\\bwith (?:few to )?(",
      cnt,
      ") (?:[a-z-]+ )*flowers?\\b|^(?:male |female )?flowers (?:solitary or )?",
      "(?:up to )?(",
      cnt,
      ")(?![\\d.–(]| ?(?:mm|cm))|\\bconsisting of (",
      cnt,
      ") |\\bup to (\\d+) grouped"
    )
  )
  v <- m[1, -1]
  v <- v[!is.na(v)]
  if (!length(v)) {
    return(NULL)
  }
  d <- count_rows("flowers_per_inflorescence", x, v[1], em = em, cq_text = lx)
  # "with few to 10(–20)"
  if (str_detect(lx, "\\bfew to \\d")) {
    d$value_type[d$value_type == "mean"] <- "maximum"
  }
  d
}

# Position and kind of an inflorescence, or "solitary" of its flowers
infl_type <- function(lx, em) {
  y <- lx |>
    str_remove("\\bwith (an?|one) solitary .*$") |>
    str_remove("\\bwith ultimate .*$") |>
    str_remove("\\bor sometimes more-or-less spike-like proliferous\\b") |>
    str_remove("\\bas in male.*$")
  if (str_detect(y, "in fascicles|shoots?\\b(?! 1)")) {
    return(NULL)
  }
  cat_rows("inflorescence_type", y, em)
}

# Statements of the stigma, style or ovary that give the number of carpels
carpel_count <- function(organ, lx) {
  if (organ == "ovary") {
    str_match(lx, paste0("(", cnt, ")-locular"))[1, 2]
  } else {
    m <- str_match(
      lx,
      paste0(
        "^(?:styles|stigmas) (",
        cnt,
        ")(?![\\d.–]| ?mm)|^stigma (?:deeply )?(",
        cnt,
        ")-(?:lobed|parted)|^(?:stigma )?(?:consisting|composed) of (",
        cnt,
        ")\\b|^(?:stigma )?(?:deeply )?(",
        cnt,
        ")-lobed$"
      )
    )[1, -1]
    coalesce(m[1], m[2], m[3], m[4])
  }
}

# Clauses not scored for a reason of their own (question numbers of
# metadata.yml), with the detail of their unmapped row
doubtful <- tribble(
  ~block                              , ~organ           , ~re                   , ~why                                                ,
  "Siraitia siamensis var. siamensis" , "seeds"          , "\\d mm|ellipsoid"    , "size and shape in doubt (DeWilde_2012 question 1)" ,
  "Pilogyne bodinieri"                , "fruits"         , "\\d (mm|cm)"         , "size in doubt (DeWilde_2012 question 1)"           ,
  "Neoalsomitra clavigera"            , "bracts"         , "^to 1 cm long"       , "the basal bracts only"                             ,
  "Zanonia indica subsp. orientalis"  , "inflorescences" , "^flowers solitary"   , "within the panicle"                                ,
  "Coccinia grandis"                  , "lobes"          , "cm across"           , "lobes or whole blade (DeWilde_2012 question 5)"    ,
  "Bayabusua clarkei"                 , "fruits"         , "^ripening green$"    , "unripe colour, the ripe colour scored"             ,
  "Cucurbitaceae"                     , "roots"          , "fibrous or tuberous" , "alternatives over two traits"
)
why_doubtful <- function(block, organ, text) {
  w <- doubtful$why[
    doubtful$block == block &
      doubtful$organ == organ &
      str_detect(str_to_lower(text), doubtful$re)
  ]
  if (length(w)) w[1] else NA_character_
}
# the male raceme marked "(Sumatra)" (DeWilde_2012 question 2)
is_outside <- function(block, sent_organ) {
  block == "Trichosanthes emarginata" & sent_organ == "male inflorescences"
}

score_chunk <- function(cl, block, rank) {
  x <- cl$text
  lx <- str_to_lower(x)
  organ <- cl$organ
  if (
    str_detect(lx, flora_hedge_re) ||
      str_detect(lx, "\\b(unknown|not seen)\\b") ||
      str_detect(lx, compare_re) ||
      is_outside(block, cl$sent_organ) ||
      !is.na(why_doubtful(block, organ, cl$raw))
  ) {
    return(NULL)
  }
  piece <- str_to_lower(cl$piece_text)
  dry <- str_detect(lx, dry_re)
  hairs <- str_detect(lx, "\\bhairs?\\b")
  in_infl <- cl$group == "inflorescences"
  em_fl <- em_sex(cl$sex, "flower")
  em_in <- em_sex(cl$sex, "inflorescence")
  acc <- flora_collector()
  add <- acc$add
  has_dims <- !is.null(flora_grab_dims(x, rng))
  # a chunk that inherits its organ gives a size only when the size comes first
  own_size <- cl$named ||
    str_detect(lx, "^((up )?to |c\\. ?|less than )?[\\d(]") ||
    str_detect(lx, "^in (solitary flowers|flowers in racemes) [\\d(]") ||
    str_detect(lx, "^(rather large|short-shoot) \\d|\\bracemes? (to )?\\d")
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    if (has_dims || hairs || !own_size) {
      return(invisible())
    }
    g <- flora_grab(x, keyword, rng)
    if (!is.na(g)) {
      # "less than 10 mm", "5 mm long or less"
      than <- str_extract(x, "(less than|or less)")
      d <- num_rows(trait, g, em = em, notes = notes, cq_text = x)
      if (!is.na(than)) {
        d <- mutate(d, value_type = "maximum", trait_value_raw = x)
      }
      add(d)
    }
  }
  dims <- \(traits2, em = NA_character_) {
    if (has_dims) add(dim_rows(traits2, x, em))
  }
  # the second dimension of a pair whose width has no trait
  no_width <- \(what) {
    d <- flora_grab_dims(x, rng)
    if (!is.null(d)) {
      add(row(
        NA_character_,
        NA_character_,
        raw = paste(d$parts[2], d$unit),
        notes = flora_unmapped_note(what, "size", "width; candidate trait")
      ))
    }
  }
  # "(sub)annual or with a perennial root" carries the organ "shoots"
  if (
    cl$sent_organ == "habit" && !str_detect(lx, "^root|rootstock|not tuberous")
  ) {
    add(cat_rows("life_history", lx))
  }
  switch(
    organ,
    habit = {
      add(cat_rows("sex_type", lx))
      if (cl$piece == 1) {
        add(growth_form(lx, cl$raw))
        if (str_detect(lx, "climbing or (widely )?creeping")) {
          add(cat_rows("stem_growth_habit", lx))
        }
        h <- str_extract(x, paste0(rng, "\\s?m\\b"))
        if (!is.na(h)) {
          add(num_rows("plant_height_climbing_plant", h, cq_text = "-"))
        }
      }
    },
    bark = {
      bx <- str_remove(lx, "^.*\\bbark ") |>
        str_replace("^with grey bark", "grey")
      add(cat_rows("bark_colour", bx))
      add(cat_rows("bark_texture", bx))
    },
    stems = {
      if (str_detect(lx, flora_hair_re) || str_detect(lx, "\\bglabrous\\b")) {
        if (!str_detect(lx, paste0("^hairs|^almost|", age_re))) {
          add(cat_rows("stem_hairs", str_remove(lx, "\\d.*$")))
        }
      }
      add(cat_rows("stem_shape", lx, em = "stem"))
    },
    roots = {
      d <- str_match(lx, paste0("\\btuber (to ", num, ") cm diameter"))[, 2]
      h <- str_extract(x, paste0(rng, "\\s?m\\b"))
      if (!is.na(d)) {
        add(growth_form(lx, cl$raw))
        add(num_rows("plant_height_climbing_plant", h, cq_text = "-"))
        add(row("storage_organ", "tuber", raw = x))
        add(num_rows("storage_organ_diameter", paste(d, "cm")))
      }
    },
    stipules = add(row(
      "leaf_stipule_presence",
      "absent",
      "stipule_absent",
      raw = x
    )),
    tendrils = if (cl$chunk == 1 && cl$piece == 1) {
      add(row("plant_climbing_mechanism", "tendrils", raw = x))
    },
    petioles = {
      size("petiole_length", "long")
      size("petiole_width", "wide")
    },
    leaves = {
      add(cat_rows("leaf_phyllotaxis", lx))
      if (!str_detect(lx, "\\d")) {
        add(cat_rows("leaf_compoundness", lx))
        add(cat_rows("leaf_lobation", lx))
        add(cat_rows("leaf_shape", lx))
      }
    },
    lamina = ,
    leaflets = ,
    `lateral leaflets` = ,
    `middle leaflet` = {
      em <- cl$leaflet
      if (is.na(em)) {
        # said of the whole blade, no surface named
        if (str_detect(lx, "^(more-or-less )?glabrous$")) {
          add(row("leaf_hairs_adult_leaves", "glabrous", raw = x))
        }
        # "simple or usually 3-foliolate": two states of unequal commonness
        for (part in str_split_1(lx, " or (?=usually \\d)")) {
          add(cat_rows("leaf_compoundness", part))
          add(cat_rows("leaf_lamina_division", part))
        }
        add(cat_rows("leaf_lobation", lx))
        # not "whitish hairs"
        if (str_detect(lx, "glaucous")) {
          add(cat_rows("leaf_glaucousness", lx))
        }
        n <- str_match(lx, paste0("(", cnt, ")-foliolate"))[, 2]
      } else {
        n <- str_match(lx, paste0("^leaflets (", cnt, ")$"))[, 2]
      }
      if (!is.na(n)) {
        add(count_rows("leaflet_count", x, n, cq_text = "-"))
      }
      if (!dry && !str_detect(lx, "\\d (mm|cm)|sized?\\b")) {
        add(cat_rows("leaf_shape", lx, em))
        add(cat_rows("leaf_constitution", lx, em))
      }
      if (is.na(em)) {
        dims(c("leaf_length", "leaf_width"))
        size("leaf_length", "long")
        size("leaf_width", "wide")
        size(
          "leaf_width",
          "(diameter|across)",
          em = if (str_detect(piece, "3–5-foliolate|3- or 5-foliolate")) {
            "compound leaf"
          } else {
            NA_character_
          },
          notes = "Diameter of the blade scored as its width (DeWilde_2012 question 5)."
        )
      } else {
        dims(
          c("leaflet_length", "leaflet_width"),
          em = if (em == "leaflets") NA_character_ else em
        )
      }
    },
    base = add(cat_rows("leaf_base_shape", lx, cl$leaflet)),
    margin = {
      add(cat_rows("leaf_margin", lx, cl$leaflet))
      add(cat_rows("leaf_margin_posture", lx, cl$leaflet))
    },
    apex = if (!str_detect(lx, "\\d|foetid|drying")) {
      add(cat_rows("leaf_apex_shape", lx, cl$leaflet))
    },
    veins = {
      m <- str_match(
        lx,
        paste0(
          "^(?:veins )?(",
          cnt,
          ")[ -]palmate|^main veins (",
          cnt,
          ")$"
        )
      )
      n <- coalesce(m[1, 2], m[1, 3])
      if (!is.na(n)) {
        add(count_rows(
          "leaf_primary_vein_count",
          x,
          n,
          notes = "Number of palmate main veins (DeWilde_2012 question 6)."
        ))
      }
    },
    inflorescences = {
      add(infl_type(lx, em_in))
      add(flower_count(x, lx, em_in))
      size("inflorescence_length", "long", em = em_in)
    },
    rachis = {
      add(infl_type(lx, em_in))
      add(flower_count(x, lx, em_in))
      size(
        "inflorescence_length",
        "long",
        em = paste(em_in, "rachis"),
        notes = if (str_detect(piece, "raceme")) {
          "Length of the raceme, its peduncle measured apart."
        } else {
          NA_character_
        }
      )
    },
    peduncle = if (cl$group != "fruits") {
      size("inflorescence_peduncle_length", "long", em = em_in)
    },
    bracts = {
      em <- paste(if (in_infl) em_in else em_fl, "bract")
      dims(c("flower_bract_length", "flower_bract_width"), em)
      size("flower_bract_length", "(long|or less)", em)
      size("flower_bract_width", "wide", em)
      size(
        "flower_bract_width",
        "diameter",
        em,
        "Diameter of the round bract scored as its width."
      )
    },
    pedicel = {
      em <- case_when(
        str_detect(lx, "solitary flowers") ~ "male flower (solitary)",
        str_detect(lx, "in racemes") ~ "male flower (in raceme)",
        in_infl ~ em_sex(cl$sex, "flower"),
        TRUE ~ em_fl
      )
      size("pedicel_length", "long", em)
    },
    bud = {
      size("bud_length", "long", em = paste(em_fl, "bud"))
      size(
        "bud_width",
        "diameter",
        em = paste(em_fl, "bud"),
        notes = "Diameter scored as bud_width."
      )
    },
    flowers = {
      if (!hairs) {
        add(cat_rows("flower_shape", lx, em_fl))
      }
      m <- str_match(lx, "(\\d)-merous")[, 2]
      if (!is.na(m)) {
        add(count_rows("flower_perianth_merism", x, m, em = em_fl))
      }
      if (str_detect(lx, "zygomorphic")) {
        add(cat_rows("flower_perianth_symmetry", lx))
      }
      if (!str_detect(lx, paste0(marking_re, "|inside|bract|\\d"))) {
        add(cat_rows("flower_colour", lx, em_fl))
      }
      if (
        str_detect(lx, "solitary|\\bsingle\\b|raceme|panicle") &&
          !str_detect(lx, "fascicled")
      ) {
        add(infl_type(str_replace(lx, "\\bsingle\\b", "solitary"), em_in))
        size("inflorescence_length", "long", em = em_in)
      }
      if (cl$chunk == 1 || str_detect(lx, "grouped")) {
        add(flower_count(x, lx, em_in))
      }
      # "including ovary 15–20 mm long"
      if (str_detect(lx, "^including ovary")) {
        add(num_rows(
          "flower_length",
          str_extract(x, paste0(rng, " mm")),
          em = em_fl,
          notes = "Length includes the ovary."
        ))
      }
    },
    `calyx and corolla` = {
      if (!str_detect(lx, "caducous|5-merous")) {
        add(cat_rows("flower_shape", lx, em_fl))
        add(cat_rows("flower_colour", lx, em_fl))
        size("flower_length", "long", em_fl, "Length of the calyx and corolla.")
      }
      m <- str_match(lx, "(\\d)-merous")[, 2]
      if (!is.na(m)) {
        add(count_rows("flower_perianth_merism", x, m, em = em_fl))
      }
    },
    corolla = {
      add(cat_rows("flower_shape", lx, em_fl))
      if (!str_detect(lx, marking_re)) {
        add(cat_rows("flower_colour", lx, em_fl))
      }
      n <- str_match(lx, "^(\\d)-lobed$")[, 2]
      if (!is.na(n)) {
        add(count_rows(
          "flower_perianth_merism",
          x,
          n,
          em = em_fl,
          notes = "Number of corolla lobes (Mabberley_2007 question 3)."
        ))
      }
      size("flower_length", "long", em = paste(em_fl, "corolla"))
      size("flower_diameter", "diameter", em = em_fl)
    },
    `corolla lobes` = if (str_detect(lx, "fused")) {
      add(cat_rows("flower_petal_fusion", lx, em_fl))
    },
    `receptacle tube` = {
      em <- str_remove(paste(em_fl, "receptacle tube"), "^NA ")
      dims(c("flower_tube_length", NA), em)
      no_width("receptacle tube")
      size("flower_tube_length", "long", em)
    },
    sepals = {
      if (str_detect(lx, "^(sepals )?free$")) {
        add(row(
          "flower_perianth_fusion_categorical",
          "sepals free",
          "perianth_parts_unfused",
          em = em_fl,
          raw = x
        ))
      }
      dims(c("flower_sepal_length", "flower_sepal_width"), em_fl)
      size("flower_sepal_length", "long", em_fl)
      size("flower_sepal_width", "wide", em_fl)
    },
    petals = {
      n <- str_match(lx, "^petals (\\d)$")[, 2]
      if (!is.na(n)) {
        add(count_rows(
          "flower_perianth_merism",
          x,
          n,
          em = em_fl,
          notes = "Number of petals (Mabberley_2007 question 3)."
        ))
      }
      if (!str_detect(lx, "\\d|\\bapex\\b|nearly|almost|longer than")) {
        add(cat_rows("flower_petal_shape", lx, em_fl))
        if (!str_detect(lx, "veined|clawed")) {
          add(cat_rows("flower_petal_fusion", lx, em_fl))
        }
        if (!str_detect(lx, paste0(marking_re, "|\\b(in|out)side\\b"))) {
          add(cat_rows("flower_colour", lx, em_fl))
        }
      } else if (str_detect(lx, "nearly|almost") && !str_detect(lx, "\\d")) {
        add(cat_rows("flower_colour", lx, em_fl))
      }
      dims(c("flower_petal_length", "flower_petal_width"), em_fl)
      size("flower_petal_length", "long", em_fl)
    },
    stamens = {
      n <- str_match(
        str_replace(lx, "^(stamens 3) or stamens 5$", "stamens 3–5"),
        paste0("^stamens (", cnt, ")(?![\\d.–]| ?mm)")
      )[, 2]
      if (!is.na(n)) {
        add(count_rows("flower_fertile_stamens_count", x, n, em = em_fl))
      }
    },
    filaments = {
      size("flower_filament_length", "long", em_fl)
      if (str_detect(lx, "\\b(free|fused|united|connate)\\b")) {
        s <- c(
          if (str_detect(lx, "\\b(fused|united|connate)\\b")) "connate",
          if (str_detect(lx, "\\bfree\\b")) "free"
        )
        add(row(
          "flower_filament_fusion_categorical",
          paste(
            unique(str_extract_all(lx, "\\b(free|fused|united|connate)\\b")[[
              1
            ]]),
            collapse = " "
          ),
          paste(s, collapse = " "),
          cq = str_match(lx, flora_qual_re)[, 2],
          em = em_fl,
          raw = x
        ))
      }
    },
    anthers = {
      size("flower_anther_length", "long", em_fl)
      add(cat_rows("flower_anther_attachment", lx, em_fl))
      add(cat_rows("flower_anther_orientation", lx, em_fl))
      add(cat_rows("flower_anther_dehiscence", lx, em_fl))
    },
    locules = {
      if (!str_detect(lx, "lateral, ")) {
        add(cat_rows("flower_anther_orientation", lx, em_fl))
        add(cat_rows("flower_anther_dehiscence", lx, em_fl))
      }
    },
    connective = {
      ext <- case_when(
        lx == "not produced" ~ "absent",
        str_detect(lx, "\\bwith short [\\d.]+ mm projection") ~
          "short_extension"
      )
      if (!is.na(ext)) {
        add(row(
          "flower_anther_connective_extension",
          str_extract(lx, "not produced|short .*projection"),
          ext,
          em = em_fl,
          raw = x
        ))
      }
    },
    receptacle = ,
    disc = if (str_detect(lx, "\\bnectariferous\\b")) {
      add(row(
        "flower_nectar_production",
        "nectariferous",
        "nectar_produced",
        em = em_fl,
        raw = x
      ))
    },
    ovary = {
      add(cat_rows("flower_ovary_position", lx, em_fl))
      dims(c("flower_ovary_length", "flower_ovary_width"), em_fl)
      size("flower_ovary_length", "long", em_fl)
      size("flower_ovary_width", "wide", em_fl)
      size(
        "flower_ovary_width",
        "diameter",
        em_fl,
        "Diameter scored as flower_ovary_width."
      )
      n <- carpel_count("ovary", lx)
      # the false walls of Hodgsonia: "(secondarily) 6-locular"
      if (!is.na(n) && !str_detect(cl$raw, "secondarily")) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          n,
          em = em_fl,
          notes = "Ovary locules, one per carpel (DeWilde_2012 question 7)."
        ))
      }
    },
    ovules = {
      place <- c(
        if (str_detect(lx, "\\bparietal\\b")) "parietal",
        if (str_detect(lx, "\\bapical(ly)?\\b")) "apical"
      )
      if (length(place)) {
        add(row(
          "flower_gynoecium_placentation",
          paste(place, collapse = " "),
          em = em_fl,
          raw = x
        ))
      }
      n <- str_match(
        lx,
        "^each locule with (?:apically )?(\\d) (?:hanging|pendulous) ovules"
      )[, 2]
      if (!is.na(n)) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          n,
          em = em_fl,
          notes = "Ovules per locule, one locule per carpel."
        ))
      }
    },
    style = {
      size("flower_style_length", "long", em_fl)
      add(cat_rows("flower_style_shape", lx, em_fl))
      n <- carpel_count("style", lx)
      if (!is.na(n)) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          n,
          em = em_fl,
          notes = "Number of styles, one per carpel (DeWilde_2012 question 7)."
        ))
      }
    },
    stigma = {
      size("flower_stigma_length", "long", em_fl)
      n <- carpel_count("stigma", lx)
      if (!is.na(n)) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          n,
          em = em_fl,
          notes = "Number of stigmas or stigma lobes, one per carpel (DeWilde_2012 question 7)."
        ))
      }
    },
    fruits = {
      em <- case_when(
        block != "Scopellaria marginata" ~ NA_character_,
        cl$narrow ~ "narrowly ellipsoid fruit",
        str_detect(lx, "\\d|globose or") ~ "globose or ellipsoid fruit"
      )
      core <- str_remove(lx, "^(or )?(ripe )?fruits? ")
      add(cat_rows("fruit_type", core))
      add(cat_rows("fruit_dehiscence", core))
      dims(c("fruit_length", "fruit_width"), em)
      size("fruit_length", "long", em)
      size("fruit_width", "wide", em)
      size("fruit_width", "diameter", em, "Diameter scored as fruit_width.")
      if (!dry && !str_detect(core, "\\bat apex\\b")) {
        add(cat_rows("fruit_shape", str_remove(core, "\\d.*$"), em))
        if (!str_detect(core, "\\d (mm|cm)")) {
          add(cat_rows("fruit_surface_texture", core))
        }
      }
      if (str_detect(core, "ripening dry") || !dry) {
        add(cat_rows("fruit_fleshiness", core))
      } else if (str_detect(core, "\\bdry berry\\b")) {
        add(row("fruit_fleshiness", "dry", raw = x))
      }
      if (
        str_detect(core, paste0("\\bglabrous\\b|", flora_hair_re)) &&
          !str_detect(piece, "glabrescent|becoming|later|at first")
      ) {
        add(cat_rows("fruit_surface_hairs", str_remove(core, "\\d.*$")))
      }
      # the ripe colour: from the word "ripening" on
      ripe <- str_extract(core, "\\b(ripening|ultimately) .*$") |>
        str_remove("^.*, then |^.*\\bthen ")
      if (is.na(ripe) && cl$ripe_before) {
        ripe <- str_extract(
          core,
          "^(then |pale |or rarely )?[a-z]+( or [a-z]+)?$"
        )
      }
      if (is.na(ripe) && !cl$ripe_stated && !hairs) {
        add(add_note(
          cat_rows(
            "fruit_colour",
            if (str_detect(core, paste0(marking_re, "|\\d|pubescent"))) {
              "-"
            } else {
              core
            }
          ),
          "Ripeness not stated (Kochummen_1995_2 question 3)."
        ))
      } else if (!is.na(ripe)) {
        add(cat_rows("fruit_colour", ripe))
        if (str_detect(core, "\\bripening glossy\\b")) {
          add(cat_rows("fruit_surface_reflectivity", core))
        }
      }
    },
    exocarp = ,
    pericarp = {
      add(cat_rows(
        "fruit_constitution",
        if (dry) "-" else str_remove(lx, "^with age leaving the "),
        organ
      ))
      if (!dry) {
        add(cat_rows("fruit_surface_texture", lx))
      }
      size(
        "fruit_wall_thickness",
        "thick",
        em = organ,
        notes = if (organ == "exocarp") {
          "Thickness of the exocarp only."
        } else {
          "Pericarp thickness scored as fruit_wall_thickness."
        }
      )
      if (str_detect(lx, "^when dry c\\.")) {
        add(num_rows(
          "fruit_wall_thickness",
          str_extract(x, paste0(rng, " mm")),
          em = organ,
          notes = "Thickness of the dry pericarp."
        ))
      }
    },
    seeds = if (cl$group == "seeds") {
      n <- str_match(
        lx,
        paste0("^seeds? (?:usually )?(c\\. )?(", cnt, ")( per fruit)?$")
      )[, 3]
      if (!is.na(n)) {
        add(count_rows("seeds_per_fruit", x, n))
      }
      size("seed_length", "long")
      size("seed_width", "wide")
      size(
        "seed_width",
        "(diameter|across)",
        notes = "Diameter scored as seed_width."
      )
      size("seed_height", "thick", notes = "Thickness scored as seed_height.")
      if (!dry && !str_detect(lx, "\\d (mm|cm)")) {
        core <- str_remove(lx, "^seeds? ")
        add(cat_rows("seed_shape", core))
        add(cat_rows("seed_surface_texture", core))
        add(cat_rows("seed_surface_reflectivity", core))
        if (str_detect(core, "\\bhairy\\b")) {
          add(row("seed_surface_hairs", "hairy", "hairs", raw = x))
        } else {
          add(cat_rows("seed_colour", core))
        }
      } else if (str_detect(lx, "\\bhairy$")) {
        add(row("seed_surface_hairs", "hairy", "hairs", raw = x))
      }
    },
    testa = add(cat_rows("seed_colour", lx)),
    `seed faces` = add(cat_rows("seed_surface_texture", lx)),
    `seed wing` = if (
      !str_detect(lx, "absent|without|\\bnot\\b|unwinged|wing-like|wing \\d")
    ) {
      add(cat_rows("dispersal_appendage", lx))
    }
  )
  d <- bind_rows(acc$rows())
  # sepals and petals measured "at base" are not measured at their widest
  if (NROW(d) && str_detect(lx, "\\d (mm|cm)( wide)? at (the )?base")) {
    wide <- d$trait %in% c("flower_sepal_width", "flower_petal_width")
    d$notes[wide] <- str_squish(
      paste(coalesce(d$notes[wide], ""), "Width at the base.")
    )
  }
  d
}

# ---- one description ---------------------------------------------------------------

# Hairs of the leaf blade are read over all chunks of the leaf sentences.
add_leaf_hairs <- function(cl) {
  h <- cl |>
    filter(sent_organ == "leaves") |>
    mutate(
      organ = if_else(organ == "both surfaces", "lamina", organ),
      text = text |>
        str_remove("(?i)^laminas? ") |>
        str_replace("(?i)^upper and lower surface\\b", "both surfaces") |>
        str_remove_all("more-or-less |, at least.*") |>
        str_replace("(.*) on upper surface", "above \\1")
    ) |>
    mutate(
      # "hispid or scabrous-hairy" is hairy either way
      text = if (any(str_detect(text[organ != "petioles"], "glabr"))) {
        text
      } else {
        str_remove_all(text, "\\b(or|mostly|only|variously) ")
      }
    ) |>
    flora_leaf_hairs()
  either <- which(str_detect(cl$text, "^both surfaces glabrous or hairy$"))
  if (is.null(h) && length(either)) {
    h <- list(
      ids = cl$id[either],
      row = cat_rows("leaf_hairs_adult_leaves", "glabrous or hairy")
    )
  }
  cl$used <- cl$id %in% h$ids
  if (!is.null(h)) {
    h$row$trait_value_raw <- paste(cl$raw[cl$used], collapse = ", ")
    i <- match(h$ids[1], cl$id)
    cl$rows[[i]] <- bind_rows(cl$rows[[i]], h$row)
  }
  cl
}

detail_of <- function(block, organ, raw, text) {
  lt <- str_to_lower(text)
  coalesce(
    map2_chr(organ, raw, \(o, t) why_doubtful(block, o, t)),
    case_when(
      str_detect(raw, "elsewhere|\\bin (Asia|Africa|subsp)|China|Sumatra") ~
        "names a state outside the region",
      str_detect(lt, "\\b(unknown|not seen)\\b") ~ "organ not seen",
      str_detect(lt, compare_re) ~ "comparison only",
      str_detect(lt, dry_re) ~ "state of the dried specimen",
      organ == "probract" ~ "probract; candidate trait",
      organ == "tendrils" & str_detect(lt, "branched") ~
        "tendril branching; candidate trait",
      organ == "tendrils" & str_detect(lt, "adhesive") ~
        "adhesive discs; candidate trait",
      organ == "cystoliths" ~ "cystoliths; candidate trait",
      organ == "disc" ~ "floral disc; candidate trait",
      organ == "synandrium" ~ "synandrium; candidate trait",
      organ == "staminodes" ~ "staminodes; candidate trait",
      organ == "petal threads" ~ "petal fringe; candidate trait",
      organ == "receptacle tube" & str_detect(lt, "wide|diameter|across") ~
        "width; candidate trait",
      organ == "fruit stalk" ~ "fruit stalk; candidate trait",
      organ == "pulp" ~ "fruit pulp; candidate trait",
      organ == "seed wing" ~ "seed wing; candidate trait",
      organ == "stems" & str_detect(lt, "\\d\\)? (mm|cm)") ~
        "climbing stem diameter",
      TRUE ~ ""
    )
  )
}
organ_label <- \(organ) {
  if_else(
    organ %in% c("base", "margin", "apex", "acumen", "lobes", "veins"),
    paste("leaf", organ),
    organ
  )
}

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text) |>
    mutate(id = row_number()) |>
    group_by(sentence) |>
    mutate(
      ripe_here = group == "fruits" & str_detect(text, "ripening|ultimately"),
      ripe_stated = any(ripe_here),
      narrow = cumany(str_detect(text, "^or fruits narrowly"))
    ) |>
    group_by(sentence, piece) |>
    mutate(
      ripe_before = cumany(ripe_here) & !ripe_here,
      piece_qualified = lag(
        cumany(str_detect(str_to_lower(text), flora_qual_re)),
        default = FALSE
      )
    ) |>
    ungroup()
  # "margin mostly entire" of a genus is said of all its leaflets
  if (p$rank == "genus") {
    cl$leaflet <- NA_character_
  }
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    d <- score_chunk(as.list(cl[i, ]), p$block, p$rank)
    if (NROW(d)) d else NULL
  })
  # One carpel number per description: the ovary comes before the style and
  # stigma, whose number repeats it.
  carpel <- "flower_structural_carpels_count"
  has_carpel <- which(map_lgl(cl$rows, \(d) any(d$trait %in% carpel)))
  cl$rows[has_carpel[-1]] <- map(
    cl$rows[has_carpel[-1]],
    \(d) filter(d, trait %notin% carpel)
  )
  # a chunk that is one aside has no text left to look up
  cl <- add_leaf_hairs(cl) |>
    mutate(text = if_else(text == "", raw, text)) |>
    flora_chunk_pages(text, p)
  scored <- map_int(cl$rows, NROW) > 0
  mapped <- cl |>
    filter(scored) |>
    select(
      sentence,
      piece,
      pdf_page,
      printed_page,
      rows,
      piece_text,
      piece_qualified,
      chunk_raw = raw,
      chunk_text = text
    ) |>
    unnest(rows) |>
    # the raw value is the whole chunk with its asides, but one size of it
    mutate(
      trait_value_raw = case_when(
        trait == "leaf_hairs_adult_leaves" ~ trait_value_raw,
        value_type == "mode" ~ chunk_raw,
        str_to_lower(trait_value_raw) == str_to_lower(chunk_text) ~ chunk_raw,
        TRUE ~ trait_value_raw
      )
    ) |>
    # "20–30 cm diameter" printed twice in one sentence; repeated words are
    # merged later, with the text of both chunks
    distinct(
      if_else(value_type == "mode", chunk_raw, ""),
      trait,
      entity_measured,
      trait_value,
      value_type,
      unit,
      cq,
      .keep_all = TRUE
    ) |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(cq = flora_usually(cq, value_type == "mode")) |>
    ungroup() |>
    select(-sentence, -piece, -chunk_raw, -chunk_text)
  unscored <- cl |>
    filter(!scored, !used, !flora_label_only(raw, piece_text)) |>
    select(organ, raw, text, piece_text, pdf_page, printed_page)
  asides <- cl |>
    filter(scored | used) |>
    mutate(raw = map(raw, asides_of)) |>
    select(organ, raw, piece_text, pdf_page, printed_page) |>
    unnest(raw) |>
    mutate(text = raw)
  unmapped <- bind_rows(unscored, asides) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = raw,
      piece_text,
      notes = flora_unmapped_note(
        organ_label(organ),
        flora_character_of(raw),
        detail_of(p$block, organ, raw, text)
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped, unmapped) |>
    mutate(
      block = p$block,
      rank = p$rank,
      source_section = "Description",
      across(
        c(trait_value_raw, piece_text),
        \(x) str_replace_all(x, fixed("subfam.~"), "subfam. ")
      )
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
  filter(section == "Description", !str_detect(text, "^Monotypic genus")) |>
  mutate(text = flora_apply_fixes(text, fixes))
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 49)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

later_unmapped <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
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

infra <- c("species", "subspecies", "variety", "forma")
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

# Organs the text calls unknown take no copied values.
unknown <- tribble(
  ~block                     , ~field            , ~re                      ,
  "Bayabusua clarkei"        , "entity_measured" , "^female flower"         ,
  "Momordica clarkeana"      , "entity_measured" , "^female flower"         ,
  "Momordica clarkeana"      , "trait"           , "stamen|filament|anther" ,
  "Trichosanthes borneensis" , "entity_measured" , "^female flower"         ,
  "Trichosanthes emarginata" , "entity_measured" , "^female flower"         ,
  "Trichosanthes emarginata" , "trait"           , "^sex_type$"             ,
  "Trichosanthes elmeri"     , "trait"           , "^flower_(petal|colour)" ,
  "Trichosanthes wawrae"     , "trait"           , "^flower_(petal|colour)" ,
  "Kedrostis monosperma"     , "entity_measured" , "^male flower"
)
blocked <- \(d) {
  hit <- pmap(unknown, \(block, field, re) {
    d$block == block & str_detect(coalesce(d[[field]], ""), re)
  })
  d[!reduce(hit, `|`), ]
}

# "Dioecious" of the genus is the usual state of a species that is only
# "occasionally monoecious", so that row does not bar the copy.
rare_monoecious <- own |>
  filter(rank %in% infra, trait == "sex_type", cq %in% flora_rare_q) |>
  pull(block)
stopifnot(length(rare_monoecious) == 3)

inherited <- flora_inherit_infraspecific(own, members) |>
  select(-rank) |>
  blocked()
copied <- flora_copy_down(
  higher_rows = filter(own, rank %in% c("family", "genus")),
  own_rows = bind_rows(own, left_join(inherited, taxa, by = "block")) |>
    filter(!(block %in% rare_monoecious & trait %in% "sex_type")),
  members = members
) |>
  blocked() |>
  mutate(
    .usual = block %in% rare_monoecious & trait == "sex_type",
    cq = if_else(.usual, "usually", cq),
    notes = if_else(
      .usual,
      paste(notes, "The species text adds the rarer 'monoecious'."),
      notes
    ),
    .usual = NULL
  )
message("Not copied down:")
print(attr(copied, "rejected"), n = 80)

# "Subfam. Cucurbitoideae -- ... Fruit a juicy or dry pepo. Fourteen genera
# occur in Peninsular Malaysia: ..." (p. 58). The genera without a fruit type
# of their own, and their species, take it from there (DeWilde_2012 question
# 3).
pepo_genera <- c(
  "Coccinia",
  "Gymnopetalum",
  "Hodgsonia",
  "Kedrostis",
  "Luffa",
  "Melothria",
  "Momordica",
  "Mukia",
  "Neoachmandra",
  "Pilogyne",
  "Scopellaria",
  "Siraitia",
  "Solena",
  "Trichosanthes"
)
typed <- bind_rows(own, inherited, copied) |>
  filter(trait == "fruit_type") |>
  pull(block)
pepo <- desc_paras |>
  filter(word(block, 1) %in% pepo_genera, block %notin% typed) |>
  transmute(
    block,
    rank,
    rank_scored_from = "family",
    trait = "fruit_type",
    trait_value_raw = "Fruit a juicy or dry pepo",
    trait_value = "pepo",
    trait_value_clean = "pepo",
    value_type = "mode",
    source_section = "Family Taxonomy",
    pdf_page = 8L,
    printed_page = 58L,
    notes = "Stated for subfam. Cucurbitoideae and its 14 listed genera (p. 58)."
  )
stopifnot(
  length(pepo_genera) == 14,
  str_detect(
    str_flatten(filter(paras, block == "Cucurbitaceae")$text, " "),
    pepo_genera
  )
)

# Values that may come from, or are stated for, plants outside the region
abroad <- function(block, entity, raw) {
  case_when(
    block == "Trichosanthes emarginata" & str_detect(entity, "^male flower") ~
      paste(
        "The text does not say whether these flowers come from Peninsular",
        "Malaysia or Sumatra (DeWilde_2012 question 2)."
      ),
    block == "Siraitia siamensis var. siamensis" &
      str_detect(raw, "\\(China\\)") ~
      "Stated for plants from China."
  )
}

# Not native in Peninsular Malaysia
no_region <- c(
  "Luffa aegyptiaca" = "Cultivated and naturalised, not native.",
  "Melothria pendula" = "Introduced and naturalised, not native."
)

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  inherited,
  copied,
  pepo,
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  mutate(
    .abroad = if_else(
      is.na(rank_scored_from) & !is.na(trait),
      abroad(block, entity_measured, coalesce(piece_text, "")),
      NA_character_
    )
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
        taxon_name %notin% names(no_region) &
        is.na(.abroad),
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
      coalesce(str_c(notes, " ", .abroad), .abroad, notes)
    ),
    source_id = NA_character_
  ) |>
  bind_rows(manual) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  flora_copy_genus_facts(taxa$block) |>
  arrange(
    match(taxon_rank, c("family", "genus", infra)),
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

uses_only <- "Cultivated; named only under the family's Uses (pp. 58--59)."
named_only <- tribble(
  ~taxon_name                                    , ~taxon_rank , ~status      , ~flag                                                                   ,
  "Benincasa pruriens forma hispida"             , "forma"     , "cultivated" , uses_only                                                               ,
  "Citrullus lanatus"                            , "species"   , "cultivated" , uses_only                                                               ,
  "Cucumis melo"                                 , "species"   , "cultivated" , uses_only                                                               ,
  "Cucumis sativus forma sativus"                , "forma"     , "cultivated" , uses_only                                                               ,
  "Cucurbita maxima"                             , "species"   , "cultivated" , uses_only                                                               ,
  "Cucurbita moschata"                           , "species"   , "cultivated" , uses_only                                                               ,
  "Cucurbita pepo"                               , "species"   , "cultivated" , uses_only                                                               ,
  "Lagenaria siceraria"                          , "species"   , "cultivated" , uses_only                                                               ,
  "Luffa acutangula"                             , "species"   , "cultivated" , "Cultivated; compared with L. aegyptiaca in the genus Note (p. 92)."    ,
  "Momordica charantia forma charantia"          , "forma"     , "cultivated" , uses_only                                                               ,
  "Sechium edule"                                , "species"   , "cultivated" , uses_only                                                               ,
  "Trichosanthes cucumerina var. anguina"        , "variety"   , "cultivated" , uses_only                                                               ,
  "Gynostemma pentaphyllum forma simplicifolium" , "forma"     , "named only" , "Occurs with the typical form; only 'simple leaves' is stated (p. 85)." ,
  "Siraitia grosvenorii"                         , "species"   , "not scored" , "Imported dried fruit only (pp. 59, 121)."                              ,
  "Mukia javanica"                               , "species"   , "not scored" , "Not yet found in Peninsular Malaysia (p. 107)."                        ,
  "Diplocyclos palmatus"                         , "species"   , "not scored" , "Likely, but not recorded from Peninsular Malaysia (p. 60)."
)
n_mapped <- out |>
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
flags <- taxa |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = if_else(
      block %in% names(no_region),
      "cultivated or naturalised",
      "accepted"
    ),
    flag = coalesce(unname(no_region[block]), "")
  ) |>
  bind_rows(named_only) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
stopifnot(
  setdiff(manual$taxon_name, c(flags$taxon_name, desc_paras$block)) == ""
)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
