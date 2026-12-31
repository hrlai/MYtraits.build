# Beentje_2021: extract traits from the Flora of Peninsular Malaysia treatment
# of Compositae (H.J. Beentje 2021, Series II, vol. 8: 3--142). Input is the
# PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Beentje_2021/raw/trait_data.csv      mapped and unmapped records
#   data/Beentje_2021/raw/unmapped_terms.csv  summary of unmapped records
#   data/Beentje_2021/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Staples_2015: each description is split into sentences,
# ";" pieces and "," chunks. A chunk takes the organ it starts with, else the
# organ of the chunk before it. Scorers run per organ; every chunk that scores
# nothing stays as an unmapped row. Later sections are kept one sentence per
# row. Rows read by hand (raw/manual_rows.csv) replace the parser's rows for
# the same taxon and trait. Keys and figure captions are not read.
#
# Flower heads (rule in references/scoring_rules.md, "Flower heads";
# question numbers are those of metadata.yml):
# - The head is the inflorescence, a floret is the flower (question 1).
#   entity_measured keeps apart the single head ("flower head") and the panicle
#   or corymb of heads ("head cluster", "glomerule").
# - Kinds of floret stay apart: ray, disc, outer (also "marginal") and inner
#   (also "central") florets.
# - Phyllaries and paleae are bracts, the involucre is measured as a whole
#   (question 2).
# - The size of a ray or ligule waits for traits of its own (question 3).
# - The pappus is the calyx: its length is a sepal length. It is also a
#   dispersal appendage, unless absent, early falling or only a rim (question 4).
# - The sex of the plant is not worked out from the florets (question 8).
# - Teeth of rays and ligules are not counted as petals.
suppressPackageStartupMessages(library(tidyverse))
source("data/Beentje_2021/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Beentje_2021/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  bark_colour = c("\\bpale brown\\b" = "brown_light"),
  stem_growth_habit = c(
    "\\bsemi-(erect|procumbent)\\b" = "decumbent",
    "\\berect\\b" = "erect",
    "\\b(ascending|decumbent)\\b" = "decumbent",
    "\\b(prostrate|procumbent)\\b" = "prostrate",
    "\\b(sprawling|straggling|straggly)\\b" = "sprawling",
    "\\b(climbing|twining)\\b" = "climbing",
    "\\bcreeping\\b" = "creeping",
    "\\bspreading\\b" = "spreading",
    "\\bstoloniferous\\b" = "stoloniferous",
    "\\bmat-forming\\b" = "mat-forming",
    "\\brosette\\b" = "rosette",
    "\\bslender\\b" = "slender"
  ),
  stem_branching_form = c(
    "\\bmuch[- ]branched\\b|\\bquite branched\\b" = "much-branched",
    "\\b(not much|hardly|sparsely) branched\\b" = "sparsely-branched",
    "\\b(simple|unbranched)\\b" = "unbranched",
    "\\bmany-stemmed\\b" = "many-stemmed",
    "\\bbranched\\b" = "branched"
  ),
  # "scrambling" alone is not climbing (scoring_rules.md, Climbers)
  plant_climbing_mechanism = c("\\btwining\\b" = "twining"),
  leaf_arrangement = c("\\bscattered-\\w+" = ""),
  stem_shape = c(
    "\\bslightly angular\\b" = "",
    "\\brounded\\b" = "terete",
    "\\bwith winged branches\\b" = "winged"
  ),
  leaf_shape = c(
    "\\belliptic with two small side lobes\\b" = "",
    "\\bobovate to oblanceolate\\b" = "obovate oblanceolate",
    "\\brhomb(ic|oid)\\b" = "rhomboidal",
    "\\btriangular\\b" = "triangular",
    "\\bpanduriform\\b" = "",
    "\\blyrate-pinnatifid\\b" = ""
  ),
  leaf_base_shape = c(
    "\\bsub-?hastate\\b" = "hastate",
    "\\bnarrow(ed|ing)\\b" = "",
    "\\bsub-?auriculate\\b" = "auriculate"
  ),
  leaf_margin = c(
    "\\bmucronate-denticulate\\b|\\bmucronulate-dentate\\b" = "toothed_dentate",
    "\\bwith (upcurved|carnose|mucronate|few) teeth\\b" = "",
    "\\bminutely ciliate\\b" = ""
  ),
  leaf_apex_shape = c("\\bmucronate obtuse\\b" = "obtuse"),
  leaf_lobation = c(
    "\\bpinnato?-?lyrately\\b|\\bbilobed\\b" = "",
    "\\bunlobed\\b|\\bentire\\b" = "unlobed",
    "\\b(slightly|shallowly) lobed\\b" = "lobed_shallow",
    "\\bdeeply ([\\w–-]+ )?[\\w–-]*lobed\\b" = "lobed_deep",
    "\\bpinnatilobed\\b" = "lobed",
    "\\balmost lobed\\b" = "",
    "\\b([\\d–]+-)?lobed\\b" = "lobed"
  ),
  leaf_lamina_division = c(
    "\\b1–2-pinnatipartite\\b" = "pinnatipartite bipinnatipartite",
    "\\bpinnatipartite\\b" = "pinnatipartite",
    "\\bpinnatisect\\b" = "pinnatisect",
    "\\b2-pinnately lobed\\b" = "bipinnatipartite",
    "\\b(lyrat[eo]|lyrato?)-pinnat(ifid|ely lobed)\\b" = "pinnatifid",
    "\\bpinnato-lyrately [\\d–]+-lobed\\b" = "pinnately_lobed",
    "\\bpinnately [\\d–]+-lobed\\b|\\bpinnatilobed\\b" = "pinnately_lobed"
  ),
  leaf_constitution = c("\\bsub-?succulent\\b" = "fleshy"),
  inflorescence_type = c(
    "\\bsolitary\\b|\\bcompound secondary heads\\b" = "",
    "\\bon axillary branches\\b" = "",
    "\\b(thyrsoid|corymbiform|corymbose|sub-corymbose|spiciform|paniculate-corymbose|paniculate) (?=(compound |cymose |leafy )*(cymes|panicles?|corymbs|clusters|inflorescences?))" = "",
    "\\bcymose (?=panicles?)" = "",
    "\\bterminating (lateral )?branches\\b" = "terminal",
    "\\bupper-axillary\\b|\\bleaf[- ]axils\\b|\\bin (upper )?axils\\b" = "axillary",
    "\\bterminal and axillary\\b|\\bterminal or axillary\\b" = "terminal axillary",
    "\\bcorymb(s|ose)?\\b" = "corymb"
  ),
  flower_colour = c(
    "\\blavender\\b" = "blue_purple",
    "\\bbrick-red\\b" = "red_brown",
    "\\bgold(en)?\\b" = "yellow_orange",
    "\\bpink-purple\\b" = "pink blue_purple"
  ),
  flower_shape = c(
    "\\bpseudo-ligulate\\b" = "",
    "\\bligulate\\b" = "ligulate",
    "\\b(cylindric|almost cylindrical|narrowly cylindric)\\b" = "tubulate",
    "\\bsub-?urceolate\\b" = "urceolate",
    "\\bfunnel-form\\b" = "funnelform"
  ),
  flower_anther_colour = c(
    "\\bbrown-black\\b" = "brown black",
    "\\bblack\\b" = "black",
    "\\bbrown\\b" = "brown",
    "\\byellow\\b" = "yellow",
    "\\blilac\\b" = "purple"
  ),
  flower_style_colour = c(
    "\\bblue\\b" = "blue",
    "\\bwhite\\b" = "white",
    "\\bmauve\\b" = "pink",
    "\\bpurple\\b" = "purple",
    "\\byellow\\b" = "yellow"
  ),
  fruit_type = c("\\bachenes?\\b" = "achene"),
  fruit_colour = c(
    "\\bblackish\\b" = "black",
    "\\bgrey-brown\\b" = "grey brown",
    "\\bstraw-coloured\\b" = "yellow"
  ),
  fruit_shape = c(
    "\\b(slightly|somewhat|more-or-less|sometimes) (compressed|flattened|curved)\\b" = "",
    "\\bflattened or not\\b" = "",
    "\\b(laterally )?compressed\\b|\\bflattened\\b|\\bflat\\b" = "flattened",
    "\\blinear-oblong\\b" = "linear oblong",
    "\\blinear\\b" = "linear",
    "\\bobconic\\b" = "obconical",
    "\\bconvex\\b" = ""
  ),
  fruit_surface_texture = c(
    "\\bnot distinctly\\b" = "",
    "\\bstriate-sulcate\\b" = "ribbed grooved",
    "\\bribs\\b|\\b(few|many|\\d+)?-?ribbed\\b" = "ribbed",
    "\\bmuricate\\b" = "spiny",
    "\\b(papillose|verrucose|warty|tuberculate)\\b" = "bumpy",
    "\\bstriate\\b" = "ribbed"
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
    str_replace_all("[‘’]", "'") |>
    # "Leaves: petiole ...", "Leaves alternate: lamina ..."
    str_replace_all(
      paste0(
        ": (?=(petioles?|(the )?lamina|involucre|outer florets|rosette leaves)",
        "\\b)"
      ),
      "; "
    ) |>
    str_replace_all(" \\((rarely [^()]*)\\)", ", \\1") |>
    str_replace_all("\\bup to (?=\\d)", "to ") |>
    str_replace_all("Perennial, (?=short-lived)", "Perennial ") |>
    str_replace_all(", (?=basal lobes)", "; ") |>
    # "tube 1--1.2 mm long and 4--5 lobes 0.3 mm long"
    str_replace_all(
      paste0(
        "(tube [\\d.–]+ mm long[^,;.]*?) (and|with) ",
        "(?=(\\d[\\d–()]*|five) (\\w+ ){0,2}lobes)"
      ),
      "\\1, "
    ) |>
    flora_norm() |>
    # "disc florets 5 ... , 5-lobed" after "Ray florets female, ray 3-lobed,"
    str_replace_all(", (?=(disc|inner|central) florets\\b)", "; ")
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
hair_re <- paste0(
  flora_hair_re,
  "|strigos|hispid|hirtell|tomentell|setulos|arachnoid|lanate|glabr"
)

# ---- organs ---------------------------------------------------------------------

# The group a chunk is in, and the organ it starts with. `within` is a regex for
# the group before the chunk, `to` the group the organ belongs to.
organs <- tribble(
  ~organ                 , ~within  , ~to      , ~re                                                                                                                                                                                           ,
  # florets and their parts
  "florets"              , "."      , "floret" , "^(the )?((ray|outer|marginal|disc|central|inner|bisexual|female) )?(florets?|flowers)\\b|^in (fe)?(male|bisexual) florets\\b|^bisexual florets\\b"                                           ,
  "corolla"              , "."      , "floret" , "^(disc )?corollas?\\b(?! (lobes|tube))|^of outer florets"                                                                                                                                    ,
  "corolla tube"         , "floret" , "floret" , "^(the |corolla )?tubes?\\b|^basal part\\b"                                                                                                                                                   ,
  "corolla lobes"        , "floret" , "floret" , "^(the |with |corolla |of which |and |five |their |minutely |gradually .*)*([\\d–()]+ )?((?!style|tube)\\w+ ){0,3}lobes?\\b|^each corolla lobe"                                               ,
  "ray"                  , "floret" , "floret" , "^(the |a )?(small )?(rays?|limb|ligules?)\\b|^outermost ligules"                                                                                                                             ,
  "anthers"              , "."      , "floret" , "^(the )?(anthers?|filaments|connective)\\b"                                                                                                                                                  ,
  "stigma"               , "floret" , "floret" , "^stigmas?\\b"                                                                                                                                                                                ,
  "style"                , "."      , "floret" , "^(prominent |the )?(style|styles)\\b"                                                                                                                                                        ,
  "outer florets"        , "floret" , "floret" , "^(the )?outer\\b"                                                                                                                                                                            ,
  "inner florets"        , "floret" , "floret" , "^(the )?(inner|central|innermost)\\b"                                                                                                                                                        ,
  # fruits
  "pappus"               , "."      , "fruit"  , "^((the )?(outer|inner) )?pappus\\b|^bristles of pappus|^aristae\\b|^and pale pappus"                                                                                                         ,
  "pappus"               , "fruit"  , "fruit"  , "^with \\d"                                                                                                                                                                                   ,
  "achenes"              , "."      , "fruit"  , "^(mature |immature .*|outer |inner |body )?achenes?\\b|^the body\\b|^those of ray"                                                                                                           ,
  "callus"               , "fruit"  , "fruit"  , "^(basal )?callus"                                                                                                                                                                            ,
  "achene part"          , "fruit"  , "fruit"  , "^apex\\b|^with .*margins?\\b|^at apex|^wings?\\b"                                                                                                                                            ,
  # heads
  "paleae"               , "head"   , "head"   , "^(with |receptacular )?paleae\\b"                                                                                                                                                            ,
  "receptacle"           , "."      , "head"   , "^(common )?receptacles?\\b"                                                                                                                                                                  ,
  "involucre"            , "."      , "head"   , "^(the )?involucres?\\b(?! (phyllaries|bracts?))"                                                                                                                                             ,
  "outer phyllaries"     , "head"   , "head"   , "^((the|with few|with a few) )?(outer|outermost)\\b(?! (bracts|leafy))"                                                                                                                       ,
  "inner phyllaries"     , "head"   , "head"   , "^((the|then|and) )?(inner|innermost)\\b"                                                                                                                                                     ,
  "median phyllaries"    , "head"   , "head"   , "^(the )?median\\b"                                                                                                                                                                           ,
  "phyllaries"           , "."      , "head"   , "^(the |with |of |other )?([\\w–-]+ ){0,4}phyllaries\\b|^involucr(al|e) bracts\\b|^bracts (in |nearly|green)|^(foliaceous )?bracts \\d(?!.*inflorescence)"                                    ,
  "cluster stalk"        , "head"   , "head"   , "^(glomerule stalk|stalks of glomerules)\\b"                                                                                                                                                  ,
  "head stalk"           , "."      , "head"   , "^(on |the |head |and )*((slender|short|subglabrous|mostly long|individual|shortly) )*(stalks?|stalked|peduncles?|long-stalked)\\b|^on stalks\\b|^very shortly stalked|^individual heads on " ,
  "bracteoles"           , "head"   , "head"   , "^((the )?bracts of calyculus|bracteoles|with linear calyculus)\\b"                                                                                                                           ,
  "inflorescence bracts" , "head"   , "head"   , "^((with|glomerule|outer|the lowermost|the|branches with subulate|with leafy) )*bracts?\\b(?! of calyculus)"                                                                                  ,
  "heads"                , "."      , "head"   , "^(the )?(individual |flower )?heads?\\b"                                                                                                                                                     ,
  "cluster"              , "."      , "head"   , "^(inflorescences?|glomerules?|cymes|the cymes|the whole(?! plant)|the final|raceme axes|axes)\\b"                                                                                            ,
  # leaves
  "petiole"              , "leaf"   , "leaf"   , "^(pseudo)?petioles?\\b"                                                                                                                                                                      ,
  "leaf base"            , "leaf"   , "leaf"   , "^((the|very|abruptly|petiole) )*base\\b(?! petiolate)|^auricles\\b|^basal lobes"                                                                                                             ,
  "leaf margin"          , "leaf"   , "leaf"   , "^(the )?(upper )?margins?\\b"                                                                                                                                                                ,
  "leaf apex"            , "leaf"   , "leaf"   , "^(the )?apex\\b"                                                                                                                                                                             ,
  "leaf veins"           , "leaf"   , "leaf"   , "^((secondary|lateral) )?veins?\\b|^venation\\b|^midrib\\b|^[\\d–()]+-veined"                                                                                                                 ,
  "upper surface"        , "leaf"   , "leaf"   , "^upper (side|surface)\\b"                                                                                                                                                                    ,
  "lower surface"        , "leaf"   , "leaf"   , "^(lower (side|surface)|beneath)\\b"                                                                                                                                                          ,
  "leaf lobes"           , "leaf"   , "leaf"   , "^(the )?((main|terminal|apical|lateral|ultimate|basal) )?(lobes?|segments?)\\b|^with 1–2.*lobes|^[\\d–]+ segments"                                                                           ,
  "node fascicles"       , "leaf"   , "leaf"   , "^the node fascicles"                                                                                                                                                                         ,
  # one kind of leaf named in passing
  "odd leaves"           , "."      , "leaf"   , "^the (most distal leaves much smaller|lower stem leaves)"                                                                                                                                    ,
  "leaves"               , "."      , "leaf"   , "^((rosette|stem|radical|median and upper|more distal|distal|the most distal|the lower) )?leaves\\b"                                                                                          ,
  "lamina"               , "leaf"   , "leaf"   , "^(the )?laminas?\\b"                                                                                                                                                                         ,
  # stems
  "older stems"          , "stem"   , "stem"   , "^older stems"                                                                                                                                                                                ,
  "young shoots"         , "stem"   , "stem"   , "^young (shoots|stems)"                                                                                                                                                                       ,
  "branches"             , "."      , "stem"   , "^((young|with lateral|lateral|flowering|with winged|the upper) )*branches\\b"                                                                                                                ,
  "flowering stems"      , "stem"   , "stem"   , "^flowering stems"                                                                                                                                                                            ,
  "rootstock"            , "."      , "stem"   , "^(rootstock|rhizome|taproot|roots|from a taproot)"                                                                                                                                           ,
  "bark"                 , "."      , "stem"   , "^(inner )?bark\\b"                                                                                                                                                                           ,
  "stems"                , "."      , "stem"   , "^(the )?(lower )?stems?\\b"                                                                                                                                                                  ,
  # whole plant
  "indumentum"           , "."      , "habit"  , "^indumentum\\b"                                                                                                                                                                              ,
  "all parts"            , "."      , "habit"  , "^all parts\\b|^(the )?whole plant\\b|^tissues"
)
match_organ <- function(x, grp) {
  lx <- str_to_lower(str_remove(x, "^(and|or|but) "))
  hit <- which(
    str_detect(grp, organs$within) & str_detect(lx, regex(organs$re))
  )
  if (length(hit)) hit[1] else NA_integer_
}
# these chunks do not carry over to the next one
no_carry <- c(
  "leaf base",
  "leaf margin",
  "leaf apex",
  "leaf veins",
  "achene part",
  "inflorescence bracts",
  "node fascicles",
  "older stems",
  "young shoots",
  "rootstock",
  "indumentum",
  "head stalk",
  "cluster stalk",
  "odd leaves"
)
cluster_re <- paste0(
  "\\b(panicles?|corymbs?|cymes?|racemes?|spikes?|glomerules?|clusters|groups|",
  "spiciform inflorescence|cymose|corymbose|cymose clusters|thyrses)\\b"
)
floret_kind <- function(lx) {
  case_when(
    str_detect(lx, "^(the )?ray\\b(?! (short|broadly|ovate|and|erect|\\d))") |
      str_detect(lx, "^ray florets") ~ "ray florets",
    str_detect(lx, "^(the |inner )?disc (florets|corollas|flowers)") ~
      "disc florets",
    str_detect(
      lx,
      "^(the )?(outer|marginal)\\b|^florets with outer|^corolla in female|^corolla .*outer florets|^of outer"
    ) ~ "outer florets",
    str_detect(
      lx,
      "^(the )?(inner|central|innermost)\\b|^bisexual florets|^in bisexual|^corolla of central"
    ) ~ "inner florets"
  )
}
leaf_kind <- function(lx) {
  case_when(
    str_detect(lx, "^rosette") ~ "rosette leaves",
    str_detect(lx, "^radical") ~ "basal leaves",
    str_detect(lx, "^the lower\\b") ~ "lower leaves",
    str_detect(lx, "^lamina of proximal") ~ "proximal leaves",
    str_detect(lx, "^stem leaves") ~ "stem leaves",
    str_detect(lx, "^median and upper leaves") ~ "upper leaves",
    str_detect(lx, "^(the most |more )?distal leaves") ~ "distal leaves"
  )
}

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    k <- match_organ(s, "none")
    if (si == 1 || is.na(k)) {
      # the habit sentence, or one on the whole plant
      grp <- if (si == 1) "habit" else "other"
      org <- "habit"
    } else {
      grp <- organs$to[k]
      org <- organs$organ[k]
    }
    home <- org
    kind <- NA_character_
    pieces <- flora_split_pieces(s, ";")
    rows <- vector("list", length(pieces))
    for (pi in seq_along(pieces)) {
      chunks <- flora_split_pieces(pieces[pi], ",")
      out <- tibble(text = chunks, organ = "", grp = "", kind = NA_character_)
      for (ci in seq_along(chunks)) {
        lx <- str_to_lower(chunks[ci])
        k <- if (si == 1 && pi == 1 && ci == 1) {
          NA_integer_
        } else {
          match_organ(chunks[ci], grp)
        }
        if (!is.na(k)) {
          org <- organs$organ[k]
          if (organs$to[k] != grp) {
            kind <- NA_character_
            home <- org
          }
          grp <- organs$to[k]
          if (org %notin% no_carry) {
            home <- org
          }
        } else if (org %in% no_carry && ci > 1) {
          sticky <- org %in%
            c("leaf base", "leaf margin", "leaf apex", "callus") &&
            !str_detect(
              lx,
              paste0(hair_re, "|chartaceous|gland|\\d\\)? ?(cm|mm)\\b")
            )
          if (!sticky && org != "inflorescence bracts") {
            org <- if (grp == "leaf") "lamina" else home
          }
        } else if (org %in% no_carry) {
          org <- if (grp == "leaf") "lamina" else home
        }
        if (grp == "floret") {
          kind <- coalesce(floret_kind(lx), kind)
          if (str_detect(lx, "^florets?\\b(?! with outer)")) {
            kind <- NA_character_
          }
          if (org %in% c("outer florets", "inner florets")) {
            org <- "florets"
          }
        } else if (grp == "leaf" && org != "odd leaves") {
          kind <- coalesce(leaf_kind(lx), kind)
        }
        out$organ[ci] <- org
        out$grp[ci] <- grp
        out$kind[ci] <- if (org == "odd leaves") {
          if (str_detect(lx, "distal")) "distal leaves" else "lower leaves"
        } else {
          kind
        }
      }
      rows[[pi]] <- mutate(
        out,
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        piece_text = pieces[pi]
      )
    }
    bind_rows(rows)
  })
}

# Joins the chunks of one list again: "apex obtuse, truncate or emarginate" is
# one statement. Chunks with a size or hairs stay apart.
join_all <- c("leaf base", "leaf apex", "leaf margin", "lamina", "leaves")
join_or <- c(
  "habit",
  "stems",
  "branches",
  "achenes",
  "florets",
  "corolla",
  "cluster"
)
join_lists <- function(cl) {
  lx <- str_to_lower(cl$text)
  own <- str_detect(
    lx,
    paste0(
      "\\d\\)?\\s?(mm|cm|m)\\b|",
      hair_re,
      "|membranous|chartaceous|coriaceous|succulent|glaucous|gland|\\bwith\\b"
    )
  )
  starts_or <- str_detect(
    lx,
    paste0("^(or|to|and|less often) |^", flora_qual_re)
  )
  # "blue, white, mauve, or purple"
  colour <- str_detect(lx, paste0("^(or )?", colour_words, "$")) &
    str_detect(lag(lx, default = ""), paste0(colour_words, "$"))
  same <- cl$organ == lag(cl$organ, default = "") &
    cl$piece == lag(cl$piece, default = 0L) &
    cl$sentence == lag(cl$sentence, default = 0L) &
    !own
  joined <- same &
    (cl$organ %in%
      join_all &
      !lag(own, default = TRUE) |
      cl$organ %in% join_or & starts_or & !lag(own, default = TRUE) |
      colour)
  cl |>
    mutate(run = cumsum(!joined)) |>
    summarise(
      text = paste(text, collapse = ", "),
      across(-text, first),
      .by = run
    ) |>
    select(-run)
}
colour_words <- paste0(
  "((pale to|pale|bright|deep|dark|brick|pure|mostly|often|usually)[ -])*",
  "((white|whitish|cream|yellow|yellowish|golden|gold|orange|red|reddish|pink|",
  "pinkish|purple|purplish|mauve|lilac|lavender|violet|blue|bluish|green|",
  "greenish|brown|black|straw-coloured)[ -]?)+"
)

# ---- hairs --------------------------------------------------------------------

age_re <- paste0(
  "glabrescent|\\byoung\\b|\\bolder|at first|\\bsoon\\b|becoming|when dry"
)
# "glabrous", "hairy", "glabrous hairy" (alternatives), "age" or NA
hair_state <- function(x) {
  lx <- str_to_lower(flora_drop_asides(x)) |>
    str_remove_all("\\b(or nearly so|almost|nearly( always)?|more-or-less) ?")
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
      "[a-z-]*(glabrous|tomentos|tomentell|pubescen|puberul|velutin|hispid|",
      "hirsut|strigos|sericeous|villous|woolly|pilos|hair|arachnoid|lanate|",
      "setulos|setos)[a-z]*"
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
hair_rows <- function(trait, x, state = NULL, em = NA) {
  state <- state %||%
    {
      s <- unique(na.omit(map_chr(x, hair_state)))
      # "glabrous or puberulous, often densely hairy at nodes", "whitish
      # pubescent, especially at nodes, to subglabrous"
      if (
        length(s) > 1 &&
          "age" %notin% s &&
          ("glabrous hairy" %in% s || any(str_detect(x, "^(or|to|sometimes) ")))
      ) {
        s <- "glabrous hairy"
      }
      if (length(s) == 1 && s != "age") s else NA_character_
    }
  if (is.na(state)) {
    return(NULL)
  }
  raw <- paste(x, collapse = ", ")
  cq <- if (length(x) == 1) {
    str_extract(x, "^(\\w+ )?(usually|often|sometimes|rarely)\\b") |>
      word(-1)
  } else {
    NA_character_
  }
  flora_row(
    trait,
    hair_word(raw, state),
    state,
    raw = raw,
    em = as.character(em),
    cq = cq
  )
}
# State of the leaf from its surfaces: hairy when one is always hairy, glabrous
# when both are; none when a surface changes with age (user rule).
leaf_hair_state <- function(cl) {
  st <- map_chr(cl$text, hair_state)
  lx <- str_to_lower(cl$text)
  side <- case_when(
    str_detect(lx, "both (sides|surfaces)|above and be(low|neath)") ~ "both",
    cl$organ == "upper surface" | str_detect(lx, "\\babove\\b|upper surface") ~
      "upper",
    cl$organ == "lower surface" |
      str_detect(lx, "beneath|underneath|lower surface") ~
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
add_hairs <- function(cl) {
  cl$used <- FALSE
  lx <- str_to_lower(cl$text)
  is_hair <- str_detect(lx, hair_re)
  put <- \(cl, i, rows) {
    if (!is.null(rows) && length(i)) {
      cl$rows[[i[1]]] <- bind_rows(cl$rows[[i[1]]], rows)
      cl$used[i] <- TRUE
    }
    cl
  }
  stem <- which(
    cl$grp == "stem" &
      cl$organ %in% c("stems", "branches") &
      is_hair &
      !str_detect(lx, "^flowering|near the inflorescence$")
  )
  if (length(stem)) {
    cl <- put(cl, stem, hair_rows("stem_hairs", cl$text[stem]))
  }
  # hairs on the veins are left to flora_vein_hairs()
  leaf <- which(
    cl$grp == "leaf" &
      cl$organ %in%
        c("leaves", "lamina", "upper surface", "lower surface") &
      is_hair &
      (str_detect(lx, "both (sides|surfaces)") |
        !str_detect(
          lx,
          "\\bpetiole|margins?$|(veins|midrib)( beneath)?$|near base$"
        ))
  )
  for (k in unique(cl$kind[leaf])) {
    i <- leaf[cl$kind[leaf] %in% k]
    st <- leaf_hair_state(cl[i, ])
    if (!is.na(st)) {
      cl <- put(
        cl,
        i,
        hair_rows("leaf_hairs_adult_leaves", cl$text[i], st, em = k)
      )
    }
  }
  # partial cover: tips, margins, ribs
  fruit <- which(
    cl$organ == "achenes" &
      is_hair &
      !str_detect(
        lx,
        paste0(
          "\\b(at|near) (the )?(apex|tip|base)\\b|except|\\bon the\\b|setae|",
          "glabrous between|margin"
        )
      )
  )
  if (length(fruit)) {
    cl <- put(cl, fruit, hair_rows("fruit_surface_hairs", cl$text[fruit]))
  }
  cl
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
mut <- \(r, ...) if (NROW(r)) mutate(r, ...) else NULL
add_note <- \(r, n) mut(r, notes = str_squish(paste(coalesce(notes, ""), n)))
cat_rows <- \(trait, x, em = NA_character_, raw = x) {
  mut(
    flora_cat_rows(trait, flora_drop_asides(x), dict, em),
    trait_value_raw = raw
  )
}

# Sizes of a chunk: dimension pairs as length x width, single sizes by the word
# after them. Traits are given per dimension; NA leaves a dimension unmapped.
size_re <- paste0(
  "(",
  rng,
  "(?:\\s?×\\s?",
  rng,
  ")?)\\s?(mm|cm|m)\\b",
  "(?:\\s(long|high|tall|wide|broad|across|in diameter|diameter|thick)\\b)?"
)
measure <- function(
  x,
  long = NA,
  wide = NA,
  high = long,
  dia = wide,
  thick = NA,
  bare = long,
  em = NA_character_,
  dia_note = FALSE
) {
  # a queried extreme is dropped: "6–30(–100?) cm"
  y <- str_remove_all(
    flora_drop_asides(x),
    "\\(–[\\d.]+\\?\\)|\\(\\?–[\\d.]+\\) ?"
  )
  if (str_detect(y, "\\?|seemingly")) {
    return(NULL)
  }
  y <- str_replace_all(y, "\\b(tiny|less than) (?=\\d)", "less than ")
  hits <- str_match_all(y, size_re)[[1]]
  map_dfr(seq_len(nrow(hits)), \(i) {
    size <- paste(hits[i, 2], hits[i, 3])
    if (str_detect(size, "×")) {
      return(mut(
        flora_dim_rows(c(long, wide), size, \(s) flora_grab_dims(s, rng), em),
        trait_value_raw = x
      ))
    }
    dim <- coalesce(hits[i, 4], "bare")
    trait <- switch(
      dim,
      long = long,
      high = high,
      tall = high,
      wide = wide,
      broad = wide,
      across = dia,
      `in diameter` = dia,
      diameter = dia,
      thick = thick,
      bare = bare
    )
    if (is.na(trait)) {
      return(NULL)
    }
    r <- flora_value_rows(
      trait,
      size,
      em = em,
      # the bounds of the whole chunk, without its commonness words
      cq_text = str_remove_all(y, flora_qual_re)
    )
    if (str_detect(y, paste0("as (small|short) as ", fixed_num(hits[i, 2])))) {
      r <- mut(
        r,
        value_type = if_else(value_type == "mean", "minimum", value_type)
      )
    }
    if (dia_note && dim %in% c("across", "in diameter", "diameter")) {
      r <- add_note(r, "Diameter scored as width (skill step 4).")
    }
    if (dim == "bare" && !str_detect(x, "\\b(long|high|tall)\\b")) {
      r <- add_note(r, "Dimension not printed; read as the length.")
    }
    mut(r, trait_value_raw = x)
  })
}
fixed_num <- \(x) str_replace_all(x, "([().])", "\\\\\\1")
# The trait takes no tube below 1 mm
tube_rows <- function(x, em) {
  r <- measure(x, long = "flower_tube_length", em = em)
  if (NROW(r) && all(as.numeric(r$trait_value_clean) >= 1)) r else NULL
}

# Number of florets: a count that is no size, series, lobe or tooth
cnt <- "(?:\\(\\d+–\\)\\s?)?(?:c\\. ?|to )?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"
floret_count <- function(x, em) {
  y <- str_remove_all(x, "\\[[^\\]]*\\]") |>
    str_remove_all(size_re) |>
    str_remove_all(
      paste0(
        "(in )?(c\\. )?[\\d–()]+(\\+)?[- ](several )?(\\w+ ){0,3}",
        "(series|rows|lobes|lobed|teeth|toothed|seriate|dentate|headed|heads)\\b"
      )
    ) |>
    str_remove_all("[\\d–()]+-(?!flowered)\\w+")
  n <- str_extract(y, cnt)
  if (is.na(n) || str_detect(y, "\\?|according to|sinus|vary")) {
    return(NULL)
  }
  flora_count_rows(
    "flowers_per_inflorescence",
    raw = x,
    value_txt = n,
    em = em,
    cq_text = str_remove_all(y, flora_qual_re)
  )
}

# The colour of a whole organ: the chunk, without the organ's name, opens with a
# colour word. Colours of tips and tinges are dropped.
colour_of <- function(x) {
  y <- str_to_lower(flora_drop_asides(x)) |>
    str_remove("^(and|or|these) ") |>
    str_remove(
      paste0(
        "^(the )?((ray|disc|outer|inner|central|marginal|bisexual) )?",
        "(florets?|corollas?|flowers|rays?|limb|anthers?|style-arms|style|",
        "achenes?|stigma)\\b(, | |$)(all |many |the |often |usually )*"
      )
    ) |>
    str_remove(" (or|and) [a-z]+-tinged") |>
    str_remove(
      paste0(
        " (with|near|at|when|beneath|above|in bud|tipped|sometimes (pink|with)|",
        "ones paler).*$"
      )
    )
  if (
    str_detect(y, paste0("^", colour_words, "($|[ ,-])")) &&
      !str_detect(y, "ting|flush|immature|when young|-hair|hairs|pubescen")
  ) {
    y
  } else {
    NA_character_
  }
}
colour_rows <- function(trait, x, em = NA_character_) {
  y <- colour_of(x)
  if (is.na(y)) NULL else cat_rows(trait, y, em, raw = x)
}

# ---- habit --------------------------------------------------------------------------

growth_form <- function(x) {
  lx <- str_to_lower(flora_drop_asides(x))
  lx <- str_remove_all(
    lx,
    "woody (?=herb)|sometimes described as an? woody herb"
  )
  climbs <- "\\b(climbing|scandent|twining)\\b"
  alts <- str_split_1(
    lx,
    ", (?=(rarely|less often))|\\b(?=(or|to) (?!perennial|biennial))"
  )
  hits <- map(alts, \(a) {
    c(
      if (str_detect(a, "\\b(climbers|lianes)\\b")) "climber",
      if (str_detect(a, climbs) && str_detect(a, "\\bshrub")) "climber",
      if (
        str_detect(lx, "\\b(climbing|twining)\\b.*\\bherb\\b") &&
          str_detect(a, "herb")
      ) {
        "climber_herbaceous"
      },
      if (str_detect(a, "\\bsub-?shrubs?\\b")) "subshrub",
      if (str_detect(a, "(?<!sub-?|sub)\\bshrubs?\\b")) "shrub",
      if (str_detect(a, "\\btrees?\\b")) "tree",
      if (
        str_detect(a, "\\bherbs?\\b") &&
          !str_detect(lx, "\\b(climbing|twining)\\b.*\\bherb\\b")
      ) {
        "herb"
      },
      if (str_detect(a, "\\bannuals\\b")) "herb"
    )
  })
  lv <- unique(unlist(hits))
  if (!length(lv)) {
    return(NULL)
  }
  words <- str_extract_all(
    lx,
    paste0(
      "\\b(climbing|scandent|twining|climbers|lianes|herbs?|sub-?shrubs?|",
      "shrubs?|trees?|annuals)\\b"
    )
  )[[1]]
  row(
    "plant_growth_form",
    paste(unique(words), collapse = " "),
    paste(lv, collapse = " "),
    raw = x
  )
}

# "Short-lived" alone or as an alternative to a longer life has no level
# (question 5)
life_history <- function(x) {
  lx <- str_to_lower(flora_drop_asides(x))
  if (
    str_detect(
      lx,
      "^(rarely a )?short-lived perennial\\b|^perennial short-lived"
    )
  ) {
    return(row(
      "life_history",
      "short-lived perennial",
      "short_lived_perennial",
      cq = str_extract(lx, "^rarely"),
      raw = x
    ))
  }
  if (str_detect(lx, "\\?|short-lived")) {
    return(NULL)
  }
  hit <- c(annual = "annual", biennial = "biennu?i?al", perennial = "perennial")
  hit <- hit[str_detect(lx, paste0("\\b", hit, "s?\\b"))]
  if (!length(hit)) {
    return(NULL)
  }
  row(
    "life_history",
    paste(str_extract(lx, hit), collapse = " "),
    paste(names(hit), collapse = " "),
    raw = x
  )
}

# Climbers; plants that trail on the ground take a stem length
climbers <- c(
  "Mikania",
  "Mikania cordata",
  "Mikania micrantha",
  "Microglossa pyrifolia",
  "Vernonia elliptica",
  "Blumea riparia"
)

score_chunk <- function(cl, block, rank) {
  acc <- flora_collector()
  add <- acc$add
  x <- cl$text
  lx <- str_to_lower(x)
  em <- cl$kind
  ems <- \(part) {
    if (is.na(em)) part else paste(str_remove(em, "s$"), part)
  }
  hedged <- str_detect(flora_drop_asides(x), flora_hedge_re) |
    str_detect(flora_drop_asides(x), "too young in ours|elsewhere")
  if (hedged) {
    return(bind_rows(acc$rows()))
  }
  own_size <- !str_detect(
    lx,
    "\\bhairs?\\b.*\\d|\\bteeth\\b.*\\d|\\blobes?\\b.*\\d"
  )
  # "4--5 mm long of which the lobes 0.5 mm", "c. 3.5 mm long including lobes"
  part_re <- "\\b(of which|including)\\b.*\\blobes\\b.*$"
  form <- \() {
    y <- str_remove_all(lx, "\\bbranching\\b")
    add(cat_rows("stem_growth_habit", y, raw = x))
    add(cat_rows("stem_branching_form", y, raw = x))
  }
  switch(
    cl$organ,
    habit = {
      add(growth_form(x))
      add(life_history(x))
      form()
      add(cat_rows("plant_climbing_mechanism", x))
      if (str_detect(lx, "\\brosette\\b")) {
        add(row("leaf_arrangement", "rosette", raw = x))
      }
      if (str_detect(lx, "scrambling")) {
        add(measure(x, long = "stem_length"))
      } else if (block %in% climbers || str_detect(lx, "climbing to")) {
        add(measure(x, long = "plant_height_climbing_plant"))
      } else {
        add(
          measure(
            x,
            long = "stem_length",
            high = "plant_height",
            bare = "plant_height"
          ) |>
            mut(
              notes = str_replace(
                notes,
                "Dimension not printed; read as the length",
                "Dimension not printed; read as the height"
              )
            )
        )
      }
    },
    stems = ,
    branches = {
      if (!str_detect(lx, paste0("^older|panicle|", hair_re))) {
        form()
      }
      if (!str_detect(lx, "ridged when|apex")) {
        add(cat_rows("stem_shape", lx, raw = x))
      }
      add(cat_rows("plant_climbing_mechanism", x))
      if (own_size && cl$organ == "stems") {
        add(measure(
          x,
          long = "stem_length",
          high = "plant_height",
          # climbing stems are not measured at the plant base
          dia = if (block %in% climbers) NA else "stem_diameter",
          thick = "stem_diameter",
          bare = NA
        ))
      }
    },
    bark = {
      add(cat_rows("bark_colour", x))
    },
    petiole = {
      if (!str_detect(lx, "resembling")) {
        add(measure(x, long = "petiole_length", em = em))
      }
    },
    leaves = ,
    lamina = ,
    `upper surface` = ,
    `lower surface` = {
      add(cat_rows("leaf_phyllotaxis", lx, raw = x))
      add(
        cat_rows(
          "leaf_arrangement",
          str_remove_all(lx, "in axillary fascicles"),
          raw = x
        )
      )
      if (str_detect(lx, "\\brosette\\b|\\brosulate\\b")) {
        ros <- str_extract(
          lx,
          "((often|sometimes|usually) )?(\\w+ ){0,2}rosulate"
        )
        ros <- coalesce(str_replace(ros, "rosulate", "rosette"), "rosette")
        add(cat_rows("stem_growth_habit", ros, raw = x))
        if (!str_detect(lx, "\\bor\\b.*rosette|rosette or")) {
          add(cat_rows("leaf_arrangement", ros, raw = x))
        }
      }
      if (str_detect(lx, "\\b(sub-?|\\(sub-\\))?sessile\\b|\\bpetiolate\\b")) {
        add(cat_rows("leaf_petiole_presence", lx, em, raw = x))
      }
      # "entire" beside teeth is the margin, beside lobes the outline
      toothed <- str_detect(lx, "serrat|dentat|crenat|toothed|\\bmargins?\\b")
      lobed <- str_detect(lx, "lobed|pinnat")
      add(cat_rows(
        "leaf_lobation",
        if (toothed && !lobed) str_remove_all(lx, "(sub-?)?entire") else lx,
        em,
        raw = x
      ))
      add(cat_rows("leaf_lamina_division", lx, em, raw = x))
      if (str_detect(lx, "\\bsimple\\b")) {
        add(cat_rows("leaf_compoundness", lx, em, raw = x))
      }
      add(cat_rows("leaf_constitution", lx, em, raw = x))
      if (!str_detect(lx, "\\bhairs\\b|cast")) {
        add(cat_rows(
          "leaf_glaucousness",
          str_remove_all(lx, "whitish"),
          em,
          raw = x
        ))
      }
      if (str_detect(lx, "\\bgreen\\b") && !str_detect(lx, "ting")) {
        add(cat_rows("leaf_surface_colour", lx, em, raw = x))
      }
      shape_part <- str_remove(lx, "\\bin outline.*$|\\bsegments\\b.*$")
      if (!str_detect(lx, hair_re) || str_detect(lx, "^lamina|^leaves")) {
        add(cat_rows("leaf_shape", shape_part, em, raw = x))
      }
      if (toothed) {
        add(cat_rows("leaf_margin", lx, em, raw = x))
      }
      if (str_detect(lx, "\\bbase\\b") && !str_detect(lx, "near (the )?base")) {
        add(cat_rows(
          "leaf_base_shape",
          str_remove(lx, "^lamina [^,]*(?=,)"),
          em,
          raw = x
        ))
      }
      if (str_detect(lx, "\\bpetiole to \\d")) {
        add(
          measure(x, long = "petiole_length", em = em) |>
            mut(notes = NA_character_)
        )
      } else if (own_size || str_detect(lx, "^lamina")) {
        add(measure(x, long = "leaf_length", wide = "leaf_width", em = em))
      }
    },
    `leaf base` = {
      if (!str_detect(lx, "^(the )?(very|petiole)|^auricles|^basal lobes")) {
        add(cat_rows("leaf_base_shape", lx, em, raw = x))
      }
    },
    `leaf margin` = {
      add(cat_rows(
        "leaf_margin",
        str_remove(lx, "\\b(usually|often|sometimes) with .*$"),
        em,
        raw = x
      ))
      add(cat_rows(
        "leaf_lobation",
        str_remove_all(lx, "(sub-?)?entire"),
        em,
        raw = x
      ))
      add(cat_rows("leaf_lamina_division", lx, em, raw = x))
    },
    `leaf apex` = add(cat_rows("leaf_apex_shape", lx, em, raw = x)),
    `odd leaves` = {
      add(cat_rows("leaf_shape", lx, em, raw = x))
      add(cat_rows("leaf_lobation", lx, em, raw = x))
    },
    heads = {
      if (str_detect(lx, "\\bheads?\\b(?! stalk)")) {
        add(row("inflorescence_type", "head", raw = x))
      }
      in_cluster <- str_detect(lx, cluster_re)
      where <- if (in_cluster) "head cluster" else NA_character_
      if (!str_detect(lx, "individual")) {
        add(cat_rows("inflorescence_type", lx, where, raw = x))
      }
      add(cat_rows(
        "inflorescence_shape",
        str_remove_all(lx, "(almost|more-or-less) globose"),
        case_when(
          str_detect(lx, "glomerule") ~ "glomerule",
          in_cluster ~ "head cluster",
          TRUE ~ "flower head"
        ),
        raw = x
      ))
      if (str_detect(lx, "stalked for")) {
        add(
          measure(x, bare = "inflorescence_peduncle_length") |>
            mut(notes = NA_character_)
        )
      } else {
        add(measure(
          x,
          long = "inflorescence_length",
          wide = "inflorescence_diameter",
          em = if (in_cluster || cl$after_cluster) {
            "head cluster"
          } else {
            "flower head"
          }
        ))
      }
      if (str_detect(lx, "flowered|florets")) {
        add(floret_count(x, NA_character_))
      }
    },
    cluster = {
      where <- if (str_detect(lx, "glomerule")) "glomerule" else "head cluster"
      add(cat_rows("inflorescence_type", lx, "head cluster", raw = x))
      add(measure(
        x,
        long = "inflorescence_length",
        wide = "inflorescence_diameter",
        em = where
      ))
      if (str_detect(lx, "\\bheads?\\b")) {
        add(row("inflorescence_type", "head", raw = x))
      }
    },
    `head stalk` = {
      # stalks that lengthen in fruit: the size in flower
      add(
        measure(
          str_remove(x, "\\bextending\\b.*$"),
          long = "inflorescence_peduncle_length"
        ) |>
          mut(trait_value_raw = x) |>
          mut(notes = NA_character_)
      )
    },
    `cluster stalk` = {
      add(measure(x, long = "inflorescence_peduncle_length", em = "glomerule"))
    },
    involucre = {
      add(measure(x, long = "flower_involucre_height", em = NA_character_))
      if (str_detect(lx, "flowered")) {
        add(floret_count(x, NA_character_))
      }
    },
    phyllaries = ,
    `outer phyllaries` = ,
    `inner phyllaries` = ,
    `median phyllaries` = {
      if (own_size && !str_detect(lx, "apex|appendage")) {
        add(measure(
          x,
          long = "flower_bract_length",
          wide = "flower_bract_width",
          em = cl$organ
        ))
      }
    },
    `inflorescence bracts` = {
      add(measure(
        x,
        long = "flower_bract_length",
        wide = "flower_bract_width",
        em = "inflorescence bracts"
      ))
    },
    bracteoles = {
      add(measure(
        x,
        long = "flower_bracteole_length",
        wide = "flower_bracteole_width",
        em = "bracteoles"
      ))
    },
    paleae = {
      add(measure(
        x,
        long = "flower_bract_length",
        wide = "flower_bract_width",
        em = "paleae"
      ))
    },
    florets = ,
    corolla = {
      whole <- if (cl$organ == "corolla") ems("corolla") else em
      add(colour_rows("flower_colour", x, em))
      add(cat_rows(
        "flower_shape",
        str_remove(lx, "\\b(opening into|then narrowing).*$"),
        em,
        raw = x
      ))
      sex <- c(
        bisexual = "bisexual",
        unisexual = "female|pistillate|functionally (male|staminate)"
      )
      sex <- sex[str_detect(lx, paste0("\\b(", sex, ")\\b"))]
      if (
        length(sex) == 1 &&
          !str_detect(lx, "neuter|sterile|normally|usually|distinguishable")
      ) {
        add(row(
          "flower_structural_sex_type",
          str_extract(lx, sex),
          names(sex),
          em = em,
          raw = x
        ))
      }
      if (str_detect(lx, "\\bwith the tube \\d")) {
        add(tube_rows(x, ems("corolla tube")))
      } else if (own_size || str_detect(lx, part_re)) {
        add(
          measure(
            str_remove(x, part_re),
            long = "flower_length",
            em = whole
          ) |>
            mut(trait_value_raw = x)
        )
      }
      if (str_detect(lx, part_re)) {
        add(
          measure(
            str_extract(x, part_re),
            long = "flower_corolla_lobe_length",
            em = ems("corolla lobe")
          ) |>
            mut(trait_value_raw = x)
        )
      }
      if (cl$organ == "florets") {
        add(floret_count(x, em))
      }
      add(merism(x, em, block))
    },
    `corolla tube` = {
      add(tube_rows(x, ems("corolla tube")))
      add(merism(x, em, block))
    },
    `corolla lobes` = {
      add(merism(x, em, block))
      add(colour_rows("flower_colour", x, em))
      add(
        measure(
          str_remove(x, "^.*\\bof which\\b"),
          long = "flower_corolla_lobe_length",
          wide = "flower_petal_width",
          em = ems("corolla lobe")
        ) |>
          mut(trait_value_raw = x)
      )
    },
    ray = {
      add(colour_rows("flower_colour", x, em))
      if (block != "Taraxacum") {
        add(measure(
          x,
          long = "flower_corolla_lobe_length",
          wide = "flower_petal_width",
          em = ems("limb")
        ))
      }
    },
    anthers = {
      add(colour_rows("flower_anther_colour", x))
      add(measure(x, long = "flower_anther_length", em = em))
    },
    style = {
      add(colour_rows("flower_style_colour", x))
      if (!str_detect(lx, "exserted|arms")) {
        add(measure(x, long = "flower_style_length", em = em))
      }
    },
    achenes = {
      if (str_detect(lx, "achenes?\\b")) {
        add(row("fruit_type", "achenes", "achene", raw = x))
      }
      if (!str_detect(lx, "\\b(immature|aborted|vestigial)\\b")) {
        add(colour_rows("fruit_colour", x))
        add(cat_rows("fruit_shape", lx, raw = x))
        if (str_detect(lx, "without pappus")) {
          add(row("dispersal_appendage", "without pappus", "none", raw = x))
        }
        if (!str_detect(lx, "between (the )?ribs|on the ribs|margin")) {
          add(cat_rows("fruit_surface_texture", lx, raw = x))
        }
        if (
          own_size && !str_detect(lx, "\\b(beak|awn|awns|less than)\\b.*\\d")
        ) {
          add(measure(
            x,
            long = "fruit_length",
            wide = "fruit_width",
            thick = "fruit_height",
            dia_note = TRUE
          ))
        }
      }
    },
    pappus = {
      # absent, falling early or only a rim: no aid to dispersal
      lost_re <- "\\b(absent|deciduous|caducous|rim)\\b|falling as a unit"
      if (str_detect(lx, lost_re) && !str_detect(lx, "small appendages")) {
        lost <- str_extract(lx, lost_re)
        add(
          row(
            "dispersal_appendage",
            lost,
            "none",
            em = if (str_detect(lx, "in ray florets")) {
              "ray florets"
            } else {
              NA_character_
            },
            raw = x,
            cq = str_extract(
              lx,
              "\\b(usually|sometimes|occasionally|rarely)(?= (absent|deciduous|caducous))"
            )
          ) |>
            mut(
              notes = case_when(
                str_detect(
                  lx,
                  "\\brim\\b"
                ) ~ "A pappus reduced to a rim is none.",
                lost == "absent" ~ NA_character_,
                TRUE ~ "The pappus falls early."
              )
            )
        )
      }
      # "absent or of 2 short awns" has both
      rest <- str_remove(lx, "^pappus (usually )?absent or ")
      if (
        block %notin%
          early_pappus &&
          str_detect(
            rest,
            "bristle|setae|scale|awn|hairs|pegs|arista|^pappus (white|cream|whitish|pink|[\\d.–]+)"
          ) &&
          !str_detect(
            rest,
            "\\b(absent|crown|ring|rim|deciduous|caducous|small appendages)\\b"
          )
      ) {
        add(row(
          "dispersal_appendage",
          "pappus",
          raw = x,
          cq = str_extract(rest, "^(sometimes|usually|often)")
        ))
      }
      size <- measure(x, long = "flower_sepal_length", em = "pappus")
      if (NROW(size) && block %in% names(pappus_part)) {
        size <- mut(
          size,
          notes = paste0("Length of the ", pappus_part[[block]], ".")
        )
      }
      add(size)
    }
  )
  bind_rows(acc$rows())
}
# What the printed length of the pappus is of, when not of bristles
pappus_part <- c(
  "Adenostemma viscosum" = "pegs of the pappus",
  "Ageratum conyzoides" = "scales of the pappus",
  "Bidens pilosa" = "awns (aristae) of the pappus",
  "Elephantopus scaber" = "scales of the pappus",
  "Galinsoga parviflora" = "scales of the pappus",
  "Spilanthes anactina" = "longer awn of the pappus",
  "Struchium sparganophorum" = "cup that forms the pappus",
  "Synedrella nodiflora" = "awns of the pappus of the disc achenes",
  "Wollastonia biflora" = "awn of the pappus"
)
early_pappus <- c(
  "Ageratina",
  "Ageratina riparia",
  "Centratherum",
  "Centratherum punctatum subsp. fruticosum",
  "Gnaphalium",
  "Gnaphalium polycaulon",
  "Pseudognaphalium",
  "Pseudognaphalium luteo-album",
  "Silybum",
  "Silybum marianum",
  "Vernonia patula",
  "Sphagneticola trilobata",
  "Chromolaena"
)

# Lobes of a radially symmetrical corolla; not the teeth of rays, ligules and
# thread-like outer florets
ligulate <- c(
  "Launaea",
  "Launaea sarmentosa",
  "Silybum",
  "Silybum marianum",
  "Sonchus",
  "Sonchus oleraceus",
  "Taraxacum",
  "Taraxacum sp. agg.",
  "Youngia",
  "Youngia japonica"
)
merism <- function(x, em, block) {
  if (em %in% c("ray florets", "outer florets") || block %in% ligulate) {
    return(NULL)
  }
  y <- flora_drop_asides(str_to_lower(x))
  n <- str_match(
    y,
    paste0(
      "(",
      cnt,
      ")-(?:lobed|dentate|toothed)|\\blobes (",
      cnt,
      ")(?!\\s?(?:mm|–|\\.|\\d))|",
      "(",
      cnt,
      ") (?:shorter abaxial |minute |triangular |recurved |corolla |",
      "broadly |actinomorphic )*lobes\\b"
    )
  )
  n <- n[1, 2:4]
  n <- n[!is.na(n)]
  if (!length(n)) {
    return(NULL)
  }
  flora_count_rows("flower_perianth_merism", raw = x, value_txt = n[1], em = em)
}

# Position and kind of an inflorescence go to separate rows, so that a
# commonness word of one does not reach the other.
split_position <- function(d) {
  pos_re <- "^(axillary|terminal)$"
  take <- \(x, pos) {
    w <- str_split_1(x, " |_(?=and_|or_)")
    paste(w[str_detect(w, "axil|terminal|terminating") == pos], collapse = " ")
  }
  d$position <- d$trait == "inflorescence_type" &
    str_detect(d$trait_value_clean, "axillary|terminal")
  both <- d$position &
    str_detect(
      d$trait_value_clean,
      "cyme|corymb|head|panicle|raceme|spike|umbel"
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
  ~block                       , ~trait                      ,
  # one of several forms of the corolla, and a cup-shaped pappus
  "Compositae"                 , "flower_shape"              ,
  "Compositae"                 , "flower_perianth_merism"    ,
  # the size is of two small appendages, not of a pappus
  "Parthenium hysterophorus"   , "flower_sepal_length"       ,
  # "with ascending branches"
  "Porophyllum ruderale"       , "stem_growth_habit"         ,
  # "scabridulous to glabrous": scabrid has no hair level
  "Galinsoga quadriradiata"    , "leaf_hairs_adult_leaves"   ,
  # the scape
  "Taraxacum sp. agg."         , "plant_height"              ,
  "Taraxacum sp. agg."         , "stem_branching_form"       ,
  # "short-lived, biennial or perennial" (question 5)
  "Youngia"                    , "life_history"              ,
  # "15 × 2 mm" and "45 × 4 mm" on heads 6–8 mm wide (question 7)
  "Erigeron oreophilus"        , "flower_bract_length"       ,
  "Erigeron oreophilus"        , "flower_bract_width"        ,
  # teeth, rows of rays or a second corolla length, not a number of florets
  "Sphagneticola calendulacea" , "flowers_per_inflorescence" ,
  "Enydra"                     , "flowers_per_inflorescence" ,
  "Vernonia curtisii"          , "flowers_per_inflorescence" ,
  # the size is of the phyllaries
  "Erechtites valerianifolius" , "flower_involucre_height"   ,
  "Praxelis clematidea"        , "flower_involucre_height"   ,
  # stalks, "shortly (0.5–1 mm) stalked" and "extending in fruit to 37 mm"
  "Grangea maderaspatana"      , "flower_length"             ,
  "Ageratum conyzoides"        , "inflorescence_length"
)
by_hand <- bind_rows(
  not_scored,
  filter(manual, source_section == "Description") |>
    transmute(block = taxon_name, trait)
)

# ---- one description ----------------------------------------------------------

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text) |>
    flora_chunk_pages(text, p) |>
    join_lists() |>
    # "in terminal panicles to 40 cm long, 20 cm wide"
    mutate(
      after_cluster = str_detect(
        lag(text, default = ""),
        paste0(cluster_re, ".*\\d.*(cm|mm)\\b")
      ) &
        str_detect(text, "^(and )?(to )?[\\d.–]+ (cm|mm) (wide|across)"),
      .by = c(sentence, piece)
    )
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    score_chunk(as.list(cl[i, ]), p$block, p$rank)
  })
  cl <- add_hairs(cl)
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
    mapped <- mapped |>
      split_position() |>
      mutate(
        cq = flora_usually(cq, value_type == "mode"),
        .by = c(sentence, trait, entity_measured, position)
      ) |>
      select(-sentence, -piece, -position)
  }
  unmapped <- cl |>
    filter(!scored, !used, !flora_label_only(text, piece_text)) |>
    unmapped_rows()
  # an aside of a scored clause
  asides <- cl |>
    filter(scored | used) |>
    mutate(text = map(text, \(x) attr(flora_drop_asides(x), "asides"))) |>
    unnest(text) |>
    unmapped_rows("aside")
  bind_rows(mapped, unmapped, asides) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

ligule_note <- paste(
  "size of a ray or ligule; candidate traits corolla_ligule_length and",
  "corolla_ligule_width"
)
unmapped_rows <- function(cl, detail = NULL) {
  cl |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        case_when(
          organ == "habit" ~ "plant",
          organ == "ray" & str_detect(text, "\\d.*mm") ~ "corolla ligule",
          TRUE ~ organ
        ),
        flora_character_of(text),
        detail %||%
          case_when(
            str_detect(text, "\\?|probably|possibly|seemingly") ~ "hedged",
            str_detect(text, "elsewhere|too young in ours") ~
              "stated for plants elsewhere",
            str_detect(text, "Short-lived|short-lived") ~
              "short-lived (Beentje_2021 question 5)",
            organ == "pappus" & str_detect(text, "absent|0$") ~
              "no pappus, but other appendages",
            organ == "pappus" ~ "pappus; candidate trait",
            organ == "involucre" & str_detect(text, "diameter|across|wide") ~
              "involucre diameter; candidate trait",
            organ == "involucre" ~ "involucre shape or make; candidate trait",
            str_detect(organ, "phyllaries") ~ "phyllaries; candidate trait",
            organ == "receptacle" ~ "receptacle of the head; candidate trait",
            organ == "corolla tube" & str_detect(text, "\\d.*mm") ~
              "tube below 1 mm, the least the trait allows",
            organ == "heads" & str_detect(text, "\\d") ~
              "number of heads; candidate trait",
            organ == "ray" & str_detect(text, "\\d.*mm") ~ ligule_note,
            organ == "ray" & str_detect(text, "lobed|toothed|dentate") ~
              "teeth of a ray",
            organ == "anthers" ~ "anther base and appendage",
            organ == "style" ~ "style arms",
            TRUE ~ ""
          )
      ),
      pdf_page,
      printed_page
    )
}

# ---- descriptions and later sections -----------------------------------------------

paras <- paras |>
  mutate(block = str_remove_all(block, "[‘’]"))
desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes))
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 119)

hand <- filter(manual, source_section == "Description")
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  filter(
    !map2_lgl(block, trait_value_raw, \(b, x) {
      x <- fixed(str_replace_all(x, "–", "--"))
      # one word ("glabrous") can also be about another organ
      any(
        hand$taxon_name == b &
          if (str_detect(x, " ")) {
            str_detect(hand$trait_value_raw, x)
          } else {
            hand$trait_value_raw == x
          }
      )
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
  # "as small as 1.5 mm", "10+ florets", "60 to several hundred"
  mutate(
    value_type = if_else(
      coalesce(value_type, "") == "mean" &
        str_detect(
          trait_value_raw,
          "\\bas (small|short|few) as \\d|\\d\\+(?!\\w)|\\d( to |–)(many|several)"
        ),
      "minimum",
      value_type
    ),
    # florets and achenes "too young in ours but elsewhere ..." (question 12)
    notes = if_else(
      block == "Blumea lanceolaria" &
        str_detect(
          coalesce(trait, ""),
          "^(flower_(length|sepal|perianth)|fruit|dispersal)"
        ),
      str_squish(paste(coalesce(notes, ""), "Stated for plants elsewhere.")),
      notes
    )
  )

# The size of a ray or ligule has no trait yet (question 3)
is_ligule <- coalesce(
  str_detect(own$entity_measured, "\\blimb$") &
    own$trait %in% c("flower_corolla_lobe_length", "flower_petal_width"),
  FALSE
)
own <- bind_rows(
  own[!is_ligule, ],
  own[is_ligule, ] |>
    distinct(
      block,
      rank,
      trait_value_raw,
      source_section,
      pdf_page,
      printed_page
    ) |>
    mutate(notes = flora_unmapped_note("corolla ligule", "size", ligule_note))
)

# Taraxacum sp. agg. is filed under its genus (question 11). For a trait that
# both descriptions state, the more exact value stays: the genus gives all
# flower colours, the other all leaf divisions.
agg <- "Taraxacum sp. agg."
agg_better <- c("leaf_lamina_division", "leaf_lobation")
genus_traits <- na.omit(own$trait[own$block == "Taraxacum"])
own <- own |>
  filter(
    !(block == "Taraxacum" & trait %in% agg_better),
    !(block == agg & trait %in% setdiff(genus_traits, agg_better))
  ) |>
  mutate(
    notes = if_else(
      block == agg & !is.na(trait),
      str_squish(paste(
        coalesce(notes, ""),
        "Printed as 'Taraxacum sp. agg.' (p. 123), not native (p. 124)."
      )),
      notes
    ),
    rank = if_else(block == agg, "genus", rank),
    block = if_else(block == agg, "Taraxacum", block)
  )

later <- paras |>
  filter(section %notin% c("Description", "Nomenclature"))
later <- map_dfr(seq_len(nrow(later)), \(i) {
  # "Curr. Sci." and "Subfam. Asteroideae" do not end a sentence
  text <- str_replace_all(
    later$text[i],
    paste0(
      "\\b(Trop|Ecol|Malay|Nat|Curr|For|Sci|App|Econ|Pen|Mohd|Bot|Sg|Fl|",
      "Subfam|Pers|Comm|Prod|Rev|Bull|Gard|Kew|Univ|Dict)\\. "
    ),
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
by_hand_later <- filter(manual, source_section != "Description")
later_unmapped <- later |>
  filter(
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
  ) |>
  mutate(
    rank = if_else(block == agg, "genus", rank),
    block = if_else(block == agg, "Taraxacum", block)
  )

# ---- higher ranks, assembly ----------------------------------------------------------

infra <- c("species", "subspecies", "variety")
taxa <- desc_paras |>
  filter(rank %in% infra) |>
  distinct(block, rank)
members <- taxa |>
  filter(block != agg) |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2),
    rank
  )
blocked <- \(d) {
  filter(
    d,
    # no pappus, but two small appendages (question 4)
    !(block == "Parthenium hysterophorus" & trait == "dispersal_appendage"),
    # its genus is in doubt (question 7)
    !(block == "Erigeron oreophilus" & rank_scored_from == "genus")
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
print(attr(copied, "rejected"), n = 150)

# Not native, or not recorded: no Peninsular Malaysian population_region
pages <- c(
  "Acmella ciliata" = "12",
  "Acmella radicans" = "14",
  "Acmella uliginosa" = "14",
  "Ageratina riparia" = "19",
  "Ageratum conyzoides" = "21",
  "Ageratum houstonianum" = "23",
  "Artemisia indica" = "28",
  "Bidens pilosa" = "29",
  "Centratherum punctatum subsp. fruticosum" = "46",
  "Chromolaena odorata" = "48",
  "Conyza bonariensis" = "51",
  "Crassocephalum crepidioides" = "55",
  "Elephantopus mollis" = "62",
  "Elephantopus scaber" = "62",
  "Eleutheranthera ruderalis" = "63",
  "Enydra fluctuans" = "69",
  "Erechtites hieraciifolius var. cacaloides" = "72",
  "Erechtites valerianifolius" = "74",
  "Erigeron karvinskianus" = "76",
  "Galinsoga parviflora" = "77",
  "Galinsoga quadriradiata" = "77",
  "Gnaphalium polycaulon" = "79",
  "Mikania micrantha" = "93",
  "Parthenium hysterophorus" = "95",
  "Pectis prostrata" = "97",
  "Porophyllum ruderale" = "101",
  "Praxelis clematidea" = "103",
  "Silybum marianum" = "107",
  "Sonchus oleraceus" = "109",
  "Sphagneticola trilobata" = "115",
  "Struchium sparganophorum" = "119",
  "Synedrella nodiflora" = "121",
  "Taraxacum sp. agg." = "124",
  "Tithonia diversifolia" = "124",
  "Tridax procumbens" = "126"
)
no_region <- c(
  set_names(paste0("Not native (p. ", pages, ")."), names(pages)),
  "Launaea sarmentosa" = "Not yet collected in the region (p. 87)."
)
stopifnot(names(no_region) %in% taxa$block)

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  inherited,
  copied,
  later_unmapped |> mutate(rank_scored_from = NA_character_)
) |>
  select(-rank) |>
  left_join(
    paras |>
      filter(rank %in% c("family", "genus", infra)) |>
      distinct(block, taxon_rank = rank),
    by = "block"
  ) |>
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
        !str_detect(coalesce(notes, ""), "Stated for plants elsewhere"),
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
  flora_copy_genus_facts(members$block) |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", "subspecies", "variety")),
    taxon_name,
    pdf_page
  ) |>
  # one source term, one order of levels
  mutate(
    trait_value_clean = if_else(
      coalesce(trait_value_clean == "shrub herb", FALSE),
      "herb shrub",
      trait_value_clean
    )
  ) |>
  flora_finalise(traits)
stopifnot(!anyNA(out$taxon_rank))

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

excluded <- c(
  "Blumea aromatica" = "42",
  "Blumea densiflora" = "42",
  "Blumeopsis flava" = "43",
  "Blumea myriocephala" = "42",
  "Blumea glomerata" = "42",
  "Blumea virens" = "43",
  "Blumea wightiana" = "43",
  "Sigesbeckia orientalis" = "142"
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
        block == "Launaea sarmentosa" ~ "not recorded in the region",
        block %in% names(no_region) ~ "not native",
        TRUE ~ "accepted"
      ),
      flag = coalesce(
        if_else(
          block == agg,
          "Not native (p. 124). Rows are under the genus Taraxacum (question 11).",
          NA
        ),
        unname(no_region[block]),
        case_when(
          block == "Erigeron oreophilus" ~
            "Known from the type only; genus in doubt (question 7).",
          block ==
            "Blumea lanceolaria" ~ "Florets and fruits too young in the region (question 12).",
          TRUE ~ ""
        )
      )
    ),
  tibble(
    taxon_name = names(excluded),
    taxon_rank = "species",
    status = "excluded",
    flag = paste0("Listed under Excluded Species (p. ", excluded, ").")
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L)) |>
  select(taxon_name, taxon_rank, status, n_mapped_rows, flag)
stopifnot(!anyDuplicated(flags$taxon_name))
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
