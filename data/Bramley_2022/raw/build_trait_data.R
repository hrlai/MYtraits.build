# Bramley_2022: extract traits from the Flora of Peninsular Malaysia treatment
# of Labiatae (G.L.C. Bramley, R.P.J. de Kok, R. Kiew, D.J. Mabberley & S.
# Sengun 2022, Series II, vol. 9: 3--217). Input is the PDF text layer
# (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Bramley_2022/raw/trait_data.csv      mapped and unmapped records
#   data/Bramley_2022/raw/unmapped_terms.csv  summary of unmapped records
#   data/Bramley_2022/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Staples_2015: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of the chunk before it. Scorers run per organ;
# every chunk that scores nothing stays as an unmapped row. Values read by hand
# (raw/manual_rows.csv) replace those of the parser. Later sections are kept
# one sentence per row. Names are as printed.
#
# Lamiaceae specifics, after Bramley_2011 (question numbers are those of
# metadata.yml):
# - Two-lipped corollas: each lip and lobe is a corolla lobe row, told apart by
#   entity_measured (question 2).
# - "Tube", "lobes" and "lips" belong to the calyx or the corolla named last.
# - The calyx in fruit is not the fruit and has no trait.
# - Nutlets (mericarps) are measured with entity_measured = nutlet, and
#   one-seeded nutlets or pyrenes give seeds_per_fruit (question 3).
# - Ovary locules are half carpels here and are not scored.
# - Petraeovitex, Teijsmanniodendron and Vitex have compound (also
#   unifoliolate) leaves: the blade is the leaflet.
suppressPackageStartupMessages(library(tidyverse))
source("data/Bramley_2022/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Bramley_2022/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
plain_colours <- c(
  "(?<![a-z])whitish\\b|(?<![a-z])white\\b|\\bcream" = "white",
  "(?<![a-z])(grey|greyish)\\b" = "grey",
  "(?<![a-z])brown(ish)?\\b" = "brown",
  "(?<![a-z])(yellow(ish)?|golden)\\b" = "yellow",
  "(?<![a-z])green(ish)?\\b" = "green",
  "(?<![a-z])(blue|bluish)\\b" = "blue",
  "(?<![a-z])(purple|purplish|violet|lilac|mauve)\\b" = "purple",
  "(?<![a-z])pink(ish)?\\b" = "pink",
  "(?<![a-z])(red|reddish|scarlet|crimson)\\b" = "red",
  "(?<![a-z])orange\\b" = "orange",
  "(?<![a-z])black(ish)?\\b" = "black"
)
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  plant_growth_form = c(
    "\\bshrublets?\\b" = "subshrub",
    "\\bsub-?herbaceous\\b" = "herb",
    "\\bherbaceous\\b" = "herb",
    "\\balmost shrubby\\b" = "",
    "\\bclimbing\\b" = "climber",
    "\\bshrubby\\b" = "shrub"
  ),
  life_history = c(
    "\\bshort-lived perennial\\b" = "short_lived_perennial",
    "\\bannual\\b" = "annual",
    "\\bperennial\\b" = "perennial"
  ),
  bark_colour = c("\\bfawn\\b" = "brown"),
  bark_texture = c("\\bscaly\\b" = "flaky", "\\bcracked\\b" = "furrowed"),
  stem_shape = c(
    "\\b(quadrangular|tetragonal|four-?angled|4-gonous)\\b" = "angular",
    "\\bcylindric(al)?\\b" = "terete"
  ),
  leaf_shape = c(
    "\\bdeltoid-ovate\\b" = "deltate ovate",
    "\\brhombic\\b" = "rhomboidal"
  ),
  # "decussate, occasionally ternate": three leaves at a node
  leaf_phyllotaxis = c("\\bternate\\b" = "whorled"),
  leaf_margin = c(
    "\\bteeth\\b|\\bmore-or-less entire\\b|\\bentire towards\\b.*" = ""
  ),
  leaf_apex_shape = c("\\bshortly pointed\\b" = ""),
  leaf_compoundness = c(
    "\\btrifoliolate\\b" = "compound",
    "\\bternate\\b" = ""
  ),
  leaf_lobation = c(
    "\\bentire or 5-lobed\\b" = "unlobed lobed",
    "\\beven unlobed\\b" = "unlobed"
  ),
  inflorescence_type = c(
    # "racemoid", "spike-like": what the thyrse looks like
    "\\b(panicle|raceme|spike|head)-like\\b|\\b(racem|panicul|corymb)oid\\b" = "",
    "\\bterminal (parts?|axis|paniculate inflorescence)\\b" = "",
    "\\balmost capitate\\b" = "",
    "\\bpanicles of [a-z -]*cymes\\b" = "panicle",
    "\\bverticillasters?\\b" = "cyme",
    "\\bheads?\\b|\\bcapitulum\\b" = "head",
    "\\b(appearing|almost|sub|seemingly) ?terminal\\b" = ""
  ),
  flower_shape = c(
    "\\bnarrowly funnel-shaped\\b" = "funnelform",
    "\\b(weakly|slightly|obscurely|indistinctly) (2-lipped|bilabiate)\\b" = "",
    "\\b2-lipped\\b|\\bbilabiate\\b" = "bilabiate"
  ),
  flower_perianth_symmetry = c(
    "\\b(slightly|weakly|more-or-less|almost)\\b[a-z -]*(zygomorphic|regular)" = "",
    "\\birregular\\b" = "zygomorphic"
  ),
  flower_colour = c("\\blavender\\b|\\bmagenta\\b" = "blue_purple"),
  flower_scent_production = c("\\baromatic\\b" = "scent_produced"),
  flower_anther_dehiscence = c(
    "pore-like opening at the apex [a-z ]*\\bsplit[a-z]*" = "poricidal longitudinal_slit",
    "longitudinal slits" = "longitudinal_slit"
  ),
  flower_anther_colour = plain_colours,
  flower_style_colour = plain_colours,
  fruit_type = c(
    "\\bschizocarp\\b" = "schizocarp",
    "\\bdrupaceous\\b" = "drupe"
  ),
  fruit_colour = c(
    "\\bblackish\\b" = "black",
    "\\bbrownish\\b" = "brown",
    "\\b(violet|mauve|lilac)\\b" = "purple",
    "\\bgreyish\\b|\\bgrey\\b" = "",
    "\\bscarlet\\b|\\bcrimson\\b" = "red"
  ),
  fruit_shape = c(
    "\\bspherical\\b" = "globoid",
    "\\bclub-shaped\\b" = "clavate"
  ),
  # a schizocarp that parts into nutlets does not open
  fruit_dehiscence = c("\\bsplitting\\b" = ""),
  fruit_surface_texture = c("\\breticulate\\b" = ""),
  seed_colour = c("\\bbrownish\\b" = "red_brown")
)
local_terms <- local_terms[names(local_terms) %in% names(traits)]
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

compound_genera <- c("Petraeovitex", "Teijsmanniodendron", "Vitex")
bare_note <- paste(
  "Dimension not printed; read as the length",
  "(Bramley_2022 question 4)."
)

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("[‘’]", "'") |>
    str_replace_all("−", "–") |>
    # spaces and full stops misplaced inside numbers
    str_replace_all("(?<=\\d)– (?=\\d)", "–") |>
    str_replace_all("\\(– (?=\\d)", "(–") |>
    str_replace_all("\\b0\\. (?=\\d)", "0.") |>
    str_replace_all("(?<=\\d) \\.(?=\\d)", ".") |>
    str_replace_all("(?<=\\d\\.\\d)\\. ?(?=mm|cm)", " ") |>
    # "3-, 5- or 7-flowered", "3- or 4-flowered"
    str_replace_all("\\b(\\d)-(?:, \\d-)? or (?=\\d-)", "\\1–") |>
    str_replace_all("\\b(\\d), \\d or (?=\\d flowers)", "\\1–") |>
    str_replace_all("(?<=\\d\\)?) (?=foliolate|lobed)", "-") |>
    str_replace_all("\\btwo[- ]lipped\\b", "2-lipped") |>
    str_replace_all("\\(to ternate\\)", "to ternate") |>
    # "Leaves: petioles ..." heads the pieces of its sentence
    str_replace_all(
      "\\b(Leaves|Flowers?|Inflorescences?|Fruits?|Drupes?|Seed): ",
      "\\1; "
    ) |>
    str_replace_all(": (?=(calyx|petioles?|upper pair)\\b)", "; ") |>
    str_replace_all("\\bFlowers (?=calyx)", "Flowers; ") |>
    # rarer states in brackets are alternatives
    str_replace_all(
      " \\(((?:rarely|or rarely|sometimes) [^()]*)\\)",
      ", \\1"
    ) |>
    str_replace_all(" \\(or (\\d)\\)", " or \\1") |>
    str_replace_all("\\bup to (?=\\d)", "to ") |>
    str_replace_all("\\bor more rarely\\b", "or rarely") |>
    # "3–5 mm long and 2 mm wide"
    str_replace_all(
      "(\\d\\)? (?:mm|cm) long) (?:and|by) (?=(?:c\\. )?\\d)",
      "\\1, "
    ) |>
    str_replace_all("\\bdiam\\.(?= [A-Z])", "diameter.") |>
    str_replace_all("\\bdiam\\.", "diameter") |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|less than\\s|to\\s(?:c\\.\\s?)?)?",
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
dry_re <- "\\bdr(y|ying|ied)\\b"
hair_re <- paste0(
  flora_hair_re,
  "|strigill|hispid|hirtell|tomentell|floccose|bristl|glabr|farinose|downy|",
  "papillose|ciliate"
)

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                                                           ,
  "indumentum"     , "^indumentum\\b"                                              ,
  "young stems"    , "^young (branch|branchlet|stem|twig|shoot)"                   ,
  "bark"           , "^(outer )?bark\\b"                                           ,
  "wood"           , "^(sapwood|heartwood|wood|inner bark)\\b"                     ,
  "twigs"          , "^(twigs?|branch(es|lets)?)\\b"                               ,
  "stems"          , "^(aerial |flowering )?stems?\\b"                             ,
  "young leaves"   , "^young leaves\\b"                                            ,
  "stipules"       , "^stipules\\b"                                                ,
  "leaves"         , "^(leaves|crushed leaves|leaflets|laminas?|petioles?)\\b"     ,
  "inflorescences" , "^(inflorescences?|infloresences|cymes|thyrses?|bracts?)\\b"  ,
  "nectary"        , "^nectary\\b"                                                 ,
  "pedicels"       , "^flowering pedicels\\b"                                      ,
  "flowers"        , "^(flowers?|calyx|corolla|stamens|ovary|style)\\b"            ,
  "nutlets"        , "^nutlets?\\b"                                                ,
  "fruiting calyx" , "^(fruiting|fruit) calyx\\b"                                  ,
  "fruits"         , "^(fruits?|drupes?|fruiting|young fruits?|infructescence)\\b" ,
  "seeds"          , "^seeds?\\b"
)
leaf_parts <- tribble(
  ~organ             , ~re                                                                                  ,
  "young leaves"     , "^(young|juvenile|seedling|immature) (leaves|leaf|laminas?)\\b|^when young\\b"       ,
  "petiolules"       , "\\bpetiolul(es?|ate)\\b"                                                            ,
  "pulvinus"         , "\\bpulvin"                                                                          ,
  "lateral leaflets" , "^((side|lateral) (pair of )?(leaflets|ones)|laterals)\\b"                           ,
  "basal leaflets"   , "^(basal|lower|outer) (pair of )?(leaflets|ones)\\b"                                 ,
  "central leaflet"  , "^((central|centre|terminal|middle) (leaflets?|ones?))\\b"                           ,
  "petiole"          , "^petioles?\\b|\\bsessile or (with )?petioles?\\b"                                   ,
  "midrib"           , "^mid(rib|vein)s?\\b|^the midrib\\b"                                                 ,
  "lateral veins"    , "^(main )?(lateral|secondary) (veins?|nerves)\\b|\\bpairs of (lateral |main )*veins" ,
  "venation"         , "^(intercostal|venation|(tertiary )?veins?|reticul|scalariform)"                     ,
  "lower leaves"     , "^(in |the )?(lower|upper|uppermost|basal|floral|cauline|larger|stem) leaves\\b"     ,
  "leaf glands"      , "\\bglands?\\b|\\bscales\\b|\\bpunctate\\b|gland-dotted"                             ,
  "upper surface"    , "^(the )?(upper|adaxial) surfaces?\\b|^glabrous above\\b|^above\\b"                  ,
  "lower surface"    , "^(the |whitish )?(lower|abaxial) surfaces?\\b|^(beneath|below)\\b"                  ,
  "acumen"           , "^acumen\\b|^with acumen"                                                            ,
  "base"             , "^(base|both ends)\\b"                                                               ,
  "margin"           , "^(lamina |leaf )?margins?\\b|^teeth\\b"                                             ,
  "apex"             , "^apex\\b"                                                                           ,
  "leaflets"         , "^leaflets?\\b"                                                                      ,
  "lamina"           , "^(laminas?|blades?)\\b"                                                             ,
  "domatia"          , "\\bdomatia\\b"
)
infl_parts <- tribble(
  ~organ               , ~re                                                                                                                                                          ,
  "peduncle"           , "^(common |the )?peduncles?\\b|\\bsessile or (with )?peduncles?\\b"                                                                                          ,
  "pedicels"           , "^(flowering )?pedicels?\\b"                                                                                                                                 ,
  "bracts"             , "^(bracts and bracteoles|(floral |lower |outer |upper |leafy )?bracts?|floral leaves)\\b"                                                                    ,
  "bracteoles"         , "^((involucral |outer |inner )?bracteoles?|involucr[a-z]+)\\b|^outer \\d involucral|^intergrading with"                                                      ,
  "verticils"          , "^(verticils|verticillasters)\\b"                                                                                                                            ,
  "cymes"              , "^(individual )?cymes?\\b"                                                                                                                                   ,
  "inflorescence axis" , "^(the |with |\\d–\\d tiers of short )?(lower|lowest|side|individual) branches\\b|^(rachis|(main |inflorescence )?ax(is|es)|branches|internodes|sterile)\\b"
)
habit_parts <- tribble(
  ~organ , ~re                                                      ,
  "wood" , "^(inner bark|sapwood|heartwood|hardwood|wood|slash)\\b" ,
  "bark" , "^(outer )?bark\\b"
)
flower_parts <- tribble(
  ~organ          , ~re                                                                                                                                ,
  "pedicels"      , "^pedicels?\\b"                                                                                                                    ,
  "bracteoles"    , "^bracteoles?\\b"                                                                                                                  ,
  "bracts"        , "^bracts?\\b"                                                                                                                      ,
  "calyx tube"    , "^calyx tube\\b"                                                                                                                   ,
  "calyx lobes"   , "^calyx (lobes|teeth)\\b"                                                                                                          ,
  "calyx"         , "^(the )?calyx\\b"                                                                                                                 ,
  "corolla tube"  , "^(the )?corolla[- ]tubes?\\b"                                                                                                     ,
  "corolla lobes" , "^(the )?corolla lobes?\\b"                                                                                                        ,
  "corolla"       , "^(the )?corolla\\b"                                                                                                               ,
  "staminodes"    , "\\bstaminodes?\\b"                                                                                                                ,
  "filaments"     , "^filaments?\\b"                                                                                                                   ,
  "anthers"       , "^anthers?\\b"                                                                                                                     ,
  "connective"    , "^connective\\b"                                                                                                                   ,
  "stamens"       , "^(the )?((lower|upper|posterior|anterior|longer|shorter|both) (pair of )?)?stamens?\\b|^(lower|upper|anterior|posterior) pair\\b" ,
  "nectary"       , "^(nectary|disc)\\b"                                                                                                               ,
  "pollen"        , "^pollen\\b"                                                                                                                       ,
  "ovules"        , "\\bovules?\\b"                                                                                                                    ,
  "style"         , "^styles?\\b|^ovary with (white )?style\\b"                                                                                        ,
  "ovary"         , "^ovary\\b"                                                                                                                        ,
  "stigma lobes"  , "^(the )?stigma[- ]lobes\\b"                                                                                                       ,
  "stigma"        , "^stigmas?\\b"                                                                                                                     ,
  "flowers"       , "^flowers?\\b"
)
# "tube", "lobes" and "lips" of the calyx or corolla named last
whorl_parts <- tribble(
  ~organ            , ~re                                                                                                                                                                                                          ,
  "central lobe"    , "^(the )?(lower lip )?(central|centre|middle|medium|mid|median)[- ]?lobe\\b|^(midlobe|mid-lobe)\\b"                                                                                                          ,
  "side lobes"      , "^(the |lower lip )?(side|lateral|two lateral|2 lateral) (lobes|teeth)\\b"                                                                                                                                   ,
  "upper lip lobes" , "^(the )?lobes of (the )?upper lip\\b"                                                                                                                                                                       ,
  "lower lip lobes" , "^(the )?lobes of (the )?lower lip\\b"                                                                                                                                                                       ,
  "upper lip"       , "^(the )?(upper|posterior|adaxial) lip\\b"                                                                                                                                                                   ,
  "lower lip"       , "^(the )?(lower|anterior|abaxial) lip\\b"                                                                                                                                                                    ,
  "upper lobes"     , "^(the )?(two |2 )?(upper|posterior) lobes?\\b"                                                                                                                                                              ,
  "lower lobes"     , "^(the )?(lower|anterior) lobes?\\b"                                                                                                                                                                         ,
  "tube"            , "^tubes?\\b"                                                                                                                                                                                                 ,
  "lobes"           , "^(the )?(\\d )?([a-z-]+ )?(lobes?|teeth)\\b|^(each|these|with|divided into) [^,]*(lobes|\\d (mm|cm) (long|\u00d7))"                                                                                         ,
  "part"            , "^(outer|inner|both) surfaces?\\b|^(outside|inside|throat|mouth|apex|apices|margins?|edges|base|annulus|ribs|veins|tips)\\b|^(with )?(a |dense )?(ring|pad|patch|tuft|band)s?\\b|\\bhairs?\\b|\\bglands?\\b"
)
fruit_parts <- tribble(
  ~organ           , ~re                                                                                                                                  ,
  "fruiting calyx" , "\\bcalyx\\b|^(subtended|enclosed|surrounded|sitting|covered) by\\b|^calyces\\b|^(calyx )?(lobes|tube|teeth|upper lip|lower lip)\\b" ,
  "bracts"         , "\\bbract(eole)?s\\b"                                                                                                                ,
  "pedicels"       , "^(fruiting )?pedicels?\\b|^(fruit )?stalks?\\b"                                                                                     ,
  "nutlets"        , "^nutlets?\\b"                                                                                                                       ,
  "pyrenes"        , "\\bpyrenes?\\b"                                                                                                                     ,
  "endocarp"       , "^(endocarp|stone)\\b"                                                                                                               ,
  "exocarp"        , "^(exocarp|pericarp|mesocarp)\\b"                                                                                                    ,
  "young fruits"   , "^(young|immature|when young)\\b"                                                                                                    ,
  "fruit part"     , "^(apex|base|scar|attachment|abscission)\\b|\\bscar\\b|\\bareole\\b"                                                                 ,
  "seeds"          , "^(seeds?|testa)\\b"                                                                                                                 ,
  "fruits"         , "^(fruits?|drupes?)\\b"
)
transient <- c(
  "part",
  "fruit part",
  "leaf glands",
  "acumen",
  "domatia",
  "pulvinus",
  "midrib",
  "venation",
  "lateral veins"
)
corolla_whole_re <- "^(strongly |distinctly )?(2-lipped|\\d(–\\d)?-(lobed|merous)|zygomorphic|bilabiate)$|scented|fragrant"
fruit_whole_re <- paste0(
  "^(smooth|glabrous|shiny|glossy|dull|ripening|fleshy|dry|indehiscent)\\b|",
  "\\b(when|at) (mature|maturity|ripe)|\\d-seeded$|",
  "^(\\(?(dark|deep|pale|bright|light) )?(green|purple|brown|black|yellow|orange|red|white|blue)[a-z-]*\\b"
)

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  whorl <- "corolla"
  out <- vector("list", length(sents))
  for (si in seq_along(sents)) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- flora_match_organ(s, sent_organs)
    if (is.na(s_org) && si == 1) {
      s_org <- "habit"
    }
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    parts <- switch(
      s_org,
      leaves = leaf_parts,
      inflorescences = infl_parts,
      flowers = flower_parts,
      fruits = ,
      `fruiting calyx` = fruit_parts,
      nutlets = fruit_parts,
      habit = ,
      bark = habit_parts,
      NULL
    )
    pieces <- flora_split_pieces(s, ";")
    cur <- s_org
    base <- s_org
    rows <- list()
    for (pi in seq_along(pieces)) {
      chunks <- flora_split_pieces(pieces[pi], ",")
      for (ci in seq_along(chunks)) {
        lx <- str_to_lower(chunks[ci])
        if (ci == 1 && pi > 1 && s_org %in% c("leaves", "habit", "stems")) {
          # an unlabelled later piece of the leaf sentence is the blade
          cur <- if (s_org == "leaves") "lamina" else s_org
          base <- cur
        }
        if (ci == 1 && pi > 1 && s_org == "fruits" && cur %in% transient) {
          cur <- "fruits"
          base <- cur
        }
        o <- if (is.null(parts)) {
          NA_character_
        } else {
          flora_match_organ(chunks[ci], parts)
        }
        # "with short hairs on veins and sessile glands below"
        if (o %in% "leaf glands" && str_detect(lx, "(?<!glandular )hairs\\b")) {
          o <- NA_character_
        }
        if (s_org == "flowers") {
          if (is.na(o)) {
            w <- flora_match_organ(chunks[ci], whorl_parts)
            if (cur %in% c("stigma", "stigma lobes") && w %in% "lobes") {
              o <- "stigma lobes"
            } else if (!is.na(w)) {
              in_whorl <- str_detect(cur, "^(calyx|corolla)")
              if (w == "part" && !in_whorl) {
                o <- "part"
              } else {
                if (w == "lobes" && str_detect(cur, "(upper|lower) lip$")) {
                  w <- paste(str_extract(cur, "(upper|lower) lip"), "lobes")
                }
                o <- if (w == "part") w else paste(whorl, w)
              }
            }
          }
          if (o %in% c("calyx", "calyx lobes", "calyx tube")) {
            whorl <- "calyx"
          }
          if (o %in% c("corolla", "corolla tube", "corolla lobes")) {
            whorl <- "corolla"
          }
        }
        if (!is.na(o)) {
          cur <- o
          if (o %notin% transient) {
            base <- o
          }
        } else if (s_org == "flowers") {
          if (
            str_detect(cur, "^corolla|part") &&
              !str_detect(cur, " lip$") &&
              str_detect(lx, corolla_whole_re)
          ) {
            cur <- whorl
            base <- cur
          } else if (
            cur == "part" &&
              str_detect(lx, "^(c\\. |less than )?[\\d(][^,]* mm long$") &&
              !str_detect(
                chunks[ci - 1],
                paste0("ring|annulus|gland|pad|patch|", size_re, "|", hair_re)
              )
          ) {
            cur <- base
          }
        } else if (s_org %in% c("fruits", "nutlets")) {
          if (cur %in% transient && str_detect(lx, fruit_whole_re)) {
            cur <- base
          }
          if (cur == "fruiting calyx" && str_detect(lx, "\\bripen")) {
            cur <- s_org
            base <- cur
          }
        } else if (s_org == "leaves") {
          is_blade <- str_detect(lx, "×|coriaceous|chartaceous|membranous") ||
            !is.null(flora_score_cat(lx, "leaf_shape", dict)) &&
              !str_detect(lx, "\\bin cross|surface|winged")
          if (cur %in% c("petiole", "lower leaves") && is_blade) {
            cur <- "lamina"
            base <- cur
          } else if (
            cur %in%
              c("base", "apex", "margin", transient) &&
              str_detect(
                lx,
                paste0(hair_re, "|coriaceous|chartaceous|membranous|", size_re)
              ) &&
              base != "petiole"
          ) {
            cur <- "lamina"
          }
        }
        rows[[length(rows) + 1]] <- tibble(
          sentence = si,
          piece = pi,
          chunk = ci,
          sent_organ = s_org,
          organ = cur,
          piece_text = pieces[pi],
          text = chunks[ci]
        )
      }
    }
    out[[si]] <- bind_rows(rows)
  }
  bind_rows(out)
}

# Joins the chunks of one list again: "base cuneate, rounded or cordate" is one
# statement. Chunks with a size or hairs stay apart. In organs with several
# characters only a chunk that opens with "or" or a commonness word is joined.
join_all <- c("base", "apex", "margin")
join_or <- c(
  "habit",
  "stems",
  "twigs",
  "leaves",
  "lamina",
  "leaflets",
  "inflorescences",
  "corolla",
  "fruits",
  "nutlets"
)
join_lists <- function(cl) {
  lx <- str_to_lower(cl$text)
  own <- str_detect(
    lx,
    paste0(
      size_re,
      "|",
      hair_re,
      "|inside|outside|centre|\\bdr(y|ying|ied)\\b|above|beneath|coriaceous|",
      "chartaceous|membranous|leathery|fleshy|in fruit|\\bwith\\b"
    )
  )
  starts_or <- str_detect(lx, paste0("^(or|to|less often) |^", flora_qual_re))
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
  "\\bsoon\\b|becoming|with age"
)
vein_re <- "\\b(midribs?|midveins?|veins?|venation|nerves|intercostals)\\b"
# "glabrous", "hairy", "glabrous hairy" (alternatives), "age", "part" or NA
hair_state <- function(x) {
  lx <- str_to_lower(x) |>
    str_remove_all("\\b(or nearly so|almost|nearly) ?") |>
    str_replace("without hairs", "glabrous")
  if (
    str_detect(lx, "\\bat (the )?base\\b|\\bnear\\b|\\baxils?\\b|\\bnodes\\b")
  ) {
    return("part")
  }
  if (
    str_detect(lx, "more-or-less glabrous|\\bpapill|\\bglandular\\b(?! hairs)")
  ) {
    return("part")
  }
  alt <- str_split_1(lx, ", |\\b(?=(?:or|to)\\b)")
  glab <- str_detect(alt, "glabrous")
  hairy <- str_detect(alt, hair_re) & !glab
  if (str_detect(lx, age_re)) {
    "age"
  } else if (
    str_detect(
      lx,
      "glabrous (except|apart|with [a-z ]*hairs)|otherwise glabrous"
    )
  ) {
    if (str_detect(lx, vein_re)) "hairy" else "part"
  } else if (any(glab) && any(hairy)) {
    if (str_detect(lx, vein_re)) "part" else "glabrous hairy"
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
      "[a-z-]*(glabrous|tomentos|tomentose|tomentellous|tomentum|pubescen|",
      "puberul|velutin|hispid|hirtellous|hirsut|strigos|strigill|sericeous|",
      "villous|woolly|pilos|hair|velvety|indumentum|farinose|downy)[a-z]*"
    )
  )[[1]]
  glab <- str_detect(words, "glabrous")
  c(
    if (str_detect(state, "glabrous")) first(words[glab]),
    if (str_detect(state, "hairy")) first(c(words[!glab], "hairy"))
  ) |>
    paste(collapse = " ")
}
# One state per organ from all its hair clauses: none when they disagree,
# change with age or hold for a part.
hair_rows <- function(
  trait,
  x,
  state = NULL,
  em = NA,
  notes = NA,
  levels = NULL
) {
  state <- state %||%
    {
      s <- unique(na.omit(map_chr(x, hair_state)))
      if (length(s) == 1 && s %notin% c("age", "part")) s else NA_character_
    }
  if (is.na(state)) {
    return(NULL)
  }
  raw <- paste(x, collapse = ", ")
  flora_row(
    trait,
    hair_word(raw, state),
    if (is.null(levels)) state else str_replace(state, "hairy", levels),
    em = as.character(em),
    raw = raw,
    notes = as.character(notes)
  )
}

# State of the leaf from its surfaces: hairy when one is always hairy, glabrous
# when both are; with alternatives on one surface and nothing hairy on the
# other, both states. None when a surface changes with age (user rule).
leaf_hair_state <- function(cl) {
  st <- map_chr(cl$text, hair_state)
  lx <- str_to_lower(cl$text)
  side <- case_when(
    str_detect(lx, "above and (beneath|below)|both (sides|surfaces)") ~ "both",
    str_detect(lx, "\\babove\\b.*(beneath|\\bbelow\\b)") ~ "both",
    cl$organ == "upper surface" | str_detect(lx, "\\babove\\b|adaxially") ~
      "upper",
    cl$organ == "lower surface" |
      str_detect(lx, "beneath|\\bbelow\\b|abaxial") ~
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
  } else if (any(st == "part")) {
    NA_character_
  } else if (any(side == "both") || all(c("upper", "lower") %in% side)) {
    if (any(st == "glabrous hairy")) "glabrous hairy" else "glabrous"
  } else {
    NA_character_
  }
}
vein_note <- function(x, state) {
  x <- str_to_lower(x)
  x <- x[!is.na(map_chr(x, hair_state))]
  hairy <- x[map_chr(x, hair_state) %in% "hairy"]
  if (state != "hairy" || !all(str_detect(hairy, vein_re))) {
    return(NA_character_)
  }
  mid <- any(str_detect(hairy, "\\bmid(rib|vein)"))
  vein <- any(str_detect(hairy, "\\b(veins?|venation|nerves|intercostals)\\b"))
  if (any(str_detect(hairy, "especially|particularly|surfaces?, "))) {
    return(NA_character_)
  }
  paste0(
    "Hairs stated on the ",
    if (mid && vein) {
      "midrib and veins"
    } else if (mid) {
      "midrib"
    } else {
      "veins"
    },
    "."
  )
}

# Adds the hair rows to the clause table of one description; the row goes with
# the first hair clause of the organ, the others count as scored.
add_hairs <- function(cl, leaf_em) {
  cl$used <- FALSE
  lx <- str_to_lower(cl$text)
  is_hair <- str_detect(lx, hair_re) &
    !str_detect(lx, "\\bdr(y|ying|ied)\\b(?! when)|\\bscales\\b")
  put <- \(cl, i, rows) {
    if (!is.null(rows) && length(i)) {
      cl$rows[[i[1]]] <- bind_rows(cl$rows[[i[1]]], rows)
      cl$used[i] <- TRUE
    }
    cl
  }
  stem <- which(cl$organ %in% c("stems", "twigs") & is_hair)
  if (length(stem)) {
    cl <- put(cl, stem, hair_rows("stem_hairs", cl$text[stem]))
  }
  # "Indumentum of stems, petioles and inflorescences with dense hairs"
  ind <- which(cl$sent_organ == "indumentum")
  if (length(ind) && !length(stem)) {
    whole <- paste(lx[ind], collapse = ", ")
    stems <- paste(
      lx[cl$sent_organ %in% c("habit", "stems", "twigs")],
      collapse = ", "
    )
    if (
      str_detect(
        whole,
        "^indumentum (of|on)( the)?( smaller)? (stems?|branch(es|lets)|twigs)\\b"
      ) &&
        str_detect(whole, "hair|tomentose|woolly|mealy") &&
        !str_detect(stems, "glabr|\\bwith age\\b")
    ) {
      cl <- put(
        cl,
        ind,
        hair_rows("stem_hairs", paste(cl$text[ind], collapse = ", "), "hairy")
      )
    }
  }
  leaf <- which(
    cl$organ %in%
      c("leaves", "lamina", "leaflets", "upper surface", "lower surface") &
      cl$sent_organ == "leaves" &
      is_hair |
      # "venation pubescent beneath"
      cl$organ %in%
        c("midrib", "venation", "lateral veins") &
        is_hair &
        str_detect(lx, "\\b(above|beneath|surfaces?)\\b") &
        !str_detect(lx, "glabr|\\bglands\\b")
  )
  if (length(leaf)) {
    state <- leaf_hair_state(cl[leaf, ])
    if (!is.na(state)) {
      cl <- put(
        cl,
        leaf,
        hair_rows(
          "leaf_hairs_adult_leaves",
          cl$text[leaf],
          state,
          leaf_em,
          vein_note(cl$text[leaf], state)
        )
      )
    }
  }
  fruit <- which(cl$organ %in% c("fruits", "exocarp") & is_hair)
  if (length(fruit)) {
    cl <- put(cl, fruit, hair_rows("fruit_surface_hairs", cl$text[fruit]))
  }
  nut <- which(cl$organ == "nutlets" & is_hair)
  if (length(nut)) {
    cl <- put(
      cl,
      nut,
      hair_rows("fruit_surface_hairs", cl$text[nut], em = "nutlet")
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
    trait_value_raw = raw,
    trait_value_clean = map_chr(
      str_split(trait_value_clean, " "),
      \(v) paste(unique(v), collapse = " ")
    )
  )
}

lobe_em <- c(
  "corolla lobes" = "corolla lobe",
  "corolla central lobe" = "central lobe of lower corolla lip",
  "corolla side lobes" = "side lobes of lower corolla lip",
  "corolla upper lip lobes" = "lobes of upper corolla lip",
  "corolla lower lip lobes" = "lobes of lower corolla lip",
  "corolla upper lobes" = "upper corolla lobes",
  "corolla lower lobes" = "lower corolla lobes",
  "corolla upper lip" = "upper corolla lip",
  "corolla lower lip" = "lower corolla lip"
)
calyx_em <- c(
  "calyx lobes" = "calyx lobe",
  "calyx central lobe" = "central calyx lobe",
  "calyx side lobes" = "lateral calyx lobes",
  "calyx upper lip lobes" = "lobes of upper calyx lip",
  "calyx lower lip lobes" = "lobes of lower calyx lip",
  "calyx upper lobes" = "upper calyx lobes",
  "calyx lower lobes" = "lower calyx lobes"
)
merism_note <- "Corolla lobes counted."
nutlet_note <- "One-seeded nutlets counted (p. 4; Bramley_2022 question 3)."

# A size of another part or stage than the organ of its clause
other_size_re <- paste0(
  "in fruit|insert|\\bacumen\\b|\\bhairs\\b|\\bmucro\\b|\\bawn\\b|thick$|",
  "wide\\b|\\bteeth\\b|exserted|protruding|apart|from the|exceeding|",
  "across|diameter|wide$|above|below|between|for \\d"
)

score_chunk <- function(cl, block, rank) {
  x <- cl$text
  y0 <- str_squish(flora_drop_asides(x))
  lx <- str_to_lower(y0)
  organ <- cl$organ
  acc <- flora_collector()
  add <- acc$add
  # "elsewhere to 13 × 6 cm": plants elsewhere, read by hand
  if (is_doubtful(block, x) || str_detect(lx, "^elsewhere\\b")) {
    return(NULL)
  }
  before <- str_to_lower(str_split_fixed(cl$piece_text, fixed(x), 2)[, 1])
  compound <- word(block, 1) %in% compound_genera
  leaf_em <- if (compound) "leaflet" else NA_character_
  dried <- str_detect(lx, "\\bdr(y|ying|ied)\\b")
  # the clause without the organ noun it opens with
  core <- str_remove(
    lx,
    paste0(
      "^(leaves|laminas?|leaflets|inflorescences?|flowers?|corolla|fruits?|",
      "drupes?|nutlets?|stems?|twigs|bark|branches|seeds?|anthers) "
    )
  )
  has_size <- str_detect(lx, size_re)
  dims <- \(tr, em = NA_character_) {
    if (!str_detect(lx, "in fruit|\\bhairs\\b")) add(dim_rows(tr, y0, em))
  }
  # a length: "2–5 cm long", or the size alone ("petiole 2–5 cm")
  len <- \(
    trait,
    em = NA_character_,
    key = "(long|tall)",
    notes = NA_character_
  ) {
    if (!has_size || !is.null(flora_grab_dims(y0, rng))) {
      return(NULL)
    }
    # "to 5 mm long with long hairs", "1–3 mm in flower"
    y0 <- str_remove(y0, " with [a-z, -]*hairs$| (in flower|at anthesis)$")
    lx <- str_to_lower(y0)
    if (
      str_detect(lx, "\\bhairs\\b|exserted|protruding|insert|\\bin fruit\\b")
    ) {
      return(NULL)
    }
    long <- flora_grab(y0, key, rng)
    if (!is.na(long)) {
      add(mut(
        num_rows(trait, str_remove(long, " [a-z]+$"), em, notes, cq_text = y0),
        trait_value_raw = x
      ))
      return(NULL)
    }
    bare <- str_extract(y0, paste0(rng, unit_re, "$"))
    if (!is.na(bare) && !str_detect(lx, other_size_re)) {
      add(mut(
        num_rows(trait, bare, em, notes = bare_note, cq_text = y0),
        trait_value_raw = x
      ))
    }
  }
  wid <- \(
    trait,
    key = "(wide|broad)",
    em = NA_character_,
    notes = NA_character_
  ) {
    y <- str_replace(y0, " in diameter", " diameter")
    if (str_detect(lx, "\\bhairs\\b")) {
      return(NULL)
    }
    g <- if (is.null(flora_grab_dims(y, rng))) flora_grab(y, key, rng) else NA
    if (!is.na(g)) {
      add(mut(
        num_rows(trait, str_remove(g, " [a-z]+$"), em, notes, cq_text = y0),
        trait_value_raw = x
      ))
    }
  }
  cats <- \(tr, y = core, em = NA_character_) {
    if (length(y) && !is.na(y)) {
      walk(tr, \(t) add(cat_rows(t, y, em, raw = x)))
    }
  }
  counts <- \(trait, v, ...) {
    if (length(v) && !is.na(v)) {
      add(count_rows(trait, x, v, ...))
    }
  }
  flower_count <- \(em = NA_character_) {
    v <- str_match(
      lx,
      paste0(
        "(?<![\\d–(×.] ?|more than )(",
        cnt,
        ")(-flowered\\b| flowers\\b)"
      )
    )[, 2]
    if (!is.na(v) && !has_size) {
      add(mut(
        count_rows("flowers_per_inflorescence", x, v),
        entity_measured = em
      ))
    }
  }
  merism <- \() {
    m <- str_match(
      lx,
      paste0(
        "(?:^|corolla |2-lipped )(?:divided into |with |of |lobes )?(",
        cnt,
        ")(-merous$|-lobed$| (?:[a-z-]+ ){0,3}lobes\\b|$)"
      )
    )
    if (!is.na(m[1, 1]) && (m[1, 3] != "" || str_detect(lx, "^lobes "))) {
      counts("flower_perianth_merism", m[1, 2], notes = merism_note)
    }
  }
  # colours of the ground, not of the inside, a tinge or a part
  flower_colour <- \(em = NA_character_) {
    y <- core |>
      str_remove(" (with|marked|streaked|speckled|tinged|spotted) .*$") |>
      str_remove(" outside$")
    if (
      !str_detect(
        y,
        paste0(
          size_re,
          "|inside|within|centre|tinged?\\b|gland|fading|base|margins?|",
          "when dry|dried|drying|markings|\\bon (the )?central|",
          hair_re
        )
      )
    ) {
      cats("flower_colour", y, em)
    }
  }
  fruit_colour <- \(em = NA_character_) {
    if (
      dried ||
        str_detect(core, paste0("immature|young|inside|unripe|gland|", hair_re))
    ) {
      return(NULL)
    }
    ripe_re <- "\\b(turning|ripening|becoming|maturing|eventually|then|later|finally)\\b"
    y <- str_remove(core, paste0("^.*", ripe_re, "( to)?"))
    r <- cat_rows("fruit_colour", y, em, raw = x)
    after <- str_split_fixed(cl$piece_text, fixed(x), 2)[, 2]
    if (
      !str_detect(core, ripe_re) &&
        str_detect(after, ripe_re) ||
        !str_detect(core, "ripening") && str_detect(after, "ripening")
    ) {
      # "green, ripening red", "sometimes turning white, then ripening black"
      return(NULL)
    }
    if (
      !str_detect(cl$piece_text, paste0(ripe_re, "|\\bripe\\b|\\bmature\\b"))
    ) {
      r <- mut(
        r,
        notes = "Ripeness not stated (Kochummen_1995_2 question 3)."
      )
    }
    add(r)
  }
  blade <- \(em) {
    size_em <- case_when(
      organ %in% c("lateral leaflets", "basal leaflets") ~ organ,
      organ == "central leaflet" ~ "central leaflet",
      TRUE ~ em
    )
    dims(
      paste0(if (compound) "leaflet" else "leaf", c("_length", "_width")),
      size_em
    )
    len(if (compound) "leaflet_length" else "leaf_length", size_em)
    if (!compound) {
      wid("leaf_width")
    }
    if (has_size || organ %in% c("lateral leaflets", "basal leaflets")) {
      return(NULL)
    }
    if (!str_detect(core, "surface|\\babove\\b|\\bbeneath\\b|vein")) {
      cats("leaf_shape", str_remove(core, "^margins? .*$"), em)
    }
    if (!dried) {
      if (!str_detect(core, "gland|\\bdots\\b|punctate")) {
        cats("leaf_constitution", em = em)
      }
      side <- case_when(
        str_detect(core, "\\babove\\b") ~ "upper surface",
        str_detect(core, "beneath|\\bbelow\\b") ~ "lower surface",
        TRUE ~ em
      )
      if (!str_detect(core, hair_re)) {
        cats("leaf_surface_reflectivity", em = side)
        if (str_detect(core, "green") && !str_detect(core, "drying")) {
          cats(
            "leaf_surface_colour",
            str_remove(core, " with [a-z ]*veins$"),
            em = side
          )
        }
      }
    }
  }
  switch(
    organ,
    habit = {
      forms <- str_remove(lx, "\\bbeginning to flower.*$|\\bflowering at.*$") |>
        str_remove("\\b(often|usually|sometimes) (much-)?(un)?branched\\b")
      if (
        cl$piece == 1 &&
          !str_detect(lx, "^(bole|bark|crown|dbh|buttress|rooting)")
      ) {
        cats("plant_growth_form", forms)
        cats("life_history", forms)
        height_rows(add, y0, x, before)
      }
      if (
        str_detect(lx, "\\b(bole|trunk)\\b.*(diameter|dbh)|^[^×]*\\bdbh$") ||
          str_detect(before, "\\bbole\\b[^,]*, $") &&
            str_detect(lx, "diameter$")
      ) {
        g <- str_match(
          y0,
          paste0("(", rng, unit_re, ") (?:in )?(?:diameter|dbh)")
        )[, 2]
        if (!is.na(g)) {
          at_bh <- str_detect(lx, "dbh|breast height")
          add(mut(
            num_rows(
              if (at_bh) "plant_diameter_breast_height" else "stem_diameter",
              g,
              cq_text = lx
            ),
            trait_value_raw = x,
            notes = if (at_bh) {
              NA_character_
            } else {
              "Trunk diameter; no height of measurement stated."
            }
          ))
        }
      }
      cats("stem_base_form", lx)
      habit_rows(add, lx, x)
    },
    stems = ,
    twigs = {
      em <- if (organ == "twigs") "twigs" else NA_character_
      if (!dried) {
        cats("stem_shape", str_remove(lx, "\\bbecoming.*$"), em)
      }
      if (organ == "stems") {
        habit_rows(add, lx, x)
        # "Stems 30–60 cm tall", "erect shoot to 5 cm tall"
        if (
          !str_detect(lx, "internode|branches|beginning") &&
            !str_detect(before, "(\\bhairs [^,;]*|\\bbranches [^,;]*), $")
        ) {
          tall <- str_detect(lx, "\\btall\\b")
          len(
            if (tall) "plant_height" else "stem_length",
            if (str_detect(lx, "\\bshoots?\\b")) {
              "erect shoot"
            } else if (tall) {
              "stem"
            } else {
              NA_character_
            }
          )
        }
      }
      cats("plant_physical_defence_structures", lx, em)
    },
    bark = {
      if (!str_detect(lx, "inner")) {
        cats(
          c("bark_colour", "bark_texture"),
          str_remove(lx, "\\binner.*$|\\bmore-or-less smooth\\b")
        )
      }
    },
    leaves = {
      cats(c("leaf_phyllotaxis", "leaf_arrangement"))
      if (!has_size) {
        cats("leaf_petiole_presence")
        cats("leaf_compoundness")
        cats("leaf_lamina_division")
        cats("leaf_lobation")
      }
      m <- str_match(
        core,
        paste0("(?:^|with |to )(", cnt, ")(-foliolate| leaflets)\\b")
      )
      if (!is.na(m[1, 1])) {
        counts("leaflet_count", m[1, 2])
      }
      if (!str_detect(lx, "\\d")) {
        cats("leaf_constitution", em = leaf_em)
        cats("leaf_shape", em = leaf_em)
      }
      dims(c("leaf_length", "leaf_width"))
    },
    lamina = ,
    leaflets = ,
    `central leaflet` = ,
    `lateral leaflets` = ,
    `basal leaflets` = {
      m <- str_match(core, paste0("^(leaflets )?(", cnt, ")$"))
      if (compound && !is.na(m[1, 1])) {
        counts("leaflet_count", m[1, 3])
      }
      blade(leaf_em)
    },
    `lower surface` = ,
    `upper surface` = if (!has_size && !dried && !str_detect(lx, hair_re)) {
      em <- if (compound) paste(organ, "of leaflet") else organ
      cats("leaf_surface_reflectivity", em = em)
      if (str_detect(lx, "green|purple") && !str_detect(lx, "veins")) {
        cats("leaf_surface_colour", em = em)
      }
      cats("leaf_glaucousness", str_remove(lx, "whitish"), em)
    },
    margin = {
      cats("leaf_margin", lx, leaf_em)
      if (str_detect(lx, "lobed")) {
        cats("leaf_lobation", lx, leaf_em)
      }
      cats("leaf_margin_posture", lx, leaf_em)
    },
    base = cats("leaf_base_shape", str_remove(lx, " with .*$"), leaf_em),
    apex = if (!has_size) {
      cats("leaf_apex_shape", str_remove(lx, " with .*$"), leaf_em)
    },
    petiole = {
      len("petiole_length")
      wid("petiole_width", "thick", notes = "Thickness of a terete petiole.")
      if (str_detect(lx, "\\bsessile or (with )?petiole")) {
        add(row(
          "leaf_petiole_presence",
          "sessile petiole",
          "petiole_absent petiole_present",
          raw = x
        ))
      }
      if (str_detect(lx, "\\b(absent|very short or absent)$")) {
        add(row("leaf_petiole_presence", lx, "petiole_absent", raw = x))
      }
    },
    stipules = cats("leaf_stipule_presence", lx),
    `lateral veins` = cats("leaf_intramarginal_vein", lx, leaf_em),
    inflorescences = {
      if (!str_detect(lx, "^flowers\\b")) {
        cats(
          "inflorescence_type",
          str_remove(core, ",? ?(sometimes|often)? ?appearing [a-z]+")
        )
      }
      len("inflorescence_length")
      wid("inflorescence_diameter", "(diameter|across|wide)")
      flower_count(
        if (str_detect(lx, "\\bverticil") && !str_detect(lx, "cymes each")) {
          "verticillaster"
        } else if (str_detect(cl$piece_text, "\\bcymes?\\b|\\bdichasi")) {
          "cyme"
        } else {
          NA_character_
        }
      )
    },
    peduncle = {
      len("inflorescence_peduncle_length")
    },
    pedicels = len("pedicel_length"),
    bracts = {
      if (!str_detect(lx, "^(lower|leafy|bracts and)")) {
        dims(c("flower_bract_length", "flower_bract_width"))
        len("flower_bract_length")
        wid("flower_bract_width")
      }
    },
    bracteoles = {
      em <- str_extract_all(
        paste0(before, lx),
        "\\b(outer|inner)\\b(?= (\\d )?(involucral |linear|bracteole))"
      )[[1]]
      em <- if (length(em)) paste(last(em), "bracteoles") else NA_character_
      dims(c("flower_bracteole_length", "flower_bracteole_width"), em)
      len("flower_bracteole_length", em)
      wid("flower_bracteole_width", em = em)
    },
    verticils = {
      cats("inflorescence_type", lx)
      flower_count("verticillaster")
    },
    cymes = flower_count("cyme"),
    flowers = {
      cats(c("flower_structural_sex_type", "flower_perianth_symmetry"))
      cats(c("flower_scent_production", "flower_orientation"))
      len("flower_length")
      wid("flower_diameter", "(diameter|across|wide)")
      m <- str_match(lx, paste0("\\b(", cnt, ")-merous\\b"))
      counts("flower_perianth_merism", m[1, 2])
      flower_colour()
    },
    `calyx lobes` = ,
    `calyx central lobe` = ,
    `calyx side lobes` = ,
    `calyx upper lip lobes` = ,
    `calyx lower lip lobes` = ,
    `calyx upper lobes` = ,
    `calyx lower lobes` = {
      em <- calyx_em[[organ]]
      dims(c("flower_sepal_length", "flower_sepal_width"), em)
      len("flower_sepal_length", em)
      wid("flower_sepal_width", em = em)
    },
    corolla = {
      len("flower_length", "corolla")
      if (!str_detect(lx, "mouth|dilating")) {
        wid("flower_diameter", "(diameter|across|wide)", "corolla")
      }
      if (!has_size) {
        cats(c(
          "flower_shape",
          "flower_perianth_symmetry",
          "flower_scent_production"
        ))
        flower_colour()
      }
      merism()
    },
    `corolla tube` = {
      dims(c("flower_tube_length", NA), "corolla tube")
      if (!str_detect(lx, "\\bnarrow at\\b|\\bbasal\\b")) {
        len("flower_tube_length", "corolla tube")
      }
    },
    `corolla lobes` = ,
    `corolla central lobe` = ,
    `corolla side lobes` = ,
    `corolla upper lip lobes` = ,
    `corolla lower lip lobes` = ,
    `corolla upper lobes` = ,
    `corolla lower lobes` = ,
    `corolla upper lip` = ,
    `corolla lower lip` = {
      em <- lobe_em[[organ]]
      dims(c("flower_corolla_lobe_length", "flower_petal_width"), em)
      len("flower_corolla_lobe_length", em)
      wid("flower_petal_width", em = em)
      if (organ == "corolla lobes") {
        merism()
      }
    },
    stamens = {
      m <- str_match(
        lx,
        paste0("^stamens (", cnt, ")(?! mm|\\d|–)( or (\\d))?")
      )
      if (!is.na(m[1, 1])) {
        v <- if (is.na(m[1, 4])) m[1, 2] else paste0(m[1, 2], "–", m[1, 4])
        counts("flower_fertile_stamens_count", v)
      }
      m <- str_match(lx, "^fertile stamens (\\d)\\b")
      if (!is.na(m[1, 1])) {
        counts("flower_fertile_stamens_count", m[1, 2])
      }
      pair <- str_extract(lx, "^(upper|lower|longer|shorter)\\b") |>
        coalesce(str_match(before, "\\b(upper|lower) pair fertile, $")[, 2])
      if (
        !is.na(pair) ||
          str_detect(lx, "\\bfilaments?\\b|^stamens |^(to |c\\. )?\\d")
      ) {
        fil <- str_detect(lx, "\\bfilaments?\\b") ||
          str_detect(before, "\\bfilaments?\\b[^;]*$")
        len(
          if (fil) "flower_filament_length" else "flower_stamen_length",
          if (is.na(pair)) NA_character_ else paste(pair, "stamen pair")
        )
      }
    },
    filaments = len("flower_filament_length"),
    anthers = {
      em <- str_match_all(before, "\\b(upper|lower) pair\\b")[[1]][, 2]
      em <- if (
        length(em) && str_detect(before, "pair fertile|pair \\d.*pair")
      ) {
        paste("anthers of", last(em), "stamen pair")
      } else {
        NA_character_
      }
      dims(c("flower_anther_length", NA), em)
      len("flower_anther_length", em)
      cats("flower_anther_colour", str_remove(lx, " with .*$"))
      cats(c("flower_anther_attachment", "flower_anther_dehiscence"), lx)
    },
    ovary = {
      cats("flower_ovary_position", lx)
      len("flower_ovary_length")
      wid("flower_ovary_width", "(diameter|wide|across)")
      if (str_detect(lx, "2-carpell?ate")) {
        counts("flower_structural_carpels_count", "2")
      }
    },
    style = {
      len("flower_style_length")
      if (!has_size) {
        cats("flower_style_colour", lx)
      }
    },
    stigma = len("flower_stigma_length"),
    fruits = if (!str_detect(lx, "immature|when young")) {
      cats(
        "fruit_type",
        str_remove(core, "\\b(with|of|divided)\\b.*nutlets.*$")
      )
      m <- str_match(
        lx,
        "\\b(?:with|of|into) (four|4|\\d–\\d) (?:[a-z0-9-]+ )?nutlets"
      )[, 2]
      counts(
        "seeds_per_fruit",
        str_replace(m, "four", "4"),
        unit = "{count}/{count}",
        notes = nutlet_note
      )
      m <- str_match(lx, paste0("(", cnt, ")-seeded\\b"))[, 2]
      counts("seeds_per_fruit", m, unit = "{count}/{count}")
      cats("fruit_dehiscence")
      dims(c("fruit_length", "fruit_width"))
      len("fruit_length")
      wid(
        "fruit_width",
        "(diameter|wide|across)",
        notes = if (str_detect(lx, "wide")) {
          NA_character_
        } else {
          "Diameter scored as fruit_width."
        }
      )
      if (!has_size) {
        if (!dried && !str_detect(lx, "cotyledon")) {
          cats(c("fruit_fleshiness", "fruit_surface_texture"))
        }
        cats(c("fruit_surface_reflectivity"))
        if (!str_detect(core, paste0(hair_re, "|cluster"))) {
          cats("fruit_shape")
        }
        fruit_colour()
      }
    },
    nutlets = {
      m <- str_match(lx, "\\bnutlets? (\\d(?:–\\d)?|four)( or (\\d))?$")
      if (
        !is.na(m[1, 1]) && !str_detect(cl$piece_text, "rarely \\d|sometimes")
      ) {
        v <- str_replace(m[1, 2], "four", "4")
        counts(
          "seeds_per_fruit",
          if (is.na(m[1, 4])) v else paste0(v, "–", m[1, 4]),
          unit = "{count}/{count}",
          notes = nutlet_note
        )
      }
      dims(c("fruit_length", "fruit_width"), "nutlet")
      len("fruit_length", "nutlet")
      wid("fruit_width", "(diameter|wide|across)", "nutlet")
      if (!has_size) {
        cats(
          c(
            "fruit_shape",
            "fruit_surface_texture",
            "fruit_surface_reflectivity"
          ),
          em = "nutlet"
        )
        fruit_colour("nutlet")
      }
    },
    pyrenes = {
      m <- str_match(
        lx,
        paste0("(", cnt, "|four|two) (?:one|1)-seeded pyrenes?")
      )[, 2]
      m <- str_replace_all(m, c(four = "4", two = "2"))
      counts(
        "seeds_per_fruit",
        m,
        unit = "{count}/{count}",
        notes = "One-seeded pyrenes counted (Bramley_2011 question 3)."
      )
    },
    seeds = {
      m <- str_match(lx, paste0("^seeds? (", cnt, "|one)$"))[, 2]
      counts(
        "seeds_per_fruit",
        str_replace(m, "one", "1"),
        unit = "{count}/{count}"
      )
      dims(c("seed_length", "seed_width"))
      len("seed_length")
      if (!has_size) {
        cats(
          c("seed_shape", "seed_surface_texture", "seed_colour"),
          str_remove(core, "^testa ")
        )
      }
    }
  )
  bind_rows(acc$rows())
}

# Heights: every "to 3 m tall" of the habit clause. Climbers have a climbing
# height ("A large climbing shrub, c. 4 m tall"), and there "to 6 m long" is one
# too; plants that only sometimes climb, or are also trees, a plant height.
height_rows <- function(add, y0, x, before) {
  y0 <- str_remove(y0, "\\b(beginning to )?flower(ing)? at.*$")
  form <- paste0(before, str_to_lower(y0))
  climbs <- str_detect(form, "\\bclimb|\\bliana|\\bscandent") &&
    !str_detect(
      form,
      "\\b(tree|treelet)s?\\b|\\bsometimes (climb|scandent)|^shrubs or scandent"
    )
  g <- str_extract_all(
    y0,
    paste0(
      rng,
      "\\s?(m|cm)\\b(?! (",
      if (climbs) "" else "long|",
      "wide|across|diameter|dbh|high and spreading))"
    )
  )[[1]]
  if (str_detect(y0, "\\bspreading out\\b")) {
    return(NULL)
  }
  for (v in g) {
    add(mut(
      num_rows(
        if (climbs) "plant_height_climbing_plant" else "plant_height",
        v,
        cq_text = "-"
      ),
      trait_value_raw = x
    ))
  }
}

habit_rows <- function(add, lx, x) {
  if (str_detect(lx, hair_re)) {
    return(NULL)
  }
  lev <- c(
    erect = "erect",
    prostrate = "prostrate",
    decumbent = "decumbent",
    creeping = "creeping",
    sprawling = "sprawling",
    ascending = "decumbent",
    rhizomatous = "rhizomatous",
    stoloniferous = "stoloniferous"
  )
  if (
    str_detect(lx, "\\bnot\\b|sub-?erect|\\bpart\\b|\\bbase\\b|\\bbranches\\b")
  ) {
    return(NULL)
  }
  if (str_detect(lx, "\\b(prostrate|decumbent) and rooting\\b")) {
    add(row(
      "stem_growth_habit",
      str_extract(lx, "\\b(prostrate|decumbent) and rooting"),
      "creeping",
      raw = x,
      notes = "The stems lie on the ground and root."
    ))
    return(NULL)
  }
  alts <- str_split_1(
    lx,
    "(,| or) (?=less often|rarely|sometimes|occasionally|usually|often)"
  )
  d <- map_dfr(alts, \(a) {
    f <- lev[str_detect(a, paste0("(?<!sub-?)\\b", names(lev), "\\b"))]
    if (!length(f)) {
      return(NULL)
    }
    f <- f[order(str_locate(a, names(f))[, 1])]
    tibble(
      value = paste(names(f), collapse = " "),
      level = paste(unique(f), collapse = " "),
      cq = str_match(a, flora_qual_re)[, 2]
    )
  })
  if (nrow(d)) {
    add(row(
      "stem_growth_habit",
      d$value,
      d$level,
      cq = if (nrow(d) > 1) coalesce(d$cq, "usually") else d$cq,
      raw = x
    ))
  }
}

# Sizes with a doubtful unit or number (question 1)
doubtful <- read_csv(
  file.path(raw_dir, "doubtful_sizes.csv"),
  col_types = cols(.default = "c")
)
is_doubtful <- function(block, text) {
  any(doubtful$block == block & str_detect(text, fixed(doubtful$text)))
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
# same taxon and trait, except rows for plants elsewhere (no region).
manual_file <- file.path(raw_dir, "manual_rows.csv")
manual <- read_csv(manual_file, col_types = cols(.default = "c"), na = "") |>
  mutate(across(c(pdf_page, printed_page), as.integer))

# Clauses the parser reads wrongly and that get no value by hand either.
not_scored <- read_csv(
  file.path(raw_dir, "not_scored.csv"),
  col_types = cols(.default = "c")
)
by_hand <- bind_rows(
  select(not_scored, block, trait),
  filter(
    manual,
    source_section == "Description",
    !is.na(population_region) | taxon_rank %in% c("family", "genus")
  ) |>
    transmute(block = taxon_name, trait)
)

parse_description <- function(p) {
  text <- prep(p$text)
  leaf_em <- if (word(p$block, 1) %in% compound_genera) "leaflet" else NA
  cl <- split_clauses(text) |>
    flora_chunk_pages(text, p) |>
    join_lists()
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    score_chunk(as.list(cl[i, ]), p$block, p$rank)
  })
  cl <- add_hairs(cl, leaf_em)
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
    # "corolla 5-lobed ... lobes 5" is one count
    mapped <- mapped |>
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
        case_when(
          sent_organ == "leaves" & organ %in% c("base", "margin", "apex") ~
            paste("leaf", organ),
          organ == "part" ~ "flower part",
          TRUE ~ organ
        ),
        flora_character_of(text),
        detail %||%
          case_when(
            map_lgl(text, \(t) is_doubtful(block, t)) ~
              "size in doubt (Bramley_2022 question 1)",
            str_detect(text, "\\bdr(y|ying|ied)\\b") ~
              "state of the dried specimen",
            organ == "fruiting calyx" ~ "calyx in fruit; candidate trait",
            organ == "calyx" & str_detect(text, "\\d") ~
              "whole calyx; candidate trait",
            organ == "lateral veins" & str_detect(text, "\\d") ~
              "lateral vein count; candidate trait",
            organ == "ovary" & str_detect(text, "locul") ~
              "locules, not carpels (Bramley_2011 question 4)",
            str_detect(text, "\\b(inserted|attached)\\b") ~
              "stamen insertion; candidate trait",
            organ %in% c("part", "leaf glands") & str_detect(text, "gland") ~
              "glands; candidate trait",
            organ == "nectary" ~ "nectary; candidate trait",
            organ == "petiolules" ~ "petiolule; candidate trait",
            organ %in% c("pyrenes", "endocarp") ~ "stone; candidate trait",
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
stopifnot(!anyDuplicated(desc_paras$block), nrow(desc_paras) == 132)

# Family and genus rows of any section are copied down like those of the
# Description ("all species are perennial", Gomphostemma Ecology).
hand <- filter(
  manual,
  source_section == "Description" | taxon_rank %in% c("family", "genus")
)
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
  )

# Every mapped value of the later sections is read by hand (manual_rows.csv);
# the other sentences are kept as unmapped rows.
by_hand_later <- filter(
  manual,
  source_section != "Description",
  taxon_rank %notin% c("family", "genus")
)
later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature", "Unlabelled note")
  )
later_unmapped <- map_dfr(seq_len(nrow(later)), \(i) {
  # "J. Biodjati." and "Gard. Bull." do not end a sentence
  text <- str_replace_all(
    later$text[i],
    paste0(
      "\\b(Trop|Ecol|Malay|Nat|Curr|For|Sci|App|Econ|Prod|Pen|Bot|Sg|Fl|Gard|",
      "Bull|Pl|Tr|Hort|Phytochem|Syst|Evol|Chem|Soc|Inform|Misc|Conserv|",
      "Malays|pers|obs|J|Med|Aromat|Biotech|Bt|S|var|subsp|f)\\. "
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
}) |>
  filter(
    !map_lgl(text, \(x) any(str_detect(x, fixed(manual$trait_value_raw))))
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
# A species whose single infraspecific taxon carries the description is not
# scored apart from it. The two varieties of Sphenodesme pentandra have their
# own headings but no description (they differ in the calyx only, p. 175), and
# take the values of the species.
taxa <- paras |>
  filter(
    rank %in% infra,
    block %in% desc_paras$block | str_starts(block, "Sphenodesme pentandra")
  ) |>
  distinct(block, rank)
members <- taxa |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2),
    rank
  )
inherited <- flora_inherit_infraspecific(own, members) |> select(-rank)
down <- flora_copy_down(
  higher_rows = filter(own, rank %in% c("family", "genus")),
  own_rows = bind_rows(own, left_join(inherited, taxa, by = "block")),
  members = members
)
rejected <- attr(down, "rejected")
copied <- down |>
  # "simple or palmately compound": the genus does not say which species
  filter(
    !(str_starts(block, "Teijsmanniodendron") &
      trait == "leaf_lamina_division")
  )
message("Not copied down:")
print(rejected, n = 80)

# Not native: no Peninsular Malaysian population_region
no_region <- c(
  "Anisomeles indica" = "Naturalised, not native (p. 14).",
  "Clinopodium gracile" = "Naturalised, not native (p. 56).",
  "Coleus monostachyus subsp. monostachyus" = "Naturalised, not native (p. 63).",
  "Gmelina asiatica" = "Naturalised, not native (p. 82).",
  "Gmelina philippensis" = "Naturalised, not native (p. 85).",
  "Hyptis brevipes" = "Naturalised, not native (p. 99).",
  "Hyptis capitata" = "Naturalised, not native (p. 101).",
  "Leonurus japonicus" = "Naturalised, not native (p. 105).",
  "Leucas lavandulifolia" = "Printed as probably not native (p. 110).",
  "Mesosphaerum suaveolens" = "Naturalised, not native (p. 115).",
  "Ocimum tenuiflorum" = "Naturalised, not native (p. 120).",
  "Salvia misella" = "Naturalised, not native (p. 168).",
  "Vitex negundo" = "Introduced and cultivated (p. 203)."
)
stopifnot(names(no_region) %in% taxa$block)

# Only dried fruits are described or measured
dried_fruits <- c(
  "Callicarpa angustifolia",
  "Callicarpa arborea",
  "Callicarpa candicans",
  "Callicarpa furfuracea",
  "Callicarpa longifolia",
  "Callicarpa maingayi",
  "Callicarpa pentandra",
  "Gmelina philippensis",
  "Vitex bicolor",
  "Vitex glabrata",
  "Vitex millsii",
  "Vitex negundo",
  "Vitex quinata",
  "Vitex rotundifolia",
  "Vitex siamica",
  "Vitex trifolia"
)
stopifnot(dried_fruits %in% taxa$block)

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
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # an FPM species description describes the taxon in Peninsular Malaysia;
    # copied values and values of plants elsewhere have no region
    population_region = if_else(
      taxon_rank %in%
        infra &
        (is.na(rank_scored_from) | rank_scored_from == "species") &
        !is.na(trait) &
        !str_detect(coalesce(notes, ""), "^Stated for plants"),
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
    notes,
    source_id = NA_character_
  ) |>
  bind_rows(by_hand_later) |>
  mutate(
    notes = if_else(
      taxon_name %in%
        dried_fruits &
        (trait %in%
          c("fruit_length", "fruit_width") |
          (trait %in% "fruit_shape" & str_starts(taxon_name, "Vitex"))) &
        is.na(rank_scored_from),
      str_squish(paste(coalesce(notes, ""), "Of dried fruits (question 7).")),
      notes
    ),
    away = taxon_name %in% names(no_region) & !is.na(trait),
    population_region = if_else(away, NA_character_, population_region),
    notes = if_else(
      away,
      str_squish(paste(coalesce(notes, ""), no_region[taxon_name])),
      notes
    ),
    away = NULL
  ) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  flora_copy_genus_facts(members$block) |>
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
  ~taxon_name                , ~taxon_rank , ~flag                                                        ,
  "Clerodendrum chinense"    , "species"   , "Cultivated, in the key only (pp. 33, 35). No habit stated." ,
  "Clerodendrum japonicum"   , "species"   , "Cultivated, in the key only (pp. 33, 35). No habit stated." ,
  "Clerodendrum laevifolium" , "species"   , "Cultivated, named in the genus Uses (p. 34)."               ,
  "Clerodendrum thomsoniae"  , "species"   , "Cultivated, named in the family Uses (p. 5)."               ,
  "Congea tomentosa"         , "species"   , "Cultivated, named in the genus Uses (p. 68)."               ,
  "Congea velutina"          , "species"   , "Cultivated, named in the family Uses (p. 5)."               ,
  "Gmelina arborea"          , "species"   , "Planted, named in the genus Uses (p. 81)."                  ,
  "Ocimum africanum"         , "species"   , "Cultivated, in the key only (p. 119)."                      ,
  "Ocimum americanum"        , "species"   , "Cultivated, in the key only (p. 119)."                      ,
  "Ocimum basilicum"         , "species"   , "Cultivated, in the key only (p. 119)."                      ,
  "Ocimum gratissimum"       , "species"   , "Cultivated, in the key only (p. 119)."                      ,
  "Tectona grandis"          , "species"   , "Teak, planted, named in the family Uses (p. 5)."
)
not_treated <- paras |>
  filter(
    rank %in% infra,
    status %in%
      c("excluded species", "species incompletely known", "uncertain status")
  ) |>
  distinct(taxon_name = block, taxon_rank = rank, status) |>
  mutate(flag = "Not scored.") |>
  bind_rows(tribble(
    ~taxon_name                     , ~taxon_rank , ~status                      , ~flag                                                         ,
    "Teijsmanniodendron bogoriense" , "species"   , "not recorded in the region" , "In the key only; not recorded but likely to occur (p. 181)." ,
    "Anisomeles malabarica"         , "species"   , "excluded species"           , "Not scored (p. 14)."                                         ,
    "Gomphostemma parviflorum"      , "species"   , "excluded species"           , "Not scored (p. 97)."                                         ,
    "Leonotis nepetifolia"          , "species"   , "excluded species"           , "Not scored (p. 217)."                                        ,
    "Leucas aspera"                 , "species"   , "excluded species"           , "Not scored (p. 112)."
  ))
infra_of <- taxa |>
  filter(rank != "species") |>
  transmute(species = word(block, 1, 2)) |>
  count(species) |>
  filter(n == 1)
n_mapped <- out |>
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
flags <- bind_rows(
  taxa |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = if_else(block %in% names(no_region), "naturalised", "accepted"),
      flag = case_when(
        block %in% names(no_region) ~ unname(no_region[block]),
        str_starts(block, "Sphenodesme pentandra var") ~
          "Heading without a description; values of the species.",
        rank != "species" & word(block, 1, 2) %in% infra_of$species ~
          "The only infraspecific taxon in the region.",
        TRUE ~ ""
      )
    ),
  mutate(key_only, status = "key annotation"),
  not_treated
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L)) |>
  select(taxon_name, taxon_rank, status, n_mapped_rows, flag)
stopifnot(!anyDuplicated(flags$taxon_name))
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
