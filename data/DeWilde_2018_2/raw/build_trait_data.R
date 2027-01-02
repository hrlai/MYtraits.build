# Passifloraceae (de Wilde & Duyfjes 2018): raw/trait_data.csv and data.csv from
# the descriptions. Run from the repository root.
suppressPackageStartupMessages(library(tidyverse))
source("data/DeWilde_2018_2/raw/segment_source.R")
skill <- ".github/skills/extract-traits-from-floras-my"
source(file.path(skill, "scripts/flora_assemble.R"))
source(file.path(skill, "scripts/flora_describe.R"))
source(file.path(skill, "scripts/flora_clauses.R"))
filter <- dplyr::filter
lag <- dplyr::lag

id <- "DeWilde_2018_2"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(file.path(skill, "assets/flora_dictionary.csv"))
dict <- dict[names(dict) %in% names(traits)]
# words the shared dictionary does not have yet (#414)
dict$flower_sepal_fusion <- c("\\bfree\\b" = "free", dict$flower_sepal_fusion)
dict$flower_filament_fusion_categorical <- c(
  "\\bfree\\b" = "free",
  "\\bconnate\\b" = "connate"
)
dict$fruit_colour <- c(dict$fruit_colour, "\\bscarlet\\b" = "red")
dict$leaf_surface_colour <- c(
  dict$leaf_surface_colour,
  "\\bgreenish\\b" = "green"
)
dict$seed_surface_texture <- c(
  dict$seed_surface_texture,
  "\\bgrooved\\b" = "grooved"
)

# ---- clauses the parser reads wrongly or not at all --------------------------

hand <- bind_rows(
  taxon(
    "Passifloraceae",
    "family",
    # the tendrils are not those of the trees
    C(
      paste(
        "Climbing herbs or lianas with tendrils axillary to all leaves or",
        "small trees without tendrils"
      ),
      k(
        "plant_growth_form",
        "climbing herbs or lianas or small trees",
        "climber_herbaceous climber_woody tree"
      )
    ),
    C(
      "simple (or compound)",
      k("leaf_compoundness", "simple or compound", "simple compound")
    ),
    C(
      "perianth segments free or partly connate (Adenia p.p.)",
      k(
        "flower_perianth_fusion_categorical",
        "free or partly connate",
        "perianth_parts_unfused perianth_parts_partially_fused"
      )
    ),
    # the testa is named in the clause before
    C(
      "mostly reticulate or pitted",
      k(
        "seed_surface_texture",
        "reticulate or pitted",
        "netted pitted",
        q = "mostly"
      )
    )
  ),
  taxon(
    "Adenia",
    "genus",
    C("free or partly adnate to the calyx tube", "petal | fusion"),
    C(
      "free or connected with the hypanthium by septa opposite the petals",
      "stamen | fusion"
    )
  ),
  taxon(
    "Adenia penangiana",
    "species",
    C(
      "sepals and petals free or nearly so",
      k("flower_perianth_fusion_categorical", "free", "perianth_parts_unfused")
    )
  ),
  taxon(
    "Paropsia vareciformis",
    "species",
    C(
      "styles and stigmas whitish",
      k("flower_style_colour", "whitish", "white")
    ),
    C(
      "leathery",
      k("fruit_constitution", "leathery", "coriaceous", em = "pericarp")
    )
  ),
  taxon(
    "Passiflora",
    "genus",
    C(
      "sepals and petals mostly free",
      k(
        "flower_perianth_fusion_categorical",
        "free",
        "perianth_parts_unfused",
        q = "mostly"
      )
    )
  ),
  taxon(
    "Passiflora edulis",
    "species",
    C(
      "3-lobed to three quarters",
      k("leaf_lobation", "3-lobed", "lobed", q = "usually")
    ),
    C(
      "rarely without lobes",
      k("leaf_lobation", "without lobes", "unlobed", q = "rarely")
    ),
    # scored from "pedicel 30--60 mm long"
    C(
      "the straight peduncle (pedicel) 3--6 cm long",
      "peduncle | size | the same stalk as the pedicel"
    )
  ),
  taxon(
    "Passiflora perakensis",
    "species",
    # hairs of several organs in one clause (open question of the skill)
    C(
      "stem and leaves (especially beneath) rather stiff hairy",
      "habit | indumentum"
    )
  ),
  taxon(
    "Passiflora suberosa",
    "species",
    C(
      "corky when older",
      k("bark_texture", "corky", "corky", note = "Stated of the older stem.")
    ),
    C(
      "unlobed or usually 3-lobed to four fifths the lamina",
      k("leaf_lobation", "unlobed", "unlobed"),
      k("leaf_lobation", "3-lobed", "lobed", q = "usually")
    )
  )
)
own <- flora_describe_paras(
  filter(paras, section == "Description"),
  dict,
  hand = hand
)

# ---- higher ranks, varieties, files -------------------------------------------

alien <- "Introduced and naturalised, not native."
key_only <- "Cultivated, in the key only (p. 287). No habit stated."
flags <- tribble(
  ~taxon_name                 , ~taxon_rank , ~status          , ~note                                        , ~flag                                                             ,
  "Passiflora edulis"         , "species"   , "cultivated"     , "Cultivated, sometimes escaped, not native." , "Cultivated; an occasional garden escape (p. 288)."               ,
  "Passiflora foetida"        , "species"   , "naturalised"    , alien                                        , "An alien from America, naturalised (p. 290)."                    ,
  "Passiflora suberosa"       , "species"   , "naturalised"    , alien                                        , "An alien from America, naturalised (p. 292)."                    ,
  "Passiflora quadrangularis" , "species"   , "key annotation" , NA                                           , key_only                                                          ,
  "Passiflora laurifolia"     , "species"   , "key annotation" , NA                                           , key_only                                                          ,
  "Passiflora coccinea"       , "species"   , "key annotation" , NA                                           , "Cultivated, named in the family Uses (p. 273). No habit stated."
)
# These taxa give a seed shape that has no level ("obovoid", "flattened"), or a
# seed diameter of their own in place of the length.
not_copied <- tribble(
  ~block                              , ~trait        ,
  "Passiflora perakensis"             , "seed_shape"  ,
  "Adenia penangiana var. penangiana" , "seed_shape"  ,
  "Adenia penangiana var. penangiana" , "seed_length" ,
  "Adenia penangiana var. parvifolia" , "seed_length"
)
flora_write_dataset(id, own, paras, traits, flags, not_copied)
