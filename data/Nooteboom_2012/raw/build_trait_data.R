# Magnoliaceae (Nooteboom 2012): raw/trait_data.csv and data.csv from the
# descriptions. Run from the repository root.
suppressPackageStartupMessages(library(tidyverse))
source("data/Nooteboom_2012/raw/segment_source.R")
skill <- ".github/skills/extract-traits-from-floras-my"
source(file.path(skill, "scripts/flora_assemble.R"))
source(file.path(skill, "scripts/flora_describe.R"))
source(file.path(skill, "scripts/flora_clauses.R"))
filter <- dplyr::filter
lag <- dplyr::lag

id <- "Nooteboom_2012"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(file.path(skill, "assets/flora_dictionary.csv"))
dict <- dict[names(dict) %in% names(traits)]
# words the shared dictionary does not have yet (#414)
dict$seed_colour <- c(
  dict$seed_colour,
  "\\bpink(ish)?\\b" = "pink",
  "\\borange\\b" = "yellow_orange"
)

# ---- what this family adds to the shared parser ------------------------------

# The flower stands on a short shoot, or on a peduncle whose last node is the
# "pedicle": neither is a peduncle or pedicel of other families (question 1).
organs <- bind_rows(
  tribble(
    ~organ        , ~group          , ~type   , ~regex                     ,
    "brachyblast" , "inflorescence" , "organ" , "([a-z-]+ )*brachyblasts?" ,
    "pedicle"     , "flower"        , "organ" , "pedicles?"
  ),
  flora_asset("flora_organs.csv")
)
# Tepals have their own size traits (Saunders_1995).
routes <- flora_asset("flora_routes.csv") |>
  mutate(
    entity = if_else(organ == "perianth lobe", NA, entity),
    trait = if_else(
      organ == "perianth lobe",
      str_replace(trait, "sepal", "tepal"),
      trait
    )
  )

# ---- clauses the parser reads wrongly or not at all --------------------------

hairy <- function(where) {
  k(
    "leaf_hairs_adult_leaves",
    "hairy",
    "hairy",
    note = paste0("Hairs stated on the ", where, ".")
  )
}
hand <- bind_rows(
  taxon(
    "Magnoliaceae",
    "family",
    # an alternative: "or pseudo-axillary on a short shoot"
    C("terminal on a peduncle", "flower | position"),
    C(
      "tepals free",
      k("flower_perianth_fusion_categorical", "free", "perianth_parts_unfused")
    ),
    C(
      "dehiscing extrosely",
      k("flower_anther_orientation", "extrosely", "extrorse")
    ),
    C(
      "fruiting carpels opening along the dorsal and/or ventral suture",
      k("fruit_dehiscence", "opening", "dehiscent")
    ),
    C(
      "Seeds 1 or more in each fruiting carpel",
      n("seeds_per_fruit", "1 or more", em = "fruit carpel")
    )
  ),
  taxon(
    "Magnolia",
    "genus",
    # "capsule-like" is not a capsule
    C(
      paste(
        "the apical part falling off and leaving the seeds unprotected or",
        "rarely the axis of the fruit remains very short and the (few) carpels",
        "are arranged in a pseudo-whorl or the fruit is capsule-like splitting",
        "loculicidally"
      ),
      "fruit | dehiscence"
    )
  ),
  taxon(
    "Magnolia bintuluensis",
    "species",
    C(
      "glaucous or not",
      k("leaf_glaucousness", "glaucous or not", "glaucous not_glaucous")
    )
  ),
  taxon(
    "Magnolia champaca",
    "species",
    C(
      "lamina pubescent especially on lower surface of midrib and veins",
      hairy("midrib and veins")
    )
  ),
  taxon(
    "Magnolia elegans",
    "species",
    # 4--7 cm long and 1.5--1.8 mm broad (question 3)
    C("1.5--1.8 mm broad", "perianth lobe | size | width, likely a unit slip"),
    C(
      "inner ones white",
      k("flower_colour", "white", "white_cream", em = "inner tepals")
    ),
    # only the ripe colour counts ("ripening dirty brown")
    C(
      "Fruits greyish brown with white flecks outside",
      "fruit | colour | before ripening"
    ),
    C("white inside", "fruit | colour | inside"),
    C(
      "with a pink or red",
      k("seed_colour", "pink or red", "pink red_brown", em = "sarcotesta")
    )
  ),
  taxon(
    "Magnolia koordersiana",
    "species",
    C(
      "dehiscing along the dorsal suture",
      k("fruit_dehiscence", "dehiscing", "dehiscent")
    )
  ),
  taxon(
    "Magnolia macklottii var. beccariana",
    "variety",
    C(
      paste(
        "terminal on the twig but seemingly axillary by overtopping through",
        "the nearest axillary bud"
      ),
      k("inflorescence_type", "terminal", "terminal")
    )
  ),
  taxon(
    "Magnolia montana",
    "species",
    C(
      paste(
        "free dehiscing along the dorsal suture (the falcate dorsal vein often",
        "finally becoming separate)"
      ),
      k("fruit_dehiscence", "dehiscing", "dehiscent")
    ),
    # fruit or carpel? (question 4)
    C("2.5--6.5 cm long", "fruit | size | of the fruit or of a carpel"),
    C("to 5 mm thick", "fruit | size | of the fruit or of a carpel")
  ),
  taxon(
    "Magnolia pahangensis",
    "species",
    C(
      paste(
        "hardly distinct from the reticulation meeting in an intramarginal",
        "vein"
      ),
      k(
        "leaf_intramarginal_vein",
        "intramarginal vein",
        "intramarginal_vein_present"
      )
    ),
    C(
      "Flowers sweet smelling",
      k("flower_scent_production", "sweet smelling", "scent_produced")
    ),
    C(
      "18--22 x 0.6--0.7 cm",
      v(
        "flower_tepal_width",
        "0.6--0.7 cm",
        em = "outer tepals",
        note = "Length '18--22' not scored: likely mm (question 3)."
      )
    ),
    C(
      "connate into a fleshy syncarp",
      k("fruit_fleshiness", "fleshy", "fleshy")
    )
  ),
  taxon(
    "Magnolia villosa",
    "species",
    C(
      "lamina tomentose beneath (indumentum persistent on midrib and veins)",
      hairy("lower surface, persistent on the midrib and veins")
    ),
    C(
      "9(--12) (when young villous outside or only at base)",
      n("flower_perianth_parts_count", "9(--12)")
    ),
    C("stamens probably c. 15 mm long", \(raw) {
      v("flower_stamen_length", "c. 15 mm")(raw) |>
        mutate(scoring_certainty = "probably")
    })
  )
)

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)
desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))
own <- flora_describe_paras(
  desc_paras,
  dict,
  hand = hand,
  routes = routes,
  organs = organs
)

# ---- higher ranks, varieties, files -------------------------------------------

flags <- tribble(
  ~taxon_name                                                                             , ~taxon_rank , ~status      , ~note                     , ~flag                     ,
  "Magnolia ×alba"                                                                        , "species"   , "cultivated" , "Cultivated, not native." ,
  "No description: a Note, and values of the genus and family."                           ,
  "Magnolia champaca var. champaca"                                                       , "variety"   , "cultivated" , "Cultivated, not native." ,
  "No description: values of the species, except those the key to varieties contradicts." ,
  "Magnolia champaca var. pubinervia"                                                     , "variety"   , NA           , NA                        ,
  "No description: values of the species, except those the key to varieties contradicts." ,
  "Magnolia macklottii var. beccariana"                                                   , "variety"   , NA           , NA                        ,
  "The only variety in the region; the species has no description."                       ,
  "Magnolia bintuluensis"                                                                 , "species"   , NA           , NA                        ,
  "One specimen from the region; flowers described from the type."                        ,
  "Magnolia scortechinii"                                                                 , "species"   , NA           , NA                        , "Only young fruits seen."
)
# The key to the varieties gives each its own size and leaf shape (p. 228), so
# those of the species do not hold for either (question 6).
not_copied <- expand_grid(
  block = paste0("Magnolia champaca var. ", c("champaca", "pubinervia")),
  trait = c("plant_height", "stem_diameter", "leaf_shape", "leaf_base_shape")
)
flora_write_dataset(id, own, paras, traits, flags, not_copied)
