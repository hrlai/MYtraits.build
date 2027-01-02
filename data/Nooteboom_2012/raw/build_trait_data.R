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

# ---- later sections ----------------------------------------------------------

later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature"),
    rank %in% c("family", "genus", "species", "variety")
  ) |>
  mutate(trait_value_raw = map(text, flora_split_sentences)) |>
  select(block, rank, section, pdf_page, printed_page, trait_value_raw) |>
  unnest(trait_value_raw) |>
  mutate(
    trait_value_raw = str_squish(trait_value_raw),
    trait = NA_character_,
    notes = flora_unmapped_note("section", "text", str_to_lower(section))
  ) |>
  filter(trait_value_raw != "") |>
  rename(source_section = section)

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c", pdf_page = "i", printed_page = "i")
)

# ---- higher ranks, varieties, assembly ---------------------------------------

cultivated <- c("Magnolia ×alba", "Magnolia champaca var. champaca")
taxa <- paras |>
  filter(
    rank %in% c("species", "variety"),
    # only its variety is described and grows in the region
    block != "Magnolia macklottii"
  ) |>
  distinct(block, rank) |>
  mutate(species = word(block, 1, 2), genus = word(block, 1))
members <- transmute(taxa, block, genus, group = NA_character_, species, rank)

copied <- flora_copy_down(
  higher_rows = manual |>
    filter(taxon_rank == "genus") |>
    select(
      block = taxon_name,
      rank = taxon_rank,
      cq = commonness_qualifier,
      everything(),
      -rank_scored_from
    ) |>
    bind_rows(own),
  own_rows = own,
  members = members
)
# The key to the varieties gives each its own size and leaf shape (p. 228), so
# those of the species do not hold for either (question 6).
inherited <- flora_inherit_infraspecific(own, members) |>
  select(-rank) |>
  filter(
    !(str_starts(block, "Magnolia champaca var") &
      trait %in%
        c("plant_height", "stem_diameter", "leaf_shape", "leaf_base_shape"))
  )

# what a variety takes from its species comes before the genus and family
copied <- anti_join(copied, inherited, by = c("block", "trait"))

out <- bind_rows(own, copied, inherited, later) |>
  select(-rank) |>
  left_join(distinct(paras, block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    scoring_certainty,
    # an FPM description is that of the taxon in Peninsular Malaysia; family
    # and genus statements and cultivated taxa carry no region
    population_region = if_else(
      taxon_rank %in%
        c("species", "variety") &
        taxon_name %notin% cultivated &
        !is.na(trait) &
        coalesce(rank_scored_from, "species") == "species",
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
      taxon_name %in% cultivated & !is.na(trait),
      str_trim(paste(coalesce(notes, ""), "Cultivated, not native.")),
      notes
    ),
    source_id = NA_character_
  ) |>
  bind_rows(manual) |>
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
    status = if_else(block %in% cultivated, "cultivated", "accepted"),
    n_mapped_rows,
    flag = case_when(
      block == "Magnolia ×alba" ~
        "No description: a Note, and values of the genus and family.",
      species == "Magnolia champaca" & rank == "variety" ~
        "No description: values of the species, except those the key to varieties contradicts.",
      block == "Magnolia macklottii var. beccariana" ~
        "The only variety in the region; the species has no description.",
      block == "Magnolia bintuluensis" ~
        "One specimen from the region; flowers described from the type.",
      block == "Magnolia scortechinii" ~ "Only young fruits seen.",
      TRUE ~ ""
    )
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
flora_make_data(id)
