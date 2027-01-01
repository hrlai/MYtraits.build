# Saw_2007: Hernandiaceae, Tree Flora of Sabah and Sarawak vol. 6,
# pp. 11-15.
#
# Input:   the clauses typed below from the text layer of Hernandiaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2008 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Saw_2007/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Saw_2007"
page_offset <- 4L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
upper <- "upper surface"
lower <- "lower surface"
male <- "male flower"
female <- "female flower"
glands <- "filaments | glands"
stigma_shape <- "stigma | shape"
cupule <- "cupule | description"
partial <- "inflorescence | description | ultimate partial inflorescences"
annotation <- "section | text | key annotation; only the habit is scored"
main_veins <- "Number of palmate main veins at the leaf base."
level <- function(trait, x, q = NULL, em = NA, note = NA) {
  k(trait, x, x, q = q, em = em, note = note)
}

family <- taxon(
  "Hernandiaceae",
  "family",
  P(11),
  C(
    "Trees, shrubs, or woody climbers",
    k(
      "plant_growth_form",
      "trees shrubs woody_climbers",
      "tree shrub climber_woody"
    )
  ),
  C(
    "Leaves alternate or spirally arranged, petiolate, without stipules",
    level("leaf_phyllotaxis", "alternate"),
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_petiole_presence", "petiolate", "petiole_present"),
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "simple (lobed or unlobed) and palmately or pedately veined, or palmately compound with 3(--5) pinnately veined leaflets",
    level("leaf_compoundness", "simple compound"),
    level("leaf_lobation", "lobed unlobed"),
    level("leaf_lamina_division", "palmately_compound"),
    n("leaflet_count", "3(--5)"),
    "leaf | venation"
  ),
  C("margin entire", level("leaf_margin", "entire")),
  C(
    "Inflorescences axillary or terminal, much-branched, compound cymes or corymbose thyrses, with or without bracts",
    k(
      "inflorescence_type",
      "axillary terminal cymes thyrses",
      "axillary terminal cyme panicle"
    ),
    "inflorescence | branching",
    "bract | presence"
  ),
  C(
    "Flowers bisexual or unisexual (plants polygamous or monoecious, rarely dioecious)",
    level("flower_structural_sex_type", "bisexual unisexual"),
    level("sex_type", "polygamous monoecious", q = "usually"),
    level("sex_type", "dioecious", q = "rarely")
  ),
  C(
    "perianth sepaloid with 3--8 imbricate or valvate segments (tepals) in 1 or 2 whorls",
    n(
      "flower_perianth_parts_count",
      "3--8",
      note = "Tepals counted as perianth parts."
    ),
    n("flower_perianth_whorls_count", "1--2"),
    "tepals | arrangement"
  ),
  C(
    "stamens 3--7 in a single whorl opposite the tepals, or if the tepals in two whorls, inserted opposite the outer tepals",
    n("flower_fertile_stamens_count", "3--7"),
    n("flower_androecium_structural_whorls_count", "1"),
    "stamens | arrangement"
  ),
  C(
    "filaments with two basal glands, or with one dorsal gland, or without glands",
    glands
  ),
  C(
    "anthers 2-locular, dehiscing through 2 lateral or apical valves",
    "anther | division | 2 chambers",
    "anther | description | opening by lateral or apical valves (question 2)"
  ),
  C(
    "interstaminal staminodes present or absent",
    "staminodes | presence"
  ),
  C(
    "ovary inferior, 1-locular, with 1 pendulous ovule",
    level("flower_ovary_position", "inferior"),
    n(
      "flower_structural_carpels_count",
      "1",
      note = "Ovary locules scored as carpels (one locule per carpel)."
    ),
    n("flower_ovules_per_functional_carpel_count", "1"),
    "ovule | description | pendulous"
  ),
  C(
    "style simple, in male flowers absent or reduced, stigma discoid and oblique or capitate",
    "style | description",
    stigma_shape
  ),
  C(
    "Fruits indehiscent, drupe-like and enclosed by inflated, fleshy, expanded cupule (Hernandia) or dry and nut-like with 2--4 lateral wings (Illigera)",
    level("fruit_dehiscence", "indehiscent"),
    k("fruit_type", "drupe-like nut-like", "drupe nut"),
    cupule,
    "fruit | description | wings (Illigera)"
  ),
  C(
    "Seed 1, without endosperm; embryo straight; cotyledons large, fused and ruminate (Hernandia) or free and more or less planoconvex or slightly unequal (Illigera)",
    n("seeds_per_fruit", "1"),
    "seed | description | embryo and endosperm"
  )
)

illigera <- taxon(
  "Illigera",
  "genus",
  P(12),
  S("Key to genera (annotation)"),
  C(
    "About 20 species mainly in the Sino-Himalayan region; in the Flora region, two species, I. celebica Miq. and I. megaptera Merr., were recorded for Sabah only.",
    annotation
  ),
  C(
    "Woody climbers, climbing with the aid of twining petioles",
    k("plant_growth_form", "woody_climbers", "climber_woody"),
    level(
      "plant_climbing_mechanism",
      "twining",
      em = "petiole",
      note = "Climbs by its petioles, which twine."
    )
  ),
  C(
    "Leaves palmately 3(--5)-foliolate, leaflets pinnately veined. Inflorescences terminal and axillary, many- or few-flowered. Flowers bisexual, 5-merous, tepals in two rows, valvate in bud, caducous; ovary ovoid, 4-angled, in fruit the angles develop into 2 or 4 wings, style filiform; stamens 5. Fruit a samara; the nut with 2 longer and 2 shorter lateral wings (or wings sometimes absent). In forests or forest edges, at altitudes to 1660 m.",
    annotation
  )
)

hernandia <- taxon(
  "Hernandia",
  "genus",
  P(12),
  C(
    "Monoecious trees or shrubs",
    k("sex_type", "monoecious", "monoecious"),
    k("plant_growth_form", "trees shrubs", "tree shrub")
  ),
  C(
    "Leaves spirally arranged, simple, peltate or not, palmately 3--9-veined, veins arching towards apex",
    k("leaf_arrangement", "spirally", "spiral"),
    level("leaf_compoundness", "simple"),
    n("leaf_primary_vein_count", "3--9", note = main_veins),
    "leaf | shape | peltate or not",
    "leaf | venation"
  ),
  C(
    "Inflorescence usually at and towards the tips of branchlets; all parts finely pubescent, rarely glabrous; peduncles distinct",
    "inflorescence | arrangement",
    "inflorescence | indumentum",
    "peduncle | presence"
  ),
  C(
    "ultimate (distal) partial inflorescences (cymules) comprising 2 lateral pedicelled male flowers and 1 central subsessile female (rarely bisexual) flower, subtended by an involucre of 4 bracts",
    partial,
    "involucral bracts | count"
  ),
  C(
    "Flowers: bracteoles of male flowers more or less equal, those of female flowers united into a cupule partly or wholly surrounding the ovary, accrescent at maturity",
    "bracteoles | description",
    cupule
  ),
  C(
    "outer tepals quincuncial or imbricate, inner ones valvate",
    "tepals | arrangement"
  ),
  C(
    "Male flowers 3--5(--6)-merous; pistillode absent or style rudimentary",
    n("flower_perianth_merism", "3--5(--6)", em = male),
    "pistillode | presence"
  ),
  C(
    "stamens 3--5(--6), filaments free or partly connate",
    n("flower_fertile_stamens_count", "3--5(--6)", em = male),
    filament_fusion("free connate", "free connate", em = male)
  ),
  C("each with 2, free or connate basal glands", glands),
  C(
    "Female flowers 4--6-merous; staminodes absent",
    n("flower_perianth_merism", "4--6", em = female),
    "staminodes | presence"
  ),
  C(
    "ovary somewhat compressed laterally, style sigmoid or straight, at base often thickened and surrounded by 4--5(--10--12) free or connate glands, stigma dilated or irregularly lobed",
    "ovary | shape",
    "style | shape",
    "female flower | glands",
    stigma_shape
  ),
  C(
    "Fruits drupe-like, ovoid to ellipsoid, often inconspicuously longitudinally ribbed",
    level("fruit_shape", "ovoid ellipsoid"),
    k("fruit_type", "drupe-like", "drupe"),
    level("fruit_surface_texture", "ribbed", q = "often")
  ),
  C(
    "with or without an umbo (wart) at apex, at maturity enclosed by the inflated, fleshy cupule",
    "fruit apex | shape | umbo",
    cupule
  ),
  C(
    "Seeds with a hard, sometimes spongy testa; cotyledons fused, ruminate",
    "seeds | texture | testa",
    "seed | description | cotyledons"
  )
)

nymphaeifolia <- taxon(
  "Hernandia nymphaeifolia",
  "species",
  region = region,
  P(13),
  C(
    "Tree, 20--35 m tall, 50--100 cm diameter; bole short, low branching",
    level("plant_growth_form", "tree"),
    v("plant_height", "20--35 m"),
    v("stem_diameter", "50--100 cm"),
    "trunk | shape",
    "plant | branching"
  ),
  C(
    "Bark grey-brown, smooth to rough, lenticellate",
    k("bark_colour", "grey-brown", "grey brown"),
    level("bark_texture", "smooth rough"),
    "bark | surface | lenticels"
  ),
  C(
    "inner bark thick, fibrous, soft, yellow to dirty brown",
    "inner bark | texture",
    "inner bark | colour"
  ),
  C("Sapwood white to yellow to pale orange", "sapwood | colour"),
  C(
    "Twigs 0.5--1 cm diameter apically, smooth, with a broad pith",
    "twigs | size",
    "twigs | surface",
    "twigs | description | pith"
  ),
  C(
    "Leaves palmately 5--9-veined",
    n("leaf_primary_vein_count", "5--9", note = main_veins)
  ),
  C("petioles 10--20 cm long", v("petiole_length", "10--20 cm")),
  C(
    "blades chartaceous to thinly coriaceous",
    level("leaf_constitution", "chartaceous coriaceous")
  ),
  C(
    "shiny above, dull below",
    level("leaf_surface_reflectivity", "shiny", em = upper),
    level("leaf_surface_reflectivity", "dull", em = lower)
  ),
  C(
    "glabrous on both surfaces",
    level("leaf_hairs_adult_leaves", "glabrous", em = "both surfaces")
  ),
  C(
    "peltate (rarely non-peltate or barely peltate), attached to the petiole at (0--)0.5--3 cm from margin",
    level("leaf_shape", "peltate", q = "usually"),
    "leaf | description | distance of the petiole from the margin"
  ),
  C(
    "broadly ovate, 10--33 x 6--29 cm",
    k("leaf_shape", "broadly_ovate", "widely_ovate"),
    lw("leaf", "10--33 x 6--29 cm")
  ),
  C(
    "base rounded to slightly cordate, apex acute to slightly acuminate",
    level("leaf_base_shape", "rounded cordate"),
    level("leaf_apex_shape", "acute acuminate")
  ),
  C(
    "midrib and veins flat to slightly raised above, raised below; midrib with 2--4 pairs of lateral veins",
    "midrib | surface",
    "lateral veins | description"
  ),
  C(
    "Inflorescences 3--5 crowded towards apex of twig, 10--30 cm long",
    v("inflorescence_length", "10--30 cm"),
    "inflorescence | arrangement"
  ),
  C(
    "main axes 6--20 cm long",
    v("inflorescence_length", "6--20 cm", em = "inflorescence axis")
  ),
  C(
    "involucral bracts elliptic to obovate 2--6 x 1--3.5 mm",
    lw("flower_bract", "2--6 x 1--3.5 mm", em = "involucral bract"),
    "involucral bracts | shape"
  ),
  C(
    "Flowers greenish or white, fragrant",
    k("flower_colour", "greenish white", "green white_cream"),
    k("flower_scent_production", "fragrant", "scent_produced")
  ),
  C(
    "Male flowers 3-merous",
    n("flower_perianth_merism", "3", em = male)
  ),
  C("pedicels 4--4.5 mm long", v("pedicel_length", "4--4.5 mm", em = male)),
  C("tepals c. 5 mm long", v("flower_tepal_length", "c. 5 mm", em = male)),
  C(
    "filaments c. 3 mm long",
    v("flower_filament_length", "c. 3 mm", em = male)
  ),
  C(
    "each basally with two subspathulate glands c. 1 mm long, the glands free or pair-wise fused between stamens",
    glands
  ),
  C(
    "anthers yellow",
    level("flower_anther_colour", "yellow", em = male)
  ),
  C(
    "Female flowers 4-merous, more or less sessile, 8--10 mm long",
    n("flower_perianth_merism", "4", em = female),
    v("flower_length", "8--10 mm", em = female),
    "pedicel | presence"
  ),
  C(
    "tepals 5--6 mm long",
    v("flower_tepal_length", "5--6 mm", em = female)
  ),
  C("glands 4 (sometimes more), ellipsoid", "female flower | glands"),
  C("ovary enveloped up to halfway by the cupule", "ovary | description"),
  C(
    "style 3--4 mm long, papillose, stigma pink",
    v("flower_style_length", "3--4 mm", em = female),
    "style | surface",
    "stigma | colour"
  ),
  C(
    "cupule at anthesis c. 2 x 3 mm, margin entire of slightly undulate",
    "cupule | size",
    cupule
  ),
  C(
    "Cupule (in fruit) loosely enclosing the drupe, inflated, bell-shaped, fleshy, waxy, white or reddish, margin of the orifice entire and slightly revolute",
    k("fruit_type", "drupe", "drupe"),
    "cupule | colour",
    cupule
  ),
  C(
    "Fruits as long as cupules or somewhat exserted, ellipsoid, 2.5--3 x 1.5--2.3 cm",
    level("fruit_shape", "ellipsoid"),
    lw("fruit", "2.5--3 x 1.5--2.3 cm"),
    "fruit | description"
  ),
  C(
    "faintly longitudinally 8-ribbed, short-stalked or sessile",
    k("fruit_surface_texture", "8-ribbed", "ribbed"),
    "fruit | description | stalk"
  ),
  C(
    "apex with an umbo, 8--10 mm wide, 2--3 mm high",
    "fruit apex | size | umbo"
  )
)

own <- bind_rows(family, illigera, hernandia, nymphaeifolia)
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block == "Illigera", "key annotation", "accepted"),
    flag = if_else(
      block == "Illigera",
      paste(
        "Annotated only in the key to genera (p. 12), no detailed treatment;",
        "only the habit is scored, at genus rank. Species named there:",
        "I. celebica and I. megaptera."
      ),
      NA_character_
    )
  )

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] %in% c("family", "genus"),
      NA_character_,
      region
    ),
    trait = NA_character_,
    trait_value_raw = text,
    value_type = "mode",
    source_section,
    printed_page,
    notes = flora_unmapped_note(
      "section",
      "text",
      str_to_lower(source_section)
    )
  )
stopifnot(all(sections$block %in% flags$block))

members <- own |>
  distinct(block, rank) |>
  filter(rank %notin% c("family", "genus")) |>
  mutate(
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2)
  )
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  filter(
    with_pages,
    rank %in% c("family", "genus"),
    source_section == "Description"
  ),
  filter(with_pages, rank %notin% c("family", "genus")),
  members
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)

out <- bind_rows(own, sections, copied) |>
  transmute(
    taxon_name = block,
    taxon_rank = flags$rank[match(block, flags$block)],
    entity_type = "species",
    rank_scored_from,
    commonness_qualifier = cq,
    population_region,
    form = NA_character_,
    entity_measured,
    trait,
    trait_value_raw,
    trait_value,
    trait_value_clean,
    value_type,
    unit,
    source_section,
    pdf_page = printed_page - page_offset,
    printed_page,
    notes,
    source_id
  ) |>
  flora_copy_genus_facts(members$block) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  mutate(taxon_name = factor(taxon_name, levels = flags$block)) |>
  arrange(taxon_name, printed_page) |>
  mutate(taxon_name = as.character(taxon_name)) |>
  flora_finalise(traits)
stopifnot(all(na.omit(out$trait) %in% names(traits)))
write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

flags |>
  left_join(
    out |>
      filter(!is.na(trait)) |>
      count(taxon_name, name = "n_mapped_rows"),
    by = join_by(block == taxon_name)
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status,
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag
  ) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
