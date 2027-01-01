# Sugau_1996: Tetrameristaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 379-382.
#
# Input:   the clauses typed below from the text layer of Tetrameristaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Sugau_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Sugau_1996"
page_offset <- 372L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
coriaceous <- k("leaf_constitution", "coriaceous", "coriaceous")
spiral <- k("leaf_arrangement", "spirally", "spiral")
glands <- function(raw) C(raw, "leaf | glands")
umbels <- "inflorescence | arrangement | umbel-like clusters of flowers"

family <- taxon(
  "Tetrameristaceae",
  "family",
  P(379),
  C("Trees", k("plant_growth_form")),
  C(
    "Leaves spirally arranged, simple, entire, coriaceous",
    spiral,
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_margin", "entire", "entire"),
    coriaceous
  ),
  glands("punctate with black glands below"),
  C(
    "stipules none",
    k("leaf_stipule_presence", "stipules_none", "stipule_absent")
  ),
  C(
    "Inflorescence axillary, a panicle with umbel-like clusters of flowers, pedunculate, with conspicuous bracts",
    k("inflorescence_type", "axillary panicle", "axillary panicle"),
    umbels,
    "bracts | description"
  ),
  C(
    "Flowers small, bisexual, 2-bracteolate",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    "bracteoles | count"
  ),
  C(
    "sepals 4 or 5, free, imbricate, persistent",
    k("flower_sepal_fusion", "free", "free"),
    "sepals | count",
    "sepals | persistence"
  ),
  C(
    "petals 4 or 5, free, imbricate",
    n("flower_perianth_merism", "4--5"),
    petal_fusion("free", "free"),
    "petals | arrangement"
  ),
  C(
    "stamens 4 or 5, free, alternate with petals",
    n("flower_fertile_stamens_count", "4--5"),
    "stamens | arrangement"
  ),
  C(
    "filaments flattened and slightly fused at the base",
    k(
      "flower_filament_fusion_categorical",
      "fused",
      "connate",
      note = "Fused only at the base; the same sentence calls the stamens free."
    ),
    "filaments | shape"
  ),
  C(
    "anthers basifixed, oblong-sagittate, locules 2, separate, glandular at the base",
    k("flower_anther_attachment", "basifixed", "basifixed"),
    "anthers | shape",
    "anthers | description"
  ),
  C(
    "opening longitudinally",
    k("flower_anther_dehiscence", "longitudinally", "longitudinal_slit")
  ),
  C(
    "ovary superior, locules 4 or 5",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "4--5")
  ),
  C(
    "style one, stigma apically lobed or toothed",
    "style | count",
    "stigma | shape"
  ),
  C(
    "ovules one in each locule, basal, anatropous",
    n("flower_ovules_per_functional_carpel_count", "1"),
    k("flower_gynoecium_placentation", "basal", "basal"),
    "ovules | description"
  ),
  C(
    "Fruit a globose to ellipsoid berry",
    k("fruit_shape", "globose ellipsoid", "globoid ellipsoid"),
    k("fruit_type", "berry", "berry")
  ),
  C(
    "exocarp leathery, mesocarp fleshy",
    k("fruit_constitution", "leathery", "coriaceous", em = "exocarp"),
    k("fruit_constitution", "fleshy", "fleshy", em = "mesocarp")
  ),
  C(
    "Seeds 4 or 5, oblong",
    n("seeds_per_fruit", "4--5"),
    "seed | shape | oblong has no level"
  ),
  C(
    "endosperm copious; embryo straight",
    "seed | description | endosperm and embryo"
  )
)
genus <- taxon(
  "Tetramerista",
  "genus",
  P(380),
  C("Trees", k("plant_growth_form")),
  C("Leaves large, spirally arranged, coriaceous", spiral, coriaceous),
  C(
    "Inflorescence an axillary panicle with umbel-like clusters of flowers, peduncle long",
    k("inflorescence_type", "axillary panicle", "axillary panicle"),
    umbels,
    "peduncle | size"
  ),
  C(
    "Flower 4-merous, small, radially symmetrical",
    n("flower_perianth_merism", "4"),
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    )
  ),
  C(
    "sepals 4, imbricate, persistent, the 2 outer ones larger",
    "sepals | count",
    "sepals | persistence",
    "sepals | description"
  ),
  C("petals 4, persistent", "petals | count", "petals | persistence"),
  C(
    "ovary 4-angled, 4-locular, septa thin",
    n("flower_structural_carpels_count", "4"),
    "ovary | shape"
  ),
  C(
    "style one, stigma with 4 triangular lobes",
    "style | count",
    "stigma | shape"
  ),
  C(
    "Fruit at the base with persistent petals, sepals and bracteoles",
    "fruit | description | persistent perianth"
  ),
  C(
    "Seeds 4, oblong",
    n("seeds_per_fruit", "4"),
    "seed | shape | oblong has no level"
  )
)
glabra <- taxon(
  "Tetramerista glabra",
  "species",
  region = region,
  P(380),
  C(
    "Tree to 35 m tall, 110 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 35 m"),
    v("stem_diameter", "to 110 cm")
  ),
  C(
    "fluted near the base; buttresses small and steep",
    k("stem_base_form", "fluted buttresses", "fluted buttressed")
  ),
  C(
    "pneumatophores and stilt roots sometimes present",
    k("root_system_type", "stilt_roots", "stilt_roots", q = "sometimes"),
    "roots | presence | pneumatophores"
  ),
  C(
    "Bark fissured to flaky, rough, corky, dark brown",
    k(
      "bark_texture",
      "fissured flaky rough corky",
      "furrowed flaky rough corky"
    ),
    k("bark_colour", "dark brown", "brown_dark")
  ),
  C(
    "inner bark thick, soft, fibrous, red to pinkish",
    "inner bark | colour"
  ),
  C("Wood pale yellow, darkening on exposure", "wood | colour"),
  C(
    "Leaves mostly clustered at the distal portions of twigs, coriaceous",
    k("leaf_arrangement", "clustered", "clustered", q = "mostly"),
    coriaceous
  ),
  C(
    "glabrous and sometimes shiny on the upper surface",
    k(
      "leaf_hairs_adult_leaves",
      "glabrous",
      "glabrous",
      em = "upper surface"
    ),
    k(
      "leaf_surface_reflectivity",
      "shiny",
      "shiny",
      em = "upper surface",
      q = "sometimes"
    )
  ),
  glands("punctate with black glands below"),
  C(
    "oblanceolate, 8--22 x 4--8 cm",
    k("leaf_shape", "oblanceolate", "oblanceolate"),
    lw("leaf", "8--22 x 4--8 cm")
  ),
  C(
    "base attenuate, running down to the leaf-stalk base and forming narrow wings",
    k("leaf_base_shape", "attenuate", "attenuate"),
    "leaf base | description"
  ),
  C(
    "margin with small dark pit-glands, slightly recurved when dry",
    "leaf margin | glands",
    "leaf margin | description | when dry"
  ),
  C(
    "apex acute or rounded to notched",
    k("leaf_apex_shape", "acute rounded", "acute rounded"),
    "leaf apex | shape | notched has no level"
  ),
  C(
    "midrib prominent and drying purple-brown on the lower side, flattened and drying medium brown on the upper side",
    "midrib | surface | relief and dried colour"
  ),
  C(
    "lateral veins 11--15 pairs, flattened on upper side, slightly prominent on the lower side, reticulations faint or invisible",
    "lateral veins | description"
  ),
  C(
    "petioles 2--3.5 cm long, winged",
    v("petiole_length", "2--3.5 cm"),
    k("petiole_shape", "winged", "decurrent")
  ),
  C(
    "Inflorescence a little- to much-branched panicle",
    k("inflorescence_type", "panicle", "panicle"),
    "inflorescence | branching"
  ),
  C(
    "peduncle 3.5--10.5 cm long, 3--4 mm thick, rather stiffly erect, glabrous",
    v("inflorescence_peduncle_length", "3.5--10.5 cm"),
    "peduncle | size | thickness",
    "peduncle | description"
  ),
  C("Flowers 2--2.5 cm across", v("flower_diameter", "2--2.5 cm")),
  C(
    "with 2 persistent bracteoles at the base of the pedicel",
    "bracteoles | count"
  ),
  C("pedicels 1--1.8 cm long", v("pedicel_length", "1--1.8 cm")),
  C(
    "sepals oblong, 6--10 x 2--4 mm, glabrous",
    lw("flower_sepal", "6--10 x 2--4 mm"),
    "sepals | shape",
    "sepals | indumentum"
  ),
  C(
    "petals oblong to lanceolate, 5--6 x 2--2.5 mm, glabrous",
    petal_shape("oblong lanceolate"),
    lw("flower_petal", "5--6 x 2--2.5 mm"),
    "petals | indumentum"
  ),
  C("stamens 5--6.5 mm long", v("flower_stamen_length", "5--6.5 mm")),
  C("filaments 4--5 mm long", v("flower_filament_length", "4--5 mm")),
  C(
    "anthers 1--1.5 mm long, glandular at the base",
    v("flower_anther_length", "1--1.5 mm"),
    "anthers | glands"
  ),
  C(
    "ovary broad-ellipsoid to cylindric, 3--4 x 1.5--2 mm",
    lw("flower_ovary", "3--4 x 1.5--2 mm"),
    "ovary | shape"
  ),
  C("style 2--2.5 mm long", v("flower_style_length", "2--2.5 mm")),
  C("Fruits 1.5--3 cm across", v("fruit_width", "1.5--3 cm")),
  C("fruit wall 2--3 mm thick", v("fruit_wall_thickness", "2--3 mm")),
  C(
    "Seeds long-ovoid, 10--15 x 5--8 mm, brown",
    k("seed_shape", "long-ovoid", "ovoid_elongated"),
    lw("seed", "10--15 x 5--8 mm"),
    k("seed_colour", "brown", "red_brown")
  ),
  C(
    "germination epigeal",
    k("seedling_germination_location", "epigeal", "epigeal")
  )
)
# Taken from Browne (1955), so no region (scoring rules, "Sections other than
# the Description").
coppice <- taxon(
  "Tetramerista glabra",
  "species",
  P(382),
  S("Ecology"),
  C(
    "Young trees coppice freely (Browne l.c.)",
    k(
      "resprouting_capacity_non_fire_disturbance",
      "coppice_freely",
      "resprouts_after_non-fire_stem_loss",
      note = "Young trees."
    ),
    src = "Browne_1955"
  )
)

own <- bind_rows(family, genus, glabra, coppice)
flags <- distinct(own, block, rank) |>
  mutate(status = "accepted", flag = NA_character_)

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
  filter(with_pages, rank %in% c("family", "genus")),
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
