# Pungga_1996_3: Ixonanthaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 175-180.
#
# Input:   the clauses typed below from the text layer of Ixonanthaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Pungga_1996_3/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Pungga_1996_3"
page_offset <- 168L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
veins <- "lateral and intercostal veins | description"
mid_bark <- "inner bark | colour"
wood <- "wood | colour"
in_fruit <- "size in fruit"
wing <- k("dispersal_appendage", "wing", "wings")

family <- taxon(
  "Ixonanthaceae",
  "family",
  P(175),
  C(
    "Trees or shrubs",
    k("plant_growth_form", "trees shrubs", "tree shrub")
  ),
  C("Indumentum of simple hairs", "plant | indumentum | simple hairs"),
  C(
    "Stipules lateral, minute, scale-like, caducous",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipule | description"
  ),
  C(
    "Leaves simple, pinnately veined, alternate or spirally arranged",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_phyllotaxis", "alternate", "alternate"),
    k("leaf_arrangement", "spirally", "spiral"),
    "leaf | venation"
  ),
  C(
    "Inflorescences axillary, dichasially corymbose cymes, lax or fascicled racemes, or panicles of racemes",
    k(
      "inflorescence_type",
      "axillary cymes racemes panicles",
      "axillary cyme raceme panicle"
    )
  ),
  C("bracts small, caducous", "bract | size", "bract | persistence"),
  C(
    "pedicles articulate at the base or to the middle",
    "pedicel | description | articulation"
  ),
  C(
    "Flower perigynous, bisexual, 5-merous, radially symmetrical",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    k(
      "flower_perianth_symmetry",
      "radially_symmetrical",
      "actinomorphic_general"
    ),
    "flower | description | perigynous"
  ),
  C(
    "sepals 5, shortly connate at base, lobes imbricate in bud",
    k("flower_sepal_fusion", "connate", "connate"),
    "sepals | arrangement | in bud"
  ),
  C(
    "petals 5, free, imbricate or contorted in bud, persistent in fruit",
    n("flower_perianth_merism", "5"),
    petal_fusion("free", "free"),
    "petals | arrangement | in bud",
    "petals | persistence"
  ),
  C(
    "stamens 10 or (15--)25, filaments inserted outside and against the disc, irregularly coiled in bud, anthers basifixed or dorsifixed, 2-locular",
    n(
      "flower_fertile_stamens_count",
      "10--25",
      note = "Printed as 10 or (15--)25: 10, 25 or more rarely 15 to 25."
    ),
    k(
      "flower_anther_attachment",
      "basifixed dorsifixed",
      "basifixed dorsifixed"
    ),
    "filaments | description"
  ),
  C(
    "ovary 2--5-locular, ovules 2 or 1 in each locule",
    n("flower_structural_carpels_count", "2--5"),
    n("flower_ovules_per_functional_carpel_count", "1--2")
  ),
  C("style 1, simple", "style | count"),
  C(
    "Fruit a septicidal coriaceous capsule, 5-locular, valves often spuriously septate, either with or mostly without a central axis, occasionally apically bifid",
    k("fruit_type", "capsule", "capsule"),
    k("fruit_dehiscence", "septicidal", "dehiscent"),
    k("fruit_constitution", "coriaceous", "coriaceous"),
    "fruit | description | valves and axis"
  ),
  C(
    "Seeds 1 or 2 per locule, with a wing or with a suprahilar arillode",
    k("dispersal_appendage", "wing arillode", "wings aril"),
    "seed | count | per locule"
  ),
  C("endosperm fleshy or spongy", "seed | description | endosperm")
)

ixonanthes <- taxon(
  "Ixonanthes",
  "genus",
  P(176),
  C(
    "Trees or treelets growing monopodially in flushes, often with steep and sharp buttresses",
    k("plant_growth_form", "trees treelets", "tree"),
    k("stem_branching_form", "monopodially", "monopodial"),
    k("stem_base_form", "buttresses", "buttressed", q = "often"),
    "shoot | description | growth in flushes"
  ),
  C("branches ascending", "crown | branching | ascending branches"),
  C(
    "Bark grey-brown, smooth or finely fissured and lenticellate",
    k("bark_colour", "grey-brown", "grey brown"),
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    "bark | surface | lenticellate"
  ),
  C(
    "inner bark dark reddish brown, fibrous",
    mid_bark,
    "inner bark | texture"
  ),
  C("Sapwood cream to pale yellow", wood),
  C("heartwood dark purplish brown", wood),
  C(
    "Leaves spirally arranged, thin- to thick-coriaceous",
    k("leaf_arrangement", "spirally", "spiral"),
    k("leaf_constitution", "coriaceous", "coriaceous")
  ),
  C(
    "base cuneate, margin entire or remotely serrate, apex obtuse or often emarginate, drying dark-brown",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_margin", "entire serrate", "entire toothed_serrate"),
    k("leaf_apex_shape", "obtuse", "obtuse"),
    "leaf apex | shape | emarginate has no level",
    "leaf | colour | dry leaves"
  ),
  C(
    "midrib sunken on the upper surface, raised on the lower surface",
    "midrib | surface | relief"
  ),
  C("lateral veins faint or distinctly raised on both surfaces", veins),
  C("intercostal veins finely and irregularly reticulate", veins),
  C(
    "petioles swollen at the base, grooved on the adaxial side, drying blackish",
    "petiole | shape",
    "petiole | surface | grooved"
  ),
  C(
    "Flowers in long-stalked, dichasially corymbose cymes",
    k("inflorescence_type", "cymes", "cyme")
  ),
  C(
    "young buds often sticky or resinous",
    "flower bud | surface | sticky"
  ),
  C(
    "stamens 10 or (15--)20 in one whorl, subpersistent in fruit",
    n(
      "flower_fertile_stamens_count",
      "10--20",
      note = "Printed as 10 or (15--)20: 10, 20 or more rarely 15 to 20; both Bornean species have 10."
    ),
    "stamens | arrangement",
    "stamens | persistence"
  ),
  C(
    "disc annular or cup-shaped, intrastaminal",
    "disc | shape"
  ),
  C(
    "ovary 5-locular",
    n("flower_structural_carpels_count", "5")
  ),
  C(
    "ovules 2 in each locule, placentation axile",
    n("flower_ovules_per_functional_carpel_count", "2"),
    k("flower_gynoecium_placentation", "axile", "axile")
  ),
  C("stigmas discoid", "stigma | shape"),
  C(
    "Fruits ellipsoid, apiculate, thinly woody, smooth",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    k("fruit_constitution", "woody", "woody"),
    k("fruit_surface_texture", "smooth", "smooth"),
    "fruit apex | shape | apiculate"
  ),
  C("Seeds with a firm testa", "seed | texture | testa"),
  C(
    "endosperm spongy, oily; embryo straight",
    "seed | description | endosperm and embryo"
  )
)

petiolaris <- taxon(
  "Ixonanthes petiolaris",
  "species",
  region = region,
  P(177),
  C(
    "Tree to 45 m tall, 50 cm diameter",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "to 45 m"),
    v(
      "stem_diameter",
      "to 50 cm",
      note = "Printed after 'to 45 m tall'; read as a maximum."
    )
  ),
  C("bole deeply fluted", k("stem_base_form", "fluted", "fluted")),
  C(
    "Bark smooth, with numerous lenticels, pale brown to yellowish brown or black, flaky and minutely ridged",
    k("bark_texture", "smooth flaky", "smooth flaky"),
    k(
      "bark_colour",
      "pale_brown yellowish_brown black",
      "brown_light yellow brown black"
    ),
    "bark | surface | lenticels and ridges"
  ),
  C(
    "Leaves thin-coriaceous, elliptic to obovate, 6--15 x 3--7.5 cm",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_shape", "elliptic obovate", "elliptical obovate"),
    lw("leaf", "6--15 x 3--7.5 cm")
  ),
  C(
    "base acute, apex slightly obtuse",
    k("leaf_base_shape", "acute", "acute"),
    k("leaf_apex_shape", "obtuse", "obtuse")
  ),
  C(
    "lateral and intercostal veins rather faint on lower leaf surface",
    veins
  ),
  C("petioles 14--20 mm long", v("petiole_length", "14--20 mm")),
  C("Inflorescences dense", "inflorescence | description | dense"),
  C(
    "peduncles 3.5--7 cm long",
    v("inflorescence_peduncle_length", "3.5--7 cm")
  ),
  C("pedicels c. 5 mm long", v("pedicel_length", "c. 5 mm")),
  C(
    "Flowers at anthesis 1.5--3 x 1--2.5 mm",
    v("flower_length", "1.5--3 mm"),
    v("flower_diameter", "1--2.5 mm")
  ),
  C(
    "sepals elliptic to orbicular, 1--1.5 x 1--1.5 mm (in fruit fleshy and enlarging to 1.5--2 mm), thickened at base, margins with a c. 1.5-mm-wide transparent band, apex rounded",
    lw("flower_sepal", "1--1.5 x 1--1.5 mm"),
    "sepals | shape",
    paste("sepals | size |", in_fruit),
    "sepals | description | margin"
  ),
  C(
    "petals elliptic-orbicular, 2--2.5 x 1--1.5 mm (in fruit chartaceous and enlarging to 2.5--3 x 1.5--2 mm), thickened at base, margins with a narrow transparent band, apex rounded",
    petal_shape("elliptic-orbicular", "elliptical orbicular"),
    lw("flower_petal", "2--2.5 x 1--1.5 mm"),
    paste("petals | size |", in_fruit),
    "petals | description | margin"
  ),
  C(
    "stamens 10, filaments to 15 mm long",
    n("flower_fertile_stamens_count", "10"),
    v("flower_filament_length", "to 15 mm")
  ),
  C(
    "ovary depressed globose, style 1.5--2.5 mm long",
    v("flower_style_length", "1.5--2.5 mm"),
    "ovary | shape"
  ),
  C(
    "Fruits ellipsoid, 1.3(--2) x 0.8(--1.2) cm",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    lw("fruit", "1.3(--2) x 0.8(--1.2) cm")
  ),
  C("valves apically bifid", "fruit | description | valves"),
  C(
    "Seeds 10--13 x 3--4 mm, with basal wing",
    lw("seed", "10--13 x 3--4 mm"),
    wing
  )
)

reticulata <- taxon(
  "Ixonanthes reticulata",
  "species",
  region = region,
  P(177),
  C(
    "Tree to 35 m tall, 30 cm diameter",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "to 35 m"),
    v(
      "stem_diameter",
      "to 30 cm",
      note = "Printed after 'to 35 m tall'; read as a maximum."
    )
  ),
  C(
    "bole straight and fluted",
    k("stem_base_form", "fluted", "fluted"),
    "trunk | shape | straight"
  ),
  C(
    "buttresses narrow, small",
    k("stem_base_form", "buttresses", "buttressed"),
    "buttress | size"
  ),
  C(
    "Bark smooth, slightly fissured, scaly or cracked, pink, yellowish brown, fawn or grey to blackish",
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    k(
      "bark_colour",
      "pink yellowish_brown grey blackish",
      "pink yellow brown grey black"
    ),
    "bark | texture | scaly and cracked have no level",
    "bark | colour | fawn has no level"
  ),
  C("Wood white, hard", wood, "wood | description | hard"),
  C(
    "Leaves thick-coriaceous, elliptic to obovate, 5.5--14 x 3--10 cm",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_shape", "elliptic obovate", "elliptical obovate"),
    lw("leaf", "5.5--14 x 3--10 cm")
  ),
  C(
    "base cuneate, apex obtuse or emarginate",
    k("leaf_base_shape", "cuneate", "cuneate"),
    k("leaf_apex_shape", "obtuse", "obtuse"),
    "leaf apex | shape | emarginate has no level"
  ),
  C(
    "lateral and intercostal veins raised and prominent on both surfaces, intercostal veins distinctly reticulate",
    veins
  ),
  C("petioles 10--20 mm long", v("petiole_length", "10--20 mm")),
  C("Inflorescences lax", "inflorescence | description | lax"),
  C(
    "peduncles 2.5--14 cm long",
    v("inflorescence_peduncle_length", "2.5--14 cm")
  ),
  C("pedicels 0.5--1.5 cm long", v("pedicel_length", "0.5--1.5 cm")),
  C(
    "sepals elliptic to linear-elliptic, 4--8 x 3--4 mm",
    lw("flower_sepal", "4--8 x 3--4 mm"),
    "sepals | shape"
  ),
  C(
    "petals elliptic-orbicular, 4--10 x 3--6 mm",
    petal_shape("elliptic-orbicular", "elliptical orbicular"),
    lw("flower_petal", "4--10 x 3--6 mm")
  ),
  C(
    "stamens 10, filaments to 20 mm long",
    n("flower_fertile_stamens_count", "10"),
    v("flower_filament_length", "to 20 mm")
  ),
  C(
    "ovary globose, style 20--25 mm long",
    v(
      "flower_style_length",
      "20--25 mm",
      note = "The key to species (p. 176) has 15--20 mm."
    ),
    "ovary | shape"
  ),
  C(
    "Fruits ellipsoid, 2--4.5 cm long, valves not apically bifid, septa after fruit-dehiscence persistently connate with the adjacent one",
    k("fruit_shape", "ellipsoid", "ellipsoid"),
    v("fruit_length", "2--4.5 cm"),
    "fruit | description | valves"
  ),
  C(
    "Seeds 18--20 x 4--9 mm, with basal wing",
    lw("seed", "18--20 x 4--9 mm"),
    wing
  )
)

own <- bind_rows(family, ixonanthes, petiolaris, reticulata)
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
