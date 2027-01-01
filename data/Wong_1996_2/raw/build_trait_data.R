# Wong_1996_2: Winteraceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 403-407.
#
# Input:   the clauses typed below from the text layer of Winteraceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Wong_1996_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Wong_1996_2"
page_offset <- 396L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
berry_like <- k(
  "fruit_type",
  "berry-like follicles",
  "berry follicle",
  note = "'Berry-like' scored as berry."
)
spiral_shoot <- "inflorescence | arrangement"

family <- taxon(
  "Winteraceae",
  "family",
  P(403),
  C(
    "Shrubs and trees, rarely epiphytes",
    k("plant_growth_form", "shrubs trees", "shrub tree"),
    k("plant_growth_substrate", "epiphytes", "epiphyte", q = "rarely")
  ),
  C("Wood without true xylem vessels", "wood | description | no vessels"),
  C(
    "Leaves simple, entire, spirally arranged",
    k("leaf_compoundness", "simple", "simple"),
    k("leaf_margin", "entire", "entire"),
    k("leaf_arrangement", "spirally", "spiral")
  ),
  C(
    "typically with pale translucent dots on the lower side, often with aromatic tissue",
    "leaf | glands",
    "leaf | description | aromatic"
  ),
  C(
    "stipules none",
    k("leaf_stipule_presence", "stipules_none", "stipule_absent")
  ),
  C(
    "Inflorescence axillary or terminal, of a solitary flower or several flowers spirally and closely arranged on a very short flowering shoot, or a condensed shoot with 1--2 orders of very short branches bearing the flowers",
    k(
      "inflorescence_type",
      "axillary terminal solitary",
      "axillary terminal solitary"
    ),
    spiral_shoot
  ),
  C(
    "developing in the axil of a scale-like bract or leaf",
    spiral_shoot
  ),
  C(
    "Flowers bisexual, unisexual (and then plants dioecious), or unisexual and bisexual together (plants polygamo-dioecious)",
    k(
      "flower_structural_sex_type",
      "bisexual unisexual",
      "bisexual unisexual"
    ),
    k(
      "sex_type",
      "dioecious polygamo-dioecious",
      "dioecious polygamodioecious"
    )
  ),
  C(
    "sepals 2--6, valvate to spirally inserted, overlapping and slightly twisted, or basally fused and cup-like or nearly completely fused and hood-like and rupturing into 2 or more parts",
    "sepals | count",
    "sepals | description | free, or fused to a cup or hood"
  ),
  C(
    "petals none, or 2--many, in whorls of (2--)3 or in spirals, free",
    k("flower_perianth_phyllotaxis", "whorls spirals", "whorled spiral"),
    n(
      "flower_perianth_merism",
      "(2--)3",
      note = "Petals of one whorl, where the petals stand in whorls."
    ),
    petal_fusion("free", "free"),
    "petals | count"
  ),
  C(
    "stamens 5--numerous (more than 100) in 1--several whorls",
    n("flower_fertile_stamens_count", "5 or more"),
    "stamens | arrangement"
  ),
  C(
    "filaments club-shaped and slightly flattened or tapering",
    "filaments | shape"
  ),
  C(
    "anthers opening by slits",
    "anthers | description | the kind of slit is not stated"
  ),
  C(
    "ovary superior, of 1--many carpels in 1 whorl",
    k("flower_ovary_position", "superior", "superior"),
    n("flower_structural_carpels_count", "1 or more"),
    k("flower_gynoecium_phyllotaxis", "1_whorl", "one_whorl")
  ),
  C(
    "carpels free or fused or sometimes initially connate and later separating",
    "carpels | fusion"
  ),
  C(
    "each a conduplicate (lengthwise folded) structure with 2 stigmatic crests forming a ventral pair of ridges or a completely closed structure with a terminal style and stigma",
    "carpels | description"
  ),
  C(
    "ovules 1 or several to many (and then in 2 rows (\u201claminar placentation\u201d) within the carpel), anatropous",
    n("flower_ovules_per_functional_carpel_count", "1 or more"),
    k(
      "flower_gynoecium_placentation",
      "laminar",
      "laminar",
      note = "Where a carpel has several to many ovules."
    ),
    "ovules | description | anatropous"
  ),
  C(
    "Fruit berry-like or a cluster of follicles developed from free carpels, or a multilocular capsule or syncarp developed from fused carpels",
    k(
      "fruit_type",
      "berry-like follicles capsule syncarp",
      "berry follicle capsule syncarp",
      note = "'Berry-like' scored as berry."
    )
  ),
  C(
    "Seeds with copious endosperm; embryo minute",
    "seed | description | endosperm and embryo"
  )
)
genus <- taxon(
  "Drimys",
  "genus",
  P(404),
  C(
    "Shrubs, trees or rarely epiphytes",
    k("plant_growth_form", "shrubs trees", "shrub tree"),
    k("plant_growth_substrate", "epiphytes", "epiphyte", q = "rarely")
  ),
  C("Leaves glabrous", k("leaf_hairs_adult_leaves", "glabrous", "glabrous")),
  C("Inflorescence axillary", k("inflorescence_type", "axillary", "axillary")),
  C(
    "with (in section Drimys) or without distinct peduncles",
    "peduncle | presence"
  ),
  C("with 1--many flowers", n("flowers_per_inflorescence", "1 or more")),
  # Section Drimys is South American: "always bisexual" is not scored.
  C(
    "Flowers usually unisexual, very rarely bisexual and then together with unisexual flowers on the same plant",
    k(
      "flower_structural_sex_type",
      "unisexual",
      "unisexual",
      q = "usually"
    ),
    k(
      "flower_structural_sex_type",
      "bisexual",
      "bisexual",
      q = "very rarely"
    )
  ),
  C(
    "or (in section Drimys) always bisexual",
    "flower | sex | section of South America"
  ),
  C(
    "calyx a hood-like structure enclosing the flower bud, rupturing and falling as the flower opens",
    "calyx | shape",
    "calyx | persistence"
  ),
  C(
    "petals none or 2--25, free",
    petal_fusion("free", "free"),
    "petals | count"
  ),
  C(
    "stamens 7--numerous (more than 100)",
    n("flower_fertile_stamens_count", "7 or more")
  ),
  C("filaments thick and tapering", "filaments | shape"),
  C(
    "ovary of 1--24 carpels",
    n("flower_structural_carpels_count", "1--24")
  ),
  C(
    "carpels free, globular to ovoid, slightly laterally flattened, sessile or short-stalked",
    "carpels | fusion",
    "carpels | shape"
  ),
  C(
    "each a conduplicate structure with 2 stigmatic crests forming a ventral pair of ridges along the carpel length",
    "carpels | description"
  ),
  C(
    "ovules several to many, in 2 rows within the carpel",
    k(
      "flower_gynoecium_placentation",
      "in_2_rows",
      "laminar",
      note = "Ovules in 2 rows are called laminar placentation in the family description (p. 403)."
    ),
    "ovules | count"
  ),
  C(
    "Fruit berry-like or a cluster of follicles developed from free carpels",
    berry_like
  ),
  C("Seeds straight to strongly curved", "seed | shape")
)
piperita <- taxon(
  "Drimys piperita",
  "species",
  region = region,
  P(406),
  C(
    "Shrub less than 1 m high or tree to 12 m high and 25 cm diameter",
    k("plant_growth_form", "shrub tree", "shrub tree"),
    v("plant_height", "to 12 m"),
    v("stem_diameter", "to 25 cm"),
    "plant | size | height as a shrub"
  ),
  C(
    "usually a small tree 2--4 m high",
    k("plant_growth_form", "tree", "tree", q = "usually"),
    v("plant_height", "2--4 m", q = "usually")
  ),
  C(
    "rarely an epiphyte",
    k("plant_growth_substrate", "epiphyte", "epiphyte", q = "rarely")
  ),
  C(
    "Bark smooth, dark brown",
    k("bark_texture", "smooth", "smooth"),
    k("bark_colour", "dark brown", "brown_dark")
  ),
  C(
    "inner bark pale brown, thin, aromatic when bruised",
    "inner bark | colour",
    "inner bark | description"
  ),
  C("Sapwood pale yellow to white", "sapwood | colour"),
  C("Leaves reddish when young", "leaf | colour | young leaves"),
  C(
    "chartaceous to coriaceous",
    k(
      "leaf_constitution",
      "chartaceous coriaceous",
      "chartaceous coriaceous"
    )
  ),
  C(
    "glabrous on both sides",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous")
  ),
  C(
    "occasionally very slightly to conspicuously glaucous, with scattered dark glands on the lower side",
    k("leaf_glaucousness", "glaucous", "glaucous", q = "occasionally"),
    "leaf | glands"
  ),
  C("aromatic when crushed", "leaf | description | aromatic"),
  C(
    "lanceolate to elliptic or obovate, 2--15 x 1--4.5 cm",
    k("leaf_shape"),
    lw("leaf", "2--15 x 1--4.5 cm")
  ),
  C(
    "base usually cuneate and slightly decurrent on the petiole to obtuse",
    k(
      "leaf_base_shape",
      "cuneate obtuse",
      "cuneate obtuse",
      q = "usually"
    ),
    "leaf base | shape | decurrent has no level"
  ),
  C("apex acute to acuminate", k("leaf_apex_shape")),
  C(
    "midrib slightly grooved to flat or slightly prominent on the upper side, prominent on the lower side, often reddish in fresh specimens",
    "midrib | surface | relief",
    "midrib | colour"
  ),
  C(
    "lateral veins (6--)10--14 pairs, immersed in the blade in fresh material, flat to slightly prominent on both sides in dried specimens, branching conspicuously towards the margin, sometimes reddish in fresh material",
    "lateral veins | description"
  ),
  C(
    "intercostal veins loosely to densely reticulate, immersed in the blade in fresh material, slightly prominent on both sides in dried specimens",
    "intercostal veins | description"
  ),
  C(
    "petiole (3--)7--25 mm long, shallowly grooved on the upper side",
    v("petiole_length", "(3--)7--25 mm"),
    "petiole | surface | grooved"
  ),
  C(
    "Inflorescence of 1--3(--5) flowers on a very short inconspicuous axis and resembling a fascicle of flowers",
    n("flowers_per_inflorescence", "1--3(--5)"),
    spiral_shoot
  ),
  C(
    "in the axils of reduced leaves (\u201cscale-leaves\u201d) at the proximal part of a new episode of shoot extension or a new axillary shoot, very rarely in the axils of normal leaves",
    k("inflorescence_type", "in_the_axils", "axillary"),
    spiral_shoot
  ),
  C(
    "scale-leaves triangular to ovate, papery, 3--12 x 1--6 mm, caducous",
    "scale leaves | description | at the base of the inflorescence"
  ),
  C(
    "Flowers unisexual, very rarely bisexual and then occurring with other unisexual flowers",
    k(
      "flower_structural_sex_type",
      "unisexual",
      "unisexual",
      q = "usually"
    ),
    k(
      "flower_structural_sex_type",
      "bisexual",
      "bisexual",
      q = "very rarely"
    )
  ),
  C(
    "pedicels (5--)10--40(--60) mm long",
    v("pedicel_length", "(5--)10--40(--60) mm")
  ),
  C(
    "calyx hood-like, 2--12 mm long, rupturing into 2 (sometimes more) parts as the flower opens, pale green with reddish apex, caducous",
    "calyx | shape",
    "calyx | size | whole calyx",
    "calyx | colour",
    "calyx | persistence"
  ),
  C(
    "petals (2--)5--12(--15), narrowly blunt-elliptic to oblanceolate, 4--18 x 1.5--6 mm, white, spreading to strongly folded back in the open flower",
    "petals | count | not known to stand in one whorl",
    petal_shape("elliptic oblanceolate", "elliptical oblanceolate"),
    lw("flower_petal", "4--18 x 1.5--6 mm"),
    k("flower_colour", "white", "white_cream"),
    "petals | description | position"
  ),
  C(
    "stamens in male flower (7--)25--60 or more in several series",
    n(
      "flower_fertile_stamens_count",
      "(7--)25--60",
      em = male,
      note = "'Or more' is printed after 60."
    ),
    "stamens | arrangement"
  ),
  C(
    "filaments slightly flattened, tapering, 1--5 mm long, white and pink-tinged",
    v("flower_filament_length", "1--5 mm", em = male),
    "filaments | shape",
    "filaments | colour"
  ),
  C(
    "anthers 0.5--1 mm long, yellow",
    v("flower_anther_length", "0.5--1 mm", em = male),
    k("flower_anther_colour", "yellow", "yellow", em = male)
  ),
  C(
    "(in female flowers: stamens none)",
    "stamens | presence | in female flowers"
  ),
  C(
    "carpels in female flowers (2--)3--12(--15), obovoid, 2--2.5 mm long, short-stalked, pale green",
    n("flower_structural_carpels_count", "(2--)3--12(--15)", em = female),
    v("flower_carpel_length", "2--2.5 mm", em = female),
    k(
      "flower_ovary_colour",
      "green",
      "green",
      em = female,
      note = "Colour of the free carpels."
    ),
    "carpels | shape"
  ),
  C(
    "stigmatic crest pale brown and extending nearly the entire carpel length",
    "stigma | description"
  ),
  C(
    "(in male flowers: carpels none or 1--3 and sterile, 1.5--2 mm long)",
    "carpels | description | sterile carpels of male flowers"
  ),
  C(
    "ovules (2--)12--30(--46) in fertile carpels, none or degenerate in sterile carpels",
    n(
      "flower_ovules_per_functional_carpel_count",
      "(2--)12--30(--46)",
      em = female
    )
  ),
  C(
    "Fruit of (1--)3--12(--15) follicles",
    k("fruit_type", "follicles", "follicle"),
    "fruit | count | follicles of one flower"
  ),
  C(
    "follicles globular to blunt-ellipsoid to obovoid, 5--15 x 3--8 mm, each marked by a dark brown longitudinal thickening (the remains of the stigmatic crest), short-stalked",
    k(
      "fruit_shape",
      "globular ellipsoid obovoid",
      "globoid ellipsoid obovoid",
      em = "follicle"
    ),
    lw("fruit", "5--15 x 3--8 mm", em = "follicle"),
    "follicles | surface",
    "follicles | description | stalk"
  ),
  C(
    "pale green ripening reddish and then purple-black",
    k(
      "fruit_colour",
      "purple-black",
      "purple black",
      em = "follicle",
      note = "Colour when ripe; green, then reddish before."
    )
  ),
  C("Seeds many per follicle", "seed | count | many"),
  C(
    "narrowly blunt-ellipsoid, slightly curved, 2--4 x 1--3 mm, dark brown to black",
    k("seed_shape", "ellipsoid", "ellipsoid"),
    lw("seed", "2--4 x 1--3 mm"),
    k("seed_colour", "dark_brown black", "red_brown black")
  )
)

own <- bind_rows(family, genus, piperita)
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
# "A solitary flower or several flowers" is an alternative in the family;
# Drimys piperita has 1--3(--5) flowers in an inflorescence.
copied <- filter(copied, trait_value %notin% "solitary")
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
