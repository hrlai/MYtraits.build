# Noorsiha_1995: Aceraceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 1-4.
#
# Input:   the clauses typed below from the text layer of Aceraceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Noorsiha_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Noorsiha_1995"
page_offset <- -6L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
twigs <- "twigs"
at_base <- "leaf | venation"
buds <- "leaf bud | description"
months <- function(trait, x) {
  \(raw) flora_row(trait, x, flora_calendar(x), raw = raw)
}

family <- taxon(
  "Aceraceae",
  "family",
  P(1),
  C("Trees or shrubs", k("plant_growth_form")),
  C("Buds with protective scales", buds),
  C(
    "Leaves opposite-decussate, simple, palmately or pinnately veined, without stipules",
    k("leaf_phyllotaxis"),
    k("leaf_arrangement"),
    k("leaf_compoundness"),
    k("leaf_stipule_presence", "without_stipules", "stipule_absent"),
    at_base
  ),
  C(
    "Flowers in fascicles, panicles, racemes or corymbs, regular, often unisexual",
    k("inflorescence_type"),
    k("flower_perianth_symmetry"),
    k("flower_structural_sex_type", "unisexual", "unisexual", q = "often"),
    "inflorescence | arrangement | fascicle has no level"
  ),
  C(
    "sepals and petals 4--5, rarely without petals",
    n("flower_perianth_merism", "4--5"),
    "petals | presence"
  ),
  C(
    "disc annular or lobed, or reduced to teeth, rarely absent, intra- or extra-staminal",
    "disc | description"
  ),
  C(
    "stamens (or staminodes) (4--)8(--10), hypogynous or perigynous",
    "stamens | count | fertile stamens and staminodes together",
    "stamens | arrangement"
  ),
  C("filaments free", filament_fusion("free", "free")),
  C(
    "ovary often present in rudimentary form in male flower",
    "ovary | presence | male flower"
  ),
  C(
    "in female flowers 2-locular, superior, compressed",
    n("flower_structural_carpels_count", "2"),
    k("flower_ovary_position", "superior", "superior"),
    "ovary | shape"
  ),
  C(
    "styles 2, free or connate at base",
    "style | count",
    "style | fusion"
  ),
  C(
    "ovules 2 in each locule, placentation axile",
    n("flower_ovules_per_functional_carpel_count", "2"),
    k("flower_gynoecium_placentation", "axile", "axile")
  ),
  C(
    "Fruit composed of 2 one-seeded, one-winged samaras",
    k("fruit_type", "samaras", "samara"),
    k("dispersal_appendage", "winged", "wings", note = "Wings of the fruit."),
    "fruit | count | seeds and samaras"
  ),
  C(
    "Seeds without endosperm; embryo with folded cotyledons",
    "seed | description | endosperm and embryo"
  )
)

acer <- taxon(
  "Acer",
  "genus",
  P(1),
  C(
    "Deciduous trees or shrubs with smooth bark",
    k("leaf_phenology"),
    k("plant_growth_form"),
    k("bark_texture")
  ),
  C(
    "Leaves pinnately veined, more or less distinctly 3-veined at the base, long-stalked",
    at_base,
    "petiole | size"
  ),
  C(
    "Flowers unisexual, male and female on the same or different trees",
    k("flower_structural_sex_type", "unisexual", "unisexual"),
    k("sex_type", "same different", "monoecious dioecious")
  ),
  C(
    "organised in terminal or axillary racemes, corymbs, or panicles",
    k("inflorescence_type")
  ),
  C(
    "sepals and petals imbricate in buds",
    "sepals | arrangement | aestivation"
  ),
  C(
    "Other floral, fruit and seed characters as in the family",
    "flower | description | as in the family"
  ),
  S("Ecology"),
  C(
    "The samaras are wind-dispersed",
    k("dispersal_syndrome", "wind-dispersed", "anemochory"),
    k("dispersers", "wind", "wind")
  )
)

laurinum <- taxon(
  "Acer laurinum",
  "species",
  region = region,
  P(3),
  C(
    "Medium-sized to large tree up to 50 m tall",
    k("plant_growth_form"),
    v("plant_height", "up to 50 m")
  ),
  C(
    "clear bole straight, cylindrical, up to 28 m tall and 70 cm diameter",
    v("stem_diameter", "to 70 cm"),
    "bole | size | clear bole",
    "bole | shape"
  ),
  C(
    "buttresses about 1.5 m high and 2 m out, thin, spreading, slightly concave",
    k("stem_base_form"),
    "buttresses | size"
  ),
  C(
    "crown dense, pale fresh green from below, more or less conical to hemispherical",
    k("plant_canopy_form"),
    "crown | colour",
    "crown | shape | conical has no level"
  ),
  C(
    "deciduous to semi-evergreen",
    k(
      "leaf_phenology",
      "deciduous semi-evergreen",
      "deciduous semi_deciduous"
    )
  ),
  C(
    "Bark initially smooth, greenish grey",
    k("bark_texture", em = "young bark"),
    k("bark_colour", em = "young bark")
  ),
  C(
    "becoming rich red to grey-brown and longitudinally fissured and flaky with age",
    k("bark_colour", em = "mature bark"),
    k("bark_texture", em = "mature bark")
  ),
  C(
    "inner bark c. 1.5 cm thick, firmly fibrous, yellow-brown to red-brown, somewhat mottled, sometimes laminated",
    "inner bark | colour",
    "inner bark | size | thickness"
  ),
  C("Heartwood absent", "heartwood | presence"),
  C(
    "sapwood white to pale yellow, with rather distinct concentric growth rings",
    k(
      "wood_growth_ring_distinctiveness",
      "rather distinct",
      "moderately_distinct"
    ),
    "sapwood | colour"
  ),
  C(
    "Twigs slender, terete or ribbed, drying nearly black, with numerous leaf-scars and minute lenticels",
    k("stem_shape", "terete", "terete", em = twigs),
    "twigs | shape | ribbed has no level",
    "twigs | colour | when dry",
    "twigs | surface | leaf-scars and lenticels"
  ),
  C(
    "Buds numerous, c. 4 mm long, covered by 4--11 pairs of decussate, caducous scales of c. 2 mm long",
    buds
  ),
  C(
    "Leaves thinly leathery, glabrous",
    k("leaf_constitution"),
    k("leaf_hairs_adult_leaves")
  ),
  C(
    "elliptic to ovate-lanceolate, 7--23 x 3--6 cm",
    k("leaf_shape"),
    lw("leaf", "7--23 x 3--6 cm")
  ),
  C(
    "glaucous to grey beneath",
    k("leaf_glaucousness", em = "lower surface"),
    "leaf | colour | lower surface"
  ),
  C(
    "upper surface dark green when fresh, drying dull red-brown",
    k("leaf_surface_colour", "dark green", "dark_green", em = "upper surface"),
    "leaf | colour | when dry"
  ),
  C(
    "base rounded to obtuse, margin entire, apex acute to acuminate-caudate",
    k("leaf_base_shape", "rounded obtuse", "rounded obtuse"),
    k("leaf_margin"),
    k("leaf_apex_shape", "acute acuminate-caudate", "acute acuminate"),
    "leaf | apex | caudate has no level"
  ),
  C(
    "midrib slender, slightly raised above, more or less prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 4--9 pairs, very slender, with a pair at the base of the midrib",
    "lateral veins | count"
  ),
  C("intercostal veins fine, reticulate", "intercostal veins | description"),
  C(
    "stalk 2--7.5 cm long, slender",
    v("petiole_length", "2--7.5 cm"),
    k("petiole_shape", "slender", "slender")
  ),
  C(
    "Inflorescences in the axils of fallen leaves, paniculate or corymbose",
    k("inflorescence_type"),
    "inflorescence | position | on leafless twigs"
  ),
  C(
    "3--10 cm long, 30--50-flowered",
    v("inflorescence_length", "3--10 cm"),
    n("flowers_per_inflorescence", "30--50")
  ),
  C(
    "bracts and bracteoles fairly well-developed",
    "bracteoles | description"
  ),
  C(
    "Male flowers: sepals and petals (3--)5, free, obliquely erect",
    k("flower_structural_sex_type", "male", "unisexual"),
    n("flower_perianth_merism", "(3--)5", em = male),
    k("flower_sepal_fusion", "free", "free", em = male),
    k("flower_petal_fusion", "free", "free", em = male),
    "sepals | arrangement | posture"
  ),
  C(
    "respectively 2.5--3 and 1.5--2.5 mm long",
    v("flower_sepal_length", "2.5--3 mm", em = male),
    v("flower_petal_length", "1.5--2.5 mm", em = male)
  ),
  C(
    "stamens (4--)6(--8), arranged in one whorl on a flat, glabrous to woolly disc",
    n("flower_fertile_stamens_count", "(4--)6(--8)"),
    n("flower_androecium_structural_whorls_count", "1"),
    "disc | description"
  ),
  C("filaments c. 5 mm long", v("flower_filament_length", "c. 5 mm")),
  C("anthers c. 1 mm long", v("flower_anther_length", "c. 1 mm")),
  C("pistillode strongly reduced", "pistillode | size"),
  C(
    "Female flowers with sepals and petals as in the males",
    "flower | description | female as male"
  ),
  C("staminodes strongly reduced", "staminodes | size"),
  C(
    "ovary densely hairy, c. 2 mm across",
    v("flower_ovary_width", "c. 2 mm"),
    "ovary | indumentum"
  ),
  C(
    "styles 2, c. 1.5 mm long, stigmas 2, sessile",
    v("flower_style_length", "c. 1.5 mm"),
    "style | count",
    "stigma | count"
  ),
  C(
    "Fruits red",
    k(
      "fruit_colour",
      note = "Only colour printed; ripeness not stated."
    )
  ),
  C(
    "wings 4--7.5 x 1--2.5 cm, asymmetrical, narrowed towards the base, pubescent",
    k("dispersal_appendage", "wings", "wings", note = "Wings of the fruit."),
    "fruit | size | wings",
    "fruit | shape | wings",
    "fruit | indumentum | wings"
  ),
  C(
    "Young seedling leaves coarsely and distantly toothed",
    "leaf | margin | seedling"
  ),
  C("sapling leaves whorled", "leaf | arrangement | sapling"),
  S("Ecology"),
  P(4),
  C(
    "Flowering has been recorded in April--August",
    months("flowering_time", "April\u2013August")
  ),
  C("fruiting in July--November", months("fruiting_time", "July\u2013November"))
)

own <- bind_rows(family, acer, laurinum)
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
# The species has its own young and mature bark ("initially smooth", p. 3), so
# the genus "smooth bark" is not copied.
copied <- filter(copied, trait != "bark_texture")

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
