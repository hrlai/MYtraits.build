# Noorsiha_1996: Myricaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 245-249.
#
# Input:   the clauses typed below from the text layer of Myricaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Noorsiha_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Noorsiha_1996"
page_offset <- 238L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
male_spike <- "male inflorescence"
female_spike <- "female inflorescence"
young <- "saplings and seedlings"
upper <- "upper surface"
veins <- "lateral veins | description"
cross_veins <- "intercostal veins | description"
midrib <- "midrib | surface"
branches <- "inflorescence | branching"
clusters <- "female flowers | arrangement | flowers in a cluster"
one_chamber <- "One chamber; counted as one carpel (question 1)."
all_year <- function(trait) {
  k(
    trait,
    strrep("y", 12),
    strrep("y", 12),
    note = "'Throughout the year' scored as every month."
  )
}
connate <- filament_fusion("united", "connate", em = male)

# There is no family description: "A monogeneric family ..." is a statement on
# the number of genera and the range (raw/section_text.csv).
family <- taxon(
  "Myricaceae",
  "family",
  P(245),
  S("Ecology"),
  C(
    "The fully developed male spikes readily emit clouds of pollen when tapped, indicating that the flowers are wind-pollinated",
    k("pollination_syndrome", "wind-pollinated", "wind")
  ),
  C(
    "The fruits are dispersed mainly by birds and squirrels",
    k(
      "dispersers",
      "birds squirrels",
      "birds rodents",
      q = "mainly",
      note = "Squirrels scored as rodents."
    )
  )
)

myrica <- taxon(
  "Myrica",
  "genus",
  P(245),
  C(
    "Monoecious or dioecious trees or shrubs, often strongly aromatic",
    k("sex_type", "monoecious dioecious", "monoecious dioecious"),
    k("plant_growth_form", "trees shrubs", "tree shrub"),
    "plant | description | aromatic"
  ),
  C(
    "young parts often covered with yellow, peltate, scale-like glands",
    "plant | glands"
  ),
  C(
    "Leaves spirally arranged, alternate, or sometimes",
    k("leaf_arrangement", "spirally", "spiral", q = "usually"),
    k("leaf_phyllotaxis", "alternate", "alternate")
  ),
  P(246),
  C(
    "crowded at the ends of twigs",
    k("leaf_arrangement", "crowded", "crowded", q = "sometimes")
  ),
  C("simple", k("leaf_compoundness", "simple", "simple")),
  C(
    "or sometimes deeply pinnately lobed, pinnately veined",
    k("leaf_lobation", "deeply_lobed", "lobed_deep", q = "sometimes"),
    k(
      "leaf_lamina_division",
      "pinnately_lobed",
      "pinnately_lobed",
      q = "sometimes"
    ),
    "leaf | venation"
  ),
  C(
    "stipules absent or rarely present",
    k(
      "leaf_stipule_presence",
      "stipules_absent",
      "stipule_absent",
      q = "usually"
    ),
    k(
      "leaf_stipule_presence",
      "stipules_present",
      "stipule_present",
      q = "rarely"
    )
  ),
  C(
    "Inflorescences axillary, simple or branched paniculate spikes, unisexual (or bisexual, where the male flowers are located on the lower part of the rachis; rare in Sabah and Sarawak)",
    k("inflorescence_type", "axillary spikes", "axillary spike"),
    branches,
    "inflorescence | sex"
  ),
  C(
    "Flowers unisexual",
    k("flower_structural_sex_type", "unisexual", "unisexual")
  ),
  C(
    "or rarely bisexual (New Caledonian taxa)",
    "flower | sex | taxa of New Caledonia"
  ),
  C(
    "perianth absent, or the female flower with 2--few sepaloid, whorled bracteoles",
    "perianth | presence | absent",
    "bracteole | count"
  ),
  C(
    "male flowers subtended by a tiny, solitary bracteole",
    "bracteole | count"
  ),
  C(
    "stamens 2--many, usually 2--8, filaments short, free or united at base, anthers basifixed, 2-locular, dehiscing longitudinally",
    n("flower_fertile_stamens_count", "2 or more", em = male),
    n("flower_fertile_stamens_count", "2--8", em = male, q = "usually"),
    filament_fusion("free united", "free connate", em = male),
    k("flower_anther_attachment", "basifixed", "basifixed", em = male),
    k(
      "flower_anther_dehiscence",
      "longitudinally",
      "longitudinal_slit",
      em = male
    )
  ),
  C(
    "pistillodes absent or rarely present",
    "pistillode | presence"
  ),
  C(
    "female flowers in clusters of 3--8, subtended by a bract, staminodes absent",
    clusters,
    "staminode | presence"
  ),
  C(
    "ovary 1--locular, inferior",
    n(
      "flower_structural_carpels_count",
      "1",
      em = female,
      note = one_chamber
    ),
    k("flower_ovary_position", "inferior", "inferior", em = female)
  ),
  C(
    "to rarely superior (non-Malesian taxa)",
    "ovary | description | taxa outside Malesia"
  ),
  C(
    "style short, 2-branched, stigmatose on inner side, stigmas 2, ovate-triangular, subulate or filiform",
    "style | branching",
    "stigma | shape"
  ),
  C(
    "ovules one in each locule, erect, basal, orthotropous, or pendulous-anatropous",
    n("flower_ovules_per_functional_carpel_count", "1", em = female),
    k(
      "flower_gynoecium_placentation",
      "basal",
      "basal",
      em = female,
      note = "'Or pendulous-anatropous' names no placentation."
    ),
    "ovules | description"
  ),
  C("Fruit a drupe", k("fruit_type", "drupe", "drupe")),
  C(
    "pericarp often warty, warts waxy",
    k("fruit_surface_texture", "warty", "bumpy", q = "often"),
    "fruit | surface | waxy warts"
  ),
  C(
    "mesocarp thin, pulpy",
    k("fruit_constitution", "pulpy", "fleshy", em = "mesocarp")
  ),
  C(
    "endocarp hard",
    k("fruit_constitution", "hard", "hard", em = "endocarp")
  ),
  C("Seed 1", n("seeds_per_fruit", "1")),
  C(
    "testa membranous; endosperm scanty to absent; embryo straight, cotyledons flat-convex, radicle short",
    "seed | description | testa, endosperm and embryo"
  )
)

esculenta <- taxon(
  "Myrica esculenta",
  "species",
  region = region,
  P(246),
  C(
    "Monoecious small bushy tree, treelet or shrub to 15 m tall, 15 cm diameter",
    k("sex_type", "monoecious", "monoecious"),
    k("plant_growth_form", "tree treelet shrub", "tree shrub"),
    k("stem_growth_habit", "bushy", "bushy"),
    v("plant_height", "to 15 m"),
    v(
      "stem_diameter",
      "to 15 cm",
      note = "Printed after 'to 15 m tall'; read as a maximum."
    )
  ),
  C("crown uneven or oblong", "crown | shape"),
  C("bole often twisted and crooked", "trunk | shape"),
  C(
    "Bark fissured or smooth, blackish grey",
    k("bark_texture", "fissured smooth", "furrowed smooth"),
    k("bark_colour", "blackish_grey", "black grey")
  ),
  C("Twigs and", "twigs | indumentum | twigs and buds together"),
  P(247),
  C(
    "terminal buds densely clothed with long, thin hairs and scattered yellow, peltate glands",
    "twigs | indumentum | twigs and buds together",
    "twigs | glands"
  ),
  C(
    "stipules present in young plants",
    k(
      "leaf_stipule_presence",
      "stipules_present",
      "stipule_present",
      em = "young plants"
    )
  ),
  C(
    "Leaves spirally arranged or sometimes crowded at the ends of twigs",
    k("leaf_arrangement", "spirally", "spiral", q = "usually"),
    k("leaf_arrangement", "crowded", "crowded", q = "sometimes")
  ),
  C(
    "thin-coriaceous, dark green and shiny above, sparsely hairy or glabrous and sparsely glandular on both surfaces, sometimes pitted",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_surface_colour", "dark_green", "dark_green", em = upper),
    k("leaf_surface_reflectivity", "shiny", "shiny", em = upper),
    k("leaf_hairs_adult_leaves", "hairy glabrous", "hairy glabrous"),
    "leaf | glands",
    "leaf | surface | pitted"
  ),
  C(
    "lanceolate to narrowly oblong-obovate, 3--11 x 1.5--4 cm",
    k(
      "leaf_shape",
      "lanceolate narrowly_oblong-obovate",
      "lanceolate narrowly_oblong obovate"
    ),
    lw("leaf", "3--11 x 1.5--4 cm")
  ),
  C(
    "base acute or narrowly rounded, margin subentire or distantly serrulate, apex acuminate, rounded-acute or obtuse",
    k("leaf_base_shape", "acute rounded", "acute rounded"),
    k("leaf_margin", "subentire serrulate", "entire toothed_serrate"),
    k(
      "leaf_apex_shape",
      "acuminate rounded-acute obtuse",
      "acuminate rounded acute obtuse"
    )
  ),
  C(
    "midrib flat or slightly depressed above, thick and prominent below, densely hairy on both sides",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 5--12 pairs, reddish brown, slender, thinly hairy, arching and looping near the margin, prominent below",
    veins
  ),
  C(
    "intercoastal veins reticulate, reddish brown, conspicuous on both surfaces",
    cross_veins
  ),
  C(
    "petioles stout, 0.2--1.2 cm long, densely tomentose, sometimes glabrous",
    v("petiole_length", "0.2--1.2 cm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescences: males 1--6.5 cm long, patent, branched, rather laxly flowered at the lower part",
    v("inflorescence_length", "1--6.5 cm", em = male_spike),
    branches
  ),
  C(
    "bracts ovate-triangular, 1.5--2.5 x 1--1.5 mm, densely hairy",
    lw("flower_bract", "1.5--2.5 x 1--1.5 mm", em = male_spike),
    "bract | shape",
    "bract | indumentum"
  ),
  C(
    "bracteoles ovate-triangular, c. 1.5 x 1 mm, long-hairy outside",
    lw("flower_bracteole", "c. 1.5 x 1 mm", em = male_spike),
    "bracteole | shape",
    "bracteole | indumentum"
  ),
  C(
    "females to 5 cm long, erect, unbranched, densely flowered on the upper part, laxly flowered on the lower part",
    v("inflorescence_length", "to 5 cm", em = female_spike),
    branches
  ),
  C(
    "bracts ovate-triangular, 1.75--3 x 1--2 mm, hairy and glandular outside",
    lw("flower_bract", "1.75--3 x 1--2 mm", em = female_spike),
    "bract | shape",
    "bract | indumentum"
  ),
  C(
    "bracteoles 2, ovate-triangular, to 1.5 x 1 mm, hairy and glandular outside",
    lw("flower_bracteole", "to 1.5 x 1 mm", em = female_spike),
    "bracteole | shape",
    "bracteole | indumentum"
  ),
  C(
    "Flowers: males yellowish red, turning to brown on drying, stamens 2--4, filaments 0.25--0.5 mm long, united at base, pistillodes absent",
    k(
      "flower_colour",
      "yellowish_red",
      "yellow_orange red_brown",
      em = male
    ),
    n("flower_fertile_stamens_count", "2--4", em = male),
    v("flower_filament_length", "0.25--0.5 mm", em = male),
    connate,
    "flower | colour | dry flowers",
    "pistillode | presence"
  ),
  C(
    "females c. 2 mm across, pale green, in clusters of 3--6(--10)",
    v("flower_diameter", "c. 2 mm", em = female),
    k("flower_colour", "pale_green", "green", em = female),
    clusters
  ),
  C(
    "ovary densely hairy when young, styles reflexed",
    "ovary | indumentum",
    "style | description | reflexed"
  ),
  C(
    "stigmatic arms filiform or subulate, c. 2.5 mm long",
    v("flower_stigma_length", "c. 2.5 mm", em = female),
    "stigma | shape"
  ),
  C(
    "Fruits ellipsoid-globose, 1--2 x 1 cm, slightly flattened, dark bright red when mature",
    k("fruit_shape", "ellipsoid-globose", "ellipsoid globoid"),
    lw("fruit", "1--2 x 1 cm"),
    k("fruit_colour", "red", "red", note = "Colour when ripe."),
    "fruit | shape | slightly flattened"
  ),
  C(
    "pericarp warty, yellow, pulpy with a sweet-sourish taste when fresh",
    k("fruit_surface_texture", "warty", "bumpy"),
    k("fruit_constitution", "pulpy", "fleshy"),
    "pericarp | colour",
    "fruit | description | taste"
  ),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year",
    all_year("flowering_time"),
    all_year("fruiting_time")
  ),
  S("Notes"),
  C(
    "Leaves of saplings and seedlings are very different from those of mature trees: blades 19--23 x 3.5--5 cm, margins deeply, pinnately incised",
    v(
      "leaf_length_juvenile_leaves",
      "19--23 cm",
      em = young,
      note = "Blade only, without the petiole."
    ),
    v("leaf_width_juvenile_leaves", "3.5--5 cm", em = young),
    "juvenile leaf | division"
  ),
  C("lateral veins to 15 pairs", "juvenile leaf | venation"),
  C(
    "stipules ovate-lanceolate, 0.5--0.75 cm long, caducous",
    v("leaf_stipule_length", "0.5--0.75 cm", em = young),
    "stipule | shape",
    "stipule | persistence"
  )
)

javanica <- taxon(
  "Myrica javanica",
  "species",
  region = region,
  P(249),
  C(
    "Monoecious small bushy tree or erect shrub, 2--12(--20) m tall, 10--16 cm diameter",
    k("sex_type", "monoecious", "monoecious"),
    k("plant_growth_form", "tree shrub", "tree shrub"),
    k("stem_growth_habit", "bushy erect", "bushy erect"),
    v("plant_height", "2--12(--20) m"),
    v("stem_diameter", "10--16 cm")
  ),
  C(
    "crown dense; bole straight or crooked",
    k("plant_canopy_form", "dense", "dense-crowned"),
    "trunk | shape"
  ),
  C("Bark brown", k("bark_colour", "brown", "brown")),
  C(
    "inner bark red; sapwood white",
    "inner bark | colour",
    "sapwood | colour"
  ),
  C(
    "Twigs reddish brown, glabrous, sparsely glandular",
    k("stem_hairs", "glabrous", "glabrous", em = "twigs"),
    "twigs | colour",
    "twigs | glands"
  ),
  C(
    "Leaves thick-coriaceous, glabrous, sometimes darker below, densely glandular on both surfaces, sometimes shallowly pitted",
    k("leaf_constitution", "coriaceous", "coriaceous"),
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous"),
    "leaf | colour | darker below",
    "leaf | glands",
    "leaf | surface | pitted"
  ),
  C(
    "obovate to obovate-oblong, 3--8.5 x 1.5--4 cm",
    k("leaf_shape", "obovate obovate-oblong", "obovate oblong"),
    lw("leaf", "3--8.5 x 1.5--4 cm")
  ),
  C(
    "base acute, margin serrate or crenate, apex rounded or slightly emarginate",
    k("leaf_base_shape", "acute", "acute"),
    k("leaf_margin", "serrate crenate", "toothed_serrate toothed_crenate"),
    k("leaf_apex_shape", "rounded", "rounded"),
    "leaf apex | shape | emarginate has no level"
  ),
  C(
    "midrib slightly flat above, prominent below, glabrous on both sides",
    midrib
  ),
  C(
    "lateral veins 5--8 pairs, slender, reddish brown, sunken above, rather prominent below, glabrous on both sides, ending in marginal minute teeth, often forked",
    veins
  ),
  C("intercoastal veins densely reticulate, distinct below", cross_veins),
  C(
    "petioles stout, 2--10 mm long, glabrous, sparsely glandular",
    v("petiole_length", "2--10 mm"),
    "petiole | indumentum"
  ),
  C(
    "Inflorescences: males branched, rachis angular, widely patent, to 6.5 cm long, pinkish brown",
    v("inflorescence_length", "to 6.5 cm", em = male_spike),
    k(
      "inflorescence_colour",
      "pinkish_brown",
      "pink brown",
      em = male_spike
    ),
    branches
  ),
  C(
    "bracts ovate-pointed, 1--2 mm long, shortly hairy, glandular",
    v("flower_bract_length", "1--2 mm", em = male_spike),
    "bract | shape",
    "bract | indumentum"
  ),
  C(
    "females 3--7 cm long, erect, hardly branched, rather remotely flowered",
    v("inflorescence_length", "3--7 cm", em = female_spike),
    branches
  ),
  C(
    "bracts ovate-triangular, 1--2 mm long, acute, hairy and glandular",
    v("flower_bract_length", "1--2 mm", em = female_spike),
    "bract | shape",
    "bract | indumentum"
  ),
  C(
    "bracteoles 2, adhered to the ovary, ovate, long-hairy along the margin, glandular",
    "bracteole | description"
  ),
  C(
    "Flowers: males yellow turning to red, stamens 3--4, filaments 1--1.5 mm long, most part united into a short, thick staminal column, densely tomentose and yellowish glandular, pistillodes absent",
    k(
      "flower_colour",
      "yellow red",
      "yellow_orange red_brown",
      em = male,
      note = "Yellow turning to red."
    ),
    n("flower_fertile_stamens_count", "3--4", em = male),
    v("flower_filament_length", "1--1.5 mm", em = male),
    connate,
    "filaments | indumentum",
    "pistillode | presence"
  ),
  C("females in clusters of 5--8", clusters),
  C(
    "ovary ovoid-ellipsoid, 0.5--2 mm, hairy, style spreading",
    v(
      "flower_ovary_length",
      "0.5--2 mm",
      em = female,
      note = "One dimension printed; read as the length."
    ),
    "ovary | shape",
    "ovary | indumentum"
  ),
  C(
    "stigmatic arms ovate-triangular, c. 1.3 mm long",
    v("flower_stigma_length", "c. 1.3 mm", em = female),
    "stigma | shape"
  ),
  C(
    "Fruits red-brown to black, ovoid-globose or broadly ellipsoid, c. 0.5 cm diameter, slightly flattened, minutely warty, glabrous, glandular",
    k("fruit_colour", "red-brown black", "red brown black"),
    k(
      "fruit_shape",
      "ovoid-globose ellipsoid",
      "ovoid globoid ellipsoid"
    ),
    v("fruit_width", "c. 0.5 cm"),
    k("fruit_surface_texture", "warty", "bumpy"),
    k("fruit_surface_hairs", "glabrous", "glabrous"),
    "fruit | shape | slightly flattened",
    "fruit | glands"
  ),
  C(
    "pericarp thin, yellow, pulpy; sap purplish, of acid taste",
    k("fruit_constitution", "pulpy", "fleshy"),
    "pericarp | colour",
    "fruit | description | sap"
  ),
  S("Ecology"),
  C(
    "Flowering and fruiting throughout the year",
    all_year("flowering_time"),
    all_year("fruiting_time")
  )
)

own <- bind_rows(family, myrica, esculenta, javanica)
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
# "Basal ... or pendulous-anatropous" is an alternative in the genus.
copied <- filter(copied, trait %notin% "flower_gynoecium_placentation")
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
