# Wong_1995_2: Hypericaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 219-226.
#
# Input:   the clauses typed below from the text layer of Hypericaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Wong_1995_2/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Wong_1995_2"
page_offset <- 212L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
sapwood <- function(raw) C(raw, "sapwood | colour")
inner_bark <- function(raw) C(raw, "inner bark | colour")
base_cuneate <- C("base cuneate", k("leaf_base_shape"))
midrib <- function(raw) C(raw, "midrib | surface | relief")
glaucous_beneath <- C(
  "glaucous beneath",
  k("leaf_glaucousness", em = "lower surface")
)
# A "clear marginal vein" is an intramarginal vein (as in Kiew_2002).
veins <- function(raw, marginal = NULL) {
  C(
    raw,
    if (!is.null(marginal)) {
      k(
        "leaf_intramarginal_vein",
        if (marginal == absent) "no marginal vein" else "marginal vein",
        marginal
      )
    },
    "lateral veins | count",
    "lateral veins | description"
  )
}
present <- "intramarginal_vein_present"
absent <- "intramarginal_vein_absent"
petals <- function(raw) C(raw, k("flower_colour"))
glands <- function(raw) C(raw, "petals | glands")
petal_scale <- function(raw) C(raw, "petals | description | basal scale")
fruits <- function(raw, x) C(raw, lw("fruit", x))
fruit_sepals <- function(raw) C(raw, "sepals | persistence | in fruit")
seeds <- function(raw) C(raw, "seed | count | per locule")
wing <- function(raw) C(raw, k("dispersal_appendage"), "seed wing | shape")

family <- taxon(
  "Hypericaceae",
  "family",
  P(219),
  C("Trees, shrubs or herbs", k("plant_growth_form")),
  C(
    "Leaves simple, opposite, entire, without stipules",
    k("leaf_compoundness"),
    k("leaf_phyllotaxis"),
    k("leaf_margin"),
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "often with trans- lucent or dark glandular dots",
    "leaf | glands | dots"
  ),
  C(
    "Inflorescences terminal and sometimes also axillary, rarely axillary only",
    k("inflorescence_type", "terminal", "terminal", q = "usually"),
    k("inflorescence_type", "axillary", "axillary", q = "sometimes")
  ),
  C(
    "cymose, thyrsoid or paniculate, 1--many-flowered",
    k("inflorescence_type"),
    "inflorescence | count | flowers"
  ),
  C(
    "Flowers bisexual, radially symmetrical",
    k("flower_structural_sex_type"),
    k("flower_perianth_symmetry")
  ),
  C(
    "in some species with short-styled and long-styled forms",
    "flower | description | style length forms"
  ),
  C(
    "sepals 5, free or partially fused, imbricate, often with linear glands, persistent in the fruit",
    n("flower_perianth_merism", "5"),
    k("flower_sepal_fusion", "free fused", "free connate"),
    "sepals | description"
  ),
  C(
    "petals 5, free, imbricate, sometimes with scale-like nectar-bearing appendages at the base, glabrous",
    petal_fusion("free", "free"),
    "petals | count | repeats the merism",
    "petals | description"
  ),
  C(
    "stamens 5--many, fused and grouped into 3--5 fascicles",
    n("flower_fertile_stamens_count", "5"),
    filament_fusion("fused", "connate"),
    "stamens | arrangement | fascicles"
  ),
  C("anthers dorsifixed", k("flower_anther_attachment")),
  C("staminodal fascicles sometimes present", "staminodes | presence"),
  C(
    "ovary superior, 3--5-celled or just 1-celled",
    k("flower_ovary_position", "superior", "superior"),
    "ovary | count | cells"
  ),
  C(
    "styles (2--)3--5, free or partially fused",
    "style | count",
    "style | fusion"
  ),
  C("ovules 2--many", "ovules | count"),
  # One parietal placenta per carpel.
  C(
    "placentas 2--5, parietal",
    n("flower_structural_carpels_count", "2--5"),
    k("flower_gynoecium_placentation", "parietal", "parietal")
  ),
  C(
    "Fruits capsular, splitting septi- cidally or loculicidally",
    k("fruit_type"),
    k("fruit_dehiscence", "splitting", "dehiscent")
  ),
  C(
    "Seeds 1--many, unwinged or winged",
    "seed | count",
    k("dispersal_appendage", "unwinged winged", "none wings")
  ),
  C("endosperm none", "seed | description | endosperm")
)

hypericum <- taxon(
  "Hypericum",
  "genus",
  S("Key to genera"),
  P(220),
  C("Small trees, shrubs or herbs", k("plant_growth_form"))
)
hypericum_species <- function(name) {
  taxon(
    name,
    "species",
    region = region,
    S("Key to genera"),
    P(220),
    C(
      "in Borneo the two species are herbs",
      k(
        "plant_growth_form",
        note = "Mentioned only in the family text and the key to genera."
      )
    )
  )
}

cratoxylum <- taxon(
  "Cratoxylum",
  "genus",
  S("Ecology"),
  P(219),
  C(
    "The light seeds are wind- dispersed",
    k("dispersal_syndrome", "wind-dispersed", "anemochory"),
    k("dispersers", "wind", "wind")
  ),
  S("Description"),
  P(220),
  C("Shrubs or small to medium-sized trees", k("plant_growth_form")),
  C(
    "Bark exuding a yellow resinous sap which dries black",
    "bark | sap"
  ),
  C("Leaves with translucent glandular dots", "leaf | glands | dots"),
  C("Flowers basically 5-merous", n("flower_perianth_merism", "5")),
  C(
    "sepals 5, coriaceous, with longitudinal glandular lines or dots, persistent and often elongating in fruit",
    "sepals | description"
  ),
  C(
    "petals 5, white or pink to crimson",
    k("flower_colour"),
    "petals | count | repeats the merism"
  ),
  C(
    "with longitudinal glandular lines or dots, in some species with an inner basal nectariferous scale-like appendage",
    "petals | description"
  ),
  C(
    "stamen fascicles 3, the two larger attached to sepals, the smaller third attached to a petal, each with many stamens",
    "stamens | arrangement | fascicles"
  ),
  C("filaments white to crimson", "filaments | colour"),
  C(
    "anthers white to crimson",
    k("flower_anther_colour", "white crimson", "white red")
  ),
  C(
    "(sterile) staminodal fascicles 3, short and alternating with the stamen fascicles",
    "staminodes | description"
  ),
  C("ovary incompletely 3-celled", "ovary | count | cells"),
  # Three styles, three cells and three valves: three carpels.
  C(
    "styles 3, free, linear",
    n("flower_structural_carpels_count", "3"),
    "style | fusion",
    "style | shape"
  ),
  P(221),
  C("stigmas small, knob-like", "stigma | shape"),
  C(
    "ovules 4--many, attached to the basal part of the placenta, ascending",
    "ovules | count",
    "ovules | arrangement"
  ),
  C(
    "Fruits ellipsoid, coriaceous to woody, 3-valved, splitting loculicidally",
    k("fruit_shape"),
    k("fruit_constitution", "coriaceous woody", "coriaceous woody"),
    k("fruit_dehiscence", "splitting", "dehiscent"),
    "fruit | count | valves"
  ),
  C(
    "Seeds 4--many on each placenta, linear to ovoid",
    "seed | count | per placenta",
    k("seed_shape")
  ),
  C(
    "winged all round or only on one side",
    k("dispersal_appendage"),
    "seed wing | shape"
  ),
  S("Ecology"),
  C(
    "The species are deciduous or semi-deciduous except for the evergreen C. arborescens and C. glaucum",
    k(
      "leaf_phenology",
      "deciduous semi-deciduous evergreen",
      "deciduous semi_deciduous evergreen"
    )
  )
)
# What the genus Ecology paragraph says of a species.
phenology <- function(term, clean = term) {
  C(
    "The species are deciduous or semi-deciduous except for the evergreen C. arborescens and C. glaucum",
    k(
      "leaf_phenology",
      term,
      clean,
      note = "From the Cratoxylum Ecology paragraph."
    )
  )
}

arborescens <- taxon(
  "Cratoxylum arborescens",
  "species",
  region = region,
  P(223),
  C(
    "Tree, sometimes a shrub, to 60 m tall and 120 cm diameter",
    k("plant_growth_form", "tree", "tree", q = "usually"),
    k("plant_growth_form", "shrub", "shrub", q = "sometimes"),
    v("plant_height", "to 60 m"),
    v("plant_diameter_breast_height", "to 120 cm")
  ),
  C(
    "buttresses if present to 1 m high",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    "buttresses | size"
  ),
  C("Bark grey to dark brown or reddish brown", k("bark_colour")),
  C(
    "smooth to fissured-cracking and papery scaly",
    k("bark_texture"),
    "bark | texture | cracking and scaly have no level"
  ),
  inner_bark("inner bark pink to pale brown, finely laminated"),
  sapwood("Sapwood pale yellow"),
  C(
    "Leaves elliptic to obovate, 5--14 x 2--6.5 cm",
    k("leaf_shape"),
    lw("leaf", "5--14 x 2--6.5 cm")
  ),
  C("coriaceous", k("leaf_constitution")),
  base_cuneate,
  C(
    "apex cuspidate to slightly caudate",
    "leaf | shape | apex cuspidate and caudate have no level"
  ),
  midrib("midrib flat to sunken on upper side"),
  veins(
    "lateral veins 30--50 pairs, fine, indistinct, running straight to margin where there is a clear marginal vein",
    present
  ),
  C("stalk 6--10 mm", v("petiole_length", "6--10 mm")),
  C("Flowers arranged in a panicle", k("inflorescence_type")),
  petals("petals pink to crimson"),
  glands("with punctate glands"),
  petal_scale("basal scale small"),
  fruits("Fruits 7--9 x 3--4 mm", "7--9 x 3--4 mm"),
  fruit_sepals(
    "persistent sepals to half or more than half the capsule length"
  ),
  seeds("Seeds 10--18 per locule"),
  wing("each with a wing all round"),
  S("Ecology"),
  P(221),
  phenology("evergreen")
)

cochinchinense <- taxon(
  "Cratoxylum cochinchinense",
  "species",
  region = region,
  P(224),
  C(
    "Tree, sometimes a shrub, to 30 m tall and 65 cm diameter",
    k("plant_growth_form", "tree", "tree", q = "usually"),
    k("plant_growth_form", "shrub", "shrub", q = "sometimes"),
    v("plant_height", "to 30 m"),
    v("plant_diameter_breast_height", "to 65 cm")
  ),
  C(
    "trunk sometimes with small buttresses and sometimes spiny",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    k("plant_physical_defence_structures", em = "trunk", q = "sometimes")
  ),
  C(
    "Bark pale brown to reddish brown, smooth to flaky or papery",
    k("bark_colour"),
    k("bark_texture")
  ),
  inner_bark("inner bark greenish yellow to pink, thin"),
  sapwood("Sapwood white to yellowish"),
  C(
    "Leaves elliptic, 3.5--11 x 1--4 cm",
    k("leaf_shape"),
    lw("leaf", "3.5--11 x 1--4 cm")
  ),
  glaucous_beneath,
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  base_cuneate,
  C("apex acute", k("leaf_apex_shape")),
  midrib("midrib sunken on upper side"),
  veins(
    "lateral veins 9--12 pairs, fine, distinct, not joining to form a marginal vein",
    absent
  ),
  C("stalks 2--3(--10) mm", v("petiole_length", "2--3(--10) mm")),
  C(
    "Flowers 1--several in short axillary cymes",
    k("inflorescence_type"),
    "inflorescence | count | flowers"
  ),
  petals("petals crimson"),
  glands("with linear glands"),
  petal_scale("without basal scale"),
  fruits("Fruits 8--12 x 4--5 mm", "8--12 x 4--5 mm"),
  fruit_sepals("persistent sepals more than half the capsule length"),
  seeds("Seeds 5--8 per locule"),
  wing("each with a wing only on one side"),
  S("Ecology"),
  P(221),
  phenology("deciduous semi-deciduous", "deciduous semi_deciduous")
)

formosum <- taxon(
  "Cratoxylum formosum",
  "species",
  region = region,
  P(224),
  C(
    "Tree, sometimes a shrub, to 20 m tall and 30 cm diameter",
    k("plant_growth_form", "tree", "tree", q = "usually"),
    k("plant_growth_form", "shrub", "shrub", q = "sometimes"),
    v("plant_height", "to 20 m"),
    v("plant_diameter_breast_height", "to 30 cm")
  ),
  C(
    "trunk sometimes spiny",
    k("plant_physical_defence_structures", em = "trunk", q = "sometimes")
  ),
  C(
    "Bark grey to red-brown or black, smooth to fissured or scaly",
    k("bark_colour"),
    k("bark_texture"),
    "bark | texture | scaly has no level"
  ),
  inner_bark("inner bark yellowish"),
  sapwood("Sapwood pale yellowish"),
  C(
    "Leaves broadly elliptic, 4--15 x 2.5--8 cm",
    k("leaf_shape"),
    lw("leaf", "4--15 x 2.5--8 cm")
  ),
  glaucous_beneath,
  C("chartaceous to coriaceous", k("leaf_constitution")),
  base_cuneate,
  C(
    "apex rounded to acute or shortly tipped",
    k("leaf_apex_shape"),
    "leaf | shape | apex tip"
  ),
  midrib("midrib sunken on upper side"),
  veins(
    "lateral veins 8--16 pairs, coarse, raised, distinct, arching and forming vein-loops towards the margin"
  ),
  C("stalks 5--10 mm long", v("petiole_length", "5--10 mm")),
  C(
    "Flowers single, axillary, opposite",
    k("inflorescence_type", "single axillary", "solitary axillary"),
    "flower | arrangement | opposite"
  ),
  petals("petals white to pale lilac"),
  glands("with punctate glands"),
  petal_scale("basal scale large"),
  fruits("Fruits 10--16 x 4--6 mm", "10--16 x 4--6 mm"),
  fruit_sepals(
    "persistent sepals to only a third of the capsule length"
  ),
  seeds("Seeds 7--17 per locule"),
  wing("each with a wing on one side only"),
  S("Ecology"),
  C(
    "Trees of this species can be fully deciduous",
    k("leaf_phenology", q = "sometimes")
  )
)

glaucum <- taxon(
  "Cratoxylum glaucum",
  "species",
  region = region,
  P(225),
  C("Small tree or shrub", k("plant_growth_form")),
  C(
    "to 10 m tall, rarely to 25 m tall and 45 cm diameter",
    v("plant_height", "to 10 m", q = "usually"),
    v("plant_height", "to 25 m", q = "rarely"),
    v("plant_diameter_breast_height", "to 45 cm", q = "rarely")
  ),
  C("Bark reddish brown, flaky", k("bark_colour"), k("bark_texture")),
  C(
    "Leaves broadly elliptic, 2--5 x 1.5--3 cm",
    k("leaf_shape"),
    lw("leaf", "2--5 x 1.5--3 cm")
  ),
  glaucous_beneath,
  C("coriaceous", k("leaf_constitution")),
  base_cuneate,
  C(
    "apex rounded, blunt or notched",
    k("leaf_apex_shape"),
    "leaf | shape | apex notched has no level"
  ),
  midrib("midrib flat to sunken on upper side"),
  veins(
    "lateral veins 10--14 pairs, fine, indistinct, running straight toward the margin where there is a clear marginal vein",
    present
  ),
  C("stalks 1--3 mm long", v("petiole_length", "1--3 mm")),
  C("Flowers in a panicle or thyrse", k("inflorescence_type")),
  petals("petals crimson"),
  glands("with punctate glands"),
  petal_scale("basal scale small"),
  fruits("Fruits 7--10 x 3--4 mm", "7--10 x 3--4 mm"),
  fruit_sepals("persistent sepals to half the capsule length"),
  seeds("Seeds 4--8 per locule"),
  wing("each with a wing all round"),
  S("Ecology"),
  P(221),
  phenology("evergreen")
)

maingayi <- taxon(
  "Cratoxylum maingayi",
  "species",
  region = region,
  P(225),
  C(
    "Tree or shrub, to 10 m tall and 10 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 10 m"),
    v("plant_diameter_breast_height", "to 10 cm")
  ),
  C("often crooked", "trunk | shape"),
  C(
    "Bark brown, smooth to fissured or flaky",
    k("bark_colour"),
    k("bark_texture")
  ),
  C(
    "Leaves broadly elliptic, 1.5--4.5(--5.5) x 0.8--3 cm",
    k("leaf_shape"),
    lw("leaf", "1.5--4.5(--5.5) x 0.8--3 cm")
  ),
  C("coriaceous", k("leaf_constitution")),
  base_cuneate,
  C(
    "apex rounded, notched or obtuse with a short tip",
    k("leaf_apex_shape", "rounded obtuse", "rounded obtuse"),
    "leaf | shape | apex notched has no level"
  ),
  midrib("midrib flat to sunken on upper side"),
  veins(
    "lateral veins 5--6 pairs, raised, distinct, arching and forming vein-loops towards the margin"
  ),
  C("stalks to 5 mm long", v("petiole_length", "to 5 mm")),
  C(
    "Flowers single, axillary, opposite",
    k("inflorescence_type", "single axillary", "solitary axillary"),
    "flower | arrangement | opposite"
  ),
  petals("petals pale pink"),
  glands("with punctate glands"),
  petal_scale("basal scale large"),
  fruits("Fruits 6--15 x 3--5.5 mm", "6--15 x 3--5.5 mm"),
  fruit_sepals("persistent sepals nearly half the capsule length"),
  seeds("Seeds 5--6 per locule"),
  wing("each with a wing on one side only"),
  S("Ecology"),
  P(226),
  C(
    "Trees of this species are often bare of leaves for a short time",
    k(
      "leaf_phenology",
      "bare_of_leaves_for_a_short_time",
      "brevi_deciduous",
      q = "often"
    )
  )
)

sumatranum <- taxon(
  "Cratoxylum sumatranum",
  "species",
  region = region,
  P(226),
  C(
    "Tree or shrub, to 35 m tall and 60 cm diameter",
    k("plant_growth_form"),
    v("plant_height", "to 35 m"),
    v("plant_diameter_breast_height", "to 60 cm")
  ),
  C(
    "trunk sometimes with buttresses to 1 m high",
    k("stem_base_form", "buttresses", "buttressed", q = "sometimes"),
    "buttresses | size"
  ),
  C("Bark grey to pale or dark brown", k("bark_colour")),
  C(
    "cracking-fissured to scaly",
    k("bark_texture"),
    "bark | texture | cracking and scaly have no level"
  ),
  inner_bark("inner bark pale yellow to reddish, soft"),
  sapwood("Sapwood pale yellow to white"),
  C(
    "Leaves ovate-elliptic, 4.5--17 x 1.5--4.5 cm",
    k("leaf_shape"),
    lw("leaf", "4.5--17 x 1.5--4.5 cm")
  ),
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  base_cuneate,
  C("apex acute", k("leaf_apex_shape")),
  midrib("midrib flat to sunken on upper side"),
  veins(
    "lateral veins 9--22 pairs, coarse, raised, distinct, not joining to form marginal vein",
    absent
  ),
  C("stalks 2--3 mm long", v("petiole_length", "2--3 mm")),
  C("Flowers in a panicle", k("inflorescence_type")),
  petals("petals crimson"),
  glands("with linear glands"),
  petal_scale("basal scale absent"),
  fruits("Fruits 7--10 x 3--5 mm", "7--10 x 3--5 mm"),
  fruit_sepals("persistent sepals less than half the capsule length"),
  seeds("Seed 3--10 per locule"),
  wing("each with a wing on one side only"),
  S("Ecology"),
  P(221),
  phenology("deciduous semi-deciduous", "deciduous semi_deciduous")
)

own <- bind_rows(
  family,
  hypericum,
  hypericum_species("Hypericum petiolulatum"),
  hypericum_species("Hypericum japonicum"),
  cratoxylum,
  arborescens,
  cochinchinense,
  formosum,
  glaucum,
  maingayi,
  sumatranum
) |>
  # "5--many" gives the lower bound only
  mutate(
    value_type = if_else(
      trait %in% "flower_fertile_stamens_count",
      "minimum",
      value_type
    )
  )
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(
      str_starts(block, "Hypericum\\b"),
      "key annotation",
      "accepted"
    ),
    flag = case_when(
      block == "Hypericum japonicum" ~
        "Herb, naturalised in Borneo; habit only.",
      status == "key annotation" ~
        "Treated only in the family text and the key to genera: habit only.",
      block == "Cratoxylum sumatranum" ~
        "Taxonomy: the Bornean taxon is subsp. sumatranum; the heading is the species."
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
  filter(with_pages, rank %in% c("family", "genus")),
  filter(with_pages, rank %notin% c("family", "genus")),
  members
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)
# Hypericum species are only mentioned: habit only (as in Berhaman_1995_2).
copied <- filter(copied, word(block, 1) != "Hypericum")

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
  flora_copy_genus_facts(filter(members, genus == "Cratoxylum")$block) |>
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
