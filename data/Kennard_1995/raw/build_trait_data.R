# Kennard_1995: Capparaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 101-106.
#
# Input:   the clauses typed below from the text layer of Capparaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Kennard_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Kennard_1995"
page_offset <- 94L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
leaflet <- "leaflet"
tree <- function(raw, height, dbh) {
  C(
    raw,
    k("plant_growth_form"),
    v("plant_height", height),
    v("stem_diameter", dbh)
  )
}
petiole <- function(raw, x) C(raw, v("petiole_length", x))
pedicels <- function(raw, x) C(raw, v("pedicel_length", x))
veins <- function(raw) C(raw, "lateral veins | description")
ovary <- function(raw) C(raw, "ovary | shape", "gynophore | size")
# Key annotations: only the habit is scored, at genus rank.
annotated <- function(name, ...) {
  taxon(name, "genus", P(102), S("Key to genera (annotation)"), ...)
}
annotation <- "section | text | key annotation; only the habit is scored"

family <- taxon(
  "Capparaceae",
  "family",
  P(101),
  C("Trees, shrubs, woody climbers, or herbs", k("plant_growth_form")),
  C(
    "Leaves simple and entire, or trifoliolate or deeply 5--7-lobed",
    k("leaf_compoundness"),
    k("leaf_lamina_division"),
    k("leaf_lobation", "entire deeply_lobed", "unlobed lobed_deep")
  ),
  C(
    "alternate or spirally arranged",
    k("leaf_phyllotaxis"),
    k("leaf_arrangement")
  ),
  C("petioled", k("leaf_petiole_presence", "petioled", "petiole_present")),
  C("stipules thorny, minute or absent", "stipules | presence"),
  C(
    "Inflorescences racemose or paniculate, terminal or lateral",
    k("inflorescence_type"),
    "inflorescence | arrangement | lateral has no level"
  ),
  C(
    "sometimes individual flowers axillary or serial",
    k(
      "inflorescence_type",
      "individual_flowers axillary",
      "solitary axillary",
      q = "sometimes"
    ),
    "flower | arrangement | serial"
  ),
  C(
    "bracts, if present, small and caducous, rarely with stipular bracteoles",
    "bracts | description"
  ),
  C(
    "Flowers bisexual, regular or slightly irregular, sometimes big and showy",
    k("flower_structural_sex_type"),
    k("flower_perianth_symmetry"),
    "flower | shape | slightly irregular has no level",
    "flower | size"
  ),
  C(
    "mostly in bud until anthesis but in Crateva opening at a very early stage",
    "flower | phenology | opening"
  ),
  C(
    "sepals 4, either equal or in two whorls of 2, free",
    n("flower_perianth_merism", "4"),
    k("flower_sepal_fusion", "free", "free"),
    "sepals | arrangement"
  ),
  C(
    "petals 4 or (in Stixis) absent, equal or sometimes 2 of the petals slightly asymmetric and joined at the base",
    k("flower_petal_fusion", "joined", "connate", q = "sometimes"),
    "petals | description"
  ),
  C(
    "often free, usually stalked",
    k("flower_petal_fusion", "free", "free", q = "often"),
    "petals | description | stalked"
  ),
  C("receptacle more or less conical", "receptacle | shape"),
  C(
    "stamens (4--)6 to many, all fertile",
    n("flower_fertile_stamens_count", "(4--)6 to many")
  ),
  C(
    "either free or their bases connate with the stalk of the ovary (gynophore) and forming an androgynophore",
    filament_fusion("free connate_with_the_gynophore", "free adnate")
  ),
  C(
    "anthers dorsifixed",
    k("flower_anther_attachment", "dorsifixed", "dorsifixed")
  ),
  C(
    "ovary superior, 1--6-loculed",
    k("flower_ovary_position", "superior", "superior"),
    n(
      "flower_structural_carpels_count",
      "1--6",
      note = "Ovary locules scored as carpels (Kennard_1995 question 1)."
    )
  ),
  C(
    "generally on a long gynophore, sometimes sessile, ovoid to cylindrical, with a small, simple sessile stigma",
    "ovary | description | gynophore and shape",
    "stigma | description"
  ),
  C(
    "Fruit a leathery berry or a capsule",
    k("fruit_type"),
    "fruit | texture | leathery, berry only"
  ),
  C(
    "Seeds many, rarely 1 (Stixis), mostly kidney-shaped; endosperm scanty",
    k("seed_shape", "kidney-shaped", "reniform", q = "mostly"),
    "seed | count",
    "seed | description | endosperm"
  ),
  S("Ecology"),
  C(
    "Birds, bats, and ants have all been cited as dispersal agents",
    k(
      "dispersers",
      "birds bats ants",
      "birds bats ants",
      note = "Family Ecology statement naming no species; not copied down."
    )
  )
)

crateva <- taxon(
  "Crateva",
  "genus",
  P(103),
  C("Small to medium-sized trees", k("plant_growth_form")),
  C(
    "Bark grey or brown, smooth",
    k("bark_colour"),
    k("bark_texture")
  ),
  C(
    "Twigs round, glabrous, with distinct leaf-scars",
    k("stem_shape", "round", "terete", em = "twigs"),
    k("stem_hairs", "glabrous", "glabrous", em = "twigs"),
    "twigs | description | leaf scars"
  ),
  C(
    "stipules small, not persistent; axillary buds small",
    k("leaf_stipule_presence", "stipules", "stipule_present"),
    "stipules | size",
    "buds | size | axillary"
  ),
  C(
    "Leaves spiral, palmately lobed or trifoliolate",
    k("leaf_arrangement"),
    k("leaf_lamina_division")
  ),
  C(
    "sessile to shortly stalked, base of stalks bearing small appendages to 1 mm",
    "leaf | description | sessile to shortly stalked; species have petioles of 3 to 11 cm"
  ),
  C(
    "Racemes terminal, corymbiform, either with arrested growth or growing through and developing into a leafy twig with lateral flowers",
    k("inflorescence_type", "Racemes terminal"),
    "inflorescence | shape | corymbiform",
    "inflorescence | description | growth"
  ),
  C(
    "pedicels leaving distinct scars on the rachis",
    "pedicel | description"
  ),
  C(
    "Flowers large and showy, to 5 cm across",
    v("flower_diameter", "to 5 cm")
  ),
  C(
    "opening while green and young, subtended by bracts",
    "flower | phenology | opening",
    "bracts | presence"
  ),
  C(
    "sepals 4, clawed, green",
    n("flower_perianth_merism", "4"),
    "sepals | description"
  ),
  C(
    "petals 4, clawed, first white then cream-coloured",
    k("flower_colour"),
    "petals | description"
  ),
  C(
    "stamens (8--)12--30",
    n("flower_fertile_stamens_count", "(8--)12--30")
  ),
  C(
    "filaments at the very base connate with the gynophore, 5--7 cm, thread-like, pinkish violet",
    filament_fusion("connate_with_the_gynophore", "adnate"),
    v("flower_filament_length", "5--7 cm"),
    "filaments | description"
  ),
  C(
    "gynophore approximately as long as the stamens; receptacle dish-shaped, floral parts not persistent",
    "gynophore | size",
    "receptacle | shape",
    "flower | persistence"
  ),
  C(
    "Fruits large, round or oblong berries",
    k("fruit_type"),
    k("fruit_shape", "round oblong", "globoid oblong")
  ),
  C(
    "with tough, sometimes papillate skin",
    k("fruit_surface_texture", "papillate", "bumpy", q = "sometimes"),
    "pericarp | texture | tough"
  ),
  C(
    "hanging on a thickened woody pedicel and androgynophore, together to 14 cm long; torus leaving a distinct scar",
    "fruit stalk | description"
  ),
  C(
    "Seeds numerous, heart- or horseshoe-shaped, embedded in pulp",
    "seed | count",
    "seed | shape | heart- or horseshoe-shaped has no level",
    "seed | description | pulp"
  ),
  S("Ecology"),
  C(
    "Fruits are dispersed by water, possibly also by fish",
    k("dispersal_syndrome", "dispersed by water", "hydrochory"),
    k("dispersers", "water", "water"),
    k("dispersal_unit", "fruits", "fruit"),
    "fruit | description | possible dispersal by fish"
  )
)

cleome <- annotated(
  "Cleome",
  C(
    "Annual or perennial herbs",
    k("plant_growth_form")
  ),
  C(
    "Flowers in leafy, terminal racemes or panicles; sepals 4, free; petals clawed, normally 4; stamens 6 to many. Capsule linear and cylindrical. Seeds many.",
    annotation
  )
)

capparis <- annotated(
  "Capparis",
  C(
    "Shrubs, woody climbers, or rarely small trees",
    k("plant_growth_form", "shrubs woody climbers", q = "usually"),
    k("plant_growth_form", "trees", q = "rarely")
  ),
  C(
    "Leaves simple, spiral, with a pair of stipular thorns which are occasionally wanting. Flowers single or in small, sessile groups just above the leaf axils, feathery with long stamens; sepals biseriate, mostly imbricate; petals 4; stamens many, rarely (7--)8(--12), free, radiating, longer than the petals; ovary 1-locular. Berry globular to ellipsoid with a corky or leathery pericarp. Seeds 1 to many, kidney-shaped.",
    annotation
  )
)

stixis <- annotated(
  "Stixis",
  C("Rather small unarmed, woody climbers", k("plant_growth_form")),
  C(
    "Branches lenticellate. Leaves simple, rather large. Inflorescences racemose or paniculate. Flowers many, axillary or terminal; petals absent; sepals mostly 6, in two whorls of 3; stamens 20--50(--100), about as long as sepals; ovary subglobular. Fruits few, on a thick woody stalk, ellipsoid, 2.5--5 cm long. Seed one, large.",
    annotation
  )
)

magna <- taxon(
  "Crateva magna",
  "species",
  region = region,
  P(103),
  tree("Tree to 20 m tall, 40 cm diameter", "to 20 m", "to 40 cm"),
  C(
    "Twigs terete, lenticellate",
    k("stem_shape", em = "twigs"),
    "twigs | surface | lenticels"
  ),
  petiole("Petiole 3--11 cm", "3--11 cm"),
  C(
    "Leaflets firmly herbaceous to slightly coriaceous",
    k("leaf_compoundness", "leaflets", "compound"),
    k("leaf_constitution", em = leaflet),
    "leaflet | texture | herbaceous has no level"
  ),
  C("paler beneath", "leaflet | colour | lower surface"),
  C(
    "mostly lanceolate",
    k("leaf_shape", "lanceolate", "lanceolate", em = leaflet, q = "mostly")
  ),
  C(
    "apex gradually acuminate with an acute tip",
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C(
    "lateral leaflets symmetrical, 8--17 x 2--6 cm",
    lw("leaf", "8--17 x 2--6 cm", em = "lateral leaflets"),
    "lateral leaflets | shape | symmetrical"
  ),
  C(
    "usually subsessile, sometimes with stalk 3--6 mm long",
    "petiolule | size"
  ),
  veins("lateral veins 10--15 pairs, prominent beneath"),
  C(
    "Inflorescences terminal on leafy twigs to 12 cm, bearing 20 to 100 flowers",
    k("inflorescence_type"),
    n("flowers_per_inflorescence", "20--100"),
    "twigs | size | bearing the inflorescence"
  ),
  pedicels("pedicels 4--7 cm long", "4--7 cm"),
  C(
    "petals 4, ovate-spathulate with a 5--12 mm stalk, lobes 15--30 x 15--22 mm",
    n("flower_perianth_merism", "4"),
    petal_shape("ovate spathulate"),
    v(
      "flower_petal_length",
      "15--30 mm",
      em = "petal blade",
      note = "Without the stalk (5--12 mm)."
    ),
    v("flower_petal_width", "15--22 mm", em = "petal blade"),
    "petals | size | stalk"
  ),
  C(
    "sepals 4, ovate, 2--3.5 x 1--1.5 mm",
    lw("flower_sepal", "2--3.5 x 1--1.5 mm"),
    "sepals | shape"
  ),
  C(
    "stamens 15--25, 3.5--4.5 cm long, filaments purple",
    n("flower_fertile_stamens_count", "15--25"),
    v("flower_stamen_length", "3.5--4.5 cm"),
    "filaments | colour"
  ),
  ovary("ovary oblong to cylindrical, gynophore 3.4--4.5 cm"),
  C(
    "Fruits ellipsoid, sometimes globose, c. 5 x 4 cm",
    k("fruit_shape", "ellipsoid", "ellipsoid", q = "usually"),
    k("fruit_shape", "globose", "globoid", q = "sometimes"),
    lw("fruit", "c. 5 x 4 cm")
  ),
  P(104),
  C(
    "pericarp covered with a yellow-greyish crust which eventually breaks off",
    "pericarp | surface | crust"
  ),
  C(
    "Seeds horseshoe-shaped, 6--9 mm across, dull dark-brown",
    v("seed_width", "6--9 mm"),
    k("seed_colour", "dark-brown", "red_brown"),
    k("seed_surface_reflectivity", "dull", "dull"),
    "seed | shape | horseshoe-shaped has no level"
  )
)

religiosa <- taxon(
  "Crateva religiosa",
  "species",
  region = region,
  P(104),
  tree(
    "Shrub or tree, to 30 m tall and 30 cm diameter",
    "to 30 m",
    "to 30 cm"
  ),
  C("Twigs with many large lenticels", "twigs | surface | lenticels"),
  petiole("Petiole (3--)6--10 cm", "(3--)6--10 cm"),
  C(
    "Leaflets thin herbaceous, oblong to ovate",
    k("leaf_compoundness", "leaflets", "compound"),
    k("leaf_shape", "oblong ovate", em = leaflet),
    "leaflet | texture | herbaceous has no level"
  ),
  C(
    "top rather abruptly acuminate",
    k("leaf_apex_shape", "acuminate", "acuminate", em = leaflet)
  ),
  C(
    "(5--)8--16(--27) x (3--)4--10 cm",
    lw("leaf", "(5--)8--16(--27) x (3--)4--10 cm", em = leaflet)
  ),
  C("mostly subsessile, sometimes stalked to 5 mm", "petiolule | size"),
  C("concolorous when dried", "leaflet | colour | dried"),
  veins("lateral veins 7--11 pairs"),
  C(
    "Flowers few to 25",
    n("flowers_per_inflorescence", "to 25")
  ),
  C(
    "toward the end of leafy twigs which do not grow through",
    "inflorescence | arrangement"
  ),
  pedicels("pedicels 2--9 cm", "2--9 cm"),
  # Printed twice in the description, before and after the petals.
  C(
    "sepals ovate, 4--7 x 1--3 mm",
    lw("flower_sepal", "4--7 x 1--3 mm"),
    "sepals | shape"
  ),
  C(
    "petals 4, ovate, upper pair 2--3 x 1--2 mm, lower pair smaller, 5--20 mm stalked",
    n("flower_perianth_merism", "4"),
    petal_shape("ovate"),
    "petals | size | probably cm, not mm (Kennard_1995 question 3)"
  ),
  C(
    "stamens 10--30, to 11 cm long",
    n("flower_fertile_stamens_count", "10--30"),
    v(
      "flower_stamen_length",
      "to 11 cm",
      note = "Above the allowed range (Kennard_1995 question 4)."
    )
  ),
  C("ovary subcylindrical to ovoid", "ovary | shape"),
  C(
    "Fruits subglobose to ovoid, 6--20 x 5--9 cm",
    k("fruit_shape"),
    lw("fruit", "6--20 x 5--9 cm")
  ),
  C(
    "pericarp papillate",
    k("fruit_surface_texture", "papillate", "bumpy")
  ),
  C(
    "Seeds embedded in cream-coloured pulp, somewhat heart-shaped, 10--19 x 5--17 mm",
    lw("seed", "10--19 x 5--17 mm"),
    "seed | shape | heart-shaped has no level",
    "seed | description | pulp"
  )
)

own <- bind_rows(
  family,
  crateva,
  magna,
  religiosa,
  cleome,
  capparis,
  stixis
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(
      block %in% c("Cleome", "Capparis", "Stixis"),
      "key annotation",
      "accepted"
    ),
    flag = if_else(
      status == "key annotation",
      "Annotated only in the key to genera (p. 102), no detailed treatment; only the habit is scored, at genus rank.",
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
