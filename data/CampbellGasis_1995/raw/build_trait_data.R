# CampbellGasis_1995: Datiscaceae, Tree Flora of Sabah and Sarawak vol. 1,
# pp. 209-212.
#
# Input:   the clauses typed below from the text layer of Datiscaceae.pdf
#          (inst/extdata/myflora/TFSS/, 2007 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs,
#          verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/CampbellGasis_1995/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "CampbellGasis_1995"
page_offset <- 202L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
male <- "male flower"
female <- "female flower"
lobe <- "calyx lobe"
twigs <- "twigs"
months <- function(trait, x) {
  \(raw) flora_row(trait, x, flora_calendar(x), raw = raw)
}
leaf_veins <- "lateral veins | description"

family <- taxon(
  "Datiscaceae",
  "family",
  P(209),
  C("Trees, shrubs or herbs", k("plant_growth_form")),
  C(
    "Leaves spiral, simple, without stipules",
    k("leaf_arrangement"),
    k("leaf_compoundness"),
    k("leaf_stipule_presence", "without_stipules", "stipule_absent")
  ),
  C(
    "blade palmately veined, domatia/glands present",
    "leaf | venation",
    "leaf | description | domatia"
  ),
  C(
    "Flowers in axillary and/or terminal elongated spikes or panicles, unisexual, regular, parts not overlapping",
    k("inflorescence_type"),
    k("flower_structural_sex_type", "unisexual", "unisexual"),
    k("flower_perianth_symmetry"),
    "flower | arrangement | aestivation"
  ),
  C(
    "male: sepals 4--9, free and unequal or connate in a lobed tube",
    n("flower_perianth_merism", "4--9", em = male),
    k("flower_sepal_fusion", "free connate", "free connate", em = male),
    "sepals | description"
  ),
  C(
    "petals 4--9 or 0, free",
    k("flower_petal_fusion", "free", "free", em = male),
    "petals | count"
  ),
  C(
    "stamens 4--9 on the sepals",
    n("flower_fertile_stamens_count", "4--9"),
    "stamens | arrangement"
  ),
  C("filaments often long", "filaments | size"),
  C(
    "anthers basifixed, 2-celled, longitudinally dehiscent",
    k("flower_anther_attachment"),
    k("flower_anther_dehiscence", "longitudinally", "longitudinal_slit"),
    "anthers | description"
  ),
  C(
    "female: sepals 3--8, often joined above the ovary or free",
    n("flower_perianth_merism", "3--8", em = female),
    k("flower_sepal_fusion", "joined free", "connate free", em = female)
  ),
  C("petals 0; staminodes 0", "petals | presence", "staminodes | presence"),
  C(
    "ovary inferior, 1-celled with 3--8 parietal placentas and numerous ovules",
    k("flower_ovary_position", "inferior", "inferior"),
    k("flower_gynoecium_placentation", "parietal", "parietal"),
    "ovary | description | placentas",
    "ovules | count"
  ),
  C(
    "styles 3--8 opposite calyx-lobes, thick, free, mostly adnate to the margin of the calyx, simple or bifid, stigma club-like or capitate",
    "style | description",
    "stigma | shape"
  ),
  C(
    "Fruits capsular, wall papery",
    k("fruit_type"),
    "pericarp | texture"
  ),
  C(
    "opening at apex with slits and/or splitting laterally",
    k("fruit_dehiscence", "opening", "dehiscent")
  ),
  C(
    "Seeds very numerous, minute; endoperm none; embryo straight, cylindric",
    "seed | count",
    "seed | size",
    "seed | description | endosperm and embryo"
  )
)

octomeles <- taxon(
  "Octomeles",
  "genus",
  P(209),
  C(
    "Evergreen trees with thick twigs sharply 3-angular at apex",
    k("leaf_phenology"),
    k("plant_growth_form"),
    k("stem_shape", em = twigs)
  ),
  C(
    "Leaves roundish cordate, 5--7(--9)-veined",
    k("leaf_shape", "roundish", "orbicular"),
    k("leaf_base_shape", "cordate", "cordate"),
    n("leaf_primary_vein_count", "5--7(--9)")
  ),
  C("stalk long, 5-angled", "petiole | shape", "petiole | size"),
  C("lower surface with domatial glands", "leaf | description | domatia"),
  C(
    "Flowers sessile, green, 5--8-merous, dioecious, solitary",
    k("flower_colour"),
    n("flower_perianth_merism", "5--8"),
    k("sex_type"),
    "pedicel | presence",
    "inflorescence | arrangement | solitary flowers"
  ),
  C(
    "male: calyx-tube short with free triangular lobes",
    "calyx | description"
  ),
  # The page break splits the clause.
  C("petals", "petals | shape"),
  P(210),
  C("triangular", petal_shape("triangular", em = male)),
  C(
    "stamens strongly incurved in bud, filaments thick, anthers large, kidney-shaped, curved",
    "stamens | arrangement",
    "filaments | size",
    "anthers | shape"
  ),
  C(
    "female: sepals joined",
    k("flower_sepal_fusion", "joined", "connate", em = female)
  ),
  C("to form a tube", "calyx | description"),
  C(
    "ovary apex cup-shaped by the thick calyx-tube",
    "ovary | shape"
  ),
  C(
    "styles fleshy, inserted in the calyx-rim opposite the free triangular calyx-lobes, stigma capitate",
    "style | description",
    "stigma | shape"
  ),
  C(
    "Fruit a barrel-shaped capsule crowned with persistent styles",
    k("fruit_type"),
    "fruit | shape | barrel-shaped has no level",
    "style | persistence"
  ),
  C(
    "the styles and exocarp drop away irregularly leaving a pale membranous endocarp behind",
    "pericarp | description"
  ),
  C(
    "endocarp splitting from the top downwards",
    k("fruit_dehiscence", "splitting", "dehiscent")
  ),
  C(
    "the segments spreading stellately, persistent",
    "pericarp | description"
  ),
  C(
    "Seeds spindle-shaped, with narrower tail and thickened head",
    k("seed_shape"),
    "seed | shape | tail and head"
  )
)

sumatrana <- taxon(
  "Octomeles sumatrana",
  "species",
  region = region,
  P(210),
  C(
    "Tree to 70 m tall and 3 m diameter",
    k("plant_growth_form"),
    v("plant_height", "to 70 m"),
    v("stem_diameter", "to 3 m")
  ),
  C("bole columnar", "bole | shape"),
  C(
    "buttresses steep, to 10 m high, spreading to 5 m away from the tree",
    k("stem_base_form"),
    "buttresses | size"
  ),
  C(
    "Branches radial, ascending, pagoda-like",
    "branches | arrangement | posture"
  ),
  C("crown monopodial", k("stem_branching_form")),
  C(
    "Bark pale brownish cream or grey, thin, hooped (branch-scars), dot-like lenticels visible",
    k("bark_colour"),
    "bark | colour | cream has no level",
    "bark | texture | hooped has no level",
    "bark | surface | lenticellate"
  ),
  C("inner bark pinkish cream, soft, fibrous, thick", "inner bark | colour"),
  C(
    "Sapwood cream, exudate slight, clear",
    "sapwood | colour",
    "bark | sap"
  ),
  C(
    "Twigs stout, glabrous",
    k("stem_hairs"),
    "twigs | size"
  ),
  C(
    "with prominent large round leaf-scars subtended by 5 almost papery sharp ridges",
    "twigs | surface | leaf-scars and ridges"
  ),
  C(
    "Leaves broadly ovate to round, 12--33 x 16--29 cm, drying rather papery",
    k("leaf_shape", "broadly_ovate round", "widely_ovate orbicular"),
    lw("leaf", "12--33 x 16--29 cm"),
    "leaf | texture | when dry"
  ),
  C(
    "with scattered white hairs below",
    k("leaf_hairs_adult_leaves", "hairs", "hairy", em = "lower surface")
  ),
  C(
    "base heart-shaped, often deeply to 16 cm",
    k("leaf_base_shape", "heart-shaped", "cordate"),
    "leaf | base | sinus depth"
  ),
  C(
    "margin toothed or wavy",
    k("leaf_margin"),
    k("leaf_margin_posture", "wavy", "undulate")
  ),
  C("apex acute to acuminate", k("leaf_apex_shape")),
  C("midrib raised above and below", "midrib | surface | relief"),
  C(
    "lateral veins 7--10 pairs, the basal 1--2 pairs originating from the stalk insertion, giving a somewhat 3-veined or palmately veined appearance, mostly parallel and looping near margin, raised above and below",
    leaf_veins,
    "leaf | venation"
  ),
  C(
    "intercostal veins net-like and flat",
    "intercostal veins | description"
  ),
  C(
    "midrib and lateral veins dark red on both surfaces",
    "midrib | colour",
    "lateral veins | colour"
  ),
  C(
    "obscure dark domatia present at apex, at the junctions of the midrib and lateral veins and alongside smaller veins (obvious in dry leaves)",
    "leaf | description | domatia"
  ),
  C(
    "stalk glabrous, 3--5 mm thick and 6--32 cm long",
    v("petiole_width", "3--5 mm"),
    v("petiole_length", "6--32 cm"),
    "petiole | indumentum"
  ),
  C(
    "smooth on upper side, 5-ridged on lower side, grooved near base for 1--2 cm",
    "petiole | shape"
  ),
  C(
    "Male flowers in spikes 20--60 cm long",
    k("flower_structural_sex_type", "male", "unisexual"),
    k("inflorescence_type", em = "male inflorescence"),
    v("inflorescence_length", "20--60 cm", em = "male inflorescence")
  ),
  C(
    "c. (5--)8 mm across and 7 mm long",
    v("flower_diameter", "(5--)8 mm", em = male),
    v("flower_length", "7 mm", em = male)
  ),
  C(
    "sepals connate for most of the length, lepidote",
    k("flower_sepal_fusion", "connate", "connate", em = male),
    "sepals | indumentum"
  ),
  C(
    "lobes free, triangular, 1.5--2 mm",
    v("flower_sepal_length", "1.5--2 mm", em = lobe),
    "calyx | shape | lobes"
  ),
  C(
    "petals triangular, alternate with calyx-lobes, c. 3 mm long",
    petal_shape("triangular", em = male),
    v("flower_petal_length", "c. 3 mm", em = male),
    "petals | arrangement"
  ),
  C("stamens 4--10 mm long", v("flower_stamen_length", "4--10 mm")),
  C("anthers 2--3 mm", v("flower_anther_length", "2--3 mm")),
  C(
    "Female flowers in shorter spikes 8--35 cm long",
    k("inflorescence_type", em = "female inflorescence"),
    v("inflorescence_length", "8--35 cm", em = "female inflorescence")
  ),
  C(
    "c. 5 mm across and 5--10 mm long",
    v("flower_diameter", "c. 5 mm", em = female),
    v("flower_length", "5--10 mm", em = female)
  ),
  C("calyx-tube 2--4 mm high", "calyx | size | tube"),
  C("ovary 1--2 mm long", v("flower_ovary_length", "1--2 mm")),
  C(
    "styles fleshy, triangular, 2--3 mm long",
    v("flower_style_length", "2--3 mm"),
    "style | shape"
  ),
  C(
    "stigma thick, 1--2 mm",
    v("flower_stigma_length", "1--2 mm"),
    "stigma | shape"
  ),
  C(
    "Fruits 8--12 mm long, with pale brown endocarp",
    v("fruit_length", "8--12 mm"),
    "pericarp | colour"
  ),
  C(
    "Seeds thicker in the middle, c. 0.8 mm long, numerous",
    v("seed_length", "c. 0.8 mm"),
    "seed | shape",
    "seed | count"
  ),
  S("Ecology"),
  P(212),
  C(
    "Flowering and fruiting from November to April in Sabah and Sarawak",
    months("flowering_time", "November to April"),
    months("fruiting_time", "November to April")
  ),
  C(
    "Flowers probably wind-pollinated and the seeds probably wind-dispersed",
    "flower | pollination | hedged",
    "seed | dispersal | hedged"
  ),
  S("Timber strength & wood anatomy"),
  C(
    "The dry weight is 270--465 kg/m3 air-dried",
    v("wood_density_air_dry", "270--465 kg/m3")
  )
)

own <- bind_rows(family, octomeles, sumatrana) |>
  # The origin of the tested timber is not stated.
  mutate(
    population_region = if_else(
      trait %in% "wood_density_air_dry",
      NA_character_,
      population_region
    )
  )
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
